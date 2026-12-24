//! ネットショップの処理。

use crate::guard::{Act, Order, User, authorize, verify};

/// 人が注文に何かをする。権限がないか、注文が受け付けなければ `false`。
pub fn perform(user: &User, order: &mut Order, act: Act) -> bool {
    let Some(permit) = authorize(user, order, act) else { return false };
    permit.run()
}

/// 決済会社の通知を受け取る。
pub fn receive(signature_ok: bool, expected: (u64, u64), bytes: &[u8], order: &mut Order) {
    let Some(notice) = verify(signature_ok, bytes) else { return };
    if decode(notice.bytes()) == Some(expected) {
        order.paid_by(&notice);
    }
}

pub fn encode(order: u64, amount: u64) -> Option<Vec<u8>> {
    let order = u32::try_from(order).ok()?;
    let amount = u32::try_from(amount).ok()?;
    Some([order.to_be_bytes(), amount.to_be_bytes()].concat())
}

pub fn decode(bytes: &[u8]) -> Option<(u64, u64)> {
    let bytes: [u8; 8] = bytes.try_into().ok()?;
    let all = u64::from_be_bytes(bytes);
    Some((all >> 32, all & 0xffff_ffff))
}

/// 明細（単価、個数）と割引率（％）から、支払額を求める。
pub fn payment(items: &[(u64, u64)], rate: u64) -> u64 {
    let subtotal: u64 = items.iter().map(|(price, count)| price * count).sum();
    let amount = subtotal - subtotal * rate / 100;
    amount + amount * 10 / 100
}

/// 返金を申請する。支払額を超えるなら受け付けない。
pub fn refund(paid: u64, done: &mut u64, request: u64) {
    if *done + request <= paid {
        *done += request;
    }
}

#[derive(Default)]
pub struct Stock { pub on_hand: u64, pub reserved: u64, pub shipped: u64 }

impl Stock {
    pub fn receive(&mut self, n: u64) { self.on_hand += n; }
    pub fn reserve(&mut self, n: u64) {
        if self.reserved + n <= self.on_hand { self.reserved += n; }
    }
    pub fn release(&mut self, n: u64) {
        if n <= self.reserved { self.reserved -= n; }
    }
    pub fn ship(&mut self, n: u64) {
        if n <= self.reserved {
            self.reserved -= n;
            self.on_hand -= n;
            self.shipped += n;
        }
    }
}

pub fn can_return(defective: bool, sale: bool, days: u64) -> bool {
    defective || (!sale && days <= 60)
}

pub fn can_touch_post(user: &str, action: &str) -> bool {
    match action {
        "閲覧" => true,
        "編集" => user == "投稿した本人",
        "削除" => user == "投稿した本人" || user == "管理者",
        _ => false,
    }
}
