//! ネットショップの処理（手で書いた実装）。

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Role { 購入者, 店員, 管理者 }

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum State { 受付, 支払済, 発送済, 取消, 返金済 }

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Op { 支払う, 発送する, 取り消す, 返金する }

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum Act { 見る, 操作(Op) }

pub struct User { pub id: u64, pub role: Role }
pub struct Order { pub owner: u64, pub state: State }

// ---- 権限と状態遷移 ----

#[cfg(feature = "shared")]
use crate::from_docs::{allowed, next};

#[cfg(not(feature = "shared"))]
fn allowed(role: Role, own: bool, state: State, act: Act) -> bool {
    let staff = role != Role::購入者;
    match act {
        Act::見る => staff || own,
        Act::操作(Op::支払う) => role == Role::購入者 && own && state == State::受付,
        Act::操作(Op::取り消す) => (staff || own) && state == State::受付,
        Act::操作(Op::発送する) => staff && state == State::支払済,
        Act::操作(Op::返金する) => role == Role::管理者 && matches!(state, State::支払済 | State::発送済),
    }
}

#[cfg(not(feature = "shared"))]
fn next(state: State, op: Op) -> Option<State> {
    match (state, op) {
        (State::受付, Op::支払う) => Some(State::支払済),
        (State::受付, Op::取り消す) => Some(State::取消),
        (State::支払済, Op::発送する) => Some(State::発送済),
        (State::支払済 | State::発送済, Op::返金する) => Some(State::返金済),
        _ => None,
    }
}

impl Order {
    /// 状態を進める。受け付けない操作なら `false`。
    pub fn apply(&mut self, op: Op) -> bool {
        match next(self.state, op) {
            Some(state) => { self.state = state; true }
            None => false,
        }
    }

    /// 人が注文に何かをする入口。権限がなければ `false`。
    pub fn perform(&mut self, user: &User, act: Act) -> bool {
        if !allowed(user.role, user.id == self.owner, self.state, act) {
            return false;
        }
        match act {
            Act::見る => true,
            Act::操作(op) => self.apply(op),
        }
    }
}

// ---- 金額 ----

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

// ---- 在庫 ----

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

// ---- 決済通知 ----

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

/// 通知を受け取る。`signed` は、署名が正しいかどうか。
pub fn receive(signed: bool, expected: (u64, u64), bytes: &[u8], order: &mut Order) {
    if signed && decode(bytes) == Some(expected) {
        order.apply(Op::支払う);
    }
}

// ---- 返品と投稿 ----

pub fn can_return(defective: bool, sale: bool, days: u64) -> bool {
    defective || (!sale && days <= 30)
}

pub fn can_touch_post(user: &str, action: &str) -> bool {
    match action {
        "閲覧" => true,
        "編集" => user == "投稿した本人",
        "削除" => user == "投稿した本人" || user == "管理者",
        _ => false,
    }
}
