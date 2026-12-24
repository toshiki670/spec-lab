//! 種類3：一般的な決まり。試験の名前が、そのまま決まりの文になる。
//!
//! どの決まりを採用するかは、人が一度だけ確かめる。

use shop::guard::*;
use shop::shop::*;
use shop::words::{ACTS, EDGES, ROLES, Rng, STATES, act, role, state};

const TIMES: usize = 20_000;

/// 受付から始めて、無作為な人が無作為な操作を続ける。成功した操作の並びを返す。
fn history(rng: &mut Rng) -> Vec<&'static str> {
    let mut order = Order::load(1, State::受付);
    let mut done = vec![];
    for _ in 0..8 {
        let user = User { id: 1 + rng.below(2), role: role(ROLES[rng.index(3)]) };
        let name = ACTS[1 + rng.index(4)];
        if perform(&user, &mut order, act(name)) { done.push(name); }
    }
    done
}

#[test]
fn 購入者は他人の注文に何もできない() {
    for s in STATES { for a in ACTS {
        let user = User { id: 1, role: Role::購入者 };
        assert!(!perform(&user, &mut Order::load(2, state(s)), act(a)), "{s} {a}");
    } }
}

#[test]
fn 同じ注文を二度返金しない() {
    let mut rng = Rng(1);
    for _ in 0..TIMES {
        let done = history(&mut rng);
        assert!(done.iter().filter(|a| **a == "返金する").count() <= 1, "{done:?}");
    }
}

#[test]
fn 支払っていない注文は発送も返金もしない() {
    let mut rng = Rng(2);
    for _ in 0..TIMES {
        let done = history(&mut rng);
        let first = |name| done.iter().position(|a| *a == name);
        for later in ["発送する", "返金する"] {
            if let Some(i) = first(later) { assert!(first("支払う").is_some_and(|p| p < i), "{done:?}"); }
        }
    }
}

#[test]
fn 返金の合計は支払額を超えない() {
    let mut rng = Rng(3);
    for _ in 0..TIMES {
        let paid = rng.price();
        let mut done = 0;
        for _ in 0..6 { let request = rng.below(paid + 2); refund(paid, &mut done, request); }
        assert!(done <= paid, "支払額{paid} 返金{done}");
    }
}

#[test]
fn 割引率を上げても支払額は増えない() {
    let mut rng = Rng(4);
    for _ in 0..TIMES {
        let items = [(rng.price(), rng.below(1000)), (rng.price(), rng.below(1000))];
        let rate = rng.below(100);
        assert!(payment(&items, rate + 1) <= payment(&items, rate), "{items:?} {rate}");
    }
}

/// 無作為に在庫を動かし、毎回確かめる。
fn stock(check: impl Fn(&Stock, u64)) {
    let mut rng = Rng(5);
    for _ in 0..TIMES {
        let (mut s, mut received) = (Stock::default(), 0);
        for _ in 0..10 {
            let n = rng.below(12);
            match rng.below(4) {
                0 => { s.receive(n); received += n; }
                1 => s.reserve(n),
                2 => s.release(n),
                _ => s.ship(n),
            }
            check(&s, received);
        }
    }
}

#[test]
fn 引当は在庫数を超えない() {
    stock(|s, _| assert!(s.reserved <= s.on_hand, "引当{} 在庫{}", s.reserved, s.on_hand));
}

#[test]
fn 在庫数と出荷数の合計は入荷数と等しい() {
    stock(|s, received| assert_eq!(s.on_hand + s.shipped, received));
}

#[test]
fn 通知に変換して読み戻すと元に戻る() {
    for order in EDGES { for amount in EDGES {
        if let Some(bytes) = encode(order, amount) { assert_eq!(decode(&bytes), Some((order, amount))); }
    } }
}

#[test]
fn 署名が正しくない通知では何も変わらない() {
    for s in STATES {
        let mut order = Order::load(1, state(s));
        receive(false, (7, 4415), &encode(7, 4415).unwrap(), &mut order);
        assert_eq!(order.state(), state(s));
    }
}

#[test]
fn 注文番号か金額が違う通知では何も変わらない() {
    for s in STATES { for (number, amount) in [(8, 4415), (7, 4414), (4415, 7)] {
        let mut order = Order::load(1, state(s));
        receive(true, (7, 4415), &encode(number, amount).unwrap(), &mut order);
        assert_eq!(order.state(), state(s), "{number} {amount}");
    } }
}
