//! 種類3：一般的な決まり。試験の名前が、そのまま決まりの文になる。
//!
//! どの決まりを採用するかは、人が一度だけ確かめる。

use shop::guard::*;
use shop::shop::*;
use shop::words::{EDGES, ROLES, Rng, STATES, role, state};

const TIMES: usize = 20_000;

/// 決まりから見た、操作の働き。
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum Effect { 変えない, 支払い, 発送, 取消, 返金 }

/// 新しい操作を足すと、ここに書くまでコンパイルできない。「_ =>」でまとめない。
fn effect(act: Act) -> Effect {
    match act {
        Act::見る => Effect::変えない,
        Act::操作(Op::支払う) => Effect::支払い,
        Act::操作(Op::発送する) => Effect::発送,
        Act::操作(Op::取り消す) => Effect::取消,
        Act::操作(Op::返金する) => Effect::返金,
    }
}

/// 試す操作の全部。足し忘れは check.py が見つける。
fn acts(_rng: &mut Rng) -> Vec<Act> {
    vec![Act::見る, Act::操作(Op::支払う), Act::操作(Op::発送する), Act::操作(Op::取り消す), Act::操作(Op::返金する)]
}

/// 決まりの検査に使う、受付の注文。持ち主は1番。
fn new_order() -> Order { Order::load(1, State::受付) }

/// 受付から始めて、無作為な人が無作為な操作を続ける。成功した操作の並びを返す。
fn history(rng: &mut Rng) -> Vec<Act> {
    let mut order = new_order();
    let mut done = vec![];
    for _ in 0..8 {
        let user = User { id: 1 + rng.below(2), role: role(ROLES[rng.index(3)]) };
        let choices = acts(rng);
        let act = choices[rng.index(choices.len())];
        if perform(&user, &mut order, act) { done.push(act); }
    }
    done
}

/// 一度でも成功した操作を出す。全部の操作がここに出ているかは、check.py が確かめる。
#[test]
fn すべての操作を成功させて試している() {
    let mut rng = Rng(9);
    let mut names = std::collections::BTreeSet::new();
    for _ in 0..TIMES { names.extend(history(&mut rng).iter().map(|a| format!("{a:?}"))); }
    println!("成功した操作：{}", names.into_iter().collect::<Vec<_>>().join(" "));
}

#[test]
fn 購入者は他人の注文に何もできない() {
    let mut rng = Rng(6);
    for s in STATES { for a in acts(&mut rng) {
        let user = User { id: 1, role: Role::購入者 };
        assert!(!perform(&user, &mut Order::load(2, state(s)), a), "{s} {a:?}");
    } }
}

#[test]
fn 同じ注文を二度返金しない() {
    let mut rng = Rng(1);
    for _ in 0..TIMES {
        let done = history(&mut rng);
        assert!(done.iter().filter(|a| effect(**a) == Effect::返金).count() <= 1, "{done:?}");
    }
}

#[test]
fn 支払っていない注文は発送も返金もしない() {
    let mut rng = Rng(2);
    for _ in 0..TIMES {
        let done = history(&mut rng);
        let first = |e| done.iter().position(|a| effect(*a) == e);
        for later in [Effect::発送, Effect::返金] {
            if let Some(i) = first(later) { assert!(first(Effect::支払い).is_some_and(|p| p < i), "{done:?}"); }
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
