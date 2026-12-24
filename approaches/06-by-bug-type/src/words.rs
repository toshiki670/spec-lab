//! 場面を言葉で受け取り、実装の答えを言葉で返す。確認と比較に使う。

use crate::guard::*;
use crate::shop::*;

pub fn role(s: &str) -> Role {
    match s { "購入者" => Role::購入者, "店員" => Role::店員, "管理者" => Role::管理者, _ => panic!("役割 {s}") }
}
pub fn state(s: &str) -> State {
    match s {
        "受付" => State::受付, "支払済" => State::支払済, "発送済" => State::発送済,
        "取消" => State::取消, "返金済" => State::返金済, _ => panic!("状態 {s}"),
    }
}
pub fn act(s: &str) -> Act {
    if s == "見る" { Act::見る } else { Act::操作(op(s)) }
}
pub fn op(s: &str) -> Op {
    match s {
        "支払う" => Op::支払う, "発送する" => Op::発送する, "取り消す" => Op::取り消す,
        "返金する" => Op::返金する, _ => panic!("操作 {s}"),
    }
}
fn num(s: &str) -> u64 { s.parse().unwrap() }
fn bytes(s: &str) -> Vec<u8> {
    if s == "空" { return vec![]; }
    (0..s.len()).step_by(2).map(|i| u8::from_str_radix(&s[i..i + 2], 16).unwrap()).collect()
}

/// 場面1行に、実装の答えを返す。判断はここに書かない。
pub fn answer(line: &str) -> String {
    let w: Vec<&str> = line.split(' ').collect();
    match w[0] {
        "返品" => {
            let ok = can_return(w[1] == "不良品", w[2] == "セール品", num(w[3]));
            if ok { "返品できる" } else { "返品できない" }.into()
        }
        "投稿" => if can_touch_post(w[1], w[2]) { "許可する" } else { "拒否する" }.into(),
        "操作" => {
            let user = User { id: num(w[2]), role: role(w[1]) };
            let mut order = Order::load(num(w[3]), state(w[4]));
            if perform(&user, &mut order, act(w[5])) { format!("{:?}", order.state()) } else { "拒否".into() }
        }
        "支払額" => {
            let items: Vec<_> = w[2..].iter().map(|i| i.split_once('x').unwrap()).map(|(p, c)| (num(p), num(c))).collect();
            payment(&items, num(w[1])).to_string()
        }
        "返金" => {
            let mut done = 0;
            for r in &w[2..] { refund(num(w[1]), &mut done, num(r)); }
            done.to_string()
        }
        "在庫" => {
            let mut s = Stock::default();
            for m in &w[1..] {
                let (name, n) = m.split_once(':').unwrap();
                match name {
                    "入荷" => s.receive(num(n)), "引当" => s.reserve(num(n)),
                    "戻し" => s.release(num(n)), "出荷" => s.ship(num(n)), _ => panic!("在庫 {name}"),
                }
            }
            format!("{} {} {}", s.on_hand, s.reserved, s.shipped)
        }
        "通知変換" => match encode(num(w[1]), num(w[2])) {
            Some(b) => b.iter().map(|b| format!("{b:02x}")).collect(),
            None => "誤り".into(),
        },
        "通知読取" => match decode(&bytes(w[1])) {
            Some((order, amount)) => format!("{order} {amount}"),
            None => "誤り".into(),
        },
        "通知受取" => {
            let mut order = Order::load(1, state(w[4]));
            receive(w[1] == "正", (num(w[2]), num(w[3])), &bytes(w[5]), &mut order);
            format!("{:?}", order.state())
        }
        _ => "未対応".into(),
    }
}

/// 変更の前後を比べるための場面。選択肢は全部の組み合わせ、数は境目と、毎回同じ無作為な値。
pub fn scenes() -> Vec<String> {
    let mut all = vec![];
    let mut rng = Rng(1);
    for quality in ["良品", "不良品"] { for kind in ["通常品", "セール品"] {
        for days in (0..200u64).chain([365, 1000, 65536, 4294967296]) { all.push(format!("返品 {quality} {kind} {days}")); }
    } }
    for user in ["ゲスト", "投稿した本人", "ほかの会員", "管理者"] { for action in ["閲覧", "編集", "削除"] {
        all.push(format!("投稿 {user} {action}"));
    } }
    for role in ROLES { for state in STATES { for act in ACTS { for owner in [1, 2] {
        all.push(format!("操作 {role} 1 {owner} {state} {act}"));
    } } } }
    for rate in 0..=100 { for items in ["1980x2 500x1", "105x1 15x1", "9999999x999"] { all.push(format!("支払額 {rate} {items}")); } }
    for _ in 0..2000 {
        let items: Vec<_> = (0..=rng.below(3)).map(|_| format!("{}x{}", rng.price(), rng.below(20))).collect();
        all.push(format!("支払額 {} {}", rng.below(101), items.join(" ")));
        let paid = rng.price();
        let requests: Vec<_> = (0..=rng.below(5)).map(|_| rng.below(paid / 2 + 2).to_string()).collect();
        all.push(format!("返金 {paid} {}", requests.join(" ")));
        let moves: Vec<_> = (0..=rng.below(10)).map(|_| {
            format!("{}:{}", ["入荷", "引当", "戻し", "出荷"][rng.index(4)], rng.below(12))
        }).collect();
        all.push(format!("在庫 {}", moves.join(" ")));
    }
    for order in EDGES { for amount in EDGES { all.push(format!("通知変換 {order} {amount}")); } }
    for sign in ["正", "誤"] { for state in STATES {
        for bytes in ["000000070000113f", "000000070000113e", "000000080000113f", "0000070000113f", "000000070000113f00", "空"] {
            all.push(format!("通知受取 {sign} 7 4415 {state} {bytes}"));
        }
    } }
    all
}

pub const ROLES: [&str; 3] = ["購入者", "店員", "管理者"];
pub const STATES: [&str; 5] = ["受付", "支払済", "発送済", "取消", "返金済"];
pub const ACTS: [&str; 5] = ["見る", "支払う", "発送する", "取り消す", "返金する"];
pub const EDGES: [u64; 9] = [0, 1, 255, 256, 65535, 65536, 4294967295, 4294967296, 1099511627776];

/// 毎回同じ並びになる乱数。
pub struct Rng(pub u64);
impl Rng {
    pub fn below(&mut self, n: u64) -> u64 {
        self.0 ^= self.0 << 13;
        self.0 ^= self.0 >> 7;
        self.0 ^= self.0 << 17;
        self.0 % n
    }
    pub fn index(&mut self, n: usize) -> usize { usize::try_from(self.below(n as u64)).unwrap() }
    /// 小さい額から大きい額まで、偏らないように選ぶ。
    pub fn price(&mut self) -> u64 { let top = [20, 1000, 100_000, 10_000_000][self.index(4)]; self.below(top) }
}
