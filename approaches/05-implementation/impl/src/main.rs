//! 検査の入口。1行受け取り、実装の答えを1行返す。判断はここに書かない。

#[cfg(feature = "shared")]
mod from_docs;
mod shop;

use shop::*;
use std::io::{self, BufRead, Write};

fn role(s: &str) -> Role {
    match s { "購入者" => Role::購入者, "店員" => Role::店員, "管理者" => Role::管理者, _ => panic!("役割 {s}") }
}
fn state(s: &str) -> State {
    match s {
        "受付" => State::受付, "支払済" => State::支払済, "発送済" => State::発送済,
        "取消" => State::取消, "返金済" => State::返金済, _ => panic!("状態 {s}"),
    }
}
fn act(s: &str) -> Act {
    if s == "見る" { Act::見る } else { Act::操作(op(s)) }
}
fn op(s: &str) -> Op {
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

fn answer(line: &str) -> String {
    let w: Vec<&str> = line.split(' ').collect();
    match w[0] {
        "返品" => {
            let ok = can_return(w[1] == "不良品", w[2] == "セール品", num(w[3]));
            if ok { "返品できる" } else { "返品できない" }.into()
        }
        "投稿" => if can_touch_post(w[1], w[2]) { "許可する" } else { "拒否する" }.into(),
        "操作" => {
            let user = User { id: num(w[2]), role: role(w[1]) };
            let mut order = Order { owner: num(w[3]), state: state(w[4]) };
            if order.perform(&user, act(w[5])) { format!("{:?}", order.state) } else { "拒否".into() }
        }
        "遷移" => {
            let mut order = Order { owner: 1, state: state(w[1]) };
            if w[2..].iter().all(|o| order.apply(op(o))) { format!("{:?}", order.state) } else { "拒否".into() }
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
            let mut order = Order { owner: 1, state: state(w[4]) };
            receive(w[1] == "正", (num(w[2]), num(w[3])), &bytes(w[5]), &mut order);
            format!("{:?}", order.state)
        }
        _ => "未対応".into(),
    }
}

fn main() {
    let mut out = io::BufWriter::new(io::stdout().lock());
    for line in io::stdin().lock().lines() {
        let line = line.unwrap();
        // 途中で異常終了した場合も、その入力の答えとして報告する。
        let text = std::panic::catch_unwind(|| answer(&line)).unwrap_or("異常終了".into());
        writeln!(out, "{text}").unwrap();
    }
}
