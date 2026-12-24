//! `shop scenes` は場面の一覧を出す。`shop` は、場面を1行ずつ受け取って答える。

use std::io::BufRead;

fn main() {
    if std::env::args().nth(1).as_deref() == Some("scenes") {
        for scene in shop::words::scenes() { println!("{scene}"); }
        return;
    }
    std::panic::set_hook(Box::new(|_| {}));
    for line in std::io::stdin().lock().lines().map_while(Result::ok) {
        let answer = std::panic::catch_unwind(|| shop::words::answer(&line));
        println!("{line} => {}", answer.unwrap_or("異常終了".into()));
    }
}
