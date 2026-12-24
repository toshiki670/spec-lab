//! 種類4：外部との約束。決済会社の見本データと照合する（見本は架空のもの）。

use shop::shop::{decode, encode};

const SAMPLES: [(u64, u64, [u8; 8]); 3] = [
    (1, 0, [0, 0, 0, 1, 0, 0, 0, 0]),
    (7, 4415, [0, 0, 0, 7, 0, 0, 0x11, 0x3f]),
    (4294967295, 16909060, [255, 255, 255, 255, 1, 2, 3, 4]),
];

#[test]
fn 見本と同じ並びになる() {
    for (order, amount, bytes) in SAMPLES {
        assert_eq!(encode(order, amount), Some(bytes.to_vec()));
        assert_eq!(decode(&bytes), Some((order, amount)));
    }
}

#[test]
fn 八バイトでない通知は誤りにする() {
    for n in (0..20).filter(|n| *n != 8) { assert_eq!(decode(&vec![1; n]), None, "{n}バイト"); }
}

#[test]
fn 四バイトに入らない数は誤りにする() {
    assert_eq!(encode(4294967296, 1), None);
    assert_eq!(encode(1, 4294967296), None);
}
