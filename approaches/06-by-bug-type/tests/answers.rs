//! 種類6：人の意図。`answers.txt` に残した答えと、実装の答えを比べる。

#[test]
fn 人の答えと同じ() {
    let wrong: Vec<_> = include_str!("../answers.txt").lines()
        .filter_map(|line| line.split_once(" => "))
        .filter_map(|(scene, want)| {
            let got = std::panic::catch_unwind(|| shop::words::answer(scene)).unwrap_or("異常終了".into());
            (got != want).then(|| format!("{scene}：人の答えは「{want}」、実装は「{got}」"))
        })
        .collect();
    assert!(wrong.is_empty(), "\n{}", wrong.join("\n"));
}
