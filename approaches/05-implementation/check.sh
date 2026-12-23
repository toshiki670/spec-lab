#!/usr/bin/env bash
# 実装が仕様どおりかを、02～04の仕様に正解を出させて調べる。
#   bash check.sh                  このフォルダのRust実装を調べる
#   bash check.sh <コマンド> ...    別の実装を調べる（1行受け取り、1行答えるプログラム）
#   SEED=2 bash check.sh           無作為に作る入力を変える
set -euo pipefail
cd "$(dirname "$0")"
here=$PWD; work=$here/.work; mkdir -p "$work"

# 正解を作る。仕様そのものが不合格なら、ここで止まる。
oracle() { # <アプローチのフォルダ> <正解を作るLean> <出力先> [引数]
  if (cd "../$1" && lake env lean --run "$here/oracle/$2.lean" ${4:-}) > "$work/new" 2>&1; then mv "$work/new" "$3"
  else tail -n 15 "$work/new"; echo "oracle/$2.lean で正解を作れません。仕様に増えた言葉を足してください。"; exit 1; fi
}
(cd ../02-lean-only && lake build) > "$work/log" 2>&1 || { cat "$work/log"; echo "02の仕様が不合格です。"; exit 1; }
(cd ../03-scene-confirm && lake build Answers) > "$work/log" 2>&1 || { cat "$work/log"; exit 1; }
(cd ../04-html-source && lake run verify) > "$work/log" 2>&1 || { cat "$work/log"; echo "04の設計書が不合格です。"; exit 1; }
oracle 02-lean-only Spec02 "$work/02"
oracle 03-scene-confirm Answers03 "$work/03"
oracle 04-html-source Spec04 "$work/04" "${SEED:-1}"

failed=0
compare() { # <見出し> <正解> <実装のコマンド...>
  local title=$1 cases=$2; shift 2
  sed 's/ => .*//' "$cases" | "$@" 2> /dev/null > "$work/actual" || true
  if awk -v title="$title" '
    NR == FNR { actual[FNR] = $0; next }
    { i = index($0, " => "); input = substr($0, 1, i - 1); want = substr($0, i + 4); n++
      if (actual[FNR] != want) { if (++bad <= 3) shown = shown "\n   " input "：正解は「" want "」、実装は「" actual[FNR] "」" } }
    END { if (n == 0) { print "× " title "：入力がありません"; exit 1 }
          if (bad) { print "× " title "：" n "件のうち" bad "件が違います" shown; exit 1 }
          print "○ " title "：" n "件すべて一致" }' "$work/actual" "$cases"
  then :; else failed=1; fi
}

if [ $# -gt 0 ]; then
  impl=("$@")
else
  oracle 04-html-source Spec04 impl/src/from_docs.rs table
  cargo build -q --manifest-path impl/Cargo.toml
  cargo build -q --manifest-path impl/Cargo.toml --features shared --target-dir impl/target/shared
  impl=(impl/target/debug/shop)
fi
compare "02 判断の表" "$work/02" "${impl[@]}"
compare "03 人の回答" "$work/03" "${impl[@]}"
compare "04 設計書" "$work/04" "${impl[@]}"
if [ $# -eq 0 ]; then
  compare "04 設計書（権限と状態遷移は、設計書から作った部品を使う）" "$work/04" impl/target/shared/debug/shop
fi
exit $failed
