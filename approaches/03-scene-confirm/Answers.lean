import Confirm.Model

/-!
【人の回答】確認画面で答えた内容を記録する。

AIはこのファイルを推測で埋めない。人が答えたものだけを書く。
-/

open Common Confirm

def answers : List (String × List Answer) := [
  ("ReturnPolicy", [
  ]),
  ("ReturnPolicyChange", [
    { given := [.value "商品の状態" "良品", .value "商品の種類" "通常品", .num "受取からの日数" 31], out := "返品できる" },
    { given := [.value "商品の状態" "良品", .value "商品の種類" "通常品", .num "受取からの日数" 60], out := "返品できる" },
    { given := [.value "商品の状態" "良品", .value "商品の種類" "通常品", .num "受取からの日数" 30], out := "返品できる" },
    { given := [.value "商品の状態" "良品", .value "商品の種類" "通常品", .num "受取からの日数" 61], out := "返品できない" },
    { given := [.value "商品の状態" "良品", .value "商品の種類" "セール品", .num "受取からの日数" 30], out := "返品できない" },
    { given := [.value "商品の状態" "良品", .value "商品の種類" "セール品", .num "受取からの日数" 31], out := "返品できない" },
    { given := [.value "商品の状態" "良品", .value "商品の種類" "セール品", .num "受取からの日数" 60], out := "返品できない" },
    { given := [.value "商品の状態" "良品", .value "商品の種類" "セール品", .num "受取からの日数" 61], out := "返品できない" },
    { given := [.value "商品の状態" "不良品", .value "商品の種類" "通常品", .num "受取からの日数" 30], out := "返品できる" },
    { given := [.value "商品の状態" "不良品", .value "商品の種類" "通常品", .num "受取からの日数" 31], out := "返品できる" },
    { given := [.value "商品の状態" "不良品", .value "商品の種類" "通常品", .num "受取からの日数" 60], out := "返品できる" },
    { given := [.value "商品の状態" "不良品", .value "商品の種類" "通常品", .num "受取からの日数" 61], out := "返品できる" },
    { given := [.value "商品の状態" "不良品", .value "商品の種類" "セール品", .num "受取からの日数" 30], out := "返品できる" },
    { given := [.value "商品の状態" "不良品", .value "商品の種類" "セール品", .num "受取からの日数" 31], out := "返品できる" },
    { given := [.value "商品の状態" "不良品", .value "商品の種類" "セール品", .num "受取からの日数" 60], out := "返品できる" },
    { given := [.value "商品の状態" "不良品", .value "商品の種類" "セール品", .num "受取からの日数" 61], out := "返品できる" }])]

def answersFor (t : Topic) : List Answer := (answers.lookup t.file).getD []
