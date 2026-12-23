import Lean.Data.Html
import ReturnPolicy.Spec

/-! 原本からHTMLを作る。検査に落ちても、問題を載せて作る。 -/

open Lean

namespace ReturnPolicy

private def el (tag : String) (children : List Html) (cls : String := "") : Html :=
  .element tag (if cls.isEmpty then #[] else #[("class", cls)]) (.seq children.toArray)

private def table (rows : List (List String × Verdict)) : Html :=
  el "table" [
    el "thead" [el "tr" (["商品の状態", "商品の種類", "受取からの日数", "結論"].map fun h => el "th" [.text h])],
    el "tbody" (rows.map fun (cells, v) => el "tr" (cells.map (fun c => el "td" [.text c])
      ++ [el "td" [.text ((if v == .accept then "○ " else "× ") ++ v.label)]
        (if v == .accept then "yes" else "no")]))]

private def block (title lead : String) (body : Html) (cls : String := "") : Html :=
  el "section" [el "h2" [.text title], el "p" [.text lead], body] cls

private def Spec.question (s : Spec) (c : Case) : Html :=
  let rules := s.matching c
  el "li" [el "strong" [.text s!"{s.caseLabel c}の場合、どうしますか？"],
    if rules.isEmpty then el "p" [.text "当てはまる判定ルールがありません。"] else
      el "div" [el "p" [.text "当てはまる判定ルールの結論が食い違っています。"],
        el "ul" (rules.map fun r => el "li" [.text (sentence (s.ruleCells r) r.verdict)])]]

private def css : String := "
body{margin:0 auto;max-width:44rem;padding:1.5rem 1rem;color:#1f2933;background:#fff;font:16px/1.8 system-ui,sans-serif}
h1{font-size:1.6rem}h2{font-size:1.2rem;margin:0}section{margin-top:2rem}section>p{margin:0 0 .5rem;color:#52606d}
table{border-collapse:collapse;width:100%}th,td{text-align:left;padding:.5rem .3rem;border-bottom:1px solid #d5dbe1}
th{font-size:.8rem;color:#52606d}.yes{color:#0b6b3a;font-weight:600}.no{color:#a61b1b;font-weight:600}
.alert{border:2px solid #a61b1b;border-radius:8px;padding:1rem}.alert p{margin:0}
@media(max-width:30rem){td{font-size:.85rem}th{font-size:.7rem}}
"

def Spec.page (s : Spec) : String :=
  let asks := s.openCases
  let bad := s.violations
  let status := if asks.isEmpty && bad.isEmpty then "検査に合格しています。"
    else s!"検査に合格していません。未決事項が{asks.length}件、違反が{bad.length}件あります。"
  let body := [el "h1" [.text s.title], el "p" [.text status]]
    ++ (if asks.isEmpty then [] else
      [block "未決事項" "結論が1つに決まっていない場合です。" (el "ol" (asks.map s.question)) "alert"])
    ++ (if bad.isEmpty then [] else
      [block "違反" "不変条件か適用例に反しています。" (el "ul" (bad.map fun b => el "li" [.text b])) "alert"])
    ++ [block "判定ルール" "返品できるかどうかを決める条件です。"
        (table (s.rules.map fun r => (s.ruleCells r, r.verdict))),
      block "不変条件" "判定ルールを変更しても、常に成り立たなければならない条件です。"
        (table (s.invariants.map fun i => (s.invariantCells i, i.verdict))),
      block "適用例" "判定ルールを実際の日数に当てはめた例です。"
        (table (s.examples.map fun e => ([e.quality.label, e.kind.label, s!"{e.days}日"], e.verdict)))]
  "<!DOCTYPE html>\n" ++ Html.render (.element "html" #[("lang", "ja")] (.seq #[
    el "head" [.element "meta" #[("charset", "utf-8")] .empty,
      .element "meta" #[("name", "viewport"), ("content", "width=device-width, initial-scale=1")] .empty,
      el "title" [.text s.title], el "style" [.raw css]],
    el "body" body])) ++ "\n"

end ReturnPolicy

def main : IO Unit :=
  IO.FS.writeFile "spec.html" ReturnPolicy.spec.page
