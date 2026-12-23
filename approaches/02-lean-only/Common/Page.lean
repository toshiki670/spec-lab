import Lean.Data.Html
import Common.Check

/-!
【共通】設計書のHTML。

HTMLは、Lean公式の記法 `html%{ }` で書く。`{ }` の中はLeanの式、`{... }` は並びの展開。
表示する項目には `src` で元の行番号を付ける。この印は、表示漏れの検査と `Common/Trace.lean` で使い、
設計書のHTMLには出さない。
-/

open Lean

namespace Common

/-- 元になったLeanの行番号の印。行番号が空なら、共通テンプレートが元。 -/
private def src (lines : List Nat) (label : String) : Array (String × String) :=
  #[("data-line", " ".intercalate (lines.eraseDups.map toString)), ("data-label", label)]

private def Design.outcome (d : Design) (name : String) : String :=
  match d.outcomes.find? (·.name == name) with
  | some o => s!"{o.mark} {name}"
  | none => name

/-- 範囲の数字を表示している観点の行。数を変えると、この行の表示も変わる。 -/
private def Design.numberLines (d : Design) (r : Rule) : List Nat :=
  (d.axes.zip (d.cells r)).filterMap fun (a, cell) => match a.values with
    | .number .. => if cell == "問わない" then none else some a.line
    | _ => none

def headerCells (names : List String) : List Html :=
  names.map fun (name : String) => html%{<th>{name}</th>}

def bodyCells (texts : List String) : List Html :=
  texts.map fun (text : String) => html%{<td>{text}</td>}

private def Design.table (d : Design) (name : String) (rows : List (List Nat × List String × String)) : Html :=
  let body : List Html := rows.zipIdx.map fun ((lines, texts, out), i) => html%{
    <tr {... src lines s!"{name} {i + 1}"}>
      {... bodyCells texts}
      <td class="out">{d.outcome out}</td>
    </tr>}
  html%{
    <table>
      <thead>
        <tr {... src (d.axes.map (·.line)) s!"{name}の列名"}>
          {... headerCells (d.axes.map (·.name) ++ ["結論"])}
        </tr>
      </thead>
      <tbody>{... body}</tbody>
    </table>}

private def block (title lead : String) (body : Html) (attrs : Array (String × String) := #[]) : Html :=
  html%{
    <section {... attrs}>
      <h2 {... src [] "見出し"}>{title}</h2>
      <p>{lead}</p>
      {body}
    </section>}

private def problemBlock (ps : List Problem) (kind : Kind) (title lead : String) : Html :=
  let ps := ps.filter (·.kind == kind)
  let items : List Html := ps.zipIdx.map fun (p, i) =>
    let detail : List Html := p.detail.map fun (text : String) => html%{<div>{text}</div>}
    html%{<li {... src p.lines s!"{title} {i + 1}"}><strong>{p.text}</strong>{... detail}</li>}
  if ps.isEmpty then .empty else
    block title lead (html%{<ol>{... items}</ol>}) #[("class", "alert")]

/-- 設計書の本文。`hidden` は、表示されていない行。 -/
def Design.body (d : Design) (hidden : List Nat := []) : Html :=
  let ps := d.problems
  let ok := ps.isEmpty && hidden.isEmpty
  let status := if ok then "検査に合格しています。" else
    s!"検査に合格していません。問題が{ps.length + hidden.length}件あります。"
  let outcomes := "、".intercalate (d.outcomes.map fun o => s!"「{o.mark} {o.name}」")
  let hiddenNote : Html := if hidden.isEmpty then .empty else
    html%{<p class="fail">{s!"このページに表示されていない内容が{hidden.length}件あります。"}</p>}
  let ruleRows := d.rules.map fun r => (r.line :: d.numberLines r, d.cells r "（未記入）", r.out)
  let invariantRows := d.invariants.map fun r => (r.line :: d.numberLines r, d.cells r, r.out)
  let sampleRows := d.samples.map fun s => ([s.line], d.axes.map (fun a =>
    ((s.given.find? (·.axis == a.name)).map (·.label d)).getD "（未記入）"), s.out)
  html%{
    <h1 {... src [d.title.line] "題名"}>{d.title.text}</h1>
    <p {... src [d.subject.line] "説明"}>{s!"{d.subject.text}を決める設計です。"}</p>
    <p {... src (d.outcomes.map (·.line)) "結論の種類"}>{s!"結論は、{outcomes}のいずれかです。"}</p>
    <p class={if ok then "pass" else "fail"} {... src [] "検査結果"}>{status}</p>
    {hiddenNote}
    {problemBlock ps .mistake "書き方の誤り" "書き足しや修正が必要な行です。"}
    {problemBlock ps .undecided "未決事項" "結論が1つに決まっていない場合です。"}
    {problemBlock ps .violation "違反" "不変条件か適用例に反しています。"}
    {block "判定ルール" "結論を決める条件です。" (d.table "判定ルール" ruleRows)}
    {block "不変条件" "判定ルールを変更しても、常に成り立たなければならない条件です。"
      (d.table "不変条件" invariantRows)}
    {block "適用例" "判定ルールを具体的な値に当てはめた例です。" (d.table "適用例" sampleRows)}}

/-! ## 元の行番号の印を集める -/

partial def plain : Html → String
  | .text t => t
  | .raw _ => ""
  | .element _ _ c => plain c
  | .seq hs => " ".intercalate ((hs.toList.map plain).filter (!·.isEmpty))

structure Item where
  lines : List Nat
  label : String
  text : String

/-- 印の付いた項目を集め、印を外したHTMLとともに返す。 -/
def collect (body : Html) : Html × Array Item :=
  (Html.rewritePostM (m := StateM (Array Item)) (fun h => do
    let .element t as c := h | return h
    let some lines := as.toList.lookup "data-line" | return h
    modify (·.push { lines := (lines.splitOn " ").filterMap String.toNat?
                     label := (as.toList.lookup "data-label").getD "", text := plain c })
    return .element t (as.filter (!·.1.startsWith "data-")) c) body).run #[]

/-- 設計に書いた項目の行。 -/
def Design.lines (d : Design) : List Nat :=
  [d.title.line, d.subject.line] ++ d.outcomes.map (·.line) ++ d.axes.map (·.line)
    ++ d.rules.map (·.line) ++ d.invariants.map (·.line) ++ d.samples.map (·.line)

/-- Leanに書いたのに、HTMLのどこにも出ていない行。 -/
def Design.hidden (d : Design) : List Nat :=
  let shown := (collect d.body).2.toList.flatMap (·.lines)
  d.lines.filter (!shown.contains ·)

def css : String := "
body{margin:0 auto;max-width:48rem;padding:1.5rem 1rem;color:#1f2933;background:#fff;font:16px/1.8 system-ui,sans-serif}
h1{font-size:1.6rem;margin:0}h1~p{margin:0}h2{font-size:1.2rem;margin:0}section{margin-top:2rem}section>p{margin:0 0 .5rem;color:#52606d}
table{border-collapse:collapse;width:100%}th,td{text-align:left;padding:.5rem .3rem;border-bottom:1px solid #d5dbe1}
th{font-size:.8rem;color:#52606d}.out,.pass,.fail{font-weight:600}.pass{color:#0b6b3a}.fail{color:#a61b1b}
.alert{border:2px solid #a61b1b;border-radius:8px;padding:1rem}
@media(max-width:30rem){td{font-size:.85rem}th{font-size:.7rem}}
"

/-- 1ページ分のHTML。CSSは記号を変換してはいけないので `raw` にする。 -/
def htmlFile (title style : String) (body : Html) : String :=
  let page := html%{
    <html lang="ja">
      <head>
        <meta charset="utf-8"/>
        <meta name="viewport" content="width=device-width, initial-scale=1"/>
        <title>{title}</title>
        <style>{Html.raw style}</style>
      </head>
      <body>{body}</body>
    </html>}
  "<!DOCTYPE html>\n" ++ page.render ++ "\n"

/-- 1つの設計書のHTML。 -/
def Design.page (d : Design) : String :=
  htmlFile d.title.text css (collect (d.body d.hidden)).1

end Common
