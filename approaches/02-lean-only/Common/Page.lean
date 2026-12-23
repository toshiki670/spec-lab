import Lean.Data.Html
import Common.Check

/-!
【共通】設計書のHTMLと、Leanとの対応グラフ。

表示する項目には `from_` で元の行番号を付ける。対応グラフは、できあがったHTMLから
この印を集めて描くので、別に手書きする対応表はない。
-/

open Lean

namespace Common

private def el (tag : String) (children : List Html) (cls : String := "") : Html :=
  .element tag (if cls.isEmpty then #[] else #[("class", cls)]) (.seq children.toArray)

/-- 元になったLeanの行番号を付ける。空なら共通テンプレートが元。 -/
private def from_ (lines : List Nat) (label : String) : Html → Html
  | .element t as c =>
    .element t (as ++ #[("data-line", " ".intercalate (lines.eraseDups.map toString)), ("data-label", label)]) c
  | h => h

private def Design.outcome (d : Design) (name : String) : Html :=
  match d.outcomes.find? (·.name == name) with
  | some o => el "td" [.text s!"{o.mark} {name}"] "out"
  | none => el "td" [.text name] "out"

/-- 範囲の数字を表示している観点の行。数を変えると、この行の表示も変わる。 -/
private def Design.numberLines (d : Design) (r : Rule) : List Nat :=
  (d.axes.zip (d.cells r)).filterMap fun (a, cell) => match a.values with
    | .number .. => if cell == "問わない" then none else some a.line
    | _ => none

private def Design.table (d : Design) (name : String) (rows : List (List Nat × List String × String)) : Html :=
  el "table" [
    el "thead" [from_ (d.axes.map (·.line)) s!"{name}の列名" <|
      el "tr" ((d.axes.map (·.name) ++ ["結論"]).map fun h => el "th" [.text h])],
    el "tbody" <| rows.zipIdx.map fun ((lines, cells, out), i) => from_ lines s!"{name} {i + 1}" <|
      el "tr" (cells.map (fun c => el "td" [.text c]) ++ [d.outcome out])]

private def block (title lead : String) (body : Html) (cls : String := "") : Html :=
  el "section" [from_ [] "見出し" (el "h2" [.text title]), el "p" [.text lead], body] cls

private def problemBlock (ps : List Problem) (kind : Kind) (title lead : String) : List Html :=
  let ps := ps.filter (·.kind == kind)
  if ps.isEmpty then [] else [block title lead (cls := "alert") <| el "ol" <| ps.zipIdx.map fun (p, i) =>
    from_ p.lines s!"{title} {i + 1}" <| el "li" ([el "strong" [.text p.text]]
      ++ p.detail.map fun t => el "div" [.text t])]

/-- 設計書の本文。`hidden` は、表示されていない行。 -/
def Design.body (d : Design) (hidden : List Nat := []) : List Html :=
  let ps := d.problems
  let ok := ps.isEmpty && hidden.isEmpty
  let status := if ok then "検査に合格しています。" else
    s!"検査に合格していません。問題が{ps.length}件、このページに表示されていない行が{hidden.length}行あります。"
  [from_ [d.title.line] "題名" (el "h1" [.text d.title.text]),
   from_ [d.subject.line] "説明" (el "p" [.text s!"{d.subject.text}を決める設計です。"]),
   from_ (d.outcomes.map (·.line)) "結論の種類" <| el "p" [.text <|
     "結論は、" ++ "、".intercalate (d.outcomes.map fun o => s!"「{o.mark} {o.name}」") ++ "のいずれかです。"],
   from_ [] "検査結果" (el "p" [.text status] (if ok then "pass" else "fail"))]
  ++ problemBlock ps .mistake "書き方の誤り" "書き足しや修正が必要な行です。"
  ++ problemBlock ps .undecided "未決事項" "結論が1つに決まっていない場合です。"
  ++ problemBlock ps .violation "違反" "不変条件か適用例に反しています。"
  ++ [block "判定ルール" "結論を決める条件です。" <| d.table "判定ルール" <|
        d.rules.map fun r => (r.line :: d.numberLines r, d.cells r "（未記入）", r.out),
      block "不変条件" "判定ルールを変更しても、常に成り立たなければならない条件です。" <| d.table "不変条件" <|
        d.invariants.map fun r => (r.line :: d.numberLines r, d.cells r, r.out),
      block "適用例" "判定ルールを具体的な値に当てはめた例です。" <| d.table "適用例" <|
        d.samples.map fun s => ([s.line], d.axes.map (fun a =>
          ((s.given.find? (·.axis == a.name)).map (·.label d)).getD "（未記入）"), s.out)]

/-! ## 対応グラフ -/

private partial def plain : Html → String
  | .text t => t
  | .raw _ => ""
  | .element _ _ c => plain c
  | .seq hs => " ".intercalate ((hs.toList.map plain).filter (!·.isEmpty))

private structure Item where
  lines : List Nat
  label : String
  text : String

/-- HTMLに付けた印を集め、項目ごとに番号を振る。 -/
private def collect (body : List Html) : Html × Array Item :=
  (Html.rewritePostM (m := StateM (Array Item)) (fun h => do
    let .element t as c := h | return h
    let some lines := as.toList.lookup "data-line" | return h
    let n := (← get).size
    let item := { lines := (lines.splitOn " ").filterMap String.toNat?
                  label := (as.toList.lookup "data-label").getD "", text := plain c }
    modify (·.push item)
    return .element t (as.push ("id", s!"item{n}")) c) (.seq body.toArray)).run #[]

/-- 設計に書いた項目の行。 -/
def Design.lines (d : Design) : List Nat :=
  [d.title.line, d.subject.line] ++ d.outcomes.map (·.line) ++ d.axes.map (·.line)
    ++ d.rules.map (·.line) ++ d.invariants.map (·.line) ++ d.samples.map (·.line)

/-- Leanに書いたのに、HTMLのどこにも出ていない行。 -/
def Design.hidden (d : Design) : List Nat :=
  let shown := (collect d.body).2.toList.flatMap (·.lines)
  d.lines.filter (!shown.contains ·)

private def Design.graph (d : Design) (source : Array String) (items : Array Item) : Html :=
  let lines := d.lines.eraseDups.mergeSort
  let row := 48
  let height := row * max (lines.length + 1) items.size
  let mid (i n : Nat) := i * height / n + height / n / 2
  let leftY (i : Nat) := mid i (lines.length + 1)
  let rightY (i : Nat) := mid i items.size
  let node (side : String) (y : Nat) (key : String) (href : Option String) (small big : String) : Html :=
    .element (if href.isSome then "a" else "div")
      (#[("class", s!"node {side}"), ("style", s!"top:{y - 20}px"), ("data-key", key), ("title", big)]
        ++ (href.map fun h => ("href", h)).toArray)
      (.seq #[el "small" [.text small], el "span" [.text big]])
  let left := (lines.zipIdx.map fun (l, i) =>
      node (if d.hidden.contains l then "left hidden" else "left") (leftY i) s!"L{l}" none
        s!"個別・{l}行目" ((source[l - 1]?.getD "").trimAscii.toString))
    ++ [node "left common" (leftY lines.length) "L0" none "共通" "Common/Page.lean"]
  let right := items.toList.zipIdx.map fun (it, i) =>
    node "right" (rightY i) s!"H{i}" (some s!"#item{i}") it.label it.text
  let edges := items.toList.zipIdx.flatMap fun (it, i) =>
    (if it.lines.isEmpty then [0] else it.lines).map fun l =>
      let y := leftY (if l == 0 then lines.length else lines.idxOf l)
      Html.element "path" #[("d", s!"M0 {y} C50 {y} 50 {rightY i} 100 {rightY i}"),
        ("data-a", s!"L{l}"), ("data-b", s!"H{i}"), ("class", if l == 0 then "common" else "")] .empty
  Html.element "details" #[("open", "")] <| .seq #[
    el "summary" [.text "Leanとの対応"],
    el "p" [.text s!"左がDesigns/{d.module}.leanに書いた行、右がこのページの表示です。項目に触れると、つながる相手だけが残ります。右の項目を押すと、その場所へ移動します。"],
    el "div" (cls := "scroll") [Html.element "div" #[("class", "graph"), ("style", s!"height:{height}px")] <| .seq <|
      (left ++ right ++ [Html.element "svg" #[("viewBox", s!"0 0 100 {height}"), ("preserveAspectRatio", "none")]
        (.seq edges.toArray)]).toArray]]

private def css : String := "
body{margin:0 auto;max-width:48rem;padding:1.5rem 1rem;color:#1f2933;background:#fff;font:16px/1.8 system-ui,sans-serif}
h1{font-size:1.6rem;margin:0}h1~p{margin:0}h2{font-size:1.2rem;margin:0}section,details{margin-top:2rem}section>p{margin:0 0 .5rem;color:#52606d}
table{border-collapse:collapse;width:100%}th,td{text-align:left;padding:.5rem .3rem;border-bottom:1px solid #d5dbe1}
th{font-size:.8rem;color:#52606d}.out,.pass,.fail{font-weight:600}.pass{color:#0b6b3a}.fail{color:#a61b1b}
.alert{border:2px solid #a61b1b;border-radius:8px;padding:1rem}
:target{background:#fff3c4}
summary{font-size:1.2rem;font-weight:700;cursor:pointer}
.scroll{overflow-x:auto}.graph{position:relative;min-width:40rem}
.graph svg{position:absolute;left:42%;width:16%;height:100%}
.graph path{fill:none;stroke:#3b6fb6;stroke-width:1.5;vector-effect:non-scaling-stroke}.graph path.common{stroke:#9aa5b1}
.node{position:absolute;box-sizing:border-box;width:42%;height:40px;padding:2px 8px;border:1px solid #3b6fb6;border-radius:4px;line-height:1.3;color:inherit;text-decoration:none;background:#fff}
.node.right{right:0;border-color:#9aa5b1}.node.common{border-color:#9aa5b1;background:#f0f2f5}.node.hidden{border-color:#a61b1b;background:#fdecec}
.node small{display:block;font-size:11px;color:#52606d}.node span{display:block;font-size:13px;white-space:nowrap;overflow:hidden;text-overflow:ellipsis}
.graph.on .node:not(.hit),.graph.on path:not(.hit){opacity:.12}
@media(max-width:30rem){td{font-size:.85rem}th{font-size:.7rem}}
"

private def js : String := "
const g=document.querySelector('.graph'),ps=[...g.querySelectorAll('path')],ns=[...g.querySelectorAll('.node')];
const show=k=>{const s=new Set([k]);ps.forEach(p=>{const h=p.dataset.a===k||p.dataset.b===k;p.classList.toggle('hit',h);if(h){s.add(p.dataset.a);s.add(p.dataset.b)}});
ns.forEach(n=>n.classList.toggle('hit',s.has(n.dataset.key)));g.classList.add('on')};
ns.forEach(n=>{n.tabIndex=0;for(const e of ['mouseenter','focus','click'])n.addEventListener(e,()=>show(n.dataset.key));
for(const e of ['mouseleave','blur'])n.addEventListener(e,()=>g.classList.remove('on'))});
"

/-- 1つの設計のHTML。`source` は設計のLeanファイルの各行。 -/
def Design.page (d : Design) (source : Array String) : String :=
  let (body, items) := collect (d.body d.hidden)
  "<!DOCTYPE html>\n" ++ Html.render (.element "html" #[("lang", "ja")] (.seq #[
    el "head" [.element "meta" #[("charset", "utf-8")] .empty,
      .element "meta" #[("name", "viewport"), ("content", "width=device-width, initial-scale=1")] .empty,
      el "title" [.text d.title.text], el "style" [.raw css]],
    el "body" [body, d.graph source items, el "script" [.raw js]]])) ++ "\n"

end Common
