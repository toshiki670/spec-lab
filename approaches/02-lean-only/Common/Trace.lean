import Common.Page
import Common.Proof

/-!
【共通】仕組みがどう働いたかを見る資料。設計書には含めない。

件数、場合ごとの判定、対応グラフは、検査とHTMLに使ったものと同じデータから作る。
-/

open Lean

namespace Common

private def Design.graph (d : Design) (source : Array String) (items : Array Item) : Html :=
  let lines := d.lines.eraseDups.mergeSort
  let row := 48
  let height := row * max (lines.length + 1) items.size
  let mid (i n : Nat) := i * height / n + height / n / 2
  let leftY (i : Nat) := mid i (lines.length + 1)
  let rightY (i : Nat) := mid i items.size
  let node (side : String) (y : Nat) (key : String) (small big : String) : Html :=
    html%{
      <div class={s!"node {side}"} style={s!"top:{y - 20}px"} data-key={key} title={big}>
        <small>{small}</small><span>{big}</span>
      </div>}
  let left := (lines.zipIdx.map fun (l, i) =>
      node (if d.hidden.contains l then "left hidden" else "left") (leftY i) s!"L{l}"
        s!"個別・{l}行目" ((source[l - 1]?.getD "").trimAscii.toString))
    ++ [node "left common" (leftY lines.length) "L0" "共通" "Common/Page.lean"]
  let right := items.toList.zipIdx.map fun (it, i) =>
    node "right" (rightY i) s!"H{i}" it.label it.text
  let edges : List Html := items.toList.zipIdx.flatMap fun (it, i) =>
    (if it.lines.isEmpty then [0] else it.lines).map fun l =>
      let y := leftY (if l == 0 then lines.length else lines.idxOf l)
      html%{
        <path d={s!"M0 {y} C50 {y} 50 {rightY i} 100 {rightY i}"} data-a={s!"L{l}"} data-b={s!"H{i}"}
          class={if l == 0 then "common" else ""}></path>}
  html%{
    <div class="scroll">
      <div class="graph" style={s!"height:{height}px"}>
        {... left}
        {... right}
        <svg viewBox={s!"0 0 100 {height}"} preserveAspectRatio="none">{... edges}</svg>
      </div>
    </div>}

private def simpleTable (heads : List String) (rows : List (List String)) : Html :=
  let body : List Html := rows.map fun r => html%{<tr>{... bodyCells r}</tr>}
  html%{
    <table>
      <thead><tr>{... headerCells heads}</tr></thead>
      <tbody>{... body}</tbody>
    </table>}

private def lineList (ls : List Nat) : String :=
  if ls.isEmpty then "なし" else "、".intercalate (ls.map toString) ++ "行目"

/-- 段階ごとに、何が何をして、この設計ではどうなったか。 -/
private def Design.stages (d : Design) : Html :=
  let count (k : Kind) := (d.problems.filter (·.kind == k)).length
  let stopped := !d.mistakes.isEmpty
  let result (k : Kind) (what : String) :=
    if stopped && k != .mistake then "書き方の誤りがあるため未実施" else s!"{what}、問題{count k}件"
  let covered := (d.invariants.map fun i => (d.cases.filter i.covers).length).sum
  simpleTable ["段階", "種類", "行うこと", "この設計での結果"] [
    ["1. 原本", "データ", s!"Designs/{d.module}.leanに設計を書く", s!"{d.lines.length}項目"],
    ["2. 書き方の検査", "プログラム", "書き忘れ、書き間違い、境目の適用例の不足を探す", result .mistake s!"{d.lines.length}項目"],
    ["3. 場合の列挙", "プログラム", "観点の値を、すべて組み合わせる",
      " × ".intercalate (d.axes.map fun a => toString a.valueNames.length) ++ s!" = {d.cases.length}通り"],
    ["4. 漏れと矛盾の検査", "プログラム", "各場合の結論が、1つに決まるかを調べる", result .undecided s!"{d.cases.length}通り"],
    ["5. 不変条件と適用例の検査", "プログラム", "決まった結論が、それらに反しないかを調べる",
      result .violation s!"不変条件は延べ{covered}通り、適用例は{d.samples.length}件"],
    ["6. 証明", "定理証明", "2〜5に問題がなければ、どんな入力でも約束が守られると証明する",
      if d.problems.isEmpty then "成立" else "問題があるため不成立"],
    ["7. 設計書", "プログラム", s!"同じ原本からhtml/{d.module}.htmlを作る",
      if d.hidden.isEmpty then "すべての項目を表示" else s!"{d.hidden.length}項目が表示されていない"]]

private def Design.caseTable (d : Design) : Html :=
  simpleTable ["場合", "当てはまった判定ルール", "結論", "確かめた不変条件"] <| d.cases.map fun c =>
    [d.caseLabel c, lineList ((d.matching c).map (·.line)), (d.decide c).getD "決まらない",
     lineList ((d.invariants.filter (·.covers c)).map (·.line))]

/-- 定理の名前は、実在しないとコンパイルできない書き方にしてある。 -/
private def theorems : Html :=
  simpleTable ["約束", "Leanでの名前"] [
    ["具体的な値をどう入れても、結論が必ず1つに決まる", toString ``Design.Sound.decided],
    ["具体的な値をどう入れても、不変条件が必ず成り立つ", toString ``Design.Sound.invariant],
    ["どんなに大きな数も、必ずどれかの区分に入る", toString ``Design.Sound.number],
    ["検査に合格した設計なら、上の3つがすべて成り立つ", toString ``Design.sound]]

private def js : String := "
const g=document.querySelector('.graph'),ps=[...g.querySelectorAll('path')],ns=[...g.querySelectorAll('.node')];
const show=k=>{const s=new Set([k]);ps.forEach(p=>{const h=p.dataset.a===k||p.dataset.b===k;p.classList.toggle('hit',h);if(h){s.add(p.dataset.a);s.add(p.dataset.b)}});
ns.forEach(n=>n.classList.toggle('hit',s.has(n.dataset.key)));g.classList.add('on')};
ns.forEach(n=>{n.tabIndex=0;for(const e of ['mouseenter','focus','click'])n.addEventListener(e,()=>show(n.dataset.key));
for(const e of ['mouseleave','blur'])n.addEventListener(e,()=>g.classList.remove('on'))});
"

private def traceCss : String := css ++ "
body{max-width:60rem}td{vertical-align:top}
.scroll{overflow-x:auto}.graph{position:relative;min-width:40rem}
.graph svg{position:absolute;left:42%;width:16%;height:100%}
.graph path{fill:none;stroke:#3b6fb6;stroke-width:1.5;vector-effect:non-scaling-stroke}.graph path.common{stroke:#9aa5b1}
.node{position:absolute;box-sizing:border-box;width:42%;height:40px;padding:2px 8px;border:1px solid #3b6fb6;border-radius:4px;line-height:1.3;color:inherit;text-decoration:none;background:#fff}
.node.right{right:0;border-color:#9aa5b1}.node.common{border-color:#9aa5b1;background:#f0f2f5}.node.hidden{border-color:#a61b1b;background:#fdecec}
.node small{display:block;font-size:11px;color:#52606d}.node span{display:block;font-size:13px;white-space:nowrap;overflow:hidden;text-overflow:ellipsis}
.graph.on .node:not(.hit),.graph.on path:not(.hit){opacity:.12}
"

private def part (title lead : String) (body : Html) : Html :=
  html%{
    <section>
      <h2>{title}</h2>
      <p>{lead}</p>
      {body}
    </section>}

/-- `source` は設計のLeanファイルの各行。 -/
def Design.trace (d : Design) (source : Array String) : String :=
  let items := (collect (d.body d.hidden)).2
  let file := s!"Designs/{d.module}.lean"
  htmlFile s!"{d.title.text}の仕組み" traceCss <| html%{
    <h1>{s!"{d.title.text}：仕組みの確認"}</h1>
    <p>設計書がどう検査され、どう作られたかを見る資料です。設計書の一部ではありません。</p>
    {part "処理の流れ" "原本から設計書までの段階です。" d.stages}
    {part "場合ごとの判定" s!"どの行が結論を決めたかを示します。行は{file}のものです。" d.caseTable}
    {part "証明していること" "「すべての場合」は有限個ですが、実際の日数などに上限はありません。その間を証明で埋めます。証明はCommon/Proof.leanにあります。" theorems}
    {part "Leanと設計書の対応" s!"左が{file}の行、右が設計書の表示です。項目に触れると、つながる相手だけが残ります。"
      (d.graph source items)}
    <script>{Html.raw js}</script>}

end Common
