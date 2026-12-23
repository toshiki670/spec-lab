import Common.Page
import Common.Proof
import Designs

/-! 【共通】問題が1つでもあれば、コンパイルを止める。 -/

open Lean Elab Command Common

/- 人が読めるように、問題を1件ずつ表示する。 -/
run_cmd
  for d in designs do
    for p in d.problems do
      logError m!"Designs/{d.module}.lean {"、".intercalate (p.lines.eraseDups.map toString)}行目: {p.text}"
    for l in d.hidden do
      logError m!"Designs/{d.module}.lean {l}行目: HTMLのどこにも表示されていません。"

/-- すべての設計が検査に合格していることを、Leanの証明として確かめる。 -/
theorem all_pass : ∀ d ∈ designs, d.problems.isEmpty = true := by decide +kernel

/-- すべての設計が、どんな入力でも約束を守る。 -/
theorem all_sound : ∀ d ∈ designs, d.Sound :=
  fun d h => Design.sound (List.isEmpty_iff.mp (all_pass d h))

/- 証明の省略（`sorry`）など、Lean標準の公理以外に頼っていれば止める。 -/
run_cmd
  for a in ← liftCoreM (collectAxioms ``all_sound) do
    unless [``propext, ``Classical.choice, ``Quot.sound].contains a do
      logError m!"証明が {a} に頼っています。"
