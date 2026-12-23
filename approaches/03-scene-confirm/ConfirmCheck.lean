import Lean
import Confirm.Proof
import Topics
import Answers

/-! 【共通】意図を確かめ終えていなければ、または仕様が回答に反していれば、コンパイルを止める。 -/

open Lean Elab Command Confirm

run_cmd
  for t in topics do
    for p in t.problems (answersFor t) do
      logError m!"【{t.title}】{p}"

/- 見落としがないことの証明が、省略（`sorry`）などに頼っていれば止める。 -/
run_cmd
  for a in ← liftCoreM (collectAxioms ``scenes_complete) do
    unless [``propext, ``Classical.choice, ``Quot.sound].contains a do
      logError m!"証明が {a} に頼っています。"
