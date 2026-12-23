import Common.Check
import Designs

/-! アプローチ2の設計から、入力と正解の組を作る。 -/

open Common

/-- 数は、境目の2倍までを全部と、桁あふれを起こしやすい大きな数。 -/
def numbers (bs : List Band) : List Nat :=
  let top := (bs.filterMap (·.upTo)).foldl max 0
  List.range (2 * top + 2) ++ [100, 365, 1000, 65535, 65536, 2147483647, 2147483648, 4294967295, 4294967296]

def inputs : List Axis → List (List Given)
  | [] => [[]]
  | a :: rest =>
    let here := match a.values with
      | .choice vs => vs.map (Given.value a.name)
      | .number _ bs => (numbers bs).map (Given.num a.name)
    here.flatMap fun g => (inputs rest).map (g :: ·)

def word : Given → String
  | .value _ v => v
  | .num _ n => toString n

def main : IO Unit := do
  for (name, d) in [("返品", ReturnPolicy.design), ("投稿", PostPermission.design)] do
    for input in inputs d.axes do
      let out := ((d.toCase input).bind d.decide).getD "未決"
      IO.println s!"{name} {" ".intercalate (input.map word)} => {out}"
