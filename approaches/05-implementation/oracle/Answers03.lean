import Answers

/-! アプローチ3で人が答えた場面を、そのまま正解にする。仕様は通さない。 -/

open Common Confirm

def word : Given → String
  | .value _ v => v
  | .num _ n => toString n

def main : IO Unit := do
  for (_, as) in answers do
    for a in as do
      IO.println s!"返品 {" ".intercalate (a.given.map word)} => {a.out}"
