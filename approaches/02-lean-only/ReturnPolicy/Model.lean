/-! 仕様に書ける項目と、検査の方法。 -/

namespace ReturnPolicy

inductive Quality where | good | defective
  deriving BEq
inductive Kind where | regular | sale
  deriving BEq
inductive Period where | within | over
  deriving BEq
inductive Verdict where | accept | reject
  deriving BEq

def Quality.all : List Quality := [.good, .defective]
def Kind.all : List Kind := [.regular, .sale]
def Period.all : List Period := [.within, .over]

/-! 値を足して上の一覧に書き忘れると、ここでコンパイルが止まる。 -/
theorem Quality.all_complete (x : Quality) : x ∈ Quality.all := by cases x <;> simp [Quality.all]
theorem Kind.all_complete (x : Kind) : x ∈ Kind.all := by cases x <;> simp [Kind.all]
theorem Period.all_complete (x : Period) : x ∈ Period.all := by cases x <;> simp [Period.all]

/-- 判断が分かれうる場合の1つ。 -/
structure Case where
  quality : Quality
  kind : Kind
  period : Period

def allCases : List Case :=
  Quality.all.flatMap fun q => Kind.all.flatMap fun k => Period.all.map fun p => ⟨q, k, p⟩

/-- 判定ルール。当てはまる値をすべて書く。後から足した値には及ばず、未決事項になる。 -/
structure Rule where
  quality : List Quality
  kind : List Kind
  period : List Period
  verdict : Verdict

/-- 不変条件。書かない観点は「問わない」。後から足した値にも及ぶ。 -/
structure Invariant where
  quality : Option Quality := none
  kind : Option Kind := none
  period : Option Period := none
  verdict : Verdict

/-- 適用例。日数を実際の数で書くので、期限の変更に気づける。 -/
structure Example where
  quality : Quality
  kind : Kind
  days : Nat
  verdict : Verdict

structure Spec where
  title : String
  /-- この日数までが期限内。 -/
  limit : Nat
  rules : List Rule
  invariants : List Invariant
  examples : List Example

/-! ## 画面に出す言葉 -/

def Quality.label : Quality → String
  | .good => "良品" | .defective => "不良品"
def Kind.label : Kind → String
  | .regular => "通常品" | .sale => "セール品"
def Verdict.label : Verdict → String
  | .accept => "返品できる" | .reject => "返品できない"
def Spec.periodLabel (s : Spec) : Period → String
  | .within => s!"{s.limit}日以内" | .over => s!"{s.limit + 1}日以上"

def Spec.caseLabel (s : Spec) (c : Case) : String :=
  s!"{c.quality.label}・{c.kind.label}・{s.periodLabel c.period}"

/-- 全部の値が書いてあれば「問わない」と表す。 -/
def pick {α : Type} [BEq α] (all xs : List α) (label : α → String) : String :=
  if all.all xs.contains then "問わない" else "、".intercalate (xs.map label)

/-- 表の1行。順に、商品の状態、種類、日数。 -/
def Spec.ruleCells (s : Spec) (r : Rule) : List String :=
  [pick Quality.all r.quality Quality.label, pick Kind.all r.kind Kind.label,
   pick Period.all r.period s.periodLabel]

def Spec.invariantCells (s : Spec) (i : Invariant) : List String :=
  [(i.quality.map Quality.label).getD "問わない", (i.kind.map Kind.label).getD "問わない",
   (i.period.map s.periodLabel).getD "問わない"]

/-- 表の行を1文にする。 -/
def sentence (cells : List String) (v : Verdict) : String :=
  let cond := cells.filter (· != "問わない")
  let cond := if cond.isEmpty then "すべての場合" else "・".intercalate cond
  s!"{cond} → {v.label}"

/-! ## 検査 -/

def Spec.matching (s : Spec) (c : Case) : List Rule :=
  s.rules.filter fun r =>
    r.quality.contains c.quality && r.kind.contains c.kind && r.period.contains c.period

/-- 結論が1つに決まるときだけ、その結論を返す。 -/
def Spec.decide (s : Spec) (c : Case) : Option Verdict :=
  match s.matching c with
  | [] => none
  | r :: rs => if rs.all (·.verdict == r.verdict) then some r.verdict else none

/-- 未決事項。漏れ（当てはまるルールがない）か矛盾（結論が食い違う）。 -/
def Spec.openCases (s : Spec) : List Case :=
  allCases.filter fun c => (s.decide c).isNone

/-- 決まった結論のうち、不変条件か適用例に反するもの。 -/
def Spec.violations (s : Spec) : List String :=
  let invariants := s.invariants.flatMap fun i => allCases.filterMap fun c => do
    guard (i.quality.all (· == c.quality) && i.kind.all (· == c.kind) && i.period.all (· == c.period))
    let v ← s.decide c
    guard (v != i.verdict)
    return s!"不変条件「{sentence (s.invariantCells i) i.verdict}」に反して、{s.caseLabel c}は「{v.label}」になっています。"
  let examples := s.examples.filterMap fun e => do
    let v ← s.decide ⟨e.quality, e.kind, if e.days ≤ s.limit then .within else .over⟩
    guard (v != e.verdict)
    return s!"適用例「{e.quality.label}・{e.kind.label}・{e.days}日 → {e.verdict.label}」に反して、「{v.label}」になっています。"
  invariants ++ examples

end ReturnPolicy
