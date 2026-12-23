import Common.Model

/-! 【共通】検査。問題は、原因となった行の番号を付けて返す。 -/

namespace Common

inductive Kind where
  | mistake | undecided | violation
  deriving BEq

structure Problem where
  kind : Kind
  text : String
  detail : List String := []
  /-- 原因となった行。 -/
  lines : List Nat

def Axis.valueNames (a : Axis) : List String :=
  match a.values with
  | .choice vs => vs
  | .number _ bs => bs.map (·.name)

/-- 場合の1つ。観点の順に、値が1つずつ並ぶ。 -/
abbrev Case := List (String × String)

def casesOf : List Axis → List Case
  | [] => [[]]
  | a :: rest => a.valueNames.flatMap fun v => (casesOf rest).map ((a.name, v) :: ·)

def Design.cases (d : Design) : List Case := casesOf d.axes

def Rule.covers (r : Rule) (c : Case) : Bool :=
  r.conds.all fun k => (c.lookup k.axis).any k.values.contains

def Design.matching (d : Design) (c : Case) : List Rule := d.rules.filter (·.covers c)

/-- 結論が1つに決まるときだけ、その結論を返す。 -/
def Design.decide (d : Design) (c : Case) : Option String :=
  match d.matching c with
  | [] => none
  | r :: rs => if rs.all (·.out == r.out) then some r.out else none

/-- 画面に出す値の名前。数の区分には範囲を付ける。 -/
def Axis.label (a : Axis) (value : String) : String :=
  match a.values with
  | .choice _ => value
  | .number unit bands => go unit none bands
where
  go (unit : String) (prev : Option Nat) : List Band → String
    | [] => value
    | b :: bs =>
      if b.name != value then go unit b.upTo bs else
        let range := match prev, b.upTo with
          | none, some hi => s!"{hi}{unit}まで"
          | some lo, some hi => s!"{lo + 1}{unit}から{hi}{unit}まで"
          | some lo, none => s!"{lo + 1}{unit}以上"
          | none, none => "すべて"
        s!"{value}（{range}）"

def Design.caseLabel (d : Design) (c : Case) : String :=
  "・".intercalate <| d.axes.filterMap fun a => (c.lookup a.name).map a.label

/-- 表の1行。観点ごとの表示。全部の値に当てはまれば「問わない」。
`missing` は、書いていない観点の表示。 -/
def Design.cells (d : Design) (r : Rule) (missing := "問わない") : List String :=
  d.axes.map fun a => match r.conds.find? (·.axis == a.name) with
    | none => missing
    | some k => if a.valueNames.all k.values.contains then "問わない"
      else "、".intercalate (k.values.map a.label)

def Design.sentence (d : Design) (r : Rule) : String :=
  let cond := (d.cells r).filter (· != "問わない")
  let cond := if cond.isEmpty then "すべての場合" else "・".intercalate cond
  s!"{cond} → {r.out}"

def Given.axis : Given → String
  | .value a _ | .num a _ => a

def Given.label (d : Design) : Given → String
  | .value _ v => v
  | .num a n => match d.axes.find? (·.name == a) with
    | some { values := .number unit _, .. } => s!"{n}{unit}"
    | _ => s!"{n}"

/-- 適用例の1項目が、どの値に当たるか。書き方が誤っていれば `none`。 -/
def Given.resolve (a : Axis) : Given → Option String
  | .value _ v => match a.values with
    | .choice vs => if vs.contains v then some v else none
    | .number .. => none
  | .num _ n => match a.values with
    | .choice _ => none
    | .number _ bs => (bs.find? fun b => b.upTo.all (n ≤ ·)).map (·.name)

def caseOf (input : List Given) : List Axis → Option Case
  | [] => some []
  | a :: rest =>
    match (input.find? (·.axis == a.name)).bind (·.resolve a), caseOf input rest with
    | some v, some c => some ((a.name, v) :: c)
    | _, _ => none

/-- 具体的な値の組が、どの場合に当たるか。 -/
def Design.toCase (d : Design) (input : List Given) : Option Case := caseOf input d.axes

private def duplicated (xs : List String) : Bool := xs.eraseDups.length != xs.length

/-- 書き方の誤り。観点や値を足したとき、書き足しが必要な行もここで分かる。 -/
def Design.mistakes (d : Design) : List Problem :=
  let at_ (line : Nat) (text : String) : Problem := { kind := .mistake, text, lines := [line] }
  let out (line : Nat) (o : String) :=
    if d.outcomes.any (·.name == o) then [] else [at_ line s!"結論「{o}」は登録されていません。"]
  let conds (r : Rule) := r.conds.flatMap fun k => match d.axes.find? (·.name == k.axis) with
    | none => [at_ r.line s!"観点「{k.axis}」は登録されていません。"]
    | some a => (if k.values.isEmpty then [at_ r.line s!"「{k.axis}」の値が空です。"] else [])
      ++ (k.values.filter (!a.valueNames.contains ·)).map fun v =>
        at_ r.line s!"「{k.axis}」に「{v}」という値はありません。"
  let axes := d.axes.flatMap fun a =>
    (if a.valueNames.isEmpty || duplicated a.valueNames then
      [at_ a.line s!"観点「{a.name}」の値が、空か重複しています。"] else [])
    ++ match a.values with
      | .choice _ => []
      | .number unit bs =>
        let ups := bs.dropLast.map (·.upTo)
        let nums := ups.filterMap id
        (if ups.any (·.isNone) || (bs.getLast?.bind (·.upTo)).isSome
            || (nums.zip (nums.drop 1)).any fun (x, y) => y ≤ x then
          [at_ a.line s!"観点「{a.name}」の区分は、小さい順に並べ、最後だけ上限なしにしてください。"] else [])
        ++ (nums.flatMap fun n => [n, n + 1]).filterMap fun n =>
          if d.samples.any (·.given.any fun g => match g with
              | .num x m => x == a.name && m == n
              | _ => false) then none
          else some (at_ a.line s!"「{a.name}」が境目の{n}{unit}になる適用例がありません。")
  let rules := d.rules.flatMap fun r => conds r ++ out r.line r.out ++
    d.axes.filterMap fun a => if (r.conds.filter (·.axis == a.name)).length == 1 then none
      else some (at_ r.line s!"判定ルールに、観点「{a.name}」をちょうど1回書いてください。")
  let invariants := if d.invariants.isEmpty then [at_ d.title.line "不変条件が1つもありません。"]
    else d.invariants.flatMap fun r => conds r ++ out r.line r.out
  let samples := d.samples.flatMap fun s => out s.line s.out ++
    if (d.toCase s.given).isSome && s.given.length == d.axes.length then []
    else [at_ s.line "適用例に、すべての観点を正しい値で1回ずつ書いてください。"]
  (if duplicated (d.axes.map (·.name)) then [at_ d.title.line "観点の名前が重複しています。"] else [])
    ++ axes ++ rules ++ invariants ++ samples

/-- すべての問題。空なら合格。書き方の誤りがあれば、先にそれだけを返す。 -/
def Design.problems (d : Design) : List Problem :=
  let mistakes := d.mistakes
  if !mistakes.isEmpty then mistakes else
    let undecided := d.cases.filterMap fun c =>
      if (d.decide c).isSome then none else
        let rs := d.matching c
        some { kind := .undecided
               text := s!"{d.caseLabel c}の場合、どうしますか？"
               detail := if rs.isEmpty then ["当てはまる判定ルールがありません。"]
                 else "次の判定ルールの結論が食い違っています。" :: rs.map d.sentence
               -- 漏れには原因のルールがないので、その場合を生んだ観点の行を示す
               lines := (if rs.isEmpty then d.axes.map (·.line) else rs.map (·.line)) }
    let invariants := d.invariants.flatMap fun i => d.cases.filterMap fun c => do
      guard (i.covers c)
      let o ← d.decide c
      guard (o != i.out)
      return { kind := .violation, lines := i.line :: (d.matching c).map (·.line)
               text := s!"不変条件「{d.sentence i}」に反して、{d.caseLabel c}は「{o}」になっています。" }
    let samples := d.samples.filterMap fun s => do
      let c ← d.toCase s.given
      let o ← d.decide c
      guard (o != s.out)
      let given := "・".intercalate (s.given.map (·.label d))
      return { kind := .violation, lines := s.line :: (d.matching c).map (·.line)
               text := s!"適用例「{given} → {s.out}」に反して、「{o}」になっています。" }
    undecided ++ invariants ++ samples

end Common
