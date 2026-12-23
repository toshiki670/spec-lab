import Common.Check

/-! 【共通】案を見分ける場面を作り、回答と照らし合わせる。設計の型は、アプローチ2のものを使う。 -/

namespace Confirm
open Common

deriving instance BEq for Given

/-- 仕様の1つの読み方、または変更前後のどちらか。 -/
structure Candidate where
  name : String
  design : Design

/-- 人の回答。 -/
structure Answer where
  given : List Given
  out : String

/-- 確かめたいこと1件。 -/
structure Topic where
  /-- HTMLのファイル名。 -/
  file : String
  title : String
  /-- もとの言葉。案はここから作る。 -/
  source : String
  /-- 場面の文。`{観点の名前}` に具体的な値が入る。 -/
  scene : String
  candidates : List Candidate
  /-- 案が割れる場面を全部聞くか。`false` なら、見分けるのに足りる分だけ聞く。 -/
  askAll : Bool := false
  /-- 今使っている仕様。回答に反していれば止める。 -/
  current : Option Design := none

/-! ## 場面を作る -/

/-- 具体的な値を入れたときの結論。 -/
def answer (d : Design) (input : List Given) : Option String := (d.toCase input).bind d.decide

/-- どれかの案が、その観点の境目にしている数。 -/
def cuts (ds : List Design) (axis : String) : List Nat :=
  ds.flatMap fun d => d.axes.flatMap fun a => match a.values with
    | .number _ bs => if a.name == axis then bs.filterMap (·.upTo) else []
    | .choice _ => []

/-- 調べる数。境目ごとに、その数と次の数。 -/
def points (cuts : List Nat) : List Nat :=
  if cuts.isEmpty then [0] else (cuts.flatMap fun n => [n, n + 1]).eraseDups.mergeSort

def options (ds : List Design) (a : Axis) : List Given :=
  match a.values with
  | .choice vs => vs.map (.value a.name)
  | .number .. => (points (cuts ds a.name)).map (.num a.name)

def scenesOf (ds : List Design) : List Axis → List (List Given)
  | [] => [[]]
  | a :: rest => (options ds a).flatMap fun g => (scenesOf ds rest).map (g :: ·)

def Topic.designs (t : Topic) : List Design := t.candidates.map (·.design)
def Topic.axes (t : Topic) : List Axis := (t.designs.head?.map (·.axes)).getD []

/-- 比べる場面の全部。これで足りることは `Confirm/Proof.lean` で証明する。 -/
def Topic.scenes (t : Topic) : List (List Given) := scenesOf t.designs t.axes

def Topic.results (t : Topic) (s : List Given) : List (Option String) := t.designs.map (answer · s)

/-- どの案でも同じ結論になるか。 -/
def Topic.agreed (t : Topic) (s : List Given) : Bool := (t.results s).eraseDups.length ≤ 1

/-! ## 聞く場面を選ぶ -/

abbrev Pair := Candidate × Candidate

def pairs : List Candidate → List Pair
  | [] => []
  | c :: cs => cs.map (c, ·) ++ pairs cs

def splits (s : List Given) (p : Pair) : Bool := answer p.1.design s != answer p.2.design s

/-- まだ見分けられていない案の組を、一番多く見分ける場面から順に選ぶ。 -/
def choose (scenes : List (List Given)) : Nat → List Pair → List (List Given)
  | 0, _ => []
  | fuel + 1, ps =>
    let score (s : List Given) := (ps.filter (splits s)).length
    match scenes.foldl (init := none) (fun best s => match best with
        | none => some s
        | some b => if score b < score s then some s else some b) with
    | none => []
    | some s => if score s == 0 then [] else s :: choose scenes fuel (ps.filter (!splits s ·))

/-- 質問にする場面。 -/
def Topic.questions (t : Topic) : List (List Given) :=
  if t.askAll then t.scenes.filter (!t.agreed ·)
  else choose t.scenes t.candidates.length (pairs t.candidates)

/-- どの案でも同じ結論なので、まとめて確かめる場面。 -/
def Topic.shared (t : Topic) : List (List Given) := t.scenes.filter t.agreed

/-! ## 言葉にする -/

def label (d : Design) (s : List Given) : String := "・".intercalate (s.map (·.label d))

def Topic.sentence (t : Topic) (s : List Given) : String :=
  match t.designs.head? with
  | none => ""
  | some d => s.foldl (fun text g => text.replace ("{" ++ g.axis ++ "}") (g.label d)) t.scene

/-! ## 検査 -/

def consistent (d : Design) (as : List Answer) : Bool :=
  as.all fun a => answer d a.given == some a.out

/-- 回答と合う案。 -/
def Topic.survivors (t : Topic) (as : List Answer) : List Candidate :=
  t.candidates.filter (consistent ·.design as)

/-- 案の書き方の誤り。 -/
def Topic.mistakes (t : Topic) : List String :=
  let shape (d : Design) := d.axes.map fun a => (a.name, match a.values with
    | .choice vs => vs
    | .number .. => [])
  (if t.candidates.length < 2 then ["案が2つ以上必要です。"] else [])
  ++ (t.axes.filter fun a => !t.scene.contains ("{" ++ a.name ++ "}")).map
      (s!"場面の文に、観点「{·.name}」が入っていません。")
  ++ (t.candidates.filter fun c => shape c.design != (t.designs.head?.map shape).getD []).map
      (s!"「{·.name}」の観点が、ほかの案とそろっていません。")
  ++ (t.candidates.flatMap fun c => (t.scenes.filter fun s => (answer c.design s).isNone).map fun s =>
      s!"「{c.name}」は、{label c.design s}の結論が1つに決まっていません。")
  ++ ((pairs t.candidates).filter fun p => t.scenes.all (!splits · p)).map fun p =>
      s!"「{p.1.name}」と「{p.2.name}」は、どんな場面でも同じ結論です。"

/-- すべての問題。空なら、意図を確かめ終えている。 -/
def Topic.problems (t : Topic) (as : List Answer) : List String :=
  let mistakes := t.mistakes
  if !mistakes.isEmpty then mistakes else
    let missing := (t.questions ++ t.shared).filter fun s => !as.any (·.given == s)
    let left := t.survivors as
    (if missing.isEmpty then [] else [s!"未回答の場面が{missing.length}件あります。"])
    ++ (if missing.isEmpty && left.isEmpty then ["どの案も、回答と合いません。"] else [])
    ++ match t.current with
      | none => []
      | some d => (as.filter fun a => answer d a.given != some a.out).map fun a =>
          s!"今の仕様が回答に反しています。{label d a.given}は、回答では「{a.out}」、今の仕様では「{(answer d a.given).getD "決まらない"}」です。"

end Confirm
