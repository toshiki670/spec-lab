import Lean

/-! 【共通】設計に書ける項目。特定の設計の言葉は書かない。 -/

namespace Common

/-- 数の区分。`upTo` はこの区分に入る最大の数。最後の区分だけ `none`（上限なし）。 -/
structure Band where
  name : String
  upTo : Option Nat

inductive Values where
  | choice (values : List String)
  | number (unit : String) (bands : List Band)

/-- 観点。表の列になる。 -/
structure Axis where
  line : Nat
  name : String
  values : Values

/-- 条件。1つの観点について、当てはまる値を並べる。 -/
structure Cond where
  axis : String
  values : List String

def Axis.is (a : Axis) (values : List String) : Cond := ⟨a.name, values⟩

/-- 判定ルールと不変条件。
判定ルールは全部の観点と値を書く。後から足した値には及ばず、未決事項になる。
不変条件は書かない観点を「問わない」とみなし、後から足した値にも及ぶ。 -/
structure Rule where
  line : Nat
  conds : List Cond
  out : String

inductive Given where
  | value (axis value : String)
  | num (axis : String) (n : Nat)

def Axis.eq (a : Axis) (value : String) : Given := .value a.name value
def Axis.num (a : Axis) (n : Nat) : Given := .num a.name n

/-- 適用例。数は実際の値で書くので、境目の変更に気づける。 -/
structure Sample where
  line : Nat
  given : List Given
  out : String

/-- 結論。`mark` は画面に付ける印。 -/
structure Outcome where
  line : Nat
  name : String
  mark : String

structure Text where
  line : Nat
  text : String

/-! ## 書いた行の番号を記録する書き方 -/

open Lean Elab Term in
elab "line%" : term => do
  let some pos := (← getRef).getPos? | throwError "行番号が分かりません"
  return mkNatLit ((← getFileMap).toPosition pos).line

open Lean Elab Term in
elab "module%" : term => return mkStrLit (← getEnv).mainModule.getString!

macro "text%" t:term : term => `(Text.mk line% $t)
macro "choice%" n:term:max v:term:max : term => `(Axis.mk line% $n (Values.choice $v))
macro "number%" n:term:max u:term:max b:term:max : term => `(Axis.mk line% $n (Values.number $u $b))
macro "outcome%" n:term:max m:term:max : term => `(Outcome.mk line% $n $m)
macro "rule%" c:term:max " => " o:term : term => `(Rule.mk line% $c $o)
macro "sample%" g:term:max " => " o:term : term => `(Sample.mk line% $g $o)

/-- 1つの設計。 -/
structure Design where
  title : Text
  /-- 何を決める設計か。「〜かどうか」のように書く。 -/
  subject : Text
  outcomes : List Outcome
  axes : List Axis
  rules : List Rule
  invariants : List Rule
  samples : List Sample
  /-- 書いてあるファイルの名前。自動で入る。 -/
  module : String := by exact module%

end Common
