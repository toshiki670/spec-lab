import Lean

/-!
本文の表と文を、Leanの定義と定理として読む決まり。

表や文の意味はここで1回だけ決める。設計書の側には、同じ内容のLeanを書かない。
-/

open Lean Elab Command

namespace Forms

/-- 本文の言葉を、そのままLeanの名前にする。誤りは、その言葉がある行に出る。 -/
def word (at_ : Syntax) (text : String) (pre : Name := .anonymous) : Ident :=
  mkIdentFrom at_ (.str pre text)

/-! ## 権限表

見出しは「操作、役割…、注文の状態」。役割の種類 `Role` も、この見出しから作る。
マス目は、○（できる）、－（できない）、自分の注文（自分の注文だけできる）のどれか。
行が足りない、重なっている、知らない言葉がある、のどれでもコンパイルが止まる。
-/

/-- 権限で決めること。`Act` にあればそれを、なければ状態を変える操作 `Op` として読む。 -/
def act (at_ : Syntax) (text : String) : CommandElabM Term := do
  if (← getEnv).contains ((← getCurrNamespace) ++ `Act ++ .mkSimple text) then `($(word at_ text `Act))
  else `($(mkIdent `Act.«操作») $(word at_ text `Op))

syntax "rights_table " ident "[" ("[" str,*,? "]"),*,? "]" : command

elab_rules : command
  | `(rights_table $name [ $[[ $rows,* ]],* ]) => do
    let rows : Array (Array StrLit) := rows.map (·.getElems)
    let some head := rows[0]? | throwErrorAt name "表に行がありません。"
    unless head.size ≥ 3 && head[0]!.getString == "操作" && head.back!.getString == "注文の状態" do
      throwErrorAt name "権限表の見出しは「操作、役割…、注文の状態」と書いてください。"
    let roles := head.extract 1 (head.size - 1)
    let ctors ← roles.mapM fun (r : StrLit) => `(Parser.Command.ctor| | $(word r r.getString):ident)
    elabCommand (← `(inductive $(mkIdent `Role) where $ctors* deriving $(mkIdent ``DecidableEq):ident))
    let own := mkIdent `own
    let state := mkIdent `state
    let mut alts := #[]
    for row in rows.extract 1 rows.size do
      unless row.size == head.size do throwErrorAt ((row[0]?.map (·.raw)).getD name.raw) "マス目の数が見出しと違います。"
      let states := row.back!
      let inState : Term ← if states.getString == "すべて" then `(true) else
        (states.getString.splitOn "、").foldlM (init := ← `(false)) fun t s =>
          `($t || $state == $(word states s `State))
      for (role, cell) in roles.zip (row.extract 1 (row.size - 1)) do
        let can : Term ← match cell.getString with
          | "○" => `(true)
          | "－" => `(false)
          | "自分の注文" => `($own)
          | c => throwErrorAt cell "「{c}」は読めません。○、－、自分の注文のどれかを書いてください。"
        alts := alts.push (← `(Parser.Term.matchAltExpr|
          | $(← act row[0]! row[0]!.getString), $(word role role.getString `Role) => $can && $inState))
    withRef name do
      elabCommand (← `(def $name (role : $(mkIdent `Role)) ($own : Bool) ($state : $(mkIdent `State))
          (act : $(mkIdent `Act)) : Bool := match act, role with $alts:matchAlt*))

/-! ## 文の形

「 」の中だけを入れ替えられる。形が登録されていない文は、コンパイルが止まる。
証明は、役割・状態・操作の全部の組み合わせを調べて自動で行う。
-/

open Lean.Parser.Tactic in
/-- 全部の組み合わせを調べる。 -/
def proof (acts : Bool) : CommandElabM (TSyntax ``tacticSeq) := do
  let names := [`allowed, `rights, `next].map mkIdent
  let (a, r, n) := (names[0]!, names[1]!, names[2]!)
  let finish ← `(tactic| first
    | (cases hown : (id == owner) <;> cases role <;> cases state <;> simp_all [$a:ident, $r:ident, $n:ident]; done)
    | fail "この文を証明できません。")
  if acts then `(tacticSeq| intro ⟨id, role⟩ ⟨owner, state⟩ act; cases act <;> (try (rename_i op; cases op)) <;> $finish)
  else `(tacticSeq| intro ⟨id, role⟩ ⟨owner, state⟩; $finish)

elab "claim " text:str : command => do
  let parts := text.getString.splitOn "「"
  let words := (parts.drop 1).map fun p => (p.splitOn "」").headD ""
  let shape := parts.headD "" ++ String.join ((parts.drop 1).map fun p =>
    "「」" ++ "」".intercalate ((p.splitOn "」").drop 1))
  let allowed := mkIdent `allowed
  let next := mkIdent `next
  let (prop, acts) : Term × Bool ← match shape, words with
    | "「」ができるのは、「」だけである。", [a, r] =>
      pure (← `(∀ u o, $allowed u o $(← act text a) = true → u.role = $(word text r `Role)), false)
    | "「」は、他人の注文には何もできない。", [r] =>
      pure (← `(∀ u o act, u.role = $(word text r `Role) → u.id ≠ o.owner → $allowed u o act = false), true)
    | "許す操作は、状態遷移でも必ず受け付けられる。", [] =>
      pure (← `(∀ u o op, $allowed u o ($(mkIdent `Act.«操作») op) = true → ($next o.state op).isSome = true), true)
    | "何かができる人は、その注文に「」もできる。", [a] =>
      pure (← `(∀ u o act, $allowed u o act = true → $allowed u o $(← act text a) = true), true)
    | _, _ => throwErrorAt text "この文の形は、Forms.lean に登録されていません。"
  let name := mkIdentFrom text (`_root_ ++ .mkSimple text.getString)
  withRef text do elabCommand (← `(theorem $name : $prop := by $(← proof acts)))

end Forms
