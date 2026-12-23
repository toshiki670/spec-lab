import Docs.Permission
import Docs.Price
import Docs.Stock
import Docs.PaymentNotice

/-! アプローチ4の設計書のLeanを動かして、入力と正解の組を作る。`table` を付けると、Rustの部品を作る。 -/

open Shop

def roles : List (String × Role) := [("購入者", .«購入者»), ("店員", .«店員»), ("管理者", .«管理者»)]
def states : List (String × State) :=
  [("受付", .«受付»), ("支払済", .«支払済»), ("発送済", .«発送済»), ("取消", .«取消»), ("返金済", .«返金済»)]
def ops : List (String × Op) :=
  [("支払う", .«支払う»), ("発送する", .«発送する»), ("取り消す", .«取り消す»), ("返金する", .«返金する»)]
def acts : List (String × Act) := ("見る", .«見る») :: ops.map fun (n, o) => (n, .«操作» o)

/- 設計書に役割・状態・操作が増えて、上の一覧に足し忘れたら止まる。 -/
example (r : Role) : r ∈ roles.map (·.2) := by cases r <;> simp [roles]
example (s : State) : s ∈ states.map (·.2) := by cases s <;> simp [states]
example (o : Op) : o ∈ ops.map (·.2) := by cases o <;> simp [ops]

def stateName : Option State → String
  | none => "拒否"
  | some s => ((states.find? (·.2 == s)).map (·.1)).getD "？"

/-- 人が注文に何かをしたあとの状態。見るだけなら変わらない。 -/
def perform (u : User) (o : Order) (act : Act) : Option State :=
  if allowed u o act then match act with
    | .«見る» => some o.state
    | .«操作» op => next o.state op
  else none

/-- 長さが `n` 以下の、操作のすべての並び。 -/
def sequences : Nat → List (List (String × Op))
  | 0 => [[]]
  | n + 1 => [] :: ops.flatMap fun op => (sequences n).map (op :: ·)

def pick (xs : List α) (default : α) : IO α := return xs.getD (← IO.rand 0 (xs.length - 1)) default

def amount : IO Nat := do
  match ← IO.rand 0 3 with
  | 0 => IO.rand 0 20
  | 1 => IO.rand 0 1000
  | 2 => IO.rand 0 100000
  | _ => IO.rand 0 10000000

def hex (bytes : List Nat) : String :=
  let digit (n : Nat) := (Nat.digitChar n).toString
  if bytes.isEmpty then "空" else String.join (bytes.map fun b => digit (b / 16) ++ digit (b % 16))

def noticeText : Option Notice → String
  | none => "誤り"
  | some m => s!"{m.order} {m.amount}"

def cases : IO Unit := do
  -- 権限：全部の組み合わせ
  for (r, role) in roles do for (s, state) in states do for (a, act) in acts do for owner in [1, 2] do
    IO.println s!"操作 {r} 1 {owner} {s} {a} => {stateName (perform ⟨1, role⟩ ⟨owner, state⟩ act)}"
  -- 状態遷移：受付から5回まで、ほかの状態から3回までの、全部の並び
  for (s, state) in states do
    for seq in sequences (if s == "受付" then 5 else 3) do
      IO.println s!"遷移 {" ".intercalate (s :: seq.map (·.1))} => {stateName (run state (seq.map (·.2)))}"
  -- 金額：割引率の全部と、無作為な注文
  for rate in List.range 101 do
    for items in [[Item.mk 1980 2, ⟨500, 1⟩], [⟨1, 1⟩], [⟨9999999, 999⟩], [⟨105, 1⟩, ⟨15, 1⟩]] do
      let words := items.map fun i => s!"{i.price}x{i.count}"
      IO.println s!"支払額 {rate} {" ".intercalate words} => {payment (subtotal items) rate}"
  for _ in List.range 3000 do
    let rate ← IO.rand 0 100
    let items ← (List.range (← IO.rand 0 4)).mapM fun _ => return Item.mk (← amount) (← IO.rand 0 99)
    let words := items.map fun i => s!"{i.price}x{i.count}"
    IO.println s!"支払額 {" ".intercalate (toString rate :: words)} => {payment (subtotal items) rate}"
  for _ in List.range 1000 do
    let paid ← amount
    let requests ← (List.range (← IO.rand 0 6)).mapM fun _ => IO.rand 0 (paid / 2 + 1)
    IO.println s!"返金 {" ".intercalate ((paid :: requests).map toString)} => {requests.foldl (refund paid) 0}"
  -- 在庫：無作為な操作の並び
  for _ in List.range 2000 do
    let ms ← (List.range (← IO.rand 0 12)).mapM fun _ => do
      let n ← IO.rand 0 12
      pick [(s!"入荷:{n}", Move.receive n), (s!"引当:{n}", .reserve n), (s!"戻し:{n}", .release n), (s!"出荷:{n}", .ship n)]
        ("入荷:0", .receive 0)
    let s := (ms.map (·.2)).foldl move {}
    IO.println s!"{" ".intercalate ("在庫" :: ms.map (·.1))} => {s.onHand} {s.reserved} {s.shipped}"
  -- 通知：桁の境目の全部の組み合わせと、無作為な並び
  let edges := [0, 1, 255, 256, 65535, 65536, 16777215, 16777216, 4294967295, 4294967296, 4294967297, 1099511627776]
  for order in edges do for amount in edges do
    IO.println s!"通知変換 {order} {amount} => {((encode ⟨order, amount⟩).map hex).getD "誤り"}"
  for i in List.range 500 do
    let bytes ← (List.range (if i < 60 then i % 12 else 8)).mapM fun _ => IO.rand 0 255
    IO.println s!"通知読取 {hex bytes} => {noticeText (decode bytes)}"
  for (sign, ok) in [("正", true), ("誤", false)] do for (s, state) in states do
    for (order, amount) in [(7, 4415), (7, 4414), (8, 4415), (0, 0)] do
      for cut in [0, 1] do
        let bytes := ((encode ⟨order, amount⟩).getD []).drop cut
        let out := receive (fun _ _ => ok) ⟨7, 4415⟩ bytes [] state
        IO.println s!"通知受取 {sign} 7 4415 {s} {hex bytes} => {stateName (some out)}"

def table : IO Unit := do
  IO.println "// 設計書から自動で作ったファイル。手で直さない（check.sh が毎回作り直す）。\n"
  IO.println "use crate::shop::{Act, Op, Role, State};\n"
  IO.println "pub fn allowed(role: Role, own: bool, state: State, act: Act) -> bool {\n    match (role, own, state, act) {"
  for (r, role) in roles do for own in [true, false] do for (s, state) in states do for (a, act) in acts do
    let actText := if a == "見る" then "Act::見る" else s!"Act::操作(Op::{a})"
    IO.println s!"        (Role::{r}, {own}, State::{s}, {actText}) => {rights role own state act},"
  IO.println "    }\n}\n\npub fn next(state: State, op: Op) -> Option<State> {\n    match (state, op) {"
  for (s, state) in states do for (o, op) in ops do
    let out := match next state op with
      | none => "None"
      | some t => s!"Some(State::{stateName (some t)})"
    IO.println s!"        (State::{s}, Op::{o}) => {out},"
  IO.println "    }\n}"

def main (args : List String) : IO Unit := do
  if args == ["table"] then table else
    IO.setRandSeed ((args.head?.bind (·.toNat?)).getD 1)
    cases
