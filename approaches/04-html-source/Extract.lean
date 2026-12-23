/-!
docs/ の全設計書から、Leanのコードブロックと、本文が参照する定理の名前を取り出す。

HTMLの行番号を保つため、コード以外の行は空行にする。
画面に見えないもの（コメントの中）は取り出さない。
-/

structure Found where
  code : String := ""
  blocks : Nat := 0
  /-- 参照された定理と、その行。 -/
  refs : Array (String × Nat) := #[]
  errors : Array (Nat × String) := #[]

def entities : List (String × Char) := [("lt", '<'), ("gt", '>'), ("amp", '&'), ("quot", '"'), ("#39", '\'')]

/-- 目印の直前までと、目印より後ろ。目印がなければ `none`。 -/
partial def upTo (mark : List Char) (text : List Char) : Option (List Char × List Char) :=
  go [] text
where
  go (seen : List Char) (rest : List Char) : Option (List Char × List Char) :=
    if mark.isPrefixOf rest then some (seen.reverse, rest.drop mark.length)
    else match rest with
      | [] => none
      | c :: cs => go (c :: seen) cs

def lines (cs : List Char) : Nat := cs.count '\n'
def blank (cs : List Char) : String := String.ofList (cs.filter (· == '\n'))

/-- コードブロックの中を、画面に見えるとおりの文字に戻す。 -/
partial def unescape (line : Nat) : List Char → Except (Nat × String) (List Char)
  | [] => .ok []
  | '<' :: _ => .error (line, "コードブロックの中の「<」は「&lt;」と書いてください。")
  | '&' :: cs => match upTo [';'] cs with
    | some (name, rest) => match entities.lookup (String.ofList name) with
      | some c => return c :: (← unescape line rest)
      | none => .error (line, "コードブロックの中の「&」は「&amp;」と書いてください。")
    | none => .error (line, "コードブロックの中の「&」は「&amp;」と書いてください。")
  | c :: cs => return c :: (← unescape (if c == '\n' then line + 1 else line) cs)

/-- 表のマス目を、改行の位置を保ってLeanの並びにする。印の付いたタグは、見た目を変えられるので認めない。 -/
partial def table (line : Nat) : List Char → Except (Nat × String) String
  | [] => .ok ""
  | '<' :: cs => do
    let some (t, rest) := upTo ['>'] cs | throw (line, "タグが閉じていません。")
    match String.ofList t with
    | "thead" | "/thead" | "tbody" | "/tbody" => table line rest
    | "tr" => return "[" ++ (← table line rest)
    | "/tr" => return "], " ++ (← table line rest)
    | "th" | "td" =>
      let some (cell, rest) := upTo ['<', '/', 't'] rest | throw (line, "マス目が閉じていません。")
      let text := String.ofList (← unescape line cell)
      return text.quote ++ ", " ++ blank cell ++ (← table (line + lines cell) (rest.drop 2))
    | t => throw (line, s!"検査する表の中に「<{t}>」は書けません。")
  | '\n' :: cs => return "\n" ++ (← table (line + 1) cs)
  | c :: cs => if c.isWhitespace then table line cs else throw (line, "マス目の外に文字があります。")

partial def scan (line : Nat) (text : List Char) (f : Found) : Found :=
  let fail (m : String) : Found := { f with errors := f.errors.push (line, m) }
  match text with
  | [] => f
  | '<' :: '!' :: '-' :: '-' :: cs => match upTo "-->".toList cs with
    | some (c, rest) => scan (line + lines c) rest { f with code := f.code ++ blank c }
    | none => fail "コメントが閉じていません。"
  | '<' :: cs => match upTo ['>'] cs with
    | none => fail "タグが閉じていません。"
    | some (t, rest) =>
      let tag := String.ofList t
      let f := { f with code := f.code ++ blank t }
      let f := match tag.splitOn "data-lean=\"" with
        | [_, v] => { f with refs := f.refs.push ((v.splitOn "\"").headD "", line) }
        | _ => f
      let line := line + lines t
      if tag.startsWith "table data-lean-table=\"" then
        match upTo "</table>".toList rest with
        | none => { f with errors := f.errors.push (line, "表が閉じていません。") }
        | some (c, rest) =>
          let name := ((tag.splitOn "\"")[1]?).getD ""
          match table line c with
          | .ok rows => scan (line + lines c) rest { f with code := f.code ++ s!"rights_table {name} [" ++ rows ++ "] " }
          | .error e => scan (line + lines c) rest { f with code := f.code ++ blank c, errors := f.errors.push e }
      else if tag == "li data-lean-claim" then
        match upTo "</li>".toList rest with
        | none => { f with errors := f.errors.push (line, "文が閉じていません。") }
        | some (c, rest) =>
          match unescape line c with
          | .ok text =>
            let text := String.ofList text
            scan (line + lines c) rest { f with
              code := f.code ++ "claim " ++ text.quote ++ blank c ++ " "
              refs := f.refs.push ("«" ++ text ++ "»", line) }
          | .error e => scan (line + lines c) rest { f with code := f.code ++ blank c, errors := f.errors.push e }
      else if (tag.splitOn "data-lean-").length > 1 then
        scan line rest { f with errors := f.errors.push (line, s!"「<{tag}>」の書き方が決まりと違います。") }
      else if tag == "code class=\"language-lean\"" then
        match upTo "</code>".toList rest with
        | none => { f with errors := f.errors.push (line, "コードブロックが閉じていません。") }
        | some (c, rest) =>
          let f := { f with blocks := f.blocks + 1 }
          match unescape line c with
          | .ok code => scan (line + lines c) rest { f with code := f.code ++ String.ofList code ++ " " }
          | .error e => scan (line + lines c) rest { f with code := f.code ++ blank c, errors := f.errors.push e }
      else if tag.startsWith "code " then
        scan line rest { f with errors := f.errors.push (line, s!"「<{tag}>」は検査されません。Leanなら class=\"language-lean\" と書いてください。") }
      else scan line rest f
  | c :: cs => scan (if c == '\n' then line + 1 else line) cs
      (if c == '\n' then { f with code := f.code.push '\n' } else f)

def main : IO UInt32 := do
  let out : System.FilePath := ".lake/from-docs"
  if ← out.pathExists then IO.FS.removeDirAll out
  IO.FS.createDirAll (out / "Docs")
  let files := ((← System.FilePath.readDir "docs").filter (·.path.extension == some "html")).qsort (·.fileName < ·.fileName)
  let mut failed := files.isEmpty
  let mut imports := ""
  let mut refs := ""
  for file in files do
    let name := file.path.fileStem.getD ""
    let f := scan 1 (← IO.FS.readFile file.path).toList {}
    let errors := if f.blocks == 0 then f.errors.push (1, "Leanのコードブロックがありません。") else f.errors
    for (line, m) in errors do
      failed := true
      IO.println s!"error: docs/{file.fileName}:{line}: {m}"
    IO.println s!"docs/{file.fileName}：コードブロック{f.blocks}個、本文からの参照{f.refs.size}件"
    IO.FS.writeFile (out / "Docs" / s!"{name}.lean") (f.code ++ "\n")
    imports := imports ++ s!"import Docs.{name}\n"
    for (r, line) in f.refs do
      refs := refs ++ s!"  ({r.quote}, {s!"docs/{file.fileName}:{line}".quote}, `Docs.{name}),\n"
  if files.isEmpty then IO.println "error: docs/ に設計書がありません。"
  IO.FS.writeFile (out / "Check.lean") s!"import Rules\n{imports}\nrun_cmd checkDocs [\n{refs}]\n"
  if failed then IO.println "不合格"
  return if failed then 1 else 0
