import Lake
open Lake DSL

package HtmlSource

/-- 設計書の検査の決まり。 -/
lean_lib Rules

/-- 本文の表と文を、Leanの定義と定理として読む決まり。 -/
lean_lib Forms

/-- 設計書から取り出したLean。`lake run verify` が毎回作り直す。 -/
lean_lib Docs where
  srcDir := ".lake/from-docs"
  globs := #[.submodules `Docs, .one `Check]

/-- `lake run verify` で、docs/ の全設計書からLeanを取り出して検査する。 -/
script verify do
  let extract ← IO.Process.output { cmd := "lake", args := #["env", "lean", "--run", "Extract.lean"] }
  IO.print extract.stdout
  IO.eprint extract.stderr
  if extract.exitCode != 0 then return 1
  let build ← IO.Process.output { cmd := "lake", args := #["build", "Docs"] }
  -- 取り出したファイルとHTMLは行番号が同じなので、名前だけを置き換える。
  for line in (build.stdout ++ build.stderr).splitOn "\n" do
    if (line.splitOn ".lake/from-docs/Docs/").length > 1 && !line.startsWith "trace:" then
      IO.println (((line.replace ".lake/from-docs/Docs/" "docs/").replace ".lean:" ".html:"))
    else if line.startsWith "error: .lake/from-docs/Check.lean" then
      IO.println ("error: " ++ " ".intercalate ((line.splitOn " ").drop 2))
    else if !(line.startsWith "✔" || line.startsWith "✖" || line.startsWith "trace:" || line.startsWith "- "
        || line.startsWith "Some required" || line.startsWith "error: build failed"
        || line.startsWith "error: Lean exited" || line.startsWith "Build completed" || line.isEmpty) then
      IO.println line
  IO.println (if build.exitCode == 0 then "合格" else "不合格")
  return build.exitCode
