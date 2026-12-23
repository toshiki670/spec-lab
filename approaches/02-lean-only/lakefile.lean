import Lake
open Lake DSL

package ReturnPolicy

@[default_target]
lean_lib ReturnPolicy

lean_exe page where
  root := `ReturnPolicy.Page

/--
`lake run spec` で spec.html を作り、続けて検査する。
先に失敗ページへ置き換えるので、Leanの誤りで止まっても古い内容は残らない。
-/
script spec do
  IO.FS.writeFile "spec.html" "<!DOCTYPE html><html lang=\"ja\"><meta charset=\"utf-8\"><title>作成に失敗しました</title><h1>作成に失敗しました</h1><p>原本に誤りがあり、内容を表示できません。</p></html>\n"
  let lake (args : Array String) : IO UInt32 := do
    (← IO.Process.spawn { cmd := "lake", args }).wait
  let made ← lake #["exe", "page"]
  if made != 0 then return made
  lake #["build"]
