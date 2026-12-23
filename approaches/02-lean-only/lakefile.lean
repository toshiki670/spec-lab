import Lake
open Lake DSL

package Spec

lean_lib Common
lean_lib Designs

@[default_target]
lean_lib Check

lean_exe page where
  root := `Main

/--
`lake run spec` で設計書と仕組みの確認資料を作り、続けて検査する。
先に失敗ページへ置き換えるので、Leanの誤りで止まっても古い内容は残らない。
-/
script spec do
  for dir in ["html", "trace"] do
    if ← System.FilePath.pathExists dir then
      for e in ← System.FilePath.readDir dir do
        IO.FS.writeFile e.path "<!DOCTYPE html><html lang=\"ja\"><meta charset=\"utf-8\"><title>作成に失敗しました</title><h1>作成に失敗しました</h1><p>Leanの書き方に誤りがあり、内容を表示できません。</p></html>\n"
  let lake (args : Array String) : IO UInt32 := do
    (← IO.Process.spawn { cmd := "lake", args }).wait
  let made ← lake #["exe", "page"]
  if made != 0 then return made
  lake #["build"]
