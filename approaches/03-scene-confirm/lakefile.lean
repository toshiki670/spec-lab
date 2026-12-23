import Lake
open Lake DSL

package Confirm

require Spec from ".." / "02-lean-only"

lean_lib Confirm
lean_lib Topics
lean_lib Answers

@[default_target]
lean_lib ConfirmCheck

lean_exe confirm_page where
  root := `ConfirmMain

/--
`lake run confirm` で確認画面を作り、続けて検査する。
先に失敗ページへ置き換えるので、Leanの誤りで止まっても古い画面は残らない。
-/
script confirm do
  if ← System.FilePath.pathExists "html" then
    for e in ← System.FilePath.readDir "html" do
      IO.FS.writeFile e.path "<!DOCTYPE html><html lang=\"ja\"><meta charset=\"utf-8\"><title>作成に失敗しました</title><h1>作成に失敗しました</h1><p>Leanの書き方に誤りがあり、内容を表示できません。</p></html>\n"
  let lake (args : Array String) : IO UInt32 := do
    (← IO.Process.spawn { cmd := "lake", args }).wait
  let made ← lake #["exe", "confirm_page"]
  if made != 0 then return made
  lake #["build"]
