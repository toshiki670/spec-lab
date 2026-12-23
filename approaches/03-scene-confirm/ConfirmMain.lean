import Confirm.Page
import Topics
import Answers

/-! 【共通】確認画面を html/ へ書き出す。 -/

open Confirm

def main : IO Unit := do
  IO.FS.createDirAll "html"
  for t in topics do
    IO.FS.writeFile s!"html/{t.file}.html" (t.page (answersFor t))
