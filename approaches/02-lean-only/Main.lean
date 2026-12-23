import Common.Page
import Designs

/-! 【共通】設計ごとに html/ へ1枚ずつ書き出す。問題があっても、それを載せて書き出す。 -/

def main : IO Unit := do
  IO.FS.createDirAll "html"
  for d in designs do
    let source ← IO.FS.lines s!"Designs/{d.module}.lean"
    IO.FS.writeFile s!"html/{d.module}.html" (d.page source)
