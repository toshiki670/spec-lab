import Common.Trace
import Designs

/-!
【共通】設計ごとに、設計書を html/ へ、仕組みの確認資料を trace/ へ書き出す。
問題があっても、それを載せて書き出す。
-/

def main : IO Unit := do
  IO.FS.createDirAll "html"
  IO.FS.createDirAll "trace"
  for d in designs do
    let source ← IO.FS.lines s!"Designs/{d.module}.lean"
    IO.FS.writeFile s!"html/{d.module}.html" d.page
    IO.FS.writeFile s!"trace/{d.module}.html" (d.trace source)
