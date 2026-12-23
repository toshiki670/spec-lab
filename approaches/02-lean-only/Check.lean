import Common.Page
import Designs

/-! 【共通】問題が1つでもあれば、コンパイルを止める。 -/

open Lean Elab Command

run_cmd
  for d in designs do
    for p in d.problems do
      logError m!"Designs/{d.module}.lean {"、".intercalate (p.lines.eraseDups.map toString)}行目: {p.text}"
    for l in d.hidden do
      logError m!"Designs/{d.module}.lean {l}行目: HTMLのどこにも表示されていません。"
