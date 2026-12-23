import Lean
import ReturnPolicy.Spec

/-! 未決事項か違反が1つでもあれば、コンパイルを止める。 -/

open Lean Elab Command ReturnPolicy

run_cmd
  for c in spec.openCases do logError m!"未決: {spec.caseLabel c}"
  for v in spec.violations do logError m!"違反: {v}"
