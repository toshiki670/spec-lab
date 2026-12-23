import Lean

/-! 本文とLeanの対応と、証明に抜け道がないことを検査する。 -/

open Lean Elab Command

/-- `refs` は、本文が参照する定理の名前、その場所、その設計書。 -/
def checkDocs (refs : List (String × String × Name)) : CommandElabM Unit := do
  let env ← getEnv
  for (r, place, doc) in refs do
    let name := r.toName
    match env.find? name with
    | some (.thmInfo _) =>
      if (env.getModuleIdxFor? name).map (env.header.moduleNames[·]!) != some doc then
        logError m!"{place}: 「{r}」は、別の設計書の定理です。"
    | some _ => logError m!"{place}: 「{r}」は定理ではありません。"
    | none => logError m!"{place}: 定理「{r}」が、Leanにありません。"
  for (module, data) in env.header.moduleNames.zip env.header.moduleData do
    if (`Docs).isPrefixOf module then
      let file := s!"docs/{module.getString!}.html"
      for name in data.constNames do
        -- 人が書いた宣言だけを見る。
        let some range ← liftCoreM (findDeclarationRanges? name) | continue
        let place := s!"{file}:{range.range.pos.line}"
        for a in ← liftCoreM (collectAxioms name) do
          unless [``propext, ``Classical.choice, ``Quot.sound].contains a do
            logError m!"{place}: 「{name}」は、証明されていない {a} に頼っています。"
        if let some (.thmInfo _) := env.find? name then
          unless isPrivateName name || refs.any (·.1.toName == name) do
            logError m!"{place}: 定理「{name}」が、本文から参照されていません。"
