import ReturnPolicy.Model

/-! 返品ルールの原本。HTMLも検査も、ここから作る。題材は架空のもの。 -/

namespace ReturnPolicy

def spec : Spec where
  title := "返品ルール"
  limit := 30
  rules := [
    { quality := [.defective], kind := [.regular, .sale], period := [.within, .over], verdict := .accept },
    { quality := [.good],      kind := [.sale],           period := [.within, .over], verdict := .reject },
    { quality := [.good],      kind := [.regular],        period := [.within],        verdict := .accept },
    { quality := [.good],      kind := [.regular],        period := [.over],          verdict := .reject }]
  invariants := [
    { quality := some .defective, verdict := .accept }]
  examples := [
    { quality := .good, kind := .regular, days := 30, verdict := .accept },
    { quality := .good, kind := .regular, days := 31, verdict := .reject },
    { quality := .good, kind := .sale,    days := 1,  verdict := .reject }]

end ReturnPolicy
