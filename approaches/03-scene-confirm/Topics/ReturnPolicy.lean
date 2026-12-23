import Confirm.Model
import Designs.ReturnPolicy

/-! 【個別】返品ルールの最初の3文を、4通りに読んだ案。題材は架空のもの。 -/

namespace ReturnPolicyTopic
open Common Confirm ReturnPolicy

/-- 期限の最後の日だけを変えた観点。 -/
def daysUpTo (n : Nat) : Axis := number% "受取からの日数" "日" [⟨"期限内", some n⟩, ⟨"期限後", none⟩]

/-- 案。観点と結論は、アプローチ2の返品ルールと同じものを使う。 -/
def reading (name : String) (days : Axis) (rules : List Rule) : Candidate :=
  { name, design := { ReturnPolicy.design with axes := [state, kind, days], rules, invariants := [], samples := [] } }

def regular (days : Axis) : List Rule := [
  rule% [state.is ["良品"], kind.is ["通常品"], days.is ["期限内"]] => "返品できる",
  rule% [state.is ["良品"], kind.is ["通常品"], days.is ["期限後"]] => "返品できない"]

def saleRejected : Rule :=
  rule% [state.is ["良品"], kind.is ["セール品"], days.is ["期限内", "期限後"]] => "返品できない"

def defectFirst (days : Axis) : List Rule := regular days ++ [
  saleRejected,
  rule% [state.is ["不良品"], kind.is ["通常品", "セール品"], days.is ["期限内", "期限後"]] => "返品できる"]

def saleFirst : List Rule := regular days ++ [
  rule% [state.is ["良品", "不良品"], kind.is ["セール品"], days.is ["期限内", "期限後"]] => "返品できない",
  rule% [state.is ["不良品"], kind.is ["通常品"], days.is ["期限内", "期限後"]] => "返品できる"]

def limitFirst : List Rule := regular days ++ [
  saleRejected,
  rule% [state.is ["不良品"], kind.is ["通常品", "セール品"], days.is ["期限内"]] => "返品できる",
  rule% [state.is ["不良品"], kind.is ["通常品", "セール品"], days.is ["期限後"]] => "返品できない"]

def topic : Topic where
  file := "ReturnPolicy"
  title := "返品ルール"
  source := "30日以内なら返品できる。セール品は返品できない。不良品は返品できる。"
  scene := "{商品の状態}の{商品の種類}を、受け取ってから{受取からの日数}で返品したいと言われました。"
  candidates := [
    reading "不良品なら、セール品でも期限後でも返品できる" days (defectFirst days),
    reading "セール品は、不良品でも返品できない" days saleFirst,
    reading "期限を過ぎたら、不良品でも返品できない" days limitFirst,
    reading "期限は29日目まで（30日目は含まない）" (daysUpTo 29) (defectFirst (daysUpTo 29))]
  current := some ReturnPolicy.design

end ReturnPolicyTopic
