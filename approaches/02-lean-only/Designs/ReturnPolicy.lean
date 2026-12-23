import Common.Model

/-! 【個別】返品ルール。題材は架空のもの。 -/

namespace ReturnPolicy
open Common

def state := choice% "商品の状態" ["良品", "不良品"]
def kind := choice% "商品の種類" ["通常品", "セール品"]
def days := number% "受取からの日数" "日" [⟨"期限内", some 30⟩, ⟨"期限後", none⟩]

def design : Design where
  title := text% "返品ルール"
  subject := text% "商品を返品できるかどうか"
  outcomes := [
    outcome% "返品できる" "○",
    outcome% "返品できない" "×"]
  axes := [state, kind, days]
  rules := [
    rule% [state.is ["不良品"], kind.is ["通常品", "セール品"], days.is ["期限内", "期限後"]] => "返品できる",
    rule% [state.is ["良品"], kind.is ["セール品"], days.is ["期限内", "期限後"]] => "返品できない",
    rule% [state.is ["良品"], kind.is ["通常品"], days.is ["期限内"]] => "返品できる",
    rule% [state.is ["良品"], kind.is ["通常品"], days.is ["期限後"]] => "返品できない"]
  invariants := [
    rule% [state.is ["不良品"]] => "返品できる"]
  samples := [
    sample% [state.eq "良品", kind.eq "通常品", days.num 30] => "返品できる",
    sample% [state.eq "良品", kind.eq "通常品", days.num 31] => "返品できない",
    sample% [state.eq "良品", kind.eq "セール品", days.num 1] => "返品できない"]

end ReturnPolicy
