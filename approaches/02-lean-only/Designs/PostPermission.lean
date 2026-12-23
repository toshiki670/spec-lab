import Common.Model

/-! 【個別】投稿の権限。題材は架空のもの。 -/

namespace PostPermission
open Common

def user := choice% "利用者" ["ゲスト", "投稿した本人", "ほかの会員", "管理者"]
def action := choice% "操作" ["閲覧", "編集", "削除"]

def design : Design where
  title := text% "投稿の権限"
  subject := text% "投稿を操作できるかどうか"
  outcomes := [
    outcome% "許可する" "○",
    outcome% "拒否する" "×"]
  axes := [user, action]
  rules := [
    rule% [user.is ["ゲスト", "投稿した本人", "ほかの会員", "管理者"], action.is ["閲覧"]] => "許可する",
    rule% [user.is ["投稿した本人"], action.is ["編集", "削除"]] => "許可する",
    rule% [user.is ["管理者"], action.is ["削除"]] => "許可する",
    rule% [user.is ["管理者"], action.is ["編集"]] => "拒否する",
    rule% [user.is ["ゲスト", "ほかの会員"], action.is ["編集", "削除"]] => "拒否する"]
  invariants := [
    rule% [user.is ["ゲスト"], action.is ["編集", "削除"]] => "拒否する"]
  samples := [
    sample% [user.eq "管理者", action.eq "編集"] => "拒否する"]

end PostPermission
