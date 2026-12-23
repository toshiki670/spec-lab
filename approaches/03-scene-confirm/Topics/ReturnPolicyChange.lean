import Topics.ReturnPolicy

/-! 【個別】期限を延ばす変更を、変更前と変更後の2つの案として比べる。 -/

namespace ReturnPolicyChange
open Confirm ReturnPolicyTopic

def topic : Topic where
  file := "ReturnPolicyChange"
  title := "返品ルールの変更"
  source := "返品の期限を30日から60日に延ばす。"
  scene := ReturnPolicyTopic.topic.scene
  candidates := [
    reading "変更前（30日まで）" (daysUpTo 30) (defectFirst (daysUpTo 30)),
    reading "変更後（60日まで）" (daysUpTo 60) (defectFirst (daysUpTo 60))]
  askAll := true
  current := some ReturnPolicy.design

end ReturnPolicyChange
