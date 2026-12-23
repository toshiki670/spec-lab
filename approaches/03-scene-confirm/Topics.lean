import Topics.ReturnPolicy
import Topics.ReturnPolicyChange

/-! 【個別】確かめたいことの一覧。足したら、上の `import` と下の一覧に1行ずつ足す。 -/

def topics : List Confirm.Topic := [
  ReturnPolicyTopic.topic,
  ReturnPolicyChange.topic]
