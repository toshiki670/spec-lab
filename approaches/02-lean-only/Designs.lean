import Designs.ReturnPolicy
import Designs.PostPermission

/-! 【個別】設計の一覧。設計を足したら、上の `import` と下の一覧に1行ずつ足す。 -/

def designs : List Common.Design := [
  ReturnPolicy.design,
  PostPermission.design]
