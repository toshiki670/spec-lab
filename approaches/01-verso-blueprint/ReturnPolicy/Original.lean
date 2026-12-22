import Verso
import VersoManual
import VersoBlueprint

open Verso.Genre
open Verso.Genre.Manual
open Informal

#doc (Manual) "最初の仕様と、見つかった問題" =>
%%%
file := "original"
tag := "original"
%%%

:::group "original"
最初の仕様
:::

:::definition "purchase" (parent := "original")
返品の判断に使うのは、購入からの日数、セール品かどうか、不良品かどうかの3つです。
:::

```lean "purchase"
structure «購入品» where
  «経過日数» : Nat
  «セール品» : Bool
  «不良品» : Bool
```

:::definition "original_rules" (parent := "original")
30日以内なら返品できる。セール品は返品できない。不良品は返品できる。

判断に使う情報は {uses "purchase"}[] のとおりです。
:::

```lean "original_rules"
def «返品できると書いてある» (p : «購入品») : Prop :=
  p.«経過日数» ≤ 30 ∨ p.«不良品» = true

def «返品できないと書いてある» (p : «購入品») : Prop :=
  p.«セール品» = true
```

:::theorem "original_conflict" (parent := "original")
{uses "original_rules"}[] には矛盾があります。
セール品が不良品だったとき、「返品できる」と「返品できない」の両方に当てはまります。
:::

```lean "original_conflict"
theorem «矛盾がある» :
    ∃ p : «購入品», «返品できると書いてある» p ∧ «返品できないと書いてある» p :=
  ⟨⟨10, true, true⟩, by simp [«返品できると書いてある», «返品できないと書いてある»]⟩
```

:::theorem "original_gap" (parent := "original")
{uses "original_rules"}[] には漏れがあります。
通常の商品を31日目に返品しようとしたとき、できるともできないとも書かれていません。
:::

```lean "original_gap"
theorem «漏れがある» :
    ∃ p : «購入品», ¬ «返品できると書いてある» p ∧ ¬ «返品できないと書いてある» p :=
  ⟨⟨31, false, false⟩, by simp [«返品できると書いてある», «返品できないと書いてある»]⟩
```
