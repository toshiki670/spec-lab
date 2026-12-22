import Verso
import VersoManual
import VersoBlueprint
import ReturnPolicy.Original

open Verso.Genre
open Verso.Genre.Manual
open Informal

#doc (Manual) "仮に決めたルールと、その保証" =>
%%%
file := "revised"
tag := "revised"
%%%

:::group "revised"
仮に決めたルール
:::

:::definition "decision" (parent := "revised")
次の順に判断します。

1. 不良品は、いつでも返品できる。
2. 不良品でないセール品は、返品できない。
3. それ以外は、30日以内なら返品でき、過ぎたら返品できない。

判断に使う情報は {uses "purchase"}[] のとおりです。
:::

```lean "decision"
def «返品できる» (p : «購入品») : Bool :=
  if p.«不良品» then true
  else if p.«セール品» then false
  else p.«経過日数» ≤ 30
```

:::theorem "defective_ok" (parent := "revised")
不良品は、セール品でも、何日過ぎていても返品できます（{uses "decision"}[]）。
:::

```lean "defective_ok"
theorem «不良品は必ず返品できる» (p : «購入品») (h : p.«不良品» = true) :
    «返品できる» p = true := by
  simp [«返品できる», h]
```

:::theorem "within_30" (parent := "revised")
不良品でない通常の商品は、30日以内のときだけ返品できます（{uses "decision"}[]）。
:::

```lean "within_30"
theorem «通常品は30日以内だけ» (p : «購入品»)
    (h1 : p.«不良品» = false) (h2 : p.«セール品» = false) :
    «返品できる» p = true ↔ p.«経過日数» ≤ 30 := by
  simp [«返品できる», h1, h2]
```

:::theorem "refund_limit" (parent := "revised")
返金額は、支払った金額を超えません。
（まだ証明していない項目が、どう表示されるかを見るための例です。）
{uses "decision"}[]
:::

```lean "refund_limit"
def «返金額» (p : «購入品») («支払額» : Nat) : Nat :=
  if «返品できる» p then «支払額» else 0

theorem «返金は支払額以下» (p : «購入品») («支払額» : Nat) :
    «返金額» p «支払額» ≤ «支払額» := by
  sorry
```

:::definition "start_day" (parent := "revised")
日数は、商品を受け取った日から数えます。
（日本語だけで、Leanと結びつけていない項目の例です。）
:::
