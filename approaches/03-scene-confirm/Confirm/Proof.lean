import Confirm.Model

/-!
【共通】場面に見落としがないことの証明。

作った場面のすべてで2つの案の結論が同じなら、どんな値を入れても結論は同じになる。
つまり、案の違いは必ずどこかの場面に現れる。
-/

namespace Confirm
open Common

/-- 観点の順に、具体的な値を1つずつ並べた入力。数は上限なく、どんな値でもよい。 -/
def Fits : List Axis → List Given → Prop
  | [], [] => True
  | a :: as, g :: gs => (match a.values, g with
      | .choice vs, .value x v => x = a.name ∧ v ∈ vs
      | .number .., .num x _ => x = a.name
      | _, _ => False) ∧ Fits as gs
  | _, _ => False

/-- `n` と同じ扱いになる、調べる数。 -/
def rep (l : List Nat) (n : Nat) : Nat :=
  match (l.filter (n ≤ ·)).min? with
  | some c => c
  | none => match l.max? with
    | some m => m + 1
    | none => 0

theorem rep_le {l : List Nat} {n u : Nat} (hu : u ∈ l) : rep l n ≤ u ↔ n ≤ u := by
  unfold rep
  split
  · rename_i c hc
    have := List.min?_eq_some_iff.mp hc
    simp only [List.mem_filter, decide_eq_true_eq] at this
    exact ⟨fun h => Nat.le_trans this.1.2 h, fun h => this.2 u ⟨hu, h⟩⟩
  · rename_i hn
    have hlt : ¬ n ≤ u := by
      intro h
      have : u ∈ l.filter (n ≤ ·) := by simp [hu, h]
      rw [List.min?_eq_none_iff.mp hn] at this
      simp at this
    split
    · rename_i m hm
      have := (List.max?_eq_some_iff.mp hm).2 u hu
      omega
    · rename_i hm
      rw [List.max?_eq_none_iff.mp hm] at hu
      simp at hu

theorem rep_mem (l : List Nat) (n : Nat) : rep l n ∈ points l := by
  unfold rep points
  cases l with
  | nil => simp
  | cons x xs =>
    simp only [List.isEmpty_cons, Bool.false_eq_true, ite_false, List.mem_mergeSort,
      List.mem_eraseDups, List.mem_flatMap]
    split
    · rename_i c hc
      have := (List.min?_eq_some_iff.mp hc).1
      exact ⟨c, (List.mem_filter.mp this).1, by simp⟩
    · split
      · rename_i m hm
        exact ⟨m, (List.max?_eq_some_iff.mp hm).1, by simp⟩
      · rename_i hm
        simp at hm

def repGiven (ds : List Design) : Given → Given
  | .value a v => .value a v
  | .num a n => .num a (rep (cuts ds a) n)

theorem axis_rep (ds : List Design) (g : Given) : (repGiven ds g).axis = g.axis := by
  cases g <;> rfl

theorem find_congr {p q : α → Bool} : ∀ {l : List α}, (∀ x ∈ l, p x = q x) → l.find? p = l.find? q
  | [], _ => rfl
  | x :: xs, h => by
    have ih := find_congr (l := xs) fun y hy => h y (List.mem_cons_of_mem _ hy)
    simp only [List.find?_cons, h x List.mem_cons_self, ih]

theorem resolve_rep {ds : List Design} {d : Design} (hd : d ∈ ds) {a : Axis} (ha : a ∈ d.axes)
    {g : Given} (hg : g.axis = a.name) : (repGiven ds g).resolve a = g.resolve a := by
  cases g with
  | value x v => rfl
  | num x n =>
    simp only [Given.axis] at hg
    subst hg
    cases hv : a.values with
    | choice vs => simp [repGiven, Given.resolve, hv]
    | number unit bs =>
      simp only [repGiven, Given.resolve, hv]
      congr 1
      apply find_congr
      intro b hb
      cases hu : b.upTo with
      | none => rfl
      | some u =>
        have hmem : u ∈ cuts ds a.name := by
          simp only [cuts, List.mem_flatMap]
          exact ⟨d, hd, a, ha, by simp only [hv, beq_self_eq_true, ite_true, List.mem_filterMap]; exact ⟨b, hb, hu⟩⟩
        simp [rep_le hmem]

theorem caseOf_rep {ds : List Design} {d : Design} (hd : d ∈ ds) (input : List Given) :
    ∀ axes : List Axis, (∀ a ∈ axes, a ∈ d.axes) →
      caseOf (input.map (repGiven ds)) axes = caseOf input axes
  | [], _ => rfl
  | a :: rest, h => by
    have ih := caseOf_rep hd input rest fun x hx => h x (by simp [hx])
    have hf : (input.map (repGiven ds)).find? (·.axis == a.name)
        = (input.find? (·.axis == a.name)).map (repGiven ds) := by
      rw [List.find?_map]
      congr 1
      exact find_congr fun g _ => by simp [axis_rep]
    simp only [caseOf, ih, hf]
    cases hg : input.find? (·.axis == a.name) with
    | none => rfl
    | some g =>
      have : g.axis = a.name := by simpa using List.find?_some hg
      simp [resolve_rep hd (h a (by simp)) this]

theorem answer_rep {ds : List Design} {d : Design} (hd : d ∈ ds) (input : List Given) :
    answer d (input.map (repGiven ds)) = answer d input := by
  simp [answer, Design.toCase, caseOf_rep hd input d.axes fun _ h => h]

theorem rep_scene (ds : List Design) : ∀ {axes : List Axis} {input : List Given},
    Fits axes input → input.map (repGiven ds) ∈ scenesOf ds axes
  | [], [], _ => by simp [scenesOf]
  | [], _ :: _, h => by simp [Fits] at h
  | _ :: _, [], h => by simp [Fits] at h
  | a :: as, g :: gs, h => by
    simp only [Fits] at h
    simp only [scenesOf, List.map_cons, List.mem_flatMap, List.mem_map]
    refine ⟨repGiven ds g, ?_, _, rep_scene ds h.2, rfl⟩
    have h1 := h.1
    unfold options
    cases hv : a.values <;> cases g <;> simp_all [repGiven, rep_mem]

/-- 場面のすべてで結論が同じなら、どんな入力でも結論が同じ。 -/
theorem scenes_complete {ds : List Design} {axes : List Axis} {d₁ d₂ : Design}
    (h₁ : d₁ ∈ ds) (h₂ : d₂ ∈ ds)
    (same : ∀ s ∈ scenesOf ds axes, answer d₁ s = answer d₂ s) :
    ∀ input, Fits axes input → answer d₁ input = answer d₂ input := by
  intro input h
  rw [← answer_rep h₁, ← answer_rep h₂]
  exact same _ (rep_scene ds h)

end Confirm
