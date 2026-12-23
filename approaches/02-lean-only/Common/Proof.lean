import Common.Check

/-!
【共通】検査そのものが正しいことの証明。

検査に合格した設計なら、どんな入力でも約束が守られることを、すべての設計について一度に証明する。
-/

namespace Common

/--
設計が守る約束。`input` は具体的な値の組で、数は上限なく、どんな値でもよい。
検査のプログラム（`decide` や `problems`）を使わず、原本に書いたルールだけで述べる。
そのため、検査のプログラムに見逃しがあれば、下の証明が通らなくなる。
-/
structure Design.Sound (d : Design) : Prop where
  /-- 結論が必ず1つに決まる（漏れも矛盾もない）。 -/
  decided : ∀ input c, d.toCase input = some c →
    ∃ r ∈ d.rules, r.covers c = true ∧ ∀ r' ∈ d.rules, r'.covers c = true → r'.out = r.out
  /-- 不変条件が必ず成り立つ。 -/
  invariant : ∀ i ∈ d.invariants, ∀ input c, d.toCase input = some c →
    i.covers c = true → ∀ r ∈ d.rules, r.covers c = true → r.out = i.out
  /-- どんな数も、必ずどれかの区分に入る。 -/
  number : ∀ a ∈ d.axes, ∀ unit bands, a.values = .number unit bands →
    ∀ n, ((Given.num a.name n).resolve a).isSome

theorem resolve_mem {a : Axis} {g : Given} {v : String} (h : g.resolve a = some v) :
    v ∈ a.valueNames := by
  cases g <;> cases hv : a.values <;> simp only [Given.resolve, Axis.valueNames, hv] at h ⊢
  · split at h <;> simp_all
  · simp at h
  · simp at h
  · obtain ⟨b, hb, rfl⟩ := Option.map_eq_some_iff.mp h
    exact List.mem_map.mpr ⟨b, List.mem_of_find?_eq_some hb, rfl⟩

/-- どんな入力も、検査で調べた「すべての場合」のどれかに当たる。 -/
theorem caseOf_mem {input : List Given} : ∀ {axes : List Axis} {c : Case},
    caseOf input axes = some c → c ∈ casesOf axes
  | [], c, h => by simp_all [caseOf, casesOf]
  | a :: rest, c, h => by
    simp only [caseOf] at h
    split at h
    · rename_i v c' hv hc
      obtain ⟨g, -, hg⟩ := Option.bind_eq_some_iff.mp hv
      cases h
      simp only [casesOf, List.mem_flatMap, List.mem_map]
      exact ⟨v, resolve_mem hg, c', caseOf_mem hc, rfl⟩
    · simp at h

theorem mistakes_nil {d : Design} (h : d.problems = []) : d.mistakes = [] := by
  unfold Design.problems at h
  cases hm : d.mistakes <;> simp_all

theorem decide_spec {d : Design} {c : Case} {o : String} (h : d.decide c = some o) :
    ∃ r ∈ d.rules, r.covers c = true ∧ r.out = o ∧ ∀ r' ∈ d.rules, r'.covers c = true → r'.out = o := by
  unfold Design.decide at h
  split at h
  · simp at h
  · rename_i r rs hm
    have mem : ∀ x, x ∈ r :: rs ↔ x ∈ d.rules ∧ x.covers c = true := by
      intro x; rw [← hm]; simp [Design.matching]
    split at h
    · rename_i hall
      cases h
      have hr := (mem r).mp (by simp)
      refine ⟨r, hr.1, hr.2, rfl, fun x hx hc => ?_⟩
      rcases List.mem_cons.mp ((mem x).mpr ⟨hx, hc⟩) with rfl | hx'
      · rfl
      · simpa using List.all_eq_true.mp hall x hx'
    · simp at h

/-- 検査に合格した設計は、約束を守る。 -/
theorem Design.sound {d : Design} (h : d.problems = []) : d.Sound := by
  have hm := mistakes_nil h
  have dec : ∀ c ∈ d.cases, ∃ o, d.decide c = some o := by
    intro c hc
    simp only [Design.problems, hm, List.isEmpty_nil, Bool.not_true, Bool.false_eq_true, ite_false,
      List.append_eq_nil_iff, List.filterMap_eq_nil_iff] at h
    have := h.1.1 c hc
    cases hd : d.decide c <;> simp_all
  refine ⟨fun g c hc => ?_, ?_, ?_⟩
  · obtain ⟨o, ho⟩ := dec c (caseOf_mem hc)
    obtain ⟨r, hr, hcov, rfl, hall⟩ := decide_spec ho
    exact ⟨r, hr, hcov, hall⟩
  · intro i hi g c hc hcov r hr hrc
    have hmem := caseOf_mem hc
    obtain ⟨o, ho⟩ := dec c hmem
    simp only [Design.problems, hm, List.isEmpty_nil, Bool.not_true, Bool.false_eq_true, ite_false,
      List.append_eq_nil_iff, List.flatMap_eq_nil_iff, List.filterMap_eq_nil_iff] at h
    have := h.1.2 i hi c hmem
    by_cases e : o = i.out
    · obtain ⟨_, _, _, _, hall⟩ := decide_spec ho
      rw [hall r hr hrc, e]
    · simp [hcov, ho, e, guard] at this
  · intro a ha unit bands hv n
    simp only [Design.mistakes, List.append_eq_nil_iff, List.flatMap_eq_nil_iff] at hm
    obtain ⟨h1, h2⟩ := hm.1.1.1.2 a ha
    simp only [hv, List.append_eq_nil_iff] at h2
    have h3 := h2.1
    split at h3
    · simp at h3
    rename_i hc
    have hne : bands ≠ [] := by
      intro e
      simp [Axis.valueNames, hv, e] at h1
    have hlast : (bands.getLast hne).upTo = none := by
      simp only [Bool.or_eq_true, not_or, List.getLast?_eq_some_getLast hne, Option.bind_some] at hc
      simpa using hc.1.2
    simp only [Given.resolve, hv, Option.isSome_map, List.find?_isSome]
    exact ⟨_, List.getLast_mem hne, by simp [hlast]⟩

end Common
