module
public import UnivariateML.Family.SichelExistence
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.GCongr

set_option linter.style.header false

@[expose] public section
open Set MeasureTheory ProbabilityTheory Filter Topology Real
open scoped NNReal ENNReal

/-! # Sichel fits with exactly one positive coefficient free

The gamma face matters for fitting χ only when λ is positive.
The inverse-gamma face matters for fitting ψ only when λ is negative.
At all other indices, including zero, a positive count guarantees
attainment along the corresponding open ray.

## Deviations

These criteria allow a tie with a finite boundary value. They do not
make claims about the number of maximizers.
-/

namespace UnivariateML.Sichel
open MixedPoisson

variable {x : ℕ → ℕ} {n i : ℕ}

private theorem axis_iff (hi : i < n) (hx : 0 < x i) (H : Holds) (hf : ¬ H.twoFree)
    (b : Coeff) (hb : param b ∈ domain) (v : ℝ → Coeff)
    (hs : ∀ t, 0 < t → v t ∈ H.fits b)
    (hr : ∀ q ∈ H.fits b, ∃ t > 0, q = v t)
    (G : Prop) (he : ∀ q, (H.matchesAt b q ∧ regular (param q) ∧ param q ∉ domain) ↔
      G ∧ q = v 0) :
    (∃ t ∈ Ioi 0, IsMaxOn (fun a ↦ fitLog x n (v a)) (Ioi 0) t) ↔
    (G → ∃ t > 0, boundaryLog x n (v 0) ≤ fitLog x n (v t)) := by
  constructor
  · rintro ⟨t, ht, hmax⟩ h
    have hm : IsMaxOn (fitLog x n) (H.fits b) (v t) := by
      intro q hq
      obtain ⟨r, hr', rfl⟩ := hr q hq
      exact hmax (show r ∈ Ioi 0 from hr')
    obtain ⟨hm', hp, hp'⟩ := (he _).mpr ⟨h, rfl⟩
    exact ⟨t, ht, (Holds.dominates_of_max hb hm).1 _ hm' hp hp'⟩
  intro h
  have witness : ∃ t > 0, G → boundaryLog x n (v 0) ≤ fitLog x n (v t) := by
    by_cases hg : G
    · obtain ⟨t, ht, h'⟩ := h hg
      exact ⟨t, ht, fun _ ↦ h'⟩
    exact ⟨1, one_pos, fun hg' ↦ (hg hg').elim⟩
  obtain ⟨t, ht, ht'⟩ := witness
  have hd : H.dominates b x n (v t) := by
    refine ⟨fun q hq hp hn ↦ ?_, fun hf' ↦ (hf hf').elim⟩
    obtain ⟨hg, rfl⟩ := (he q).mp ⟨hq, hp, hn⟩
    exact ht' hg
  obtain ⟨q, hq, hm⟩ := (H.exists_iff hb hi hx).mpr ⟨v t, hs t ht, hd⟩
  obtain ⟨r, hr', rfl⟩ := hr q hq
  exact ⟨r, hr', fun a ha ↦ hm (hs a ha)⟩

theorem exists_chi_iff (hi : i < n) (hx : 0 < x i) (l : ℝ) {d : ℝ} (hd : 0 < d) :
    (∃ c ∈ Ioi 0, IsMaxOn (fun t ↦ logLikelihood x n ⟨l, t, d⟩) (Ioi 0) c) ↔
    (0 < l → ∃ c > 0, boundaryLog x n (l, 0, d) ≤ logLikelihood x n ⟨l, c, d⟩) := by
  let H : Holds := ⟨True, False, True⟩
  refine axis_iff hi hx H (by simp [H, Holds.twoFree]) (l, 1, d)
    ⟨one_pos, hd⟩ (fun t ↦ (l, t, d)) ?_ ?_ (0 < l) ?_
  · exact fun t ht ↦ ⟨⟨fun _ ↦ rfl, False.elim, fun _ ↦ rfl⟩, ht, hd⟩
  · rintro ⟨r, c, s⟩ hq
    exact ⟨c, hq.2.1, Prod.ext (hq.1.1 trivial) (Prod.ext rfl (hq.1.2.2 trivial))⟩
  · rintro ⟨r, c, s⟩
    constructor
    · rintro ⟨hq, hp, hn⟩
      have hr : r = l := hq.1 trivial
      have hs : s = d := hq.2.2 trivial
      subst r s
      have hc : 0 ≤ c := hp.1
      have he : c = 0 := by
        by_contra h
        exact hn ⟨hc.lt_of_ne (Ne.symm h), hd⟩
      subst c
      exact ⟨hp.2.2.1.resolve_left (lt_irrefl _), rfl⟩
    · rintro ⟨hl, he⟩
      rw [he]
      exact ⟨⟨fun _ ↦ rfl, False.elim, fun _ ↦ rfl⟩,
        ⟨le_rfl, hd.le, Or.inr hl, Or.inl hd⟩, fun h ↦ lt_irrefl _ h.1⟩

theorem exists_psi_iff (hi : i < n) (hx : 0 < x i) (l : ℝ) {c : ℝ} (hc : 0 < c) :
    (∃ d ∈ Ioi 0, IsMaxOn (fun t ↦ logLikelihood x n ⟨l, c, t⟩) (Ioi 0) d) ↔
    (l < 0 → ∃ d > 0, boundaryLog x n (l, c, 0) ≤ logLikelihood x n ⟨l, c, d⟩) := by
  let H : Holds := ⟨True, True, False⟩
  refine axis_iff hi hx H (by simp [H, Holds.twoFree]) (l, c, 1)
    ⟨hc, one_pos⟩ (fun t ↦ (l, c, t)) ?_ ?_ (l < 0) ?_
  · exact fun t ht ↦ ⟨⟨fun _ ↦ rfl, fun _ ↦ rfl, False.elim⟩, hc, ht⟩
  · rintro ⟨r, a, d⟩ hq
    exact ⟨d, hq.2.2, Prod.ext (hq.1.1 trivial) (Prod.ext (hq.1.2.1 trivial) rfl)⟩
  · rintro ⟨r, a, d⟩
    constructor
    · rintro ⟨hq, hp, hn⟩
      have hr : r = l := hq.1 trivial
      have ha : a = c := hq.2.1 trivial
      subst r a
      have hd : 0 ≤ d := hp.2.1
      have he : d = 0 := by
        by_contra h
        exact hn ⟨hc, hd.lt_of_ne (Ne.symm h)⟩
      subst d
      exact ⟨hp.2.2.2.resolve_left (lt_irrefl _), rfl⟩
    · rintro ⟨hl, he⟩
      rw [he]
      exact ⟨⟨fun _ ↦ rfl, fun _ ↦ rfl, False.elim⟩,
        ⟨hc.le, le_rfl, Or.inl hc, Or.inr hl⟩, fun h ↦ lt_irrefl _ h.2⟩

theorem exists_chi (hi : i < n) (hx : 0 < x i) {l d : ℝ} (hl : l ≤ 0) (hd : 0 < d) :
    ∃ c ∈ Ioi 0, IsMaxOn (fun t ↦ logLikelihood x n ⟨l, t, d⟩) (Ioi 0) c :=
  (exists_chi_iff hi hx l hd).mpr (fun h ↦ (hl.not_gt h).elim)

theorem exists_psi (hi : i < n) (hx : 0 < x i) {l c : ℝ} (hl : 0 ≤ l) (hc : 0 < c) :
    ∃ d ∈ Ioi 0, IsMaxOn (fun t ↦ logLikelihood x n ⟨l, c, t⟩) (Ioi 0) d :=
  (exists_psi_iff hi hx l hc).mpr (fun h ↦ (hl.not_gt h).elim)

end UnivariateML.Sichel
end
