module

public import Asymptotics.Families.TukeyContactScore
import all Asymptotics.Families.TukeyHeldJumpEndpoints

set_option linter.style.header false

/-!
# Uniform splitting for midrange-invariant events

## Deviations

The error is uniform over measurable invariant events at each sample size
for a fixed shape. There is no uniformity in the shape parameter.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.TukeyLambdaRegular.Contact
open UnivariateML.LocScaleTukeyLambda
open UnivariateML.Endpoint
variable {n : ℕ} {l : ℝ}

theorem no_tie (hn : 0 < n) (hn3 : 3 ≤ n) (hl : 1 < l) (h2 : l < 2) :
    ∀ᵐ x ∂Q n l, inside l x → gain hn (zero_lt_one.trans hl) x ≠ 0 := by
  rw [density n hl]
  rw [ae_iff]
  apply withDensity_absolutelyContinuous _ _
  simpa using ties_null hn hn3 hl h2

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
theorem supported (h : 0 < l) (s : IIDSample P (boundedQuantileLaw 0 1 l)) (n : ℕ) :
    ∀ᵐ ω ∂P, inside l (data s n ω) := by
  apply ae_all_iff.mpr
  intro i
  apply ((s.law i).ae_iff (p:=fun x ↦ x ∈ Ioo (-1/l) (1/l)) measurableSet_Ioo.mem).mpr
  simpa [leftEdge, rightEdge, neg_div] using bounded_support (m:=0) one_pos h

theorem decision_ae (hn : 0 < n) (hn3 : 3 ≤ n) (hl : 1 < l) (h2 : l < 2)
    (s : IIDSample P (boundedQuantileLaw 0 1 l)) :
    ∀ᵐ ω ∂P, gain hn (zero_lt_one.trans hl) (data s n ω) ≠ 0 := by
  let h := zero_lt_one.trans hl
  let := prob n h
  have hz : (Q n l).real {x | inside l x ∧ gain hn h x = 0} = 0 := by
    rw [measureReal_def, density n hl,
      withDensity_absolutelyContinuous _ _ (ties_null hn hn3 hl h2), ENNReal.toReal_zero]
  rw [data_prob h s (F := {x | inside l x ∧ gain hn h x = 0}) ((inside_meas n l).inter
    (measurableSet_eq_fun (gain_meas hn h) measurable_const)), measureReal_eq_zero_iff] at hz
  have hh : ∀ᵐ ω ∂P, ω ∉ data s n ⁻¹' {x | inside l x ∧ gain hn h x = 0} := by
    rw [ae_iff]
    simpa using hz
  filter_upwards [supported h s n, hh] with ω hx hn'
  exact fun he ↦ hn' ⟨hx, he⟩

/-- One common sample-size threshold works for all events determined by
the two extremes, and indeed for any reflection-invariant event. -/
theorem split (hl : 1 < l) (h2 : l < 2) (s : IIDSample P (boundedQuantileLaw 0 1 l))
    {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ n in atTop, ∀ (hn : 0 < n) (F : Set (Fin n → ℝ)), MeasurableSet F →
      (∀ x ∈ F, inside l x) → (∀ x, flip hn x ∈ F ↔ x ∈ F) →
      let h := zero_lt_one.trans hl
      |(Q n l).real (F ∩ {x | 0 < gain hn h x}) - (Q n l).real F / 2| < ε ∧
      |(Q n l).real (F ∩ {x | gain hn h x < 0}) - (Q n l).real F / 2| < ε := by
  let h := zero_lt_one.trans hl
  filter_upwards [small_cost hl h2 s hε, eventually_ge_atTop 3] with n hc hn3 hn F hm hs hi
  let := prob n h
  let U := F ∩ {x | 0 < gain hn h x}
  let L := F ∩ {x | gain hn h x < 0}
  have hu : MeasurableSet U := hm.inter (measurableSet_lt measurable_const (gain_meas hn h))
  have hd : MeasurableSet L := hm.inter (measurableSet_lt (gain_meas hn h) measurable_const)
  have he : flip hn ⁻¹' U = L := by
    ext x
    change (flip hn x ∈ F ∧ 0 < gain hn h (flip hn x)) ↔ x ∈ F ∧ gain hn h x < 0
    rw [hi]
    exact and_congr_right fun hx ↦ by rw [gain_flip hn h (hs x hx), neg_pos]
  have he' : flip hn ⁻¹' L = U := by
    rw [← he, preimage_preimage]
    ext x
    simp only [mem_preimage, flip_flip hn x]
  have hu' := flip_compare hn hl h2 hu (fun x hx ↦ hs x hx.1) hε
  have hd' := flip_compare hn hl h2 hd (fun x hx ↦ hs x hx.1) hε
  rw [he] at hu'
  rw [he'] at hd'
  have huL : F =ᵐ[Q n l] U ∪ L := by
    filter_upwards [no_tie hn hn3 hl h2] with x hx
    exact ⟨fun hx' ↦ (lt_or_gt_of_ne (hx (hs x hx'))).elim
      (fun hh ↦ Or.inr ⟨hx', hh⟩) (fun hh ↦ Or.inl ⟨hx', hh⟩),
      fun hx' ↦ hx'.elim And.left And.left⟩
  have hdj : Disjoint U L := disjoint_left.mpr fun x hx hy ↦
    (show 0 < gain hn h x from hx.2).not_ge (show gain hn h x < 0 from hy.2).le
  have hp := measureReal_congr huL
  rw [measureReal_union hdj hd] at hp
  change |(Q n l).real U - (Q n l).real F / 2| < ε ∧
    |(Q n l).real L - (Q n l).real F / 2| < ε
  constructor <;> apply abs_lt.mpr <;> constructor <;> linarith only [hp, hu', hd', hc hn]

end Asymptotics.TukeyLambdaRegular.Contact
end
end
