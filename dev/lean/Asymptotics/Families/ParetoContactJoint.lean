module

public import Asymptotics.Threshold.ContactLimit
public import Asymptotics.Threshold.JumpScaleLimits
public import Asymptotics.Threshold.ParetoContactFit
public import Asymptotics.Families.ParetoContactLaw
public import Asymptotics.Families.ParetoClanContact

set_option linter.style.header false

/-!
# Pareto III and IV joint laws at unit lower power

With the threshold free, fit either scale or upper shape. The sample
minimum and the full-sample nuisance estimator have independent
exponential and Gaussian limits on the n and square-root n scales.

## Deviations

The sampling law is fixed. The lower power is held at one. A scale
maximum with a unique minimum requires (n − 1) q > 1, which holds
eventually at each fixed positive upper shape q. Fits use the right
limit of the density at the endpoint.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics.Threshold Asymptotics.ParetoClanMoving

namespace Asymptotics.ParetoClanContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {μ s q : ℝ}

/-- The only omitted term is log q, constant when upper shape is fixed. -/
noncomputable def scaleLog (q y t : ℝ) := -log t - (q + 1) * log (1 + y / t)

/-- The only omitted term is −log s, constant when scale is fixed. -/
noncomputable def shapeLog (s y a : ℝ) := log a - (a + 1) * log (1 + y / s)

/-- Equality at contact uses the right limit q/s. -/
theorem unit_contact_density (hs : 0 < s) (hq : 0 < q) {x : ℝ} (hx : μ ≤ x) :
    contactDensity μ s 1 1 q x = exp (log q - log s - (q + 1) * log (1 + (x - μ) / s)) := by
  rcases hx.eq_or_lt with rfl | h
  · simp [contactDensity, coefficient_pareto4 hs hq, exp_sub, exp_log hs, exp_log hq]
  · rw [contactDensity, ite_eq_right h.ne', unit_pareto2_density hs hq h]

/-- Compare against every threshold, including those outside the support.
The omitted constant in the log criterion is the same for every trial. -/
private theorem product_iff {n : ℕ} (x : Fin n → ℝ) {ell : ℝ → ℝ → ℝ}
    {F : ℝ × ℝ → ℝ} {c : ℝ}
    (hgood : ∀ b : ℝ × ℝ, 0 < b.2 → (∀ i, b.1 ≤ x i) →
      F b = exp (∑ i, ell (x i - b.1) b.2 + c))
    (hbad : ∀ b : ℝ × ℝ, ¬ (∀ i, b.1 ≤ x i) → F b = 0)
    (a : ℝ × ℝ) :
    ContactFit x ell (Ioi 0) a ↔ 0 < a.2 ∧ IsMaxOn F {b | 0 < b.2} a := by
  constructor
  · rintro ⟨⟨ha, hp⟩, hm⟩
    refine ⟨hp, isMaxOn_iff.mpr fun b hb ↦ ?_⟩
    rw [hgood a hp ha]
    by_cases h : ∀ i, b.1 ≤ x i
    · rw [hgood b hb h, exp_le_exp, add_le_add_iff_right]
      exact isMaxOn_iff.mp hm b ⟨h, hb⟩
    · rw [hbad b h]
      exact (exp_pos _).le
  · rintro ⟨hp, hm⟩
    have ha : ∀ i, a.1 ≤ x i := by
      by_contra h
      obtain ⟨v, hv⟩ := (Set.finite_range x).bddBelow
      have hle := isMaxOn_iff.mp hm (v, a.2) hp
      rw [hbad a h, hgood (v, a.2) hp (fun i ↦ hv (mem_range_self i))] at hle
      exact (exp_pos _).not_ge hle
    refine ⟨⟨ha, hp⟩, isMaxOn_iff.mpr fun b hb ↦ ?_⟩
    have hle := isMaxOn_iff.mp hm b hb.2
    rw [hgood a hp ha, hgood b hb.2 hb.1, exp_le_exp, add_le_add_iff_right] at hle
    exact hle

private theorem outside_zero {n : ℕ} {x : Fin n → ℝ} {v : ℝ} (h : ¬ ∀ i, v ≤ x i) (t a : ℝ) :
    likelihood t 1 1 a x v = 0 := by
  obtain ⟨i, hi⟩ := not_forall.mp h
  have hi' := lt_of_not_ge hi
  apply Finset.prod_eq_zero (Finset.mem_univ i)
  simp [contactDensity, hi'.ne, density, hi'.not_gt]

/-- Equivalence to maximizing the physical density product with scale free. -/
theorem scale_product_iff (hq : 0 < q) {n : ℕ} (x : Fin n → ℝ) (a : ℝ × ℝ) :
    ContactFit x (scaleLog q) (Ioi 0) a ↔ 0 < a.2 ∧
      IsMaxOn (fun b ↦ likelihood b.2 1 1 q x b.1) {b | 0 < b.2} a := by
  apply product_iff (c := ∑ _ : Fin n, log q) x _ (fun b h ↦ outside_zero h _ _)
  intro b hb hx
  rw [likelihood, ← Finset.sum_add_distrib, exp_sum]
  apply Finset.prod_congr rfl
  intro i _
  rw [unit_contact_density hb hq (hx i), scaleLog]
  congr 1
  ring

/-- Equivalence to maximizing the physical density product with shape free. -/
theorem shape_product_iff (hs : 0 < s) {n : ℕ} (x : Fin n → ℝ) (a : ℝ × ℝ) :
    ContactFit x (shapeLog s) (Ioi 0) a ↔ 0 < a.2 ∧
      IsMaxOn (fun b ↦ likelihood s 1 1 b.2 x b.1) {b | 0 < b.2} a := by
  apply product_iff (c := ∑ _ : Fin n, -log s) x _ (fun b h ↦ outside_zero h _ _)
  intro b hb hx
  rw [likelihood, ← Finset.sum_add_distrib, exp_sum]
  apply Finset.prod_congr rfl
  intro i _
  rw [unit_contact_density hs hb (hx i), shapeLog]
  congr 1
  ring

private theorem sigma_pos : IsSigmaCompact (Ioi (0 : ℝ)) := by
  let := (isOpen_Ioi (a := (0 : ℝ))).isLocallyClosed.locallyCompactSpace
  exact isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance

private theorem continuous_log_excess :
    ContinuousOn (fun z : ℝ × ℝ ↦ log (1 + z.1 / z.2)) (Ici 0 ×ˢ Ioi 0) := by
  intro z hz
  have h : 0 < z.2 := hz.2
  have h' : 0 ≤ z.1 := hz.1
  apply ContinuousAt.continuousWithinAt
  fun_prop (disch := positivity)

private theorem atomless (μ s q : ℝ) : NullSingletonClass (law μ s 1 1 q) := by
  unfold law
  infer_instance

/-- Pareto IV with scale free. -/
theorem pareto4_scale (hs : 0 < s) (hq : 0 < q) :
    ∀ sample : IIDSample P (law μ s 1 1 q),
    let := isProbabilityMeasure_expMeasure (div_pos hq hs)
    ContactLaw sample (scaleLog q) (Ioi 0) μ s
      ((expMeasure (q / s)).prod (gaussianReal 0 (s ^ 2 * (q + 2) / q).toNNReal)) := by
  have hn := atomless μ s q
  rw [unit_pareto2_law hs hq] at hn ⊢
  intro sample
  let := isProbabilityMeasure_expMeasure (div_pos hq hs)
  apply Threshold.contact_law sample sigma_pos ⟨1, one_pos⟩
  · have h : ContinuousOn (fun z : ℝ × ℝ ↦ log z.2) (Ici 0 ×ˢ Ioi 0) :=
      continuous_snd.continuousOn.log (fun _ hz ↦ ne_of_gt hz.2)
    exact h.neg.sub (continuousOn_const.mul continuous_log_excess)
  · intro t ht a ha b hb hab
    have h := pareto2_excess_strictAnti ht hq ha hb hab
    simp only [scaleLog, sub_eq_add_neg, neg_mul] at h ⊢
    exact add_lt_add_right h _
  · have hlim : Tendsto (fun n : ℕ ↦ ((n : ℝ) - 1) * q) atTop atTop :=
      (tendsto_atTop_add_const_right _ (-1 : ℝ) tendsto_natCast_atTop_atTop).atTop_mul_const hq
    filter_upwards [eventually_ge_atTop 2, hlim.eventually (eventually_gt_atTop 1)] with n hn' hm
    exact fun y hy hu ↦ pareto_scale_contact_fit hn' y hy hu hq hm
  · exact pareto2_held_shape_joint_limit hs hq sample

/-- Pareto III with scale free has variance 3 s². -/
theorem pareto3_scale (hs : 0 < s) (sample : IIDSample P (law μ s 1 1 1)) :
    let := isProbabilityMeasure_expMeasure (div_pos one_pos hs)
    ContactLaw sample (scaleLog 1) (Ioi 0) μ s
      ((expMeasure (1 / s)).prod (gaussianReal 0 (3 * s ^ 2).toNNReal)) := by
  simpa only [show s ^ 2 * (1 + 2) / 1 = 3 * s ^ 2 by ring] using
    pareto4_scale hs one_pos sample

/-- Pareto IV with upper shape free. -/
theorem pareto4_shape (hs : 0 < s) (hq : 0 < q) :
    ∀ sample : IIDSample P (law μ s 1 1 q),
    let := isProbabilityMeasure_expMeasure (div_pos hq hs)
    ContactLaw sample (shapeLog s) (Ioi 0) μ q
      ((expMeasure (q / s)).prod (gaussianReal 0 (q ^ 2).toNNReal)) := by
  have hn := atomless μ s q
  rw [unit_pareto2_law hs hq] at hn ⊢
  intro sample
  let := isProbabilityMeasure_expMeasure (div_pos hq hs)
  apply Threshold.contact_law sample sigma_pos ⟨1, one_pos⟩
  · intro z hz
    have h : 0 < z.2 := hz.2
    have h' : 0 ≤ z.1 := hz.1
    change ContinuousWithinAt
      (fun z : ℝ × ℝ ↦ log z.2 - (z.2 + 1) * log (1 + z.1 / s)) _ z
    apply ContinuousAt.continuousWithinAt
    fun_prop (disch := positivity)
  · intro t ht a ha b hb hab
    have h := pareto2_excess_strictAnti hs ht ha hb hab
    simp only [shapeLog, sub_eq_add_neg, neg_mul] at h ⊢
    exact add_lt_add_right h _
  · filter_upwards [eventually_ge_atTop 2] with n hn'
    exact fun y hy hu ↦ pareto_shape_contact_fit hn' y hy hu hs
  · exact pareto2_held_scale_joint hs hq sample

end Asymptotics.ParetoClanContact

end
