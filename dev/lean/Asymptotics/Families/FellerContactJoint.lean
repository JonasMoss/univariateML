module

public import Asymptotics.Families.FellerContactExpansion
public import Asymptotics.Families.FellerContactFit
public import Asymptotics.Families.FellerContactOracle
import all Asymptotics.Threshold.JumpReduction

set_option linter.style.header false

/-!
# Joint Feller–Pareto fits at unit lower power

At any true threshold the minimizing observation contributes one term
to the nuisance likelihood. The resulting fit has the same first-order
fluctuation as the inverse-information score at the true threshold.
This gives independence from the exponential endpoint error.

## Deviations

Power and lower shape are held, with product one. Exactly one of upper
shape and scale is free. Existence is eventual and the limits concern
exact joint fits with failure probability tending to zero at fixed truth.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real

namespace Asymptotics.FellerContact

open ParetoClanEdgeScore ParetoClanMixed ParetoClanConditionalUnitFit Threshold
open ParetoClanMoving ParetoClanEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : GB2.Parameter} {i : Fin 4}

/-- The closed density product with threshold and one nuisance free. -/
noncomputable def product (p : GB2.Parameter) (i : Fin 4) {n : ℕ} (x : Fin n → ℝ)
    (a : ℝ × ℝ) : ℝ :=
  let b := Function.update (fun j ↦ p j) i a.2
  ParetoClanContact.likelihood (b 3) (b 0) (b 1) (b 2) x a.1

theorem product_iff (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 1) (hi : i = 2 ∨ i = 3)
    {n : ℕ} (x : Fin n → ℝ) (a : ℝ × ℝ) :
    ContactFit x (ell p i) (Ioi 0) a ↔
      0 < a.2 ∧ IsMaxOn (product p i x) {b | 0 < b.2} a := by
  apply contact_product_iff (c := 0)
  · intro b hb hx
    simp only [product, ParetoClanContact.likelihood, add_zero, Real.exp_sum]
    apply Finset.prod_congr rfl
    intro j _
    exact ell_contact hp ha hi (hx j) hb
  · intro b h
    obtain ⟨j, hj⟩ := not_forall.mp h
    have hlt := lt_of_not_ge hj
    apply Finset.prod_eq_zero (Finset.mem_univ j)
    simp [ParetoClanContact.contactDensity, hlt.ne, density, hlt.not_gt]

/-- The true-endpoint score and the maximizer on the full shifted sample
agree to first order, without assuming consistency. -/
theorem linearization (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 1)
    (hi : i = 2 ∨ i = 3) (s : IIDSample P (distanceLaw p)) (a : EstimatorSequence Ω ℝ)
    (hm : JumpMaximizes s (ell p i) (Ioi 0) a) :
    TendstoInMeasure P (fun n w ↦ rootNError a.estimate (p i) n w -
      oracle p (coord i) s n w 0) atTop (fun _ ↦ 0) := by
  let b := fun n w ↦ oracle p (coord i) s n w 0
  have hb : BoundedInProbability P b := by
    have h := oracle_scalar_joint hp ha (coord i) s
    let := isProbabilityMeasure_expMeasure
      (show 0 < coefficient (p 3) (p 0) (p 1) (p 2) from exp_pos _)
    exact boundedInProbability_of_limit (h.continuous_comp continuous_snd)
  have hfit : ∀ᶠ nw in Face.highProbability P, 0 < a.estimate nw.1 nw.2 ∧
      IsMaxOn (total p i s nw.1 nw.2) (Ioi 0) (a.estimate nw.1 nw.2) := by
    rw [Face.highProbability_iff]
    unfold JumpMaximizes at hm
    simp only [← Fin.sum_univ_eq_sum_range] at hm
    exact hm
  obtain ⟨κ, hk, hgap⟩ := quadratic_gap hp (coord i) s
  apply sub_tendsto_of_tight_comparison (X := rootNError a.estimate (p i)) hb
  intro R hR ε hε
  have hq := full_quadratic hp ha hi s (show 0 < R + ε by positivity)
    (show 0 < κ * ε ^ 2 / 2 by positivity)
  filter_upwards [hfit, hq, Face.highProbability_atTop P (eventually_gt_atTop (0 : ℕ))]
    with nw hfit' hq' hn
  obtain ⟨n, w⟩ := nw
  intro hbw
  let x := rootNError a.estimate (p i) n w
  let u := b n w
  let c := trial p i n
  have hs : 0 < sqrt (n : ℝ) := sqrt_pos.mpr (Nat.cast_pos.mpr hn)
  have hc : StrictMono c := fun _ _ h ↦
    add_lt_add_right (mul_lt_mul_of_pos_left h (inv_pos.mpr hs)) _
  have hx : c x = a.estimate n w := by
    simp only [c, trial, x, rootNError, smul_eq_mul, inv_mul_cancel_left₀ hs.ne',
      add_sub_cancel]
  have hm' : 0 < c x ∧ IsMaxOn (total p i s n w) (Ioi 0) (c x) := hx.symm ▸ hfit'
  have hg (z : ℝ) : κ * |z - u| ^ 2 ≤ quadratic p (coord i) s n w (vec u) -
      quadratic p (coord i) s n w (vec z) := by
    have he : vec u = oracle p (coord i) s n w := by
      ext j
      rw [Subsingleton.elim j 0]
      rfl
    rw [he]
    have H := hgap n w (vec z)
    rw [norm_one] at H
    exact H
  have hy (j : Fin n) : 0 ≤ s.obs j w - sampleMin s n w := by
    rw [sampleMin_eq_fin s hn]
    exact sub_nonneg.mpr ((UnivariateML.Endpoint.min_spec hn (fun l : Fin n ↦ s.obs l w)).1 j)
  exact scalar_peak hc hbw hε (hq' u (hbw.trans (le_add_of_nonneg_right hε.le))).1
    hm'.1 hm'.2 (between hp ha hi _ hy) hg (fun z hz ↦ (hq' z hz).2)

/-- The full joint law at an arbitrary physical threshold. -/
theorem joint_law (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 1)
    (hi : i = 2 ∨ i = 3)
    {μ : ℝ} (sample : IIDSample P (law μ (p 3) (p 0) (p 1) (p 2))) :
    let := isProbabilityMeasure_expMeasure
      (show 0 < coefficient (p 3) (p 0) (p 1) (p 2) from exp_pos _)
    ContactLaw sample (ell p i) (Ioi 0) μ (p i)
      ((expMeasure (coefficient (p 3) (p 0) (p 1) (p 2))).prod
        (gaussianReal 0 ((GB2.information p i i)⁻¹).toNNReal)) := by
  let := isProbabilityMeasure_expMeasure
    (show 0 < coefficient (p 3) (p 0) (p 1) (p 2) from exp_pos _)
  let : NullSingletonClass (law μ (p 3) (p 0) (p 1) (p 2)) := by unfold law; infer_instance
  have hD : IsSigmaCompact (Ioi (0 : ℝ)) := by
    let := (isOpen_Ioi (a := (0 : ℝ))).isLocallyClosed.locallyCompactSpace
    exact isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  apply contact_law sample hD ⟨1, one_pos⟩ (ell_continuous hp hi)
    (ell_decreasing hp hi) (fits hp ha hi)
  intro a hm
  let h := translated_law μ (p 3) (p 0) (p 1) (p 2)
  let s : IIDSample P (law 0 (p 3) (p 0) (p 1) (p 2)) := h ▸
    Threshold.mapSample sample (fun x ↦ x - μ) (by fun_prop)
  have hobs (j : ℕ) (w : Ω) : s.obs j w = sample.obs j w - μ :=
    SupportEdge.transport_obs h _ j w
  have hmin (n : ℕ) (w : Ω) : sampleMin s n w = sampleMin sample n w - μ := by
    by_cases hn : 0 < n
    · apply eq_of_forall_lt_iff
      intro v
      rw [lt_sampleMin_iff s hn, lt_sub_iff_add_lt, lt_sampleMin_iff sample hn]
      simp only [hobs, lt_sub_iff_add_lt]
    · have hz : n = 0 := by omega
      subst n
      simpa [sampleMin] using hobs 0 w
  have hm' : JumpMaximizes s (ell p i) (Ioi 0) a := by
    unfold JumpMaximizes at hm ⊢
    simp only [hobs, hmin, sub_sub_sub_cancel_right]
    exact hm
  have H := jump_joint_transfer (A := rootNError a.estimate (p i))
    (X := fun n w ↦ (n : ℝ) * sampleMin s n w)
    (B := fun n w ↦ oracle p (coord i) s n w 0)
    (oracle_scalar_joint hp ha (coord i) s)
    (fun n ↦ (aemeasurable_sampleMin s n).const_mul _)
    (fun n ↦ (((a.measurable_estimate n).sub_const (p i)).const_smul (sqrt (n : ℝ))).aemeasurable)
    (linearization hp ha hi s a hm')
  refine ⟨jump_consistent_of_rootN_tight
    (boundedInProbability_of_limit (H.continuous_comp continuous_snd)), ?_⟩
  simp only [hmin] at H
  exact H

/-- Free threshold and upper shape, with scale held. -/
theorem shape_law (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 1)
    {μ : ℝ} (sample : IIDSample P (law μ (p 3) (p 0) (p 1) (p 2))) :
    let := isProbabilityMeasure_expMeasure
      (show 0 < coefficient (p 3) (p 0) (p 1) (p 2) from exp_pos _)
    ContactLaw sample (ell p 2) (Ioi 0) μ (p 2)
      ((expMeasure (coefficient (p 3) (p 0) (p 1) (p 2))).prod
        (gaussianReal 0 ((GB2.information p 2 2)⁻¹).toNNReal)) :=
  joint_law hp ha (Or.inl rfl) sample

/-- Free threshold and scale, with upper shape held. -/
theorem scale_law (hp : p ∈ GB2.domain) (ha : p 0 * p 1 = 1)
    {μ : ℝ} (sample : IIDSample P (law μ (p 3) (p 0) (p 1) (p 2))) :
    let := isProbabilityMeasure_expMeasure
      (show 0 < coefficient (p 3) (p 0) (p 1) (p 2) from exp_pos _)
    ContactLaw sample (ell p 3) (Ioi 0) μ (p 3)
      ((expMeasure (coefficient (p 3) (p 0) (p 1) (p 2))).prod
        (gaussianReal 0 ((GB2.information p 3 3)⁻¹).toNNReal)) :=
  joint_law hp ha (Or.inr rfl) sample

end Asymptotics.FellerContact

end
