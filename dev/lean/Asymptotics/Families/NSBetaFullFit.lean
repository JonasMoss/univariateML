module

public import Asymptotics.Families.NSBetaFullLaw

set_option linter.style.header false

/-!
# Full nonstandard beta fit at a unit moving shape

The distances from the held endpoint have a power likelihood. The largest
distance estimates the width. The opposite shape uses every observation,
including the contact, in the power fit. The translations back to physical
endpoints preserve likelihood comparisons, including outside the support.

## Deviations

The free endpoint is inclusive. The formulas are totalized at sample size
zero. Almost sure uniqueness is asserted from sample size two onwards.
-/

@[expose] public section

open Set Filter MeasureTheory ProbabilityTheory Real
open UnivariateML.Endpoint (likelihoodOn)
open UnivariateML.Endpoint.ParetoPower (fit gap)
open UnivariateML.NonstandardBeta (logLik)

namespace Asymptotics.NSBetaEdge
open UnivariateML.Endpoint

variable {n : ℕ}

/-- Full fit in width and opposite shape, ordered as in the power model. -/
noncomputable def fullWidthFit (d : Fin n → ℝ) : ℝ × ℝ :=
  if h : 0 < n then fit .power h d none none else (0, 0)

/-- The contact contributes zero log gap, but the numerator is still `n`. -/
theorem fullWidthFit_eq (hn : 0 < n) {d : Fin n → ℝ} (hd : ∀ i, 0 < d i) :
    let W := UnivariateML.Endpoint.sampleMax hn d
    fullWidthFit d = (W, (n : ℝ) / ∑ i, log (W / d i)) := by
  intro W
  have hW : 0 < W := (hd ⟨0, hn⟩).trans_le
    (Finset.le_max' _ _ (Finset.mem_image.mpr ⟨_, Finset.mem_univ _, rfl⟩))
  rw [fullWidthFit, dite_eq_left hn, ← ParetoPower.power_gap hd hW]
  rfl

/-- Lower endpoint and upper-side shape with upper endpoint `U` held. -/
noncomputable def lowerFullFit (U : ℝ) (x : Fin n → ℝ) : ℝ × ℝ :=
  let p := fullWidthFit (fun i ↦ U - x i)
  (U - p.1, p.2)

/-- Upper endpoint and lower-side shape with lower endpoint `L` held. -/
noncomputable def upperFullFit (L : ℝ) (x : Fin n → ℝ) : ℝ × ℝ :=
  let p := fullWidthFit (fun i ↦ x i - L)
  (L + p.1, p.2)

/-- The lower estimate is the sample minimum, with shape fitted to all
distances from the held upper endpoint. -/
theorem lowerFullFit_eq (hn : 0 < n) {U : ℝ} {x : Fin n → ℝ} (hx : ∀ i, x i < U) :
    let m := UnivariateML.Endpoint.sampleMin hn x
    lowerFullFit U x = (m, (n : ℝ) / ∑ i, log ((U - m) / (U - x i))) := by
  intro m
  have he : UnivariateML.Endpoint.sampleMax hn (fun i ↦ U - x i) = U - m := by
    apply eq_of_forall_gt_iff
    intro t
    unfold m UnivariateML.Endpoint.sampleMin UnivariateML.Endpoint.sampleMax
    simp only [Finset.max'_lt_iff, Finset.forall_mem_image, Finset.mem_univ, true_implies,
      sub_lt_comm (a := U), Finset.lt_min'_iff]
  unfold lowerFullFit
  rw [fullWidthFit_eq hn (fun i ↦ sub_pos.mpr (hx i))]
  simp only [he, sub_sub_cancel]

/-- The upper estimate is the sample maximum, with shape fitted to all
distances from the held lower endpoint. -/
theorem upperFullFit_eq (hn : 0 < n) {L : ℝ} {x : Fin n → ℝ} (hx : ∀ i, L < x i) :
    let M := UnivariateML.Endpoint.sampleMax hn x
    upperFullFit L x = (M, (n : ℝ) / ∑ i, log ((M - L) / (x i - L))) := by
  intro M
  have he : UnivariateML.Endpoint.sampleMax hn (fun i ↦ x i - L) = M - L := by
    apply eq_of_forall_gt_iff
    intro t
    unfold M UnivariateML.Endpoint.sampleMax
    simp only [Finset.max'_lt_iff, Finset.forall_mem_image, Finset.mem_univ, true_implies,
      sub_lt_iff_lt_add]
  unfold upperFullFit
  rw [fullWidthFit_eq hn (fun i ↦ sub_pos.mpr (hx i))]
  simp only [he, add_sub_cancel]

/-- The lower-end fit uses the closed moving endpoint. -/
noncomputable def lowerFullLikelihood (U : ℝ) (x : Fin n → ℝ) : ℝ × ℝ → ℝ :=
  likelihoodOn {p | ∀ i, p.1 ≤ x i ∧ x i < U} (fun p ↦ logLik x p.1 U (1, p.2))

/-- The upper-end fit uses the closed moving endpoint. -/
noncomputable def upperFullLikelihood (L : ℝ) (x : Fin n → ℝ) : ℝ × ℝ → ℝ :=
  likelihoodOn {p | ∀ i, L < x i ∧ x i ≤ p.1} (fun p ↦ logLik x L p.1 (p.2, 1))

private theorem power_log_eq {d : Fin n → ℝ} {W b : ℝ}
    (hd : ∀ i, 0 < d i) (hW : 0 < W) (hb : 0 < b) :
    logLik d 0 W (b, 1) = ParetoPower.logLik .power d (W, b) := by
  have hB : UnivariateML.Beta.logBeta (b, 1) = -log b := by
    unfold UnivariateML.Beta.logBeta UnivariateML.Beta.normalizer
    rw [Gamma_one, mul_one, Gamma_add_one hb.ne', log_div (Gamma_pos_of_pos hb).ne'
      (mul_pos hb (Gamma_pos_of_pos hb)).ne', log_mul hb.ne' (Gamma_pos_of_pos hb).ne']
    ring
  simp only [logLik, ParetoPower.logLik, gap, ParetoPower.Family.orient, hB, sub_zero,
    sub_self, zero_mul, add_zero]
  simp_rw [log_div (hd _).ne' hW.ne']
  simp only [Finset.sum_sub_distrib, ← Finset.mul_sum, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul, Finset.sum_neg_distrib]
  ring

theorem lowerFullLikelihood_eq (x : Fin n → ℝ) {U : ℝ} {p : ℝ × ℝ}
    (hp : p.1 < U ∧ 0 < p.2) :
    lowerFullLikelihood U x p =
    ParetoPower.likelihood .power (fun i ↦ U - x i) (U - p.1, p.2) := by
  classical
  have hs : (∀ i, p.1 ≤ x i ∧ x i < U) ↔
      (U - p.1, p.2) ∈ ParetoPower.support .power (fun i ↦ U - x i) := by
    simp only [ParetoPower.support, mem_ofPred_eq, ParetoPower.Family.orient,
      neg_le_neg_iff, sub_le_sub_iff_left, sub_pos, and_comm]
  unfold lowerFullLikelihood ParetoPower.likelihood likelihoodOn
  simp only [mem_ofPred_eq]
  rw [if_congr hs rfl rfl]
  split_ifs with h
  · have h := hs.mpr h
    rw [← power_log_eq (fun i ↦ sub_pos.mpr (h i).2) (sub_pos.mpr hp.1) hp.2]
    simp [logLik, NSBetaOneEdge.logBeta_swap zero_lt_one hp.2]
  · rfl

theorem upperFullLikelihood_eq (x : Fin n → ℝ) {L : ℝ} {p : ℝ × ℝ}
    (hp : L < p.1 ∧ 0 < p.2) :
    upperFullLikelihood L x p =
    ParetoPower.likelihood .power (fun i ↦ x i - L) (p.1 - L, p.2) := by
  classical
  have hs : (∀ i, L < x i ∧ x i ≤ p.1) ↔
      (p.1 - L, p.2) ∈ ParetoPower.support .power (fun i ↦ x i - L) := by
    simp only [ParetoPower.support, mem_ofPred_eq, ParetoPower.Family.orient,
      neg_le_neg_iff, sub_le_sub_iff_right, sub_pos]
  unfold upperFullLikelihood ParetoPower.likelihood likelihoodOn
  simp only [mem_ofPred_eq]
  rw [if_congr hs rfl rfl]
  split_ifs with h
  · have h := hs.mpr h
    rw [← power_log_eq (fun i ↦ sub_pos.mpr (h i).1) (sub_pos.mpr hp.1) hp.2]
    simp [logLik]
  · rfl

private theorem max_iff_transfer {D : Set (ℝ × ℝ)} {L : ℝ × ℝ → ℝ}
    {d : Fin n → ℝ} (e : (ℝ × ℝ) ≃ (ℝ × ℝ))
    (hD : ∀ p, p ∈ D ↔ e p ∈ ParetoPower.domain none none)
    (hL : ∀ p ∈ D, L p = ParetoPower.likelihood .power d (e p))
    (H : ∀ p, (p ∈ ParetoPower.domain none none ∧
      IsMaxOn (ParetoPower.likelihood .power d) (ParetoPower.domain none none) p) ↔
        p = fullWidthFit d) (p : ℝ × ℝ) :
    (p ∈ D ∧ IsMaxOn L D p) ↔ p = e.symm (fullWidthFit d) := by
  rw [e.eq_symm_apply, ← H]
  constructor
  · rintro ⟨hp, hm⟩
    refine ⟨(hD p).mp hp, ?_⟩
    intro q hq
    have hq' : e.symm q ∈ D := (hD _).mpr (by rwa [Equiv.apply_symm_apply])
    have hh : L (e.symm q) ≤ L p := hm hq'
    rwa [hL _ hq', hL _ hp, Equiv.apply_symm_apply] at hh
  · rintro ⟨hp, hm⟩
    refine ⟨(hD p).mpr hp, ?_⟩
    intro q hq
    change L q ≤ L p
    rw [hL _ hq, hL _ ((hD p).mpr hp)]
    exact hm ((hD q).mp hq)

private def lowerWidthEquiv (U : ℝ) : (ℝ × ℝ) ≃ (ℝ × ℝ) where
  toFun p := (U - p.1, p.2)
  invFun p := (U - p.1, p.2)
  left_inv p := by simp
  right_inv p := by simp

private def upperWidthEquiv (L : ℝ) : (ℝ × ℝ) ≃ (ℝ × ℝ) where
  toFun p := (p.1 - L, p.2)
  invFun p := (L + p.1, p.2)
  left_inv p := by simp
  right_inv p := by simp

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem power_max_ae {A b : ℝ} (hA : 0 < A)
    (s : IIDSample P (Threshold.powerLaw A b)) :
    ∀ᵐ w ∂P, ∀ n : ℕ, 2 ≤ n →
      let d := fun i : Fin n ↦ s.obs i w
      ∀ p, (p ∈ ParetoPower.domain none none ∧
        IsMaxOn (ParetoPower.likelihood .power d) (ParetoPower.domain none none) p) ↔
          p = fullWidthFit d := by
  apply ae_all_iff.mpr
  intro n
  by_cases hn : 2 ≤ n
  · filter_upwards [Threshold.power_fit_unique_ae hA s hn] with w hw
    exact fun _ ↦ hw
  · exact ae_of_all _ fun _ h ↦ (hn h).elim

local notation "W" => EuclideanSpace ℝ (Fin 4)
variable {z : W}

/-- With the upper endpoint fixed, the lower endpoint and the opposite shape
have a unique full MLE with independent exponential and Gaussian limits. -/
theorem lower_full_fit (hz : z 0 < z 1 ∧ 0 < z 2 ∧ 0 < z 3) (ha : z 2 = 1)
    (sample : IIDSample P (NSBetaJoint.physicalLaw z)) :
    let := isProbabilityMeasure_expMeasure (div_pos hz.2.2 (sub_pos.mpr hz.1))
    let x := fun n w (i : Fin n) ↦ sample.obs i w
    let D := {p : ℝ × ℝ | p.1 < z 1 ∧ 0 < p.2}
    let m := fun n w ↦ lowerFullFit (z 1) (x n w)
    (∀ᵐ w ∂P, ∀ n : ℕ, 2 ≤ n → ∀ p,
      (p ∈ D ∧ IsMaxOn (lowerFullLikelihood (z 1) (x n w)) D p) ↔ p = m n w) ∧
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n : ℝ) * ((m n w).1 - z 0),
      sqrt n * ((m n w).2 - z 3))) atTop id (fun _ ↦ P)
      ((expMeasure (z 3 / (z 1 - z 0))).prod (gaussianReal 0 (z 3 ^ 2).toNNReal)) := by
  intro _ x D m
  let s : IIDSample P (Threshold.powerLaw (z 1 - z 0) (z 3)) :=
    lower_power_law hz ha ▸ Threshold.mapSample sample (fun u ↦ z 1 - u) (by fun_prop)
  have hd (n : ℕ) (w : Ω) : (fun i : Fin n ↦ s.obs i w) = fun i ↦ z 1 - x n w i := by
    funext i
    exact SupportEdge.transport_obs (lower_power_law hz ha) _ i w
  constructor
  · filter_upwards [power_max_ae (sub_pos.mpr hz.1) s] with w hw
    intro n hn
    have H := hw n hn
    rw [hd] at H
    exact max_iff_transfer (D := D) (L := lowerFullLikelihood (z 1) (x n w))
      (lowerWidthEquiv (z 1))
      (fun p ↦ by simp [D, ParetoPower.domain, lowerWidthEquiv])
      (fun _ hp ↦ lowerFullLikelihood_eq _ hp) H
  · apply (Threshold.power_joint_limit (sub_pos.mpr hz.1) hz.2.2 s).congr _
      (ae_of_all _ fun _ ↦ rfl)
    intro n
    exact ae_of_all _ fun w ↦ by
      have he : Threshold.powerFit s n w = fullWidthFit (fun i ↦ z 1 - x n w i) := by
        rw [← hd]
        rfl
      dsimp only [m, lowerFullFit]
      rw [he]
      congr 2
      ring

/-- With the lower endpoint fixed, the upper endpoint and the opposite shape
have a unique full MLE with independent exponential and Gaussian limits. -/
theorem upper_full_fit (hz : z 0 < z 1 ∧ 0 < z 2 ∧ 0 < z 3) (hb : z 3 = 1)
    (sample : IIDSample P (NSBetaJoint.physicalLaw z)) :
    let := isProbabilityMeasure_expMeasure (div_pos hz.2.1 (sub_pos.mpr hz.1))
    let x := fun n w (i : Fin n) ↦ sample.obs i w
    let D := {p : ℝ × ℝ | z 0 < p.1 ∧ 0 < p.2}
    let m := fun n w ↦ upperFullFit (z 0) (x n w)
    (∀ᵐ w ∂P, ∀ n : ℕ, 2 ≤ n → ∀ p,
      (p ∈ D ∧ IsMaxOn (upperFullLikelihood (z 0) (x n w)) D p) ↔ p = m n w) ∧
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n : ℝ) * (z 1 - (m n w).1),
      sqrt n * ((m n w).2 - z 2))) atTop id (fun _ ↦ P)
      ((expMeasure (z 2 / (z 1 - z 0))).prod (gaussianReal 0 (z 2 ^ 2).toNNReal)) := by
  intro _ x D m
  let s : IIDSample P (Threshold.powerLaw (z 1 - z 0) (z 2)) :=
    upper_power_law hz hb ▸ Threshold.mapSample sample (fun u ↦ u - z 0) (by fun_prop)
  have hd (n : ℕ) (w : Ω) : (fun i : Fin n ↦ s.obs i w) = fun i ↦ x n w i - z 0 := by
    funext i
    exact SupportEdge.transport_obs (upper_power_law hz hb) _ i w
  constructor
  · filter_upwards [power_max_ae (sub_pos.mpr hz.1) s] with w hw
    intro n hn
    have H := hw n hn
    rw [hd] at H
    exact max_iff_transfer (D := D) (L := upperFullLikelihood (z 0) (x n w))
      (upperWidthEquiv (z 0))
      (fun p ↦ by simp [D, ParetoPower.domain, upperWidthEquiv])
      (fun _ hp ↦ upperFullLikelihood_eq _ hp) H
  · apply (Threshold.power_joint_limit (sub_pos.mpr hz.1) hz.2.1 s).congr _
      (ae_of_all _ fun _ ↦ rfl)
    intro n
    exact ae_of_all _ fun w ↦ by
      have he : Threshold.powerFit s n w = fullWidthFit (fun i ↦ x n w i - z 0) := by
        rw [← hd]
        rfl
      dsimp only [m, upperFullFit]
      rw [he]
      congr 2
      ring

end Asymptotics.NSBetaEdge

end
