module

public import UnivariateML.Generic.NIGBessel
public import Mathlib.Analysis.Calculus.Deriv.MeanValue

import Mathlib.Tactic

set_option linter.style.header false

/-! Scalar shape optimization for the all-free half-mass contact. -/

@[expose] public section

namespace UnivariateML.NIG2HalfProfile

open Real Filter Set Finset
open scoped Topology
open UnivariateML.NIGBessel

noncomputable section

/-- The ratio `K₀/K₁`, extended continuously to zero. -/
def ratio (z : ℝ) : ℝ := 1-slope z/scaled z

private theorem scaled_pos {z : ℝ} (hz : 0 ≤ z) : 0 < scaled z :=
  zero_lt_one.trans_le (scaled_small_bounds hz).1

/-- The ratio in the half-contact score is the Bessel ratio at positive shape. -/
theorem ratio_eq_K0_div_K1 {z : ℝ} (hz : 0 < z) : ratio z = K0 z/K1 z := by
  have hs := scaled_pos hz.le
  have he := scaled_sub_slope hz
  unfold ratio K0 K1
  field_simp [hz.ne',hs.ne',exp_ne_zero]
  linarith

private theorem ratio_zero : ratio 0 = 0 := by simp [ratio, slope_at_zero, scaled_zero]

private theorem ratio_continuous : ContinuousOn ratio (Ici 0) := by
  intro z hz
  apply continuousWithinAt_const.sub
  exact (slope_continuousWithinAt hz).div (scaled_continuousOn z hz) (scaled_pos hz).ne'

private theorem scaled_strict : StrictMonoOn scaled (Ici 0) := by
  apply strictMonoOn_of_deriv_pos (convex_Ici 0) scaled_continuousOn
  intro z hz
  rw [interior_Ici] at hz
  rw [(scaled_hasDerivAt hz).deriv]
  exact (slope_bounds hz).1

/-- The Bessel ratio rises strictly from zero on the nonnegative half-line. -/
theorem ratio_strict : StrictMonoOn ratio (Ici 0) := by
  intro a ha b hb hab
  have hb' : 0 < b := lt_of_le_of_lt ha hab
  have hs := (slope_bounds hb').1
  have hscale := scaled_strict ha hb hab
  have hq := div_lt_div_of_pos_left hs (scaled_pos ha) hscale
  have hmon := div_le_div_of_nonneg_right (slope_antitone ha hb hab.le) (scaled_pos ha).le
  unfold ratio
  linarith only [hq.trans_le hmon]

/-- The ratio converges to one at infinite shape. -/
theorem ratio_tendsto_one : Tendsto ratio atTop (𝓝 1) := by
  have ht : Tendsto (fun z : ℝ ↦ (2*z)⁻¹) atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp (tendsto_id.const_mul_atTop (by norm_num : (0:ℝ)<2))
  have hq : Tendsto (fun z ↦ slope z/scaled z) atTop (𝓝 0) := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht ?_ ?_
    · filter_upwards [eventually_gt_atTop (0:ℝ)] with z hz
      exact div_nonneg (slope_bounds hz).1.le (scaled_pos hz.le).le
    · filter_upwards [eventually_gt_atTop (0:ℝ)] with z hz
      have h := div_le_div_of_nonneg_right (slope_bounds hz).2 (scaled_pos hz.le).le
      exact h.trans_eq (by field_simp [(scaled_pos hz.le).ne', hz.ne'])
  change Tendsto (fun z ↦ 1-slope z/scaled z) atTop (𝓝 1)
  simpa only [sub_zero] using (tendsto_const_nhds (x := (1:ℝ))).sub hq

/-- The half-contact log profile after maximizing over the tilt at fixed shape.
`S` is the absolute sum of the signed remote residuals. -/
def logProfile {I : Type*} (J : Finset I) (d : I → ℝ) (S a : ℝ) : ℝ :=
  (∑ i ∈ J, log (scaled (a*d i))) + a*(S-∑ i ∈ J, d i)

/-- The log profile derivative at positive shape. -/
def score {I : Type*} (J : Finset I) (d : I → ℝ) (S a : ℝ) : ℝ :=
  S-∑ i ∈ J, d i*ratio (a*d i)

private theorem logProfile_continuous {I : Type*} (J : Finset I) (d : I → ℝ) (S : ℝ)
    (hd : ∀ i ∈ J, 0 < d i) : ContinuousOn (logProfile J d S) (Ici 0) := by
  unfold logProfile
  apply ContinuousOn.add ?_ (by fun_prop)
  exact continuousOn_finsetSum _ fun i hi ↦
    ((scaled_continuousOn.comp (by fun_prop : ContinuousOn (fun a ↦ a*d i) (Ici 0))
      (fun a ha ↦ mul_nonneg ha (hd i hi).le)).log
      fun a ha ↦ (scaled_pos (mul_nonneg ha (hd i hi).le)).ne')

private theorem score_continuous {I : Type*} (J : Finset I) (d : I → ℝ) (S : ℝ)
    (hd : ∀ i ∈ J, 0 < d i) : ContinuousOn (score J d S) (Ici 0) := by
  unfold score
  apply continuousOn_const.sub
  exact continuousOn_finsetSum _ fun i hi ↦ continuousOn_const.mul
    (ratio_continuous.comp (by fun_prop : ContinuousOn (fun a ↦ a*d i) (Ici 0))
      (fun a ha ↦ mul_nonneg ha (hd i hi).le))

/-- The log derivative is the score from the written half-contact proof. -/
theorem logProfile_hasDerivAt {I : Type*} (J : Finset I) (d : I → ℝ) (S : ℝ)
    (hd : ∀ i ∈ J, 0 < d i) {a : ℝ} (ha : 0 < a) :
    HasDerivAt (logProfile J d S) (score J d S a) a := by
  have hder (i : I) (hi : i ∈ J) :
      HasDerivAt (fun b ↦ log (scaled (b*d i))) (d i*(1-ratio (a*d i))) a := by
    have hp := mul_pos ha (hd i hi)
    have hh : HasDerivAt (fun b ↦ scaled (b*d i)) (d i*slope (a*d i)) a := by
      convert (scaled_hasDerivAt hp).comp a ((hasDerivAt_id a).mul_const (d i)) using 1
      · rfl
      · ring
    convert hh.log (scaled_pos hp.le).ne' using 1
    unfold ratio
    ring
  have h := (HasDerivAt.fun_sum hder).add ((hasDerivAt_id a).mul_const (S-∑ i ∈ J, d i))
  have he : score J d S a =
      (∑ i ∈ J, d i*(1-ratio (a*d i)))+1*(S-∑ i ∈ J, d i) := by
    unfold score
    simp only [one_mul, mul_sub, mul_one, sum_sub_distrib]
    ring
  rw [he]
  exact h


private theorem score_strict {I : Type*} {J : Finset I} (hJ : J.Nonempty)
    (d : I → ℝ) (S : ℝ) (hd : ∀ i ∈ J, 0 < d i) :
    StrictAntiOn (score J d S) (Ici 0) := by
  intro a ha b hb hab
  unfold score
  refine sub_lt_sub_left (sum_lt_sum_of_nonempty hJ fun i hi ↦ ?_) _
  exact mul_lt_mul_of_pos_left
    (ratio_strict (mul_nonneg ha (hd i hi).le) (mul_nonneg hb (hd i hi).le)
      (mul_lt_mul_of_pos_right hab (hd i hi))) (hd i hi)

private theorem score_tendsto {I : Type*} (J : Finset I) (d : I → ℝ) (S : ℝ)
    (hd : ∀ i ∈ J, 0 < d i) :
    Tendsto (score J d S) atTop (𝓝 (S-∑ i ∈ J, d i)) := by
  have hs := tendsto_finsetSum J fun i hi ↦
    (ratio_tendsto_one.comp (tendsto_id.atTop_mul_const (hd i hi))).const_mul (d i)
  change Tendsto (fun a ↦ S-∑ i ∈ J, d i*ratio (a*d i)) _ _
  simpa only [Function.comp_apply, id_eq, mul_one] using (tendsto_const_nhds (x := S)).sub hs

/-- When the signed remote sum is zero, the half-contact scalar shape
maximum is uniquely at the Cauchy endpoint. -/
theorem endpoint_is_strict_max {I : Type*} {J : Finset I} (hJ : J.Nonempty)
    (d : I → ℝ) (hd : ∀ i ∈ J, 0 < d i) {a : ℝ} (ha : 0 < a) :
    logProfile J d 0 a < logProfile J d 0 0 := by
  have hscore : score J d 0 0 = 0 := by simp [score,ratio_zero]
  have hanti : StrictAntiOn (logProfile J d 0) (Ici 0) := by
    refine strictAntiOn_of_deriv_neg (convex_Ici _) (logProfile_continuous J d 0 hd) ?_
    intro b hb
    rw [interior_Ici] at hb
    rw [(logProfile_hasDerivAt J d 0 hd hb).deriv]
    exact (score_strict hJ d 0 hd (by simp) hb.le hb).trans_eq hscore
  exact hanti (by simp) ha.le ha

/-- On an interior half-mass atom with nonzero signed remote sum, the
unique positive score root strictly maximizes the scalar shape profile. -/
theorem root_is_strict_max {I : Type*} {J : Finset I} (hJ : J.Nonempty)
    (d : I → ℝ) (hd : ∀ i ∈ J, 0 < d i) {S : ℝ}
    (hS : 0 < S) (hgap : S < ∑ i ∈ J, d i) :
    ∃ a > 0, score J d S a = 0 ∧
      (∀ b > 0, score J d S b = 0 → b = a) ∧
      ∀ b ≥ 0, b ≠ a → logProfile J d S b < logProfile J d S a := by
  have hzero : score J d S 0 = S := by simp [score,ratio_zero]
  have hneg := (score_tendsto J d S hd).eventually
    (eventually_lt_nhds (sub_neg.mpr hgap))
  obtain ⟨B,hB,hneg⟩ := ((eventually_gt_atTop (0:ℝ)).and hneg).exists
  obtain ⟨a, ha, har⟩ : ∃ a ∈ Icc 0 B, score J d S a = 0 :=
    intermediate_value_Icc' hB.le
      ((score_continuous J d S hd).mono (fun _ hb ↦ hb.1))
      ⟨hneg.le, hzero.symm ▸ hS.le⟩
  have ha' : 0 < a := by
    by_contra! h
    have he := le_antisymm h ha.1
    rw [he,hzero] at har
    exact hS.ne' har
  refine ⟨a,ha',har,?_,?_⟩
  · intro b hb hbr
    exact (score_strict hJ d S hd).injOn hb.le ha'.le (hbr.trans har.symm)
  · intro b hb hne
    rcases lt_or_gt_of_ne hne with hba | hab
    · have hmono : StrictMonoOn (logProfile J d S) (Icc 0 a) := by
        refine strictMonoOn_of_deriv_pos (convex_Icc _ _)
          ((logProfile_continuous J d S hd).mono (fun _ hc ↦ hc.1)) ?_
        intro t ht
        rw [interior_Icc] at ht
        rw [(logProfile_hasDerivAt J d S hd ht.1).deriv, ← har]
        exact score_strict hJ d S hd ht.1.le ha'.le ht.2
      exact hmono ⟨hb,hba.le⟩ (right_mem_Icc.mpr ha'.le) hba
    · have hanti : StrictAntiOn (logProfile J d S) (Ici a) := by
        refine strictAntiOn_of_deriv_neg (convex_Ici _)
          ((logProfile_continuous J d S hd).mono (fun _ hc ↦ ha'.le.trans hc)) ?_
        intro t ht
        rw [interior_Ici] at ht
        have ht₀ := ha'.trans ht
        rw [(logProfile_hasDerivAt J d S hd ht₀).deriv, ← har]
        exact score_strict hJ d S hd ha'.le ht₀.le ht
      exact hanti (le_refl a) hab.le hab

/-- The sign-optimized remote product equals its Cauchy value multiplied
by the exponential of the scalar log profile. -/
theorem remote_product_eq_profile {I : Type*} (J : Finset I) (y : I → ℝ)
    {a : ℝ} (ha : 0 ≤ a) :
    let S := ∑ i ∈ J, y i
    let b := if 0 ≤ S then a else -a
    (∏ i ∈ J, scaled (a*|y i|)/(π*|y i|^2)*exp (-(a*|y i|-b*y i))) =
      (∏ i ∈ J, 1/(π*|y i|^2))*exp (logProfile J (fun i ↦ |y i|) |S| a) := by
  classical
  dsimp only
  let S := ∑ i ∈ J, y i
  let b := if 0 ≤ S then a else -a
  have htilt : b*S = a*|S| := by
    dsimp [b]
    split_ifs with h
    · simp [abs_of_nonneg h]
    · rw [abs_of_neg (lt_of_not_ge h)]
      ring
  have he : (∑ i ∈ J, -(a*|y i|-b*y i)) = a*(|S|-∑ i ∈ J, |y i|) := by
    simp only [neg_sub, sum_sub_distrib, ← mul_sum]
    change b*S-a*(∑ i ∈ J, |y i|) = _
    rw [htilt]
    ring
  have hp : exp (∑ i ∈ J, log (scaled (a*|y i|))) =
      ∏ i ∈ J, scaled (a*|y i|) := by
    rw [exp_sum]
    exact prod_congr rfl fun i _ ↦ exp_log (scaled_pos (mul_nonneg ha (abs_nonneg _)))
  have hprod :
      (∏ i ∈ J, scaled (a*|y i|)/(π*|y i|^2)) =
        (∏ i ∈ J, 1/(π*|y i|^2))*(∏ i ∈ J, scaled (a*|y i|)) := by
    rw [← prod_mul_distrib]
    exact prod_congr rfl fun i _ ↦ by ring
  change (∏ i ∈ J, scaled (a*|y i|)/(π*|y i|^2)*exp (-(a*|y i|-b*y i))) = _
  rw [prod_mul_distrib, ← exp_sum, he, hprod, logProfile, exp_add, hp]
  ring

/-- Remote observations on both sides of the atom give the strict gap
needed for the score to have a negative limit. -/
theorem signed_sum_lt_distance_sum {I : Type*} {J : Finset I}
    (y : I → ℝ) (hneg : ∃ i ∈ J, y i < 0) (hpos : ∃ i ∈ J, 0 < y i) :
    |∑ i ∈ J, y i| < ∑ i ∈ J, |y i| := by
  have hp : (∑ i ∈ J, y i) < ∑ i ∈ J, |y i| := by
    refine sum_lt_sum (fun i _ ↦ le_abs_self _) ?_
    obtain ⟨i,hi,h⟩ := hneg
    exact ⟨i,hi,by rw [abs_of_neg h]; linarith⟩
  have hm : (∑ i ∈ J, -y i) < ∑ i ∈ J, |y i| := by
    refine sum_lt_sum (fun i _ ↦ neg_le_abs _) ?_
    obtain ⟨i,hi,h⟩ := hpos
    exact ⟨i,hi,by rw [abs_of_pos h]; linarith⟩
  rw [sum_neg_distrib] at hm
  exact abs_lt.mpr ⟨by linarith, hp⟩

end
end UnivariateML.NIG2HalfProfile
end
