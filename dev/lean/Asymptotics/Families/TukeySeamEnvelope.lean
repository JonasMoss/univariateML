module

public import Asymptotics.Families.TukeySeamScore
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
import Mathlib.Analysis.SpecialFunctions.Integrability.Basic

set_option linter.style.header false

/-! # Endpoint estimates for Tukey score and flux envelopes

A positive power of the distance to the nearest endpoint absorbs the squared
logarithms. Factoring out a small such power leaves a square-integrable
power whenever the original singularity has exponent below one half.

## Deviations

None.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory
namespace Asymptotics.TukeyLambdaRegular.Seam

theorem tail_envelope_zero {b : ℝ} (hb : 0 < b) (C : ℝ) :
    Tendsto (fun u ↦ C * (min u (1-u))^b * (1 + (|log u| + |log (1-u)|)^2))
      (𝓝[>] 0) (𝓝 0) := by
  have ht : Tendsto (fun t : ℝ ↦ t) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have hr : 0 < b/2 := half_pos hb
  have hp : Tendsto (fun t : ℝ ↦ t^(b/2)) (𝓝[>] 0) (𝓝 0) := by
    simpa [Real.zero_rpow hr.ne'] using ht.rpow_const (Or.inr hr.le)
  have hleft : Tendsto (fun t : ℝ ↦ |log t| * t^(b/2)) (𝓝[>] 0) (𝓝 0) := by
    have h := (tendsto_log_mul_rpow_nhdsGT_zero hr).abs
    rw [abs_zero] at h
    refine h.congr' ?_
    filter_upwards [self_mem_nhdsWithin] with t (ht : 0 < t)
    rw [abs_mul, abs_of_pos (rpow_pos_of_pos ht _)]
  have hright : Tendsto (fun t : ℝ ↦ |log (1-t)| * t^(b/2)) (𝓝[>] 0) (𝓝 0) := by
    have h := ((tendsto_const_nhds (x := (1:ℝ))).sub ht).log (by norm_num)
    simpa only [mul_zero] using h.abs.mul hp
  have h := ((hp.pow 2).add ((hleft.add hright).pow 2)).const_mul C
  norm_num at h
  refine h.congr' ?_
  filter_upwards [self_mem_nhdsWithin, ht.eventually (gt_mem_nhds (by norm_num : (0:ℝ) < 1 / 2))]
    with t (ht : 0 < t) (ht' : t < 1 / 2)
  rw [min_eq_left (by linarith : t ≤ 1-t),
    show t^b = (t^(b/2))^2 by rw [sq, ←rpow_add ht, add_halves]]
  ring

theorem tail_envelope_one {b : ℝ} (hb : 0 < b) (C : ℝ) :
    Tendsto (fun u ↦ C * (min u (1-u))^b * (1 + (|log u| + |log (1-u)|)^2))
      (𝓝[<] 1) (𝓝 0) := by
  have ht : Tendsto (fun t : ℝ ↦ 1-t) (𝓝[<] 1) (𝓝[>] 0) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨?_, ?_⟩
    · have h : Tendsto (fun t : ℝ ↦ t) (𝓝[<] 1) (𝓝 1) := nhdsWithin_le_nhds
      simpa using (tendsto_const_nhds (x := (1:ℝ))).sub h
    · filter_upwards [self_mem_nhdsWithin] with u hu
      exact sub_pos.mpr hu
  refine ((tail_envelope_zero hb C).comp ht).congr fun u ↦ ?_
  simp only [Function.comp_apply, sub_sub_cancel, min_comm (1-u), add_comm |log (1-u)|]

private theorem tail_continuousAt (b C : ℝ) {u : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1) :
    ContinuousAt (fun t ↦ C * (min t (1-t))^b * (1 + (|log t| + |log (1-t)|)^2)) u := by
  have hv := sub_pos.mpr hu.2
  have hm := lt_min hu.1 hv
  have hid : ContinuousAt (fun t : ℝ ↦ t) u := continuousAt_id
  have hsub : ContinuousAt (fun t : ℝ ↦ 1-t) u := continuousAt_const.sub hid
  exact (continuousAt_const.mul ((hid.min hsub).rpow_const (Or.inl hm.ne'))).mul
    (continuousAt_const.add (((hid.log hu.1.ne').abs.add (hsub.log hv.ne').abs).pow 2))

private theorem tail_continuousOn {b : ℝ} (hb : 0 < b) (C : ℝ) :
    ContinuousOn (fun u ↦ C * (min u (1-u))^b * (1 + (|log u| + |log (1-u)|)^2))
      (Icc (0 : ℝ) 1) := by
  intro u hu
  rcases hu.1.eq_or_lt with rfl|hu0
  · refine ContinuousWithinAt.mono (s := Icc 0 1) (t := insert 0 (Ioi 0)) ?_
      (fun t ht ↦ ht.1.eq_or_lt.imp Eq.symm id)
    rw [continuousWithinAt_insert_self, ContinuousWithinAt]
    simpa [zero_rpow hb.ne'] using tail_envelope_zero hb C
  rcases hu.2.eq_or_lt with rfl|hu1
  · refine ContinuousWithinAt.mono (s := Icc 0 1) (t := insert 1 (Iio 1)) ?_
      (fun t ht ↦ ht.2.eq_or_lt)
    rw [continuousWithinAt_insert_self, ContinuousWithinAt]
    simpa [zero_rpow hb.ne'] using tail_envelope_one hb C
  exact (tail_continuousAt b C ⟨hu0,hu1⟩).continuousWithinAt

theorem tail_envelope_sq {a : ℝ} (ha : a < 1 / 2) (C : ℝ) :
    IntegrableOn (fun u ↦ (C * (min u (1-u))^(-a) * (1 + (|log u| + |log (1-u)|)^2))^2)
      (Ioo (0 : ℝ) 1) := by
  let b := (1 / 2-a)/2
  have hb : 0 < b := half_pos (sub_pos.mpr ha)
  obtain ⟨M,hM⟩ := isCompact_Icc.exists_bound_of_continuousOn (tail_continuousOn hb C)
  let s := (-a-b)*2
  have hs : -1 < s := by dsimp [s,b]; linarith
  have hi : IntervalIntegrable (fun u : ℝ ↦ u^s) volume 0 1 :=
    intervalIntegral.intervalIntegrable_rpow' hs
  have hj : IntervalIntegrable (fun u : ℝ ↦ (1-u)^s) volume 0 1 := by
    simpa using hi.symm.comp_sub_left 1
  have h := ((hi.add hj).const_mul (M^2)).1.mono_set Ioo_subset_Ioc_self
  apply h.mono'
  · apply ContinuousOn.aestronglyMeasurable _ measurableSet_Ioo
    exact fun u hu ↦ ((tail_continuousAt (-a) C hu).pow 2).continuousWithinAt
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
  have hv := sub_pos.mpr hu.2
  have hm := lt_min hu.1 hv
  have hbound := pow_le_pow_left₀ (norm_nonneg _) (hM u (Ioo_subset_Icc_self hu)) 2
  rw [Real.norm_eq_abs, sq_abs] at hbound
  have hmin : (min u (1-u))^s ≤ u^s + (1-u)^s := by
    rcases le_total u (1-u) with h|h
    · rw [min_eq_left h]
      exact le_add_of_nonneg_right (Real.rpow_nonneg hv.le _)
    · rw [min_eq_right h]
      exact le_add_of_nonneg_left (Real.rpow_nonneg hu.1.le _)
  rw [Real.norm_of_nonneg (sq_nonneg _)]
  refine le_trans (le_of_eq ?_) (mul_le_mul hbound hmin (rpow_nonneg hm.le _) (sq_nonneg M))
  have he : (min u (1-u))^s = ((min u (1-u))^(-a-b))^2 := by
    simpa [s] using Real.rpow_mul_natCast hm.le (-a-b) 2
  rw [he, ←mul_pow, show (min u (1-u))^(-a) =
    (min u (1-u))^b * (min u (1-u))^(-a-b) by rw [←rpow_add hm]; ring_nf]
  ring

end Asymptotics.TukeyLambdaRegular.Seam
