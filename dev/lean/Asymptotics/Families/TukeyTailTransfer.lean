module

public import Asymptotics.Families.TukeySeamEnvelope

set_option linter.style.header false

/-! # Tukey score envelopes at nearby quantile coordinates

A displacement smaller than half the distance to the nearest endpoint
can reduce either tail probability by at most a factor of two. The
resulting squared score envelope has an integrable majorant in the
original coordinate. Multiplying by the distance to the boundary gives
zero at both ends.

## Deviations

None.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory

namespace Asymptotics.TukeyLambdaRegular.Seam

private theorem log_half_bound {x y : ℝ} (hx : 0 < x) (hy : y ≤ 1) (h : x / 2 ≤ y) :
    |log y| ≤ |log x| + 1 := by
  have hxy := log_le_log (half_pos hx) h
  rw [log_div hx.ne' two_ne_zero] at hxy
  rw [abs_of_nonpos (log_nonpos ((half_pos hx).le.trans h) hy)]
  linarith only [hxy, log_le_sub_one_of_pos (two_pos : (0 : ℝ) < 2), neg_le_abs (log x)]

theorem tail_transfer {b : ℝ} (hb : 0 ≤ b) (hb' : b < 1 / 2) (C : ℝ) :
    ∃ h : ℝ → ℝ, Measurable h ∧ IntegrableOn h (Ioo 0 1) ∧
      ∀ u ∈ Ioo (0 : ℝ) 1, ∀ v ∈ Ioo (0 : ℝ) 1, |v-u| < min u (1-u) / 2 →
        C * ((min v (1-v))^(-b) * (1 + (|log v| + |log (1-v)|)^2))^2 ≤ h u := by
  let K := 9 * (1 / 2 : ℝ)^(-b)
  refine ⟨fun u ↦ |C| * (K * (min u (1-u))^(-b) * (1 + (|log u| + |log (1-u)|)^2))^2,
    by fun_prop, (tail_envelope_sq hb' K).const_mul |C|, ?_⟩
  intro u hu v hv h
  have hm := lt_min hu.1 (sub_pos.mpr hu.2)
  have h₀ : u / 2 ≤ v := by linarith [(abs_lt.mp h).1, min_le_left u (1-u)]
  have h₁ : (1-u) / 2 ≤ 1-v := by linarith [(abs_lt.mp h).2, min_le_right u (1-u)]
  have hmin : min u (1-u) / 2 ≤ min v (1-v) :=
    le_min (by linarith [min_le_left u (1-u)]) (by linarith [min_le_right u (1-u)])
  have hp := rpow_le_rpow_of_nonpos (half_pos hm) hmin (neg_nonpos.mpr hb)
  rw [show min u (1-u) / 2 = (1 / 2) * min u (1-u) by ring,
    mul_rpow (by norm_num) hm.le] at hp
  have hlog : |log v| + |log (1-v)| ≤ |log u| + |log (1-u)| + 2 := by
    linarith only [log_half_bound hu.1 hv.2.le h₀,
      log_half_bound (sub_pos.mpr hu.2) (sub_le_self 1 hv.1.le) h₁]
  have hsq : 1 + (|log v| + |log (1-v)|)^2 ≤ 9 * (1 + (|log u| + |log (1-u)|)^2) := by
    have h' := pow_le_pow_left₀ (by positivity) hlog 2
    nlinarith only [h', sq_nonneg (|log u| + |log (1-u)| - 2), sq_nonneg (|log u| + |log (1-u)|)]
  refine mul_le_mul (le_abs_self C) (pow_le_pow_left₀ ?_ ?_ 2) (sq_nonneg _) (abs_nonneg _)
  · exact mul_nonneg (rpow_nonneg (lt_min hv.1 (sub_pos.mpr hv.2)).le _) (by positivity)
  · refine (mul_le_mul hp hsq (by positivity)
      (mul_nonneg (by positivity) (rpow_nonneg hm.le _))).trans_eq ?_
    unfold K
    ring

theorem tail_boundary_zero {b : ℝ} (hb : b < 1 / 2) (C : ℝ) :
    let f := fun u : ℝ ↦ C * min u (1-u) *
      ((min u (1-u))^(-b) * (1 + (|log u| + |log (1-u)|)^2))^2
    Tendsto f (𝓝[>] 0) (𝓝 0) ∧ Tendsto f (𝓝[<] 1) (𝓝 0) := by
  intro f
  have aux (l : Filter ℝ) (hl : Ioo (0 : ℝ) 1 ∈ l)
      (ht : Tendsto (fun u ↦ 1 * (min u (1-u))^(1 / 2 - b) *
        (1 + (|log u| + |log (1-u)|)^2)) l (𝓝 0)) : Tendsto f l (𝓝 0) := by
    have h := (ht.pow 2).const_mul C
    rw [zero_pow (by norm_num : 2 ≠ 0), mul_zero] at h
    refine h.congr' ?_
    filter_upwards [hl] with u hu
    have hm := lt_min hu.1 (sub_pos.mpr hu.2)
    have he : ((min u (1-u))^(1 / 2 - b))^2 = min u (1-u) * ((min u (1-u))^(-b))^2 := by
      rw [sq, ← rpow_add hm, sq, ← rpow_add hm,
        show 1 / 2 - b + (1 / 2 - b) = 1 + (-b + -b) by ring, rpow_add hm, rpow_one]
    unfold f
    rw [one_mul, mul_pow, he, mul_pow]
    ring
  exact ⟨aux _ (Ioo_mem_nhdsGT zero_lt_one) (tail_envelope_zero (sub_pos.mpr hb) 1),
    aux _ (Ioo_mem_nhdsLT zero_lt_one) (tail_envelope_one (sub_pos.mpr hb) 1)⟩

end Asymptotics.TukeyLambdaRegular.Seam
