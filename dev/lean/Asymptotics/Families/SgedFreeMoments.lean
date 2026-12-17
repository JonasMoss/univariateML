module

public import Asymptotics.Families.Rate2EndpointCriterion

set_option linter.style.header false

/-! # Reported SGED moments at a uniform law with varying skew

Use outward displacements from the endpoints of the unit interval.
Each side contributes its displacement minus Euler's constant times
its temperature. The width fraction need not converge, even when both
temperatures vanish. The variance factor interpolates exactly between
the half and symmetric cases, whose first derivatives agree.

## Deviations

These are deterministic limits for convergent trials. Localization and
convergence of maximizing trials are separate questions.
-/

@[expose] public section
open Real Filter Topology Set
namespace Asymptotics.SgedFreeMoments
open Rate2EndpointCriterion Twopiece3SgedUniformChart

noncomputable def mean (n : ℕ) (l r w t : ℝ) :=
  join n l r w + halfExt (t / n) * (1 - 2 * w) * totalWidth n l r

noncomputable def sd (n : ℕ) (l r w t : ℝ) :=
  totalWidth n l r * sqrt (varianceExt (t / n) w)

noncomputable def report (n : ℕ) (l r w t : ℝ) :=
  (n * (mean n l r w t - 1 / 2), n * (sd n l r w t - 1 / sqrt 12))

noncomputable def result (L R P Q : ℝ) :=
  ((R - L - eulerMascheroniConstant * (Q - P)) / 2,
   (L + R - eulerMascheroniConstant * (P + Q)) / sqrt 12)

variable {u : ℕ → ℕ} {l r w t : ℕ → ℝ} {L R P Q T : ℝ}

theorem width_limit (hu : Tendsto u atTop atTop)
    (hl : Tendsto l atTop (𝓝 L)) (hr : Tendsto r atTop (𝓝 R)) :
    Tendsto (fun j ↦ totalWidth (u j) (l j) (r j)) atTop (𝓝 1) := by
  simpa only [add_zero] using!
    ((hl.add hr).div_atTop (tendsto_natCast_atTop_atTop.comp hu)).const_add 1

theorem total_limit (hp : Tendsto (fun j ↦ w j * t j) atTop (𝓝 P))
    (hq : Tendsto (fun j ↦ (1 - w j) * t j) atTop (𝓝 Q)) :
    Tendsto t atTop (𝓝 (P + Q)) := by
  apply (hp.add hq).congr
  intro j
  ring

private theorem slope_limit {f : ℝ → ℝ} {a : ℝ} (hf : HasDerivAt f a 0)
    (hu : Tendsto u atTop atTop) (ht : Tendsto t atTop (𝓝 T)) :
    Tendsto (fun j ↦ dslope f 0 (t j / u j)) atTop (𝓝 a) := by
  have h := (continuousAt_dslope_same.mpr hf.differentiableAt).tendsto
  rw [dslope_same, hf.deriv] at h
  exact h.comp (ht.div_atTop (tendsto_natCast_atTop_atTop.comp hu))

theorem mean_limit (hu : Tendsto u atTop atTop)
    (hl : Tendsto l atTop (𝓝 L)) (hr : Tendsto r atTop (𝓝 R))
    (hp : Tendsto (fun j ↦ w j * t j) atTop (𝓝 P))
    (hq : Tendsto (fun j ↦ (1 - w j) * t j) atTop (𝓝 Q)) :
    Tendsto (fun j ↦ u j * (mean (u j) (l j) (r j) (w j) (t j) - 1/2)) atTop
      (𝓝 ((R - L - eulerMascheroniConstant * (Q - P)) / 2)) := by
  have hs := slope_limit halfExt_derivative hu (total_limit hp hq)
  have h := ((hr.sub hl).div_const 2).add (((hq.sub hp).mul hs).mul (width_limit hu hl hr))
  rw [show (R - L) / 2 + (Q - P) * (-eulerMascheroniConstant / 2) * 1 =
    (R - L - eulerMascheroniConstant * (Q - P)) / 2 by ring] at h
  apply h.congr'
  filter_upwards [hu.eventually (eventually_gt_atTop 0)] with j hj
  have hn : 0 < (u j : ℝ) := Nat.cast_pos.mpr hj
  have he : halfExt (t j / u j) = 1/2 + t j / u j * dslope halfExt 0 (t j / u j) := by
    have hE := sub_smul_dslope halfExt 0 (t j / u j)
    simp only [smul_eq_mul, sub_zero, show halfExt 0 = 1/2 by norm_num [halfExt]] at hE
    rw [hE]
    ring
  unfold mean Rate2EndpointCriterion.join
  rw [he]
  unfold totalWidth
  field_simp
  ring

private theorem fixed_variance_limit (a : ℝ) (hu : Tendsto u atTop atTop)
    (ht : Tendsto t atTop (𝓝 T)) :
    Tendsto (fun j ↦ u j * (varianceExt (t j / u j) a - 1/12)) atTop
      (𝓝 (-eulerMascheroniConstant / 6 * T)) := by
  apply ((slope_limit (varianceExt_derivative a) hu ht).mul ht).congr'
  filter_upwards [hu.eventually (eventually_gt_atTop 0)] with j hj
  have hn : 0 < (u j : ℝ) := Nat.cast_pos.mpr hj
  have he := sub_smul_dslope (fun x ↦ varianceExt x a) 0 (t j / u j)
  simp only [smul_eq_mul, sub_zero, varianceExt_zero] at he
  rw [← he]
  field_simp

/-- Uniform over the closed skew range, including both half faces. -/
theorem variance_limit (hu : Tendsto u atTop atTop)
    (ht : Tendsto t atTop (𝓝 T)) (hw : ∀ᶠ j in atTop, w j ∈ Icc (0 : ℝ) 1) :
    Tendsto (fun j ↦ u j * (varianceExt (t j / u j) (w j) - 1/12)) atTop
      (𝓝 (-eulerMascheroniConstant / 6 * T)) := by
  have ha := fixed_variance_limit 0 hu ht
  have hb := fixed_variance_limit (1/2) hu ht
  have hL := ha.min hb
  have hR := ha.max hb
  rw [min_self] at hL
  rw [max_self] at hR
  have he (n x a : ℝ) (hw' : a ∈ Icc (0 : ℝ) 1) :
      n * (varianceExt x a - 1/12) ∈
        uIcc (n * (varianceExt x 0 - 1/12)) (n * (varianceExt x (1/2) - 1/12)) := by
    have h1 : 0 ≤ (1-2*a)^2 := sq_nonneg _
    have h2 : 0 ≤ 4*a*(1-a) := mul_nonneg (mul_nonneg (by norm_num) hw'.1)
      (sub_nonneg.mpr hw'.2)
    have h3 : (1-2*a)^2 + 4*a*(1-a) = 1 := by ring
    have h := convex_uIcc (𝕜 := ℝ) (n * (varianceExt x 0 - 1/12))
      (n * (varianceExt x (1/2) - 1/12)) left_mem_uIcc right_mem_uIcc h1 h2 h3
    convert h using 1
    simp only [smul_eq_mul, varianceExt]
    ring
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le' hL hR
    (hw.mono fun j hj ↦ (he (u j) (t j / u j) (w j) hj).1)
    (hw.mono fun j hj ↦ (he (u j) (t j / u j) (w j) hj).2)

private theorem sqrt_limit (hu : Tendsto u atTop atTop)
    (ht : Tendsto t atTop (𝓝 T)) (hw : ∀ᶠ j in atTop, w j ∈ Icc (0 : ℝ) 1) :
    Tendsto (fun j ↦ u j * (sqrt (varianceExt (t j / u j) (w j)) - 1 / sqrt 12))
      atTop (𝓝 (-eulerMascheroniConstant * T / sqrt 12)) := by
  let v (j : ℕ) := varianceExt (t j / u j) (w j)
  have hv := variance_limit hu ht hw
  have hx : Tendsto v atTop (𝓝 (1/12)) := by
    have h := (hv.div_atTop (tendsto_natCast_atTop_atTop.comp hu)).add_const (1/12)
    rw [zero_add] at h
    apply h.congr'
    filter_upwards [hu.eventually (eventually_gt_atTop 0)] with j hj
    have hn : 0 < (u j : ℝ) := Nat.cast_pos.mpr hj
    change (u j : ℝ) * (v j - 1 / 12) / u j + 1/12 = v j
    rw [mul_div_cancel_left₀ _ hn.ne']
    ring
  have hsq := hx.sqrt
  rw [sqrt_div (by norm_num : (0:ℝ) ≤ 1), sqrt_one] at hsq
  have hs : 0 < sqrt 12 := by positivity
  have h12 := sq_sqrt (by norm_num : (0 : ℝ) ≤ 12)
  have h := hv.div (hsq.add_const (1 / sqrt 12)) (by positivity)
  rw [show -eulerMascheroniConstant / 6 * T / (1 / sqrt 12 + 1 / sqrt 12) =
      -eulerMascheroniConstant * T / sqrt 12 by field_simp; ring_nf; rw [h12]] at h
  apply h.congr'
  filter_upwards [hx.eventually (lt_mem_nhds (by norm_num : (0 : ℝ) < 1/12))] with j hj
  change (u j : ℝ) * (v j - 1 / 12) / (sqrt (v j) + 1 / sqrt 12) =
    u j * (sqrt (v j) - 1 / sqrt 12)
  rw [div_eq_iff (by positivity)]
  have he : v j - 1 / 12 = (sqrt (v j) - 1 / sqrt 12) * (sqrt (v j) + 1 / sqrt 12) := by
    rw [mul_comm, ← sq_sub_sq, sq_sqrt hj.le, div_pow, h12, one_pow]
  rw [he, mul_assoc]

theorem sd_limit (hu : Tendsto u atTop atTop)
    (hl : Tendsto l atTop (𝓝 L)) (hr : Tendsto r atTop (𝓝 R))
    (ht : Tendsto t atTop (𝓝 T)) (hw : ∀ᶠ j in atTop, w j ∈ Icc (0 : ℝ) 1) :
    Tendsto (fun j ↦ u j * (sd (u j) (l j) (r j) (w j) (t j) - 1 / sqrt 12)) atTop
      (𝓝 ((L + R - eulerMascheroniConstant * T) / sqrt 12)) := by
  have h := ((hl.add hr).div_const (sqrt 12)).add
    ((width_limit hu hl hr).mul (sqrt_limit hu ht hw))
  rw [one_mul, ← add_div, neg_mul, ← sub_eq_add_neg] at h
  apply h.congr'
  filter_upwards [hu.eventually (eventually_gt_atTop 0)] with j hj
  have hn : 0 < (u j : ℝ) := Nat.cast_pos.mpr hj
  unfold sd totalWidth
  field_simp
  ring

/-- Covers the uniform, both half faces and the interior without assuming
that the unidentifiable width fraction converges at uniform truth. -/
theorem joint (hu : Tendsto u atTop atTop)
    (hl : Tendsto l atTop (𝓝 L)) (hr : Tendsto r atTop (𝓝 R))
    (hp : Tendsto (fun j ↦ w j * t j) atTop (𝓝 P))
    (hq : Tendsto (fun j ↦ (1 - w j) * t j) atTop (𝓝 Q))
    (hw : ∀ᶠ j in atTop, w j ∈ Icc (0 : ℝ) 1) :
    Tendsto (fun j ↦ report (u j) (l j) (r j) (w j) (t j)) atTop
      (𝓝 (result L R P Q)) :=
  (mean_limit hu hl hr hp hq).prodMk_nhds (sd_limit hu hl hr (total_limit hp hq) hw)

/-- Holding the reported mean imposes equality of corrected displacements. -/
theorem held (hu : Tendsto u atTop atTop)
    (hl : Tendsto l atTop (𝓝 L)) (hr : Tendsto r atTop (𝓝 R))
    (hp : Tendsto (fun j ↦ w j * t j) atTop (𝓝 P))
    (hq : Tendsto (fun j ↦ (1 - w j) * t j) atTop (𝓝 Q))
    (hm : ∀ᶠ j in atTop, mean (u j) (l j) (r j) (w j) (t j) = 1 / 2) :
    L - eulerMascheroniConstant * P = R - eulerMascheroniConstant * Q := by
  have h : Tendsto (fun _ : ℕ ↦ (0 : ℝ)) atTop
      (𝓝 ((R - L - eulerMascheroniConstant * (Q - P)) / 2)) := by
    apply (mean_limit hu hl hr hp hq).congr'
    filter_upwards [hm] with j hj
    rw [hj, sub_self, mul_zero]
  linarith only [tendsto_nhds_unique h tendsto_const_nhds]

end Asymptotics.SgedFreeMoments
