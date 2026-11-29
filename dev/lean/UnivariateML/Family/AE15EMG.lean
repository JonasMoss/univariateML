module

public import UnivariateML.Family.AE6EMG
public import UnivariateML.Generic.AE11Occupied
public import Mathlib.Analysis.Calculus.InverseFunctionTheorem.Analytic
public import Mathlib.Analysis.Calculus.Deriv.Prod
public import Mathlib.Analysis.SpecialFunctions.Complex.Analytic

set_option linter.style.header false

/-! Held-rate EMG profiles and held-rate, held-location scale scores. -/

@[expose] public section

open Real Set Filter MeasureTheory
open scoped Topology
open UnivariateML.SkewLSGaussian

namespace UnivariateML.AE15EMG

noncomputable section

private def tailPDF (y : ℝ) : ℝ := φ (-y)
private def tailCDF (y : ℝ) : ℝ := Φ (-y)

private theorem tail_pdf_deriv (y : ℝ) :
    HasDerivAt tailPDF (-y * tailPDF y) y := by
  have h := (phi_hasDerivAt (-y)).comp y (hasDerivAt_id y).neg
  convert h using 1
  · rfl
  · unfold tailPDF
    ring

private theorem tail_cdf_deriv (y : ℝ) :
    HasDerivAt tailCDF (-tailPDF y) y := by
  change HasDerivAt (fun x ↦ Φ (-x)) (-φ (-y)) y
  simpa [Function.comp_def, mul_neg, mul_one] using
    (cdf_hasDerivAt (-y)).comp y (hasDerivAt_id y).neg

private theorem pdf_limit : Tendsto tailPDF atTop (𝓝 0) := by
  have h : Tendsto (fun x : ℝ ↦ x ^ 2 / 2) atTop atTop := by
    simpa only [div_eq_mul_inv, id_eq] using
      (tendsto_id.atTop_pow₀ (by decide : 2 ≠ 0)).atTop_mul_const
        (by norm_num : (0 : ℝ) < 2⁻¹)
  change Tendsto (fun y ↦ φ (-y)) atTop (𝓝 0)
  simpa only [phi_formula, neg_sq, Function.comp_def, mul_zero] using
    (tendsto_exp_neg_atTop_nhds_zero.comp h).const_mul (1 / sqrt (2 * π))

private theorem mills_first :
    Tendsto (fun y ↦ y * tailCDF y / tailPDF y) atTop (𝓝 1) := by
  let c := 1 / sqrt (2 * π)
  have hc : c ≠ 0 := (div_pos one_pos (sqrt_pos.mpr (by positivity))).ne'
  have h := mills.div_const c
  rw [show 1 / sqrt (2 * π) = c from rfl, div_self hc] at h
  apply h.congr
  intro y
  unfold tailCDF tailPDF
  rw [phi_formula, neg_sq, div_eq_mul_inv _ (1 / sqrt (2 * π) * _),
    mul_inv_rev, ← exp_neg, neg_neg]
  dsimp [c]
  ring

private def tailDefect (y : ℝ) : ℝ := tailPDF y - y * tailCDF y

private theorem defect_deriv (y : ℝ) : HasDerivAt tailDefect (-tailCDF y) y := by
  convert (tail_pdf_deriv y).sub ((hasDerivAt_id y).mul (tail_cdf_deriv y)) using 1
  · rfl
  · simp only [id_eq, one_mul]
    ring

private theorem mills_second :
    Tendsto (fun y ↦ y * (tailPDF y / tailCDF y - y)) atTop (𝓝 1) := by
  have hC : Tendsto (fun y ↦ y * tailCDF y) atTop (𝓝 0) := by
    have H := mills_first.mul pdf_limit
    rw [mul_zero] at H
    apply H.congr
    intro y
    exact div_mul_cancel₀ _ (show tailPDF y ≠ 0 from (phi_pos _).ne')
  have hA : Tendsto tailDefect atTop (𝓝 0) := by
    change Tendsto (fun y ↦ tailPDF y - y * tailCDF y) atTop (𝓝 0)
    simpa only [sub_zero] using pdf_limit.sub hC
  have hB : Tendsto (fun y ↦ tailPDF y / y ^ 2) atTop (𝓝 0) := by
    simpa only [div_eq_mul_inv, inv_pow, ne_eq, zero_pow (by decide : 2 ≠ 0), mul_zero] using
      pdf_limit.mul (tendsto_inv_atTop_zero.pow 2)
  have hd (y : ℝ) (hy : 0 < y) : HasDerivAt (fun t ↦ tailPDF t / t ^ 2)
      (-(tailPDF y / y * (1 + 2 / y ^ 2))) y := by
    convert (tail_pdf_deriv y).div ((hasDerivAt_id y).pow 2) (pow_ne_zero _ hy.ne') using 1
    · rfl
    · norm_num
      field_simp [hy.ne']
      ring
  have hDen : Tendsto (fun y : ℝ ↦ 1 + 2 / y ^ 2) atTop (𝓝 1) := by
    simpa only [div_eq_mul_inv, inv_pow, zero_pow (by decide : 2 ≠ 0), mul_zero, add_zero] using
      ((tendsto_inv_atTop_zero.pow 2).const_mul (2 : ℝ)).const_add 1
  have hRatio : Tendsto
      (fun y ↦ -tailCDF y / -(tailPDF y / y * (1 + 2 / y ^ 2))) atTop (𝓝 1) := by
    have h := mills_first.div hDen one_ne_zero
    rw [div_self one_ne_zero] at h
    apply h.congr'
    filter_upwards [eventually_gt_atTop (0 : ℝ)] with y hy
    have hpdf : tailPDF y ≠ 0 := (phi_pos _).ne'
    have he : 0 < 1 + 2/y^2 := by positivity
    simp only [Pi.div_apply]
    field_simp [hy.ne', hpdf, he.ne']
  have hQ := HasDerivAt.lhopital_zero_atTop
    (Eventually.of_forall defect_deriv)
    ((eventually_gt_atTop (0 : ℝ)).mono fun _ ↦ hd _)
    ((eventually_gt_atTop (0 : ℝ)).mono fun y hy ↦ neg_ne_zero.mpr
      (mul_ne_zero (div_ne_zero (phi_pos _).ne' hy.ne') (by positivity)))
    hA hB hRatio
  have h := hQ.div mills_first one_ne_zero
  rw [div_self one_ne_zero] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with y hy
  have hp : tailPDF y ≠ 0 := (phi_pos _).ne'
  have hc : tailCDF y ≠ 0 := (cdf_pos _).ne'
  simp only [Pi.div_apply, tailDefect]
  field_simp [hy.ne', hp, hc]


private def millsRatio (y : ℝ) : ℝ := tailPDF y / tailCDF y

private def millsCorrection (y : ℝ) : ℝ := y * (millsRatio y - y)

private theorem correction_limit : Tendsto millsCorrection atTop (𝓝 1) := mills_second

private def normalArg (r d s : ℝ) : ℝ := r*s - d/s

private def scaleScore (r d s : ℝ) : ℝ :=
  r^2*s - (r + d/s^2) * millsRatio (normalArg r d s)

private theorem scale_log_deriv {r s : ℝ} (hr : 0 < r) (hs : 0 < s) (m x : ℝ) :
    HasDerivAt (fun s ↦ log (SkewLSEMG.density r m s x)) (scaleScore r (x-m) s) s := by
  let d := x-m
  have h (t : ℝ) :
      log (SkewLSEMG.density r m t x) =
        log r + ((r*t)^2/2-r*d) + log (tailCDF (normalArg r d t)) := by
    unfold SkewLSEMG.density tailCDF normalArg
    have harg : -(r*t-d/t) = d/t-r*t := by ring
    rw [harg, log_mul (mul_ne_zero hr.ne' (exp_pos _).ne') (cdf_pos _).ne',
      log_mul hr.ne' (exp_pos _).ne', log_exp]
  simp_rw [h]
  have hi := hasDerivAt_id s
  have hv := ((hi.const_mul r).pow 2 |>.div_const 2).sub_const (r*d)
  have hz : HasDerivAt (normalArg r d) (r + d/s^2) s := by
    convert ((hi.const_mul r).sub ((hasDerivAt_const s d).div hi hs.ne')) using 1
    · rfl
    · simp only [id_eq, mul_one, zero_mul, zero_sub]
      ring
  have hc : tailCDF (normalArg r d s) ≠ 0 := (cdf_pos _).ne'
  have ht := ((tail_cdf_deriv (normalArg r d s)).log hc).comp s hz
  convert (hv.const_add (log r)).add ht using 1
  · rfl
  · unfold scaleScore millsRatio
    norm_num
    ring

private theorem score_split {r d s v : ℝ} (hs : 0 < s)
    (hv : s * (r + d/s^2) = v * normalArg r d s) :
    s * scaleScore r d s = d^2/s^2 - v * millsCorrection (normalArg r d s) := by
  let y := normalArg r d s
  have he : (s * (r + d/s^2)) * y = r^2*s^2 - d^2/s^2 := by
    dsimp [y, normalArg]
    field_simp [hs.ne']
    ring
  calc
    _ = d^2/s^2 - (s * (r + d/s^2)) * (millsRatio y - y) := by
      change s * (r^2*s - (r+d/s^2)*millsRatio y) = _
      linear_combination -he
    _ = _ := by
      rw [hv]
      unfold millsCorrection
      change d^2/s^2 - v*y*(millsRatio y-y) = _
      ring

private theorem scale_large {r : ℝ} (hr : 0 < r) (d : ℝ) :
    Tendsto (fun s ↦ s * scaleScore r d s) atTop (𝓝 (-1)) := by
  have hzero (a : ℝ) : Tendsto (fun s : ℝ ↦ a / s^2) atTop (𝓝 0) := by
    simpa only [div_eq_mul_inv, inv_pow, zero_pow (by decide : 2 ≠ 0), mul_zero] using
      (tendsto_inv_atTop_zero.pow 2).const_mul a
  have hdiff : Tendsto (fun s : ℝ ↦ r - d/s^2) atTop (𝓝 r) := by
    simpa only [sub_zero, Pi.sub_apply] using (tendsto_const_nhds (x := r)).sub (hzero d)
  have harg : Tendsto (normalArg r d) atTop atTop := by
    apply (tendsto_id.atTop_mul_pos hr hdiff).congr'
    filter_upwards [eventually_gt_atTop (0 : ℝ)] with s hs
    simp only [id_eq, normalArg]
    field_simp [hs.ne']
  have hratio : Tendsto (fun s : ℝ ↦ (r + d/s^2) / (r - d/s^2)) atTop (𝓝 1) := by
    have H : Tendsto (fun s : ℝ ↦ r + d/s^2) atTop (𝓝 r) := by
      simpa only [add_zero] using (hzero d).const_add r
    have h := H.div hdiff hr.ne'
    rwa [div_self hr.ne'] at h
  have ht := (hzero (d^2)).sub (hratio.mul (correction_limit.comp harg))
  rw [mul_one, zero_sub] at ht
  apply ht.congr'
  filter_upwards [eventually_gt_atTop (0 : ℝ), harg.eventually_gt_atTop 0] with s hs hz
  have hy : normalArg r d s = s * (r-d/s^2) := by
    unfold normalArg
    field_simp [hs.ne']
  have hD : r-d/s^2 ≠ 0 := right_ne_zero_of_mul (hy ▸ hz.ne')
  change d^2/s^2 - ((r+d/s^2)/(r-d/s^2))*millsCorrection (normalArg r d s) = _
  symm
  apply score_split hs
  rw [hy]
  calc
    _ = s * (((r+d/s^2)/(r-d/s^2)) * (r-d/s^2)) := by rw [div_mul_cancel₀ _ hD]
    _ = _ := by ring

private theorem scale_small_neg {r d : ℝ} (hr : 0 < r) (hd : d < 0) :
    Tendsto (fun s ↦ s^3 * scaleScore r d s) (𝓝[>] 0) (𝓝 (d^2)) := by
  have h0 : Tendsto (fun s : ℝ ↦ s) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have h2 : Tendsto (fun s : ℝ ↦ (-d)/s) (𝓝[>] 0) atTop := by
    simpa only [div_eq_mul_inv] using tendsto_inv_nhdsGT_zero.const_mul_atTop (neg_pos.mpr hd)
  have harg : Tendsto (normalArg r d) (𝓝[>] 0) atTop := by
    apply tendsto_atTop_mono' _ ?_ h2
    filter_upwards [(show ∀ᶠ s : ℝ in 𝓝[>] 0, 0 < s from self_mem_nhdsWithin)] with s hs
    unfold normalArg
    rw [neg_div]
    linarith [mul_pos hr hs]
  have hRatio : Tendsto (fun y ↦ millsRatio y / y) atTop (𝓝 1) := by
    have h := mills_first.inv₀ one_ne_zero
    rw [inv_one] at h
    apply h.congr
    intro y
    unfold millsRatio
    rw [inv_div, div_div, mul_comm y]
  have hR := hRatio.comp harg
  have hk : Tendsto (fun s : ℝ ↦ r*s^2) (𝓝[>] 0) (𝓝 0) := by
    simpa using (h0.pow 2).const_mul r
  have h4 : Tendsto (fun s : ℝ ↦ r^2*s^4) (𝓝[>] 0) (𝓝 0) := by
    simpa using (h0.pow 4).const_mul (r^2)
  have hL := h4.sub (((hk.add_const d).mul (hk.sub_const d)).mul hR)
  have he : (0 : ℝ) - (0+d)*(0-d)*1 = d^2 := by ring
  rw [he] at hL
  apply hL.congr'
  filter_upwards [(show ∀ᶠ s : ℝ in 𝓝[>] 0, 0 < s from self_mem_nhdsWithin),
    harg.eventually_gt_atTop 0] with s hs harg'
  simp only [Function.comp_apply]
  unfold scaleScore
  have hEq : normalArg r d s = (r*s^2-d)/s := by
    unfold normalArg
    field_simp
  have hD : r*s^2-d ≠ 0 := (sub_pos.mpr (hd.trans_le (by positivity))).ne'
  rw [hEq]
  field_simp [hs.ne', hD]



private theorem ratio_pos (y : ℝ) : 0 < millsRatio y :=
  div_pos (phi_pos _) (cdf_pos _)

private theorem ratio_continuous : Continuous millsRatio := by
  change Continuous (fun y ↦ φ (-y) / Φ (-y))
  have hφ : Continuous φ := continuous_iff_continuousAt.mpr fun y ↦
    (phi_hasDerivAt y).continuousAt
  exact (hφ.comp continuous_neg).div (cdf_continuous.comp continuous_neg) fun y ↦
    (cdf_pos (-y)).ne'

private theorem scale_small_zero (r : ℝ) :
    Tendsto (scaleScore r 0) (𝓝[>] 0) (𝓝 (-(r * millsRatio 0))) := by
  have h0 : Tendsto (fun s : ℝ ↦ s) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have h1 : Tendsto (fun s : ℝ ↦ r*s) (𝓝[>] 0) (𝓝 0) := by
    simpa only [mul_zero] using h0.const_mul r
  have h2 := (ratio_continuous.continuousAt (x := 0)).tendsto.comp h1
  have h := (h0.const_mul (r^2)).sub (h2.const_mul r)
  change Tendsto (fun s ↦ scaleScore r 0 s) (𝓝[>] 0) _
  simpa [scaleScore, normalArg, Function.comp_def] using h

private theorem scale_small_pos {r d : ℝ} (_hr : 0 < r) (hd : 0 < d) :
    Tendsto (fun s ↦ scaleScore r d s / s) (𝓝[>] 0) (𝓝 (r^2)) := by
  have h0 : Tendsto (fun s : ℝ ↦ s) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  let a := d/2
  have ha : 0 < a := half_pos hd
  have haT : Tendsto (fun s : ℝ ↦ a/s) (𝓝[>] 0) atTop := by
    simpa only [div_eq_mul_inv] using tendsto_inv_nhdsGT_zero.const_mul_atTop ha
  have hDr : ∀ᶠ s : ℝ in 𝓝[>] 0, r*s^2 < a := by
    have h : Tendsto (fun s : ℝ ↦ r*s^2) (𝓝[>] 0) (𝓝 0) := by
      simpa using (h0.pow 2).const_mul r
    exact h.eventually (Iio_mem_nhds ha)
  have hU : Tendsto (fun s : ℝ ↦ (2 / sqrt (2*π) / a^3) *
      ((a/s)^3 * exp (-(a/s)))) (𝓝[>] 0) (𝓝 0) := by
    simpa only [Function.comp_def, mul_zero] using
      ((tendsto_pow_mul_exp_neg_atTop_nhds_zero 3).comp haT).const_mul
        (2 / sqrt (2*π) / a^3)
  have hM : Tendsto (fun s ↦ millsRatio (normalArg r d s) / s^3) (𝓝[>] 0) (𝓝 0) := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hU ?_ ?_
    · filter_upwards [(show ∀ᶠ s : ℝ in 𝓝[>] 0, 0 < s from self_mem_nhdsWithin)] with s hs
      exact div_nonneg (ratio_pos _).le (pow_nonneg hs.le _)
    · filter_upwards [(show ∀ᶠ s : ℝ in 𝓝[>] 0, 0 < s from self_mem_nhdsWithin),
        hDr, haT.eventually_ge_atTop 2] with s hs hsr hs2
      let z := -normalArg r d s
      have hz : a/s ≤ z := by
        dsimp [z, normalArg]
        apply (mul_le_mul_iff_left₀ hs).mp
        field_simp [hs.ne']
        dsimp [a] at hsr ⊢
        linarith
      have hz2 : 2 ≤ z := hs2.trans hz
      have hPhi : 1/2 ≤ Φ z := cdf_zero ▸ cdf_strictMono.monotone (by linarith : 0 ≤ z)
      have hphi : φ z ≤ (1 / sqrt (2*π)) * exp (-(a/s)) := by
        rw [phi_formula]
        refine mul_le_mul_of_nonneg_left (exp_le_exp.mpr ?_) (by positivity)
        have hh := mul_nonneg (show 0 ≤ z by linarith) (sub_nonneg.mpr hz2)
        linarith
      have hB : millsRatio (normalArg r d s) ≤ 2 / sqrt (2*π) * exp (-(a/s)) := by
        change φ z / Φ z ≤ _
        calc
          _ ≤ φ z / (1/2) :=
            div_le_div_of_nonneg_left (phi_pos _).le (by norm_num) hPhi
          _ = 2 * φ z := by ring
          _ ≤ 2 * ((1 / sqrt (2*π)) * exp (-(a/s))) :=
            mul_le_mul_of_nonneg_left hphi two_pos.le
          _ = _ := by ring
      calc
        _ ≤ (2 / sqrt (2*π) * exp (-(a/s))) / s^3 :=
          div_le_div_of_nonneg_right hB (by positivity)
        _ = _ := by
          have hp : sqrt (2*π) ≠ 0 := (sqrt_pos.mpr (by positivity)).ne'
          field_simp [ha.ne', hs.ne', hp]
  have hterm := ((h0.pow 2).const_mul r).add_const d
  have h := (tendsto_const_nhds (x := r^2)).sub (hterm.mul hM)
  rw [mul_zero, sub_zero] at h
  apply h.congr'
  filter_upwards [(show ∀ᶠ s : ℝ in 𝓝[>] 0, 0 < s from self_mem_nhdsWithin)] with s hs
  unfold scaleScore
  field_simp [hs.ne']


private def scaleLikelihood {n : ℕ} (x : Fin n → ℝ) (r m s : ℝ) : ℝ :=
  ∏ i, SkewLSEMG.density r m s (x i)

private def totalScaleScore {n : ℕ} (x : Fin n → ℝ) (r m s : ℝ) : ℝ :=
  ∑ i, scaleScore r (x i-m) s

private theorem scale_deriv {n : ℕ} (x : Fin n → ℝ) {r s : ℝ} (hr : 0 < r) (hs : 0 < s)
    (m : ℝ) : HasDerivAt (fun t ↦ ∑ i, log (SkewLSEMG.density r m t (x i)))
      (totalScaleScore x r m s) s :=
  HasDerivAt.fun_sum (u := Finset.univ) fun i _ ↦ scale_log_deriv hr hs m (x i)

private theorem scale_analytic {n : ℕ} (x : Fin n → ℝ) (r m : ℝ) :
    AnalyticOnNhd ℝ (totalScaleScore x r m) (Ioi 0) := by
  intro s hs
  unfold totalScaleScore
  apply Finset.analyticAt_fun_sum
  intro i _
  let d := x i-m
  have hi : AnalyticAt ℝ id s := analyticAt_id
  have h0 : AnalyticAt ℝ (normalArg r d) s :=
    (analyticAt_const.mul hi).sub (analyticAt_const.div hi (show s ≠ 0 from hs.ne'))
  have hZ : AnalyticAt ℝ (fun t ↦ -normalArg r d t) s := h0.neg
  have hR : AnalyticAt ℝ (fun t ↦ millsRatio (normalArg r d t)) s :=
    ((AE4Gaussian.analyticAt_phi _).comp hZ).div
      ((AE4Gaussian.analyticAt_Phi _).comp hZ) (cdf_pos _).ne'
  have hQ : AnalyticAt ℝ (fun t ↦ r + d/t^2) s :=
    analyticAt_const.add (analyticAt_const.div (hi.pow 2) (pow_ne_zero _ hs.ne'))
  exact (analyticAt_const.mul hi).sub (hQ.mul hR)

private theorem eventual_large_score {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {r : ℝ} (hr : 0 < r) (m : ℝ) :
    ∀ᶠ s : ℝ in atTop, totalScaleScore x r m s < 0 := by
  have h := tendsto_finsetSum Finset.univ
    (fun i _ ↦ scale_large hr (x i-m))
  have hlim : Tendsto (fun s ↦ s * totalScaleScore x r m s) atTop (𝓝 (-(n : ℝ))) := by
    simpa [totalScaleScore, Finset.mul_sum] using h
  have hh : -(n : ℝ) < 0 := neg_neg_of_pos (Nat.cast_pos.mpr hn)
  filter_upwards [hlim.eventually (Iio_mem_nhds hh), eventually_gt_atTop (0 : ℝ)] with s h hs
  exact neg_of_mul_neg_right h hs.le

private theorem eventual_small_score {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {r : ℝ} (hr : 0 < r) (m : ℝ) :
    ∀ᶠ s : ℝ in 𝓝[>] 0, totalScaleScore x r m s ≠ 0 := by
  classical
  have h0 : Tendsto (fun s : ℝ ↦ s) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  let d := fun i ↦ x i-m
  have hw : ∀ᶠ s : ℝ in 𝓝[>] 0, 0 < s := self_mem_nhdsWithin
  have hpos (i) (hi : 0 < d i) : Tendsto (scaleScore r (d i)) (𝓝[>] 0) (𝓝 0) := by
    have h := (scale_small_pos hr hi).mul h0
    rw [mul_zero] at h
    apply h.congr'
    filter_upwards [hw] with s hs
    exact div_mul_cancel₀ _ hs.ne'
  by_cases hn' : ∃ i, d i < 0
  · let A := fun i ↦ if d i < 0 then (d i)^2 else 0
    have ht (i) : Tendsto (fun s ↦ s^3 * scaleScore r (d i) s) (𝓝[>] 0) (𝓝 (A i)) := by
      rcases lt_trichotomy (d i) 0 with h | h | h
      · simpa only [A, h, ite_true] using scale_small_neg hr h
      · simpa [A, h] using (h0.pow 3).mul (scale_small_zero r)
      · simpa [A, not_lt_of_ge h.le] using (h0.pow 3).mul (hpos i h)
    have hlim : Tendsto (fun s ↦ s^3 * totalScaleScore x r m s)
        (𝓝[>] 0) (𝓝 (∑ i, A i)) := by
      simpa only [totalScaleScore, Finset.mul_sum] using
        tendsto_finsetSum Finset.univ (fun i _ ↦ ht i)
    have hA : 0 < ∑ i, A i := by
      obtain ⟨i, hi⟩ := hn'
      have hnon (j) : 0 ≤ A j := by
        unfold A
        split
        · exact sq_nonneg _
        · exact le_rfl
      exact Finset.sum_pos' (fun j _ ↦ hnon j) ⟨i, Finset.mem_univ _, by
        simpa only [A, hi, ite_true] using sq_pos_of_ne_zero hi.ne⟩
    filter_upwards [hlim.eventually (Ioi_mem_nhds hA)] with s h
    exact right_ne_zero_of_mul h.ne'
  · push Not at hn'
    by_cases hz : ∃ i, d i = 0
    · let A := fun i ↦ if d i = 0 then -(r * millsRatio 0) else 0
      have ht (i) : Tendsto (scaleScore r (d i)) (𝓝[>] 0) (𝓝 (A i)) := by
        by_cases he : d i = 0
        · simpa only [A, he, ite_true] using scale_small_zero r
        · simpa only [A, he, ite_false] using hpos i (lt_of_le_of_ne (hn' i) (Ne.symm he))
      have hlim : Tendsto (totalScaleScore x r m) (𝓝[>] 0) (𝓝 (∑ i, A i)) :=
        tendsto_finsetSum Finset.univ (fun i _ ↦ ht i)
      have hA : (∑ i, A i) < 0 := by
        obtain ⟨i, hi⟩ := hz
        have hnon (j) : A j ≤ 0 := by
          unfold A
          split
          · exact neg_nonpos.mpr (mul_pos hr (ratio_pos 0)).le
          · exact le_rfl
        exact Finset.sum_neg' (fun j _ ↦ hnon j) ⟨i, Finset.mem_univ _, by
          simpa only [A, hi, ite_true] using neg_neg_of_pos (mul_pos hr (ratio_pos 0))⟩
      exact (hlim.eventually (Iio_mem_nhds hA)).mono fun _ h ↦ h.ne
    · push Not at hz
      have ht (i) : Tendsto (fun s ↦ scaleScore r (d i) s / s) (𝓝[>] 0) (𝓝 (r^2)) :=
        scale_small_pos hr (lt_of_le_of_ne (hn' i) (Ne.symm (hz i)))
      have hlim : Tendsto (fun s ↦ totalScaleScore x r m s / s) (𝓝[>] 0)
          (𝓝 ((n : ℝ)*r^2)) := by
        simpa [totalScaleScore, Finset.sum_div] using tendsto_finsetSum Finset.univ (fun i _ ↦ ht i)
      have hA : 0 < (n : ℝ)*r^2 := mul_pos (Nat.cast_pos.mpr hn) (sq_pos_of_pos hr)
      exact (hlim.eventually (Ioi_mem_nhds hA)).mono fun _ h ↦
        (div_ne_zero_iff.mp h.ne').1

private theorem finite_interior_zeros {f : ℝ → ℝ} (hf : AnalyticOnNhd ℝ f (Ioi 0))
    (hne : ¬ EqOn f 0 (Ioi 0)) {K : Set ℝ} (hK : IsCompact K) (hsub : K ⊆ Ioi 0) :
    {s ∈ K | f s = 0}.Finite := by
  let S := {s ∈ K | f s = 0}
  have hcont : Continuous (fun s : K ↦ f s) :=
    (show ContinuousOn f K from fun s hs ↦
      (hf s (hsub hs)).continuousAt.continuousWithinAt).domRestrict
  let : CompactSpace K := isCompact_iff_compactSpace.mp hK
  have hC : IsClosed ((fun s : K ↦ f s) ⁻¹' {0}) := isClosed_singleton.preimage hcont
  have hS : IsCompact S := by
    convert hC.isCompact.image continuous_subtype_val using 1
    ext s
    simp [S, and_comm]
  apply hS.finite
  apply isDiscrete_iff_nhdsNE.2
  intro s hs
  have hs' := hsub hs.1
  rcases (hf s hs').eventually_eq_zero_or_eventually_ne_zero with h | h
  · exact (hne (hf.eqOn_zero_of_preconnected_of_eventuallyEq_zero
      (convex_Ioi (0 : ℝ)).isPreconnected hs' h)).elim
  · apply inf_eq_bot_iff.2
    refine ⟨{t : ℝ | f t ≠ 0}, h, S, mem_principal_self S, ?_⟩
    ext t
    constructor
    · rintro ⟨ht, hZ⟩
      exact (ht hZ.2).elim
    · simp

private theorem finite_scales {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {r : ℝ}
    (hr : 0 < r) (m : ℝ) : {s ∈ Ioi (0 : ℝ) | totalScaleScore x r m s = 0}.Finite := by
  obtain ⟨b, hb⟩ := eventually_atTop.mp (eventual_large_score hn x hr m)
  obtain ⟨a, ha, hA⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp
    (eventual_small_score hn x hr m)
  have hne : ¬ EqOn (totalScaleScore x r m) 0 (Ioi 0) := by
    intro h
    let t := max b 1
    have ht : 0 < t := one_pos.trans_le (le_max_right _ _)
    exact (hb t (le_max_left _ _)).ne (h ht)
  apply (finite_interior_zeros (scale_analytic x r m) hne (K := Icc a b)
    isCompact_Icc (fun _ hs ↦ ha.trans_le hs.1)).subset
  intro s hs
  refine ⟨⟨?_, ?_⟩, hs.2⟩
  · exact le_of_not_gt fun h ↦ (hA ⟨hs.1,h⟩) hs.2
  · exact le_of_not_gt fun h ↦ (hb s h.le).ne hs.2



private theorem mills_ratio_deriv (y : ℝ) :
    HasDerivAt millsRatio (millsRatio y * (millsRatio y - y)) y := by
  unfold millsRatio
  convert (tail_pdf_deriv y).div (tail_cdf_deriv y)
    (show tailCDF y ≠ 0 from (cdf_pos _).ne') using 1
  have h : tailCDF y ≠ 0 := (cdf_pos _).ne'
  field_simp [h]
  ring

private def qSlope (y : ℝ) : ℝ :=
  (millsCorrection y ^ 2 + millsCorrection y) / y + y * (millsCorrection y - 1)

private theorem correction_deriv {y : ℝ} (hy : 0 < y) :
    HasDerivAt millsCorrection (qSlope y) y := by
  unfold millsCorrection at *
  have h := (hasDerivAt_id y).mul ((mills_ratio_deriv y).sub (hasDerivAt_id y))
  convert h using 1
  · rfl
  · simp only [qSlope, millsCorrection, id_eq, one_mul, Pi.sub_apply]
    field_simp [hy.ne']
    ring

private theorem correction_pos {y : ℝ} (hy : 0 < y) : 0 < millsCorrection y := by
  have h : 0 < tailPDF y - y * tailCDF y := by
    have h := phi_add_mul_cdf_pos (-y)
    simpa only [tailPDF, tailCDF, neg_mul, ← sub_eq_add_neg] using h
  have hC : 0 < tailCDF y := cdf_pos _
  have hh : y < millsRatio y := (lt_div_iff₀ hC).mpr (sub_pos.mp h)
  exact mul_pos hy (sub_pos.mpr hh)

private theorem at_nondecreasing_failure {y : ℝ} (hy : 0 < y) (h : qSlope y ≤ 0) :
    millsCorrection y < 1 := by
  by_contra! hc
  have h1 : 0 < (millsCorrection y ^ 2 + millsCorrection y) / y := by
    exact div_pos (add_pos_of_nonneg_of_pos (sq_nonneg _) (correction_pos hy)) hy
  have h2 := mul_nonneg hy.le (sub_nonneg.mpr hc)
  exact (not_lt_of_ge h) (add_pos_of_pos_of_nonneg h1 h2)

private theorem slope_deriv_at_zero {y : ℝ} (hy : 0 < y) (hy0 : qSlope y = 0) :
    HasDerivAt qSlope (2 * (millsCorrection y - 1)) y := by
  let q := millsCorrection
  have hq := correction_deriv hy
  have hh := (((hq.pow 2).add hq).div (hasDerivAt_id y) hy.ne').add
    ((hasDerivAt_id y).mul (hq.sub_const 1))
  have he : q y ^ 2 + q y = -y^2 * (q y - 1) := by
    change (q y ^ 2 + q y) / y + y * (q y - 1) = 0 at hy0
    field_simp [hy.ne'] at hy0
    linear_combination hy0
  convert hh using 1
  · rfl
  · simp only [hy0, id_eq, mul_zero, zero_mul, mul_one, one_mul, zero_sub, add_zero]
    change 2 * (q y - 1) = -(q y^2 + q y) / y^2 + (q y - 1)
    field_simp [hy.ne']
    nlinarith only [he]

private theorem decreasing_to_right {f : ℝ → ℝ} {t d : ℝ} (hf : HasDerivAt f d t)
    (hd : d < 0) : ∀ᶠ u in 𝓝[>] t, f u < f t := by
  have h := hf.tendsto_slope.mono_left (nhdsGT_le_nhdsNE t)
  filter_upwards [h.eventually (Iio_mem_nhds hd),
    (show ∀ᶠ u : ℝ in 𝓝[>] t, t < u from self_mem_nhdsWithin)] with u hu ht
  unfold slope at hu
  simp only [vsub_eq_sub, smul_eq_mul] at hu
  exact sub_neg.mp (neg_of_mul_neg_right hu (inv_nonneg.mpr (sub_nonneg.mpr ht.le)))

private theorem correction_drops {y : ℝ} (hy : 0 < y) (hD : qSlope y ≤ 0) :
    ∀ᶠ t in 𝓝[>] y, millsCorrection t < millsCorrection y := by
  rcases hD.lt_or_eq with hlt | he
  · exact decreasing_to_right (correction_deriv hy) hlt
  · have hn : 2 * (millsCorrection y - 1) < 0 := by
      linarith [at_nondecreasing_failure hy hD]
    have ht := decreasing_to_right (slope_deriv_at_zero hy he) hn
    rw [he] at ht
    obtain ⟨b, hb, hB⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp ht
    filter_upwards [(nhdsGT_basis y).mem_of_mem hb] with z hz
    have hC : ContinuousOn millsCorrection (Icc y z) := fun t ht ↦
      (correction_deriv (hy.trans_le ht.1)).continuousAt.continuousWithinAt
    have hanti : StrictAntiOn millsCorrection (Icc y z) := by
      apply strictAntiOn_of_deriv_neg (convex_Icc _ _) hC
      intro t ht
      rw [interior_Icc] at ht
      rw [(correction_deriv (hy.trans ht.1)).deriv]
      exact hB ⟨ht.1, ht.2.trans hz.2⟩
    exact hanti ⟨le_rfl,hz.1.le⟩ ⟨hz.1.le,le_rfl⟩ hz.1

private theorem correction_slope_positive {y : ℝ} (hy : 0 < y) : 0 < qSlope y := by
  by_contra! h
  have hq := at_nondecreasing_failure hy h
  obtain ⟨v, hV, hyv⟩ := ((correction_limit.eventually (Ioi_mem_nhds hq)).and
    (eventually_gt_atTop y)).exists
  obtain ⟨u, hU, hu⟩ := ((correction_drops hy h).and
    ((nhdsGT_basis y).mem_of_mem hyv)).exists
  have hC : ContinuousOn millsCorrection (Icc y v) := fun t ht ↦
    (correction_deriv (hy.trans_le ht.1)).continuousAt.continuousWithinAt
  obtain ⟨t, ht, hM⟩ := isCompact_Icc.exists_isMinOn ⟨y,le_rfl,hyv.le⟩ hC
  have hlt : millsCorrection t < millsCorrection y := (hM (Ioo_subset_Icc_self hu)).trans_lt hU
  have hti : t ∈ Ioo y v := ⟨lt_of_le_of_ne ht.1 (by
    intro he
    exact hlt.ne (congrArg millsCorrection he.symm)), lt_of_le_of_ne ht.2 (by
    intro he
    exact (hlt.trans hV).ne (congrArg millsCorrection he))⟩
  have htc := hy.trans hti.1
  have hz : qSlope t = 0 := by
    rw [← (correction_deriv htc).deriv]
    exact (hM.isLocalMin (Icc_mem_nhds hti.1 hti.2)).deriv_eq_zero
  obtain ⟨z, hz', hzI⟩ := ((correction_drops htc hz.le).and
    ((nhdsGT_basis t).mem_of_mem hti.2)).exists
  exact hz'.not_ge (hM ⟨hti.1.le.trans hzI.1.le, hzI.2.le⟩)


private theorem monotone_correction_term {r d : ℝ} (hr : 0 < r) (hd : d ≤ 0) :
    MonotoneOn (fun s ↦ ((r*s^2+d)/(r*s^2-d)) * millsCorrection (normalArg r d s))
      (Ioi 0) := by
  let Y := normalArg r d
  let V := fun s : ℝ ↦ (r*s^2+d)/(r*s^2-d)
  let J := fun s ↦ V s * millsCorrection (Y s)
  have hD (s) (hs : 0 < s) : 0 < r*s^2-d :=
    sub_pos.mpr (hd.trans_lt (mul_pos hr (sq_pos_of_pos hs)))
  have hY (s) (hs : 0 < s) : 0 < Y s := by
    unfold Y normalArg
    exact sub_pos.mpr ((div_nonpos_of_nonpos_of_nonneg hd hs.le).trans_lt (mul_pos hr hs))
  have hDV (s) (hs : 0 < s) : HasDerivAt V (-(4*r*s*d)/(r*s^2-d)^2) s := by
    have h := ((hasDerivAt_id s).pow 2).const_mul r
    convert (h.add_const d).div (h.sub_const d) (hD s hs).ne' using 1
    · rfl
    · simp only [id_eq, mul_one, Pi.pow_apply]
      field_simp [(hD s hs).ne']
      ring
  have hDY (s) (hs : 0 < s) : HasDerivAt Y (r+d/s^2) s := by
    convert (((hasDerivAt_id s).const_mul r).sub
      ((hasDerivAt_const s d).div (hasDerivAt_id s) hs.ne')) using 1
    · rfl
    · simp only [id_eq, mul_one, zero_mul, zero_sub]
      ring
  have hJ (s) (hs : 0 < s) : HasDerivAt J
      ((-(4*r*s*d)/(r*s^2-d)^2) * millsCorrection (Y s) +
        V s * (qSlope (Y s) * (r+d/s^2))) s :=
    (hDV s hs).mul ((correction_deriv (hY s hs)).comp s (hDY s hs))
  change MonotoneOn J (Ioi 0)
  apply monotoneOn_of_deriv_nonneg (convex_Ioi 0)
    (fun s hs ↦ (hJ s hs).continuousAt.continuousWithinAt)
    (fun s hs ↦ (hJ s (interior_subset hs)).differentiableAt.differentiableWithinAt)
  intro s hs
  have hs' : 0 < s := interior_subset hs
  rw [(hJ s hs').deriv]
  have hV : 0 ≤ -(4*r*s*d)/(r*s^2-d)^2 :=
    div_nonneg (neg_nonneg.mpr (mul_nonpos_of_nonneg_of_nonpos (by positivity) hd)) (sq_nonneg _)
  have he : V s * (qSlope (Y s) * (r+d/s^2)) =
      qSlope (Y s) * ((r*s^2+d)^2 / ((r*s^2-d)*s^2)) := by
    unfold V
    field_simp [hs'.ne', (hD s hs').ne']
  rw [he]
  exact add_nonneg (mul_nonneg hV (correction_pos (hY s hs')).le)
    (mul_nonneg (correction_slope_positive (hY s hs')).le
      (div_nonneg (sq_nonneg _) (mul_nonneg (hD s hs').le (sq_nonneg _))))

private theorem scale_nonpositive_comparison {r d s t : ℝ}
    (hr : 0 < r) (hd : d ≤ 0) (hs : 0 < s) (hst : s < t) :
    t * scaleScore r d t ≤ s * scaleScore r d s ∧
      (d < 0 → t * scaleScore r d t < s * scaleScore r d s) := by
  have ht := hs.trans hst
  have he (u : ℝ) (hu : 0 < u) :
      u * scaleScore r d u = d^2/u^2 -
        ((r*u^2+d)/(r*u^2-d)) * millsCorrection (normalArg r d u) := by
    have hD : 0 < r*u^2-d :=
      sub_pos.mpr (hd.trans_lt (mul_pos hr (sq_pos_of_pos hu)))
    apply score_split hu
    have hY : normalArg r d u = (r*u^2-d)/u := by
      unfold normalArg
      field_simp
    rw [hY, div_mul_div_cancel₀ hD.ne']
    field_simp [hu.ne']
  rw [he s hs, he t ht]
  have hM := monotone_correction_term hr hd (show s ∈ Ioi 0 from hs)
    (show t ∈ Ioi 0 from ht) hst.le
  have hst' : s^2 < t^2 := pow_lt_pow_left₀ hst hs.le (by decide)
  exact ⟨sub_le_sub (div_le_div_of_nonneg_left (sq_nonneg _) (sq_pos_of_pos hs) hst'.le) hM,
    fun h ↦ (sub_lt_sub_right
      (div_lt_div_of_pos_left (sq_pos_of_ne_zero h.ne) (sq_pos_of_pos hs) hst') _).trans_le
        (sub_le_sub_left hM _)⟩

private theorem negative_score_strictAnti {n : ℕ} (x : Fin n → ℝ)
    {r : ℝ} (hr : 0 < r) (m : ℝ) (hle : ∀ i, x i ≤ m) (hlt : ∃ i, x i < m) :
    StrictAntiOn (fun s ↦ s * totalScaleScore x r m s) (Ioi 0) := by
  intro s hs t ht hst
  unfold totalScaleScore
  simp only [Finset.mul_sum]
  obtain ⟨i, hi⟩ := hlt
  exact Finset.sum_lt_sum
    (fun j _ ↦ (scale_nonpositive_comparison hr (sub_nonpos.mpr (hle j)) hs hst).1)
    ⟨i, Finset.mem_univ _, (scale_nonpositive_comparison hr
      (sub_nonpos.mpr (hle i)) hs hst).2 (sub_neg.mpr hi)⟩



private theorem winner_score {n : ℕ} (x : Fin n → ℝ)
    {r s : ℝ} (hr : 0 < r) (m : ℝ) (hs : 0 < s)
    (hM : IsMaxOn (scaleLikelihood x r m) (Ioi 0) s) :
    totalScaleScore x r m s = 0 := by
  let L := fun t : ℝ ↦ ∑ i, log (SkewLSEMG.density r m t (x i))
  have hpos (t : ℝ) (i : Fin n) : 0 < SkewLSEMG.density r m t (x i) :=
    mul_pos (mul_pos hr (exp_pos _)) (cdf_pos _)
  have he (t : ℝ) : L t = log (scaleLikelihood x r m t) := by
    unfold L scaleLikelihood
    exact (log_prod (f := fun i ↦ SkewLSEMG.density r m t (x i))
      (fun i _ ↦ (hpos t i).ne')).symm
  have hL : IsMaxOn L (Ioi 0) s := by
    intro t ht
    change L t ≤ L s
    rw [he t, he s]
    exact log_le_log (Finset.prod_pos fun i _ ↦ hpos t i) (hM ht)
  exact (hL.isLocalMax (Ioi_mem_nhds hs)).hasDerivAt_eq_zero (scale_deriv x hr hs m)

private theorem nonpositive_unique {n : ℕ} (x : Fin n → ℝ) {r : ℝ}
    (hr : 0 < r) (m : ℝ) (hle : ∀ i, x i ≤ m) (hlt : ∃ i, x i < m) :
    ∃! s, s ∈ Ioi (0 : ℝ) ∧ IsMaxOn (scaleLikelihood x r m) (Ioi 0) s := by
  obtain ⟨i, hi⟩ := hlt
  obtain ⟨s, hs, hM⟩ := SkewLSEMG.held_rate_location_above_observation x hr hi
  refine ⟨s, ⟨hs, hM⟩, fun t ⟨ht, hT⟩ ↦ ?_⟩
  have hS := winner_score x hr m hs hM
  have hT' := winner_score x hr m ht hT
  have hanti := negative_score_strictAnti x hr m hle ⟨i,hi⟩
  exact hanti.injOn ht hs (by simp only [hS, hT', mul_zero])

/-- At fixed positive rate and fixed location, all stationary scales form
a finite set. Attaining fits are almost everywhere unique at three free
levels, and pointwise unique when all residuals are nonpositive and one
is negative. Pinned observations retain their multiplicities. -/
theorem held_lambda_mu {k l : ℕ} (counts : Fin k → ℕ)
    (v : Fin l → ℕ) (y : Fin l → ℝ)
    (hN : 0 < Fintype.card (Σ i, Fin (Fin.append v (AE11Occupied.counts counts) i)))
    {r : ℝ} (hr : 0 < r) (m : ℝ) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let z := fun x : Fin n → ℝ ↦ AE5Lomax.expanded (Fin.append v w) (Fin.append y x)
    let L := fun x s ↦ ∏ i, SkewLSEMG.density r m s (z x i)
    let S : Set ℝ := Ioi 0
    (∀ x,
      let B := SkewLSEMG.exponentialTrace (z x) r m
      let T := {s ∈ S | deriv (fun t ↦ ∑ i, log (SkewLSEMG.density r m t (z x i))) s = 0}
      T.Finite ∧
      (∀ s ∈ S, IsMaxOn (L x) S s → s ∈ T) ∧
      ((∃ s ∈ S, IsMaxOn (L x) S s) ↔ ∃ s ∈ S, B ≤ L x s) ∧
      ((¬ ∃ s ∈ S, IsMaxOn (L x) S s) ↔
        (∀ s ∈ S, L x s < B) ∧ IsLUB (L x '' S) B) ∧
      ((∀ i, z x i ≤ m) → (∃ i, z x i < m) →
        ∃! s, s ∈ S ∧ IsMaxOn (L x) S s) ∧
      ((∀ i, z x i = m) → ∀ s ∈ S,
        L x s < (r/2)^Fintype.card (Σ i, Fin (Fin.append v w i)))) ∧
    (3 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      (∃! s, s ∈ S ∧ IsMaxOn (L x) S s) ↔
        ∃ s ∈ S, SkewLSEMG.exponentialTrace (z x) r m ≤ L x s) := by
  intro n w z L S
  constructor
  · intro x B T
    have he : T = {s ∈ Ioi (0 : ℝ) | totalScaleScore (z x) r m s = 0} := by
      ext s
      constructor
      · rintro ⟨hs,h⟩
        exact ⟨hs, (scale_deriv (z x) hr hs m).deriv ▸ h⟩
      · rintro ⟨hs,h⟩
        exact ⟨hs, (scale_deriv (z x) hr hs m).deriv.trans h⟩
    refine ⟨he ▸ finite_scales hN (z x) hr m, ?_,
      SkewLSEMG.held_rate_location_criterion hN (z x) hr,
      LocScaleEMG.held_rate_location_nonattainment hN (z x) hr,
      nonpositive_unique (z x) hr m, ?_⟩
    · intro s hs hm
      rw [he]
      exact ⟨hs, winner_score (z x) hr m hs hm⟩
    · intro hc s hs
      let : Nonempty (Fin (Fintype.card (Σ i, Fin (Fin.append v w i)))) := ⟨⟨0,hN⟩⟩
      have h (i) : SkewLSEMG.density r m s (z x i) < r/2 := by
        rw [hc i]
        exact (SkewLSEMG.held_location_rate_at_sample hr m).2 s hs
      have hp (i) : 0 < SkewLSEMG.density r m s (z x i) :=
        mul_pos (mul_pos hr (exp_pos _)) (cdf_pos _)
      simpa only [L, Finset.prod_const, Finset.card_univ, Fintype.card_fin] using
        Finset.prod_lt_prod_of_nonempty₀
          (fun i _ ↦ hp i)
          (fun i _ ↦ h i) Finset.univ_nonempty
  intro hn
  exact (AE6EMG.held_lambda_mu w (AE11Occupied.counts_pos counts)
    (lt_of_lt_of_le (by decide : 0 < 3) hn) v y hr m).2 hn



private theorem mills_ratio_mono : StrictMono millsRatio := by
  apply strictMono_of_deriv_pos
  intro y
  rw [(mills_ratio_deriv y).deriv]
  apply mul_pos (ratio_pos y)
  apply sub_pos.mpr
  apply (lt_div_iff₀ (show 0 < tailCDF y from cdf_pos _)).mpr
  have h := phi_add_mul_cdf_pos (-y)
  change y * Φ (-y) < φ (-y)
  linarith

private theorem scale_large_uniform {r : ℝ} (hr : 0 < r) (B : ℝ) :
    ∀ᶠ s : ℝ in atTop, ∀ d : ℝ, |d| ≤ B → s * scaleScore r d s < 0 := by
  have hzero (a : ℝ) : Tendsto (fun s : ℝ ↦ a/s^2) atTop (𝓝 0) := by
    simpa only [div_eq_mul_inv, inv_pow, zero_pow (by decide : 2 ≠ 0), mul_zero] using
      (tendsto_inv_atTop_zero.pow 2).const_mul a
  obtain ⟨T,hT⟩ := eventually_atTop.mp (correction_limit.eventually
    (Ioi_mem_nhds (by norm_num : (3/4 : ℝ) < 1)))
  have hrate : Tendsto (fun s : ℝ ↦ (3*r/4)*s) atTop atTop :=
    tendsto_id.const_mul_atTop (by positivity)
  filter_upwards [(hzero B).eventually (Iio_mem_nhds (show 0 < r/4 by positivity)),
    (hzero (B^2)).eventually (Iio_mem_nhds (by norm_num : (0:ℝ)<1/8)),
    hrate.eventually_ge_atTop T, eventually_gt_atTop (0 : ℝ)] with s hB hQ hS hs d hd
  have h1 : -(r/4) < d/s^2 := by
    have h := div_le_div_of_nonneg_right (neg_le_of_abs_le hd) (sq_nonneg s)
    rw [neg_div] at h
    exact (neg_lt_neg hB).trans_le h
  have h2 : d/s^2 < r/4 :=
    (div_le_div_of_nonneg_right (le_of_abs_le hd) (sq_nonneg s)).trans_lt hB
  have hv : 0 < r-d/s^2 := by linarith
  have hh : normalArg r d s = s * (r-d/s^2) := by
    unfold normalArg
    field_simp [hs.ne']
  have he : s * scaleScore r d s =
      d^2/s^2-((r+d/s^2)/(r-d/s^2))*millsCorrection (normalArg r d s) := by
    apply score_split hs
    rw [hh, mul_left_comm, div_mul_cancel₀ _ hv.ne']
  have hY : T ≤ normalArg r d s := by
    rw [hh]
    exact hS.trans (by simpa [mul_comm] using
      mul_le_mul_of_nonneg_left (show 3*r/4 ≤ r-d/s^2 by linarith) hs.le)
  have hV : (3/5 : ℝ) ≤ (r+d/s^2)/(r-d/s^2) := by
    apply (le_div_iff₀ hv).mpr
    linarith
  have hsq : d^2/s^2 < 1/8 := by
    have hD : d^2 ≤ B^2 := (sq_le_sq).mpr (hd.trans (le_abs_self B))
    exact (div_le_div_of_nonneg_right hD (sq_nonneg s)).trans_lt hQ
  have hProd := mul_le_mul hV (hT _ hY).le (by norm_num : (0 : ℝ) ≤ 3/4)
    ((by norm_num : (0 : ℝ) ≤ 3/5).trans hV)
  linarith only [he, hsq, hProd]

private def locationScore {n : ℕ} (x : Fin n → ℝ) (r s m : ℝ) : ℝ :=
  (n : ℝ)*r*s - ∑ i, millsRatio (normalArg r (x i-m) s)

private def locationMoment {n : ℕ} (x : Fin n → ℝ) (r s m : ℝ) : ℝ :=
  ∑ i, millsRatio (normalArg r (x i-m) s) * (x i-m)

private theorem stationary_scale_identity {n : ℕ} (x : Fin n → ℝ) (r : ℝ)
    {s m : ℝ} (_hs : 0 < s) (hL : locationScore x r s m = 0) :
    totalScaleScore x r m s = -(locationMoment x r s m)/s^2 := by
  have h := sub_eq_zero.mp hL
  change (n : ℝ)*r*s = ∑ i, millsRatio (normalArg r (x i-m) s) at h
  let M := fun i ↦ millsRatio (normalArg r (x i-m) s)
  have hTerm (i : Fin n) : scaleScore r (x i-m) s =
      r^2*s-r*M i-(M i*(x i-m))/s^2 := by
    unfold scaleScore M
    ring
  unfold totalScaleScore locationMoment
  simp_rw [hTerm]
  simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul]
  rw [← Finset.mul_sum, ← Finset.sum_div]
  have hh : (∑ i, M i) = (n : ℝ)*r*s := h.symm
  rw [hh]
  unfold M
  ring

private theorem stationary_in_data_hull {n : ℕ} (x : Fin n → ℝ) (r s m : ℝ)
    {l u : Fin n} (hl : ∀ i, x l ≤ x i) (hu : ∀ i, x i ≤ x u)
    (h : locationMoment x r s m = 0) : m ∈ Icc (x l) (x u) := by
  let : Nonempty (Fin n) := ⟨l⟩
  constructor
  · by_contra! hL
    have hp : 0 < locationMoment x r s m := Finset.sum_pos
      (fun i _ ↦ mul_pos (ratio_pos _) (sub_pos.mpr (hL.trans_le (hl i)))) Finset.univ_nonempty
    exact hp.ne' h
  · by_contra! hU
    have hp : locationMoment x r s m < 0 := Finset.sum_neg
      (fun i _ ↦ mul_neg_of_pos_of_neg (ratio_pos _) (sub_neg.mpr ((hu i).trans_lt hU)))
        Finset.univ_nonempty
    exact hp.ne h

private theorem stationary_scale_box {n : ℕ} (x : Fin n → ℝ) {r : ℝ}
    (hr : 0 < r) (l u : Fin n) (hl : ∀ i, x l ≤ x i) (hu : ∀ i, x i ≤ x u) :
    ∃ a b : ℝ, 0 < a ∧ ∀ s > 0, ∀ m : ℝ, locationScore x r s m = 0 →
      totalScaleScore x r m s = 0 → s ∈ Icc a b ∧ m ∈ Icc (x l) (x u) := by
  let B := x u-x l
  obtain ⟨b,hb⟩ := eventually_atTop.mp (scale_large_uniform hr B)
  have hn : 0 < (n : ℝ) := Nat.cast_pos.mpr l.isLt.pos
  let a := millsRatio 0 / ((n : ℝ)*r)
  refine ⟨a,b,div_pos (ratio_pos _) (mul_pos hn hr),?_⟩
  intro s hs m hL hS
  have hMom : locationMoment x r s m = 0 := by
    have he := (stationary_scale_identity x r hs hL)
    rw [hS, eq_comm, div_eq_zero_iff] at he
    exact neg_eq_zero.mp (he.resolve_right (pow_ne_zero _ hs.ne'))
  have hm := stationary_in_data_hull x r s m hl hu hMom
  refine ⟨⟨?_,?_⟩,hm⟩
  · have hsum : millsRatio 0 ≤ ∑ i, millsRatio (normalArg r (x i-m) s) := by
      have hi : 0 ≤ normalArg r (x l-m) s := by
        unfold normalArg
        have h := div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr hm.1) hs.le
        linarith [mul_pos hr hs]
      exact (mills_ratio_mono.monotone hi).trans
        (Finset.single_le_sum (fun i _ ↦ (ratio_pos (normalArg r (x i-m) s)).le)
          (Finset.mem_univ l))
    unfold locationScore at hL
    rw [← sub_eq_zero.mp hL] at hsum
    exact (div_le_iff₀ (mul_pos hn hr)).mpr (by linarith only [hsum])
  · by_contra! hB
    have hd (i) : |x i-m| ≤ B := by
      apply abs_le.mpr
      dsimp [B]
      constructor <;> linarith [hl i,hu i,hm.1,hm.2]
    let : Nonempty (Fin n) := ⟨l⟩
    have H : s * totalScaleScore x r m s < 0 := by
      unfold totalScaleScore
      rw [Finset.mul_sum]
      exact Finset.sum_neg (fun i _ ↦ hb s hB.le _ (hd i)) Finset.univ_nonempty
    rw [hS,mul_zero] at H
    exact (lt_irrefl _ H)



private theorem linear_two (A : (ℝ × ℝ) →L[ℝ] ℝ) (z : ℝ × ℝ) :
    A z = z.1 * A (1,0) + z.2 * A (0,1) := by
  have h : z = z.1 • ((1 : ℝ),(0 : ℝ)) + z.2 • ((0 : ℝ),(1 : ℝ)) := by
    ext <;> simp
  calc
    A z = A (z.1 • (1,0) + z.2 • (0,1)) := congrArg A h
    _ = _ := by rw [map_add, map_smul, map_smul, smul_eq_mul, smul_eq_mul]

private theorem analytic_root {G : ℝ × ℝ → ℝ} {g : ℝ → ℝ} {s : ℝ}
    (hs : 0 < s) (hG : AnalyticAt ℝ G (s,g s))
    (hβ : deriv (fun m ↦ G (s,m)) (g s) ≠ 0)
    (hzero : ∀ t > 0, ∀ m, G (t,m) = 0 ↔ m = g t) :
    AnalyticAt ℝ g s := by
  let p := (s,g s)
  let F := fun z : ℝ × ℝ ↦ (z.1,G z)
  let B := fderiv ℝ G p
  let A := fderiv ℝ F p
  let α := B (1,0)
  let β := B (0,1)
  have hFst : AnalyticAt ℝ (fun z : ℝ × ℝ ↦ z.1) p :=
    (ContinuousLinearMap.fst ℝ ℝ ℝ).analyticAt p
  have hF : AnalyticAt ℝ F p := hFst.prod hG
  have form (z : ℝ × ℝ) : A z = (z.1,z.1*α+z.2*β) := by
    change fderiv ℝ (fun z : ℝ × ℝ ↦ (z.1,G z)) p z = _
    rw [hFst.differentiableAt.fderiv_prodMk hG.differentiableAt]
    simp only [ContinuousLinearMap.prod_apply]
    have hfst : fderiv ℝ (fun z : ℝ × ℝ ↦ z.1) p = ContinuousLinearMap.fst ℝ ℝ ℝ :=
      ((ContinuousLinearMap.fst ℝ ℝ ℝ).hasFDerivAt).fderiv
    rw [hfst]
    exact Prod.ext rfl (linear_two B z)
  have hbD : HasDerivAt (fun m ↦ G (s,m)) β (g s) :=
    hG.differentiableAt.hasFDerivAt.comp_hasDerivAt (g s)
      ((hasDerivAt_const (g s) s).prodMk (hasDerivAt_id (g s)))
  have hb : β ≠ 0 := hbD.deriv ▸ hβ
  have hA : Function.Bijective A := by
    constructor
    · intro z w he
      rw [form, form] at he
      have hx := congrArg Prod.fst he
      have hy := congrArg Prod.snd he
      change z.1 = w.1 at hx
      change z.1*α+z.2*β = w.1*α+w.2*β at hy
      rw [hx, add_right_inj] at hy
      exact Prod.ext hx ((mul_left_inj' hb).mp hy)
    · intro z
      refine ⟨(z.1,(z.2-z.1*α)/β),?_⟩
      rw [form]
      apply Prod.ext
      · rfl
      · change z.1*α+(z.2-z.1*α)/β*β = z.2
        rw [div_mul_cancel₀ _ hb]
        ring
  let E := ContinuousLinearEquiv.ofBijective A (LinearMap.ker_eq_bot.mpr hA.1)
    (LinearMap.range_eq_top.mpr hA.2)
  have hH : HasStrictFDerivAt F (E : (ℝ × ℝ) →L[ℝ] (ℝ × ℝ)) p := hF.hasStrictFDerivAt
  let R := hH.toOpenPartialHomeomorph F
  have hsrc : p ∈ R.source := hH.mem_toOpenPartialHomeomorph_source
  obtain ⟨P,hP⟩ := hF
  have hR : AnalyticAt ℝ R.symm (F p) := by
    apply (R.hasFPowerSeriesAt_symm (i := E) hsrc hP ?_).analyticAt
    let W := continuousMultilinearCurryFin1 ℝ (ℝ × ℝ) (ℝ × ℝ)
    have he : W (P 1) = (E : (ℝ × ℝ) →L[ℝ] (ℝ × ℝ)) := hP.fderiv_eq.symm
    exact (W.symm_apply_apply (P 1)).symm.trans (congrArg W.symm he)
  have hp : F p = (s,0) := Prod.ext rfl ((hzero s hs (g s)).mpr rfl)
  rw [hp] at hR
  let line := fun t : ℝ ↦ (t,(0 : ℝ))
  have hline : AnalyticAt ℝ line s := analyticAt_id.prod analyticAt_const
  have hcomp : AnalyticAt ℝ (fun t ↦ R.symm (line t)) s := hR.comp (f := line) hline
  have hAn : AnalyticAt ℝ (fun t ↦ (R.symm (line t)).2) s :=
    ((ContinuousLinearMap.snd ℝ ℝ ℝ).analyticAt (R.symm (line s))).comp
      (f := fun t ↦ R.symm (line t)) hcomp
  apply hAn.congr
  have htarget : (s,(0 : ℝ)) ∈ R.target := hp ▸ hH.image_mem_toOpenPartialHomeomorph_target
  have hmem : ∀ᶠ t in 𝓝 s, line t ∈ R.target :=
    hline.continuousAt (R.open_target.mem_nhds htarget)
  filter_upwards [hmem, Ioi_mem_nhds hs] with t ht ht'
  have heq := R.right_inv ht
  change F (R.symm (line t)) = line t at heq
  have h1 := congrArg Prod.fst heq
  have h2 := congrArg Prod.snd heq
  change (R.symm (line t)).1 = t at h1
  change G ((R.symm (line t)).1,(R.symm (line t)).2) = 0 at h2
  rw [h1] at h2
  exact (hzero t ht' _).mp h2



private theorem analytic_fst (p : ℝ × ℝ) : AnalyticAt ℝ (fun t : ℝ × ℝ ↦ t.1) p :=
  (ContinuousLinearMap.fst ℝ ℝ ℝ).analyticAt p

private theorem analytic_snd (p : ℝ × ℝ) : AnalyticAt ℝ (fun t : ℝ × ℝ ↦ t.2) p :=
  (ContinuousLinearMap.snd ℝ ℝ ℝ).analyticAt p

private theorem analytic_joint_arg (r x : ℝ) {p : ℝ × ℝ} (hp : 0 < p.1) :
    AnalyticAt ℝ (fun t : ℝ × ℝ ↦ normalArg r (x-t.2) t.1) p :=
  (analyticAt_const.mul (analytic_fst p)).sub
    ((analyticAt_const.sub (analytic_snd p)).div (analytic_fst p) hp.ne')

private theorem analytic_joint_ratio (r x : ℝ) {p : ℝ × ℝ} (hp : 0 < p.1) :
    AnalyticAt ℝ (fun t : ℝ × ℝ ↦ millsRatio (normalArg r (x-t.2) t.1)) p := by
  have h := (analytic_joint_arg r x hp).neg
  exact ((AE4Gaussian.analyticAt_phi _).comp h).div
    ((AE4Gaussian.analyticAt_Phi _).comp h) (cdf_pos _).ne'

private theorem location_score_analytic {n : ℕ} (x : Fin n → ℝ) (r : ℝ)
    {p : ℝ × ℝ} (hp : 0 < p.1) :
    AnalyticAt ℝ (fun t : ℝ × ℝ ↦ locationScore x r t.1 t.2) p := by
  unfold locationScore
  exact (analyticAt_const.mul (analytic_fst p)).sub
    (Finset.analyticAt_fun_sum _ fun i _ ↦ analytic_joint_ratio r (x i) hp)

private theorem location_arg_deriv {s : ℝ} (_hs : 0 < s) (r x m : ℝ) :
    HasDerivAt (fun t ↦ normalArg r (x-t) s) (1/s) m := by
  convert ((hasDerivAt_id m).const_sub x |>.div_const s).const_sub (r*s) using 1
  · rfl
  · ring

private theorem loc_score_deriv {n : ℕ} (x : Fin n → ℝ) (r : ℝ)
    {s : ℝ} (hs : 0 < s) (m : ℝ) :
    HasDerivAt (locationScore x r s)
      (-(∑ i, millsRatio (normalArg r (x i-m) s) *
        (millsRatio (normalArg r (x i-m) s) - normalArg r (x i-m) s) * (1/s))) m := by
  unfold locationScore
  exact (HasDerivAt.fun_sum (u := Finset.univ) fun i _ ↦
    (mills_ratio_deriv (normalArg r (x i-m) s)).comp m (location_arg_deriv hs r (x i) m))
      |>.const_sub ((n : ℝ)*r*s)

private theorem loc_score_deriv_neg {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (r : ℝ)
    {s : ℝ} (hs : 0 < s) (m : ℝ) : deriv (locationScore x r s) m < 0 := by
  rw [(loc_score_deriv x r hs m).deriv]
  apply neg_neg_of_pos
  apply Finset.sum_pos _ ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  intro i _
  let y := normalArg r (x i-m) s
  have hy : y < millsRatio y := by
    apply (lt_div_iff₀ (show 0 < tailCDF y from cdf_pos _)).mpr
    have h := phi_add_mul_cdf_pos (-y)
    change y * Φ (-y) < φ (-y)
    linarith
  exact mul_pos (mul_pos (ratio_pos y) (sub_pos.mpr hy)) (one_div_pos.mpr hs)

private theorem log_loc_term {s r : ℝ} (hr : 0 < r) (hs : 0 < s) (x m : ℝ) :
    HasDerivAt (fun t ↦ log (SkewLSEMG.density r t s x))
      (r-millsRatio (normalArg r (x-m) s)/s) m := by
  have he (t : ℝ) : log (SkewLSEMG.density r t s x) =
      log r + ((r*s)^2/2-r*(x-t)) + log (tailCDF (normalArg r (x-t) s)) := by
    unfold SkewLSEMG.density tailCDF normalArg
    have h : -(r*s-(x-t)/s) = (x-t)/s-r*s := by ring
    rw [h, log_mul (mul_ne_zero hr.ne' (exp_pos _).ne') (cdf_pos _).ne',
      log_mul hr.ne' (exp_pos _).ne', log_exp]
  simp_rw [he]
  have h := ((hasDerivAt_id m).const_sub x |>.const_mul r).const_sub ((r*s)^2/2)
  have hc := ((tail_cdf_deriv (normalArg r (x-m) s)).log (show tailCDF _ ≠ 0 from (cdf_pos _).ne')).comp m
    (location_arg_deriv hs r x m)
  convert (h.const_add (log r)).add hc using 1
  · rfl
  · unfold millsRatio
    ring

private theorem log_loc_deriv {n : ℕ} (x : Fin n → ℝ) {s r : ℝ} (hr : 0 < r)
    (hs : 0 < s) (m : ℝ) :
    HasDerivAt (SkewLSEMG.locationLogLik x r s) (locationScore x r s m / s) m := by
  have h := HasDerivAt.fun_sum (u := Finset.univ) fun i _ ↦ log_loc_term hr hs (x i) m
  convert h using 1
  · rfl
  · unfold locationScore
    rw [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
      Fintype.card_fin, nsmul_eq_mul, ← Finset.sum_div, sub_div, mul_div_cancel_right₀ _ hs.ne']

private theorem analytic_opt_location {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {r : ℝ} (hr : 0 < r) :
    ∃ g : ℝ → ℝ, AnalyticOnNhd ℝ g (Ioi 0) ∧
      (∀ s > 0, ∀ m, locationScore x r s m = 0 ↔ m = g s) ∧
      ∀ s > 0, ∀ m, IsMaxOn (SkewLSEMG.locationLogLik x r s) univ m ↔ m = g s := by
  classical
  let g := fun s : ℝ ↦ if h : 0 < s then
    Classical.choose (SkewLSEMG.held_rate_scale hn x hr h) else 0
  have hMax (s) (hs : 0 < s) : IsMaxOn (SkewLSEMG.locationLogLik x r s) univ (g s) := by
    unfold g
    simp only [hs, dite_true]
    exact (Classical.choose_spec (SkewLSEMG.held_rate_scale hn x hr hs)).1
  have hz (s) (hs : 0 < s) : locationScore x r s (g s) = 0 :=
    (div_eq_zero_iff.mp ((hMax s hs).isLocalMax univ_mem |>.hasDerivAt_eq_zero
      (log_loc_deriv x hr hs (g s)))).resolve_right hs.ne'
  have hZ (s) (hs : 0 < s) (m : ℝ) : locationScore x r s m = 0 ↔ m = g s := by
    have ha : StrictAnti (locationScore x r s) :=
      strictAnti_of_deriv_neg (loc_score_deriv_neg hn x r hs)
    exact ⟨fun he ↦ ha.injective (he.trans (hz s hs).symm),fun he ↦ he ▸ hz s hs⟩
  refine ⟨g,?_,hZ,?_⟩
  · intro s hs
    exact analytic_root (g := g) hs (location_score_analytic x r hs)
      (loc_score_deriv_neg hn x r hs (g s)).ne hZ
  · intro s hs m
    refine ⟨fun h ↦ (hZ s hs m).mp ?_,fun h ↦ h ▸ hMax s hs⟩
    have he := (h.isLocalMax univ_mem).hasDerivAt_eq_zero (log_loc_deriv x hr hs m)
    exact (div_eq_zero_iff.mp he).resolve_right hs.ne'

private theorem joint_scale_analytic {n : ℕ} (x : Fin n → ℝ) (r : ℝ)
    {p : ℝ × ℝ} (hp : 0 < p.1) :
    AnalyticAt ℝ (fun t : ℝ × ℝ ↦ totalScaleScore x r t.2 t.1) p := by
  unfold totalScaleScore
  apply Finset.analyticAt_fun_sum
  intro i _
  have hd : AnalyticAt ℝ (fun t : ℝ × ℝ ↦ x i-t.2) p :=
    analyticAt_const.sub (analytic_snd p)
  have hg := hd.div ((analytic_fst p).pow 2) (pow_ne_zero _ hp.ne')
  unfold scaleScore
  exact (analyticAt_const.mul (analytic_fst p)).sub
    ((analyticAt_const.add hg).mul (analytic_joint_ratio r (x i) hp))

private theorem joint_log_analytic {n : ℕ} (x : Fin n → ℝ) {r : ℝ} (hr : 0 < r)
    {p : ℝ × ℝ} (hp : 0 < p.1) :
    AnalyticAt ℝ (fun t : ℝ × ℝ ↦ SkewLSEMG.locationLogLik x r t.1 t.2) p := by
  unfold SkewLSEMG.locationLogLik
  apply Finset.analyticAt_fun_sum
  intro i _
  have he (t : ℝ × ℝ) : log (SkewLSEMG.density r t.2 t.1 (x i)) =
      log r + ((r*t.1)^2/2-r*(x i-t.2)) +
        log (tailCDF (normalArg r (x i-t.2) t.1)) := by
    unfold SkewLSEMG.density tailCDF normalArg
    have h : -(r*t.1-(x i-t.2)/t.1) = (x i-t.2)/t.1-r*t.1 := by ring
    rw [h, log_mul (mul_ne_zero hr.ne' (exp_pos _).ne') (cdf_pos _).ne',
      log_mul hr.ne' (exp_pos _).ne', log_exp]
  simp_rw [he]
  have hR : AnalyticAt ℝ (fun t : ℝ × ℝ ↦ (r*t.1)^2) p :=
    (analyticAt_const.mul (analytic_fst p)).pow 2
  have hD : AnalyticAt ℝ (fun t : ℝ × ℝ ↦ r*(x i-t.2)) p :=
    analyticAt_const.mul (analyticAt_const.sub (analytic_snd p))
  have hT : AnalyticAt ℝ (fun t : ℝ × ℝ ↦ tailCDF (normalArg r (x i-t.2) t.1)) p :=
    (AE4Gaussian.analyticAt_Phi _).comp (analytic_joint_arg r (x i) hp).neg
  have hLog : AnalyticAt ℝ (fun t : ℝ × ℝ ↦ log (tailCDF (normalArg r (x i-t.2) t.1))) p :=
    AnalyticAt.comp (x := p) (analyticAt_log (show 0 < tailCDF (normalArg r (x i-p.2) p.1) from cdf_pos _)) hT
  exact (analyticAt_const.add ((hR.div analyticAt_const two_ne_zero).sub hD)).add hLog

private theorem profile_scale_deriv {n : ℕ} (x : Fin n → ℝ) {r : ℝ} (hr : 0 < r)
    {g : ℝ → ℝ} {s : ℝ} (hs : 0 < s) (hg : AnalyticAt ℝ g s)
    (hZ : locationScore x r s (g s) = 0) :
    HasDerivAt (fun t ↦ SkewLSEMG.locationLogLik x r t (g t))
      (totalScaleScore x r (g s) s) s := by
  let J := fun p : ℝ × ℝ ↦ SkewLSEMG.locationLogLik x r p.1 p.2
  let A := fderiv ℝ J (s,g s)
  have h : HasFDerivAt J A (s,g s) :=
    (joint_log_analytic x hr (p := (s,g s)) hs).differentiableAt.hasFDerivAt
  have h1 : A (1,0) = totalScaleScore x r (g s) s := by
    have h' := h.comp_hasDerivAt s ((hasDerivAt_id s).prodMk (hasDerivAt_const s (g s)))
    change HasDerivAt (fun t ↦ SkewLSEMG.locationLogLik x r t (g s)) (A (1,0)) s at h'
    exact h'.unique (scale_deriv x hr hs (g s))
  have h2 : A (0,1) = 0 := by
    have h' := (h.comp_hasDerivAt (g s)
      ((hasDerivAt_const (g s) s).prodMk (hasDerivAt_id (g s)))).unique
        (log_loc_deriv x hr hs (g s))
    simpa only [hZ,zero_div] using h'
  have hD := h.comp_hasDerivAt s ((hasDerivAt_id s).prodMk hg.differentiableAt.hasDerivAt)
  convert hD using 1
  · rfl
  · rw [linear_two A, h1, h2]
    simp


set_option maxHeartbeats 1000000 in
private theorem profiled_rate_scales {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    {r : ℝ} (hr : 0 < r) :
    ∃ g : ℝ → ℝ,
      (∀ s > 0, ∀ m, IsMaxOn (SkewLSEMG.locationLogLik x r s) univ m ↔ m = g s) ∧
      {s ∈ Ioi (0 : ℝ) | deriv (fun t ↦ SkewLSEMG.locationLogLik x r t (g t)) s = 0}.Finite ∧
      ∀ p ∈ univ ×ˢ Ioi (0 : ℝ),
        IsMaxOn (fun q : ℝ × ℝ ↦ ∏ i, SkewLSEMG.density r q.1 q.2 (x i))
          (univ ×ˢ Ioi (0 : ℝ)) p →
        p.1 = g p.2 ∧ deriv (fun t ↦ SkewLSEMG.locationLogLik x r t (g t)) p.2 = 0 := by
  classical
  obtain ⟨g,hg,hzero,hmax⟩ := analytic_opt_location x hn hr
  let H := fun s ↦ totalScaleScore x r (g s) s
  have hD (s : ℝ) (hs : 0 < s) :
      HasDerivAt (fun t ↦ SkewLSEMG.locationLogLik x r t (g t)) (H s) s :=
    profile_scale_deriv x hr hs (hg s hs) ((hzero s hs _).mpr rfl)
  have hA : AnalyticOnNhd ℝ H (Ioi 0) := by
    intro s hs
    have hh : AnalyticAt ℝ (fun t : ℝ ↦ (t,g t)) s := analyticAt_id.prod (hg s hs)
    exact (joint_scale_analytic x r (p := (s,g s)) hs).comp
      (f := fun t : ℝ ↦ (t,g t)) hh
  have hN : (Finset.univ : Finset (Fin n)).Nonempty := ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  obtain ⟨l,_,hl⟩ := Finset.exists_min_image Finset.univ x hN
  obtain ⟨u,_,hu⟩ := Finset.exists_max_image Finset.univ x hN
  obtain ⟨a,b,ha,hbox⟩ :=
    stationary_scale_box x hr l u (fun i ↦ hl i (Finset.mem_univ _))
      (fun i ↦ hu i (Finset.mem_univ _))
  have hbox' (s : ℝ) (hs : 0 < s) (hz : H s = 0) : s ∈ Icc a b :=
    (hbox s hs (g s) ((hzero s hs _).mpr rfl) hz).1
  have hne : ¬ EqOn H 0 (Ioi 0) := by
    intro he
    have h := hbox' (a/2) (half_pos ha) (he (show a/2 ∈ Ioi 0 from half_pos ha))
    linarith [h.1]
  have hFin := finite_interior_zeros hA hne (K := Icc a b)
    isCompact_Icc (fun _ ht ↦ ha.trans_le ht.1)
  refine ⟨g,hmax,hFin.subset ?_,?_⟩
  · intro s hs
    have hz : H s = 0 := (hD s hs.1).deriv ▸ hs.2
    exact ⟨hbox' s hs.1 hz,hz⟩
  · intro p hp hP
    have hpos (m s : ℝ) (i : Fin n) : 0 < SkewLSEMG.density r m s (x i) :=
      mul_pos (mul_pos hr (exp_pos _)) (cdf_pos _)
    have he (m s : ℝ) :
        SkewLSEMG.locationLogLik x r s m = log (∏ i, SkewLSEMG.density r m s (x i)) :=
      (log_prod (f := fun i ↦ SkewLSEMG.density r m s (x i))
        (fun i _ ↦ (hpos m s i).ne')).symm
    have hs : 0 < p.2 := hp.2
    have hM : IsMaxOn (SkewLSEMG.locationLogLik x r p.2) univ p.1 := by
      intro m _
      change SkewLSEMG.locationLogLik x r p.2 m ≤ SkewLSEMG.locationLogLik x r p.2 p.1
      rw [he,he]
      exact log_le_log (Finset.prod_pos fun i _ ↦ hpos m p.2 i)
        (hP (show (m,p.2) ∈ univ ×ˢ Ioi (0 : ℝ) from ⟨mem_univ _,hs⟩))
    have hG := (hmax p.2 hs p.1).mp hM
    have hS : IsMaxOn (scaleLikelihood x r p.1) (Ioi 0) p.2 := by
      intro t ht
      change (∏ i, SkewLSEMG.density r p.1 t (x i)) ≤ ∏ i, SkewLSEMG.density r p.1 p.2 (x i)
      have hmem : (p.1,t) ∈ (univ : Set ℝ) ×ˢ Ioi (0 : ℝ) := ⟨mem_univ _,ht⟩
      specialize hP hmem
      exact hP
    refine ⟨hG,(hD p.2 hs).deriv.trans ?_⟩
    have hw := winner_score x hr p.1 hs hS
    rw [hG] at hw
    exact hw

/-- The held-rate location profile has a finite set of stationary positive
scales and a unique conditional location at each scale. The exact moving
exponential comparison and five-level uniqueness use the occupied chart. -/
theorem held_lambda {k l : ℕ} (counts : Fin k → ℕ)
    (v : Fin l → ℕ) (y : Fin l → ℝ) {r : ℝ} (hr : 0 < r) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    (∀ x : Fin n → ℝ,
      let z := AE5Lomax.expanded (Fin.append v w) (Fin.append y x)
      let S : Set (ℝ × ℝ) := univ ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ∏ j, SkewLSEMG.density r p.1 p.2 (z j)
      ∀ i, (∀ j, z i ≤ z j) →
        let B := ∏ j, r * exp (-r * (z j - z i))
        ((∃ p ∈ S, IsMaxOn L S p) ↔ ∃ p ∈ S, B ≤ L p) ∧
        ((¬ ∃ p ∈ S, IsMaxOn L S p) ↔ (∀ p ∈ S, L p < B) ∧ IsLUB (L '' S) B) ∧
        (∀ s > 0, ∃! m, IsMaxOn (fun m ↦ L (m,s)) univ m) ∧
        ∃ g : ℝ → ℝ,
          (∀ s > 0, ∀ m, IsMaxOn (SkewLSEMG.locationLogLik z r s) univ m ↔ m = g s) ∧
          {s ∈ Ioi (0 : ℝ) | deriv (fun t ↦ SkewLSEMG.locationLogLik z r t (g t)) s = 0}.Finite ∧
          ∀ p ∈ S, IsMaxOn L S p → p.1 = g p.2 ∧
            deriv (fun t ↦ SkewLSEMG.locationLogLik z r t (g t)) p.2 = 0) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let z := AE5Lomax.expanded (Fin.append v w) (Fin.append y x)
      let S : Set (ℝ × ℝ) := univ ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ∏ j, SkewLSEMG.density r p.1 p.2 (z j)
      ∀ i, (∀ j, z i ≤ z j) →
        ((∃! p, p ∈ S ∧ IsMaxOn L S p) ↔ ∃ p ∈ S, (∏ j, r * exp (-r * (z j - z i))) ≤ L p)) := by
  intro n w
  have H := AE6EMG.held_lambda w (AE11Occupied.counts_pos counts) v y hr
  refine ⟨?_,H.2⟩
  intro x z S L i hi B
  have h := H.1 x i hi
  exact ⟨h.1,h.2.1,h.2.2,profiled_rate_scales z i.isLt.pos hr⟩

end

end UnivariateML.AE15EMG

end
