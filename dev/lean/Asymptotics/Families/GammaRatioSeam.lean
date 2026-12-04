module

public import Asymptotics.Special.Binet
import all Asymptotics.Special.Binet
import Mathlib.Analysis.Calculus.ContDiff.Deriv

set_option linter.style.header false

@[expose] public section

open Real Filter Topology Set MeasureTheory
open scoped ContDiff

namespace Asymptotics.GammaRatioSeam

noncomputable section

/-- Removable inverse-large-shape chart for the log-gamma normalizer. -/
def ratioExt (p t : ℝ) : ℝ :=
  p*Binet.logQuot (p*t)+(p-1/2)*log (1+p*t)-p+
    Binet.seam (t/(1+p*t))-Binet.seam t

theorem ratioExt_identity {p t : ℝ} (hp : 0 < p) (ht : 0 < t) :
    ratioExt p t = log (Gamma (t⁻¹+p))-log (Gamma t⁻¹)-p*log t⁻¹ := by
  have hpt : 0 < 1+p*t := by positivity
  have h1 := Binet.remainder_identity (a := t/(1+p*t)) (div_pos ht hpt)
  have h2 := Binet.remainder_identity ht
  have he : (t/(1+p*t))⁻¹ = t⁻¹+p := by field_simp
  rw [he] at h1
  unfold Binet.remainder at h1 h2
  have hlog : log (t⁻¹+p) = log t⁻¹+log (1+p*t) := by
    rw [← log_mul (inv_pos.mpr ht).ne' hpt.ne']
    congr 1
    field_simp
  unfold ratioExt
  rw [Binet.logQuot_formula (mul_pos hp ht).ne',← h1,← h2,hlog]
  field_simp
  ring

theorem ratioExt_zero (p : ℝ) : ratioExt p 0 = 0 := by
  simp [ratioExt,Binet.logQuot_zero,Binet.seam_zero]

theorem arg_derivative (p : ℝ) {t : ℝ} (ht : 1+p*t ≠ 0) :
    HasDerivAt (fun u : ℝ ↦ u/(1+p*u)) ((1+p*t)⁻¹^2) t := by
  have h := (hasDerivAt_id t).div (((hasDerivAt_id t).const_mul p).const_add 1) ht
  convert h using 1
  · rfl
  · simp only [id_eq]
    field_simp
    ring

theorem ratioExt_hasDeriv (p : ℝ) {t : ℝ} (ht : 0 < 1+p*t) :
    HasDerivAt (ratioExt p)
      (p^2*deriv Binet.logQuot (p*t)+(p-1/2)*p/(1+p*t)+
        deriv Binet.seam (t/(1+p*t))*(1+p*t)⁻¹^2-deriv Binet.seam t) t := by
  have hq := (Binet.logQuot_analytic (show -1 < p*t by linarith)).differentiableAt.hasDerivAt
  have hmul := (hasDerivAt_id t).const_mul p
  have h1 := (hq.comp t hmul).const_mul p
  have h2 := ((hmul.const_add 1).log ht.ne').const_mul (p-1/2)
  have hs : HasDerivAt Binet.seam (deriv Binet.seam (t/(1+p*t))) (t/(1+p*t)) := by
    rw [Binet.seam_derivative]; exact Binet.seam_hasDeriv _
  have hs' : HasDerivAt Binet.seam (deriv Binet.seam t) t := by
    rw [Binet.seam_derivative]; exact Binet.seam_hasDeriv _
  have h3 := hs.comp t (arg_derivative p ht.ne')
  have h := (((h1.add h2).sub_const p).add h3).sub hs'
  convert h using 1
  · rfl
  · simp only [id_eq]
    ring

theorem ratioExt_first (p : ℝ) :
    HasDerivAt (ratioExt p) (p*(p-1)/2) 0 := by
  have h := ratioExt_hasDeriv p (t := 0) (by simp)
  convert h using 1
  norm_num [Binet.logQuot_first.deriv,Binet.seam_first.deriv]
  ring

theorem ratioExt_second (p : ℝ) :
    HasDerivAt (deriv (ratioExt p)) (-(p*(p-1)*(2*p-1))/6) 0 := by
  have he : deriv (ratioExt p) =ᶠ[𝓝 (0:ℝ)] fun t ↦
      p^2*deriv Binet.logQuot (p*t)+(p-1/2)*p/(1+p*t)+
        deriv Binet.seam (t/(1+p*t))*(1+p*t)⁻¹^2-deriv Binet.seam t := by
    have hc : Continuous (fun t : ℝ ↦ 1+p*t) := by fun_prop
    filter_upwards [(hc.continuousAt (x := 0)).eventually_mem (Ioi_mem_nhds (by simp : 0 < 1+p*0))] with t ht
    exact (ratioExt_hasDeriv p ht).deriv
  have hmul := (hasDerivAt_id (0:ℝ)).const_mul p
  have h1 : HasDerivAt (fun t ↦ deriv Binet.logQuot (p*t)) ((2/3)*p) 0 := by
    have h : HasDerivAt (deriv Binet.logQuot) (2/3) (p*0) := by simpa using Binet.logQuot_second
    convert h.comp 0 hmul using 1
    · rfl
    · ring
  have h2 := ((hmul.const_add 1).inv (by simp : 1+p*0 ≠ 0))
  have h2' : HasDerivAt (fun t : ℝ ↦ (1+p*t)⁻¹) (-p) 0 := by
    convert h2 using 1
    · rfl
    · simp
  have harg := arg_derivative p (t := 0) (by simp)
  have h3 : HasDerivAt (fun t ↦ deriv Binet.seam (t/(1+p*t))) 0 0 := by
    have h : HasDerivAt (deriv Binet.seam) 0 (0/(1+p*0)) := by simpa using Binet.seam_second
    convert h.comp 0 harg using 1
    · rfl
    · simp
  have h4 := h2'.pow 2
  have h := (((h1.const_mul (p^2)).add (h2'.const_mul ((p-1/2)*p))).add
      (h3.mul h4)).sub Binet.seam_second
  have h' : HasDerivAt (fun t ↦ p^2*deriv Binet.logQuot (p*t)+(p-1/2)*p/(1+p*t)+
      deriv Binet.seam (t/(1+p*t))*(1+p*t)⁻¹^2-deriv Binet.seam t)
      (-(p*(p-1)*(2*p-1))/6) 0 := by
    convert h using 1
    · funext t
      simp only [Pi.sub_apply,Pi.add_apply,Pi.mul_apply,Pi.pow_apply,div_eq_mul_inv]
    · norm_num [Binet.seam_first.deriv]
      ring
  exact h'.congr_of_eventuallyEq he

/-- The beta-prime kernel relative to its powered-gamma face, in a
one-sided seam t=1/q. It has a removable extension for each observation. -/
def kernelExt (p Y t : ℝ) : ℝ :=
  -(Y*Binet.logQuot (t*Y)) - p*log (1+t*Y)+Y

theorem kernelExt_identity {p Y t : ℝ} (hY : 0 < Y) (ht : 0 < t) :
    kernelExt p Y t = -(t⁻¹+p)*log (1+t*Y)+Y := by
  rw [kernelExt,Binet.logQuot_formula (mul_pos ht hY).ne']
  field_simp
  ring

theorem kernelExt_zero (p Y : ℝ) : kernelExt p Y 0 = 0 := by
  simp [kernelExt,Binet.logQuot_zero]

theorem kernelExt_first (p Y : ℝ) :
    HasDerivAt (kernelExt p Y) (Y^2/2-p*Y) 0 := by
  have hmul := (hasDerivAt_id (0:ℝ)).mul_const Y
  have hq : HasDerivAt Binet.logQuot (-1/2) (0*Y) := by simpa using Binet.logQuot_first
  have h := (((hq.comp 0 hmul).const_mul (-Y)).sub
    (((hmul.const_add 1).log (by simp : 1+0*Y ≠ 0)).const_mul p)).add_const Y
  convert h using 1
  · funext t; unfold kernelExt; simp only [Pi.sub_apply,Pi.add_apply,Function.comp_apply,id_eq]; ring
  · simp
    ring

theorem seamScore_first (p Y : ℝ) :
    HasDerivAt (fun t ↦ ratioExt p t+kernelExt p Y t)
      (Y^2/2-p*Y+p*(p-1)/2) 0 := by
  convert (ratioExt_first p).add (kernelExt_first p Y) using 1
  ring

theorem continuous_transformSecond :
    Continuous (fun a : ℝ ↦ ∫ u in Ioi (0:ℝ),
      exp (-u)*u^2*deriv (deriv Binet.kernel) (a*u)) := by
  obtain ⟨M,hM,hbound⟩ := Binet.kernel_second_bounded
  have hc : Continuous (deriv (deriv Binet.kernel)) :=
    continuous_iff_continuousAt.mpr fun t ↦ (Binet.kernel_analytic t).deriv.deriv.continuousAt
  apply continuous_of_dominated (bound := fun u : ℝ ↦ exp (-u)*u^2*M)
  · intro a
    exact (Binet.weighted_integrable hc hbound 2 a).aestronglyMeasurable
  · intro a
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with u hu
    have hu' : 0 ≤ u := le_of_lt hu
    rw [norm_mul,Real.norm_eq_abs,abs_of_nonneg (mul_nonneg (exp_pos _).le (sq_nonneg u))]
    exact mul_le_mul_of_nonneg_left (hbound _) (mul_nonneg (exp_pos _).le (sq_nonneg u))
  · exact (Binet.exp_power_integrable 2).mul_const M
  · exact ae_of_all _ fun u ↦ continuous_const.mul (hc.comp (continuous_id.mul_const u))

theorem contDiff_seam : ContDiff ℝ 2 Binet.seam := by
  have hT : Continuous Binet.transform :=
    continuous_iff_continuousAt.mpr fun a ↦ (Binet.transform_first a).continuousAt
  have hT' : Continuous Binet.transformFirst :=
    continuous_iff_continuousAt.mpr fun a ↦ (Binet.transform_second a).continuousAt
  have he : deriv (deriv Binet.seam) = fun a ↦
      2*Binet.transformFirst a+a*(∫ u in Ioi (0:ℝ),
        exp (-u)*u^2*deriv (deriv Binet.kernel) (a*u)) :=
    funext fun a ↦ (Binet.seam_hasDeriv_deriv a).deriv
  rw [show (2:ℕ∞ω) = 1+1 from rfl,contDiff_succ_iff_deriv]
  refine ⟨fun a ↦ (Binet.seam_hasDeriv a).differentiableAt,?_,?_⟩
  · simp
  · rw [contDiff_one_iff_deriv]
    refine ⟨fun a ↦ (Binet.seam_hasDeriv_deriv a).differentiableAt,?_⟩
    rw [he]
    exact (hT'.const_mul 2).add (continuous_id.mul continuous_transformSecond)

/-- Joint C² normalizer extension at all positive shapes and the seam. -/
theorem contDiffAt_ratioExt (w : ℝ × ℝ) (hw : 0 < 1+w.1*w.2) :
    ContDiffAt ℝ 2 (fun w : ℝ × ℝ ↦ ratioExt w.1 w.2) w := by
  have hP : ContDiffAt ℝ 2 (fun w : ℝ × ℝ ↦ w.1*w.2) w := by fun_prop
  have hQ := ((Binet.logQuot_analytic (show -1 < w.1*w.2 by linarith)).contDiffAt (n := 2)).comp w hP
  have hS : ContDiffAt ℝ 2 (fun w : ℝ × ℝ ↦ 1+w.1*w.2) w := by fun_prop
  have hlog := hS.log hw.ne'
  have hR : ContDiffAt ℝ 2 (fun w : ℝ × ℝ ↦ w.2/(1+w.1*w.2)) w := by
    exact contDiff_snd.contDiffAt.div hS hw.ne'
  have h1 := contDiff_seam.contDiffAt.comp w hR
  have h2 := contDiff_seam.contDiffAt.comp w (contDiff_snd.contDiffAt (x := w))
  unfold ratioExt
  exact ((((contDiff_fst.contDiffAt.mul hQ).add
    ((contDiff_fst.contDiffAt.sub contDiff_const.contDiffAt).mul hlog)).sub
      contDiff_fst.contDiffAt).add h1).sub h2

theorem contDiffAt_kernelExt (w : ℝ × ℝ × ℝ) (hw : 0 < 1+w.2.2*w.2.1) :
    ContDiffAt ℝ 2 (fun w : ℝ × ℝ × ℝ ↦ kernelExt w.1 w.2.1 w.2.2) w := by
  have hP : ContDiffAt ℝ 2 (fun w : ℝ × ℝ × ℝ ↦ w.2.2*w.2.1) w := by fun_prop
  have hQ := ((Binet.logQuot_analytic (show -1 < w.2.2*w.2.1 by linarith)).contDiffAt (n := 2)).comp w hP
  have hS : ContDiffAt ℝ 2 (fun w : ℝ × ℝ × ℝ ↦ 1+w.2.2*w.2.1) w := by fun_prop
  have hlog := hS.log hw.ne'
  have hY : ContDiffAt ℝ 2 (fun w : ℝ × ℝ × ℝ ↦ w.2.1) w := by fun_prop
  unfold kernelExt
  exact (((hY.mul hQ).neg.sub (contDiff_fst.contDiffAt.mul hlog)).add hY)


theorem log_eq_mul_logQuot {u : ℝ} (hu : 0 ≤ u) :
    log (1+u) = u*Binet.logQuot u := by
  rcases hu.eq_or_lt with h | h
  · rw [← h,zero_mul,add_zero,log_one]
  · rw [Binet.logQuot_formula h.ne',mul_div_cancel₀ _ h.ne']

/-- Uniform in every observation, even when tY is arbitrarily large.
The cubic envelope is polynomial in the gamma observation Y. -/
theorem kernel_cubic_bound {p Y t : ℝ} (hp : 0 ≤ p) (hY : 0 ≤ Y)
    (ht : 0 ≤ t) (ht1 : t ≤ 1) :
    |kernelExt p Y t-t*(Y^2/2-p*Y)-t^2*(p*Y^2/2-Y^3/3)| ≤
      t^3*((Y+p*Y)*Y^3/4+p*Y^3/3) := by
  let R := Binet.logQuot (t*Y)-(1-t*Y/2+(t*Y)^2/3)
  have hr : |R| ≤ (t*Y)^3/4 := Binet.logQuot_remainder_bound (mul_nonneg ht hY)
  have he : kernelExt p Y t-t*(Y^2/2-p*Y)-t^2*(p*Y^2/2-Y^3/3) =
      -(Y+p*t*Y)*R-p*Y^3*t^3/3 := by
    unfold kernelExt
    rw [log_eq_mul_logQuot (mul_nonneg ht hY)]
    dsimp [R]
    ring
  rw [he,sub_eq_add_neg]
  have h1 := abs_add_le (-(Y+p*t*Y)*R) (-(p*Y^3*t^3/3))
  rw [abs_mul,abs_neg,abs_of_nonneg (show 0 ≤ Y+p*t*Y by positivity),
    abs_neg,abs_of_nonneg (show 0 ≤ p*Y^3*t^3/3 by positivity)] at h1
  have h2 := mul_le_mul_of_nonneg_left hr (show 0 ≤ Y+p*t*Y by positivity)
  have h3 := mul_le_mul_of_nonneg_right
    (show Y+p*t*Y ≤ Y+p*Y by nlinarith [mul_le_mul_of_nonneg_left ht1 hp,
      mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left ht1 hp) hY])
    (show 0 ≤ (t*Y)^3/4 by positivity)
  calc
    _ ≤ (Y+p*t*Y)*|R|+p*Y^3*t^3/3 := h1
    _ ≤ (Y+p*Y)*(t*Y)^3/4+p*Y^3*t^3/3 := by nlinarith only [h2,h3]
    _ = _ := by ring

/-- Jointly polynomial dependence on the finite gamma shape in the
normalizer's cubic remainder. -/
theorem ratio_cubic_bound :
    ∃ C ≥ 0, ∀ p t : ℝ, 0 ≤ p → 0 ≤ t → t ≤ 1 →
      |ratioExt p t-t*(p*(p-1)/2)+t^2*(p*(p-1)*(2*p-1)/12)| ≤
        t^3*((p+|p-1/2| *p)*p^3/4+|p-1/2| *p^3/3+2*C+p^2/12) := by
  obtain ⟨C,hC,hbound⟩ := Binet.seam_cubic_bound
  refine ⟨C,hC,?_⟩
  intro p t hp ht ht1
  let A := t/(1+p*t)
  let R := Binet.logQuot (p*t)-(1-p*t/2+(p*t)^2/3)
  have hd : 0 < 1+p*t := by positivity
  have hA : 0 ≤ A := div_nonneg ht hd.le
  have hAt : A ≤ t := (div_le_iff₀ hd).mpr (by nlinarith [mul_nonneg hp (sq_nonneg t)])
  have hR := Binet.logQuot_remainder_bound (mul_nonneg hp ht)
  have hS1 := hbound A hA
  have hS2 := hbound t ht
  have hS3 : |Binet.seam A-A/12| ≤ C*t^3 :=
    hS1.trans (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ hA hAt 3) hC)
  have heA : A/12-t/12 + p*t^2/12 = p^2*t^3/(12*(1+p*t)) := by
    dsimp [A]
    field_simp
    ring
  have he : ratioExt p t-t*(p*(p-1)/2)+t^2*(p*(p-1)*(2*p-1)/12) =
      (p+(p-1/2)*p*t)*R+(p-1/2)*p^3*t^3/3+
        (Binet.seam A-A/12)-(Binet.seam t-t/12)+p^2*t^3/(12*(1+p*t)) := by
    unfold ratioExt
    rw [log_eq_mul_logQuot (mul_nonneg hp ht)]
    dsimp [R]
    change _ = _
    have heA' : Binet.seam A-Binet.seam t =
      (Binet.seam A-A/12)-(Binet.seam t-t/12)-p*t^2/12+
        p^2*t^3/(12*(1+p*t)) := by linarith [heA]
    change p*Binet.logQuot (p*t)+(p-1/2)*(p*t*Binet.logQuot (p*t))-p+
      Binet.seam A-Binet.seam t-t*(p*(p-1)/2)+t^2*(p*(p-1)*(2*p-1)/12) = _
    linear_combination heA'
  have hcoeff : |p+(p-1/2)*p*t| ≤ p+|p-1/2| *p := by
    have hh := abs_add_le p ((p-1/2)*p*t)
    rw [abs_of_nonneg hp,abs_mul,abs_mul,abs_of_nonneg hp,abs_of_nonneg ht] at hh
    have hmul := mul_le_mul_of_nonneg_left ht1 (mul_nonneg (abs_nonneg (p-1/2)) hp)
    linarith
  have hlast : 0 ≤ p^2*t^3/(12*(1+p*t)) := by positivity
  have hlast' : p^2*t^3/(12*(1+p*t)) ≤ p^2*t^3/12 := by
    apply (div_le_div_iff₀ (by positivity) (by norm_num)).mpr
    have h := mul_nonneg (sq_nonneg p) (mul_nonneg (pow_nonneg ht 3) (mul_nonneg hp ht))
    nlinarith only [h]
  rw [he]
  have h1 := abs_add_le ((p+(p-1/2)*p*t)*R+(p-1/2)*p^3*t^3/3+
    (Binet.seam A-A/12)-(Binet.seam t-t/12)) (p^2*t^3/(12*(1+p*t)))
  rw [abs_of_nonneg hlast] at h1
  have h2 := abs_add_le ((p+(p-1/2)*p*t)*R+(p-1/2)*p^3*t^3/3+
    (Binet.seam A-A/12)) (-(Binet.seam t-t/12))
  rw [← sub_eq_add_neg,abs_neg] at h2
  have h3 := abs_add_le ((p+(p-1/2)*p*t)*R+(p-1/2)*p^3*t^3/3) (Binet.seam A-A/12)
  have h4 := abs_add_le ((p+(p-1/2)*p*t)*R) ((p-1/2)*p^3*t^3/3)
  rw [abs_mul,abs_div,abs_mul,abs_mul,abs_of_nonneg (pow_nonneg hp 3),
    abs_of_nonneg (pow_nonneg ht 3),abs_of_nonneg (by norm_num : (0:ℝ)≤3)] at h4
  have h5 := mul_le_mul hcoeff hR (abs_nonneg R) (show 0 ≤ p+|p-1/2| *p by positivity)
  change |R| ≤ (p*t)^3/4 at hR
  nlinarith only [h1,h2,h3,h4,h5,hS3,hS2,hlast']


theorem logQuot_product_identity {u : ℝ} (hu : -1 < u) :
    Binet.logQuot u+u*deriv Binet.logQuot u = (1+u)⁻¹ := by
  have hq := (Binet.logQuot_analytic hu).differentiableAt.hasDerivAt
  have hd := (hasDerivAt_id u).mul hq
  have hl := ((hasDerivAt_id u).const_add 1).log (by linarith : 1+u ≠ 0)
  have he : (fun t : ℝ ↦ t*Binet.logQuot t) =ᶠ[𝓝 u] fun t ↦ log (1+t) := by
    filter_upwards [Ioi_mem_nhds hu] with t ht
    by_cases h : t = 0
    · simp [h]
    · rw [Binet.logQuot_formula h,mul_div_cancel₀ _ h]
  have h := (hd.congr_of_eventuallyEq he.symm).unique hl
  simpa only [id_eq,one_mul,one_div] using h

theorem logQuot_second_identity {u : ℝ} (hu : -1 < u) :
    2*deriv Binet.logQuot u+u*deriv (deriv Binet.logQuot) u = -((1+u)⁻¹)^2 := by
  have hq := (Binet.logQuot_analytic hu).differentiableAt.hasDerivAt
  have hq' := (Binet.logQuot_analytic hu).deriv.differentiableAt.hasDerivAt
  have hd := hq.add ((hasDerivAt_id u).mul hq')
  have hl := ((hasDerivAt_id u).const_add 1).inv (by linarith : 1+u ≠ 0)
  have he : (fun t : ℝ ↦ Binet.logQuot t+t*deriv Binet.logQuot t) =ᶠ[𝓝 u]
      fun t ↦ (1+t)⁻¹ := by
    filter_upwards [Ioi_mem_nhds hu] with t ht
    exact logQuot_product_identity ht
  have h := (hd.congr_of_eventuallyEq he.symm).unique hl
  simp only [id_eq,one_mul,neg_div,one_div,← inv_pow] at h
  linarith

theorem logQuot_nonnegative_le_one {u : ℝ} (hu : 0 ≤ u) :
    0 ≤ Binet.logQuot u ∧ Binet.logQuot u ≤ 1 := by
  rcases hu.eq_or_lt with h | h
  · simp [← h,Binet.logQuot_zero]
  rw [Binet.logQuot_formula h.ne']
  exact ⟨div_nonneg (log_nonneg (by linarith)) h.le,
    (div_le_one₀ h).mpr (by linarith [log_le_sub_one_of_pos (by linarith : 0 < 1+u)])⟩

/-- Uniform bounds for the first two log-quotient derivatives on the
whole feasible half-line. Thus the moving product tY creates only
polynomial factors from chain differentiation, not singular 1/t factors. -/
theorem logQuot_derivatives_bounded :
    ∃ C ≥ 0, ∀ u ≥ 0, |deriv Binet.logQuot u| ≤ C ∧
      |deriv (deriv Binet.logQuot) u| ≤ C := by
  have h1 : ContinuousOn (deriv Binet.logQuot) (Icc (0:ℝ) 1) :=
    fun u hu ↦ (Binet.logQuot_analytic (by linarith [hu.1])).deriv.continuousAt.continuousWithinAt
  have h2 : ContinuousOn (deriv (deriv Binet.logQuot)) (Icc (0:ℝ) 1) :=
    fun u hu ↦ (Binet.logQuot_analytic (by linarith [hu.1])).deriv.deriv.continuousAt.continuousWithinAt
  obtain ⟨C,hC⟩ := isCompact_Icc.bddAbove_image h1.abs
  obtain ⟨D,hD⟩ := isCompact_Icc.bddAbove_image h2.abs
  let M := max 5 (max C D)
  have hM : 0 ≤ M := (by norm_num : (0:ℝ)≤5).trans (le_max_left _ _)
  refine ⟨M,hM,?_⟩
  intro u hu
  by_cases h : u ≤ 1
  · exact ⟨(hC (mem_image_of_mem _ ⟨hu,h⟩)).trans
      ((le_max_left _ _).trans (le_max_right _ _)),
      (hD (mem_image_of_mem _ ⟨hu,h⟩)).trans
      ((le_max_right _ _).trans (le_max_right _ _))⟩
  have hu1 : 1 ≤ u := (lt_of_not_ge h).le
  have hu0 : 0 < u := zero_lt_one.trans_le hu1
  have hInv : 0 ≤ (1+u)⁻¹ := inv_nonneg.mpr (by linarith)
  have hInv1 : (1+u)⁻¹ ≤ 1 := inv_le_one_of_one_le₀ (by linarith)
  have hQ := logQuot_nonnegative_le_one hu
  have he := logQuot_product_identity (by linarith : -1 < u)
  have he' : deriv Binet.logQuot u = ((1+u)⁻¹-Binet.logQuot u)/u := by
    apply (eq_div_iff hu0.ne').mpr
    nlinarith only [he]
  have hb : |deriv Binet.logQuot u| ≤ 1 := by
    rw [he',abs_div,abs_of_pos hu0]
    apply (div_le_iff₀ hu0).mpr
    have hh : |(1+u)⁻¹-Binet.logQuot u| ≤ 1 := abs_le.mpr ⟨by linarith [hQ.1,hQ.2],by linarith [hQ.1,hQ.2]⟩
    linarith
  have he2 := logQuot_second_identity (by linarith : -1 < u)
  have he2' : deriv (deriv Binet.logQuot) u =
      (-((1+u)⁻¹)^2-2*deriv Binet.logQuot u)/u := by
    apply (eq_div_iff hu0.ne').mpr
    nlinarith only [he2]
  have hb2 : |deriv (deriv Binet.logQuot) u| ≤ 3 := by
    rw [he2',abs_div,abs_of_pos hu0]
    apply (div_le_iff₀ hu0).mpr
    have hh := abs_add_le (-((1+u)⁻¹)^2) (-(2*deriv Binet.logQuot u))
    simp only [abs_neg,abs_of_nonneg (sq_nonneg ((1+u)⁻¹)),abs_mul,
      abs_of_nonneg (by norm_num : (0:ℝ)≤2)] at hh
    rw [← sub_eq_add_neg] at hh
    have hInv2 := pow_le_pow_left₀ hInv hInv1 2
    nlinarith only [hh,hInv2,hb,hu1]
  exact ⟨hb.trans ((by norm_num : (1:ℝ)≤5).trans (le_max_left _ _)),
    hb2.trans ((by norm_num : (3:ℝ)≤5).trans (le_max_left _ _))⟩


end
end Asymptotics.GammaRatioSeam
