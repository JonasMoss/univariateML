module

public import UnivariateML.Family.AE4Bhatt
public import UnivariateML.Family.AE9Bhatt
public import UnivariateML.Family.SkewLSBhatt
public import UnivariateML.Family.LocScaleBhatt
import UnivariateML.Generic.W1Bounds
import Mathlib.Analysis.Real.Pi.Bounds
import Mathlib.Analysis.SpecialFunctions.Trigonometric.Series
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.Analysis.Calculus.ParametricIntervalIntegral
import Mathlib.Analysis.Complex.ExponentialBounds
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic
import Mathlib.MeasureTheory.Integral.IntervalIntegral.IntegrationByParts
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Bhattacharjee normal thresholds and exact crossings

The variance of the symmetric truncated Gaussian bounds its log moment
generating function. A decreasing Stein kernel gives the bound by
one-dimensional integration by parts.
-/

@[expose] public section

open Set Real MeasureTheory Filter
open scoped Topology
open UnivariateML.SkewLSGaussian

namespace UnivariateML.CX2BhattThreshold

noncomputable section

private theorem integral_derivative {F G : ℝ → ℝ → ℝ} {a b z : ℝ}
    (hF : Continuous (Function.uncurry F)) (hG : Continuous (Function.uncurry G))
    (hd : ∀ x t, HasDerivAt (fun y ↦ F y t) (G x t) x) :
    HasDerivAt (fun x ↦ ∫ t in a..b, F x t) (∫ t in a..b, G z t) z := by
  have hEq (x : ℝ × ℝ) : fderiv ℝ (fun y ↦ F y x.2) x.1 =
      ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ) (G x.1 x.2) := (hd _ _).hasFDerivAt.fderiv
  have hc : Continuous (fun x : ℝ × ℝ ↦ fderiv ℝ (fun y ↦ F y x.2) x.1) := by
    simp_rw [hEq]
    have he (r : ℝ) : ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ) r =
        r • (1 : ℝ →L[ℝ] ℝ) := by ext x; simp [mul_comm]
    simp_rw [he]
    exact hG.smul continuous_const
  have h := intervalIntegral.hasFDerivAt_integral_of_continuousOn_fderiv
    (μ := volume) (a := a) (b := b) (x₀ := z) (u := univ) univ_mem
    hF.continuousOn (fun t _ x _ ↦ (hd x t).differentiableAt.differentiableWithinAt)
    hc.continuousOn
  convert h.hasDerivAt using 1
  have hi : IntervalIntegrable
      (fun t ↦ fderiv ℝ (fun y ↦ F y t) z) volume a b :=
    (hc.comp (continuous_const.prodMk continuous_id)).intervalIntegrable a b
  rw [ContinuousLinearMap.intervalIntegral_apply hi]
  apply intervalIntegral.integral_congr
  intro t _
  exact (hd z t).deriv.symm

private def weight (t : ℝ) : ℝ := exp (-t^2/2)

private def momentInt (k : ℝ) : ℝ := ∫ t in 0..k, weight t

private def variance (k : ℝ) : ℝ :=
  (∫ t in 0..k, weight t*t^2) / momentInt k

private def tiltedInt (k z : ℝ) : ℝ := ∫ t in 0..k, weight t * cosh (z*t)

private theorem weight_cont : Continuous weight := by unfold weight; fun_prop

private theorem int_pos {k : ℝ} (hk : 0 < k) : 0 < momentInt k :=
  intervalIntegral.integral_pos hk weight_cont.continuousOn (fun _ _ ↦ (exp_pos _).le)
    ⟨0, ⟨le_rfl,hk.le⟩, exp_pos _⟩

private theorem tilt_pos {k : ℝ} (hk : 0 < k) (z : ℝ) : 0 < tiltedInt k z :=
  intervalIntegral.integral_pos hk (by unfold weight; fun_prop) (fun t _ ↦ mul_nonneg (exp_pos _).le (cosh_pos (z*t)).le)
    ⟨0, ⟨le_rfl,hk.le⟩, mul_pos (exp_pos _) (cosh_pos _)⟩

private theorem stein {k : ℝ} (hk : 0 < k) {g g' : ℝ → ℝ}
    (hg : Continuous g) (hg' : Continuous g') (hd : ∀ t, HasDerivAt g (g' t) t)
    (h0 : g 0 = 0) :
    (∫ t in 0..k, t * weight t * g t) =
      ∫ t in 0..k, (weight t - weight k) * g' t := by
  have hw (t : ℝ) : HasDerivAt (fun x ↦ weight x - weight k) (-(t * weight t)) t := by
    unfold weight
    convert ((((hasDerivAt_id t).pow 2).neg.div_const 2).exp.sub_const (exp (-k^2/2)))
      using 1 <;> simp [id_eq] <;> ring
  have hc : Continuous (fun x ↦ weight x - weight k) := weight_cont.sub continuous_const
  have h := intervalIntegral.integral_deriv_mul_eq_sub_of_hasDerivAt
    hc.continuousOn hg.continuousOn (fun t _ ↦ hw t) (fun t _ ↦ hd t)
    (by apply Continuous.intervalIntegrable; exact (continuous_id.mul weight_cont).neg)
    (hg'.intervalIntegrable 0 k)
  simp only [sub_self, zero_mul, h0, mul_zero, neg_mul] at h
  have hProd : Continuous (fun t ↦ t * weight t * g t) :=
    (continuous_id.mul weight_cont).mul hg
  have hD : Continuous (fun t ↦ (weight t - weight k) * g' t) := hc.mul hg'
  have hneg : Continuous (fun t ↦ -(t * weight t * g t)) := hProd.neg
  rw [intervalIntegral.integral_add (hneg.intervalIntegrable 0 k)
    (hD.intervalIntegrable 0 k), intervalIntegral.integral_neg] at h
  linarith

private theorem variance_bounds {k : ℝ} (hk : 0 < k) :
    0 < variance k ∧ variance k < 1 := by
  have h := stein hk continuous_id continuous_const (fun t ↦ hasDerivAt_id t) rfl
  have hh : (∫ t in 0..k, weight t * t^2) = momentInt k - k * weight k := by
    simp only [id_eq, mul_one, intervalIntegral.integral_sub
      (weight_cont.intervalIntegrable 0 k) intervalIntegrable_const,
      intervalIntegral.integral_const, sub_zero, smul_eq_mul] at h
    change (∫ t in 0..k, t * weight t * t) = momentInt k - k * weight k at h
    rw [← h]
    apply intervalIntegral.integral_congr
    intro t _
    ring
  refine ⟨div_pos ?_ (int_pos hk), (div_lt_iff₀ (int_pos hk)).mpr ?_⟩
  · apply intervalIntegral.integral_pos hk (by exact (weight_cont.mul (continuous_id.pow 2)).continuousOn)
      (fun t _ ↦ mul_nonneg (exp_pos _).le (sq_nonneg t))
    exact ⟨k, ⟨hk.le, le_rfl⟩, mul_pos (exp_pos _) (sq_pos_of_pos hk)⟩
  · rw [hh, one_mul]
    exact sub_lt_self _ (mul_pos hk (exp_pos _))

/-- The covariance bound follows from opposite monotonicities on the
positive half of the truncation interval. -/
private theorem stein_cosh_bound {k z : ℝ} (hk : 0 < k) (hz : 0 ≤ z) :
    (∫ t in 0..k, (weight t - weight k) * cosh (z*t)) ≤ variance k * tiltedInt k z := by
  let v := variance k
  let τ (t : ℝ) := 1 - weight k / weight t
  have hτ : Continuous τ := continuous_const.sub
    (continuous_const.div weight_cont (fun t ↦ (exp_pos (-t^2/2)).ne'))
  have hanti : AntitoneOn τ (Icc 0 k) := by
    intro x hx y hy hxy
    have hsq : x^2 ≤ y^2 := pow_le_pow_left₀ hx.1 hxy 2
    have hle : weight y ≤ weight x := exp_le_exp.mpr (by linarith)
    exact sub_le_sub_left (div_le_div_of_nonneg_left (exp_pos _).le (exp_pos _) hle) 1
  have hτ0 : τ 0 = 1 - weight k := by simp [τ, weight]
  have hτk : τ k = 0 := by simp [τ, (show weight k ≠ 0 from (exp_pos _).ne')]
  have hmul (t : ℝ) : τ t * weight t = weight t - weight k := by
    unfold τ
    field_simp [(show weight t ≠ 0 from (exp_pos _).ne')]
  have hmean : (∫ t in 0..k, (weight t - weight k)) = v * momentInt k := by
    have h := stein hk continuous_id continuous_const (fun t ↦ hasDerivAt_id t) rfl
    simp only [id_eq,mul_one] at h
    rw [← h]
    unfold v variance
    rw [div_mul_cancel₀ _ (int_pos hk).ne']
    apply intervalIntegral.integral_congr
    intro t _
    ring
  have hv : v ∈ Icc (τ k) (τ 0) := by
    refine ⟨hτk ▸ (variance_bounds hk).1.le, ?_⟩
    apply (mul_le_mul_iff_left₀ (int_pos hk)).mp
    rw [← hmean, momentInt, ← intervalIntegral.integral_const_mul]
    apply intervalIntegral.integral_mono_on hk.le
      ((weight_cont.sub continuous_const).intervalIntegrable _ _)
      ((weight_cont.const_mul _).intervalIntegrable _ _)
    intro t ht
    change weight t - weight k ≤ τ 0 * weight t
    rw [← hmul]
    exact mul_le_mul_of_nonneg_right (hanti ⟨le_rfl,hk.le⟩ ht ht.1) (exp_pos _).le
  obtain ⟨c, hc, hcv⟩ := intermediate_value_Icc' hk.le hτ.continuousOn hv
  let q (t : ℝ) := cosh (z*t)
  have hq : Continuous q := by unfold q; fun_prop
  have hqmono : MonotoneOn q (Icc 0 k) := by
    intro x hx y hy hxy
    exact cosh_strictMonoOn.monotoneOn (mul_nonneg hz hx.1) (mul_nonneg hz hy.1)
      (mul_le_mul_of_nonneg_left hxy hz)
  let A (t : ℝ) := weight t - weight k - v * weight t
  have hwk : Continuous (fun t : ℝ ↦ weight t - weight k) := weight_cont.sub continuous_const
  have hvw : Continuous (fun t ↦ v * weight t) := weight_cont.const_mul _
  have hA : Continuous A := hwk.sub hvw
  have hzA : (∫ t in 0..k, A t) = 0 := by
    unfold A
    rw [intervalIntegral.integral_sub (hwk.intervalIntegrable 0 k)
      (hvw.intervalIntegrable 0 k), intervalIntegral.integral_const_mul, hmean, ← momentInt, sub_self]
  have hp (t : ℝ) (ht : t ∈ Icc 0 k) : A t * (q t - q c) ≤ 0 := by
    have he : A t = (τ t - τ c) * weight t := by
      rw [sub_mul, hmul, hcv]
    rw [he, mul_assoc, mul_comm (weight t), ← mul_assoc]
    apply mul_nonpos_of_nonpos_of_nonneg _ (exp_pos _).le
    rcases le_total t c with ht' | ht'
    · exact mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr (hanti ht hc ht'))
        (sub_nonpos.mpr (hqmono ht hc ht'))
    · exact mul_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr (hanti hc ht ht'))
        (sub_nonneg.mpr (hqmono hc ht ht'))
  have hI : (∫ t in 0..k, A t * (q t - q c)) ≤ 0 := by
    have h := intervalIntegral.integral_mono_on (μ := volume) hk.le
      ((hA.mul (hq.sub continuous_const)).intervalIntegrable 0 k)
      (intervalIntegrable_const (c := (0:ℝ))) hp
    simpa using h
  have heq (t : ℝ) : A t * (q t - q c) =
      ((weight t - weight k) * q t - v * (weight t * q t)) - A t * q c := by
    unfold A
    ring
  have hh : Continuous (fun t ↦ (weight t - weight k) * q t) := hwk.mul hq
  have hh' : Continuous (fun t ↦ v * (weight t * q t)) := (weight_cont.mul hq).const_mul _
  have hAc : Continuous (fun t ↦ A t * q c) := hA.mul_const _
  simp_rw [heq] at hI
  have he' : Continuous (fun t ↦ (weight t - weight k) * q t - v * (weight t * q t)) :=
    hh.sub hh'
  rw [intervalIntegral.integral_sub (he'.intervalIntegrable 0 k)
    (hAc.intervalIntegrable 0 k), intervalIntegral.integral_mul_const, hzA, zero_mul, sub_zero,
    intervalIntegral.integral_sub (hh.intervalIntegrable 0 k) (hh'.intervalIntegrable 0 k),
    intervalIntegral.integral_const_mul, sub_nonpos] at hI
  exact hI

private theorem mgf_bound {k : ℝ} (hk : 0 < k) (z : ℝ) :
    log (tiltedInt k z) - log (momentInt k) ≤ variance k * z^2 / 2 := by
  let F (x : ℝ) := log (tiltedInt k x) - variance k * x^2 / 2
  have hd (x : ℝ) : HasDerivAt (tiltedInt k)
      (∫ t in 0..k, weight t * (t * sinh (x*t))) x := by
    unfold tiltedInt
    apply integral_derivative (F := fun y t ↦ weight t * cosh (y*t))
      (G := fun y t ↦ weight t * (t * sinh (y*t)))
      (by unfold Function.uncurry weight; fun_prop) (by unfold Function.uncurry weight; fun_prop)
    intro y t
    convert (((hasDerivAt_id y).mul_const t).cosh.const_mul (weight t)) using 1
    · rfl
    · simp [id_eq, mul_comm]
  have hF (x : ℝ) : HasDerivAt F
      ((∫ t in 0..k, weight t * (t * sinh (x*t))) / tiltedInt k x - variance k * x) x := by
    convert ((hd x).log (tilt_pos hk x).ne').sub
      ((((hasDerivAt_id x).pow 2).const_mul (variance k)).div_const 2) using 1
    · funext y
      simp [F,Pi.sub_apply,div_eq_mul_inv]
    · simp [id_eq]
      ring
  have hder (x : ℝ) (hx : 0 ≤ x) : deriv F x ≤ 0 := by
    rw [(hF x).deriv, sub_nonpos, div_le_iff₀ (tilt_pos hk x)]
    have h := stein hk (g := fun t ↦ sinh (x*t)) (g' := fun t ↦ x*cosh (x*t))
      (by fun_prop) (by fun_prop) (fun t ↦ by
        simpa only [id_eq, mul_one, one_mul, mul_comm] using
          ((hasDerivAt_id t).const_mul x).sinh) (by simp)
    calc
      (∫ t in 0..k, weight t * (t * sinh (x*t))) =
          x * ∫ t in 0..k, (weight t - weight k) * cosh (x*t) := by
        calc
          _ = ∫ t in 0..k, t * weight t * sinh (x*t) := by
            apply intervalIntegral.integral_congr
            intro t _
            ring
          _ = ∫ t in 0..k, x * ((weight t - weight k) * cosh (x*t)) := by
            rw [h]
            apply intervalIntegral.integral_congr
            intro t _
            ring
          _ = _ := intervalIntegral.integral_const_mul _ _
      _ ≤ variance k * x * tiltedInt k x := by
        rw [mul_comm (variance k), mul_assoc]
        exact mul_le_mul_of_nonneg_left (stein_cosh_bound hk hx) hx
  have hm : AntitoneOn F (Ici 0) := antitoneOn_of_deriv_nonpos (convex_Ici 0)
    (fun x _ ↦ (hF x).continuousAt.continuousWithinAt)
    (fun x _ ↦ (hF x).differentiableAt.differentiableWithinAt) (by
      intro x hx
      rw [interior_Ici] at hx
      exact hder x (le_of_lt hx))
  have hzero : tiltedInt k 0 = momentInt k := by simp [tiltedInt,momentInt]
  have habs : tiltedInt k |z| = tiltedInt k z := by
    rcases le_total 0 z with hz | hz
    · rw [abs_of_nonneg hz]
    · simp [abs_of_nonpos hz, tiltedInt, neg_mul]
  have hle := hm (show (0:ℝ) ∈ Ici 0 from le_rfl) (abs_nonneg z) (abs_nonneg z)
  unfold F at hle
  rw [habs, sq_abs, hzero] at hle
  linarith

private theorem central_bound {k : ℝ} (hk : 0 < k) :
    log (momentInt k / k) < -variance k / 2 := by
  let c := variance k / 2
  have ht (t : ℝ) : exp c * (weight t * (1 + (t^2/2-c))) ≤ 1 := by
    have hh := mul_le_mul_of_nonneg_left (Real.add_one_le_exp (t^2/2-c))
      (mul_pos (exp_pos c) (exp_pos (-t^2/2))).le
    have he : exp c * weight t * exp (t^2/2-c) = 1 := by
      unfold weight
      rw [← exp_add, ← exp_add, show c + -(t^2)/2 + (t^2/2-c) = 0 by ring, exp_zero]
    change exp c * weight t * (t^2/2-c+1) ≤ exp c * weight t * exp (t^2/2-c) at hh
    rw [he] at hh
    linarith only [hh]
  have hstrict : exp c * (weight 0 * (1 + ((0:ℝ)^2/2-c))) < 1 := by
    have hc : 0 < c := div_pos (variance_bounds hk).1 (by norm_num)
    have h := Real.add_one_lt_exp (by linarith : -c ≠ 0)
    simp only [weight, zero_pow (by decide : 2 ≠ 0), neg_zero, zero_div, exp_zero,
      one_mul, zero_sub]
    calc
      exp c * (1 + -c) < exp c * exp (-c) :=
        mul_lt_mul_of_pos_left (by linarith) (exp_pos c)
      _ = 1 := by rw [← exp_add, add_neg_cancel, exp_zero]
  have hcont : Continuous (fun t : ℝ ↦ exp c * (weight t * (1 + (t^2/2-c)))) := by
    unfold weight
    fun_prop
  have hi := intervalIntegral.integral_lt_integral_of_continuousOn_of_le_of_exists_lt hk
    hcont.continuousOn (continuous_const (y := (1 : ℝ))).continuousOn (fun t _ ↦ ht t)
    ⟨0,⟨le_rfl,hk.le⟩, hstrict⟩
  have he (t : ℝ) : weight t * (1 + (t^2/2-c)) =
      weight t + (weight t*t^2)/2 - c * weight t := by ring
  simp_rw [intervalIntegral.integral_const_mul, he] at hi
  have hJ : (∫ t in 0..k, weight t * t^2) = variance k * momentInt k := by
    rw [variance, div_mul_cancel₀ _ (int_pos hk).ne']
  have hw2 : Continuous (fun t : ℝ ↦ weight t * t^2) :=
    weight_cont.mul (continuous_id.pow 2)
  have hplus : Continuous (fun t ↦ weight t + weight t*t^2/2) :=
    weight_cont.add (hw2.div_const _)
  have hminus : Continuous (fun t ↦ c * weight t) := weight_cont.const_mul _
  rw [intervalIntegral.integral_sub
    (hplus.intervalIntegrable 0 k) (hminus.intervalIntegrable 0 k),
    intervalIntegral.integral_add (weight_cont.intervalIntegrable _ _)
      ((hw2.div_const _).intervalIntegrable _ _),
    intervalIntegral.integral_div, intervalIntegral.integral_const_mul, ← momentInt, hJ,
    intervalIntegral.integral_const, sub_zero, smul_eq_mul, mul_one] at hi
  have hie : exp c * momentInt k < k := by
    convert hi using 1
    unfold c
    ring
  have hlt : momentInt k / k < exp (-c) := by
    apply (div_lt_iff₀ hk).mpr
    apply (mul_lt_mul_iff_right₀ (exp_pos c)).mp
    convert hie using 1
    rw [← mul_assoc, ← exp_add, add_neg_cancel, exp_zero, one_mul]
  have h := log_lt_log (div_pos (int_pos hk) hk) hlt
  rw [log_exp] at h
  unfold c at h
  linarith only [h]

private def ratio (z k : ℝ) : ℝ :=
  ∫ t in (0:ℝ)..1, weight (k*t) * cosh (z*(k*t))

private theorem ratio_pos (z k : ℝ) : 0 < ratio z k :=
  intervalIntegral.integral_pos zero_lt_one (by unfold weight; fun_prop)
    (fun t _ ↦ mul_nonneg (exp_pos _).le (cosh_pos (z*(k*t))).le) ⟨0, ⟨le_rfl,zero_le_one⟩, mul_pos (exp_pos _) (cosh_pos _)⟩

private theorem ratio_zero (z : ℝ) : ratio z 0 = 1 := by simp [ratio, weight]

private theorem ratio_bound {k : ℝ} (hk : 0 < k) (z : ℝ) :
    log (ratio z k) < variance k * (z^2-1) / 2 := by
  have h := intervalIntegral.smul_integral_comp_mul_left
    (fun t ↦ weight t * cosh (z*t)) (a := (0:ℝ)) (b := 1) k
  have he : ratio z k = tiltedInt k z / k := by
    apply (eq_div_iff hk.ne').mpr
    unfold ratio tiltedInt
    simpa only [zero_mul,one_mul,smul_eq_mul, mul_comm k] using h
  rw [he, log_div (tilt_pos hk z).ne' hk.ne']
  have hc := central_bound hk
  rw [log_div (int_pos hk).ne' hk.ne'] at hc
  linarith only [hc, mgf_bound hk z]

private def slopeKernel (z k t : ℝ) : ℝ :=
  weight (k*t) * (z*t*sinh (z*(k*t)) - k*t^2*cosh (z*(k*t)))

private theorem ratio_deriv (z k : ℝ) :
    HasDerivAt (ratio z) (∫ t in (0:ℝ)..1, slopeKernel z k t) k := by
  apply integral_derivative (by unfold Function.uncurry weight; fun_prop)
    (by unfold Function.uncurry slopeKernel weight; fun_prop)
  intro x t
  unfold slopeKernel weight
  have ht := (hasDerivAt_id x).mul_const t
  convert (((ht.pow 2).neg.div_const 2).exp.mul ((ht.const_mul z).cosh)) using 1
  · funext y
    simp only [Pi.mul_apply, Pi.neg_apply, Pi.pow_apply, id_eq, div_eq_mul_inv]
  · simp only [Pi.mul_apply, Pi.neg_apply, Pi.pow_apply, id_eq, one_mul]
    ring

private theorem ratio_deriv_deriv_at_zero (z : ℝ) :
    HasDerivAt (fun k ↦ ∫ t in (0:ℝ)..1, slopeKernel z k t) ((z^2-1)/3) 0 := by
  let W (x t : ℝ) := z*t*sinh (z*(x*t)) - x*t^2*cosh (z*(x*t))
  let V (x t : ℝ) := (z*t)^2*cosh (z*(x*t)) -
    t^2*cosh (z*(x*t)) - x*t^2*(z*t)*sinh (z*(x*t))
  let G (x t : ℝ) := weight (x*t) * (V x t - x*t^2*W x t)
  have h : HasDerivAt (fun k ↦ ∫ t in (0:ℝ)..1, slopeKernel z k t)
      (∫ t in (0:ℝ)..1, G 0 t) 0 := by
    apply integral_derivative (by unfold Function.uncurry slopeKernel weight; fun_prop)
      (by unfold Function.uncurry G V W weight; fun_prop)
    intro x t
    unfold slopeKernel G V W weight
    have hx := hasDerivAt_id x
    have ht := hx.mul_const t
    have hz := ht.const_mul z
    convert (((ht.pow 2).neg.div_const 2).exp.mul
      ((hz.sinh.const_mul (z*t)).sub ((hx.mul_const (t^2)).mul hz.cosh))) using 1
    · funext y
      simp only [Pi.mul_apply, Pi.sub_apply, Pi.neg_apply, Pi.pow_apply, id_eq, div_eq_mul_inv]
    · simp only [Pi.mul_apply, Pi.sub_apply, Pi.neg_apply, Pi.pow_apply, id_eq, one_mul]
      ring
  convert h using 1
  symm
  calc
    _ = (z^2-1) * (∫ t in (0:ℝ)..1, t^2) := by
      rw [← intervalIntegral.integral_const_mul]
      apply intervalIntegral.integral_congr
      intro t _
      simp [G,V,W,weight]
      ring
    _ = _ := by rw [integral_pow]; norm_num; ring

private theorem improves {n : ℕ} (z : Fin n → ℝ)
    (hz : (n : ℝ) < ∑ i, (z i)^2) :
    ∃ k > 0, 0 < ∑ i, log (ratio (z i) k) := by
  let R (k : ℝ) := ∑ i, log (ratio (z i) k)
  let R' (k : ℝ) := ∑ i, (∫ t in (0:ℝ)..1, slopeKernel (z i) k t) / ratio (z i) k
  have hD (k : ℝ) : HasDerivAt R (R' k) k :=
    HasDerivAt.fun_sum fun i _ ↦ (ratio_deriv (z i) k).log (ratio_pos _ _).ne'
  have h0 (u : ℝ) : (∫ t in (0:ℝ)..1, slopeKernel u 0 t) = 0 := by simp [slopeKernel]
  have hr' : R' 0 = 0 := by simp [R', h0]
  have hDD : HasDerivAt R' (∑ i, ((z i)^2-1)/3) 0 := by
    apply HasDerivAt.fun_sum
    intro i _
    have h := (ratio_deriv_deriv_at_zero (z i)).div (ratio_deriv (z i) 0) (ratio_pos _ _).ne'
    convert h using 1
    simp only [h0, ratio_zero, mul_one, zero_mul, sub_zero, one_pow, div_one]
  have hp : 0 < ∑ i, ((z i)^2-1)/3 := by
    simp only [← Finset.sum_div, Finset.sum_sub_distrib, Finset.sum_const,
      Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, mul_one]
    exact div_pos (sub_pos.mpr hz) (by norm_num)
  have he := hDD.tendsto_slope_zero_right.eventually (eventually_gt_nhds hp)
  have he' : ∀ᶠ k in 𝓝[>] (0 : ℝ), 0 < R' k := by
    filter_upwards [he, self_mem_nhdsWithin (a := (0:ℝ)) (s := Ioi 0)] with k hk hk'
    change 0 < k at hk'
    exact (div_pos_iff_of_pos_right hk').mp
      (by simpa [hr', smul_eq_mul, div_eq_mul_inv, mul_comm] using hk)
  obtain ⟨b,hb,hh⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp he'
  have hM : StrictMonoOn R (Icc 0 b) := strictMonoOn_of_deriv_pos (convex_Icc 0 b)
    (fun x _ ↦ (hD x).continuousAt.continuousWithinAt) (by
      intro x hx
      rw [interior_Icc] at hx
      rw [(hD x).deriv]
      exact hh hx)
  obtain ⟨k,hk,hkb⟩ := exists_between hb
  refine ⟨k,hk,?_⟩
  have h := hM ⟨le_rfl,hb.le⟩ ⟨hk.le,hkb.le⟩ hk
  simpa [R, ratio_zero] using h

private def density (a r s : ℝ) : ℝ :=
  if a = 0 then φ (r/s)/s else
    (Φ ((r+a)/s)-Φ ((r-a)/s))/(2*a)

private theorem density_ratio (r : ℝ) {s a : ℝ} (hs : 0 < s) (ha : 0 ≤ a) :
    density a r s = (φ (r/s)/s) * ratio (r/s) (a/s) := by
  rcases ha.eq_or_lt with ha | ha
  · subst a
    simp [density, ratio_zero]
  let k := a/s
  let z := r/s
  let W (t : ℝ) := φ (z+t) + φ (z-t)
  have hk : 0 < k := div_pos ha hs
  have hφ : Continuous φ := continuous_iff_continuousAt.mpr
    (fun t ↦ (phi_hasDerivAt t).continuousAt)
  have hW : Continuous W := by unfold W; fun_prop
  have hd (y : ℝ) : HasDerivAt (fun t ↦ Φ (z+t)-Φ (z-t)) (W y) y := by
    convert ((cdf_hasDerivAt (z+y)).comp y ((hasDerivAt_id y).const_add z)).sub
      ((cdf_hasDerivAt (z-y)).comp y ((hasDerivAt_id y).const_sub z)) using 1
    · rfl
    · unfold W
      simp
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt (fun t _ ↦ hd t)
    (hW.intervalIntegrable 0 k)
  have hscale := intervalIntegral.smul_integral_comp_mul_left W (a := (0:ℝ)) (b := 1) k
  rw [mul_zero,mul_one, h] at hscale
  simp only [add_zero,sub_zero,sub_self,smul_eq_mul] at hscale
  have hin (t : ℝ) : W (k*t) = 2 * φ z * (weight (k*t)*cosh (z*(k*t))) := by
    unfold W weight
    rw [cosh_eq, phi_formula, phi_formula, phi_formula]
    rw [show -((z+k*t)^2/2) = -(z^2/2) + -(k*t)^2/2 + -(z*(k*t)) by ring,
      show -((z-k*t)^2/2) = -(z^2/2) + -(k*t)^2/2 + z*(k*t) by ring]
    simp only [exp_add]
    ring
  simp_rw [hin, intervalIntegral.integral_const_mul] at hscale
  rw [density, if_neg ha.ne', add_div r a s, sub_div r a s]
  change (Φ (z+k)-Φ (z-k))/(2*a) = _
  rw [← hscale]
  change k * (2 * φ z * ratio z k) / (2*a) = _
  unfold k z
  field_simp

private theorem log_height {n : ℕ} (x : Fin n → ℝ) (m : ℝ) {s a : ℝ}
    (hs : 0 < s) (ha : 0 ≤ a) :
    log (SkewLSBhatt.likelihood x a m s) =
      (∑ i, log (φ ((x i-m)/s)/s)) + ∑ i, log (ratio ((x i-m)/s) (a/s)) := by
  change log (∏ i, density a (x i-m) s) = _
  simp_rw [density_ratio _ hs ha]
  rw [Real.log_prod (fun _ _ ↦ (mul_pos (div_pos (phi_pos _) hs) (ratio_pos _ _)).ne')]
  simp_rw [Real.log_mul (div_pos (phi_pos _) hs).ne' (ratio_pos _ _).ne']
  rw [Finset.sum_add_distrib]

private theorem likelihood_pos {n : ℕ} (x : Fin n → ℝ) (m : ℝ) {s a : ℝ}
    (hs : 0 < s) (ha : 0 ≤ a) : 0 < SkewLSBhatt.likelihood x a m s := by
  change 0 < ∏ i, density a (x i-m) s
  simp_rw [density_ratio _ hs ha]
  exact Finset.prod_pos fun _ _ ↦ mul_pos (div_pos (phi_pos _) hs) (ratio_pos _ _)

private theorem normal_height {n : ℕ} (x : Fin n → ℝ) (m : ℝ) {s : ℝ} (hs : 0 < s) :
    log (SkewLSBhatt.likelihood x 0 m s) =
      (n : ℝ) * log ((1/sqrt (2*π))/s) - (∑ i, ((x i-m)/s)^2)/2 := by
  rw [log_height x m hs le_rfl]
  simp only [zero_div, ratio_zero, log_one, Finset.sum_const_zero, add_zero]
  have hc : 0 < (1/sqrt (2*π))/s := by positivity
  have he (i : Fin n) : log (φ ((x i-m)/s)/s) =
      log ((1/sqrt (2*π))/s) - ((x i-m)/s)^2/2 := by
    rw [phi_formula, mul_div_right_comm, Real.log_mul hc.ne' (exp_pos _).ne', log_exp]
    ring
  simp_rw [he]
  simp [Finset.sum_sub_distrib, ← Finset.sum_div]

private theorem height_bound {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (m : ℝ) {s a : ℝ}
    (hs : 0 < s) (ha : 0 < a) :
    log (SkewLSBhatt.likelihood x a m s) <
      log (SkewLSBhatt.likelihood x 0 m s) +
      variance (a/s) * ((∑ i, ((x i-m)/s)^2) - n) / 2 := by
  rw [log_height x m hs ha.le, log_height x m hs le_rfl]
  simp only [zero_div, ratio_zero, log_one, Finset.sum_const_zero, add_zero, add_lt_add_iff_left]
  have hb := Finset.sum_lt_sum_of_nonempty (s := Finset.univ)
    (show (Finset.univ : Finset (Fin n)).Nonempty from ⟨⟨0,hn⟩, Finset.mem_univ _⟩)
    (fun i _ ↦ ratio_bound (div_pos ha hs) ((x i-m)/s))
  simpa only [← Finset.sum_div, ← Finset.mul_sum, Finset.sum_sub_distrib, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, mul_one] using hb

private theorem scaled_sse_le {n : ℕ} (x : Fin n → ℝ) (m : ℝ) {s : ℝ} (hs : 0 < s) :
    (∑ i, ((x i-m)/s)^2) ≤ n ↔ (∑ i, (x i-m)^2) ≤ n * s^2 := by
  simp only [div_pow, ← Finset.sum_div, div_le_iff₀ (sq_pos_of_pos hs)]

/-- At fixed center and positive Gaussian scale, width zero maximizes the
likelihood exactly at or below the second-moment threshold. It is then the
sole maximizing width. -/
theorem held_mu_sigma_normal_iff {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (m : ℝ)
    {s : ℝ} (hs : 0 < s) :
    (IsMaxOn (fun a ↦ SkewLSBhatt.likelihood x a m s) (Ici 0) 0 ↔
      (∑ i, (x i-m)^2) ≤ n*s^2) ∧
    ((∑ i, (x i-m)^2) ≤ n*s^2 →
      {a ∈ Ici 0 | IsMaxOn (fun a ↦ SkewLSBhatt.likelihood x a m s) (Ici 0) a} = {0}) := by
  let L (a : ℝ) := SkewLSBhatt.likelihood x a m s
  have hstrict (h : (∑ i, (x i-m)^2) ≤ n*s^2) (a : ℝ) (ha : 0 < a) : L a < L 0 := by
    apply (log_lt_log_iff (likelihood_pos x m hs ha.le) (likelihood_pos x m hs le_rfl)).mp
    have hle := (scaled_sse_le x m hs).mpr h
    have hv := (variance_bounds (div_pos ha hs)).1.le
    exact (height_bound hn x m hs ha).trans_le
      (by linarith [mul_nonpos_of_nonneg_of_nonpos hv (sub_nonpos.mpr hle)])
  have hmax (h : (∑ i, (x i-m)^2) ≤ n*s^2) : IsMaxOn L (Ici 0) 0 := by
    intro a ha
    rcases (show 0 ≤ a from ha).eq_or_lt with he | hp
    · subst a; exact le_rfl
    · exact (hstrict h a hp).le
  refine ⟨⟨?_,hmax⟩, ?_⟩
  · intro h
    by_contra! hbad
    have he : (n : ℝ) < ∑ i, ((x i-m)/s)^2 := by
      by_contra! hle
      exact hbad.not_ge ((scaled_sse_le x m hs).mp hle)
    obtain ⟨k,hk,hg⟩ := improves (fun i ↦ (x i-m)/s) he
    have ha : 0 < k*s := mul_pos hk hs
    have hbetter : log (L 0) < log (L (k*s)) := by
      unfold L
      rw [log_height x m hs le_rfl, log_height x m hs ha.le, mul_div_cancel_right₀ _ hs.ne']
      simpa [ratio_zero] using hg
    exact hbetter.not_ge (Real.log_le_log (likelihood_pos x m hs ha.le) (h ha.le))
  · intro h
    ext a
    constructor
    · rintro ⟨ha,hm⟩
      rcases (show 0 ≤ a from ha).eq_or_lt with he | hp
      · exact mem_singleton_iff.mpr he.symm
      · exact ((hstrict h a hp).not_ge (hm (show (0:ℝ) ∈ Ici 0 from le_rfl))).elim
    · rintro (rfl : a = 0)
      exact ⟨le_rfl,hmax h⟩

private theorem scaled_sse_split {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (m : ℝ)
    {s : ℝ} (hs : 0 < s) :
    let b := (∑ i, x i) / n
    (∑ i, ((x i-m)/s)^2) = (∑ i, ((x i-b)/s)^2) + n*((m-b)/s)^2 := by
  intro b
  have hn' : (n : ℝ) ≠ 0 := Nat.cast_ne_zero.mpr (Nat.ne_of_gt hn)
  have hsum : (∑ i, (x i - b)) = 0 := by
    rw [Finset.sum_sub_distrib]
    simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
    unfold b
    field_simp
    ring
  have he (i : Fin n) : ((x i-m)/s)^2 =
      ((x i-b)/s)^2 - (2*((m-b)/s^2))*(x i-b) + ((m-b)/s)^2 := by
    field_simp
    ring
  simp_rw [he]
  rw [Finset.sum_add_distrib, Finset.sum_sub_distrib, ← Finset.mul_sum, hsum,
    mul_zero, sub_zero]
  simp

/-- With location free and Gaussian scale fixed, the normal at the sample
mean is the sole global fit exactly at or below the centered threshold.
Above it no zero-width fit can maximize. -/
theorem held_sigma_normal_iff {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    {s : ℝ} (hs : 0 < s) :
    let b := (∑ i, x i) / n
    let S := Ici (0 : ℝ) ×ˢ (univ : Set ℝ)
    let L := fun p : ℝ × ℝ ↦ SkewLSBhatt.likelihood x p.1 p.2 s
    ((∃ m, IsMaxOn L S (0,m)) ↔ (∑ i, (x i-b)^2) ≤ n*s^2) ∧
    ((∑ i, (x i-b)^2) ≤ n*s^2 → {p ∈ S | IsMaxOn L S p} = {(0,b)}) := by
  intro b S L
  have hsl (m : ℝ) :
      log (L (0,m)) = log (L (0,b)) - n*((m-b)/s)^2/2 := by
    dsimp [L]
    rw [normal_height x m hs, normal_height x b hs, scaled_sse_split hn x m hs]
    ring
  have hnorm (m : ℝ) (hm : m ≠ b) : L (0,m) < L (0,b) := by
    apply (log_lt_log_iff (likelihood_pos x m hs le_rfl)
      (likelihood_pos x b hs le_rfl)).mp
    rw [hsl]
    apply sub_lt_self
    exact div_pos (mul_pos (Nat.cast_pos.mpr hn)
      (sq_pos_of_ne_zero (div_ne_zero (sub_ne_zero.mpr hm) hs.ne'))) (by norm_num)
  have hmem : (0,b) ∈ S := ⟨le_rfl, mem_univ _⟩
  have hstrict (h : (∑ i, (x i-b)^2) ≤ n*s^2) {a m : ℝ} (ha : 0 < a) :
      L (a,m) < L (0,b) := by
    apply (log_lt_log_iff (likelihood_pos x m hs ha.le)
      (likelihood_pos x b hs le_rfl)).mp
    have h0 := height_bound hn x m hs ha
    change log (L (a,m)) < log (L (0,b))
    change log (L (a,m)) < log (L (0,m)) +
      variance (a/s) * ((∑ i, ((x i-m)/s)^2) - n) / 2 at h0
    rw [hsl, scaled_sse_split hn x m hs] at h0
    have hle := (scaled_sse_le x b hs).mpr h
    have hv := variance_bounds (div_pos ha hs)
    have hD := mul_nonpos_of_nonneg_of_nonpos hv.1.le (sub_nonpos.mpr hle)
    have hE := mul_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr hv.2.le)
      (mul_nonneg (Nat.cast_nonneg n) (sq_nonneg ((m-b)/s)))
    linarith only [h0,hD,hE]
  have hmax (h : (∑ i, (x i-b)^2) ≤ n*s^2) : IsMaxOn L S (0,b) := by
    rintro ⟨a,m⟩ ha
    rcases (show 0 ≤ a from ha.1).eq_or_lt with he | hp
    · subst a
      rcases eq_or_ne m b with rfl | hm
      · exact le_rfl
      · exact (hnorm m hm).le
    · exact (hstrict h hp).le
  refine ⟨⟨?_, fun h ↦ ⟨b,hmax h⟩⟩, ?_⟩
  · rintro ⟨m,hm⟩
    have he : m = b := by
      by_contra hne
      exact (hnorm m hne).not_ge (hm hmem)
    subst m
    apply (held_mu_sigma_normal_iff hn x b hs).1.mp
    intro a ha
    exact hm (show (a,b) ∈ S from ⟨ha, mem_univ _⟩)
  · intro h
    ext p
    rcases p with ⟨a,m⟩
    constructor
    · rintro ⟨ha,hm⟩
      rcases (show 0 ≤ a from ha.1).eq_or_lt with he | hp
      · subst a
        rcases eq_or_ne m b with rfl | hne
        · exact mem_singleton _
        · exact ((hnorm m hne).not_ge (hm hmem)).elim
      · exact ((hstrict h hp).not_ge (hm hmem)).elim
    · intro he
      have H : (a,m) = (0,b) := mem_singleton_iff.mp he
      rw [H]
      exact ⟨hmem,hmax h⟩

/-! ## The fixed-scale two-width crossing -/

private def gain (d a : ℝ) : ℝ :=
  (9999/10000) * log (ratio 0 a) + (1/10000) * log (ratio d a)

private theorem exp_neg_quadratic {x : ℝ} (hx : 0 ≤ x) :
    exp (-x) ≤ 1 - x + x^2/2 := by
  let f (t : ℝ) := 1 - t + t^2/2 - exp (-t)
  have h (t : ℝ) : HasDerivAt f (-1 + t + exp (-t)) t := by
    have ht := hasDerivAt_id t
    convert (((ht.const_sub 1).add ((ht.pow 2).div_const 2)).sub ht.neg.exp) using 1
    · rfl
    · simp only [id_eq, Pi.neg_apply]
      norm_num
      <;> ring
  have hm := monotoneOn_of_deriv_nonneg (convex_Ici 0)
    (fun t _ ↦ (h t).continuousAt.continuousWithinAt)
    (fun t _ ↦ (h t).differentiableAt.differentiableWithinAt)
    (by intro t _; rw [(h t).deriv]; linarith [add_one_le_exp (-t)])
  have hh := hm (show (0:ℝ) ∈ Ici 0 from le_rfl) hx hx
  dsimp [f] at hh
  rw [show (0:ℝ)^2 = 0 by norm_num, neg_zero, exp_zero] at hh
  linarith

private theorem central_quadratic_upper (a : ℝ) :
    log (ratio 0 a) ≤ -a^2/6+a^4/40 := by
  let P (t : ℝ) := 1 - a^2/2*t^2 + a^4/8*t^4
  have hPc : Continuous P := by unfold P; fun_prop
  have h : ratio 0 a ≤ ∫ t in (0:ℝ)..1, P t := by
    unfold ratio
    simp only [zero_mul, cosh_zero, mul_one]
    apply intervalIntegral.integral_mono_on zero_le_one
      ((weight_cont.comp (continuous_id.const_mul _)).intervalIntegrable _ _)
      (hPc.intervalIntegrable _ _)
    intro t _
    change exp (-(a*t)^2/2) ≤ 1-a^2/2*t^2+a^4/8*t^4
    convert exp_neg_quadratic (show 0 ≤ (a*t)^2/2 by positivity) using 1 <;> ring
  have hP : (∫ t in (0:ℝ)..1, P t) = 1-a^2/6+a^4/40 := by
    unfold P
    rw [intervalIntegral.integral_add, intervalIntegral.integral_sub,
      intervalIntegral.integral_const, intervalIntegral.integral_const_mul,
      intervalIntegral.integral_const_mul, integral_pow, integral_pow]
    · norm_num; ring
    all_goals apply Continuous.intervalIntegrable; fun_prop
  rw [hP] at h
  linarith only [h, log_le_sub_one_of_pos (ratio_pos 0 a)]

private theorem central_upper {a : ℝ} (ha : a ∈ Icc 0 1) :
    log (ratio 0 a) ≤ -a^2/8 := by
  have hs : a^2 ≤ 1 := by simpa using pow_le_pow_left₀ ha.1 ha.2 2
  have hf : a^4 ≤ a^2 := by nlinarith [mul_nonneg (sq_nonneg a) (sub_nonneg.mpr hs)]
  nlinarith only [central_quadratic_upper a,hf,sq_nonneg a]

private theorem central_lower (a : ℝ) :
    -a^2/6 ≤ log (ratio 0 a) := by
  apply (le_log_iff_exp_le (ratio_pos 0 a)).mpr
  let c := -a^2/6
  let g (t : ℝ) := exp c * (1 + (-(a*t)^2/2 - c))
  have hg : Continuous g := by unfold g; fun_prop
  have h : (∫ t in (0:ℝ)..1, g t) ≤ ratio 0 a := by
    unfold ratio
    simp only [zero_mul, cosh_zero, mul_one]
    apply intervalIntegral.integral_mono_on zero_le_one (hg.intervalIntegrable _ _)
      ((weight_cont.comp (continuous_id.const_mul _)).intervalIntegrable _ _)
    intro t _
    change exp c * (1 + (-(a*t)^2/2-c)) ≤ exp (-(a*t)^2/2)
    rw [show exp (-(a*t)^2/2) = exp c * exp (-(a*t)^2/2-c) by rw [← exp_add]; ring_nf]
    apply mul_le_mul_of_nonneg_left _ (exp_pos _).le
    simpa only [add_comm] using add_one_le_exp (-(a*t)^2/2-c)
  have he (t : ℝ) : 1 + (-(a*t)^2/2-c) = (1-c) - (a^2/2)*t^2 := by ring
  unfold g at h
  simp_rw [he] at h
  rw [intervalIntegral.integral_const_mul, intervalIntegral.integral_sub
    intervalIntegrable_const (by apply Continuous.intervalIntegrable; fun_prop),
    intervalIntegral.integral_const, intervalIntegral.integral_const_mul, integral_pow] at h
  change exp c ≤ _
  convert h using 1
  unfold c
  norm_num
  ring

private theorem tail_upper {d a : ℝ} (hd : 0 ≤ d) (ha : 0 ≤ a) :
    log (ratio d a) ≤ d*a := by
  apply (log_le_iff_le_exp (ratio_pos d a)).mpr
  unfold ratio
  have he : (∫ _ in (0:ℝ)..1, exp (d*a)) = exp (d*a) := by simp
  rw [← he]
  apply intervalIntegral.integral_mono_on zero_le_one
    (by apply Continuous.intervalIntegrable; unfold weight; fun_prop) intervalIntegrable_const
  intro t ht
  have ht' : 0 ≤ d*(a*t) := mul_nonneg hd (mul_nonneg ha ht.1)
  have hp : d*(a*t) ≤ d*a := by nlinarith [mul_nonneg (mul_nonneg hd ha) (sub_nonneg.mpr ht.2)]
  have hc : cosh (d*(a*t)) ≤ exp (d*a) := by
    rw [cosh_eq]
    have h₁ : exp (d*(a*t)) ≤ exp (d*a) := exp_le_exp.mpr hp
    have h₂ : exp (-(d*(a*t))) ≤ exp (d*a) := exp_le_exp.mpr (by linarith)
    linarith
  exact (mul_le_of_le_one_left (cosh_pos _).le (exp_le_one_iff.mpr (div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (sq_nonneg _)) (by norm_num)))).trans hc

private theorem one_tenth_height {d : ℝ} (hd : 332 ≤ d) :
    1/1000 < gain d (1/10) := by
  let f (t : ℝ) := weight ((1/10)*t) * cosh (d*((1/10)*t))
  have hf : Continuous f := by unfold f weight; fun_prop
  have hpos (t : ℝ) : 0 ≤ f t := mul_nonneg (exp_pos _).le (cosh_pos _).le
  have h : exp (32863/1000) / 200 ≤ ratio d (1/10) := by
    calc
      _ = (∫ _ in (99/100 : ℝ)..1, exp (32863/1000)/2) := by
        rw [intervalIntegral.integral_const, smul_eq_mul]
        ring
      _ ≤ ∫ t in (99/100 : ℝ)..1, f t := by
        apply intervalIntegral.integral_mono_on (by norm_num) intervalIntegrable_const
          (hf.intervalIntegrable _ _)
        intro t ht
        have hsq : ((1/10:ℝ)*t)^2 ≤ 1/100 := by
          have ht0 : 0 ≤ t := by linarith [ht.1]
          have ht1 : t^2 ≤ 1 := by simpa using pow_le_pow_left₀ ht0 ht.2 2
          nlinarith only [ht1]
        have hd' : 0 ≤ d := by linarith
        have hdt : 32868/1000 ≤ d*((1/10)*t) := by
          nlinarith [mul_nonneg hd' (sub_nonneg.mpr ht.1)]
        have hE : exp (32863/1000) ≤ weight ((1/10)*t) * exp (d*((1/10)*t)) := by
          rw [weight, ← exp_add, exp_le_exp]
          linarith
        unfold f
        rw [cosh_eq]
        calc
          _ ≤ (weight ((1/10)*t) * exp (d*((1/10)*t))) / 2 :=
            div_le_div_of_nonneg_right hE (by norm_num)
          _ ≤ _ := by
            rw [← mul_div_assoc]
            apply div_le_div_of_nonneg_right _ (by norm_num)
            exact mul_le_mul_of_nonneg_left (le_add_of_nonneg_right (exp_pos _).le) (exp_pos _).le
      _ ≤ ratio d (1/10) := by
        change _ ≤ ∫ t in (0:ℝ)..1, f t
        have h0 := intervalIntegral.integral_nonneg (μ := volume) (by norm_num : (0:ℝ) ≤ 99/100)
          (fun t _ ↦ hpos t)
        have he := intervalIntegral.integral_add_adjacent_intervals
          (μ := volume) (hf.intervalIntegrable (0:ℝ) (99/100)) (hf.intervalIntegrable (99/100) 1)
        linarith only [h0,he]
  have hlog : log (200:ℝ) < 27/5 := by
    apply (log_lt_iff_lt_exp (by norm_num)).mpr
    have h27 : (27/10:ℝ) < exp 1 := by linarith [exp_one_gt_d9]
    have he := pow_lt_pow_left₀ h27 (by norm_num : (0:ℝ) ≤ 27/10)
      (by decide : (5:ℕ) ≠ 0)
    have h5 : (27/10:ℝ)^5 < exp 5 := by
      simpa only [← exp_nat_mul, Nat.cast_ofNat, mul_one] using he
    have hf : (7/5:ℝ) ≤ exp (2/5) := by linarith [add_one_le_exp (2/5:ℝ)]
    have hh := (mul_lt_mul_of_pos_right h5 (by norm_num : (0:ℝ) < 7/5)).trans_le
      (mul_le_mul_of_nonneg_left hf (exp_pos 5).le)
    rw [← exp_add, show (5:ℝ)+2/5 = 27/5 by norm_num] at hh
    exact (by norm_num : (200:ℝ) ≤ (27/10)^5*(7/5)).trans_lt hh
  have hlow := log_le_log (show 0 < exp (32863/1000)/200 by positivity) h
  rw [log_div (exp_pos _).ne' (by norm_num), log_exp] at hlow
  have hc := central_lower (1/10)
  unfold gain
  linarith only [hc, hlog, hlow]

private theorem small_width_bounds {d : ℝ} (hd : d ∈ Icc 332 333) :
    (∀ a ∈ Icc (0:ℝ) (1/100*3), gain d a ≤ 999/1000000) ∧
    (∀ a ∈ Icc (1/2:ℝ) 1, gain d a < 0) ∧
    (∀ a ∈ Icc (0:ℝ) 1, gain d a < 23/10000) := by
  have hd0 : 0 ≤ d := by linarith [hd.1]
  have hh (a : ℝ) (ha : a ∈ Icc 0 1) :
      gain d a ≤ -(9999/10000)*a^2/8 + (333/10000)*a := by
    have h := tail_upper hd0 ha.1
    have h' := central_upper ha
    have he := mul_le_mul_of_nonneg_right hd.2 ha.1
    unfold gain
    linarith
  refine ⟨?_, ?_, ?_⟩
  · intro a ha
    have hb := hh a ⟨ha.1,by linarith [ha.2]⟩
    nlinarith only [ha.2, hb, sq_nonneg a]
  · intro a ha
    have ha' : 0 ≤ a := by linarith [ha.1]
    have h := hh a ⟨ha',ha.2⟩
    have hq : a/2 ≤ a^2 := by nlinarith [mul_nonneg ha' (sub_nonneg.mpr ha.1)]
    nlinarith only [ha.1,h,hq]
  · intro a ha
    have h := hh a ha
    nlinarith only [h, sq_nonneg (a - (4*333 : ℝ)/9999)]

private def tail (z : ℝ) : ℝ := Φ (-z)

private def millsBound (z : ℝ) : ℝ := sqrt (z^2 + 2) - z

private theorem tail_deriv (z : ℝ) : HasDerivAt tail (-φ z) z := by
  change HasDerivAt (Φ ∘ Neg.neg) (-φ z) z
  simpa [phi_formula] using (cdf_hasDerivAt (-z)).comp z (hasDerivAt_id z).neg

private theorem millsBound_pos (z : ℝ) : 0 < millsBound z := by
  have h := sq_sqrt (show 0 ≤ z^2+2 by positivity)
  have hp := sqrt_nonneg (z^2+2)
  unfold millsBound
  by_contra! hbad
  have h' := mul_nonneg (sub_nonneg.mpr hbad) (show 0 ≤ z+sqrt (z^2+2) by linarith)
  nlinarith

private theorem mills_upper {z : ℝ} (hz : 0 ≤ z) : tail z ≤ millsBound z * φ z := by
  let F (x : ℝ) := millsBound x * φ x - tail x
  have hM (x : ℝ) :
      HasDerivAt millsBound (x / sqrt (x^2+2)-1) x := by
    have ht := hasDerivAt_id x
    have hx : 0 < x^2+2 := by positivity
    convert (((ht.pow 2).add_const 2).sqrt hx.ne').sub ht using 1
    · rfl
    · simp only [Pi.pow_apply,id_eq]
      field_simp
      <;> ring
  have hd (x : ℝ) : HasDerivAt F
      ((x / sqrt (x^2+2)-1 - x*millsBound x + 1)*φ x) x := by
    convert ((hM x).mul (phi_hasDerivAt x)).sub (tail_deriv x) using 1 <;> ring
  have hm : AntitoneOn F (Ici 0) := antitoneOn_of_deriv_nonpos (convex_Ici 0)
    (fun x _ ↦ (hd x).continuousAt.continuousWithinAt)
    (fun x _ ↦ (hd x).differentiableAt.differentiableWithinAt) (by
      intro x hx
      have hx0 : 0 ≤ x := interior_subset hx
      let r := sqrt (x^2+2)
      have hr : 0 < r := sqrt_pos.2 (by positivity)
      have hsq : r^2 = x^2+2 := sq_sqrt (by positivity)
      have hMe : millsBound x = r-x := rfl
      have hM0 := millsBound_pos x
      have he : x * millsBound x + (millsBound x)^2/2 = 1 := by rw [hMe]; nlinarith
      have he' : millsBound x * (r+x) = 2 := by rw [hMe]; nlinarith
      have hle : millsBound x * r ≤ 2 := by
        nlinarith only [he',mul_nonneg hM0.le hx0]
      have hle' : millsBound x/2 ≤ 1/r := by
        apply (le_div_iff₀ hr).mpr
        nlinarith only [hle]
      rw [(hd x).deriv]
      apply mul_nonpos_of_nonpos_of_nonneg _ (phi_pos _).le
      have hh := mul_le_mul_of_nonneg_right hle' hM0.le
      have he'' : x/r - 1 = -(millsBound x)/r := by rw [hMe]; field_simp; ring
      change x/r - 1 - x*millsBound x + 1 ≤ 0
      rw [he'']
      simp only [div_eq_mul_inv,neg_mul,one_mul] at hh ⊢
      nlinarith only [he,hh])
  have ht : Tendsto (fun x ↦ - tail x) atTop (𝓝 0) := by
    change Tendsto (fun x ↦ -(Φ ∘ Neg.neg) x) atTop (𝓝 0)
    simpa only [neg_zero] using (cdf_atBot.comp tendsto_neg_atTop_atBot).neg
  have hF : 0 ≤ F z := le_of_tendsto ht (by
    filter_upwards [eventually_ge_atTop z] with x hx
    have hprod : 0 ≤ millsBound x * φ x := mul_nonneg (millsBound_pos x).le (phi_pos x).le
    exact (show -tail x ≤ F x by unfold F; linarith).trans (hm hz (hz.trans hx) hx))
  exact sub_nonneg.mp hF

private theorem hazard_bounds {z : ℝ} (hz : 0 ≤ z) :
    z < φ z / tail z ∧ 1/2 ≤ (φ z / tail z) * (φ z / tail z - z) := by
  let r := sqrt (z^2+2)
  let R := φ z / tail z
  let A := (r+z)/2
  have hr : z < r := sub_pos.mp (millsBound_pos z)
  have hA : z < A := by unfold A; linarith
  have hp : 0 < tail z := cdf_pos _
  have hid : A * millsBound z = 1 := by
    unfold A millsBound
    change (r+z)/2 * (r-z) = 1
    nlinarith [show r^2 = z^2+2 from sq_sqrt (by positivity)]
  have hAR : A ≤ R := by
    apply (le_div_iff₀ hp).mpr
    calc
      A * tail z ≤ A * (millsBound z * φ z) :=
        mul_le_mul_of_nonneg_left (mills_upper hz) (hz.trans hA.le)
      _ = φ z := by rw [← mul_assoc,hid,one_mul]
  have hid' : A * (A-z) = 1/2 := by
    unfold A
    nlinarith [show r^2 = z^2+2 from sq_sqrt (by positivity)]
  exact ⟨hA.trans_le hAR, hid' ▸ mul_le_mul hAR (sub_le_sub_right hAR z)
    (sub_nonneg.mpr hA.le) (hz.trans (hA.le.trans hAR))⟩

private theorem tail_exp_bound {z : ℝ} (hz : 0 ≤ z) :
    tail z ≤ exp (-(z^2/2))/2 := by
  let F (x : ℝ) := exp (x^2/2) * tail x
  have hd (x : ℝ) : HasDerivAt F (exp (x^2/2)*(x*tail x-φ x)) x := by
    convert ((((hasDerivAt_id x).pow 2).div_const 2).exp.mul (tail_deriv x)) using 1
    · rfl
    · simp only [id_eq,Pi.pow_apply]
      ring
  have hA : AntitoneOn F (Ici 0) := antitoneOn_of_deriv_nonpos (convex_Ici 0)
    (fun x _ ↦ (hd x).continuousAt.continuousWithinAt)
    (fun x _ ↦ (hd x).differentiableAt.differentiableWithinAt) (by
      intro x hx
      have ht : 0 < tail x := cdf_pos _
      have he := (lt_div_iff₀ ht).mp (hazard_bounds (interior_subset hx)).1
      rw [(hd x).deriv]
      exact mul_nonpos_of_nonneg_of_nonpos (exp_pos _).le (sub_nonpos.mpr he.le))
  have h := hA (show (0:ℝ) ∈ Ici 0 from le_rfl) hz hz
  have h0 : F 0 = 1/2 := by simp [F,tail,cdf_zero]
  rw [h0] at h
  apply (mul_le_mul_iff_right₀ (exp_pos (z^2/2))).mp
  calc
    exp (z^2/2) * tail z ≤ 1/2 := h
    _ = exp (z^2/2) * (exp (-(z^2/2))/2) := by
      rw [← mul_div_assoc,← exp_add,add_neg_cancel,exp_zero]

private def intervalMass (d a : ℝ) : ℝ := Φ (d+a) - Φ (d-a)

private def intervalSlope (d a : ℝ) : ℝ := φ (d+a) + φ (d-a)

private theorem intervalMass_pos (d : ℝ) {a : ℝ} (ha : 0 < a) : 0 < intervalMass d a :=
  sub_pos.mpr (cdf_strictMono (by linarith))

private theorem intervalMass_deriv (d a : ℝ) :
    HasDerivAt (intervalMass d) (intervalSlope d a) a := by
  convert ((cdf_hasDerivAt (d+a)).comp a ((hasDerivAt_id a).const_add d)).sub
    ((cdf_hasDerivAt (d-a)).comp a ((hasDerivAt_id a).const_sub d)) using 1
  · rfl
  · unfold intervalSlope; ring

private theorem intervalSlope_deriv (d a : ℝ) :
    HasDerivAt (intervalSlope d) ((d-a)*φ (d-a)-(d+a)*φ (d+a)) a := by
  convert ((phi_hasDerivAt (d+a)).comp a ((hasDerivAt_id a).const_add d)).add
    ((phi_hasDerivAt (d-a)).comp a ((hasDerivAt_id a).const_sub d)) using 1
  · rfl
  · ring

private theorem curvature_mass (d : ℝ) {a : ℝ} (ha : 0 < a) :
    let l := d-a
    let h := d+a
    let A := φ l / intervalMass d a
    let B := φ h / intervalMass d a
    HasDerivAt (deriv (fun x ↦ log (intervalMass d x))) (l*A-h*B-(A+B)^2) a := by
  intro l h A B
  have hp := intervalMass_pos d ha
  have hh : deriv (fun x ↦ log (intervalMass d x)) =ᶠ[𝓝 a]
      (fun x ↦ intervalSlope d x / intervalMass d x) := by
    filter_upwards [Ioi_mem_nhds ha] with x hx
    exact ((intervalMass_deriv d x).log (intervalMass_pos d hx).ne').deriv
  apply HasDerivAt.congr_of_eventuallyEq _ hh
  convert (intervalSlope_deriv d a).div (intervalMass_deriv d a) hp.ne' using 1
  unfold A B l h intervalSlope
  field_simp
  ring

private theorem left_ratio_bound {d a : ℝ} (ha : 0 < a) :
    φ (d-a) / tail (d-a) ≤ φ (d-a) / intervalMass d a := by
  have hM : intervalMass d a ≤ tail (d-a) := by
    unfold intervalMass tail
    rw [cdf_reflect]
    linarith [cdf_lt_one (d+a)]
  exact div_le_div_of_nonneg_left (phi_pos _).le (intervalMass_pos d ha) hM

private theorem mass_curvature_bound {d a : ℝ} (ha : 0 < a) (hd : 0 ≤ d) :
    deriv (deriv (fun x ↦ log (intervalMass d x))) a ≤ 0 ∧
    (a ≤ d → deriv (deriv (fun x ↦ log (intervalMass d x))) a ≤ -(1/2)) := by
  let l := d-a
  let h := d+a
  let A := φ l / intervalMass d a
  let B := φ h / intervalMass d a
  have hA : 0 < A := div_pos (phi_pos _) (intervalMass_pos d ha)
  have hB : 0 < B := div_pos (phi_pos _) (intervalMass_pos d ha)
  have hh : 0 < h := add_pos_of_nonneg_of_pos hd ha
  rw [(curvature_mass d ha).deriv]
  change l*A-h*B-(A+B)^2 ≤ 0 ∧ (a ≤ d → l*A-h*B-(A+B)^2 ≤ -(1/2))
  have h2 (hle : a ≤ d) : l*A-h*B-(A+B)^2 ≤ -(1/2) := by
    have hl : 0 ≤ l := sub_nonneg.mpr hle
    let R := φ l / tail l
    have hR := hazard_bounds hl
    have hAr : R ≤ A := left_ratio_bound ha
    have hMult := mul_le_mul hAr (sub_le_sub_right hAr l)
      (sub_nonneg.mpr hR.1.le) hA.le
    nlinarith only [hR.2,hMult,mul_nonneg hh.le hB.le,mul_nonneg hA.le hB.le,sq_nonneg B]
  refine ⟨?_,h2⟩
  rcases le_total a d with hle | hle
  · exact (h2 hle).trans (by norm_num)
  · have hl : l ≤ 0 := sub_nonpos.mpr hle
    nlinarith only [mul_nonpos_of_nonpos_of_nonneg hl hA.le,mul_nonneg hh.le hB.le,sq_nonneg (A+B)]

private theorem log_ratio_mass (d : ℝ) {a : ℝ} (ha : 0 < a) :
    log (ratio d a) = log (intervalMass d a) - log (2*a) - log (φ d) := by
  have he := density_ratio d (s := 1) zero_lt_one ha.le
  simp only [density, if_neg ha.ne', div_one] at he
  change intervalMass d a / (2*a) = φ d * ratio d a at he
  have h := congrArg log he
  rw [log_div (intervalMass_pos d ha).ne' (mul_pos two_pos ha).ne',
    log_mul (phi_pos _).ne' (ratio_pos _ _).ne'] at h
  linarith

private theorem log_ratio_deriv_positive (d : ℝ) {a : ℝ} (ha : 0 < a) :
    HasDerivAt (fun x ↦ log (ratio d x))
      (intervalSlope d a / intervalMass d a - 1/a) a := by
  have h := ((intervalMass_deriv d a).log (intervalMass_pos d ha).ne').sub
    (((hasDerivAt_id a).const_mul 2).log (mul_pos two_pos ha).ne')
  have hh : HasDerivAt (fun x ↦ log (intervalMass d x) - log (2*x) - log (φ d))
      (intervalSlope d a / intervalMass d a - 1/a) a := by
    convert h.sub_const (log (φ d)) using 1
    · rfl
    · simp only [id_eq]
      field_simp
  apply hh.congr_of_eventuallyEq
  filter_upwards [Ioi_mem_nhds ha] with x hx
  exact log_ratio_mass d hx

private theorem log_ratio_second (d : ℝ) {a : ℝ} (ha : 0 < a) :
    HasDerivAt (deriv (fun x ↦ log (ratio d x)))
      (deriv (deriv (fun x ↦ log (intervalMass d x))) a + 1/a^2) a := by
  have hder (x : ℝ) (hx : 0 < x) :
      deriv (fun t ↦ log (ratio d t)) x =
      deriv (fun t ↦ log (intervalMass d t)) x - 1/x := by
    rw [(log_ratio_deriv_positive d hx).deriv,
      ((intervalMass_deriv d x).log (intervalMass_pos d hx).ne').deriv]
  have h := (curvature_mass d ha).sub
    ((hasDerivAt_const a (1:ℝ)).div (hasDerivAt_id a) ha.ne')
  have hh : HasDerivAt (fun x ↦ deriv (fun t ↦ log (intervalMass d t)) x - 1/x)
      (deriv (deriv (fun x ↦ log (intervalMass d x))) a + 1/a^2) a := by
    rw [(curvature_mass d ha).deriv]
    convert h using 1
    · rfl
    · simp only [id_eq]
      ring
  apply hh.congr_of_eventuallyEq
  filter_upwards [Ioi_mem_nhds ha] with x hx
  exact hder x hx

private theorem gain_deriv (d : ℝ) {a : ℝ} (ha : 0 < a) :
    HasDerivAt (gain d)
      ((9999/10000)*(intervalSlope 0 a / intervalMass 0 a) +
        (1/10000)*(intervalSlope d a / intervalMass d a) - 1/a) a := by
  convert ((log_ratio_deriv_positive 0 ha).const_mul (9999/10000)).add
    ((log_ratio_deriv_positive d ha).const_mul (1/10000)) using 1
  · funext x; unfold gain; simp only [Pi.add_apply] <;> ring
  · ring

private theorem gain_second (d : ℝ) {a : ℝ} (ha : 0 < a) :
    deriv (deriv (gain d)) a =
      (9999/10000)*deriv (deriv (fun x ↦ log (ratio 0 x))) a +
      (1/10000)*deriv (deriv (fun x ↦ log (ratio d x))) a := by
  have hh : deriv (gain d) =ᶠ[𝓝 a] fun x ↦
      (9999/10000)*deriv (fun x ↦ log (ratio 0 x)) x +
      (1/10000)*deriv (fun x ↦ log (ratio d x)) x := by
    filter_upwards [Ioi_mem_nhds ha] with x hx
    rw [(gain_deriv d hx).deriv, (log_ratio_deriv_positive 0 hx).deriv,
      (log_ratio_deriv_positive d hx).deriv]
    ring
  rw [hh.deriv_eq]
  have h := (((log_ratio_second 0 ha).const_mul (9999/10000)).add
    ((log_ratio_second d ha).const_mul (1/10000))).deriv
  rw [← (log_ratio_second 0 ha).deriv, ← (log_ratio_second d ha).deriv] at h
  exact h

set_option maxHeartbeats 1000000 in
private theorem continuous_gain : Continuous (fun p : ℝ × ℝ ↦ gain p.1 p.2) := by
  have H (d : ℝ) : Continuous (fun a ↦ ratio d a) := by
    unfold ratio
    apply intervalIntegral.continuous_parametric_intervalIntegral_of_continuous'
    unfold Function.uncurry weight
    fun_prop
  have hh : Continuous (fun p : ℝ × ℝ ↦ ratio p.1 p.2) := by
    unfold ratio
    apply intervalIntegral.continuous_parametric_intervalIntegral_of_continuous'
    unfold Function.uncurry weight
    fun_prop
  exact (((H 0).comp continuous_snd).log (fun _ ↦ (ratio_pos _ _).ne')).const_mul _
    |>.add ((hh.log (fun _ ↦ (ratio_pos _ _).ne')).const_mul _)

set_option maxHeartbeats 2000000 in
private theorem gain_cont (d : ℝ) : Continuous (gain d) := by
  have h : Continuous (fun a : ℝ ↦ (d,a)) := continuous_const.prodMk continuous_id
  change Continuous ((fun p : ℝ × ℝ ↦ gain p.1 p.2) ∘ (fun a : ℝ ↦ (d,a)))
  exact continuous_gain.comp h

private theorem root_two_pi_bounds : (5/2:ℝ) < sqrt (2*π) ∧ sqrt (2*π) < 251/100 := by
  have h := sq_sqrt (show 0 ≤ 2*π by positivity)
  have h0 := sqrt_nonneg (2*π)
  constructor <;> nlinarith [pi_gt_d4,pi_lt_d4]

private def upperHeight (d a : ℝ) :=
  log (sqrt (2*π)/(2*a)) + (1/10000)*(d*a-a^2/2)

private theorem gain_upper_of_le {d a : ℝ} (ha : 0 < a) (hd : a ≤ d) :
    gain d a ≤ upperHeight d a := by
  have h0 : log (intervalMass 0 a) ≤ 0 := log_nonpos
    (intervalMass_pos 0 ha).le
    (by unfold intervalMass; linarith [cdf_lt_one ((0:ℝ)+a),cdf_pos ((0:ℝ)-a)])
  have hd' : log (intervalMass d a) ≤ -((d-a)^2/2) := by
    apply (log_le_iff_le_exp (intervalMass_pos d ha)).mpr
    have h := tail_exp_bound (sub_nonneg.mpr hd)
    have h' : intervalMass d a ≤ tail (d-a) := by
      unfold intervalMass tail
      rw [cdf_reflect]
      linarith [cdf_lt_one (d+a)]
    exact h'.trans (h.trans (by linarith [exp_pos (-((d-a)^2/2))]))
  have hφ (x : ℝ) : log (φ x) = -log (sqrt (2*π)) - x^2/2 := by
    rw [phi_formula, log_mul (by positivity) (exp_pos _).ne', one_div, log_inv, log_exp]
    ring
  unfold gain upperHeight
  rw [log_ratio_mass 0 ha, log_ratio_mass d ha, hφ, hφ,
    log_div (by positivity) (by positivity)]
  linarith only [h0,hd',sq_nonneg d]

private theorem upperHeight_deriv (d : ℝ) {a : ℝ} (ha : 0 < a) :
    HasDerivAt (upperHeight d) (-1/a + (d-a)/10000) a := by
  unfold upperHeight
  have h := (hasDerivAt_id a).const_mul 2
  have hh := (((hasDerivAt_const a (sqrt (2*π))).div h (mul_pos two_pos ha).ne').log (div_pos (sqrt_pos.2 (by positivity)) (mul_pos two_pos ha)).ne').add
    ((((hasDerivAt_id a).const_mul d).sub (((hasDerivAt_id a).pow 2).div_const 2)).const_mul
      (1/10000))
  convert hh using 1
  · rfl
  · simp only [id_eq,Pi.pow_apply, Pi.div_apply]
    field_simp [(show sqrt (2*π) ≠ 0 from by positivity), ha.ne']
    <;> ring

private theorem upperHeight_second (d : ℝ) {a : ℝ} (ha : 0 < a) :
    deriv (deriv (upperHeight d)) a = 1/a^2 - 1/10000 := by
  have hEq : deriv (upperHeight d) =ᶠ[𝓝 a] fun x ↦ -1/x+(d-x)/10000 := by
    filter_upwards [Ioi_mem_nhds ha] with x hx
    exact (upperHeight_deriv d hx).deriv
  rw [hEq.deriv_eq]
  have h := (((hasDerivAt_const a (-1:ℝ)).div (hasDerivAt_id a) ha.ne').add
    (((hasDerivAt_id a).const_sub d).div_const 10000)).deriv
  convert h using 1
  · rfl
  · simp only [id_eq]
    ring

private theorem log_two_div225 : log ((2:ℝ)/225) < -4 := by
  apply (log_lt_iff_lt_exp (by norm_num)).mpr
  rw [exp_neg, inv_eq_one_div]
  have h₁ := pow_lt_pow_left₀ exp_one_lt_three (exp_pos 1).le (by decide : (4:ℕ) ≠ 0)
  have h₂ : exp 4 < (3:ℝ)^4 := by
    simpa only [← exp_nat_mul, Nat.cast_ofNat, mul_one] using h₁
  exact (lt_div_iff₀ (exp_pos 4)).mpr (by linarith)

private theorem middle_loses {d a : ℝ} (hd : d ∈ Icc 332 333) (ha : a ∈ Icc 1 150) :
    gain d a < 0 := by
  rcases le_or_gt a 2 with hsmall | hlarge
  · have hc : log (ratio 0 a) ≤ log (ratio 0 1) := by
      apply log_le_log (ratio_pos 0 a)
      unfold ratio
      simp only [zero_mul, cosh_zero, mul_one]
      have ht (k : ℝ) : Continuous (fun t ↦ weight (k*t)) :=
        weight_cont.comp (continuous_id.const_mul k)
      apply intervalIntegral.integral_mono_on zero_le_one ((ht a).intervalIntegrable _ _)
        ((ht 1).intervalIntegrable _ _)
      intro t ht
      unfold weight
      have hh := pow_le_pow_left₀ (mul_nonneg zero_le_one ht.1)
        (mul_le_mul_of_nonneg_right ha.1 ht.1) 2
      exact exp_le_exp.mpr (by linarith)
    have hc' := central_upper (show (1:ℝ) ∈ Icc 0 1 by norm_num)
    have ht := tail_upper (show 0 ≤ d by linarith [hd.1]) (ha.1.trans' zero_le_one)
    have hdt : d*a ≤ 333*2 := mul_le_mul hd.2 hsmall
      (ha.1.trans' zero_le_one) (by norm_num)
    unfold gain
    linarith only [hc,hc',ht,hdt]
  have hct : ContinuousOn (upperHeight 333) (Ioi 0) :=
    fun x hx ↦ (upperHeight_deriv 333 hx).continuousAt.continuousWithinAt
  have hg2 : upperHeight 333 2 < 0 := by
    have h_sqrt : sqrt (2*π) < 8/3 := root_two_pi_bounds.2.trans (by norm_num)
    have hlog : log (sqrt (2*π)/(2*2)) < -1/3 := by
      have he := log_lt_log (show 0 < sqrt (2*π)/(2*2) by positivity)
        (show sqrt (2*π)/(2*2) < 2/3 by linarith)
      linarith only [he, log_le_sub_one_of_pos (show 0 < (2:ℝ)/3 by norm_num)]
    unfold upperHeight
    linarith
  have hg150 : upperHeight 333 150 < 0 := by
    have h_sqrt : sqrt (2*π) < 8/3 := root_two_pi_bounds.2.trans (by norm_num)
    have hlog : log (sqrt (2*π)/(2*150)) < -4 :=
      (log_lt_log (by positivity)
        (show sqrt (2*π)/(2*150) < 2/225 by linarith)).trans log_two_div225
    unfold upperHeight
    linarith
  have hh : MonotoneOn (upperHeight 333) (Icc 100 150) := by
    apply monotoneOn_of_deriv_nonneg (convex_Icc 100 150)
      (hct.mono fun x hx ↦ (by linarith [hx.1] : 0 < x))
    · intro x hx
      have hpx : 0 < x := by have he := interior_subset hx; linarith [he.1]
      exact (upperHeight_deriv 333 hpx).differentiableAt.differentiableWithinAt
    intro x hx
    have hx' := interior_subset hx
    have hpx : 0 < x := by linarith [hx'.1]
    rw [(upperHeight_deriv 333 hpx).deriv]
    have hInv : 1/x ≤ 1/(100:ℝ) := one_div_le_one_div_of_le (by norm_num) hx'.1
    rw [neg_div]
    linarith only [hInv,hx'.2]
  have he : upperHeight 333 100 < 0 :=
    (hh (by norm_num) (by norm_num) (by norm_num)).trans_lt hg150
  have hV : ConvexOn ℝ (Icc 2 100) (upperHeight 333) := by
    apply convexOn_of_deriv2_nonneg (convex_Icc 2 100)
      (hct.mono fun x hx ↦ (by linarith [hx.1] : 0 < x))
    · intro x hx
      have hx' := interior_subset hx
      exact (upperHeight_deriv 333 (by linarith [hx'.1])).differentiableAt.differentiableWithinAt
    · intro x hx
      have hx' := interior_subset hx
      have hx0 : 0 < x := by linarith [hx'.1]
      have hev : deriv (upperHeight 333) =ᶠ[𝓝 x] (fun t ↦ -1/t+(333-t)/10000) := by
        filter_upwards [Ioi_mem_nhds hx0] with t ht
        exact (upperHeight_deriv 333 ht).deriv
      exact (((hasDerivAt_const x (-1:ℝ)).div (hasDerivAt_id x) hx0.ne').add
        (((hasDerivAt_id x).const_sub 333).div_const 10000)
        |>.congr_of_eventuallyEq hev).differentiableAt.differentiableWithinAt
    intro x hx
    have hx' := interior_subset hx
    have hx0 : 0 < x := by linarith [hx'.1]
    change 0 ≤ deriv (deriv (upperHeight 333)) x
    rw [upperHeight_second 333 hx0]
    have hs : x^2 ≤ (100:ℝ)^2 := pow_le_pow_left₀ hx0.le hx'.2 _
    have hI := one_div_le_one_div_of_le (sq_pos_of_pos hx0) hs
    rw [show (100:ℝ)^2 = 10000 by norm_num] at hI
    linarith only [hI]
  have hm : upperHeight 333 a < 0 := by
    rcases le_or_gt a 100 with h | h
    · have hu := hV.le_max_of_mem_Icc (by norm_num : (2:ℝ) ∈ Icc 2 100)
          (by norm_num : (100:ℝ) ∈ Icc 2 100) ⟨hlarge.le,h⟩
      exact hu.trans_lt (max_lt hg2 he)
    · exact (hh ⟨h.le,ha.2⟩ (by norm_num) ha.2).trans_lt hg150
  have hdu : a ≤ d := ha.2.trans (by linarith [hd.1])
  have hup : upperHeight d a ≤ upperHeight 333 a := by
    unfold upperHeight
    linarith [mul_le_mul_of_nonneg_right hd.2 (ha.1.trans' zero_le_one)]
  exact ((gain_upper_of_le (by linarith [ha.1]) hdu).trans hup).trans_lt hm

private theorem center_curvature {a : ℝ} (ha : a ∈ Icc 0 (1/2)) :
    deriv (deriv (fun x ↦ log (ratio 0 x))) a ≤ -(7/24) + 2/35 := by
  let m (j : ℕ) (x : ℝ) := ∫ t in (0:ℝ)..1, t^j * weight (x*t)
  have hm (j : ℕ) (x : ℝ) : HasDerivAt (m j) (-x * m (j+2) x) x := by
    have hh : HasDerivAt (m j) (∫ t in (0:ℝ)..1, -x * (t^(j+2)*weight (x*t))) x := by
      change HasDerivAt (fun y ↦ ∫ t in (0:ℝ)..1, t^j * weight (y*t)) _ x
      apply integral_derivative (F := fun y t ↦ t^j * weight (y*t))
        (G := fun y t ↦ -y * (t^(j+2)*weight (y*t)))
        (by unfold Function.uncurry weight; fun_prop)
        (by unfold Function.uncurry weight; fun_prop)
      intro y t
      unfold weight
      convert ((((hasDerivAt_id y).mul_const t).pow 2).neg.div_const 2).exp.const_mul
        (t^j) using 1
      · rfl
      · simp only [id_eq,Pi.pow_apply,Pi.neg_apply,pow_add]
        ring
    rwa [intervalIntegral.integral_const_mul] at hh
  have hR (x : ℝ) : m 0 x = ratio 0 x := by simp [m,ratio]
  have hd (x : ℝ) : HasDerivAt (ratio 0) (-x*m 2 x) x := by
    rw [← funext hR]
    exact hm 0 x
  have hlog : deriv (fun x ↦ log (ratio 0 x)) = (-id * m 2 / ratio 0) := by
    funext x
    exact ((hd x).log (ratio_pos 0 x).ne').deriv
  rw [hlog]
  have hme := (((hasDerivAt_id a).neg.mul (hm 2 a)).div (hd a) (ratio_pos 0 a).ne').deriv
  rw [hme]
  simp only [Pi.mul_apply,Pi.neg_apply,id_eq]
  have hu (t : ℝ) (ht : t ∈ Icc 0 1) : weight (a*t) ≤ 1 :=
    exp_le_one_iff.mpr (div_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (sq_nonneg _)) (by norm_num))
  have hl (t : ℝ) (ht : t ∈ Icc 0 1) : 7/8 ≤ weight (a*t) := by
    have hh : a*t ≤ 1/2 := (mul_le_of_le_one_right ha.1 ht.2).trans ha.2
    have hh' := pow_le_pow_left₀ (mul_nonneg ha.1 ht.1) hh 2
    have th := add_one_le_exp (-(a*t)^2/2)
    unfold weight
    linarith only [hh',th]
  have int_bound (j : ℕ) :
      7/8 * (∫ t in (0:ℝ)..1, t^j) ≤ m j a ∧ m j a ≤ ∫ t in (0:ℝ)..1, t^j := by
    have hc : Continuous (fun t : ℝ ↦ t^j * weight (a*t)) :=
      (continuous_id.pow _).mul (weight_cont.comp (continuous_id.const_mul _))
    rw [← intervalIntegral.integral_const_mul]
    constructor
    · apply intervalIntegral.integral_mono_on zero_le_one
        (((continuous_id.pow j).const_mul _).intervalIntegrable 0 1) (hc.intervalIntegrable 0 1)
      intro t ht
      rw [mul_comm (7/8:ℝ)]
      exact mul_le_mul_of_nonneg_left (hl t ht) (pow_nonneg ht.1 _)
    · apply intervalIntegral.integral_mono_on zero_le_one (hc.intervalIntegrable 0 1)
        ((continuous_id.pow j).intervalIntegrable 0 1)
      intro t ht
      exact mul_le_of_le_one_right (pow_nonneg ht.1 _) (hu t ht)
  have h0 := int_bound 0
  have h2 := (int_bound 2).1
  have h4 := (int_bound 4).2
  rw [hR] at h0
  norm_num [integral_pow] at h0 h2 h4
  have hp := ratio_pos 0 a
  have h2' : (7/24:ℝ) ≤ m 2 a/ratio 0 a := by
    apply (le_div_iff₀ hp).mpr
    linarith
  have h4' : m 4 a/ratio 0 a ≤ (8/35:ℝ) := by
    apply (div_le_iff₀ hp).mpr
    linarith
  have hasq : a^2 ≤ 1/4 := by
    have hh := pow_le_pow_left₀ ha.1 ha.2 2
    norm_num at hh
    exact hh
  have h4'' : a^2*(m 4 a/ratio 0 a) ≤ 2/35 := by
    have hz := mul_le_mul_of_nonneg_left h4' (sq_nonneg a)
    linarith only [hz,hasq]
  have he :
      ((-1 * m 2 a + -a * (-a * m (2+2) a))*ratio 0 a -
        (-a * m 2 a) * (-a * m 2 a))/(ratio 0 a)^2 =
      -m 2 a/ratio 0 a + a^2*(m 4 a/ratio 0 a) - (a*m 2 a/ratio 0 a)^2 := by
    norm_num
    field_simp
    <;> ring
  rw [he,neg_div]
  linarith only [h2',h4'',sq_nonneg (a*m 2 a/ratio 0 a)]

private theorem small_max {d : ℝ} (hd : d ∈ Icc 332 333) :
    ∃! a, a ∈ Icc (0:ℝ) 1 ∧ IsMaxOn (gain d) (Icc 0 1) a := by
  obtain ⟨a, ha, hm⟩ := isCompact_Icc.exists_isMaxOn
    (nonempty_Icc.mpr (show (0:ℝ) ≤ 1 by norm_num)) (gain_cont d).continuousOn
  have hw := one_tenth_height hd.1
  have hi : (1/1000:ℝ) < gain d a := hw.trans_le (hm (by norm_num : (1/10:ℝ) ∈ Icc 0 1))
  have hb := small_width_bounds hd
  have narrow (x : ℝ) (hx : x ∈ Icc (0:ℝ) 1) (h : 1/1000 < gain d x) :
      x ∈ Icc (3/100:ℝ) (1/2) := by
    constructor
    · by_contra! he
      have hl := hb.1 x ⟨hx.1,by linarith⟩
      linarith
    · by_contra! he
      exact (not_lt_of_ge (by linarith : 0 ≤ gain d x)) (hb.2.1 x ⟨he.le,hx.2⟩)
  have sc : StrictConcaveOn ℝ (Icc (3/100:ℝ) (1/2)) (gain d) := by
    apply strictConcaveOn_of_deriv2_neg (convex_Icc _ _) (gain_cont d).continuousOn
    intro x hx
    have hx' := interior_subset hx
    have hx0 : 0 < x := by linarith [hx'.1]
    change deriv (deriv (gain d)) x < 0
    rw [gain_second d hx0, (log_ratio_second d hx0).deriv]
    have hc := center_curvature ⟨hx0.le,hx'.2⟩
    have ho := (mass_curvature_bound hx0 (show 0 ≤ d by linarith [hd.1])).1
    have hI := one_div_le_one_div_of_le (by norm_num : (0:ℝ) < (3/100)^2)
      (pow_le_pow_left₀ (by norm_num : (0:ℝ) ≤ 3/100) hx'.1 2)
    linarith only [hc, ho, hI]
  refine ⟨a,⟨ha,hm⟩,?_⟩
  rintro b ⟨hb',hbm⟩
  have hbi : (1/1000:ℝ) < gain d b := hi.trans_le (hbm ha)
  exact sc.eq_of_isMaxOn (hbm.of_subset (fun x hx ↦ ⟨by linarith [hx.1],by linarith [hx.2]⟩))
    (hm.of_subset (fun x hx ↦ ⟨by linarith [hx.1],by linarith [hx.2]⟩))
    (narrow b hb' hbi) (narrow a ha hi)

private theorem interval_lower {l h w : ℝ} (hl : 0 ≤ l) (hw : 0 < w) (hh : l+w ≤ h) :
    w * φ (l+w) ≤ Φ h - Φ l := by
  have hc : Continuous φ := continuous_iff_continuousAt.mpr fun x ↦ (phi_hasDerivAt x).continuousAt
  have hi : w*φ (l+w) ≤ ∫ t in l..l+w, φ t := by
    have h := intervalIntegral.integral_mono_on (μ := volume) (show l ≤ l+w by linarith)
      (f := fun _ ↦ φ (l+w)) (g := φ) intervalIntegrable_const (hc.intervalIntegrable _ _)
      (by
        intro t ht
        rw [phi_formula,phi_formula]
        apply mul_le_mul_of_nonneg_left _ (by positivity)
        apply exp_le_exp.mpr
        have hs := pow_le_pow_left₀ (hl.trans ht.1) ht.2 2
        linarith)
    simpa [sub_add_cancel_left, smul_eq_mul] using h
  rw [intervalIntegral.integral_eq_sub_of_hasDerivAt (fun t _ ↦ cdf_hasDerivAt t)
    (hc.intervalIntegrable _ _)] at hi
  exact hi.trans (sub_le_sub_right (cdf_strictMono.monotone hh) _)

private theorem phi_peak (z : ℝ) : φ z ≤ 1/2 := by
  rw [phi_formula]
  apply (mul_le_of_le_one_right (by positivity) (exp_le_one_iff.mpr (neg_nonpos.mpr (by positivity)))).trans
  exact (div_le_iff₀ (by positivity)).mpr (by linarith [root_two_pi_bounds.1])

private theorem phi_times_arg {z : ℝ} (hz : 0 ≤ z) : z*φ z ≤ 1 := by
  rw [phi_formula, exp_neg, ← div_eq_mul_inv, ← mul_div_assoc]
  apply (div_le_iff₀ (exp_pos _)).mpr
  have h0 : 1 / sqrt (2*π) ≤ 1/2 :=
    (div_le_iff₀ (by positivity)).mpr (by linarith [root_two_pi_bounds.1])
  have h := mul_le_mul_of_nonneg_left h0 hz
  rw [one_mul]
  nlinarith only [h, add_one_le_exp (z^2/2), sq_nonneg (z-1/2)]

private theorem phi_even (z : ℝ) : φ (-z) = φ z := by simp [phi_formula]

private theorem large_slope_negative {d a : ℝ} (hd : d ∈ Icc 332 333) (ha : d ≤ a) :
    deriv (gain d) a < 0 := by
  have ha0 : 0 < a := by linarith [hd.1]
  have hp : 1/8 < φ 1 := by
    rw [phi_formula, one_pow, mul_comm, ← div_eq_mul_one_div]
    apply (lt_div_iff₀ (by positivity)).mpr
    have h := add_one_lt_exp (x := (-1:ℝ)/2) (by norm_num)
    linarith only [h,root_two_pi_bounds.2]
  have hD0 : 1/8 < intervalMass 0 a := by
    unfold intervalMass
    have h := interval_lower (l := 0) (h := a) (w := 1) le_rfl one_pos
      (by linarith [hd.1])
    norm_num at h ⊢
    exact hp.trans_le (h.trans (sub_le_sub_left (cdf_strictMono.monotone (by linarith)) _))
  have hD : 1/8 < intervalMass d a := by
    unfold intervalMass
    have h := interval_lower (l := 0) (h := d+a) (w := 1) le_rfl one_pos (by linarith [hd.1])
    norm_num at h
    exact hp.trans_le (h.trans (sub_le_sub_left (cdf_strictMono.monotone (by linarith)) _))
  have hφ' (z : ℝ) (hz : 0 ≤ z) (hh : a ≤ z+d) : a * φ z ≤ d+1 := by
    have h1 := mul_le_mul_of_nonneg_right hh (phi_pos z).le
    have h2 := mul_le_mul_of_nonneg_left (phi_peak z) (show 0 ≤ d by linarith [hd.1])
    nlinarith only [h1,h2,phi_times_arg hz,show 0 ≤ d by linarith [hd.1]]
  have hsum : a * intervalSlope d a ≤ 2*(d+1) := by
    unfold intervalSlope
    rw [show d-a = -(a-d) by ring, phi_even]
    have h1 := hφ' (d+a) (by linarith [hd.1]) (by linarith [hd.1])
    have h2 := hφ' (a-d) (sub_nonneg.mpr ha) (by linarith)
    linarith only [h1,h2]
  have hT : a * (intervalSlope d a / intervalMass d a) ≤ 16*(d+1) := by
    rw [← mul_div_assoc]
    apply (div_le_iff₀ (intervalMass_pos d ha0)).mpr
    have hD' := mul_le_mul_of_nonneg_left hD.le (show 0 ≤ 16*(d+1) by linarith [hd.1])
    linarith only [hsum,hD']
  have haφ : a * φ a ≤ 1/a := by
    rw [phi_formula, exp_neg, ← div_eq_mul_inv, ← mul_div_assoc]
    apply (div_le_div_iff₀ (exp_pos _) ha0).mpr
    have h0 : 1 / sqrt (2*π) ≤ 1/2 :=
      (div_le_iff₀ (by positivity)).mpr (by linarith [root_two_pi_bounds.1])
    have h1 := mul_le_mul_of_nonneg_right h0 (sq_nonneg a)
    nlinarith only [h1,add_one_le_exp (a^2/2)]
  have hC : a * (intervalSlope 0 a / intervalMass 0 a) ≤ 16/a := by
    rw [← mul_div_assoc]
    apply (div_le_iff₀ (intervalMass_pos 0 ha0)).mpr
    unfold intervalSlope
    simp only [zero_add,zero_sub,phi_even]
    have he := mul_le_mul_of_nonneg_left hD0.le (show 0 ≤ 16/a by positivity)
    calc
      a*(φ a+φ a) = 2*(a*φ a) := by ring
      _ ≤ (16/a)*(1/8) := by rw [show (16/a)*(1/8) = 2*(1/a) by ring]; gcongr
      _ ≤ _ := he
  have hI := one_div_le_one_div_of_le (by norm_num : (0:ℝ) < 332) (hd.1.trans ha)
  rw [(gain_deriv d ha0).deriv]
  apply neg_of_mul_neg_left _ ha0.le
  have he : a*(1/a) = 1 := by field_simp
  rw [sub_mul,add_mul,mul_assoc,mul_assoc, mul_comm _ a, mul_comm (intervalSlope d a / intervalMass d a) a, mul_comm (1 / a) a,he]
  have he' : 16/a ≤ 16/332 := by
    calc
      16/a = 16*(1/a) := by ring
      _ ≤ 16*(1/332) := mul_le_mul_of_nonneg_left hI (by norm_num)
      _ = 16/332 := by ring
  linarith only [hC,hT,he',hd.2]

private theorem large_strict_anti {d : ℝ} (hd : d ∈ Icc 332 333) :
    StrictAntiOn (gain d) (Ici d) := by
  apply strictAntiOn_of_deriv_neg (convex_Ici d) (gain_cont d).continuousOn
  intro a ha
  exact large_slope_negative hd (interior_subset ha)

private theorem large_max {d : ℝ} (hd : d ∈ Icc 332 333) :
    ∃! a, a ∈ Icc (150:ℝ) 333 ∧ IsMaxOn (gain d) (Icc 150 333) a := by
  have hs : StrictConcaveOn ℝ (Icc 150 d) (gain d) := by
    apply strictConcaveOn_of_deriv2_neg (convex_Icc 150 d) (gain_cont d).continuousOn
    intro a ha
    have ha' := interior_subset ha
    have ha0 : 0 < a := by linarith [ha'.1]
    change deriv (deriv (gain d)) a < 0
    rw [gain_second d ha0, (log_ratio_second 0 ha0).deriv, (log_ratio_second d ha0).deriv]
    have hb0 := (mass_curvature_bound ha0 (d := 0) le_rfl).1
    have hb := (mass_curvature_bound ha0 (show 0 ≤ d by linarith [hd.1])).2 ha'.2
    have hI := one_div_le_one_div_of_le (by norm_num : (0:ℝ) < 150^2)
      (pow_le_pow_left₀ (by norm_num : (0:ℝ) ≤ 150) ha'.1 2)
    linarith only [hb0,hb,hI]
  obtain ⟨a,ha,hm⟩ := isCompact_Icc.exists_isMaxOn
    (nonempty_Icc.mpr (show (150:ℝ) ≤ d by linarith [hd.1])) (gain_cont d).continuousOn
  have hmem : d ∈ Icc (150:ℝ) 333 := ⟨by linarith [hd.1],hd.2⟩
  have ham : a ∈ Icc (150:ℝ) 333 := ⟨ha.1,ha.2.trans hd.2⟩
  have hdmem : d ∈ Icc (150:ℝ) d := ⟨hmem.1,le_rfl⟩
  have hM : IsMaxOn (gain d) (Icc 150 333) a := by
    intro b hb
    rcases le_or_gt b d with h | h
    · exact hm ⟨hb.1,h⟩
    · exact ((large_strict_anti hd) le_rfl h.le h).le.trans (hm hdmem)
  refine ⟨a,⟨ham,hM⟩,?_⟩
  rintro b ⟨hb,hbM⟩
  have hbd : b ≤ d := by
    by_contra! h
    exact ((large_strict_anti hd) le_rfl h.le h).not_ge (hbM hmem)
  exact hs.eq_of_isMaxOn (hbM.of_subset (fun x hx ↦ ⟨hx.1,hx.2.trans hd.2⟩)) hm ⟨hb.1,hbd⟩ ha

private theorem left_height_bound {a : ℝ} (ha : a ∈ Icc (150:ℝ) 332) :
    upperHeight 332 a < 0 := by
  have bound (a : ℝ) (ha : a ∈ Icc (298:ℝ) 299) : upperHeight 332 a < 0 := by
    have he := W1Bounds.exp_mem_Icc_scaled (m := 8) (n := 10)
      (show (-273/50:ℝ) ∈ Icc (-273/50) (-273/50) by norm_num)
      (by decide) (by norm_num) (by norm_num) (by decide)
    have he' : (251/59600:ℝ) < exp (-273/50) := by
      apply lt_of_lt_of_le _ he.1
      norm_num [Finset.sum_range_succ, Nat.factorial]
    have hratio : sqrt (2*π)/(2*a) < (251/59600:ℝ) := by
      apply (div_lt_iff₀ (show 0 < 2*a by linarith [ha.1])).mpr
      linarith only [ha.1,root_two_pi_bounds.2]
    have hlog := (log_lt_iff_lt_exp (show 0 < sqrt (2*π)/(2*a) by
      have := ha.1
      positivity)).mpr (hratio.trans he')
    have hsq : 33^2 ≤ (332-a)^2 := pow_le_pow_left₀ (by norm_num) (by linarith [ha.2]) 2
    unfold upperHeight
    nlinarith only [hlog,hsq]
  have hM : MonotoneOn (upperHeight 332) (Icc 150 298) := by
    apply monotoneOn_of_deriv_nonneg (convex_Icc _ _)
    · exact fun x hx ↦ (upperHeight_deriv 332 (by linarith [hx.1])).continuousAt.continuousWithinAt
    · intro x hx
      have hx' := interior_subset hx
      exact (upperHeight_deriv 332 (by linarith [hx'.1])).differentiableAt.differentiableWithinAt
    · intro x hx
      have hx' := interior_subset hx
      have hx0 : 0 < x := by linarith [hx'.1]
      rw [(upperHeight_deriv 332 hx0).deriv]
      apply nonneg_of_mul_nonneg_left _ hx0
      have h := mul_nonneg (sub_nonneg.mpr hx'.2) (show 0 ≤ x-34 by linarith [hx'.1])
      have he : x*(1/x)=1 := by field_simp
      simp only [neg_div, div_eq_mul_inv,one_mul] at he ⊢
      nlinarith only [h,he]
  have hA : AntitoneOn (upperHeight 332) (Icc 299 332) := by
    apply antitoneOn_of_deriv_nonpos (convex_Icc _ _)
    · exact fun x hx ↦ (upperHeight_deriv 332 (by linarith [hx.1])).continuousAt.continuousWithinAt
    · intro x hx
      have hx' := interior_subset hx
      exact (upperHeight_deriv 332 (by linarith [hx'.1])).differentiableAt.differentiableWithinAt
    · intro x hx
      have hx' := interior_subset hx
      have hx0 : 0 < x := by linarith [hx'.1]
      rw [(upperHeight_deriv 332 hx0).deriv]
      apply nonpos_of_mul_nonpos_left _ hx0
      have h := mul_nonneg (sub_nonneg.mpr hx'.1) (show 0 ≤ x-33 by linarith [hx'.1])
      have he : x*(1/x)=1 := by field_simp
      simp only [neg_div, div_eq_mul_inv,one_mul] at he ⊢
      nlinarith only [h,he]
  rcases le_or_gt a 298 with h | h
  · exact (hM ⟨ha.1,h⟩ (by norm_num) h).trans_lt (bound 298 (by norm_num))
  rcases le_or_gt a 299 with h' | h'
  · exact bound a ⟨h.le,h'⟩
  · exact (hA (by norm_num) ⟨h'.le,ha.2⟩ h'.le).trans_lt (bound 299 (by norm_num))

private theorem right_height_bound : (1/200:ℝ) < gain 333 300 := by
  have hD : log (intervalMass 333 300) > -551 := by
    have h := interval_lower (l := 33) (h := 633) (w := 1/33) (by norm_num)
      (by norm_num) (by norm_num)
    have h₀ : (1/33)*φ (33+1/33) ≤ intervalMass 333 300 := by
      unfold intervalMass
      rw [show (333:ℝ)+300 = 633 by norm_num, show (333:ℝ)-300 = 33 by norm_num]
      exact h
    have h' := log_le_log (mul_pos (by norm_num : (0:ℝ) < 1/33) (phi_pos (33+1/33))) h₀
    rw [log_mul (by norm_num) (phi_pos _).ne', phi_formula,
      log_mul (by positivity) (exp_pos _).ne', log_exp, one_div, log_inv, one_div, log_inv] at h'
    have he4 := pow_lt_pow_left₀ (show (27/10:ℝ) < exp 1 by linarith [exp_one_gt_d9])
      (by norm_num) (by decide : (4:ℕ) ≠ 0)
    have he4' : (27/10:ℝ)^4 < exp 4 := by
      simpa only [← exp_nat_mul, Nat.cast_ofNat, mul_one] using he4
    have hl33 : log (33:ℝ) < 4 :=
      (log_lt_iff_lt_exp (by norm_num)).mpr ((by norm_num : (33:ℝ) ≤ (27/10)^4).trans_lt he4')
    have hrad : log (sqrt (2*π)) < 1 :=
      (log_lt_iff_lt_exp (by positivity)).mpr (by linarith [root_two_pi_bounds.2,exp_one_gt_d9])
    linarith only [h',hl33,hrad]
  have hC : log (intervalMass 0 300) ≥ -(1/40000) := by
    have he := tail_exp_bound (show (0:ℝ) ≤ 300 by norm_num)
    have h₁ : intervalMass 0 300 = 1-2*tail 300 := by
      unfold intervalMass tail
      rw [zero_add,zero_sub,cdf_reflect]
      ring
    have ht : exp (-((300:ℝ)^2/2)) ≤ 1/45001 := by
      rw [exp_neg, inv_eq_one_div]
      apply one_div_le_one_div_of_le (by norm_num)
      linarith [add_one_le_exp ((300:ℝ)^2/2)]
    have hm : 45000/45001 ≤ intervalMass 0 300 := by rw [h₁]; linarith only [he,ht]
    have hh := one_sub_inv_le_log_of_pos (intervalMass_pos 0 (show (0:ℝ) < 300 by norm_num))
    have hi := inv_le_inv₀ (intervalMass_pos 0 (show (0:ℝ) < 300 by norm_num))
      (by norm_num : (0:ℝ) < 45000/45001)
    have hI := hi.mpr hm
    norm_num at hI
    linarith only [hh,hI]
  have hL : log (sqrt (2*π)/(2*300)) ≥ -(1371/250) := by
    have he := W1Bounds.exp_mem_Icc_scaled (m := 8) (n := 10)
      (show (1371/250:ℝ) ∈ Icc (1371/250) (1371/250) by norm_num)
      (by decide) (by norm_num) (by norm_num) (by decide)
    have he' : (240:ℝ) ≤ exp (1371/250) := by
      apply le_trans _ he.1
      norm_num [Finset.sum_range_succ, Nat.factorial]
    apply (le_log_iff_exp_le (by positivity)).mpr
    rw [exp_neg, inv_eq_one_div]
    exact (one_div_le_one_div_of_le (by norm_num) he').trans
      (by linarith only [root_two_pi_bounds.1])
  have hφ (x : ℝ) : log (φ x) = -log (sqrt (2*π)) - x^2/2 := by
    rw [phi_formula, log_mul (by positivity) (exp_pos _).ne', one_div, log_inv, log_exp]
    ring
  unfold gain
  rw [log_ratio_mass 0 (by norm_num), log_ratio_mass 333 (by norm_num), hφ, hφ]
  rw [log_div (by positivity) (by norm_num)] at hL
  linarith only [hD,hC,hL]

private def smallHeight (d : ℝ) : ℝ := sSup (gain d '' Icc 0 1)
private def largeHeight (d : ℝ) : ℝ := sSup (gain d '' Icc 150 333)

private theorem branch_height {d a l r : ℝ} (ha : a ∈ Icc l r)
    (hm : IsMaxOn (gain d) (Icc l r) a) : sSup (gain d '' Icc l r) = gain d a :=
  (hm.isLUB ha).csSup_eq (Set.Nonempty.image _ ⟨a,ha⟩)

private theorem pair_height_strict {a b : ℝ} (ha : 0 < a) (hab : a < b) :
    StrictMonoOn (fun d ↦ gain d b - gain d a) (Ioi 0) := by
  have hb := ha.trans hab
  have h_log_deriv (r : ℝ) {w : ℝ} (hw : 0 < w) :
      HasDerivAt (fun x ↦ log (intervalMass x w)) (AE4Bhatt.spatialScore r 1 w) r := by
    have hd := ((cdf_hasDerivAt (r+w)).comp r ((hasDerivAt_id r).add_const w)).sub
      ((cdf_hasDerivAt (r-w)).comp r ((hasDerivAt_id r).sub_const w))
    simpa [AE4Bhatt.spatialScore, intervalMass] using
      hd.log (intervalMass_pos r hw).ne'
  have hh (r : ℝ) :
      HasDerivAt (fun d ↦ gain d b - gain d a)
        ((1/10000)*(AE4Bhatt.spatialScore r 1 b - AE4Bhatt.spatialScore r 1 a)) r := by
    have h := ((h_log_deriv r hb).sub (h_log_deriv r ha)).const_mul (1/10000)
    have h' := h.add_const ((9999/10000)*(log (ratio 0 b)-log (ratio 0 a)) +
      (1/10000)*(log (2*a)-log (2*b)))
    convert h' using 1
    funext d
    unfold gain
    rw [log_ratio_mass d hb,log_ratio_mass d ha]
    simp only [Pi.sub_apply]
    ring
  apply strictMonoOn_of_deriv_pos (convex_Ioi 0)
    (fun x _ ↦ (hh x).continuousAt.continuousWithinAt)
  intro x hx
  have hx0 : 0 < x := interior_subset hx
  rw [(hh x).deriv]
  exact mul_pos (by norm_num) (sub_pos.mpr
    (AE4Bhatt.spatialScore_strictMono hx0 zero_lt_one ha hb hab))

private theorem branch_difference_strict :
    StrictMonoOn (fun d ↦ largeHeight d - smallHeight d) (Icc 332 333) := by
  intro d hd e he hde
  obtain ⟨a,ha,ham⟩ := (small_max he).exists
  obtain ⟨b,hb,hbm⟩ := (large_max hd).exists
  have hw := (one_tenth_height he.1).trans_le (ham (by norm_num : (1/10:ℝ) ∈ Icc 0 1))
  have ha0 : 0 < a := by
    rcases ha.1.eq_or_lt with hr | hr
    · subst a
      norm_num [gain,ratio_zero] at hw
    · exact hr
  have hpair := pair_height_strict ha0 (show a < b by linarith [ha.2,hb.1])
    (show 0 < d by linarith [hd.1]) (show 0 < e by linarith [he.1]) hde
  have hL : gain d a ≤ smallHeight d := by
    obtain ⟨c,hc,hcm⟩ := (small_max hd).exists
    rw [smallHeight,branch_height hc hcm]
    exact hcm ha
  have hR : gain e b ≤ largeHeight e := by
    obtain ⟨c,hc,hcm⟩ := (large_max he).exists
    rw [largeHeight,branch_height hc hcm]
    exact hcm hb
  have hla : smallHeight e = gain e a := branch_height ha ham
  have hlb : largeHeight d = gain d b := branch_height hb hbm
  change largeHeight d - smallHeight d < largeHeight e - smallHeight e
  rw [hla,hlb]
  linarith only [hL,hR,hpair]

/-- The exact outlier radius is the first equality of the two compact
positive-width competitors in the source bracket. -/
@[no_expose] def dStar : ℝ := sInf {d ∈ Icc (332:ℝ) 333 | smallHeight d = largeHeight d}

private theorem dStar_crosses :
    dStar ∈ Ioo 332 333 ∧ smallHeight dStar = largeHeight dStar := by
  have hcL : Continuous smallHeight := isCompact_Icc.continuous_sSup continuous_gain
  have hcR : Continuous largeHeight := isCompact_Icc.continuous_sSup continuous_gain
  have hm332 : (332:ℝ) ∈ Icc 332 333 := by norm_num
  have hm333 : (333:ℝ) ∈ Icc 332 333 := by norm_num
  have h332 : largeHeight 332 < smallHeight 332 := by
    obtain ⟨a,ha,ham⟩ := (small_max hm332).exists
    obtain ⟨b,hb,hbm⟩ := (large_max hm332).exists
    have hL := (one_tenth_height (show (332:ℝ) ≤ 332 from le_rfl)).trans_le
      (ham (by norm_num : (1/10:ℝ) ∈ Icc 0 1))
    have hR : gain 332 b < 0 := by
      rcases le_or_gt b 332 with h | h
      · exact (gain_upper_of_le (by linarith [hb.1]) h).trans_lt (left_height_bound ⟨hb.1,h⟩)
      · exact ((large_strict_anti hm332) le_rfl h.le h).trans
          ((gain_upper_of_le (by norm_num) le_rfl).trans_lt (left_height_bound (by norm_num)))
    rw [smallHeight,largeHeight,branch_height ha ham,branch_height hb hbm]
    linarith only [hL,hR]
  have h333 : smallHeight 333 < largeHeight 333 := by
    obtain ⟨a,ha,ham⟩ := (small_max hm333).exists
    obtain ⟨b,hb,hbm⟩ := (large_max hm333).exists
    have hL := (small_width_bounds hm333).2.2 a ha
    have hR := right_height_bound.trans_le (hbm (by norm_num : (300:ℝ) ∈ Icc 150 333))
    rw [smallHeight,largeHeight,branch_height ha ham,branch_height hb hbm]
    linarith only [hL,hR]
  let F (d : ℝ) := smallHeight d - largeHeight d
  obtain ⟨d,hd,he⟩ := intermediate_value_Icc' (by norm_num : (332:ℝ) ≤ 333)
    (hcL.sub hcR).continuousOn
    (show (0:ℝ) ∈ Icc (F 333) (F 332) from
      ⟨(sub_neg.mpr h333).le,(sub_pos.mpr h332).le⟩)
  have hEq : smallHeight d = largeHeight d := sub_eq_zero.mp he
  have hint : d ∈ Ioo 332 333 := by
    constructor
    · exact lt_of_le_of_ne hd.1 (by rintro rfl; exact h332.ne hEq.symm)
    · exact lt_of_le_of_ne hd.2 (by rintro rfl; exact h333.ne hEq)
  have hs : {t ∈ Icc (332:ℝ) 333 | smallHeight t = largeHeight t} = {d} := by
    ext x
    constructor
    · rintro ⟨hx,hxe⟩
      apply mem_singleton_iff.mpr
      apply branch_difference_strict.injOn hx hd
      simp [hxe,hEq]
    · rintro (rfl : x = d)
      exact ⟨hd,hEq⟩
  rw [dStar,hs,csInf_singleton]
  exact ⟨hint,hEq⟩

private theorem two_gain_widths :
    ∃ a ∈ Ioo (0:ℝ) 1, ∃ b ∈ Ioc (150:ℝ) 333,
      {w ∈ Ici (0:ℝ) | IsMaxOn (gain dStar) (Ici 0) w} = {a,b} := by
  obtain ⟨hd,hEq⟩ := dStar_crosses
  have hd' : dStar ∈ Icc 332 333 := ⟨hd.1.le,hd.2.le⟩
  obtain ⟨a,⟨ha,ham⟩,hau⟩ := small_max hd'
  obtain ⟨b,⟨hb,hbm⟩,hbu⟩ := large_max hd'
  have hE : gain dStar a = gain dStar b := by
    simpa only [smallHeight,largeHeight,branch_height ha ham,branch_height hb hbm] using hEq
  have hi := (one_tenth_height hd'.1).trans_le (ham (by norm_num : (1/10:ℝ) ∈ Icc 0 1))
  have hib : (1/1000:ℝ) < gain dStar b := hE ▸ hi
  have ha0 : 0 < a := by
    rcases ha.1.eq_or_lt with he | hp
    · subst a
      norm_num [gain,ratio_zero] at hi
    · exact hp
  have ha1 : a < 1 := by
    apply lt_of_le_of_ne ha.2
    rintro rfl
    have hn := (small_width_bounds hd').2.1 1 (by norm_num)
    linarith only [hi,hn]
  have hb150 : 150 < b := by
    apply lt_of_le_of_ne hb.1
    rintro rfl
    have hn := middle_loses hd' (show (150:ℝ) ∈ Icc 1 150 by norm_num)
    linarith only [hib,hn]
  have hmax : IsMaxOn (gain dStar) (Ici 0) a := by
    intro w hw
    rcases le_or_gt w 1 with h | h
    · exact ham ⟨hw,h⟩
    rcases le_or_gt w 150 with h' | h'
    · exact (middle_loses hd' ⟨h.le,h'⟩).le.trans (by linarith)
    rw [hE]
    rcases le_or_gt w 333 with h'' | h''
    · exact hbm ⟨h'.le,h''⟩
    · exact ((large_strict_anti hd') hd'.2 (hd'.2.trans h''.le) h'').le.trans
        (hbm (by norm_num))
  refine ⟨a,⟨ha0,ha1⟩,b,⟨hb150,hb.2⟩,?_⟩
  ext w
  constructor
  · rintro ⟨hw,hm⟩
    rcases le_or_gt w 1 with h | h
    · have hwa : w = a := hau w ⟨⟨hw,h⟩,hm.of_subset fun x hx ↦ hx.1⟩
      exact hwa ▸ mem_insert _ _
    rcases le_or_gt w 150 with h' | h'
    · exact ((middle_loses hd' ⟨h.le,h'⟩).not_ge
        ((by linarith only [hi] : (0:ℝ) ≤ gain dStar a).trans (hm ha.1))).elim
    rcases le_or_gt w 333 with h'' | h''
    · have hwb : w = b := hbu w ⟨⟨h'.le,h''⟩,
          hm.of_subset fun x hx ↦ (by linarith [hx.1] : (0:ℝ) ≤ x)⟩
      exact hwb ▸ mem_insert_of_mem _ (mem_singleton _)
    · exact (((large_strict_anti hd') hd'.2 (hd'.2.trans h''.le) h'').not_ge
        (hm (by norm_num : (333:ℝ) ∈ Ici 0))).elim
  · intro hw
    rcases mem_insert_iff.mp hw with rfl | hr
    · exact ⟨ha.1,hmax⟩
    · have he := mem_singleton_iff.mp hr
      subst w
      exact ⟨(by norm_num : (0:ℝ) ≤ 150).trans hb.1,fun x hx ↦ (hmax hx).trans_eq hE⟩

/-- The exact two-width sample has one observation at each outlier and
19,998 observations at the center. -/
def twoWidthSample (d : ℝ) : Fin 20000 → ℝ :=
  Fin.cases (-d) (Fin.cases d (fun _ : Fin 19998 ↦ 0))

private theorem ratio_even (z k : ℝ) : ratio (-z) k = ratio z k := by
  simp only [ratio, neg_mul, cosh_neg]

private theorem density_even (a r : ℝ) (ha : 0 ≤ a) : density a (-r) 1 = density a r 1 := by
  simp only [density_ratio _ zero_lt_one ha, div_one, phi_even, ratio_even]

set_option maxRecDepth 10000 in
private theorem gain_log_equiv {d a b : ℝ} (ha : 0 ≤ a) (hb : 0 ≤ b) :
    SkewLSBhatt.likelihood (twoWidthSample d) a 0 1 ≤
      SkewLSBhatt.likelihood (twoWidthSample d) b 0 1 ↔ gain d a ≤ gain d b := by
  let x := twoWidthSample d
  let C := ∑ i, log (φ ((x i-0)/1)/1)
  have hh (t : ℝ) (ht : 0 ≤ t) :
      log (SkewLSBhatt.likelihood x t 0 1) = C + 20000 * gain d t := by
    rw [log_height x 0 zero_lt_one ht]
    unfold C
    apply congrArg (fun e : ℝ ↦ C+e)
    simp only [sub_zero,div_one]
    rw [Fin.sum_univ_succ (n := 19999),Fin.sum_univ_succ]
    change log (ratio (-d) t) + (log (ratio d t) + ∑ _ : Fin 19998, log (ratio 0 t)) =
      20000*gain d t
    simp only [ratio_even,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
    unfold gain
    ring
  rw [← log_le_log_iff (likelihood_pos x 0 zero_lt_one ha) (likelihood_pos x 0 zero_lt_one hb),
    hh a ha,hh b hb]
  constructor <;> intro h <;> linarith only [h]

private theorem exact_two_widths :
    dStar ∈ Ioo 332 333 ∧
    ∃ a ∈ Ioo (0:ℝ) 1, ∃ b ∈ Ioc (150:ℝ) 333,
      {w ∈ Ici (0:ℝ) | IsMaxOn (fun r ↦ SkewLSBhatt.likelihood
        (twoWidthSample dStar) r 0 1) (Ici 0) w} = {a,b} := by
  obtain ⟨a,ha,b,hb,he⟩ := two_gain_widths
  refine ⟨dStar_crosses.1,a,ha,b,hb,?_⟩
  rw [← he]
  ext w
  constructor
  · rintro ⟨hw,hm⟩
    exact ⟨hw,fun x hx ↦ (gain_log_equiv hx hw).mp (hm hx)⟩
  · rintro ⟨hw,hm⟩
    exact ⟨hw,fun x hx ↦ (gain_log_equiv hx hw).mpr (hm hx)⟩

set_option maxRecDepth 10000 in
private theorem symmetric_location {d a : ℝ} (ha : 0 ≤ a) :
    ∃! m, IsMaxOn (fun u ↦ SkewLSBhatt.likelihood (twoWidthSample d) a u 1) univ m ∧ m = 0 := by
  obtain ⟨m,hm,hu⟩ := LocScaleBhatt.held_width_scale_existsUnique (by decide : 0 < 20000)
    (twoWidthSample d) ha zero_lt_one
  let L (m : ℝ) := SkewLSBhatt.likelihood (twoWidthSample d) a m 1
  have href (m : ℝ) : L (-m) = L m := by
    have h (u : ℝ) :
        L u = density a (-d-u) 1 * (density a (d-u) 1 * (density a (-u) 1)^19998) := by
      change (∏ i, density a (twoWidthSample d i-u) 1) = _
      rw [Fin.prod_univ_succ, Fin.prod_univ_succ]
      change density a (-d-u) 1 * (density a (d-u) 1 * ∏ _ : Fin 19998, density a (0-u) 1) = _
      simp
    rw [h,h,show -d- -m = -(d-m) by ring, show d- -m = -(-d-m) by ring,
      density_even _ _ ha,density_even _ _ ha,density_even _ _ ha]
    ring
  have hm' : IsMaxOn L univ (-m) := by
    intro u _
    rw [href]
    exact hm (mem_univ u)
  have hm0 : m = 0 := by linarith only [hu (-m) hm']
  exact ⟨m,⟨hm,hm0⟩,fun _ hp ↦ hp.2.trans hm0.symm⟩

private theorem exact_two_widths_free_center :
    dStar ∈ Ioo 332 333 ∧
    ∃ a ∈ Ioo (0:ℝ) 1, ∃ b ∈ Ioc (150:ℝ) 333,
      let S := Ici (0:ℝ) ×ˢ (univ : Set ℝ)
      let L := fun p : ℝ × ℝ ↦ SkewLSBhatt.likelihood (twoWidthSample dStar) p.1 p.2 1
      {p ∈ S | IsMaxOn L S p} = {(a,0),(b,0)} := by
  obtain ⟨hd,a,ha,b,hb,he⟩ := exact_two_widths
  refine ⟨hd,a,ha,b,hb,?_⟩
  intro S L
  let Lc (w : ℝ) := L (w,0)
  have hLoc (w : ℝ) (hw : 0 ≤ w) :
      IsMaxOn (fun m ↦ L (w,m)) univ 0 := by
    obtain ⟨m,hm,_⟩ := symmetric_location (d := dStar) hw
    rw [hm.2] at *
    exact hm.1
  ext p
  rcases p with ⟨w,m⟩
  constructor
  · rintro ⟨hp,hm⟩
    obtain ⟨c,hcm,hcu⟩ := LocScaleBhatt.held_width_scale_existsUnique (by decide : 0 < 20000)
      (twoWidthSample dStar) hp.1 zero_lt_one
    have hmc : IsMaxOn (fun u ↦ L (w,u)) univ m := fun u _ ↦
      hm (show (w,u) ∈ S from ⟨hp.1,mem_univ _⟩)
    have h0 : m = 0 := (hcu _ hmc).trans (hcu 0 (hLoc w hp.1)).symm
    subst m
    have hW : w ∈ {t ∈ Ici (0:ℝ) | IsMaxOn Lc (Ici 0) t} :=
      ⟨hp.1,fun t ht ↦ hm (show (t,0) ∈ S from ⟨ht,mem_univ _⟩)⟩
    change w ∈ _ at hW
    rw [show {t ∈ Ici (0:ℝ) | IsMaxOn Lc (Ici 0) t} = {a,b} from he] at hW
    rcases mem_insert_iff.mp hW with rfl | hh
    · exact mem_insert _ _
    · rw [mem_singleton_iff.mp hh]
      exact mem_insert_of_mem _ (mem_singleton _)
  · intro hp
    have hM : (a,0) ∈ S ∧ (b,0) ∈ S :=
      ⟨⟨ha.1.le,mem_univ _⟩,⟨(by norm_num : (0:ℝ) ≤ 150).trans hb.1.le,mem_univ _⟩⟩
    have h (t : ℝ) (ht : t ∈ ({a,b} : Set ℝ)) (ht' : (t,0) ∈ S) :
        IsMaxOn L S (t,0) := by
      have hm : IsMaxOn Lc (Ici 0) t := by
        rw [← he] at ht
        exact ht.2
      rintro ⟨u,z⟩ hu
      exact ((hLoc u hu.1) (mem_univ z)).trans (hm hu.1)
    rcases mem_insert_iff.mp hp with hp | hp
    · injection hp with hw hm
      subst w
      subst m
      exact ⟨hM.1,h a (mem_insert _ _) hM.1⟩
    · have hp' := mem_singleton_iff.mp hp
      injection hp' with hw hm
      subst w
      subst m
      exact ⟨hM.2,h b (mem_insert_of_mem _ (mem_singleton _)) hM.2⟩

/-- The held-center, held-scale atlas row joins the pinned a.e. result,
the pointwise normal test, and the exact two-width example. -/
theorem held_mu_sigma {n k : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (v : Fin k → ℕ) (y : Fin k → ℝ) (m : ℝ) {s : ℝ} (hs : 0 < s) :
    let W := Fin.append v w
    let z := fun x ↦ AE5Lomax.expanded W (Fin.append y x)
    let N := Fintype.card (Σ i, Fin (W i))
    let S := Ici (0:ℝ)
    let L := fun x a ↦ SkewLSBhatt.likelihood (z x) a m s
    (∀ x, ∃ a ∈ S, IsMaxOn (L x) S a) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume, (∃ i, x i ≠ m) → ∃! a, a ∈ S ∧ IsMaxOn (L x) S a) ∧
    (∀ x, (∀ j, z x j = m) → {a ∈ S | IsMaxOn (L x) S a} = {0}) ∧
    (∀ x, (IsMaxOn (L x) S 0 ↔ (∑ i, (z x i-m)^2) ≤ N*s^2) ∧
      ((∑ i, (z x i-m)^2) ≤ N*s^2 → {a ∈ S | IsMaxOn (L x) S a} = {0})) ∧
    (dStar ∈ Ioo 332 333 ∧
    ∃ a ∈ Ioo (0:ℝ) 1, ∃ b ∈ Ioc (150:ℝ) 333,
      {t ∈ Ici (0:ℝ) | IsMaxOn (fun r ↦ SkewLSBhatt.likelihood
        (twoWidthSample dStar) r 0 1) (Ici 0) t} = {a,b}) := by
  intro W z N S L
  obtain ⟨he,ha,hc⟩ := AE9Bhatt.held_mu_sigma w hw hn v y m hs
  have hN : 0 < N := by
    let i : Fin n := ⟨0,hn⟩
    exact Fintype.card_pos_iff.mpr ⟨⟨Fin.natAdd k i, ⟨0,by simpa [W] using hw i⟩⟩⟩
  exact ⟨he,ha,hc,fun x ↦ held_mu_sigma_normal_iff hN (z x) m hs,exact_two_widths⟩

/-- The held-scale atlas row joins a.e. uniqueness, the exact centered
normal test, and the two positive-width co-winners at the source sample. -/
theorem held_sigma {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    {s : ℝ} (hs : 0 < s) :
    let S := Ici (0:ℝ) ×ˢ (univ ×ˢ ({s} : Set ℝ))
    let L := fun (x : Fin n → ℝ) (p : ℝ × ℝ × ℝ) ↦
      SkewLSBhatt.likelihood (AE5Lomax.expanded w x) p.1 p.2.1 p.2.2
    (∀ x, ∃ p ∈ S, IsMaxOn (L x) S p) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume, ∃! p, p ∈ S ∧ IsMaxOn (L x) S p) ∧
    (∀ {N : ℕ} (hN : 0 < N) (x : Fin N → ℝ),
      let b := (∑ i, x i)/N
      let T := Ici (0:ℝ) ×ˢ (univ : Set ℝ)
      let J := fun p : ℝ × ℝ ↦ SkewLSBhatt.likelihood x p.1 p.2 s
      ((∃ m, IsMaxOn J T (0,m)) ↔ (∑ i, (x i-b)^2) ≤ N*s^2) ∧
      ((∑ i, (x i-b)^2) ≤ N*s^2 → {p ∈ T | IsMaxOn J T p} = {(0,b)})) ∧
    (dStar ∈ Ioo 332 333 ∧
      ∃ a ∈ Ioo (0:ℝ) 1, ∃ b ∈ Ioc (150:ℝ) 333,
        let T := Ici (0:ℝ) ×ˢ (univ : Set ℝ)
        let J := fun p : ℝ × ℝ ↦ SkewLSBhatt.likelihood (twoWidthSample dStar) p.1 p.2 1
        {p ∈ T | IsMaxOn J T p} = {(a,0),(b,0)}) := by
  intro S L
  obtain ⟨he,ha⟩ := AE9Bhatt.held_sigma w hw hn hs
  exact ⟨he,ha,fun hN x ↦ held_sigma_normal_iff hN x hs,exact_two_widths_free_center⟩

/-! ## Bounds for the normal and positive-width crossing -/

private def uniformMGF (y : ℝ) := ∫ t in (0:ℝ)..1, cosh (y*t)

private theorem uniformMGF_pos (y : ℝ) : 0 < uniformMGF y := by
  refine intervalIntegral.integral_pos zero_lt_one (by fun_prop) (fun t _ ↦ (cosh_pos _).le) ?_
  exact ⟨0,⟨le_rfl,zero_le_one⟩, cosh_pos _⟩

private theorem uniformMGF_eq {y : ℝ} (hy : y ≠ 0) : uniformMGF y = sinh y/y := by
  have hd (t : ℝ) : HasDerivAt (fun x ↦ sinh (y*x)/y) (cosh (y*t)) t := by
    convert (((hasDerivAt_id t).const_mul y).sinh.div_const y) using 1
    · rfl
    · simp only [id_eq]
      field_simp
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt (a := 0) (b := 1) (fun t _ ↦ hd t)
    (by apply Continuous.intervalIntegrable; fun_prop)
  simpa [uniformMGF] using h

private theorem factorial_bound (j : ℕ) : (6:ℕ)^j * j.factorial ≤ (2*j+1).factorial := by
  induction j with
  | zero => decide
  | succ j hj =>
    have he : 2*(j+1)+1 = (2*j+1)+1+1 := by omega
    rw [he, Nat.factorial_succ, Nat.factorial_succ, pow_succ, Nat.factorial_succ]
    have h : 6*(j+1) ≤ ((2*j+1)+1+1)*((2*j+1)+1) := by nlinarith
    calc
      _ = (6*(j+1))*((6:ℕ)^j*j.factorial) := by ring
      _ ≤ (((2*j+1)+1+1)*((2*j+1)+1))*(2*j+1).factorial := Nat.mul_le_mul h hj
      _ = _ := by ring

private theorem uniformMGF_fourth (y : ℝ) :
    uniformMGF y + y^4/180 ≤ exp (y^2/6) := by
  rcases eq_or_ne y 0 with rfl | hy
  · simp [uniformMGF]
  let a (j : ℕ) : ℝ := y^(2*j)/((2*j+1).factorial:ℝ)
  let b (j : ℕ) : ℝ := (y^2/6)^j/(j.factorial:ℝ)
  have ha : HasSum a (uniformMGF y) := by
    rw [uniformMGF_eq hy]
    convert (Real.hasSum_sinh y).div_const y using 1
    funext j
    unfold a
    rw [pow_succ]
    field_simp
  have hb : HasSum b (exp (y^2/6)) := by
    rw [Real.exp_eq_exp_ℝ]
    exact NormedSpace.expSeries_div_hasSum_exp (y^2/6)
  have hcomp (j : ℕ) : a j ≤ b j := by
    have hf : (6:ℝ)^j*(j.factorial:ℝ) ≤ ((2*j+1).factorial:ℝ) := by exact_mod_cast factorial_bound j
    have he : b j = y^(2*j)/((6:ℝ)^j*(j.factorial:ℝ)) := by unfold b; rw [div_pow, ← pow_mul, div_div]
    rw [he]
    unfold a
    apply div_le_div_of_nonneg_left (by rw [mul_comm 2 j, pow_mul]; positivity)
      (by positivity) hf
  have hs : Summable (fun j ↦ b j-a j) := hb.summable.sub ha.summable
  have hsum := hs.sum_le_tsum ({2} : Finset ℕ) (fun j _ ↦ sub_nonneg.mpr (hcomp j))
  rw [Finset.sum_singleton, hb.summable.tsum_sub ha.summable, hb.tsum_eq, ha.tsum_eq] at hsum
  have hh : b 2-a 2 = y^4/180 := by norm_num [a,b,Nat.factorial]; ring
  linarith only [hsum,hh]

private theorem uniform_log_bound (y : ℝ) :
    log (uniformMGF y) ≤ y^2/6 - y^4*exp (-(y^2/6))/180 := by
  have hp := uniformMGF_pos y
  have ht := log_le_sub_one_of_pos (div_pos hp (exp_pos (y^2/6)))
  rw [log_div hp.ne' (exp_pos _).ne',log_exp] at ht
  have hb := div_le_div_of_nonneg_right
    (show uniformMGF y ≤ exp (y^2/6)-y^4/180 by linarith [uniformMGF_fourth y])
    (exp_pos (y^2/6)).le
  rw [sub_div, div_self (exp_pos _).ne', div_eq_mul_inv (_/180), ← exp_neg] at hb
  linarith only [ht,hb]

private theorem uniform_log_small {y : ℝ} (hy : 0 ≤ y) (h1 : y ≤ 1) :
    log (uniformMGF y) ≤ y^2/6 - y^4/216 := by
  have hs : y^2 ≤ 1 := by simpa using pow_le_pow_left₀ hy h1 2
  have he : 5/6 ≤ exp (-(y^2/6)) := by linarith [add_one_le_exp (-(y^2/6))]
  have hh := mul_le_mul_of_nonneg_left he (show 0 ≤ y^4 by positivity)
  linarith only [uniform_log_bound y,hh]

private theorem uniform_log_seventy_two {y : ℝ} (hy : 0 ≤ y) (h72 : y ≤ 72) :
    log (uniformMGF y) ≤ y^2/6-y^4/150000 := by
  by_cases h6 : y ≤ 6
  · have hs6 := pow_le_pow_left₀ hy h6 2
    have ht : (1:ℝ)/729 < exp (-(y^2/6)) := by
      have hE : exp (y^2/6) < 729 := by
        refine (exp_le_exp.mpr (show y^2/6 ≤ 6 by linarith)).trans_lt ?_
        simpa only [← exp_nat_mul, Nat.cast_ofNat, mul_one, show (3:ℝ)^6 = 729 by norm_num] using
          pow_lt_pow_left₀ exp_one_lt_three (exp_pos _).le (by decide : (6:ℕ) ≠ 0)
      rw [exp_neg, inv_eq_one_div]
      exact one_div_lt_one_div_of_lt (exp_pos _) hE
    have he := mul_le_mul_of_nonneg_left ht.le (show 0 ≤ y^4 by positivity)
    linarith only [uniform_log_bound y,he,show 0 ≤ y^4 by positivity]
  have hy6 : 6 < y := lt_of_not_ge h6
  have hy0 : 0 < y := by linarith
  have hE : log (uniformMGF y) < y-log (2*y) := by
    have h := log_lt_log (uniformMGF_pos y)
      (show uniformMGF y < exp y/(2*y) by
        rw [uniformMGF_eq hy0.ne',sinh_eq]
        apply (div_lt_div_iff₀ hy0 (mul_pos two_pos hy0)).mpr
        nlinarith only [mul_pos (exp_pos (-y)) hy0])
    rwa [log_div (exp_pos _).ne' (mul_pos two_pos hy0).ne',log_exp] at h
  rcases le_or_gt y 12 with h | h
  · have hq : y ≤ y^2/6 := by nlinarith [mul_nonneg hy (sub_nonneg.mpr hy6.le)]
    have hlog : 1 < log (2*y) :=
      (lt_log_iff_exp_lt (by positivity)).mpr (by linarith [exp_one_lt_three])
    have h4 : y^4 ≤ (12:ℝ)^4 := pow_le_pow_left₀ hy h 4
    linarith only [hE,hq,hlog,h4]
  · have hq : y ≤ y^2/12 := by nlinarith [mul_nonneg hy (sub_nonneg.mpr h.le)]
    have hl : 0 ≤ log (2*y) := log_nonneg (by linarith)
    have hsq := pow_le_pow_left₀ hy h72 2
    have hh := mul_le_mul_of_nonneg_left hsq (sq_nonneg y)
    nlinarith only [hE,hq,hl,hh,sq_nonneg y]

private theorem central_monotone {a b : ℝ} (ha : 0 ≤ a) (hab : a ≤ b) :
    log (ratio 0 b) ≤ log (ratio 0 a) := by
  apply log_le_log (ratio_pos 0 b)
  unfold ratio
  simp only [zero_mul,cosh_zero,mul_one]
  have h (k : ℝ) : Continuous (fun t ↦ weight (k*t)) :=
    weight_cont.comp (continuous_id.const_mul k)
  apply intervalIntegral.integral_mono_on zero_le_one ((h b).intervalIntegrable 0 1)
    ((h a).intervalIntegrable 0 1)
  intro t ht
  have hs := pow_le_pow_left₀ (mul_nonneg ha ht.1) (mul_le_mul_of_nonneg_right hab ht.1) 2
  exact exp_le_exp.mpr (by linarith)

private theorem tilted_to_uniform {d k : ℝ} (hd : 0 ≤ d) (hk : 0 ≤ k) :
    log (ratio d k) ≤ log (ratio 0 k) + log (uniformMGF (d*k)) := by
  let C := ratio 0 k
  let w (t : ℝ) := weight (k*t)
  let f (t : ℝ) := cosh ((d*k)*t)
  have hC : (∫ t in (0:ℝ)..1, w t) = C := by simp [C,ratio,w]
  have hwc : Continuous w := weight_cont.comp (continuous_id.const_mul k)
  have hfc : Continuous f := by unfold f; fun_prop
  have hA : AntitoneOn w (Icc (0:ℝ) 1) := by
    intro a ha b hb hab
    have h := pow_le_pow_left₀ (mul_nonneg hk ha.1) (mul_le_mul_of_nonneg_left hab hk) 2
    exact exp_le_exp.mpr (by linarith)
  have hM : MonotoneOn f (Icc (0:ℝ) 1) := by
    intro a ha b hb hab
    have h := mul_nonneg hd hk
    exact cosh_strictMonoOn.monotoneOn (mul_nonneg h ha.1) (mul_nonneg h hb.1)
      (mul_le_mul_of_nonneg_left hab h)
  have hC' : C ∈ Icc (w 1) (w 0) := by
    rw [← hC]
    constructor
    · have h := intervalIntegral.integral_mono_on (μ := volume) (f := fun _ ↦ w 1) zero_le_one
        intervalIntegrable_const (hwc.intervalIntegrable 0 1)
        (fun t ht ↦ hA ht (by norm_num) ht.2)
      simpa using h
    · have h := intervalIntegral.integral_mono_on (μ := volume) (g := fun _ ↦ w 0) zero_le_one
        (hwc.intervalIntegrable 0 1) intervalIntegrable_const
        (fun t ht ↦ hA (by norm_num) ht ht.1)
      simpa using h
  obtain ⟨c,hc,he⟩ := intermediate_value_Icc' zero_le_one hwc.continuousOn hC'
  have hB (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) : (w t-C)*(f t-f c) ≤ 0 := by
    rw [← he]
    rcases le_total t c with h | h
    · exact mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr (hA ht hc h))
        (sub_nonpos.mpr (hM ht hc h))
    · exact mul_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr (hA hc ht h))
        (sub_nonneg.mpr (hM hc ht h))
  have hn : (∫ t in (0:ℝ)..1, (w t-C)*(f t-f c)) ≤ (∫ _ in (0:ℝ)..1, (0:ℝ)) :=
    intervalIntegral.integral_mono_on (μ := volume) (g := fun _ ↦ (0:ℝ)) zero_le_one
    (((hwc.sub continuous_const).mul (hfc.sub continuous_const)).intervalIntegrable 0 1)
      intervalIntegrable_const hB
  have hi (t : ℝ) : (w t-C)*(f t-f c) = (w t*f t-C*f t)-f c*(w t-C) := by ring
  simp_rw [hi] at hn
  have hI : IntervalIntegrable (fun t ↦ w t*f t-C*f t) volume 0 1 :=
    ((hwc.mul hfc).sub (hfc.const_mul C)).intervalIntegrable 0 1
  have hJ : IntervalIntegrable (fun t ↦ f c*(w t-C)) volume 0 1 :=
    ((hwc.sub continuous_const).const_mul (f c)).intervalIntegrable 0 1
  rw [intervalIntegral.integral_sub hI hJ] at hn
  have h0 : (∫ t in (0:ℝ)..1, f c*(w t-C)) = 0 := by
    rw [intervalIntegral.integral_const_mul,
      intervalIntegral.integral_sub (hwc.intervalIntegrable 0 1) intervalIntegrable_const, hC]
    simp
  have h₁ : (∫ t in (0:ℝ)..1, w t*f t-C*f t) =
      (∫ t in (0:ℝ)..1, w t*f t) - C*(∫ t in (0:ℝ)..1, f t) := by
    rw [intervalIntegral.integral_sub (μ := volume) (f := fun t ↦ w t*f t)
      (g := fun t ↦ C*f t) ((hwc.mul hfc).intervalIntegrable 0 1)
      ((hfc.const_mul C).intervalIntegrable 0 1), intervalIntegral.integral_const_mul]
  rw [h₁,h0,sub_zero,intervalIntegral.integral_zero,sub_nonpos] at hn
  have hr : ratio d k = ∫ t in (0:ℝ)..1, w t*f t := by
    apply intervalIntegral.integral_congr
    intro t _
    dsimp [w,f]
    rw [mul_assoc]
  have hle : ratio d k ≤ C*uniformMGF (d*k) := hr ▸ hn
  have h := log_le_log (ratio_pos d k) hle
  rwa [log_mul (ratio_pos 0 k).ne' (uniformMGF_pos _).ne'] at h

private theorem precision_profile_bound {b k : ℝ} (hb : 0 < b) (hk : k ∈ Icc 0 1) :
    log b+(1-b^2)/2+(b^2-1)*k^2/6 ≤ k^4/24 := by
  let x := k^2/3
  have hk2 : k^2 ≤ 1 := by simpa using pow_le_pow_left₀ hk.1 hk.2 2
  have hx : x ∈ Icc (0:ℝ) (1/3) := ⟨by positivity,by unfold x; linarith⟩
  let F (t : ℝ) := (3/4)*t^2 + log (1-t) + t
  have hd (t : ℝ) (ht : t ∈ Icc (0:ℝ) (1/3)) :
      HasDerivAt F ((3/2)*t-(1/(1-t))+1) t := by
    have ht0 : 1-t ≠ 0 := by linarith [ht.2]
    let h := hasDerivAt_id t
    convert ((((h.pow 2).const_mul (3/4)).add ((h.const_sub 1).log ht0)).add h) using 1
    · rfl
    · simp only [id_eq,Pi.pow_apply]; ring
  have hM : MonotoneOn F (Icc (0:ℝ) (1/3)) := by
    apply monotoneOn_of_deriv_nonneg (convex_Icc _ _)
      (fun t ht ↦ (hd t ht).continuousAt.continuousWithinAt)
      (fun t ht ↦ (hd t (interior_subset ht)).differentiableAt.differentiableWithinAt)
    intro t ht
    have hh := interior_subset ht
    rw [(hd t hh).deriv]
    have h := show 0 < 1-t by linarith [hh.2]
    apply nonneg_of_mul_nonneg_left _ h
    have he : (1-t)*(1/(1-t)) = 1 := by field_simp
    nlinarith only [he,mul_nonneg hh.1 (show 0 ≤ 1/2-3*t/2 by linarith [hh.2])]
  have hF := hM (by norm_num : (0:ℝ) ∈ Icc 0 (1/3)) hx hx.1
  have hF0 : F 0 = 0 := by simp [F]
  rw [hF0] at hF
  have ht : log ((1-x)*b^2) ≤ (1-x)*b^2-1 :=
    log_le_sub_one_of_pos (mul_pos (by linarith [hx.2]) (sq_pos_of_pos hb))
  rw [log_mul (by linarith [hx.2]) (by positivity),log_pow] at ht
  unfold F at hF
  change 0 ≤ 3/4*x^2+log (1-x)+x at hF
  have he : x^2 = k^4/9 := by unfold x; ring
  have hxe : x = k^2/3 := rfl
  rw [hxe] at ht
  rw [he,hxe] at hF
  linarith only [hF,ht]
  
private def outlierFraction : ℝ := 1/1048576

@[no_expose] def seamVariance (t : ℝ) : ℝ := 1+(1-outlierFraction)*t^2

private def seamNormal (t : ℝ) : ℝ := -log (sqrt (2*π)*sqrt (seamVariance t))-1/2

private def seamHeight (t a s : ℝ) : ℝ :=
  (1-outlierFraction)*log (density a t s) + outlierFraction*log (density a 1024 s)

private def seamGain (t k b : ℝ) : ℝ :=
  log b+(1-b^2)/2 +
    (1-outlierFraction)*log (ratio (b*t/sqrt (seamVariance t)) k) +
    outlierFraction*log (ratio (b*1024/sqrt (seamVariance t)) k)

private theorem seam_variance_pos (t : ℝ) : 0 < seamVariance t := by
  unfold seamVariance outlierFraction
  positivity

private theorem seam_variance_lo (t : ℝ) : 1 ≤ seamVariance t := by
  unfold seamVariance outlierFraction
  nlinarith only [sq_nonneg t]

private theorem seam_variance_hi {t : ℝ} (ht : t ∈ Icc (0:ℝ) 10) :
    seamVariance t ≤ 101 := by
  have hs := pow_le_pow_left₀ ht.1 ht.2 2
  unfold seamVariance outlierFraction
  linarith only [hs]

private theorem seam_height_gain (t : ℝ) {k b : ℝ} (hk : 0 ≤ k) (hb : 0 < b) :
    let s := sqrt (seamVariance t)/b
    seamHeight t (k*s) s - seamNormal t = seamGain t k b := by
  intro s
  have hv := seam_variance_pos t
  have hs : 0 < s := div_pos (sqrt_pos.mpr hv) hb
  have hD (r : ℝ) : log (density (k*s) r s) =
      -log (sqrt (2*π)*s) -(r/s)^2/2+log (ratio (r/s) k) := by
    rw [density_ratio r hs (mul_nonneg hk hs.le), mul_div_cancel_right₀ _ hs.ne',
      log_mul (div_pos (phi_pos _) hs).ne' (ratio_pos _ _).ne',
      phi_formula, log_div (by positivity) hs.ne',
      log_mul (by positivity) (exp_pos _).ne',log_exp,one_div,log_inv,
      log_mul (by positivity) hs.ne']
    ring
  have hrs (r : ℝ) : r/s = b*r/sqrt (seamVariance t) := by unfold s; field_simp <;> ring
  have hq : (1-outlierFraction)*(b*t/sqrt (seamVariance t))^2 +
      outlierFraction*(b*1024/sqrt (seamVariance t))^2 = b^2 := by
    simp_rw [div_pow, sq_sqrt hv.le]
    field_simp [hv.ne']
    unfold seamVariance outlierFraction
    ring
  have hl : log (sqrt (2*π)*s) =
      log (sqrt (2*π)*sqrt (seamVariance t))-log b := by
    unfold s
    rw [← mul_div_assoc, log_div (by positivity) hb.ne']
  unfold seamHeight seamNormal seamGain
  rw [hD,hD,hrs,hrs,hl]
  unfold outlierFraction at hq ⊢
  linarith only [hq]

private def clippedGain (t : ℝ) (p : ℝ × ℝ) : ℝ := seamGain t p.1 (max p.2 (1/2))

private theorem continuous_seamGain :
    Continuous fun p : ℝ × (ℝ × ℝ) ↦ clippedGain p.1 p.2 := by
  have hR : Continuous (Function.uncurry ratio) := by
    unfold ratio
    apply intervalIntegral.continuous_parametric_intervalIntegral_of_continuous'
    unfold Function.uncurry weight
    fun_prop
  have h1 : Continuous (fun p : ℝ × (ℝ × ℝ) ↦ sqrt (seamVariance p.1)) := by
    unfold seamVariance
    fun_prop
  have hn (p : ℝ × (ℝ × ℝ)) : sqrt (seamVariance p.1) ≠ 0 :=
    (sqrt_pos.mpr (seam_variance_pos p.1)).ne'
  let B (p : ℝ × (ℝ × ℝ)) := max p.2.2 (1/2)
  have hB : Continuous B := continuous_snd.snd.max continuous_const
  have C (f : ℝ → ℝ) (hf : Continuous f) :
      Continuous (fun p : ℝ × (ℝ × ℝ) ↦ log (ratio (B p*f p.1/sqrt (seamVariance p.1)) p.2.1)) := by
    apply Continuous.log _ (fun _ ↦ (ratio_pos _ _).ne')
    exact hR.comp (((hB.mul (hf.comp continuous_fst)).div h1 hn).prodMk continuous_snd.fst)
  have hBpos (p : ℝ × (ℝ × ℝ)) : 0 < B p :=
    (show (0:ℝ) < 1/2 by norm_num).trans_le (le_max_right _ _)
  exact ((hB.log (fun p ↦ (hBpos p).ne')).add
    ((continuous_const.sub (hB.pow 2)).div_const 2) |>.add
    ((C id continuous_id).const_mul _)).add ((C (fun _ ↦ 1024) continuous_const).const_mul _)

private theorem density_average (r : ℝ) {a s : ℝ} (ha : 0 ≤ a) (hs : 0 < s) :
    density a r s =
      ∫ t in (0:ℝ)..1, (φ ((r+a*t)/s)+φ ((r-a*t)/s))/(2*s) := by
  rw [density_ratio r hs ha,ratio,← intervalIntegral.integral_const_mul]
  apply intervalIntegral.integral_congr
  intro t _
  simp only [weight,cosh_eq]
  have hplus : -(((r+a*t)/s)^2/2) =
      -((r/s)^2/2)-((a/s*t)^2/2)-(r/s*(a/s*t)) := by field_simp; ring
  have hminus : -(((r-a*t)/s)^2/2) =
      -((r/s)^2/2)-((a/s*t)^2/2)+(r/s*(a/s*t)) := by field_simp; ring
  rw [phi_formula,phi_formula,phi_formula,hplus,hminus]
  simp only [sub_eq_add_neg,exp_add]
  ring

private theorem density_peak (r : ℝ) {a s : ℝ} (ha : 0 ≤ a) (hs : 0 < s) :
    density a r s ≤ φ 0/s := by
  rw [density_average r ha hs]
  have h (x : ℝ) : φ x ≤ φ 0 := by
    rw [phi_formula,phi_formula]
    simp only [zero_pow (by decide : 2 ≠ 0),zero_div,neg_zero,exp_zero,mul_one]
    exact mul_le_of_le_one_right (by positivity) (exp_le_one_iff.mpr (neg_nonpos.mpr (by positivity)))
  have hφ : Continuous φ := continuous_iff_continuousAt.mpr fun x ↦ (phi_hasDerivAt x).continuousAt
  let F (t : ℝ) := (φ ((r+a*t)/s)+φ ((r-a*t)/s))/(2*s)
  have hc : Continuous F := by
    unfold F
    exact ((hφ.comp (by fun_prop)).add (hφ.comp (by fun_prop))).div_const _
  have h := intervalIntegral.integral_mono_on (μ := volume) (f := F) (g := fun _ ↦ φ 0/s) zero_le_one
    (hc.intervalIntegrable 0 1) intervalIntegrable_const (by
      intro t _
      unfold F
      apply (div_le_iff₀ (mul_pos two_pos hs)).mpr
      have he : (φ 0/s)*(2*s) = 2*φ 0 := by field_simp <;> ring
      rw [he]
      linarith [h ((r+a*t)/s),h ((r-a*t)/s)])
  simpa only [F,intervalIntegral.integral_const,sub_zero,one_smul] using h

private theorem density_gap {r d a s : ℝ} (ha : 0 ≤ a) (hs : 0 < s)
    (hd : 0 ≤ d) (hr : a+d ≤ r) : density a r s ≤ φ (d/s)/s := by
  rw [density_average r ha hs]
  have hφ : Continuous φ := continuous_iff_continuousAt.mpr fun x ↦ (phi_hasDerivAt x).continuousAt
  let F (t : ℝ) := (φ ((r+a*t)/s)+φ ((r-a*t)/s))/(2*s)
  have hc : Continuous F := by
    unfold F
    exact ((hφ.comp (by fun_prop)).add (hφ.comp (by fun_prop))).div_const _
  have h := intervalIntegral.integral_mono_on (μ := volume) (f := F) (g := fun _ ↦ φ (d/s)/s) zero_le_one
    (hc.intervalIntegrable 0 1) intervalIntegrable_const (by
      intro t ht
      have h₁ : d ≤ r+a*t := by linarith only [mul_nonneg ha ht.1, hr,ha]
      have h₂ : d ≤ r-a*t := by linarith only [mul_le_of_le_one_right ha ht.2,hr]
      have fh (u : ℝ) (hu : d ≤ u) : φ (u/s) ≤ φ (d/s) := by
        have hs' := pow_le_pow_left₀ (div_nonneg hd hs.le) (div_le_div_of_nonneg_right hu hs.le) 2
        rw [phi_formula,phi_formula]
        exact mul_le_mul_of_nonneg_left (exp_le_exp.mpr (by linarith only [hs'])) (by positivity)
      unfold F
      apply (div_le_iff₀ (mul_pos two_pos hs)).mpr
      have he : φ (d/s)/s*(2*s) = 2*φ (d/s) := by field_simp <;> ring
      rw [he]
      linarith [fh _ h₁,fh _ h₂])
  simpa only [F,intervalIntegral.integral_const,sub_zero,one_smul] using h

private theorem normal_peak_bounds {t : ℝ} (ht : t ∈ Icc (0:ℝ) 10) :
    (sqrt (2*π)*sqrt (seamVariance t))*exp (1/2) < 64 ∧
    ((sqrt (2*π)*sqrt (seamVariance 0))*exp (1/2) < 5) := by
  have e2 : exp (1/2)^2 = exp 1 := by rw [← exp_nat_mul]; norm_num
  have he : exp (1/2) < 7/4 := by
    have h := exp_one_lt_three
    rw [← e2] at h
    nlinarith [exp_pos (1/2)]
  have hs : sqrt (seamVariance t) < 11 := by
    apply (sqrt_lt' (by norm_num)).mpr
    linarith only [seam_variance_hi ht]
  have h0 : sqrt (seamVariance 0) = 1 := by simp [seamVariance]
  have hT (x y : ℝ) (hx : 0 < x) (hx' : x ≤ y) :
      (sqrt (2*π)*x)*exp (1/2) ≤ ((251/100)*y)*(7/4) := by
    have hy : 0 ≤ y := hx.le.trans hx'
    apply mul_le_mul (mul_le_mul root_two_pi_bounds.2.le hx' hx.le (by norm_num)) he.le
      (exp_pos _).le
    positivity
  refine ⟨(hT _ 11 (sqrt_pos.mpr (seam_variance_pos t)) hs.le).trans_lt (by norm_num),?_⟩
  rw [h0]
  exact (hT 1 1 one_pos le_rfl).trans_lt (by norm_num)

private theorem seam_competitor_bounds {t k b : ℝ} (ht : t ∈ Icc (0:ℝ) 10)
    (hk : 0 ≤ k) (hb : 0 < b) (hg : 0 ≤ seamGain t k b) :
    1/2 < b ∧ b < 400 ∧ k < 12800 ∧
      (t = 0 → b < 3 ∧ k < 15/2) := by
  let v := sqrt (seamVariance t)
  let s := v/b
  let a := k*s
  have hv : 0 < v := sqrt_pos.mpr (seam_variance_pos t)
  have hs : 0 < s := div_pos hv hb
  have ha : 0 ≤ a := mul_nonneg hk hs.le
  have hα : 0 ≤ outlierFraction := by norm_num [outlierFraction]
  have hβ : 0 ≤ 1-outlierFraction := by norm_num [outlierFraction]
  have hdp (r : ℝ) : 0 < density a r s := by
    rw [density_ratio r hs ha]
    exact mul_pos (div_pos (phi_pos _) hs) (ratio_pos _ _)
  have hg0 : seamNormal t ≤ seamHeight t a s := by
    have hh := seam_height_gain t hk hb
    change seamHeight t a s - seamNormal t = seamGain t k b at hh
    linarith only [hh,hg]
  have hsBound : seamGain t k b ≤ log b+1/2 := by
    have h₁ := log_le_log (hdp t) (density_peak t ha hs)
    have h₂ := log_le_log (hdp 1024) (density_peak 1024 ha hs)
    have he : log (φ 0/s) - seamNormal t = log b+1/2 := by
      rw [phi_formula]
      simp only [zero_pow (by decide : (2:ℕ) ≠ 0),zero_div,neg_zero,exp_zero,mul_one]
      rw [log_div (by positivity) hs.ne', one_div, log_inv]
      unfold seamNormal s
      change -log (sqrt (2*π))-log (v/b)-(-log (sqrt (2*π)*v)-1/2) = _
      rw [log_div hv.ne' hb.ne',log_mul (by positivity) hv.ne']
      ring
    rw [← seam_height_gain t hk hb]
    change seamHeight t a s - seamNormal t ≤ _
    unfold seamHeight outlierFraction at *
    linarith only [h₁,h₂,he]
  have hb₀ : (1/2:ℝ) < b := by
    by_contra! hh
    have h := log_le_log hb hh
    have h2 := le_log_one_add_of_nonneg (show (0:ℝ) ≤ 1 by norm_num)
    norm_num at h2
    rw [one_div,log_inv] at h
    linarith only [h,h2,hsBound,hg]
  have wbound (A : ℝ) (hA : 0 < A) (h : (sqrt (2*π)*v)*exp (1/2) < 2*A) : a < A := by
    by_contra! he
    have ha0 := hA.trans_le he
    have hD (r : ℝ) : log (density a r s) ≤ -log (2*A) := by
      have he' : density a r s ≤ (1/(2*a)) := by
        simp only [density, if_neg ha0.ne']
        apply div_le_div_of_nonneg_right _ (by positivity)
        linarith only [cdf_lt_one ((r+a)/s), cdf_pos ((r-a)/s)]
      have ht := log_le_log (hdp r) (he'.trans
        (one_div_le_one_div_of_le (mul_pos two_pos hA) (by linarith)))
      rwa [one_div, log_inv] at ht
    have hh := log_lt_log (show 0 < (sqrt (2*π)*v)*exp (1/2) by positivity) h
    rw [log_mul (by positivity) (exp_pos _).ne',log_exp] at hh
    have hn : seamNormal t > -log (2*A) := by
      unfold seamNormal
      change _ < -log (sqrt (2*π)*v)-1/2
      linarith only [hh]
    unfold seamHeight outlierFraction at hg0
    linarith only [hg0,hn,hD t,hD 1024]
  have ha32 : a < 32 := wbound 32 (by norm_num) (by
    convert (normal_peak_bounds ht).1 using 1 <;> norm_num)
  have gap_bound (d : ℝ) (hd : 0 ≤ d) (hgap : a+d ≤ 1024) :
      seamGain t k b ≤ log b+1/2-outlierFraction*(d/s)^2/2 := by
    have h₁ := log_le_log (hdp t) (density_peak t ha hs)
    have h₂ := log_le_log (hdp 1024) (density_gap ha hs hd hgap)
    have he (z : ℝ) :
        log (φ (z/s)/s) - seamNormal t = log b+1/2-(z/s)^2/2 := by
      rw [phi_formula,log_div (by positivity) hs.ne',
        log_mul (by positivity) (exp_pos _).ne',log_exp,one_div,log_inv]
      unfold seamNormal s
      change -log (sqrt (2*π)) - (z / (v/b))^2 / 2 - log (v/b) -
        (-log (sqrt (2*π)*v)-1/2) = _
      rw [log_div hv.ne' hb.ne',log_mul (by positivity) hv.ne']
      ring
    have h0 := he 0
    simp only [zero_div,zero_pow (by decide : (2:ℕ) ≠ 0),zero_div,sub_zero] at h0
    have hE : seamHeight t a s - seamNormal t = seamGain t k b :=
      seam_height_gain t hk hb
    unfold seamHeight at hE
    unfold outlierFraction at hE ⊢
    linarith only [h₁,h₂,h0,he d,hE]
  have hb4 : b < 400 := by
    by_contra! h4
    have hf := gap_bound 992 (by norm_num) (by linarith only [ha32])
    have hV : v^2 ≤ 101 := by
      unfold v
      rw [sq_sqrt (seam_variance_pos t).le]
      exact seam_variance_hi ht
    have hG : b^2/300 ≤ outlierFraction*(992/s)^2/2 := by
      unfold s
      rw [show 992/(v/b) = (992/v)*b by field_simp]
      have hb2 : (1/300:ℝ) ≤ outlierFraction*(992/v)^2/2 := by
        rw [div_pow]
        unfold outlierFraction
        field_simp [(sq_pos_of_pos hv).ne']
        linarith only [hV]
      have he := mul_le_mul_of_nonneg_right hb2 (sq_nonneg b)
      rw [mul_pow]
      nlinarith only [he]
    have hD : b ≤ b^2/300 := by nlinarith [mul_nonneg hb.le (show 0 ≤ b-300 by linarith)]
    linarith only [hf,hG,hD,hg,log_le_sub_one_of_pos hb]
  have hv1 : 1 ≤ v := by
    unfold v
    exact (le_sqrt (by norm_num) (seam_variance_pos t).le).2
      (by simpa using seam_variance_lo t)
  have hK : k < 12800 := by
    have h := mul_lt_mul_of_pos_right ha32 hb
    have he : a*b = k*v := by unfold a s; field_simp
    have he' : k ≤ k*v := by simpa using mul_le_mul_of_nonneg_left hv1 hk
    rw [he] at h
    linarith only [h,he',hb4]
  refine ⟨hb₀,hb4,hK,?_⟩
  intro h
  subst t
  have ha25 : a < 5/2 := wbound (5/2) (by norm_num) (by
    convert (normal_peak_bounds (show (0:ℝ) ∈ Icc 0 10 by norm_num)).2 using 1 <;> norm_num)
  have hv0 : v = 1 := by simp [v,seamVariance]
  have hf := gap_bound (9216/10) (by norm_num) (by linarith only [ha25])
  have he : ((9216/10:ℝ)/s)^2 = ((9216/10)*b)^2 := by
    unfold s; rw [hv0]; field_simp
  rw [he] at hf
  unfold outlierFraction at hf
  have hb3 : b < 3 := by
    by_contra! hh
    have hq : b ≤ (81/200)*b^2 := by
      nlinarith [mul_nonneg hb.le (show 0 ≤ (81/200)*b-1 by linarith only [hh])]
    linarith only [hf,hq,hg,log_le_sub_one_of_pos hb]
  refine ⟨hb3,?_⟩
  have h := mul_lt_mul_of_pos_right ha25 hb
  have he : a*b = k := by unfold a s; rw [hv0]; field_simp
  rw [he] at h
  linarith only [h,hb3]

private theorem uniform_log_linear {y : ℝ} (hy : 0 ≤ y) : log (uniformMGF y) ≤ y := by
  apply (log_le_iff_le_exp (uniformMGF_pos _)).mpr
  unfold uniformMGF
  have h := intervalIntegral.integral_mono_on (μ := volume)
    (f := fun t : ℝ ↦ cosh (y*t)) (g := fun _ ↦ exp y) zero_le_one
    (by apply Continuous.intervalIntegrable; fun_prop) intervalIntegrable_const (by
      intro t ht
      have h₁ : y*t ≤ y := mul_le_of_le_one_right hy ht.2
      have h₂ : -(y*t) ≤ y := by linarith only [mul_nonneg hy ht.1,hy]
      rw [cosh_eq]
      linarith only [exp_le_exp.mpr h₁, exp_le_exp.mpr h₂])
  simpa using h

private theorem sparse_anchor {k b : ℝ} (hk : 0 < k) (hb : 0 < b) :
    seamGain 0 k b < 0 := by
  by_contra! hg
  obtain ⟨hb₀,_,_,hs⟩ := seam_competitor_bounds (show (0:ℝ) ∈ Icc 0 10 by norm_num) hk.le hb hg
  obtain ⟨hb3,hk7⟩ := hs rfl
  let y := b*1024*k
  have hy : 0 < y := by unfold y; positivity
  have hC := tilted_to_uniform (show 0 ≤ b*1024 by positivity) hk.le
  have hform : seamGain 0 k b ≤ log b+(1-b^2)/2+log (ratio 0 k)+
      outlierFraction*log (uniformMGF y) := by
    have he : seamGain 0 k b = log b+(1-b^2)/2 +
        (1-outlierFraction)*log (ratio 0 k)+outlierFraction*log (ratio (b*1024) k) := by
      simp [seamGain,seamVariance]
    rw [he]
    unfold y outlierFraction
    linarith only [hC]
  have hN : log b+(1-b^2)/2 ≤ 0 := by nlinarith [log_le_sub_one_of_pos hb,sq_nonneg (b-1)]
  have hk1 : k < 1 := by
    by_contra! hh
    have hc := (central_monotone (show (0:ℝ) ≤ 1 by norm_num) hh).trans
      (central_upper (show (1:ℝ) ∈ Icc 0 1 by norm_num))
    have hyp : y ≤ 23040 := by
      unfold y
      nlinarith only [mul_le_mul hb3.le hk7.le hk.le (by norm_num : (0:ℝ) ≤ 3)]
    have hUL := uniform_log_linear hy.le
    unfold outlierFraction at hform
    linarith only [hform,hN,hc,hUL,hyp,hg]
  have hU := uniform_log_linear hy.le
  have hc := central_upper ⟨hk.le,hk1.le⟩
  have hkS : k ≤ 24/1024 := by
    have h := mul_le_mul_of_nonneg_right hb3.le hk.le
    have he : (1/8:ℝ)*k^2 ≤ (3/1024)*k := by
      unfold y at hU hform
      unfold outlierFraction at hform
      linarith only [hN,hform,hU,h,hg,hc]
    apply (le_of_mul_le_mul_right _ hk)
    nlinarith only [he]
  have hy72 : y ≤ 72 := by
    unfold y
    nlinarith only [mul_le_mul hb3.le hkS hk.le (by norm_num : (0:ℝ) ≤ 3)]
  have hU' := uniform_log_seventy_two hy.le hy72
  have hp := precision_profile_bound hb ⟨hk.le,hk1.le⟩
  have hC' := central_quadratic_upper k
  have hW : outlierFraction * y^2 = b^2*k^2 := by unfold outlierFraction y; ring
  have h4 : (65536:ℝ)*k^4 ≤ outlierFraction*y^4 := by
    have hh := pow_le_pow_left₀ (by norm_num : (0:ℝ) ≤ 1/2) hb₀.le 4
    have he := mul_le_mul_of_nonneg_right hh (show 0 ≤ k^4 by positivity)
    unfold outlierFraction y
    nlinarith only [he]
  have hg' : seamGain 0 k b ≤ k^4/24+k^4/40-(65536:ℝ)*k^4/150000 := by
    have hu := mul_le_mul_of_nonneg_left hU' (show 0 ≤ outlierFraction by norm_num [outlierFraction])
    change outlierFraction*log (uniformMGF y) ≤ _ at hu
    have he : outlierFraction*(y^2/6-y^4/150000) =
        (b^2*k^2)/6-outlierFraction*y^4/150000 := by
      rw [mul_sub,← mul_div_assoc,← mul_div_assoc,hW]
    rw [he] at hu
    linarith only [hp,hC',hu,h4,hform]
  nlinarith only [hg',hg,pow_pos hk 4]

private def normalCollar : ℝ := 1/(400*1024)

private theorem seam_collar {t k b : ℝ} (ht : t ∈ Icc (0:ℝ) 10)
    (hk : 0 < k) (hkd : k ≤ normalCollar) (hb : 0 < b) :
    seamGain t k b < 0 := by
  by_contra! hg
  obtain ⟨_,hb4,_,_⟩ := seam_competitor_bounds ht hk.le hb hg
  let v := sqrt (seamVariance t)
  let x := b*t/v
  let y := b*1024/v
  have hv : 0 < v := sqrt_pos.mpr (seam_variance_pos t)
  have hv1 : 1 ≤ v := by
    exact (le_sqrt (by norm_num) (seam_variance_pos t).le).2 (by simpa using seam_variance_lo t)
  have hv11 : v ≤ 11 := by
    apply (sqrt_le_iff).mpr
    exact ⟨by norm_num,(seam_variance_hi ht).trans (by norm_num)⟩
  have hx : 0 ≤ x := div_nonneg (mul_nonneg hb.le ht.1) hv.le
  have hy : 0 ≤ y := by unfold y; positivity
  have hxy : x ≤ y := by
    apply div_le_div_of_nonneg_right _ hv.le
    exact mul_le_mul_of_nonneg_left (ht.2.trans (by norm_num)) hb.le
  have hY : y ≤ 400*1024 := by
    apply (div_le_iff₀ hv).mpr
    nlinarith only [hb4,hv1]
  have hYk : y*k ≤ 1 := by
    have h := mul_le_mul hY hkd hk.le (by norm_num : (0:ℝ) ≤ 400*1024)
    norm_num [normalCollar] at h
    exact h
  have hXk : x*k ≤ 1 := (mul_le_mul_of_nonneg_right hxy hk.le).trans hYk
  have hK : k ∈ Icc (0:ℝ) 1 := ⟨hk.le,hkd.trans (by norm_num [normalCollar])⟩
  have hT : (1-outlierFraction)*x^2+outlierFraction*y^2 = b^2 := by
    unfold x y
    simp_rw [div_pow, ← mul_div_assoc, ← add_div]
    dsimp [v]
    rw [sq_sqrt (seam_variance_pos t).le]
    field_simp [(seam_variance_pos t).ne']
    unfold seamVariance outlierFraction
    ring
  have hR (z : ℝ) (hz : 0 ≤ z) (hz' : z*k ≤ 1) :
      log (ratio z k) ≤ log (ratio 0 k)+(z*k)^2/6-(z*k)^4/216 := by
    linarith only [tilted_to_uniform hz hk.le,uniform_log_small (mul_nonneg hz hk.le) hz']
  have hR₁ := hR x hx hXk
  have hR₂ := hR y hy hYk
  have he₁ := mul_le_mul_of_nonneg_left hR₁ (show 0 ≤ 1-outlierFraction by norm_num [outlierFraction])
  have he₂ := mul_le_mul_of_nonneg_left hR₂ (show 0 ≤ outlierFraction by norm_num [outlierFraction])
  have hG : seamGain t k b ≤ log b+(1-b^2)/2+(b^2-1)*k^2/6+k^4/40 -
      outlierFraction*(y*k)^4/216 := by
    have hB : (1-outlierFraction)*(x*k)^2 + outlierFraction*(y*k)^2 = b^2*k^2 := by
      have eq := congrArg (fun z : ℝ ↦ z*k^2) hT
      simpa only [mul_pow,add_mul,mul_assoc] using eq
    have hnon := mul_nonneg (show 0 ≤ 1-outlierFraction by norm_num [outlierFraction])
      (show 0 ≤ (x*k)^4 by positivity)
    have hC := central_quadratic_upper k
    change log b+(1-b^2)/2+(1-outlierFraction)*log (ratio x k) +
      outlierFraction*log (ratio y k) ≤ _
    linarith only [he₁,he₂,hB,hC,hnon]
  rcases le_or_gt b (3/4) with hb' | hb'
  · have hq : (b-1)^2 ≥ 1/16 := by nlinarith [mul_nonneg (show 0 ≤ 3/4-b by linarith) (show 0 ≤ 5/4-b by linarith)]
    have hA : (b^2-1)*k^2 ≤ 0 := mul_nonpos_of_nonpos_of_nonneg
      (sub_nonpos.mpr (by simpa using pow_le_pow_left₀ hb.le (hb'.trans (by norm_num : (3/4:ℝ) ≤ 1)) 2))
      (sq_nonneg k)
    have h4 : k^4 ≤ 1 := by simpa using pow_le_pow_left₀ hk.le hK.2 4
    have h₄ := mul_nonneg (show 0 ≤ outlierFraction by norm_num [outlierFraction])
      (show 0 ≤ (y*k)^4 by positivity)
    nlinarith only [hG,log_le_sub_one_of_pos hb,hg,hq,hA,h4,h₄]
  · have hyBound : (768/11:ℝ) ≤ y := by
      apply (le_div_iff₀ hv).mpr
      have h := mul_le_mul_of_nonneg_left hv11 (show (0:ℝ) ≤ 768/11 by norm_num)
      linarith only [h,hb']
    have h4 := pow_le_pow_left₀ (by norm_num : (0:ℝ) ≤ 768/11) hyBound 4
    have hE : (20:ℝ) ≤ outlierFraction*y^4 := by unfold outlierFraction; linarith only [h4]
    have hh := mul_le_mul_of_nonneg_right hE (show 0 ≤ k^4 by positivity)
    have hp := precision_profile_bound hb hK
    rw [mul_assoc,← mul_pow] at hh
    nlinarith only [hG,hp,hh,hg,pow_pos hk 4]

private theorem seam_right_anchor : seamNormal 10 < seamHeight 10 12 2 := by
  have ht : tail 1 < 1/5 := by
    have hM : millsBound 1 < 3/4 := by
      unfold millsBound
      have hh := (sqrt_lt' (show (0:ℝ) < 7/4 by norm_num)).mpr (by norm_num : (1:ℝ)^2+2 < (7/4)^2)
      linarith only [hh]
    have hp : φ 1 ≤ 4/15 := by
      rw [phi_formula,one_pow,exp_neg,← div_eq_mul_inv]
      have he : 3/2 ≤ exp (1/2) := by linarith [add_one_le_exp (1/2:ℝ)]
      have hF : 1/sqrt (2*π) ≤ 2/5 :=
        (div_le_iff₀ (by positivity)).mpr (by linarith [root_two_pi_bounds.1])
      exact (div_le_div_of_nonneg_right hF (exp_pos _).le).trans
        (by apply (div_le_iff₀ (exp_pos _)).mpr; linarith only [he])
    exact (mills_upper (show (0:ℝ) ≤ 1 by norm_num)).trans_lt
      (calc
        _ < (3/4)*φ 1 := mul_lt_mul_of_pos_right hM (phi_pos _)
        _ ≤ (3/4)*(4/15) := mul_le_mul_of_nonneg_left hp (by norm_num)
        _ = _ := by norm_num)
  have h11 : tail 11 < 1/20 := by
    have h := tail_exp_bound (show (0:ℝ) ≤ 11 by norm_num)
    rw [exp_neg] at h
    have hh : (10:ℝ) < exp ((11:ℝ)^2/2) := by linarith [add_one_le_exp ((11:ℝ)^2/2)]
    exact h.trans_lt (by
      have hh' := (inv_lt_inv₀ (exp_pos ((11:ℝ)^2/2))
        (show (0:ℝ) < 10 by norm_num)).mpr hh
      change (exp ((11:ℝ)^2/2))⁻¹ / 2 < (1:ℝ)/20
      rw [show (1:ℝ)/20 = (10:ℝ)⁻¹/2 by norm_num]
      exact div_lt_div_of_pos_right hh' two_pos)
  have hD : (1/32:ℝ) < density 12 10 2 := by
    simp only [density,show (12:ℝ) ≠ 0 by norm_num,if_false]
    rw [show ((10+12)/2:ℝ) = 11 by norm_num, show ((10-12)/2:ℝ) = -1 by norm_num, show (2*12:ℝ) = 24 by norm_num]
    have he : Φ 11 = 1-tail 11 := by unfold tail; rw [cdf_reflect]; ring
    rw [he]
    change 1/32 < (1-tail 11-tail 1)/24
    linarith only [ht,h11]
  have hE : φ 507/24 ≤ density 12 1024 2 := by
    simp only [density,show (12:ℝ) ≠ 0 by norm_num,if_false]
    rw [show ((1024+12)/2:ℝ) = 518 by norm_num, show ((1024-12)/2:ℝ) = 506 by norm_num, show (2*12:ℝ) = 24 by norm_num]
    apply div_le_div_of_nonneg_right _ (by norm_num)
    have hh := interval_lower (l := 506) (h := 518) (w := 1)
      (by norm_num) (by norm_num) (by norm_num)
    rw [one_mul,show (506:ℝ)+1 = 507 by norm_num] at hh
    exact hh
  have h2 : log (density 12 1024 2) > -log 32-507^2/2-1 := by
    have hh := log_le_log (div_pos (phi_pos 507) (by norm_num : (0:ℝ) < 24)) hE
    rw [log_div (phi_pos _).ne' (by norm_num),phi_formula,log_mul (by positivity) (exp_pos _).ne',
      log_exp,one_div,log_inv] at hh
    have hrad : log (sqrt (2*π)) < 1 :=
      (log_lt_iff_lt_exp (by positivity)).mpr (by linarith [root_two_pi_bounds.2,exp_one_gt_d9])
    have hlog := log_lt_log (by norm_num : (0:ℝ) < 24) (by norm_num : (24:ℝ) < 32)
    linarith only [hh,hrad,hlog]
  have h1 : -log 32 < log (density 12 10 2) := by
    have h := log_lt_log (by norm_num : (0:ℝ) < 1/32) hD
    rwa [one_div,log_inv] at h
  have hlow : -log 32-1/8 < seamHeight 10 12 2 := by
    unfold seamHeight outlierFraction
    linarith only [h1,h2]
  have v10 : 100 < seamVariance 10 := by norm_num [seamVariance,outlierFraction]
  have v10' : 10 < sqrt (seamVariance 10) := by
    exact (lt_sqrt (by norm_num)).mpr (by linarith only [v10])
  have hExp2 : exp (1/2)^2 = exp 1 := by rw [← exp_nat_mul]; norm_num
  have he : (8/5:ℝ) < exp (1/2) := by
    have h := exp_one_gt_d9
    rw [← hExp2] at h
    nlinarith [exp_pos (1/2)]
  have hN : seamNormal 10 < -log 40 := by
    have hP : (40:ℝ) < (sqrt (2*π)*sqrt (seamVariance 10))*exp (1/2) := by
      calc
        (40:ℝ) = ((5/2)*10)*(8/5) := by norm_num
        _ < (sqrt (2*π)*10)*(8/5) :=
          mul_lt_mul_of_pos_right (mul_lt_mul_of_pos_right root_two_pi_bounds.1 (by norm_num))
            (by norm_num)
        _ ≤ _ := mul_le_mul (mul_le_mul_of_nonneg_left v10'.le (by positivity)) he.le
          (by norm_num) (by positivity)
    have h := log_lt_log (by norm_num : (0:ℝ) < 40) hP
    rw [log_mul (by positivity) (exp_pos _).ne',log_exp] at h
    unfold seamNormal
    linarith only [h]
  have hZ : -log 40 < -log 32-1/8 := by
    have hExp : exp (1/8) ≤ 8/7 := by
      have h := add_one_le_exp (-(1/8:ℝ))
      rw [exp_neg,inv_eq_one_div] at h
      apply (le_div_iff₀ (by norm_num : (0:ℝ) < 7)).mpr
      have hh := (le_div_iff₀ (exp_pos (1/8))).mp h
      linarith only [hh]
    have h := log_lt_log (show 0 < 32*exp (1/8) by positivity)
      (show 32*exp (1/8) < 40 by linarith only [hExp])
    rw [log_mul (by norm_num) (exp_pos _).ne', log_exp] at h
    linarith only [h]
  exact hN.trans (hZ.trans hlow)

/-! ## The first normal-height crossing -/

private def seamBox : Set (ℝ × ℝ) :=
  Icc normalCollar 12800 ×ˢ Icc (1/2) 400

private def seamProfile (t : ℝ) := sSup (clippedGain t '' seamBox)

/-- The first zero of the positive-width excess over the normal branch.
The compact box keeps every positive-width parameter that can match
the normal value on the source interval. -/
@[no_expose] def tN : ℝ := sInf {t ∈ Icc (0:ℝ) 10 | seamProfile t = 0}

private theorem seamBox_compact : IsCompact seamBox := isCompact_Icc.prod isCompact_Icc

private theorem seamBox_nonempty : seamBox.Nonempty :=
  ⟨(1,1),⟨by norm_num [normalCollar],by norm_num⟩,by norm_num⟩

private theorem clipped_at_box (t : ℝ) {p : ℝ × ℝ} (hp : p ∈ seamBox) :
    clippedGain t p = seamGain t p.1 p.2 := by
  unfold clippedGain
  rw [max_eq_left hp.2.1]

private theorem seamBox_cover {t k b : ℝ} (ht : t ∈ Icc (0:ℝ) 10)
    (hk : 0 < k) (hb : 0 < b) (h : 0 ≤ seamGain t k b) : (k,b) ∈ seamBox := by
  obtain ⟨hb₂,hb₄,hk',_⟩ := seam_competitor_bounds ht hk.le hb h
  have hk0 : normalCollar ≤ k := by
    by_contra! hk0
    exact (seam_collar ht hk hk0.le hb).not_ge h
  exact ⟨⟨hk0,hk'.le⟩,⟨hb₂.le,hb₄.le⟩⟩

private theorem seam_attained (t : ℝ) :
    ∃ p ∈ seamBox, IsMaxOn (clippedGain t) seamBox p ∧ seamProfile t = clippedGain t p := by
  have hf : Continuous (fun q : ℝ × ℝ ↦ (t,q)) := continuous_const.prodMk continuous_id
  have hc : Continuous (clippedGain t) := by
    change Continuous ((fun p : ℝ × (ℝ × ℝ) ↦ clippedGain p.1 p.2) ∘ (fun q : ℝ × ℝ ↦ (t,q)))
    exact continuous_seamGain.comp hf
  obtain ⟨p,hp,hm⟩ := seamBox_compact.exists_isMaxOn seamBox_nonempty hc.continuousOn
  exact ⟨p,hp,hm,(hm.isLUB hp).csSup_eq (Set.Nonempty.image _ seamBox_nonempty)⟩

private theorem tN_crosses : tN ∈ Ioo (0:ℝ) 10 ∧ seamProfile tN = 0 := by
  have ha : seamProfile 0 < 0 := by
    obtain ⟨p,hp,_,he⟩ := seam_attained 0
    rw [he,clipped_at_box 0 hp]
    exact sparse_anchor ((show 0 < normalCollar by norm_num [normalCollar]).trans_le hp.1.1)
      ((by norm_num : (0:ℝ) < 1/2).trans_le hp.2.1)
  have hb : 0 < seamProfile 10 := by
    let b := sqrt (seamVariance 10)/2
    have hb : 0 < b := by unfold b; positivity [seam_variance_pos 10]
    have hg : seamGain 10 6 b = seamHeight 10 12 2 - seamNormal 10 := by
      have he : sqrt (seamVariance 10)/b = 2 := by unfold b; field_simp [(sqrt_pos.mpr (seam_variance_pos 10)).ne']
      have h := seam_height_gain 10 (show (0:ℝ) ≤ 6 by norm_num) hb
      dsimp only at h
      rw [he,show (6:ℝ)*2 = 12 by norm_num] at h
      exact h.symm
    have hp : 0 < seamGain 10 6 b := hg ▸ sub_pos.mpr seam_right_anchor
    have hc := seamBox_cover (by norm_num) (by norm_num) hb hp.le
    obtain ⟨q,hq,hm,he⟩ := seam_attained 10
    exact hp.trans_le (by rw [he, ← clipped_at_box 10 hc]; exact hm hc)
  have hc : Continuous seamProfile := seamBox_compact.continuous_sSup continuous_seamGain
  let E := {t ∈ Icc (0:ℝ) 10 | seamProfile t = 0}
  have hclosed : IsClosed E := isClosed_Icc.inter (isClosed_eq hc continuous_const)
  have hne : E.Nonempty := by
    obtain ⟨t,ht,he⟩ := intermediate_value_Icc (by norm_num : (0:ℝ) ≤ 10)
      hc.continuousOn ⟨ha.le,hb.le⟩
    exact ⟨t,ht,he⟩
  have hB : BddBelow E := ⟨0,fun t ht ↦ ht.1.1⟩
  have hleast := hclosed.isLeast_csInf hne hB
  have h : tN ∈ E := hleast.1
  refine ⟨⟨lt_of_le_of_ne h.1.1 ?_,lt_of_le_of_ne h.1.2 ?_⟩,h.2⟩
  · intro e
    apply ha.ne
    have heq : seamProfile tN = 0 := h.2
    rwa [← e] at heq
  · intro e
    apply hb.ne'
    have heq : seamProfile tN = 0 := h.2
    rwa [e] at heq

private theorem seam_witness :
    ∃ k > 0, ∃ b > 0, seamGain tN k b = 0 ∧
      ∀ j ≥ 0, ∀ c > 0, seamGain tN j c ≤ 0 := by
  obtain ⟨p,hp,hm,he⟩ := seam_attained tN
  have hpEq : seamGain tN p.1 p.2 = 0 := by
    rw [← clipped_at_box tN hp,← he,tN_crosses.2]
  have ht : tN ∈ Icc 0 10 := ⟨tN_crosses.1.1.le,tN_crosses.1.2.le⟩
  have hk0 := (show 0 < normalCollar by norm_num [normalCollar]).trans_le hp.1.1
  have hb0 := (show (0:ℝ) < 1/2 by norm_num).trans_le hp.2.1
  refine ⟨p.1,hk0,p.2,hb0,hpEq,?_⟩
  intro j hj c hc
  rcases hj.eq_or_lt with he' | hj'
  · subst j
    simp only [seamGain,ratio_zero,log_one,mul_zero,add_zero]
    nlinarith only [log_le_sub_one_of_pos hc,sq_nonneg (c-1)]
  · by_contra! H
    have h := seamBox_cover ht hj' hc H.le
    have he : clippedGain tN (j,c) ≤ clippedGain tN p := hm h
    rw [clipped_at_box _ h,clipped_at_box _ hp,hpEq] at he
    exact H.not_ge he

def seamCounts (i : Fin 4) : ℕ := (![1,1048575,1048575,1] : Fin 4 → ℕ) i

private def seamLevels (t : ℝ) : Fin 4 → ℝ := ![-1024,-t,t,1024]

/-- The four signed levels in the source normal-crossing experiment
expanded with their exact replicate counts. -/
@[no_expose] def seamSample (t : ℝ) := AE5Lomax.expanded seamCounts (seamLevels t)

private theorem general_density_even {a s : ℝ} (ha : 0 ≤ a) (hs : 0 < s) (d : ℝ) :
    density a (-d) s = density a d s := by
  rw [density_ratio _ hs ha,density_ratio _ hs ha,neg_div,phi_even,ratio_even]

private theorem seam_sample_log (t m : ℝ) {a s : ℝ} (ha : 0 ≤ a) (hs : 0 < s) :
    log (SkewLSBhatt.likelihood (seamSample t) a m s) =
      log (density a (-1024-m) s) + 1048575*log (density a (-t-m) s) +
      1048575*log (density a (t-m) s) + log (density a (1024-m) s) := by
  change log (∏ i, density a (seamSample t i-m) s) = _
  have hdp (r : ℝ) : 0 < density a r s := by
    rw [density_ratio r hs ha]
    exact mul_pos (div_pos (phi_pos _) hs) (ratio_pos _ _)
  rw [Real.log_prod (fun _ _ ↦ (hdp _).ne')]
  unfold seamSample
  rw [AE6Counts.sum_expanded seamCounts (seamLevels t) (fun x ↦ log (density a (x-m) s))]
  norm_num [seamCounts,seamLevels,Fin.sum_univ_succ]
  ring

private theorem seam_sample_center (t : ℝ) {a s : ℝ} (ha : 0 ≤ a) (hs : 0 < s) :
    IsMaxOn (fun m ↦ SkewLSBhatt.likelihood (seamSample t) a m s) univ 0 := by
  have hw : ∀ i, 0 < seamCounts i := by intro i; fin_cases i <;> norm_num [seamCounts]
  have hn := AE6Counts.expanded_card_pos hw (by decide : 0 < 4)
  obtain ⟨m,hm,hu⟩ := LocScaleBhatt.held_width_scale_existsUnique hn (seamSample t) ha hs
  let L (b : ℝ) := SkewLSBhatt.likelihood (seamSample t) a b s
  have hR (b : ℝ) : L (-b) = L b := by
    apply (Real.log_injOn_pos (likelihood_pos (seamSample t) (-b) hs ha)
      (likelihood_pos (seamSample t) b hs ha))
    change log (SkewLSBhatt.likelihood (seamSample t) a (-b) s) = _
    rw [seam_sample_log t (-b) ha hs,seam_sample_log t b ha hs]
    rw [show -1024- -b = -(1024-b) by ring,show -t- -b = -(t-b) by ring,
      show t- -b = -(-t-b) by ring,show 1024- -b = -(-1024-b) by ring]
    simp only [general_density_even ha hs]
    ring
  have hm' : IsMaxOn L univ (-m) := fun b _ ↦ by rw [hR]; exact hm (mem_univ b)
  have h0 : m = 0 := by linarith only [hu (-m) hm']
  simpa only [h0] using hm

private theorem seam_sample_centered_log (t : ℝ) {a s : ℝ} (ha : 0 ≤ a) (hs : 0 < s) :
    log (SkewLSBhatt.likelihood (seamSample t) a 0 s) = 2097152*seamHeight t a s := by
  rw [seam_sample_log t 0 ha hs]
  simp only [sub_zero,general_density_even ha hs]
  unfold seamHeight outlierFraction
  ring

private theorem seam_joint_witness :
    tN ∈ Ioo (0:ℝ) 10 ∧
    ∃ a > 0, ∃ s > 0,
      let D := Ici (0:ℝ) ×ˢ ((univ : Set ℝ) ×ˢ Ioi 0)
      let L := fun p : ℝ × ℝ × ℝ ↦ SkewLSBhatt.likelihood (seamSample tN) p.1 p.2.1 p.2.2
      IsMaxOn L D (0,0,sqrt (seamVariance tN)) ∧ IsMaxOn L D (a,0,s) := by
  obtain ⟨k,hk,b,hb,hE,hmax⟩ := seam_witness
  let v := sqrt (seamVariance tN)
  let s := v/b
  have hv : 0 < v := sqrt_pos.mpr (seam_variance_pos _)
  have hs : 0 < s := div_pos hv hb
  let a := k*s
  have ha : 0 < a := mul_pos hk hs
  have hW : seamHeight tN a s = seamNormal tN := by
    have h := seam_height_gain tN hk.le hb
    dsimp only at h
    change seamHeight tN a s - seamNormal tN = _ at h
    linarith only [h,hE]
  have hN : seamHeight tN 0 v = seamNormal tN := by
    have h := seam_height_gain tN (k := 0) (b := 1) le_rfl zero_lt_one
    dsimp only at h
    simp [seamGain,ratio_zero] at h
    exact sub_eq_zero.mp h
  have hpoint (w : ℝ) (hw : 0 ≤ w) (u : ℝ) (hu : 0 < u) :
      seamHeight tN w u ≤ seamNormal tN := by
    have h := seam_height_gain tN (div_nonneg hw hu.le) (div_pos hv hu)
    dsimp only at h
    have he : sqrt (seamVariance tN)/(sqrt (seamVariance tN)/u) = u := by field_simp [(sqrt_pos.mpr (seam_variance_pos tN)).ne']
    rw [he,div_mul_cancel₀ _ hu.ne'] at h
    exact sub_nonpos.mp (h.trans_le (hmax (w/u) (div_nonneg hw hu.le) (v/u) (div_pos hv hu)))
  have hc (w : ℝ) (hw : 0 ≤ w) (u : ℝ) (hu : 0 < u) :
      log (SkewLSBhatt.likelihood (seamSample tN) w 0 u) ≤ 2097152*seamNormal tN := by
    rw [seam_sample_centered_log _ hw hu]
    exact mul_le_mul_of_nonneg_left (hpoint w hw u hu) (by norm_num)
  have hmax' (w : ℝ) (hw : 0 ≤ w) (u : ℝ) (hu : 0 < u)
      (he : seamHeight tN w u = seamNormal tN) :
      IsMaxOn (fun p : ℝ × ℝ × ℝ ↦ SkewLSBhatt.likelihood (seamSample tN) p.1 p.2.1 p.2.2)
        (Ici (0:ℝ) ×ˢ ((univ : Set ℝ) ×ˢ Ioi 0)) (w,0,u) := by
    rintro ⟨j,m,r⟩ ⟨hj,_,hr⟩
    change SkewLSBhatt.likelihood (seamSample tN) j m r ≤
      SkewLSBhatt.likelihood (seamSample tN) w 0 u
    refine ((seam_sample_center tN hj hr) (mem_univ m)).trans ?_
    apply (log_le_log_iff (likelihood_pos _ _ hr hj) (likelihood_pos _ _ hu hw)).mp
    rw [seam_sample_centered_log _ hw hu,he]
    exact hc j hj r hr
  exact ⟨tN_crosses.1,a,ha,s,hs,hmax' 0 le_rfl v hv hN,hmax' a ha.le s hs hW⟩

/-- Generic uniqueness for seven occupied levels and the exact all-free
normal and positive-width co-winners. -/
theorem all_free {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) :
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let D := Ici (0:ℝ) ×ˢ ((univ : Set ℝ) ×ˢ Ioi 0)
      let L := fun p : ℝ × ℝ × ℝ ↦ SkewLSBhatt.likelihood
        (AE5Lomax.expanded w x) p.1 p.2.1 p.2.2
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (tN ∈ Ioo (0:ℝ) 10 ∧
      ∃ a > 0, ∃ s > 0,
        let D := Ici (0:ℝ) ×ˢ ((univ : Set ℝ) ×ˢ Ioi 0)
        let L := fun p : ℝ × ℝ × ℝ ↦ SkewLSBhatt.likelihood (seamSample tN) p.1 p.2.1 p.2.2
        IsMaxOn L D (0,0,sqrt (seamVariance tN)) ∧ IsMaxOn L D (a,0,s)) := by
  refine ⟨?_,seam_joint_witness⟩
  intro h
  filter_upwards [(AE9Bhatt.all_free w hw hn).2 h] with x hx
  exact hx.1.mpr

/-- Generic uniqueness for five occupied levels at held center and
the same exact normal and positive-width co-winners at zero center. -/
theorem held_mu {n : ℕ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n) (m : ℝ) :
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let D := Ici (0:ℝ) ×ˢ (({m} : Set ℝ) ×ˢ Ioi 0)
      let L := fun p : ℝ × ℝ × ℝ ↦ SkewLSBhatt.likelihood
        (AE5Lomax.expanded w x) p.1 p.2.1 p.2.2
      (∃ p ∈ D, IsMaxOn L D p) → ∃! p, p ∈ D ∧ IsMaxOn L D p) ∧
    (tN ∈ Ioo (0:ℝ) 10 ∧
      ∃ a > 0, ∃ s > 0,
        let D := Ici (0:ℝ) ×ˢ (({0} : Set ℝ) ×ˢ Ioi 0)
        let L := fun p : ℝ × ℝ × ℝ ↦ SkewLSBhatt.likelihood (seamSample tN) p.1 p.2.1 p.2.2
        IsMaxOn L D (0,0,sqrt (seamVariance tN)) ∧ IsMaxOn L D (a,0,s)) := by
  refine ⟨?_,?_⟩
  · intro h
    filter_upwards [(AE9Bhatt.held_mu w hw hn m).2 h] with x hx
    exact hx.1.mpr
  · obtain ⟨ht,a,ha,s,hs,hN,hS⟩ := seam_joint_witness
    exact ⟨ht,a,ha,s,hs,hN.of_subset (fun p hp ↦ ⟨hp.1,mem_univ _,hp.2.2⟩),
      hS.of_subset (fun p hp ↦ ⟨hp.1,mem_univ _,hp.2.2⟩)⟩

end

end UnivariateML.CX2BhattThreshold

end
