module

public import Mathlib.Analysis.Calculus.ParametricIntegral
public import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral

import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Analysis.PSeries
import Mathlib.MeasureTheory.Integral.DominatedConvergence
import Mathlib.MeasureTheory.Integral.Gamma
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.Push
import Mathlib.Tactic.Ring

import Mathlib.Tactic.FunProp

@[expose] public section

open Set Filter Real MeasureTheory
open scoped Topology ENNReal

namespace UnivariateML.MC2TrigammaIntegral

private noncomputable def ratio (x : ℝ) : ℝ := x / (1 - exp (-x))

private noncomputable def slope (x : ℝ) : ℝ :=
  (1 - (1 + x) * exp (-x)) / (1 - exp (-x))^2

private theorem denominator_pos {x : ℝ} (hx : 0 < x) : 0 < 1 - exp (-x) := by
  exact sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos hx))

private theorem slope_bounds {x : ℝ} (hx : 0 < x) : 0 < slope x ∧ slope x ≤ 1 := by
  have hD := denominator_pos hx
  have hE := exp_pos (-x)
  have hprod : (1+x) * exp (-x) < 1 := by
    have H := mul_lt_mul_of_pos_right (add_one_lt_exp hx.ne') hE
    rw [← exp_add, add_neg_cancel, exp_zero] at H
    simpa [add_comm] using H
  unfold slope
  refine ⟨div_pos (sub_pos.mpr hprod) (sq_pos_of_pos hD), ?_⟩
  apply (div_le_one (sq_pos_of_pos hD)).mpr
  have H := mul_le_mul_of_nonneg_right (add_one_le_exp (-x)) hE.le
  nlinarith only [H]

private theorem hasDerivAt_ratio {x : ℝ} (hx : 0 < x) :
    HasDerivAt ratio (slope x) x := by
  have he := (hasDerivAt_id x).neg.exp
  have H := (hasDerivAt_id x).div (he.const_sub 1) (denominator_pos hx).ne'
  convert H using 1
  · rfl
  · simp only [slope, Pi.neg_apply, id_eq, one_mul, mul_neg, neg_neg]
    ring

private theorem ratio_bounds {x : ℝ} (hx : 0 < x) : 0 ≤ ratio x ∧ ratio x ≤ 1+x := by
  have hD := denominator_pos hx
  refine ⟨div_nonneg hx.le hD.le, (div_le_iff₀ hD).mpr ?_⟩
  have H := mul_le_mul_of_nonneg_right (add_one_le_exp x) (exp_pos (-x)).le
  rw [← exp_add, add_neg_cancel, exp_zero] at H
  nlinarith only [H]

/-- The rescaled positive-half-line kernel for the trigamma integral has
strictly negative derivative in its scale. -/
theorem scaled_integral_deriv_neg {t : ℝ} (ht : 0 < t) :
    deriv (fun s : ℝ ↦ ∫ v in Ioi (0 : ℝ),
      exp (-v) * ((v/s) / (1-exp (-(v/s))))) t < 0 := by
  let μ := volume.restrict (Ioi (0 : ℝ))
  let F (s v : ℝ) := exp (-v) * ratio (v/s)
  let F' (s v : ℝ) := exp (-v) * slope (v/s) * (-v/s^2)
  have ha : ∀ᵐ v ∂μ, 0 < v := ae_restrict_mem measurableSet_Ioi
  have hm (s : ℝ) : AEStronglyMeasurable (F s) μ := by
    apply Measurable.aestronglyMeasurable
    unfold F ratio
    fun_prop
  have hm' (s : ℝ) : AEStronglyMeasurable (F' s) μ := by
    apply Measurable.aestronglyMeasurable
    unfold F' slope
    fun_prop
  have hE : Integrable (fun v : ℝ ↦ exp (-v)) μ := integrableOn_exp_neg_Ioi _
  have hV : Integrable (fun v : ℝ ↦ v * exp (-v)) μ := by
    simpa only [rpow_one, IntegrableOn, μ] using
      (integrableOn_rpow_mul_exp_neg_rpow (p := 1) (s := 1) (by norm_num) one_pos)
  have hF : Integrable (F t) μ := by
    apply (hE.add (hV.const_mul t⁻¹)).mono' (hm t)
    filter_upwards [ha] with v hv
    have H := ratio_bounds (div_pos hv ht)
    rw [Real.norm_eq_abs, abs_of_nonneg (mul_nonneg (exp_pos _).le H.1)]
    have Hv := mul_le_mul_of_nonneg_left H.2 (exp_pos (-v)).le
    change F t v ≤ exp (-v) + t⁻¹ * (v * exp (-v))
    dsimp [F]
    nlinarith only [Hv, show exp (-v) * (1+v/t) = exp (-v) + t⁻¹*(v*exp (-v)) by ring]
  let S := Ioi (t/2)
  have htS : S ∈ 𝓝 t := Ioi_mem_nhds (half_lt_self ht)
  have hb : ∀ᵐ v ∂μ, ∀ s ∈ S, ‖F' s v‖ ≤ (t/2)⁻¹^2 * (v * exp (-v)) := by
    filter_upwards [ha] with v hv s hs
    have hs' : t/2 < s := hs
    have hsp : 0 < s := (half_pos ht).trans hs'
    have hv' := slope_bounds (div_pos hv hsp)
    have hInv : s⁻¹^2 ≤ (t/2)⁻¹^2 :=
      pow_le_pow_left₀ (inv_nonneg.mpr hsp.le) (inv_anti₀ (half_pos ht) hs'.le) _
    have hpos : 0 ≤ exp (-v) * slope (v/s) := mul_nonneg (exp_pos _).le hv'.1.le
    change ‖exp (-v) * slope (v/s) * (-v/s^2)‖ ≤ _
    rw [Real.norm_eq_abs, abs_mul, abs_of_nonneg hpos, abs_div, abs_neg, abs_of_pos hv,
      abs_of_nonneg (sq_nonneg s)]
    rw [show v/s^2 = v * (s⁻¹)^2 by rw [div_eq_mul_inv,inv_pow]]
    calc
      _ ≤ (exp (-v) * 1) * (v * (s⁻¹)^2) := by gcongr; exact hv'.2
      _ ≤ _ := by
        rw [mul_one]
        calc
          _ = (s⁻¹)^2 * (v * exp (-v)) := by ring
          _ ≤ _ := mul_le_mul_of_nonneg_right hInv (mul_nonneg hv.le (exp_pos _).le)
  have hder : ∀ᵐ v ∂μ, ∀ s ∈ S, HasDerivAt (fun y ↦ F y v) (F' s v) s := by
    filter_upwards [ha] with v hv s hs
    have hsp : 0 < s := (half_pos ht).trans (show t/2 < s from hs)
    have H := (hasDerivAt_const s v).fun_div (hasDerivAt_id s) hsp.ne'
    have H' : HasDerivAt (fun y : ℝ ↦ v/y) (-v/s^2) s := by
      convert H using 1 <;> (try simp only [id_eq]) <;> ring
    simpa only [F, F', mul_assoc, Function.comp_apply] using
      ((hasDerivAt_ratio (div_pos hv hsp)).comp s H').const_mul (exp (-v))
  obtain ⟨hi, hd⟩ := hasDerivAt_integral_of_dominated_loc_of_deriv_le htS
    (Eventually.of_forall hm) hF (hm' t) hb (hV.const_mul ((t/2)⁻¹^2)) hder
  change deriv (fun s ↦ ∫ v, F s v ∂μ) t < 0
  rw [hd.deriv]
  have hn : ∀ᵐ v ∂μ, 0 < -F' t v := by
    filter_upwards [ha] with v hv
    have H := (slope_bounds (div_pos hv ht)).1
    dsimp [F']
    exact neg_pos.mpr (mul_neg_of_pos_of_neg (mul_pos (exp_pos _) H)
      (div_neg_of_neg_of_pos (neg_neg_of_pos hv) (sq_pos_of_pos ht)))
  have hpos : 0 < ∫ v, -F' t v ∂μ := by
    apply (integral_pos_iff_support_of_nonneg_ae (hn.mono fun _ h ↦ h.le) hi.neg).mpr
    have hfull : ∀ᵐ v ∂μ, v ∈ Function.support (fun v ↦ -F' t v) :=
      hn.mono fun _ h ↦ h.ne'
    have H : Function.support (fun v ↦ -F' t v) =ᵐ[μ] univ :=
      hfull.mono fun _ hv ↦ ⟨fun _ ↦ mem_univ _,fun _ ↦ hv⟩
    rw [measure_congr H, show μ univ = (⊤ : ℝ≥0∞) by simp [μ, Real.volume_Ioi]]
    exact by simp
  rw [integral_neg] at hpos
  linarith

/-- The convergent reciprocal-square series on the positive half-line. -/
noncomputable def trigamma (t : ℝ) : ℝ := ∑' j : ℕ, 1/(t+j)^2

theorem summable_shifted_inv_pow {q : ℝ} (hq : 0 < q) {k : ℕ} (hk : 1 < k) :
    Summable (fun j : ℕ ↦ 1 / (q+j)^k) := by
  have hs : Summable (fun j : ℕ ↦ 1 / (j : ℝ)^k) :=
    Real.summable_one_div_nat_pow.mpr hk
  rw [← summable_nat_add_iff 1]
  apply Summable.of_nonneg_of_le (fun _ ↦ by positivity) _ ((summable_nat_add_iff 1).mpr hs)
  intro j
  apply div_le_div_of_nonneg_left zero_le_one
  · positivity
  · exact pow_le_pow_left₀ (Nat.cast_nonneg _) (by linarith) _

private theorem exponential_moment {a : ℝ} (ha : 0 < a) :
    (∫ v in Ioi (0 : ℝ), v * exp (-(a*v))) = 1/a^2 := by
  have H := integral_rpow_mul_exp_neg_mul_rpow (p := 1) (q := 1) one_pos (by norm_num) ha
  have hΓ : Gamma 2 = 1 := by
    rw [show (2 : ℝ) = 1+1 by norm_num, Gamma_add_one one_ne_zero, Gamma_one, one_mul]
  rw [show -(1+1)/(1 : ℝ) = -2 by norm_num, rpow_neg ha.le, rpow_two,
    show (1+1)/(1 : ℝ) = 2 by norm_num, hΓ] at H
  simpa [rpow_one, one_div, mul_neg] using H

private theorem trigamma_integral {t : ℝ} (ht : 0 < t) :
    trigamma t = ∫ v in Ioi (0 : ℝ), v * exp (-(t*v))/(1-exp (-v)) := by
  let μ := volume.restrict (Ioi (0 : ℝ))
  let f (j : ℕ) (v : ℝ) := v * exp (-((t+j)*v))
  have hf (j : ℕ) : Integrable (f j) μ := by
    simpa only [IntegrableOn, μ, f, rpow_one, neg_mul] using
      (integrableOn_rpow_mul_exp_neg_mul_rpow (p := 1) (s := 1) (b := t+j)
        (by norm_num) one_pos (by positivity))
  have he (j : ℕ) : (∫ v, ‖f j v‖ ∂μ) = 1/(t+j)^2 := by
    rw [← exponential_moment (show 0 < t+(j : ℝ) by positivity)]
    apply integral_congr_ae
    filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with v hv
    exact abs_of_nonneg (mul_nonneg (show (0 : ℝ) ≤ v from hv.le) (exp_pos _).le)
  have hs : Summable (fun j ↦ ∫ v, ‖f j v‖ ∂μ) :=
    (summable_shifted_inv_pow ht (k := 2) (by decide)).congr (fun j ↦ (he j).symm)
  have H := integral_tsum_of_summable_integral_norm hf hs
  change (∑' j : ℕ, 1/(t+j)^2) = _
  have hA (j : ℕ) : 1/(t+j)^2 = ∫ v, f j v ∂μ :=
    (exponential_moment (show 0 < t+(j : ℝ) by positivity)).symm
  simp_rw [hA]
  rw [H]
  apply integral_congr_ae
  filter_upwards [ae_restrict_mem (μ := volume) measurableSet_Ioi] with v hv
  have hv' : 0 < v := hv
  have hE := exp_lt_one_iff.mpr (neg_neg_of_pos hv')
  have hpoint (j : ℕ) : f j v = (v * exp (-(t*v))) * (exp (-v))^j := by
    dsimp [f]
    rw [← exp_nat_mul, mul_assoc, ← exp_add]
    congr 2
    ring
  simp_rw [hpoint, tsum_mul_left, tsum_geometric_of_lt_one (exp_pos _).le hE, div_eq_mul_inv]

private theorem trigamma_scaled {t : ℝ} (ht : 0 < t) :
    t * trigamma t = ∫ v in Ioi (0 : ℝ), exp (-v) * ratio (v/t) := by
  rw [trigamma_integral ht]
  have H := integral_comp_mul_left_Ioi
    (fun v ↦ v * exp (-(t*v))/(1-exp (-v))) 0 (b := t⁻¹) (inv_pos.mpr ht)
  simp only [mul_zero, inv_inv, smul_eq_mul] at H
  rw [← H]
  congr 1
  funext v
  rw [show t*(t⁻¹*v)=v by field_simp, ratio, show t⁻¹*v = v/t by ring]
  ring

/-- The strict derivative comparison for the convergent trigamma series. -/
theorem trigamma_deriv_lt {t : ℝ} (ht : 0 < t) :
    DifferentiableAt ℝ trigamma t ∧ deriv trigamma t < -(trigamma t/t) := by
  let G := fun s : ℝ ↦ ∫ v in Ioi (0 : ℝ), exp (-v) * ratio (v/s)
  have hG : deriv G t < 0 := scaled_integral_deriv_neg ht
  have hGD := differentiableAt_of_deriv_ne_zero hG.ne
  have hEq : (fun s ↦ G s / s) =ᶠ[𝓝 t] trigamma := by
    filter_upwards [Ioi_mem_nhds ht] with s hs
    change G s / s = trigamma s
    rw [show G s = s*trigamma s from (trigamma_scaled hs).symm, mul_div_cancel_left₀ _ hs.ne']
  have hd := ((hGD.hasDerivAt).div (hasDerivAt_id t) ht.ne').congr_of_eventuallyEq hEq.symm
  refine ⟨hd.differentiableAt, ?_⟩
  rw [hd.deriv, show G t = t*trigamma t from (trigamma_scaled ht).symm]
  change (deriv G t * t - t * trigamma t * 1)/t^2 < -(trigamma t/t)
  rw [div_lt_iff₀ (sq_pos_of_pos ht)]
  field_simp
  linarith only [hG]

/-- The trigamma series strictly exceeds the matching reciprocal. -/
theorem inv_lt_trigamma {t : ℝ} (ht : 0 < t) : 1/t < trigamma t := by
  have hstep (j : ℕ) :
      1/(t+j) - 1/(t+j+1) < 1/(t+j)^2 := by
    have h : 0 < t+(j : ℝ) := by positivity
    rw [show 1/(t+j)-1/(t+j+1)=1/((t+j)*(t+j+1)) by field_simp <;> ring]
    apply div_lt_div_of_pos_left zero_lt_one (sq_pos_of_pos h)
    nlinarith only [h]
  have htel (N : ℕ) :
      (∑ j ∈ Finset.range N, (1/(t+j)-1/(t+j+1))) =
        1/t-1/(t+N) := by
    induction N with
    | zero => simp
    | succ N ih =>
      rw [Finset.sum_range_succ, ih, Nat.cast_succ]
      ring
  have hlim : Tendsto (fun N : ℕ ↦ 1/t-1/(t+N)) atTop (𝓝 (1/t)) := by
    have H : Tendsto (fun N : ℕ ↦ t+(N : ℝ)) atTop atTop :=
      tendsto_atTop_add_const_left atTop t tendsto_natCast_atTop_atTop
    simpa only [one_div, sub_zero, Function.comp_apply] using
      (tendsto_const_nhds (x := t⁻¹)).sub (tendsto_inv_atTop_zero.comp H)
  let e := 1/t^2 - (1/t - 1/(t+1))
  have he : 0 < e := by simpa [e] using hstep 0
  have hbound : ∀ᶠ N : ℕ in atTop,
      1/t-1/(t+N)+e ≤ ∑ j ∈ Finset.range N, 1/(t+j)^2 := by
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with N hN
    rw [← htel]
    have hm : 0 ∈ Finset.range N := Finset.mem_range.mpr hN
    rw [← Finset.sum_erase_add _ _ hm, ← Finset.sum_erase_add (Finset.range N)
      (fun j ↦ 1/(t+(j : ℝ))^2) hm]
    have H := Finset.sum_le_sum (s := (Finset.range N).erase 0)
      (fun j _ ↦ (hstep j).le)
    simp only [Nat.cast_zero, add_zero] at *
    dsimp [e]
    linarith
  have H := le_of_tendsto_of_tendsto (hlim.add_const e)
    (summable_shifted_inv_pow ht (k := 2) (by decide)).hasSum.tendsto_sum_nat hbound
  exact (lt_add_of_pos_right _ he).trans_le H

end UnivariateML.MC2TrigammaIntegral
end
