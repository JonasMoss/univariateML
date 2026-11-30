module

public import Mathlib.Analysis.Analytic.Order
public import Mathlib.Analysis.Calculus.ContDiff.Deriv
public import Mathlib.Analysis.Calculus.IteratedDeriv.Lemmas
public import Mathlib.Analysis.Calculus.ParametricIntegral
public import Mathlib.Analysis.SpecialFunctions.Sigmoid
import Mathlib.Analysis.Calculus.Deriv.Polynomial
import Mathlib.Analysis.Calculus.LocalExtr.Rolle
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
import Mathlib.MeasureTheory.Integral.Gamma
import Mathlib.MeasureTheory.Integral.IntegralEqImproper
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The reciprocal-shape Laplace score

The logistic Laplace transform is smooth at reciprocal shape zero. The
reflection identity for its odd part supplies a test against an analytic
data term without expanding the gamma-ratio normalizer in a Taylor series.
-/

@[expose] public section

open Set Filter MeasureTheory Real
open scoped Topology Polynomial ContDiff

namespace UnivariateML.CX2SigmoidLaplace

noncomputable section

private def logisticDeriv : ℕ → ℝ[X]
  | 0 => Polynomial.X
  | j+1 => (logisticDeriv j).derivative * Polynomial.X * (1-Polynomial.X)

private def kernel (j : ℕ) (h t : ℝ) : ℝ :=
  (exp (-t)*t^j) * (logisticDeriv j).eval (sigmoid (h*t))

private def moment (j : ℕ) (h : ℝ) : ℝ := ∫ t in Ioi (0:ℝ), kernel j h t

private theorem kernel_cont (j : ℕ) (h : ℝ) : Continuous (kernel j h) := by
  unfold kernel
  exact (continuous_exp.comp continuous_neg |>.mul (continuous_id.pow _)).mul
    ((logisticDeriv j).continuous.comp (continuous_sigmoid.comp (continuous_const.mul continuous_id)))

private theorem kernel_deriv (j : ℕ) (h t : ℝ) :
    HasDerivAt (fun z ↦ kernel j z t) (kernel (j+1) h t) h := by
  have hel := ((logisticDeriv j).hasDerivAt (sigmoid (h*t))).comp h
    ((hasDerivAt_sigmoid (h*t)).comp h ((hasDerivAt_id h).mul_const t))
  convert hel.const_mul (exp (-t)*t^j) using 1
  · rfl
  · change kernel (j+1) h t = _
    simp only [kernel,logisticDeriv,Polynomial.eval_mul,Polynomial.eval_sub,Polynomial.eval_one,
      Polynomial.eval_X,Function.comp_apply,id_eq,pow_succ]
    ring

private theorem kernel_bound (j : ℕ) :
    ∃ K : ℝ, 0 ≤ K ∧ ∀ h t : ℝ, 0 < t → ‖kernel j h t‖ ≤ K*(t^j*exp (-t)) := by
  obtain ⟨a,ha,ham⟩ := isCompact_Icc.exists_isMaxOn
    (nonempty_Icc.mpr (show (0:ℝ) ≤ 1 from zero_le_one))
    ((logisticDeriv j).continuous.norm.continuousOn)
  refine ⟨‖(logisticDeriv j).eval a‖, norm_nonneg _, ?_⟩
  intro h t ht
  unfold kernel
  rw [norm_mul, Real.norm_of_nonneg (by positivity : 0 ≤ exp (-t)*t^j)]
  have hS : sigmoid (h*t) ∈ Icc (0:ℝ) 1 := ⟨sigmoid_nonneg _,sigmoid_le_one _⟩
  have H := mul_le_mul_of_nonneg_left (ham hS) (show 0 ≤ exp (-t)*t^j by positivity)
  linarith only [H]

private theorem gamma_moment (j : ℕ) :
    IntegrableOn (fun t : ℝ ↦ t^j*exp (-t)) (Ioi 0) := by
  have h := integrableOn_rpow_mul_exp_neg_mul_rpow (s := (j:ℝ)) (p := 1) (by have := Nat.cast_nonneg (α := ℝ) j; linarith)
    zero_lt_one (show (0:ℝ) < 1 from zero_lt_one)
  simpa only [rpow_natCast,rpow_one,neg_one_mul] using h

private theorem kernel_integrable (j : ℕ) (h : ℝ) : IntegrableOn (kernel j h) (Ioi 0) := by
  obtain ⟨K,_,hK⟩ := kernel_bound j
  apply ((gamma_moment j).const_mul K).mono' (kernel_cont j h).aestronglyMeasurable
  filter_upwards [ae_restrict_mem (μ := volume) (measurableSet_Ioi : MeasurableSet (Ioi (0:ℝ)))] with t ht
  exact hK h t ht

private theorem moment_deriv (j : ℕ) (h : ℝ) :
    HasDerivAt (moment j) (moment (j+1) h) h := by
  obtain ⟨K,_,hK⟩ := kernel_bound (j+1)
  exact (hasDerivAt_integral_of_dominated_loc_of_deriv_le
    (s := (univ : Set ℝ)) (μ := volume.restrict (Ioi (0:ℝ))) univ_mem
    (Eventually.of_forall fun z ↦ (kernel_cont j z).aestronglyMeasurable)
    (kernel_integrable j h)
    (kernel_cont (j+1) h).aestronglyMeasurable
    (by
      filter_upwards [ae_restrict_mem (μ := volume)
        (measurableSet_Ioi : MeasurableSet (Ioi (0:ℝ)))] with t ht
      exact fun z _ ↦ hK z t ht)
    ((gamma_moment (j+1)).const_mul K)
    (Eventually.of_forall fun t z _ ↦ kernel_deriv j z t)).2

private theorem moment_smooth (j : ℕ) : ContDiff ℝ ∞ (moment j) := by
  apply contDiff_infty.mpr
  intro n
  induction n generalizing j with
  | zero =>
    exact contDiff_zero.mpr (Differentiable.continuous (fun x ↦ (moment_deriv j x).differentiableAt))
  | succ k hk =>
    rw [Nat.cast_succ, contDiff_succ_iff_deriv]
    refine ⟨fun x ↦ (moment_deriv j x).differentiableAt, by simp, ?_⟩
    rw [show deriv (moment j) = moment (j+1) from funext (fun x ↦ (moment_deriv j x).deriv)]
    exact hk (j+1)

/-- Twice the half-step gamma score in reciprocal shape coordinates,
smoothly extended to nonpositive reciprocal shape. -/
@[no_expose] def score (h : ℝ) : ℝ := 2*h * moment 0 h

theorem score_smooth : ContDiff ℝ ∞ score :=
  (contDiff_const.mul contDiff_id).mul (moment_smooth 0)

private theorem moment_zero_form (h : ℝ) :
    moment 0 h = ∫ t in Ioi (0:ℝ), exp (-t) * sigmoid (h*t) := by
  simp [moment, kernel, logisticDeriv]

theorem score_positive_reciprocal {h : ℝ} (hh : 0 < h) :
    score h = 2 * (∫ t in Ioi (0:ℝ), exp (-(h⁻¹*t))/(1+exp (-t))) := by
  let g (t : ℝ) := exp (-(h⁻¹*t))/(1+exp (-t))
  have he := integral_comp_mul_left_Ioi' g 0 hh
  simp only [mul_zero,smul_eq_mul] at he
  have hEq (t : ℝ) : g (h*t) = exp (-t) * sigmoid (h*t) := by
    unfold g
    rw [← mul_assoc, inv_mul_cancel₀ hh.ne',one_mul, sigmoid_def, div_eq_mul_inv]
  simp_rw [hEq] at he
  rw [score,moment_zero_form]
  linarith only [he]

theorem score_reflection (h : ℝ) : score h - score (-h) = 2*h := by
  have hI (z : ℝ) : IntegrableOn (fun t ↦ exp (-t) * sigmoid (z*t)) (Ioi 0) := by
    have he : kernel 0 z = fun t ↦ exp (-t) * sigmoid (z*t) := by
      funext t
      simp [kernel,logisticDeriv]
    rw [← he]
    exact kernel_integrable 0 z
  have hcomp (t : ℝ) :
      exp (-t) * sigmoid (h*t) + exp (-t) * sigmoid (-h*t) = exp (-t) := by
    rw [neg_mul, sigmoid_neg]
    ring
  have H : moment 0 h + moment 0 (-h) = 1 := by
    rw [moment_zero_form,moment_zero_form,← integral_add (hI h) (hI (-h))]
    simp only [hcomp]
    simpa using integral_exp_mul_Ioi (a := (-1:ℝ)) (by norm_num : (-1:ℝ) < 0) 0
  unfold score
  have hH := congrArg (fun v : ℝ ↦ 2*h*v) H
  linarith only [hH]

private theorem jets_of_accumulating_zeros {f : ℝ → ℝ}
    (hcont : ∀ j : ℕ, ContinuousOn (iteratedDeriv j f) (Ioo (-1:ℝ) 1))
    (hfreq : ∃ᶠ h in 𝓝[>] (0:ℝ), f h = 0) :
    ∀ j, iteratedDeriv j f 0 = 0 := by
  have hJ : (0:ℝ) ∈ Ioo (-1) 1 := by norm_num
  have h0 (j : ℕ) : ContinuousAt (iteratedDeriv j f) 0 :=
    (hcont j 0 hJ).continuousAt (Ioo_mem_nhds hJ.1 hJ.2)
  have hf (j : ℕ) : ∃ᶠ h in 𝓝[>] (0:ℝ), iteratedDeriv j f h = 0 := by
    induction j with
    | zero => simpa using hfreq
    | succ j hj =>
      have hh : iteratedDeriv j f 0 = 0 :=
        tendsto_nhds_unique_of_frequently_eq (h0 j).continuousWithinAt.tendsto tendsto_const_nhds hj
      rw [iteratedDeriv_succ]
      by_contra h
      have hne : ∀ᶠ x in 𝓝[>] (0:ℝ), deriv (iteratedDeriv j f) x ≠ 0 := by
        simpa only [Filter.Frequently, not_not] using h
      obtain ⟨b,hb,hB⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp hne
      have hg : Ioo (0:ℝ) (min b 1) ∈ 𝓝[>] (0:ℝ) :=
        mem_nhdsGT_iff_exists_Ioo_subset.mpr ⟨min b 1,lt_min hb zero_lt_one,subset_rfl⟩
      have hex := (hj.and_eventually hg).exists
      obtain ⟨z,hz,hz'⟩ := hex
      have hR : EqOn (iteratedDeriv j f) (iteratedDeriv j f) (Icc 0 z) := fun _ _ ↦ rfl
      obtain ⟨c,hc,hzero⟩ := exists_deriv_eq_zero hz'.1
        ((hcont j).mono fun u hu ↦
          ⟨by linarith [hu.1],hu.2.trans_lt (hz'.2.trans_le (min_le_right _ _))⟩)
        (hh.trans hz.symm)
      exact hB ⟨hc.1,hc.2.trans (hz'.2.trans_le (min_le_left _ _))⟩ hzero
  intro j
  exact tendsto_nhds_unique_of_frequently_eq (h0 j).continuousWithinAt.tendsto tendsto_const_nhds (hf j)

/-- A nonmatching reflected data term excludes accumulation of score zeros
at reciprocal shape zero. -/
theorem score_eventually_ne {L : ℝ → ℝ}
    (hL : AnalyticOnNhd ℝ L (Ioo (-1:ℝ) 1))
    (hne : ∃ h ∈ Ioo (-1:ℝ) 1, L h - L (-h) ≠ 2*h) :
    ∀ᶠ h in 𝓝[>] (0:ℝ), L h ≠ score h := by
  let J := Ioo (-1:ℝ) 1
  let D (h : ℝ) := L h - score h
  let G (h : ℝ) := L h - L (-h) - 2*h
  have h0 : (0:ℝ) ∈ J := by norm_num [J]
  have hW : ContDiffOn ℝ ∞ D J := (hL.contDiffOn (uniqueDiffOn_Ioo _ _)).sub score_smooth.contDiffOn
  have hC (j : ℕ) : ContinuousOn (iteratedDeriv j D) J := by
    have H := hW.continuousOn_iteratedDerivWithin (by simp : (j : ℕ∞ω) ≤ ∞)
      (uniqueDiffOn_Ioo (-1:ℝ) 1)
    apply H.congr
    intro u hu
    exact (iteratedDerivWithin_eq_iteratedDeriv ((isOpen_Ioo : IsOpen J).uniqueDiffOn)
      (hW.contDiffAt (isOpen_Ioo.mem_nhds hu) |>.of_le (by simp)) hu).symm
  by_contra! HF
  have hFreq : ∃ᶠ h in 𝓝[>] (0:ℝ), D h = 0 := HF.mono fun h he ↦ sub_eq_zero.mpr he
  have hJets := jets_of_accumulating_zeros hC hFreq
  have he : G = fun h ↦ D h - D (-h) := funext (fun h ↦ by
    dsimp [G,D]
    linarith only [score_reflection h])
  have hDiff (j : ℕ) : ContDiffAt ℝ j D 0 :=
    (hW.contDiffAt (isOpen_Ioo.mem_nhds h0)).of_le (by simp)
  have hDiffNeg (j : ℕ) : ContDiffAt ℝ j (fun h ↦ D (-h)) 0 :=
    ((show ContDiffAt ℝ j D (-(0:ℝ)) by simpa using hDiff j).comp 0 (by fun_prop))
  have hG : AnalyticOnNhd ℝ G J := by
    intro h hh
    have hn : -h ∈ J := ⟨by linarith [hh.2],by linarith [hh.1]⟩
    exact ((hL h hh).sub ((hL (-h) hn).comp (by fun_prop) )).sub (by fun_prop)
  have hTop : analyticOrderAt G 0 = ⊤ := by
    apply ENat.eq_top_iff_forall_ge.mpr
    intro n
    apply (natCast_le_analyticOrderAt_iff_iteratedDeriv_eq_zero (hG 0 h0)).mpr
    intro j _
    rw [he, iteratedDeriv_fun_sub (hDiff j) (hDiffNeg j), iteratedDeriv_comp_neg, neg_zero,
      hJets, smul_zero, sub_zero]
  have hzero := analyticOrderAt_eq_top.mp hTop
  obtain ⟨h,hh,hne⟩ := hne
  have hEq := hG.eqOn_of_preconnected_of_frequently_eq
    (show AnalyticOnNhd ℝ (fun _ : ℝ ↦ (0:ℝ)) J from analyticOnNhd_const) isPreconnected_Ioo h0
    ((hzero.filter_mono nhdsWithin_le_nhds).frequently :
      ∃ᶠ u in 𝓝[≠] (0:ℝ), G u = 0) hh
  exact hne (sub_eq_zero.mp hEq)

end

end UnivariateML.CX2SigmoidLaplace

end
