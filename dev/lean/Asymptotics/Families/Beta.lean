module

public import Asymptotics.Convex.Gaussian
public import Mathlib.Probability.Distributions.Beta
public import Mathlib.Probability.Moments.MGFAnalytic
public import UnivariateML.Family.Beta

import Mathlib.MeasureTheory.Measure.Prod
import Mathlib.Analysis.Calculus.Taylor
import Mathlib.LinearAlgebra.Matrix.Notation
import Mathlib.Tactic.FinCases
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Topology.Maps.Proper.Basic

set_option linter.style.header false

/-! # Beta MLE with both shapes free

Exponential tilting gives the directional moments of the log sufficient
statistics. The concave likelihood limit applies in the original shape
coordinates. The unique finite-data maximizer on nonconstant interior samples
is measurable by projecting its graph over compact shape boxes.
-/

public section

open Set MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace
open scoped Matrix ENNReal

namespace Asymptotics.Beta

noncomputable abbrev logPartition := UnivariateML.Beta.logBeta

private theorem betaPDFReal_eq_exp {p : ℝ × ℝ} (hp : p ∈ UnivariateML.Beta.domain)
    {x : ℝ} (hx : x ∈ Ioo (0 : ℝ) 1) :
    betaPDFReal p.1 p.2 x =
      Real.exp ((p.1 - 1) * Real.log x + (p.2 - 1) * Real.log (1 - x) - logPartition p) := by
  have hx' : 0 < 1 - x := sub_pos.mpr hx.2
  change betaPDFReal p.1 p.2 x = Real.exp (_ - Real.log (beta p.1 p.2))
  rw [betaPDFReal, ite_eq_left (show 0 < x ∧ x < 1 from hx), Real.exp_sub, Real.exp_add,
    Real.exp_log (beta_pos hp.1 hp.2), mul_comm (p.1 - 1), mul_comm (p.2 - 1),
    ← Real.rpow_def_of_pos hx.1, ← Real.rpow_def_of_pos hx']
  ring

noncomputable def directionStatistic (h : ℝ × ℝ) (x : ℝ) : ℝ :=
  h.1 * Real.log x + h.2 * Real.log (1 - x)

/-- The direction-wise beta exponential tilt is integrable as soon as the
tilted coefficients are positive. Its integral is the partition ratio. -/
theorem beta_exponential_tilt {p h : ℝ × ℝ} {t : ℝ}
    (hp : p ∈ UnivariateML.Beta.domain) (hz : p + t • h ∈ UnivariateML.Beta.domain) :
    Integrable (fun x ↦ Real.exp (t * directionStatistic h x)) (betaMeasure p.1 p.2) ∧
    (∫ x, Real.exp (t * directionStatistic h x) ∂betaMeasure p.1 p.2) =
      Real.exp (logPartition (p + t • h) - logPartition p) := by
  let z := p + t • h
  let c := logPartition z - logPartition p
  have hpdf (u : ℝ × ℝ) : Measurable (betaPDF u.1 u.2) :=
    (measurable_betaPDFReal _ _).ennreal_ofReal
  have hmeas : Measurable (fun x ↦ ENNReal.ofReal (Real.exp (t * directionStatistic h x))) := by
    unfold directionStatistic
    fun_prop
  have hlin : (∫⁻ x, ENNReal.ofReal (Real.exp (t * directionStatistic h x)) ∂betaMeasure p.1 p.2) =
      ENNReal.ofReal (Real.exp c) := by
    rw [betaMeasure, lintegral_withDensity_eq_lintegral_mul _ (hpdf p) hmeas]
    have he : (fun x : ℝ ↦ betaPDF p.1 p.2 x *
        ENNReal.ofReal (Real.exp (t * directionStatistic h x))) =ᵐ[volume]
        fun x ↦ ENNReal.ofReal (Real.exp c) * betaPDF z.1 z.2 x := by
      apply ae_of_all
      intro x
      by_cases hx0 : 0 < x
      · by_cases hx1 : x < 1
        swap
        · simp [betaPDF_eq_zero_of_one_le (le_of_not_gt hx1)]
        have hx : x ∈ Ioo (0 : ℝ) 1 := ⟨hx0, hx1⟩
        simp only [betaPDF, betaPDFReal_eq_exp hp hx, betaPDFReal_eq_exp (p := z) hz hx,
          ← ENNReal.ofReal_mul (Real.exp_pos _).le, ← Real.exp_add]
        congr 2
        dsimp [c, directionStatistic, z]
        ring
      · simp [betaPDF_eq_zero_of_nonpos (le_of_not_gt hx0)]
    simp only [Pi.mul_apply]
    rw [lintegral_congr_ae he, lintegral_const_mul _ (hpdf z),
      lintegral_betaPDF_eq_one hz.1 hz.2, mul_one]
  have hm : AEStronglyMeasurable (fun x ↦ Real.exp (t * directionStatistic h x))
      (betaMeasure p.1 p.2) := by
    unfold directionStatistic
    fun_prop
  have hpos : 0 ≤ᵐ[betaMeasure p.1 p.2] fun x ↦ Real.exp (t * directionStatistic h x) :=
    ae_of_all _ fun _ ↦ (Real.exp_pos _).le
  refine ⟨⟨hm, ?_⟩, ?_⟩
  · rw [hasFiniteIntegral_iff_ofReal hpos, hlin]
    exact ENNReal.ofReal_lt_top
  · rw [integral_eq_lintegral_of_nonneg_ae hpos hm, hlin, ENNReal.toReal_ofReal (Real.exp_pos _).le]

/-- The first and second directional derivatives of the log partition are
the mean and variance of the corresponding sufficient statistic. -/
theorem directional_partition_moments {p : ℝ × ℝ} (hp : p ∈ UnivariateML.Beta.domain)
    (h : ℝ × ℝ) :
    MemLp (directionStatistic h) 2 (betaMeasure p.1 p.2) ∧
    deriv (fun t : ℝ ↦ logPartition (p + t • h)) 0 =
      (∫ x, directionStatistic h x ∂betaMeasure p.1 p.2) ∧
    iteratedDeriv 2 (fun t : ℝ ↦ logPartition (p + t • h)) 0 =
      Var[directionStatistic h; betaMeasure p.1 p.2] := by
  let ν := betaMeasure p.1 p.2
  let : IsProbabilityMeasure ν := isProbabilityMeasureBeta hp.1 hp.2
  have hD : IsOpen UnivariateML.Beta.domain := isOpen_Ioi.prod isOpen_Ioi
  have hline : Continuous (fun t : ℝ ↦ p + t • h) := by fun_prop
  have hmem : ∀ᶠ t : ℝ in 𝓝 0, p + t • h ∈ UnivariateML.Beta.domain :=
    (hD.preimage hline).mem_nhds (by simpa using hp)
  have hint : 0 ∈ interior (integrableExpSet (directionStatistic h) ν) := by
    apply mem_interior_iff_mem_nhds.mpr
    exact hmem.mono fun t ht ↦ (beta_exponential_tilt hp ht).1
  have hcg : cgf (directionStatistic h) ν =ᶠ[𝓝 0]
      (fun t : ℝ ↦ logPartition (p + t • h) - logPartition p) := by
    filter_upwards [hmem] with t ht
    rw [cgf, mgf, (beta_exponential_tilt hp ht).2, Real.log_exp]
  have h₂ : MemLp (directionStatistic h) 2 ν := by
    exact memLp_of_mem_interior_integrableExpSet hint 2
  have hmean := hcg.deriv_eq
  rw [deriv_cgf_zero hint, deriv_sub_const] at hmean
  have hmean' : deriv (fun t : ℝ ↦ logPartition (p + t • h)) 0 =
      ∫ x, directionStatistic h x ∂ν := by
    simpa using hmean.symm
  have hvar := hcg.iteratedDeriv_eq 2
  rw [iteratedDeriv_two_cgf_eq_integral hint, iteratedDeriv_succ, iteratedDeriv_one] at hvar
  have hderiv : deriv (fun t : ℝ ↦ logPartition (p + t • h) - logPartition p) =
      deriv (fun t : ℝ ↦ logPartition (p + t • h)) := by
    funext t
    exact deriv_sub_const _
  rw [hderiv, deriv_cgf_zero hint] at hvar
  simp [Measure.real] at hvar
  refine ⟨h₂, hmean', ?_⟩
  rw [iteratedDeriv_succ, iteratedDeriv_one, variance_eq_integral h₂.aemeasurable]
  exact hvar.symm

/-- Every nonzero projection of the log sufficient statistic has positive variance. -/
theorem directional_variance_pos {p h : ℝ × ℝ} (hp : p ∈ UnivariateML.Beta.domain)
    (hh : h ≠ 0) : 0 < Var[directionStatistic h; betaMeasure p.1 p.2] := by
  let ν := betaMeasure p.1 p.2
  let : IsProbabilityMeasure ν := isProbabilityMeasureBeta hp.1 hp.2
  let c := ∫ x, directionStatistic h x ∂ν
  have h₂ := (directional_partition_moments hp h).1
  refine (variance_nonneg _ _).lt_of_ne' ?_
  intro hv
  have he := ae_eq_integral_of_variance_eq_zero h₂ hv
  have hp' : Measurable (betaPDF p.1 p.2) :=
    (measurable_betaPDFReal _ _).ennreal_ofReal
  have hae : ∀ᵐ x : ℝ ∂volume, x ∈ Ioo (0 : ℝ) 1 → directionStatistic h x = c := by
    have he' := (ae_withDensity_iff hp').mp he
    exact he'.mono fun x hx hpos ↦ hx
      (ENNReal.ofReal_pos.mpr (betaPDFReal_pos hpos.1 hpos.2 hp.1 hp.2)).ne'
  have hEq (x : ℝ) (hx : x ∈ Ioo (0 : ℝ) 1) : directionStatistic h x = c := by
    by_contra hne
    let W := Ioo (0 : ℝ) 1 ∩ directionStatistic h ⁻¹' ({c} : Set ℝ)ᶜ
    have hc : ContinuousOn (directionStatistic h) (Ioo 0 1) := by
      unfold directionStatistic
      exact (continuousOn_const.mul (fun y hy ↦
        (Real.continuousAt_log (show y ∈ Ioo (0 : ℝ) 1 from hy).1.ne').continuousWithinAt)).add
        (continuousOn_const.mul (fun y hy ↦
          ((Real.continuousAt_log (sub_pos.mpr (show y ∈ Ioo (0 : ℝ) 1 from hy).2).ne').comp
            (continuousAt_const.sub continuousAt_id)).continuousWithinAt))
    have ho : IsOpen W := hc.isOpen_inter_preimage isOpen_Ioo isClosed_singleton.isOpen_compl
    have hn : W.Nonempty := ⟨x, hx, hne⟩
    have hnull : volume W = 0 := by
      have havoid : ∀ᵐ y : ℝ ∂volume, y ∉ W :=
        hae.mono fun y hy (hw : y ∈ W) ↦ hw.2 (hy hw.1)
      simpa only [not_not, ofPred_mem_eq] using ae_iff.mp havoid
    exact (ho.measure_pos (μ := (volume : Measure ℝ)) hn).ne' hnull
  have hd (x : ℝ) (hx : x ∈ Ioo (0 : ℝ) 1) : h.1 / x - h.2 / (1 - x) = 0 := by
    have he : (fun _ : ℝ ↦ c) =ᶠ[𝓝 x] directionStatistic h :=
      (show ∀ᶠ y in 𝓝 x, y ∈ Ioo 0 1 from isOpen_Ioo.mem_nhds hx).mono
        fun y hy ↦ (hEq y hy).symm
    have hl := (Real.hasDerivAt_log hx.1.ne').const_mul h.1
    have hb := ((Real.hasDerivAt_log (sub_pos.mpr hx.2).ne').comp x
      ((hasDerivAt_const x (1 : ℝ)).sub (hasDerivAt_id x))).const_mul h.2
    have hd' : HasDerivAt (directionStatistic h) (h.1 / x - h.2 / (1 - x)) x := by
      convert hl.add hb using 1
      · rfl
      · simp [div_eq_mul_inv, sub_eq_add_neg]
    exact hd'.unique ((hasDerivAt_const x c).congr_of_eventuallyEq he.symm)
  have h₁ := hd (1 / 3) ⟨by norm_num, by norm_num⟩
  have h₂ := hd (2 / 3) ⟨by norm_num, by norm_num⟩
  norm_num [div_eq_mul_inv] at h₁ h₂
  exact hh (Prod.ext (show h.1 = 0 by linarith) (show h.2 = 0 by linarith))

private theorem analyticAt_logGamma {a : ℝ} (ha : 0 < a) :
    AnalyticAt ℝ (Real.log ∘ Real.Gamma) a := by
  have h : AnalyticAt ℂ Complex.Gamma (a : ℂ) := by
    apply Complex.analyticAt_iff_eventually_differentiableAt.mpr
    filter_upwards [Complex.continuous_re.continuousAt (Ioi_mem_nhds
      (show 0 < (a : ℂ).re from ha))] with z hz
    apply Complex.differentiableAt_Gamma
    intro i hi
    have he := congrArg Complex.re hi
    simp only [Complex.neg_re, Complex.natCast_re] at he
    have hz' : 0 < z.re := hz
    linarith [Nat.cast_nonneg (α := ℝ) i]
  exact h.re_ofReal.log (Real.Gamma_pos_of_pos ha)


private theorem logPartition_eq {p : ℝ × ℝ} (hp : p ∈ UnivariateML.Beta.domain) :
    logPartition p = Real.log (Real.Gamma p.1) + Real.log (Real.Gamma p.2) -
      Real.log (Real.Gamma (p.1 + p.2)) := by
  have ha := (Real.Gamma_pos_of_pos hp.1).ne'
  have hb := (Real.Gamma_pos_of_pos hp.2).ne'
  have hab := (Real.Gamma_pos_of_pos (add_pos hp.1 hp.2)).ne'
  change Real.log (Real.Gamma p.1 * Real.Gamma p.2 / Real.Gamma (p.1 + p.2)) = _
  rw [Real.log_div (mul_ne_zero ha hb) hab, Real.log_mul ha hb]

private theorem eventually_mem_line {p h : ℝ × ℝ} {t : ℝ}
    (ht : p + t • h ∈ UnivariateML.Beta.domain) :
    ∀ᶠ s in 𝓝 t, p + s • h ∈ UnivariateML.Beta.domain :=
  ((isOpen_Ioi.prod isOpen_Ioi).preimage
    (by fun_prop : Continuous (fun s : ℝ ↦ p + s • h))).mem_nhds ht

private theorem affine_deriv (a b t : ℝ) : HasDerivAt (fun s : ℝ ↦ a + s * b) b t := by
  simpa using ((hasDerivAt_id t).mul_const b).const_add a

private theorem analyticAt_partition_line {p h : ℝ × ℝ} {t : ℝ}
    (ht : p + t • h ∈ UnivariateML.Beta.domain) :
    AnalyticAt ℝ (fun s : ℝ ↦ logPartition (p + s • h)) t := by
  have ha : AnalyticAt ℝ (fun s : ℝ ↦ p.1 + s * h.1) t :=
    analyticAt_const.add (analyticAt_id.mul analyticAt_const)
  have hb : AnalyticAt ℝ (fun s : ℝ ↦ p.2 + s * h.2) t :=
    analyticAt_const.add (analyticAt_id.mul analyticAt_const)
  have hga := (analyticAt_logGamma ht.1).comp (g := Real.log ∘ Real.Gamma)
    (f := fun s ↦ p.1 + s * h.1) ha
  have hgb := (analyticAt_logGamma ht.2).comp (g := Real.log ∘ Real.Gamma)
    (f := fun s ↦ p.2 + s * h.2) hb
  have hgab := (analyticAt_logGamma (add_pos ht.1 ht.2)).comp (g := Real.log ∘ Real.Gamma)
    (f := fun s ↦ (p.1 + s * h.1) + (p.2 + s * h.2)) (ha.add hb)
  have hd := (hga.add hgb).sub hgab
  exact hd.congr ((eventually_mem_line ht).mono fun _ hs ↦ (logPartition_eq hs).symm)

local notation "ψ" => UnivariateML.Gamma.digamma
local notation "ψ'" => deriv UnivariateML.Gamma.digamma

private theorem hasDerivAt_partition_line {p h : ℝ × ℝ} {t : ℝ}
    (ht : p + t • h ∈ UnivariateML.Beta.domain) :
    HasDerivAt (fun s : ℝ ↦ logPartition (p + s • h))
      (ψ (p.1 + t * h.1) * h.1 + ψ (p.2 + t * h.2) * h.2 -
        ψ (p.1 + t * h.1 + (p.2 + t * h.2)) * (h.1 + h.2)) t := by
  have ha := affine_deriv p.1 h.1 t
  have hb := affine_deriv p.2 h.2 t
  have hd (x : ℝ) (hx : 0 < x) : HasDerivAt (Real.log ∘ Real.Gamma) (ψ x) x :=
    (analyticAt_logGamma hx).differentiableAt.hasDerivAt
  have hh := (((hd _ ht.1).comp t ha).add ((hd _ ht.2).comp t hb)).sub
    ((hd _ (add_pos ht.1 ht.2)).comp t (ha.add hb))
  exact hh.congr_of_eventuallyEq ((eventually_mem_line ht).mono fun _ hs ↦ logPartition_eq hs)

theorem directional_variance_eq {p : ℝ × ℝ} (hp : p ∈ UnivariateML.Beta.domain)
    (h : ℝ × ℝ) :
    Var[directionStatistic h; betaMeasure p.1 p.2] =
      ψ' p.1 * h.1 ^ 2 + ψ' p.2 * h.2 ^ 2 - ψ' (p.1 + p.2) * (h.1 + h.2) ^ 2 := by
  rw [← (directional_partition_moments hp h).2.2, iteratedDeriv_succ, iteratedDeriv_one]
  have hz : p + (0 : ℝ) • h ∈ UnivariateML.Beta.domain := by simpa using hp
  have he := (eventually_mem_line hz).mono fun _ ht ↦ (hasDerivAt_partition_line ht).deriv
  rw [Filter.EventuallyEq.deriv_eq he]
  have ha := affine_deriv p.1 h.1 0
  have hb := affine_deriv p.2 h.2 0
  have hd (x : ℝ) (hx : 0 < x) : HasDerivAt ψ (ψ' x) x :=
    (analyticAt_logGamma hx).deriv.differentiableAt.hasDerivAt
  have hh := ((((hd _ hz.1).comp 0 ha).mul_const h.1).add
    (((hd _ hz.2).comp 0 hb).mul_const h.2)).sub
    (((hd _ (add_pos hz.1 hz.2)).comp 0 (ha.add hb)).mul_const (h.1 + h.2)) |>.deriv
  change deriv (fun t : ℝ ↦ ψ (p.1 + t * h.1) * h.1 + ψ (p.2 + t * h.2) * h.2 -
    ψ (p.1 + t * h.1 + (p.2 + t * h.2)) * (h.1 + h.2)) 0 = _ at hh
  rw [hh, zero_smul, add_zero]
  ring

/-- The local root-sample-size beta remainder after subtracting the centered
sufficient statistic is deterministic. Its quadratic coefficient is half the
directional score variance. -/
theorem partition_rootN_expansion {p : ℝ × ℝ} (hp : p ∈ UnivariateML.Beta.domain)
    (h : ℝ × ℝ) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) *
      (logPartition (p + (Real.sqrt (n : ℝ))⁻¹ • h) - logPartition p -
        (Real.sqrt (n : ℝ))⁻¹ * ∫ x, directionStatistic h x ∂betaMeasure p.1 p.2))
      atTop (𝓝 (Var[directionStatistic h; betaMeasure p.1 p.2] / 2)) := by
  let f (t : ℝ) := logPartition (p + t • h)
  let s := {t : ℝ | p + t • h ∈ UnivariateML.Beta.domain}
  have hs : IsOpen s := (isOpen_Ioi.prod isOpen_Ioi).preimage (by fun_prop)
  have h0 : (0 : ℝ) ∈ s := by simpa [s] using hp
  have hcs : Convex ℝ s := by
    have hD : Convex ℝ UnivariateML.Beta.domain := (convex_Ioi _).prod (convex_Ioi _)
    intro x hx y hy a b ha hb hab
    have hk := hD (show p + x • h ∈ UnivariateML.Beta.domain from hx)
      (show p + y • h ∈ UnivariateML.Beta.domain from hy) ha hb hab
    change p + (a * x + b * y) • h ∈ UnivariateML.Beta.domain
    convert hk using 1
    linear_combination (norm := module) -hab • p
  have hdiff : ContDiffOn ℝ 2 f s :=
    fun _ ht ↦ (analyticAt_partition_line ht).contDiffAt.contDiffWithinAt
  have hdiff0 : ContDiffAt ℝ 2 f 0 := (analyticAt_partition_line h0).contDiffAt
  obtain ⟨_, hm, hv⟩ := directional_partition_moments hp h
  have htaylor (t : ℝ) : taylorWithinEval f 2 s 0 t =
      f 0 + t * (∫ x, directionStatistic h x ∂betaMeasure p.1 p.2) +
        t ^ 2 / 2 * Var[directionStatistic h; betaMeasure p.1 p.2] := by
    rw [taylorWithinEval_succ f 1 s 0 t, taylorWithinEval_succ f 0 s 0 t, taylor_within_zero_eval]
    norm_num only [Nat.cast_zero, Nat.cast_one, Nat.factorial_zero, Nat.factorial_one, zero_add,
      mul_one, pow_one, inv_one, one_mul, sub_zero, smul_eq_mul, iteratedDerivWithin_one]
    change deriv f 0 = _ at hm
    change iteratedDeriv 2 f 0 = _ at hv
    rw [derivWithin_of_isOpen hs h0, hm,
      iteratedDerivWithin_eq_iteratedDeriv hs.uniqueDiffOn hdiff0 h0, hv]
    ring
  have ht := taylor_tendsto hcs h0 hdiff
  simp_rw [htaylor] at ht
  have hroot : Tendsto (fun n : ℕ ↦ (Real.sqrt (n : ℝ))⁻¹) atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have hb := ht.comp (tendsto_nhdsWithin_iff.mpr ⟨hroot, hroot.eventually (hs.mem_nhds h0)⟩)
  have hb' := hb.add_const (Var[directionStatistic h; betaMeasure p.1 p.2] / 2)
  simp only [zero_add] at hb'
  refine hb'.congr' ?_
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  have hsq : ((Real.sqrt (n : ℝ))⁻¹) ^ 2 = (n : ℝ)⁻¹ := by
    rw [inv_pow, Real.sq_sqrt (Nat.cast_nonneg _)]
  simp only [Function.comp_apply, sub_zero, smul_eq_mul, hsq, inv_inv]
  simp only [f, zero_smul, add_zero]
  field_simp [show (n : ℝ) ≠ 0 by exact_mod_cast hn.ne']
  ring


@[expose] noncomputable def pairLogDensity (x : ℝ) (p : ℝ × ℝ) : ℝ :=
  (p.1 - 1) * Real.log x + (p.2 - 1) * Real.log (1 - x) - logPartition p

theorem logDensity_concave (x : ℝ) :
    ConcaveOn ℝ UnivariateML.Beta.domain (pairLogDensity x) := by
  have hc := UnivariateML.Beta.logBeta_strictConvex.convexOn
  refine ⟨hc.1, ?_⟩
  intro p hp q hq a b ha hb hab
  have h := hc.2 hp hq ha hb hab
  simp only [pairLogDensity, Prod.fst_add, Prod.snd_add, Prod.smul_fst, Prod.smul_snd,
    smul_eq_mul] at h ⊢
  linear_combination h - (Real.log x + Real.log (1 - x)) * hab

private theorem beta_ae_interior (a b : ℝ) : ∀ᵐ x ∂betaMeasure a b, x ∈ Ioo (0 : ℝ) 1 := by
  apply (ae_withDensity_iff (measurable_betaPDFReal a b).ennreal_ofReal).mpr
  apply ae_of_all
  intro x h
  constructor
  · by_contra! hx
    exact h (betaPDF_eq_zero_of_nonpos hx)
  · by_contra! hx
    exact h (betaPDF_eq_zero_of_one_le hx)

private def GoodData {n : ℕ} : Set (Fin n → ℝ) :=
  {x | (∀ i, x i ∈ Ioo (0 : ℝ) 1) ∧ ∃ i j, x i ≠ x j}

private theorem ae_goodData {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a b : ℝ} (ha : 0 < a) (hb : 0 < b)
    (sample : IIDSample P (betaMeasure a b)) {n : ℕ} (hn : 2 ≤ n) :
    ∀ᵐ ω ∂P, (fun i : Fin n ↦ sample.obs i ω) ∈ GoodData := by
  let ν := betaMeasure a b
  let : IsProbabilityMeasure ν := isProbabilityMeasureBeta ha hb
  have hpos : ∀ᵐ ω ∂P, ∀ i : ℕ, sample.obs i ω ∈ Ioo (0 : ℝ) 1 := ae_all_iff.mpr fun i ↦
    ((sample.law i).ae_iff (measurableSet_setOfPred.mp measurableSet_Ioo)).mpr
      (beta_ae_interior a b)
  have hpair : P.map (fun ω ↦ (sample.obs 0 ω, sample.obs 1 ω)) = ν.prod ν := by
    rw [(sample.independent.indepFun (show (0 : ℕ) ≠ 1 by decide)).map_prod_eq_prod_map_map
      (sample.law 0).aemeasurable (sample.law 1).aemeasurable,
      (sample.law 0).map_eq, (sample.law 1).map_eq]
  have hdistinct : ∀ᵐ ω ∂P, sample.obs 0 ω ≠ sample.obs 1 ω := by
    have hoff : MeasurableSet {x : ℝ × ℝ | x.1 ≠ x.2} :=
      (measurableSet_eq_fun measurable_fst measurable_snd).compl
    rw [← ae_map_iff ((sample.law 0).aemeasurable.prodMk (sample.law 1).aemeasurable)
      hoff, hpair]
    refine (Measure.ae_prod_iff_ae_ae hoff).2 ?_
    exact ae_of_all _ fun x ↦ by
      rw [ae_iff]
      have he : {y : ℝ | ¬ (x ≠ y)} = {x} := by
        ext y; simp [eq_comm]
      rw [he]
      exact withDensity_absolutelyContinuous _ _ (measure_singleton x)
  filter_upwards [hpos, hdistinct] with ω ho hd
  have hn' : 0 < n := by omega
  exact ⟨fun i ↦ ho i, ⟨⟨0, hn'⟩, ⟨1, by omega⟩, hd⟩⟩

/-- For each sample size at least two, beta observations yield a unique
finite positive shape MLE almost surely. -/
theorem ae_exists_unique_mle {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a b : ℝ} (ha : 0 < a) (hb : 0 < b)
    (sample : IIDSample P (betaMeasure a b)) {n : ℕ} (hn : 2 ≤ n) :
    ∀ᵐ ω ∂P, ∃! p : ℝ × ℝ, p ∈ UnivariateML.Beta.domain ∧
      IsMaxOn (UnivariateML.Beta.logLik (fun i : Fin n ↦ sample.obs i ω))
        UnivariateML.Beta.domain p := by
  exact (ae_goodData ha hb sample hn).mono fun _ hx ↦
    UnivariateML.Beta.jointMLE (by omega) hx.1 hx.2

local notation "E" => EuclideanSpace ℝ (Fin 2)

private def coords (p : E) : ℝ × ℝ := (p 0, p 1)

/-- The positive shape quadrant, with the given interior truth. -/
@[expose] def parameter (p : E) (ha : 0 < p 0) (hb : 0 < p 1) : InteriorPoint E where
  domain := {q | 0 < q 0 ∧ 0 < q 1}
  isOpen_domain := (isOpen_lt continuous_const (EuclideanSpace.proj 0).continuous).inter
    (isOpen_lt continuous_const (EuclideanSpace.proj 1).continuous)
  truth := p
  truth_mem := ⟨ha, hb⟩

/-- The beta log-density in Euclidean shape coordinates. -/
@[expose] noncomputable def logDensity (x : ℝ) (p : E) : ℝ :=
  pairLogDensity x (p 0, p 1)

/-- The Fisher information of one beta observation in the original shape coordinates. -/
@[expose] noncomputable def information (p : E) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![ψ' (p 0) - ψ' (p 0 + p 1), -ψ' (p 0 + p 1);
     -ψ' (p 0 + p 1), ψ' (p 1) - ψ' (p 0 + p 1)]

theorem logDensity_eq_log_pdf (p : E) (ha : 0 < p 0) (hb : 0 < p 1)
    {x : ℝ} (hx : x ∈ Ioo 0 1) :
    logDensity x p = Real.log (betaPDFReal (p 0) (p 1) x) := by
  rw [betaPDFReal_eq_exp (p := (p 0, p 1)) ⟨ha, hb⟩ hx, Real.log_exp]
  rfl

/-- The centered sufficient statistic in shape coordinates. -/
noncomputable def score (p : E) (x : ℝ) : E :=
  WithLp.toLp 2 ![Real.log x - ∫ y, Real.log y ∂betaMeasure (p 0) (p 1),
    Real.log (1 - x) - ∫ y, Real.log (1 - y) ∂betaMeasure (p 0) (p 1)]

private theorem information_form (p h : E) :
    ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (information p) h, h⟫ =
      ψ' (coords p).1 * (coords h).1 ^ 2 + ψ' (coords p).2 * (coords h).2 ^ 2 -
        ψ' ((coords p).1 + (coords p).2) * ((coords h).1 + (coords h).2) ^ 2 := by
  rw [real_inner_comm, Matrix.inner_toEuclideanCLM]
  simp [coords, information, Matrix.mulVec, dotProduct, Fin.sum_univ_two]
  ring

private theorem information_posDef {p : E} (hp : coords p ∈ UnivariateML.Beta.domain) :
    (information p).PosDef := by
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_, ?_⟩
  · ext i j
    fin_cases i <;> fin_cases j <;> simp [information, Matrix.conjTranspose_apply]
  intro h hh
  let v : E := WithLp.toLp 2 h
  have hv : coords v ≠ 0 := by
    intro he
    apply hh
    funext i
    fin_cases i
    · exact congrArg Prod.fst he
    · exact congrArg Prod.snd he
  have hx := directional_variance_pos hp hv
  rw [directional_variance_eq hp, ← information_form (p := p) (h := v)] at hx
  rw [real_inner_comm, Matrix.inner_toEuclideanCLM] at hx
  simpa using hx

private theorem sufficientMoments {p : E} (hp : coords p ∈ UnivariateML.Beta.domain) :
    MemLp Real.log 2 (betaMeasure (p 0) (p 1)) ∧
      MemLp (fun x : ℝ ↦ Real.log (1 - x)) 2 (betaMeasure (p 0) (p 1)) := by
  constructor
  · have he : directionStatistic (1, 0) = Real.log := by funext x; simp [directionStatistic]
    rw [← he]
    exact (directional_partition_moments hp (1, 0)).1
  · have he : directionStatistic (0, 1) = (fun x : ℝ ↦ Real.log (1 - x)) := by
      funext x
      simp [directionStatistic]
    rw [← he]
    exact (directional_partition_moments hp (0, 1)).1

private theorem measurable_score (p : E) : Measurable (score p) := by
  apply (EuclideanSpace.equiv (𝕜 := ℝ) (ι := Fin 2)).symm.continuous.measurable.comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · exact Real.measurable_log.sub_const _
  · exact (Real.measurable_log.comp (measurable_id.const_sub 1)).sub_const _

private theorem inner_score {p : E} (hp : coords p ∈ UnivariateML.Beta.domain) (x : ℝ) (h : E) :
    ⟪score p x, h⟫ = directionStatistic (coords h) x -
      ∫ y, directionStatistic (coords h) y ∂betaMeasure (p 0) (p 1) := by
  let : IsProbabilityMeasure (betaMeasure (p 0) (p 1)) :=
    isProbabilityMeasureBeta hp.1 hp.2
  obtain ⟨hl, hx⟩ := sufficientMoments hp
  have hli := hl.integrable (by norm_num)
  have hxi := hx.integrable (by norm_num)
  simp only [directionStatistic, coords, PiLp.inner_apply, Fin.sum_univ_two, score,
    Matrix.cons_val_zero, Matrix.cons_val_one, RCLike.inner_apply, starRingEnd_apply, star_trivial]
  rw [integral_add (hli.const_mul _) (hxi.const_mul _), integral_const_mul, integral_const_mul]
  ring

private theorem partition_remainder {p : E} (hp : coords p ∈ UnivariateML.Beta.domain)
    (h : E) (x t : ℝ) :
    logDensity x p - logDensity x (p + t • h) + t * ⟪score p x, h⟫ =
      logPartition (coords p + t • coords h) - logPartition (coords p) -
        t * ∫ y, directionStatistic (coords h) y ∂betaMeasure (p 0) (p 1) := by
  rw [inner_score hp]
  simp [logDensity, pairLogDensity, directionStatistic, coords]
  ring

/-- The centered statistic is the derivative of the log-density in every
parameter direction at the truth. -/
theorem hasDerivAt_logDensity {p : E} (ha : 0 < p 0) (hb : 0 < p 1) (x : ℝ) (h : E) :
    HasDerivAt (fun t : ℝ ↦ logDensity x (p + t • h)) ⟪score p x, h⟫ 0 := by
  have hp : coords p ∈ UnivariateML.Beta.domain := ⟨ha, hb⟩
  have hzero : coords p + (0 : ℝ) • coords h ∈ UnivariateML.Beta.domain := by simpa using hp
  let m := ∫ y, directionStatistic (coords h) y ∂betaMeasure (p 0) (p 1)
  have he (t : ℝ) := partition_remainder hp h x t
  have hd : HasDerivAt (fun t : ℝ ↦ logPartition (coords p + t • coords h)) m 0 := by
    have hder := (analyticAt_partition_line hzero).differentiableAt.hasDerivAt
    rwa [(directional_partition_moments hp (coords h)).2.1] at hder
  have hder := (((hasDerivAt_id (0 : ℝ)).mul_const (⟪score p x, h⟫ + m)).const_add
    (logDensity x p)).sub (hd.sub_const (logPartition (coords p)))
  convert hder using 1
  · funext t
    dsimp
    have hh : logDensity x p - logDensity x (p + t • h) + t * ⟪score p x, h⟫ =
      logPartition (coords p + t • coords h) - logPartition (coords p) - t * m := he t
    linarith
  · simp

/-- The variance of each score projection is the Fisher information form. -/
theorem score_variance {p : E} (ha : 0 < p 0) (hb : 0 < p 1) (h : E) :
    Var[fun x ↦ ⟪score p x, h⟫; betaMeasure (p 0) (p 1)] =
      ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (information p) h, h⟫ := by
  let : IsProbabilityMeasure (betaMeasure (p 0) (p 1)) :=
    isProbabilityMeasureBeta ha hb
  have hp : coords p ∈ UnivariateML.Beta.domain := ⟨ha, hb⟩
  simp_rw [inner_score hp]
  have hi : MemLp (directionStatistic (coords h)) 2 (betaMeasure (p 0) (p 1)) :=
    (directional_partition_moments hp (coords h)).1
  rw [variance_sub_const hi.aestronglyMeasurable, information_form]
  exact directional_variance_eq hp _

/-- Every positive shape truth satisfies the regular concave likelihood
hypotheses with the beta score and Fisher information. -/
theorem regular {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : E} (ha : 0 < p 0) (hb : 0 < p 1)
    (sample : IIDSample P (betaMeasure (p 0) (p 1))) :
    RegularConcaveLikelihood sample (parameter p ha hb) logDensity (score p) (information p) := by
  let ν := betaMeasure (p 0) (p 1)
  let : IsProbabilityMeasure (betaMeasure (p 0) (p 1)) :=
    isProbabilityMeasureBeta ha hb
  have hp : coords p ∈ UnivariateML.Beta.domain := ⟨ha, hb⟩
  let : IsProbabilityMeasure (betaMeasure (coords p).1 (coords p).2) :=
    isProbabilityMeasureBeta hp.1 hp.2
  refine
    { posDef := information_posDef hp
      measurable_score := measurable_score p
      concave := ?_
      square_integrable := ?_
      centered := ?_
      variance := score_variance ha hb
      pointwise := ?_ }
  · intro h
    simp_rw [inner_score hp]
    exact ((directional_partition_moments hp (coords h)).1).sub (memLp_const _)
  · intro h
    simp_rw [inner_score hp]
    have hi : Integrable (directionStatistic (coords h)) (betaMeasure (p 0) (p 1)) :=
      ((directional_partition_moments hp (coords h)).1).integrable (by norm_num)
    rw [integral_sub hi (integrable_const _)]
    simp
  · intro x
    let c : E →ₗ[ℝ] ℝ × ℝ :=
      (EuclideanSpace.proj 0).toLinearMap.prod (EuclideanSpace.proj 1).toLinearMap
    exact (logDensity_concave x).comp_linearMap c
  · intro h
    let r (n : ℕ) :=
      logPartition (coords p + (Real.sqrt (n : ℝ))⁻¹ • coords h) - logPartition (coords p) -
        (Real.sqrt (n : ℝ))⁻¹ * ∫ y, directionStatistic (coords h) y ∂ν
    have hlim := partition_rootN_expansion hp (coords h)
    rw [directional_variance_eq hp, ← information_form (p := p) (h := h)] at hlim
    have hpconst : TendstoInMeasure P (fun (n : ℕ) (_ : Ω) ↦ (n : ℝ) * r n) atTop
        (fun _ ↦ ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (information p) h, h⟫ / 2) :=
      tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
        (ae_of_all _ fun _ ↦ hlim)
    refine hpconst.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (Filter.EventuallyEq.rfl)
    change (n : ℝ) * r n = (∑ i ∈ Finset.range n, (logDensity (sample.obs i ω) p -
      logDensity (sample.obs i ω) (p + (Real.sqrt (n : ℝ))⁻¹ • h))) +
      ⟪normalizedScore sample (score p) n ω, h⟫
    rw [normalizedScore, real_inner_smul_left, sum_inner, Finset.mul_sum, ← Finset.sum_add_distrib]
    simp_rw [partition_remainder hp]
    simp [r, ν, nsmul_eq_mul]
    ring

/-- Any measurable sequence of beta likelihood maximizers with probability
tending to one has the inverse-Fisher expansion and is consistent and
asymptotically efficient. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : E} (ha : 0 < p 0) (hb : 0 < p 1)
    (sample : IIDSample P (betaMeasure (p 0) (p 1))) (m : EstimatorSequence Ω E)
    (hmax : MaximizesInProbability sample logDensity (parameter p ha hb).domain m) :
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate p n ω -
      Matrix.toEuclideanCLM (𝕜 := ℝ) (information p)⁻¹ (normalizedScore sample (score p) n ω))
      atTop (fun _ ↦ 0) ∧ Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) :=
  (regular ha hb sample).mle_limit m hmax

private theorem measurableSet_goodData (n : ℕ) :
    MeasurableSet (GoodData (n := n)) := by
  have he : GoodData (n := n) = (⋂ i : Fin n, (fun x : Fin n → ℝ ↦ x i) ⁻¹' Ioo 0 1) ∩
      ⋃ i : Fin n, ⋃ j : Fin n, {x : Fin n → ℝ | x i ≠ x j} := by
    ext x
    simp [GoodData]
  rw [he]
  · exact (MeasurableSet.iInter fun i ↦ (measurable_pi_apply i) measurableSet_Ioo).inter
      (MeasurableSet.iUnion fun i ↦ MeasurableSet.iUnion fun j ↦
        (measurableSet_eq_fun (measurable_pi_apply i) (measurable_pi_apply j)).compl)

private theorem continuous_logLik {n : ℕ} :
    Continuous (fun z : GoodData (n := n) × UnivariateML.Beta.domain ↦
      UnivariateML.Beta.logLik z.1.val z.2.val) := by
  have hx (i : Fin n) : Continuous (fun z : GoodData (n := n) × UnivariateML.Beta.domain ↦
      z.1.val i) := (continuous_apply i).comp (continuous_subtype_val.comp continuous_fst)
  have hl (i : Fin n) : Continuous (fun z : GoodData (n := n) × UnivariateML.Beta.domain ↦
      Real.log (z.1.val i)) := (hx i).log fun z ↦ (z.1.prop.1 i).1.ne'
  have hr (i : Fin n) : Continuous (fun z : GoodData (n := n) × UnivariateML.Beta.domain ↦
      Real.log (1 - z.1.val i)) :=
    (continuous_const.sub (hx i)).log fun z ↦ (sub_pos.mpr (z.1.prop.1 i).2).ne'
  have ha : Continuous (fun z : GoodData (n := n) × UnivariateML.Beta.domain ↦ z.2.val.1) :=
    continuous_fst.comp (continuous_subtype_val.comp continuous_snd)
  have hb : Continuous (fun z : GoodData (n := n) × UnivariateML.Beta.domain ↦ z.2.val.2) :=
    continuous_snd.comp (continuous_subtype_val.comp continuous_snd)
  have hg : ContinuousOn (Real.log ∘ Real.Gamma) (Ioi 0) :=
    fun _ h ↦ (analyticAt_logGamma h).continuousAt.continuousWithinAt
  have hp := ((hg.comp_continuous ha (fun z ↦ z.2.prop.1)).add
    (hg.comp_continuous hb (fun z ↦ z.2.prop.2))).sub
    (hg.comp_continuous (ha.add hb) (fun z ↦ add_pos z.2.prop.1 z.2.prop.2))
  have haTerm := (ha.sub (continuous_const (y := (1 : ℝ)))).mul
    (continuous_finsetSum Finset.univ fun i _ ↦ hl i)
  have hbTerm := (hb.sub (continuous_const (y := (1 : ℝ)))).mul
    (continuous_finsetSum Finset.univ fun i _ ↦ hr i)
  have h := (haTerm.add hbTerm).sub
    ((continuous_const (y := (n : ℝ))).mul hp)
  convert h using 1
  funext z
  change _ * _ + _ * _ - (n : ℝ) * logPartition z.2.val = _
  rw [logPartition_eq z.2.prop]
  rfl

private noncomputable def shapeBox (k : ℕ) : Set (ℝ × ℝ) :=
  Icc ((k : ℝ) + 1)⁻¹ ((k : ℝ) + 1) ×ˢ Icc ((k : ℝ) + 1)⁻¹ ((k : ℝ) + 1)

private theorem shapeBox_subset (k : ℕ) : shapeBox k ⊆ UnivariateML.Beta.domain := by
  intro p hp
  have h : 0 < ((k : ℝ) + 1)⁻¹ := by positivity
  exact ⟨h.trans_le hp.1.1, h.trans_le hp.2.1⟩

private theorem exists_mem_shapeBox (p : UnivariateML.Beta.domain) :
    ∃ k, p.val ∈ shapeBox k := by
  obtain ⟨k, hk⟩ := exists_nat_gt (max (max p.val.1 p.val.2) (max p.val.1⁻¹ p.val.2⁻¹))
  have ha : 0 < p.val.1 := p.prop.1
  have hb : 0 < p.val.2 := p.prop.2
  have bound (t : ℝ) (ht : 0 < t) (hi : t⁻¹ ≤ (k : ℝ)) (hu : t ≤ (k : ℝ)) :
      t ∈ Icc ((k : ℝ) + 1)⁻¹ ((k : ℝ) + 1) := by
    refine ⟨?_, by linarith⟩
    have hki : (0 : ℝ) < (k : ℝ) + 1 := by positivity
    simpa only [inv_inv] using (inv_le_inv₀ hki (inv_pos.mpr ht)).mpr
      (show t⁻¹ ≤ (k : ℝ) + 1 by linarith)
  exact ⟨k, bound _ ha ((le_max_left _ _).trans ((le_max_right _ _).trans hk.le))
    ((le_max_left _ _).trans ((le_max_left _ _).trans hk.le)),
    bound _ hb ((le_max_right _ _).trans ((le_max_right _ _).trans hk.le))
    ((le_max_right _ _).trans ((le_max_left _ _).trans hk.le))⟩

private theorem exists_measurable_fin_mle {n : ℕ} (hn : 0 < n) :
    ∃ a : (Fin n → ℝ) → ℝ × ℝ, Measurable a ∧ ∀ x ∈ GoodData,
      a x ∈ UnivariateML.Beta.domain ∧
        IsMaxOn (UnivariateML.Beta.logLik x) UnivariateML.Beta.domain (a x) := by
  classical
  have hfit (x : GoodData (n := n)) := UnivariateML.Beta.jointMLE hn x.prop.1 x.prop.2
  choose a ha huniq using hfit
  have ham : Measurable a := by
    apply measurable_of_isClosed
    intro s hs
    let S (k : ℕ) : Set (GoodData (n := n) × shapeBox k) :=
      {z | (z.2.val ∈ s) ∧ IsMaxOn (UnivariateML.Beta.logLik z.1.val)
        UnivariateML.Beta.domain z.2.val}
    have hclosed (k : ℕ) : IsClosed (Prod.fst '' S k) := by
      let : CompactSpace (shapeBox k) :=
        isCompact_iff_compactSpace.mp (isCompact_Icc.prod isCompact_Icc)
      apply isClosedMap_fst_of_compactSpace
      have he : S k = ((fun z : GoodData (n := n) × shapeBox k ↦ z.2.val) ⁻¹' s) ∩
          ⋂ q : UnivariateML.Beta.domain, {z | UnivariateML.Beta.logLik z.1.val q.val ≤
            UnivariateML.Beta.logLik z.1.val z.2.val} := by
        ext z
        simp only [S, mem_ofPred_eq, mem_inter_iff, mem_preimage, mem_iInter, isMaxOn_iff]
        exact and_congr_right fun _ ↦ ⟨fun h q ↦ h q.val q.prop, fun h q hq ↦ h ⟨q, hq⟩⟩
      rw [he]
      refine (hs.preimage (continuous_subtype_val.comp continuous_snd)).inter
        (isClosed_iInter fun q ↦ isClosed_le
          (continuous_logLik.comp (continuous_fst.prodMk continuous_const)) ?_)
      exact continuous_logLik.comp (continuous_fst.prodMk
        ((continuous_subtype_val.comp continuous_snd).subtype_mk
          (fun z ↦ shapeBox_subset k z.2.prop)))
    have he : a ⁻¹' s = ⋃ k, Prod.fst '' S k := by
      ext x
      simp only [mem_preimage, mem_iUnion, mem_image]
      constructor
      · intro hx
        obtain ⟨k, hk⟩ := exists_mem_shapeBox ⟨a x, (ha x).1⟩
        exact ⟨k, (x, ⟨a x, hk⟩), ⟨hx, (ha x).2⟩, rfl⟩
      · rintro ⟨k, ⟨x, p⟩, hp, rfl⟩
        change p.val ∈ s ∧ IsMaxOn _ _ p.val at hp
        exact huniq x p.val ⟨shapeBox_subset k p.prop, hp.2⟩ ▸ hp.1
    rw [he]
    exact MeasurableSet.iUnion fun k ↦ (hclosed k).measurableSet
  obtain ⟨b, hb, he⟩ := (MeasurableEmbedding.subtype_coe (measurableSet_goodData n))
    |>.exists_measurable_extend ham (fun _ ↦ ⟨(1, 1)⟩)
  refine ⟨b, hb, fun x hx ↦ ?_⟩
  have hbx : b x = a ⟨x, hx⟩ := congrFun he ⟨x, hx⟩
  rw [hbx]
  exact ha ⟨x, hx⟩

private theorem finLogLikelihood_eq {n : ℕ} (x : Fin n → ℝ) (p : E) :
    finLogLikelihood logDensity x p = UnivariateML.Beta.logLik x (coords p) := by
  simp [finLogLikelihood, logDensity, pairLogDensity, UnivariateML.Beta.logLik, coords,
    Finset.sum_sub_distrib, Finset.sum_add_distrib, Finset.mul_sum, nsmul_eq_mul]

/-- A measurable sequence maximizes the beta likelihood almost surely at each
sample size at least two. -/
theorem exists_measurable_mle {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : E} (ha : 0 < p 0) (hb : 0 < p 1)
    (sample : IIDSample P (betaMeasure (p 0) (p 1))) :
    ∃ m : EstimatorSequence Ω E, ∀ n ≥ 2, ∀ᵐ ω ∂P,
      m.estimate n ω ∈ (parameter p ha hb).domain ∧
      IsMaxOn (sampleLogLikelihood sample logDensity n ω) (parameter p ha hb).domain
        (m.estimate n ω) := by
  classical
  have h (n : ℕ) : ∃ a : (Fin n → ℝ) → ℝ × ℝ, Measurable a ∧ ∀ x ∈ GoodData,
      2 ≤ n → a x ∈ UnivariateML.Beta.domain ∧
        IsMaxOn (UnivariateML.Beta.logLik x) UnivariateML.Beta.domain (a x) := by
    by_cases hn : 2 ≤ n
    · obtain ⟨a, hm, hf⟩ := exists_measurable_fin_mle (n := n) (by omega)
      exact ⟨a, hm, fun x hx _ ↦ hf x hx⟩
    · exact ⟨fun _ ↦ (1, 1), measurable_const, fun _ _ h ↦ (hn h).elim⟩
  choose a ham haf using h
  let obs (i : ℕ) := (sample.law i).aemeasurable.mk (sample.obs i)
  let x (n : ℕ) (ω : Ω) := fun i : Fin n ↦ obs i ω
  let emb (q : ℝ × ℝ) : E := WithLp.toLp 2 ![q.1, q.2]
  have hemb : Measurable emb := by
    apply (EuclideanSpace.equiv (𝕜 := ℝ) (ι := Fin 2)).symm.continuous.measurable.comp
    apply Measurable.of_eval
    intro i
    fin_cases i
    · exact measurable_fst
    · exact measurable_snd
  refine ⟨⟨fun n ω ↦ emb (a n (x n ω)), fun n ↦ hemb.comp ((ham n).comp
    (Measurable.of_eval fun i : Fin n ↦ (sample.law i).aemeasurable.measurable_mk))⟩, ?_⟩
  intro n hn
  have he : ∀ᵐ ω ∂P, ∀ i, sample.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (sample.law i).aemeasurable.ae_eq_mk
  filter_upwards [he, ae_goodData ha hb sample hn] with ω he hg
  have hx : x n ω = fun i : Fin n ↦ sample.obs i ω := funext fun i ↦ (he i).symm
  rw [← hx] at hg
  obtain ⟨hm, hmax⟩ := haf n (x n ω) hg hn
  refine ⟨hm, ?_⟩
  intro q hq
  change sampleLogLikelihood sample logDensity n ω q ≤
    sampleLogLikelihood sample logDensity n ω (emb (a n (x n ω)))
  rw [sampleLogLikelihood_eq_fin, sampleLogLikelihood_eq_fin, ← hx,
    finLogLikelihood_eq, finLogLikelihood_eq]
  exact hmax (show coords q ∈ UnivariateML.Beta.domain from hq)

/-- The measurable beta MLE exists almost surely from sample size two
onwards and has the regular inverse-information limit. -/
theorem exists_efficient_mle {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P]
    {p : E} (ha : 0 < p 0) (hr : 0 < p 1) (sample : IIDSample P (betaMeasure (p 0) (p 1))) :
    ∃ m : EstimatorSequence Ω E,
      (∀ n ≥ 2, ∀ᵐ ω ∂P, m.estimate n ω ∈ (parameter p ha hr).domain ∧
        IsMaxOn (sampleLogLikelihood sample logDensity n ω) (parameter p ha hr).domain
          (m.estimate n ω)) ∧
      Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  obtain ⟨m, hm⟩ := exists_measurable_mle ha hr sample
  have hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ (parameter p ha hr).domain ∧
      IsMaxOn (sampleLogLikelihood sample logDensity n ω) (parameter p ha hr).domain
        (m.estimate n ω))}) atTop (𝓝 0) := by
    refine tendsto_const_nhds.congr' ?_
    filter_upwards [eventually_ge_atTop (2 : ℕ)] with n hn
    exact (ae_iff.mp (hm n hn)).symm
  exact ⟨m, hm, (mle_limit ha hr sample m hmax).2⟩

end Asymptotics.Beta

end
