module

public import Asymptotics.Convex.Gaussian
public import Mathlib.Probability.Distributions.Gamma
public import Mathlib.Probability.Moments.MGFAnalytic
public import UnivariateML.Family.Gamma

import Mathlib.MeasureTheory.Measure.Prod
import Mathlib.Analysis.Calculus.Taylor
import Mathlib.LinearAlgebra.Matrix.Notation
import Mathlib.Tactic.FinCases
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic

set_option linter.style.header false

/-! # Gamma MLE, shape and rate

Both parameters are free and positive. The finite-sample statements use
positive observations and a nonempty sample. For gamma observations, a
maximizer exists uniquely almost surely for each sample size at least two.
-/

public section

open Set MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace
open scoped Matrix
open scoped ENNReal

namespace Asymptotics.Gamma

/-- The shape–rate log partition function. -/
noncomputable def logPartition (p : ℝ × ℝ) : ℝ :=
  Real.log (Real.Gamma p.1) - p.1 * Real.log p.2

private theorem gammaPDFReal_eq_exp {p : ℝ × ℝ} (hp : p ∈ UnivariateML.Gamma.domain)
    {x : ℝ} (hx : 0 < x) :
    gammaPDFReal p.1 p.2 x =
      Real.exp ((p.1 - 1) * Real.log x - p.2 * x - logPartition p) := by
  have ha : 0 < p.1 := hp.1
  have hr : 0 < p.2 := hp.2
  rw [gammaPDFReal, ite_eq_left hx.le, logPartition]
  rw [show (p.1 - 1) * Real.log x - p.2 * x - (Real.log (Real.Gamma p.1) - p.1 * Real.log p.2) =
      (Real.log p.2 * p.1 - Real.log (Real.Gamma p.1)) +
        (Real.log x * (p.1 - 1)) + -(p.2 * x) by ring]
  rw [Real.exp_add, Real.exp_add, Real.exp_sub, Real.exp_log (Real.Gamma_pos_of_pos ha),
    ← Real.rpow_def_of_pos hr, ← Real.rpow_def_of_pos hx]

/-- The uncentered one-observation sufficient statistic in direction `h`. -/
noncomputable def directionStatistic (h : ℝ × ℝ) (x : ℝ) : ℝ :=
  h.1 * Real.log x - h.2 * x

/-- The direction-wise gamma exponential tilt is integrable as soon as the
tilted coefficients are positive. Its integral is the partition ratio. -/
theorem gamma_exponential_tilt {p h : ℝ × ℝ} {t : ℝ}
    (hp : p ∈ UnivariateML.Gamma.domain) (hz : p + t • h ∈ UnivariateML.Gamma.domain) :
    Integrable (fun x ↦ Real.exp (t * directionStatistic h x)) (gammaMeasure p.1 p.2) ∧
    (∫ x, Real.exp (t * directionStatistic h x) ∂gammaMeasure p.1 p.2) =
      Real.exp (logPartition (p + t • h) - logPartition p) := by
  let z := p + t • h
  let c := logPartition z - logPartition p
  have hpdf (u : ℝ × ℝ) : Measurable (gammaPDF u.1 u.2) :=
    (measurable_gammaPDFReal _ _).ennreal_ofReal
  have hmeas : Measurable (fun x ↦ ENNReal.ofReal (Real.exp (t * directionStatistic h x))) := by
    unfold directionStatistic
    fun_prop
  have hlin : (∫⁻ x, ENNReal.ofReal (Real.exp (t * directionStatistic h x)) ∂gammaMeasure p.1 p.2) =
      ENNReal.ofReal (Real.exp c) := by
    rw [gammaMeasure, lintegral_withDensity_eq_lintegral_mul _ (hpdf p) hmeas]
    have he : (fun x : ℝ ↦ gammaPDF p.1 p.2 x *
        ENNReal.ofReal (Real.exp (t * directionStatistic h x))) =ᵐ[volume]
        fun x ↦ ENNReal.ofReal (Real.exp c) * gammaPDF z.1 z.2 x := by
      filter_upwards [(volume : Measure ℝ).ae_ne 0] with x hx
      rcases lt_or_gt_of_ne hx with hx | hx
      · simp [gammaPDF_of_neg hx]
      simp only [gammaPDF, gammaPDFReal_eq_exp hp hx, gammaPDFReal_eq_exp (p := z) hz hx,
        ← ENNReal.ofReal_mul (Real.exp_pos _).le, ← Real.exp_add]
      congr 2
      dsimp [c, logPartition, directionStatistic, z]
      ring
    simp only [Pi.mul_apply]
    rw [lintegral_congr_ae he, lintegral_const_mul _ (hpdf z),
      lintegral_gammaPDF_eq_one hz.1 hz.2, mul_one]
  have hm : AEStronglyMeasurable (fun x ↦ Real.exp (t * directionStatistic h x))
      (gammaMeasure p.1 p.2) := by
    unfold directionStatistic
    fun_prop
  have hpos : 0 ≤ᵐ[gammaMeasure p.1 p.2] fun x ↦ Real.exp (t * directionStatistic h x) :=
    ae_of_all _ fun _ ↦ (Real.exp_pos _).le
  refine ⟨⟨hm, ?_⟩, ?_⟩
  · rw [hasFiniteIntegral_iff_ofReal hpos, hlin]
    exact ENNReal.ofReal_lt_top
  · rw [integral_eq_lintegral_of_nonneg_ae hpos hm, hlin, ENNReal.toReal_ofReal (Real.exp_pos _).le]

/-- The first and second directional derivatives of the log partition are
the mean and variance of the corresponding sufficient statistic. -/
theorem directional_partition_moments {p : ℝ × ℝ} (hp : p ∈ UnivariateML.Gamma.domain)
    (h : ℝ × ℝ) :
    MemLp (directionStatistic h) 2 (gammaMeasure p.1 p.2) ∧
    deriv (fun t : ℝ ↦ logPartition (p + t • h)) 0 =
      (∫ x, directionStatistic h x ∂gammaMeasure p.1 p.2) ∧
    iteratedDeriv 2 (fun t : ℝ ↦ logPartition (p + t • h)) 0 =
      Var[directionStatistic h; gammaMeasure p.1 p.2] := by
  let ν := gammaMeasure p.1 p.2
  let : IsProbabilityMeasure ν := isProbabilityMeasure_gammaMeasure hp.1 hp.2
  have hD : IsOpen UnivariateML.Gamma.domain := isOpen_Ioi.prod isOpen_Ioi
  have hline : Continuous (fun t : ℝ ↦ p + t • h) := by fun_prop
  have hmem : ∀ᶠ t : ℝ in 𝓝 0, p + t • h ∈ UnivariateML.Gamma.domain :=
    (hD.preimage hline).mem_nhds (by simpa using hp)
  have hint : 0 ∈ interior (integrableExpSet (directionStatistic h) ν) := by
    apply mem_interior_iff_mem_nhds.mpr
    exact hmem.mono fun t ht ↦ (gamma_exponential_tilt hp ht).1
  have hcg : cgf (directionStatistic h) ν =ᶠ[𝓝 0]
      (fun t : ℝ ↦ logPartition (p + t • h) - logPartition p) := by
    filter_upwards [hmem] with t ht
    rw [cgf, mgf, (gamma_exponential_tilt hp ht).2, Real.log_exp]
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

/-- No nonzero linear combination of log observation and observation is
almost surely constant under a positive shape–rate gamma law. -/
theorem directional_variance_pos {p h : ℝ × ℝ} (hp : p ∈ UnivariateML.Gamma.domain)
    (hh : h ≠ 0) : 0 < Var[directionStatistic h; gammaMeasure p.1 p.2] := by
  let ν := gammaMeasure p.1 p.2
  let : IsProbabilityMeasure ν := isProbabilityMeasure_gammaMeasure hp.1 hp.2
  let c := ∫ x, directionStatistic h x ∂ν
  have h₂ := (directional_partition_moments hp h).1
  refine (variance_nonneg _ _).lt_of_ne' ?_
  intro hv
  have he := ae_eq_integral_of_variance_eq_zero h₂ hv
  have hp' : Measurable (gammaPDF p.1 p.2) :=
    (measurable_gammaPDFReal _ _).ennreal_ofReal
  have hae : ∀ᵐ x : ℝ ∂volume, 0 < x → directionStatistic h x = c := by
    have he' := (ae_withDensity_iff hp').mp he
    exact he'.mono fun x hx hpos ↦ hx
      (ENNReal.ofReal_pos.mpr (gammaPDFReal_pos hp.1 hp.2 hpos)).ne'
  have hEq (x : ℝ) (hx : 0 < x) : directionStatistic h x = c := by
    by_contra hne
    let W := Ioi (0 : ℝ) ∩ directionStatistic h ⁻¹' ({c} : Set ℝ)ᶜ
    have hc : ContinuousOn (directionStatistic h) (Ioi 0) := by
      unfold directionStatistic
      exact (continuousOn_const.mul (fun y hy ↦
        (Real.continuousAt_log (show y ≠ 0 from (show 0 < y from hy).ne')).continuousWithinAt)).sub
        (continuous_const.mul continuous_id).continuousOn
    have ho : IsOpen W := hc.isOpen_inter_preimage isOpen_Ioi isClosed_singleton.isOpen_compl
    have hn : W.Nonempty := ⟨x, hx, hne⟩
    have hnull : volume W = 0 := by
      have havoid : ∀ᵐ y : ℝ ∂volume, y ∉ W :=
        hae.mono fun y hy (hw : y ∈ W) ↦ hw.2 (hy hw.1)
      simpa only [not_not, ofPred_mem_eq] using ae_iff.mp havoid
    exact (ho.measure_pos (μ := (volume : Measure ℝ)) hn).ne' hnull
  have h1 := hEq 1 (by norm_num)
  have h2 := hEq 2 (by norm_num)
  have h4 := hEq 4 (by norm_num)
  have hlog : Real.log 4 = 2 * Real.log 2 := by
    rw [show (4 : ℝ) = 2 * 2 by norm_num, Real.log_mul (by norm_num) (by norm_num)]
    ring
  simp only [directionStatistic, Real.log_one, hlog, mul_zero, mul_one, zero_sub] at h1 h2 h4
  have hr : h.2 = 0 := by linarith
  have ha : h.1 = 0 := by
    have hp := Real.log_pos (show (1 : ℝ) < 2 by norm_num)
    exact (mul_eq_zero.mp (show h.1 * Real.log 2 = 0 by linarith)).resolve_right hp.ne'
  exact hh (Prod.ext ha hr)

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

private theorem analyticAt_partition_line {p h : ℝ × ℝ} {t : ℝ}
    (ht : p + t • h ∈ UnivariateML.Gamma.domain) :
    AnalyticAt ℝ (fun s : ℝ ↦ logPartition (p + s • h)) t := by
  have ha : AnalyticAt ℝ (fun s : ℝ ↦ p.1 + s * h.1) t :=
    analyticAt_const.add (analyticAt_id.mul analyticAt_const)
  have hr : AnalyticAt ℝ (fun s : ℝ ↦ p.2 + s * h.2) t :=
    analyticAt_const.add (analyticAt_id.mul analyticAt_const)
  have ha' : 0 < p.1 + t * h.1 := ht.1
  have hr' : 0 < p.2 + t * h.2 := ht.2
  have hg := (analyticAt_logGamma ha').comp
    (g := Real.log ∘ Real.Gamma) (f := fun s : ℝ ↦ p.1 + s * h.1) ha
  exact hg.sub (ha.mul (hr.log hr'))

private theorem hasDerivAt_partition_line {p h : ℝ × ℝ} {t : ℝ}
    (ht : p + t • h ∈ UnivariateML.Gamma.domain) :
    HasDerivAt (fun s : ℝ ↦ logPartition (p + s • h))
      (h.1 * (UnivariateML.Gamma.digamma (p.1 + t * h.1) - Real.log (p.2 + t * h.2)) -
        (p.1 + t * h.1) * h.2 / (p.2 + t * h.2)) t := by
  have ha : HasDerivAt (fun s : ℝ ↦ p.1 + s * h.1) h.1 t := by
    simpa using ((hasDerivAt_id t).mul_const h.1).const_add p.1
  have hr : HasDerivAt (fun s : ℝ ↦ p.2 + s * h.2) h.2 t := by
    simpa using ((hasDerivAt_id t).mul_const h.2).const_add p.2
  have hd : HasDerivAt (Real.log ∘ Real.Gamma)
      (UnivariateML.Gamma.digamma (p.1 + t * h.1)) (p.1 + t * h.1) :=
    (analyticAt_logGamma ht.1).differentiableAt.hasDerivAt
  have hr' : 0 < p.2 + t * h.2 := ht.2
  convert (hd.comp t ha).sub (ha.mul (hr.log hr'.ne')) using 1
  · rfl
  · ring

/-- The shape–rate directional Fisher information in Hessian form. -/
theorem directional_variance_eq {p : ℝ × ℝ} (hp : p ∈ UnivariateML.Gamma.domain)
    (h : ℝ × ℝ) :
    Var[directionStatistic h; gammaMeasure p.1 p.2] =
      deriv UnivariateML.Gamma.digamma p.1 * h.1 ^ 2 -
        2 * h.1 * h.2 / p.2 + p.1 * h.2 ^ 2 / p.2 ^ 2 := by
  rw [← (directional_partition_moments hp h).2.2, iteratedDeriv_succ, iteratedDeriv_one]
  have hD : IsOpen UnivariateML.Gamma.domain := isOpen_Ioi.prod isOpen_Ioi
  have hmem : ∀ᶠ t : ℝ in 𝓝 0, p + t • h ∈ UnivariateML.Gamma.domain :=
    (hD.preimage (by fun_prop : Continuous (fun t : ℝ ↦ p + t • h))).mem_nhds (by simpa using hp)
  have he : deriv (fun s : ℝ ↦ logPartition (p + s • h)) =ᶠ[𝓝 0]
      (fun t : ℝ ↦ h.1 * (UnivariateML.Gamma.digamma (p.1 + t * h.1) -
        Real.log (p.2 + t * h.2)) - (p.1 + t * h.1) * h.2 / (p.2 + t * h.2)) :=
    hmem.mono fun _ ht ↦ (hasDerivAt_partition_line ht).deriv
  rw [he.deriv_eq]
  have ha : HasDerivAt (fun s : ℝ ↦ p.1 + s * h.1) h.1 0 := by
    simpa using ((hasDerivAt_id (0 : ℝ)).mul_const h.1).const_add p.1
  have hr : HasDerivAt (fun s : ℝ ↦ p.2 + s * h.2) h.2 0 := by
    simpa using ((hasDerivAt_id (0 : ℝ)).mul_const h.2).const_add p.2
  have ha0 : 0 < p.1 := hp.1
  have hr0 : 0 < p.2 := hp.2
  have hd : HasDerivAt UnivariateML.Gamma.digamma (deriv UnivariateML.Gamma.digamma p.1) p.1 :=
    (analyticAt_logGamma ha0).deriv.differentiableAt.hasDerivAt
  have hd' : HasDerivAt UnivariateML.Gamma.digamma (deriv UnivariateML.Gamma.digamma p.1)
      (p.1 + (0 : ℝ) * h.1) := by simpa using hd
  have hr' : p.2 + (0 : ℝ) * h.2 ≠ 0 := by simpa using hr0.ne'
  have hder := (((hd'.comp 0 ha).sub (hr.log hr')).const_mul h.1).sub
    ((ha.mul_const h.2).div hr hr')
  have hderEq := hder.deriv
  change deriv (fun t : ℝ ↦ h.1 * (UnivariateML.Gamma.digamma (p.1 + t * h.1) -
    Real.log (p.2 + t * h.2)) - (p.1 + t * h.1) * h.2 / (p.2 + t * h.2)) 0 = _ at hderEq
  rw [hderEq]
  simp only [zero_mul, add_zero]
  field_simp
  ring

/-- The derivative form of the trigamma inequality follows from positivity
of the directional variance, in the direction `(1, rate / shape)`. -/
theorem one_lt_shape_mul_digamma_deriv {p : ℝ × ℝ} (hp : p ∈ UnivariateML.Gamma.domain) :
    1 < p.1 * deriv UnivariateML.Gamma.digamma p.1 := by
  have h := directional_variance_pos (h := (1, p.2 / p.1)) hp
    (fun he ↦ one_ne_zero (congrArg Prod.fst he))
  rw [directional_variance_eq hp] at h
  have ha : 0 < p.1 := hp.1
  have hr : 0 < p.2 := hp.2
  field_simp at h
  nlinarith

/-- The local root-sample-size gamma remainder after subtracting the centered
sufficient statistic is deterministic. Its quadratic coefficient is half the
directional score variance. -/
theorem partition_rootN_expansion {p : ℝ × ℝ} (hp : p ∈ UnivariateML.Gamma.domain)
    (h : ℝ × ℝ) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) *
      (logPartition (p + (Real.sqrt (n : ℝ))⁻¹ • h) - logPartition p -
        (Real.sqrt (n : ℝ))⁻¹ * ∫ x, directionStatistic h x ∂gammaMeasure p.1 p.2))
      atTop (𝓝 (Var[directionStatistic h; gammaMeasure p.1 p.2] / 2)) := by
  let f (t : ℝ) := logPartition (p + t • h)
  let s := {t : ℝ | p + t • h ∈ UnivariateML.Gamma.domain}
  have hs : IsOpen s := (isOpen_Ioi.prod isOpen_Ioi).preimage (by fun_prop)
  have h0 : (0 : ℝ) ∈ s := by simpa [s] using hp
  have hcs : Convex ℝ s := by
    have hD : Convex ℝ UnivariateML.Gamma.domain := (convex_Ioi _).prod (convex_Ioi _)
    intro x hx y hy a b ha hb hab
    have hk := hD (show p + x • h ∈ UnivariateML.Gamma.domain from hx)
      (show p + y • h ∈ UnivariateML.Gamma.domain from hy) ha hb hab
    change p + (a * x + b * y) • h ∈ UnivariateML.Gamma.domain
    convert hk using 1
    linear_combination (norm := module) -hab • p
  have hdiff : ContDiffOn ℝ 2 f s :=
    fun _ ht ↦ (analyticAt_partition_line ht).contDiffAt.contDiffWithinAt
  have hdiff0 : ContDiffAt ℝ 2 f 0 := (analyticAt_partition_line h0).contDiffAt
  obtain ⟨_, hm, hv⟩ := directional_partition_moments hp h
  have htaylor (t : ℝ) : taylorWithinEval f 2 s 0 t =
      f 0 + t * (∫ x, directionStatistic h x ∂gammaMeasure p.1 p.2) +
        t ^ 2 / 2 * Var[directionStatistic h; gammaMeasure p.1 p.2] := by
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
  have hr := ht.comp (tendsto_nhdsWithin_iff.mpr ⟨hroot, hroot.eventually (hs.mem_nhds h0)⟩)
  have hr' := hr.add_const (Var[directionStatistic h; gammaMeasure p.1 p.2] / 2)
  simp only [zero_add] at hr'
  refine hr'.congr' ?_
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  have hsq : ((Real.sqrt (n : ℝ))⁻¹) ^ 2 = (n : ℝ)⁻¹ := by
    rw [inv_pow, Real.sq_sqrt (Nat.cast_nonneg _)]
  simp only [Function.comp_apply, sub_zero, smul_eq_mul, hsq, inv_inv]
  simp only [f, zero_smul, add_zero]
  field_simp [show (n : ℝ) ≠ 0 by exact_mod_cast hn.ne']
  ring

private theorem logPartition_convex : ConvexOn ℝ UnivariateML.Gamma.domain logPartition := by
  have hD : Convex ℝ UnivariateML.Gamma.domain := (convex_Ioi (0 : ℝ)).prod (convex_Ioi (0 : ℝ))
  refine ⟨hD, ?_⟩
  intro p hp q hq a b ha hb hab
  let z := a • p + b • q
  have hz := hD hp hq ha hb hab
  let c := logPartition z - (a * logPartition p + b * logPartition q)
  have hpoint : ∀ᵐ x : ℝ ∂volume, Real.exp c * gammaPDFReal z.1 z.2 x ≤
      a * gammaPDFReal p.1 p.2 x + b * gammaPDFReal q.1 q.2 x := by
    filter_upwards [(volume : Measure ℝ).ae_ne 0] with x hx
    rcases lt_or_gt_of_ne hx with hx | hx
    · simp [gammaPDFReal, not_le.mpr hx]
    rw [gammaPDFReal_eq_exp hp hx, gammaPDFReal_eq_exp hq hx, gammaPDFReal_eq_exp hz hx]
    let k (u : ℝ × ℝ) := (u.1 - 1) * Real.log x - u.2 * x - logPartition u
    change Real.exp c * Real.exp (k z) ≤ a * Real.exp (k p) + b * Real.exp (k q)
    have he : c + k z = a * k p + b * k q := by
      dsimp [c, k, z]
      linear_combination Real.log x * hab
    rw [← Real.exp_add, he]
    exact convexOn_exp.2 (mem_univ (k p)) (mem_univ (k q)) ha hb hab
  have hlin : Real.exp c ≤ 1 := by
    have hi (u : ℝ × ℝ) (hu : u ∈ UnivariateML.Gamma.domain) :
        ∫⁻ x : ℝ, ENNReal.ofReal (gammaPDFReal u.1 u.2 x) = 1 :=
      lintegral_gammaPDF_eq_one hu.1 hu.2
    have hp0 (x : ℝ) : 0 ≤ gammaPDFReal p.1 p.2 x := gammaPDFReal_nonneg hp.1 hp.2 x
    have hq0 (x : ℝ) : 0 ≤ gammaPDFReal q.1 q.2 x := gammaPDFReal_nonneg hq.1 hq.2 x
    have hi' := lintegral_mono_ae (hpoint.mono fun x hx ↦ ENNReal.ofReal_le_ofReal hx)
    -- Pull the constant weights outside the integrals.
    have hL : ∫⁻ x : ℝ, ENNReal.ofReal (Real.exp c * gammaPDFReal z.1 z.2 x) =
        ENNReal.ofReal (Real.exp c) := by
      simp_rw [ENNReal.ofReal_mul (Real.exp_pos c).le]
      rw [lintegral_const_mul _ (by fun_prop), hi z hz, mul_one]
    have hR : ∫⁻ x : ℝ, ENNReal.ofReal
        (a * gammaPDFReal p.1 p.2 x + b * gammaPDFReal q.1 q.2 x) = 1 := by
      simp_rw [ENNReal.ofReal_add (mul_nonneg ha (hp0 _)) (mul_nonneg hb (hq0 _)),
        ENNReal.ofReal_mul ha, ENNReal.ofReal_mul hb]
      rw [lintegral_add_left (by fun_prop), lintegral_const_mul _ (by fun_prop),
        lintegral_const_mul _ (by fun_prop), hi p hp, hi q hq, mul_one, mul_one,
        ← ENNReal.ofReal_add ha hb, hab, ENNReal.ofReal_one]
    rw [hL, hR, ← ENNReal.ofReal_one] at hi'
    exact (ENNReal.ofReal_le_ofReal_iff (by norm_num : (0 : ℝ) ≤ 1)).mp hi'
  have hc : c ≤ 0 := Real.exp_le_one_iff.mp hlin
  exact sub_nonpos.mp hc

/-- The shape–rate log likelihood contribution is jointly concave. -/
theorem logDensity_concave (x : ℝ) :
    ConcaveOn ℝ UnivariateML.Gamma.domain
      (fun p ↦ UnivariateML.Gamma.logDensity p.1 p.2 x) := by
  refine ⟨logPartition_convex.1, ?_⟩
  intro p hp q hq a b ha hb hab
  have h := logPartition_convex.2 hp hq ha hb hab
  simp only [logPartition, Prod.fst_add, Prod.snd_add, Prod.smul_fst, Prod.smul_snd,
    smul_eq_mul] at h ⊢
  simp only [UnivariateML.Gamma.logDensity]
  linear_combination h - Real.log x * hab

/-- Existence of the positive shape–rate MLE is equivalent to nonconstancy. -/
theorem exists_mle_iff_nonconstant {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i) :
    (∃ p ∈ UnivariateML.Gamma.domain,
      IsMaxOn (fun q ↦ UnivariateML.Gamma.logLik x q.1 q.2) UnivariateML.Gamma.domain p) ↔
      ∃ i j, x i ≠ x j := by
  constructor
  · intro hm
    by_contra! hc
    let i : Fin n := ⟨0, hn⟩
    have he : x = fun _ ↦ x i := funext fun j ↦ hc j i
    rw [he] at hm
    exact UnivariateML.Gamma.constant_noMLE hn (hx i) hm
  · intro h
    obtain ⟨p, hp, _⟩ := UnivariateML.Gamma.jointMLE hn hx h
    exact ⟨p, hp.1, hp.2⟩

private theorem gamma_ae_pos (a r : ℝ) : ∀ᵐ x ∂gammaMeasure a r, 0 < x := by
  rw [ae_iff]
  simp only [not_lt]
  change gammaMeasure a r (Iic 0) = 0
  have h₀ : gammaMeasure a r ({0} : Set ℝ) = 0 :=
    withDensity_absolutelyContinuous _ _ (measure_singleton 0)
  have hneg : gammaMeasure a r (Iio 0) = 0 := by
    rw [gammaMeasure, withDensity_apply _ measurableSet_Iio]
    exact lintegral_gammaPDF_of_nonpos le_rfl
  rw [← Iio_union_right]
  exact le_antisymm ((measure_union_le _ _).trans (by simp [h₀, hneg])) bot_le

/-- For each sample size at least two, gamma observations yield a unique
finite positive shape–rate MLE almost surely. -/
theorem ae_exists_unique_mle {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {a r : ℝ} (ha : 0 < a) (hr : 0 < r)
    (sample : IIDSample P (gammaMeasure a r)) {n : ℕ} (hn : 2 ≤ n) :
    ∀ᵐ ω ∂P, ∃! p : ℝ × ℝ, p ∈ UnivariateML.Gamma.domain ∧
      IsMaxOn (fun q ↦ UnivariateML.Gamma.logLik (fun i : Fin n ↦ sample.obs i ω) q.1 q.2)
        UnivariateML.Gamma.domain p := by
  let ν := gammaMeasure a r
  let : IsProbabilityMeasure ν := isProbabilityMeasure_gammaMeasure ha hr
  have hpos : ∀ᵐ ω ∂P, ∀ i : ℕ, 0 < sample.obs i ω := ae_all_iff.mpr fun i ↦
    ((sample.law i).ae_iff (measurableSet_setOfPred.mp measurableSet_Ioi)).mpr (gamma_ae_pos a r)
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
  exact UnivariateML.Gamma.jointMLE hn' (fun i ↦ ho i) ⟨⟨0, hn'⟩, ⟨1, by omega⟩, hd⟩

local notation "E" => EuclideanSpace ℝ (Fin 2)

private def coords (p : E) : ℝ × ℝ := (p 0, p 1)

/-- The positive shape–rate quadrant, with the given interior truth. -/
@[expose] def parameter (p : E) (ha : 0 < p 0) (hr : 0 < p 1) : InteriorPoint E where
  domain := {q | 0 < q 0 ∧ 0 < q 1}
  isOpen_domain := (isOpen_lt continuous_const (EuclideanSpace.proj 0).continuous).inter
    (isOpen_lt continuous_const (EuclideanSpace.proj 1).continuous)
  truth := p
  truth_mem := ⟨ha, hr⟩

/-- The gamma log-density in Euclidean shape–rate coordinates. -/
@[expose] noncomputable def logDensity (x : ℝ) (p : E) : ℝ :=
  UnivariateML.Gamma.logDensity (p 0) (p 1) x

/-- The Fisher information of one gamma observation. The upper-left entry
is the derivative of digamma at the shape. -/
@[expose] noncomputable def information (p : E) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![deriv UnivariateML.Gamma.digamma (p 0), -(p 1)⁻¹;
     -(p 1)⁻¹, p 0 / (p 1) ^ 2]

/-- The centered sufficient statistic in shape–rate coordinates. -/
noncomputable def score (p : E) (x : ℝ) : E :=
  WithLp.toLp 2 ![Real.log x - ∫ y, Real.log y ∂gammaMeasure (p 0) (p 1),
    (∫ y, y ∂gammaMeasure (p 0) (p 1)) - x]

private theorem information_form (p h : E) :
    ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (information p) h, h⟫ =
      deriv UnivariateML.Gamma.digamma (coords p).1 * (coords h).1 ^ 2 -
        2 * (coords h).1 * (coords h).2 / (coords p).2 +
        (coords p).1 * (coords h).2 ^ 2 / (coords p).2 ^ 2 := by
  rw [real_inner_comm, Matrix.inner_toEuclideanCLM]
  simp [coords, information, Matrix.mulVec, dotProduct, Fin.sum_univ_two, div_eq_mul_inv]
  ring

private theorem information_posDef {p : E} (hp : coords p ∈ UnivariateML.Gamma.domain) :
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

private theorem sufficientMoments {p : E} (hp : coords p ∈ UnivariateML.Gamma.domain) :
    MemLp Real.log 2 (gammaMeasure (p 0) (p 1)) ∧
      MemLp (fun x : ℝ ↦ x) 2 (gammaMeasure (p 0) (p 1)) := by
  constructor
  · have he : directionStatistic (1, 0) = Real.log := by funext x; simp [directionStatistic]
    rw [← he]
    exact (directional_partition_moments hp (1, 0)).1
  · have he : directionStatistic (0, -1) = (fun x : ℝ ↦ x) := by funext x; simp [directionStatistic]
    rw [← he]
    exact (directional_partition_moments hp (0, -1)).1

private theorem measurable_score (p : E) : Measurable (score p) := by
  apply (EuclideanSpace.equiv (𝕜 := ℝ) (ι := Fin 2)).symm.continuous.measurable.comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · exact Real.measurable_log.sub_const _
  · exact measurable_id.const_sub _

private theorem inner_score {p : E} (hp : coords p ∈ UnivariateML.Gamma.domain) (x : ℝ) (h : E) :
    ⟪score p x, h⟫ = directionStatistic (coords h) x -
      ∫ y, directionStatistic (coords h) y ∂gammaMeasure (p 0) (p 1) := by
  let : IsProbabilityMeasure (gammaMeasure (p 0) (p 1)) :=
    isProbabilityMeasure_gammaMeasure hp.1 hp.2
  obtain ⟨hl, hx⟩ := sufficientMoments hp
  have hli := hl.integrable (by norm_num)
  have hxi := hx.integrable (by norm_num)
  simp only [directionStatistic, coords, PiLp.inner_apply, Fin.sum_univ_two, score,
    Matrix.cons_val_zero, Matrix.cons_val_one, RCLike.inner_apply, starRingEnd_apply, star_trivial]
  rw [integral_sub (hli.const_mul _) (hxi.const_mul _), integral_const_mul, integral_const_mul]
  ring

private theorem partition_remainder {p : E} (hp : coords p ∈ UnivariateML.Gamma.domain)
    (h : E) (x t : ℝ) :
    logDensity x p - logDensity x (p + t • h) + t * ⟪score p x, h⟫ =
      logPartition (coords p + t • coords h) - logPartition (coords p) -
        t * ∫ y, directionStatistic (coords h) y ∂gammaMeasure (p 0) (p 1) := by
  rw [inner_score hp]
  simp [logDensity, UnivariateML.Gamma.logDensity, logPartition, directionStatistic, coords]
  ring

/-- The centered statistic is the derivative of the log-density in every
parameter direction at the truth. -/
theorem hasDerivAt_logDensity {p : E} (ha : 0 < p 0) (hr : 0 < p 1) (x : ℝ) (h : E) :
    HasDerivAt (fun t : ℝ ↦ logDensity x (p + t • h)) ⟪score p x, h⟫ 0 := by
  have hp : coords p ∈ UnivariateML.Gamma.domain := ⟨ha, hr⟩
  have hzero : coords p + (0 : ℝ) • coords h ∈ UnivariateML.Gamma.domain := by simpa using hp
  let m := ∫ y, directionStatistic (coords h) y ∂gammaMeasure (p 0) (p 1)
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
theorem score_variance {p : E} (ha : 0 < p 0) (hr : 0 < p 1) (h : E) :
    Var[fun x ↦ ⟪score p x, h⟫; gammaMeasure (p 0) (p 1)] =
      ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (information p) h, h⟫ := by
  let : IsProbabilityMeasure (gammaMeasure (p 0) (p 1)) :=
    isProbabilityMeasure_gammaMeasure ha hr
  have hp : coords p ∈ UnivariateML.Gamma.domain := ⟨ha, hr⟩
  simp_rw [inner_score hp]
  have hi : MemLp (directionStatistic (coords h)) 2 (gammaMeasure (p 0) (p 1)) :=
    (directional_partition_moments hp (coords h)).1
  rw [variance_sub_const hi.aestronglyMeasurable, information_form]
  exact directional_variance_eq hp _

/-- Every positive shape–rate truth satisfies the regular concave likelihood
hypotheses with the gamma score and Fisher information. -/
theorem regular {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : E} (ha : 0 < p 0) (hr : 0 < p 1)
    (sample : IIDSample P (gammaMeasure (p 0) (p 1))) :
    RegularConcaveLikelihood sample (parameter p ha hr) logDensity (score p) (information p) := by
  let ν := gammaMeasure (p 0) (p 1)
  let : IsProbabilityMeasure (gammaMeasure (p 0) (p 1)) :=
    isProbabilityMeasure_gammaMeasure ha hr
  have hp : coords p ∈ UnivariateML.Gamma.domain := ⟨ha, hr⟩
  let : IsProbabilityMeasure (gammaMeasure (coords p).1 (coords p).2) :=
    isProbabilityMeasure_gammaMeasure hp.1 hp.2
  refine
    { posDef := information_posDef hp
      measurable_score := measurable_score p
      concave := ?_
      square_integrable := ?_
      centered := ?_
      variance := score_variance ha hr
      pointwise := ?_ }
  · intro h
    simp_rw [inner_score hp]
    exact ((directional_partition_moments hp (coords h)).1).sub (memLp_const _)
  · intro h
    simp_rw [inner_score hp]
    have hi : Integrable (directionStatistic (coords h)) (gammaMeasure (p 0) (p 1)) :=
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

/-- Any measurable sequence of gamma likelihood maximizers with probability
tending to one has the inverse-Fisher expansion and is consistent and
asymptotically efficient. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : E} (ha : 0 < p 0) (hr : 0 < p 1)
    (sample : IIDSample P (gammaMeasure (p 0) (p 1))) (m : EstimatorSequence Ω E)
    (hmax : Tendsto (fun n ↦ P {ω | ¬ (m.estimate n ω ∈ (parameter p ha hr).domain ∧
      IsMaxOn (sampleLogLikelihood sample logDensity n ω) (parameter p ha hr).domain
        (m.estimate n ω))}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate p n ω -
      Matrix.toEuclideanCLM (𝕜 := ℝ) (information p)⁻¹ (normalizedScore sample (score p) n ω))
      atTop (fun _ ↦ 0) ∧ Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) :=
  (regular ha hr sample).mle_limit m hmax

private theorem scoreGap_surj_pos (y : ℝ) (hy : 0 < y) :
    ∃ a > 0, UnivariateML.Gamma.scoreGap a = y := by
  obtain ⟨a, ha, hya⟩ := ((show ∀ᶠ a : ℝ in 𝓝[>] 0, 0 < a from self_mem_nhdsWithin).and
    (UnivariateML.Gamma.scoreGap_tendsto_zero.eventually (eventually_gt_atTop y))).exists
  obtain ⟨b, hb, hby⟩ := ((eventually_gt_atTop (0 : ℝ)).and
    (UnivariateML.Gamma.scoreGap_tendsto_atTop.eventually (Iio_mem_nhds hy))).exists
  have hc : ContinuousOn UnivariateML.Gamma.scoreGap (Ioi 0) := by
    intro u hu
    have hu' : 0 < u := hu
    exact ((Real.continuousAt_log hu'.ne').sub
      (analyticAt_logGamma hu').deriv.continuousAt).continuousWithinAt
  exact (convex_Ioi (0 : ℝ)).isPreconnected.intermediate_value hb ha hc ⟨hby.le, hya.le⟩

private noncomputable def shapeOfLogGap (g : ℝ) : ℝ :=
  Classical.choose (scoreGap_surj_pos (Real.exp g) (Real.exp_pos g))

private theorem shapeOfLogGap_spec (g : ℝ) :
    0 < shapeOfLogGap g ∧ UnivariateML.Gamma.scoreGap (shapeOfLogGap g) = Real.exp g :=
  Classical.choose_spec (scoreGap_surj_pos (Real.exp g) (Real.exp_pos g))

private theorem measurable_shapeOfLogGap : Measurable shapeOfLogGap := by
  apply Antitone.measurable
  intro g h hgh
  by_contra! hlt
  have hg := shapeOfLogGap_spec g
  have hh := shapeOfLogGap_spec h
  have hanti := UnivariateML.Gamma.scoreGap_strictAnti hg.1 hh.1 hlt
  rw [hg.2, hh.2] at hanti
  exact (not_lt_of_ge (Real.exp_le_exp.mpr hgh)) hanti

private theorem jointMLE_profile_spec {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) {q : ℝ × ℝ} (hq : q ∈ UnivariateML.Gamma.domain)
    (hm : IsMaxOn (fun q ↦ UnivariateML.Gamma.logLik x q.1 q.2) UnivariateML.Gamma.domain q) :
    UnivariateML.Gamma.scoreGap q.1 = UnivariateML.Gamma.jensenGap x ∧
      q.2 = UnivariateML.Gamma.rate x q.1 := by
  have hrate (k : ℝ) (hk : 0 < k) := UnivariateML.Gamma.heldShape hn hx hk
  have hqr : q.2 = UnivariateML.Gamma.rate x q.1 := by
    by_contra h
    have hs := (hrate q.1 hq.1).2 q.2 hq.2 h
    exact (not_lt_of_ge (hm (show (q.1, UnivariateML.Gamma.rate x q.1) ∈
      UnivariateML.Gamma.domain from ⟨hq.1, (hrate q.1 hq.1).1⟩))) hs
  have hprof : IsMaxOn (UnivariateML.Gamma.profile x) (Ioi 0) q.1 := by
    intro k hk
    have ht : 0 < k := hk
    have hs := hm (show (k, UnivariateML.Gamma.rate x k) ∈
      UnivariateML.Gamma.domain from ⟨ht, (hrate k ht).1⟩)
    simpa [UnivariateML.Gamma.profile, ← hqr] using hs
  have hd := (hprof.isLocalMax (Ioi_mem_nhds hq.1)).deriv_eq_zero
  rw [(UnivariateML.Gamma.hasDerivAt_profile hn hx hq.1).deriv, sub_eq_zero] at hd
  exact ⟨hd, hqr⟩

private theorem sampleLogLikelihood_eq {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {ν : Measure ℝ} (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n)
    (ω : Ω) (p : E) :
    sampleLogLikelihood sample logDensity n ω p =
      (n : ℝ) * UnivariateML.Gamma.logLik (fun i : Fin n ↦ sample.obs i ω) (p 0) (p 1) := by
  rw [sampleLogLikelihood_eq_fin]
  simp [finLogLikelihood, logDensity, UnivariateML.Gamma.logDensity, UnivariateML.Gamma.logLik,
    UnivariateML.Gamma.avg, UnivariateML.Gamma.avgLog,
    Finset.sum_sub_distrib, Finset.sum_add_distrib, ← Finset.mul_sum]
  field_simp [show (n : ℝ) ≠ 0 by exact_mod_cast hn.ne']

/-- A measurable shape–rate estimator exists which attains the likelihood
almost surely for each sample size at least two. -/
theorem exists_measurable_mle {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P]
    {p : E} (ha : 0 < p 0) (hr : 0 < p 1) (sample : IIDSample P (gammaMeasure (p 0) (p 1))) :
    ∃ m : EstimatorSequence Ω E, ∀ n ≥ 2, ∀ᵐ ω ∂P,
      m.estimate n ω ∈ (parameter p ha hr).domain ∧
      IsMaxOn (sampleLogLikelihood sample logDensity n ω) (parameter p ha hr).domain
        (m.estimate n ω) := by
  let obs (i : ℕ) : Ω → ℝ := (sample.law i).aemeasurable.mk (sample.obs i)
  let x (n : ℕ) (ω : Ω) (i : Fin n) := obs i ω
  let a (n : ℕ) (ω : Ω) := shapeOfLogGap (Real.log (UnivariateML.Gamma.jensenGap (x n ω)))
  let r (n : ℕ) (ω : Ω) := UnivariateML.Gamma.rate (x n ω) (a n ω)
  let m (n : ℕ) (ω : Ω) : E := WithLp.toLp 2 ![a n ω, r n ω]
  have hm (i : ℕ) : Measurable (obs i) := (sample.law i).aemeasurable.measurable_mk
  have hmavg (n : ℕ) : Measurable (fun ω ↦ UnivariateML.Gamma.avg (x n ω)) := by
    apply (Finset.measurable_fun_sum _ (fun (i : Fin n) _ ↦ hm i)).div_const
  have hmlog (n : ℕ) : Measurable (fun ω ↦ UnivariateML.Gamma.avgLog (x n ω)) := by
    exact (Finset.measurable_fun_sum _ (fun (i : Fin n) _ ↦
      Real.measurable_log.comp (hm i))).div_const _
  have hma (n : ℕ) : Measurable (a n) := measurable_shapeOfLogGap.comp
    (Real.measurable_log.comp ((Real.measurable_log.comp (hmavg n)).sub (hmlog n)))
  refine ⟨⟨m, fun n ↦ ?_⟩, fun n hn ↦ ?_⟩
  · apply (EuclideanSpace.equiv (𝕜 := ℝ) (ι := Fin 2)).symm.continuous.measurable.comp
    apply Measurable.of_eval
    intro i
    fin_cases i
    · exact hma n
    · exact (hma n).div (hmavg n)
  have hpos : ∀ᵐ ω ∂P, ∀ i : ℕ, 0 < sample.obs i ω := ae_all_iff.mpr fun i ↦
    ((sample.law i).ae_iff (measurableSet_setOfPred.mp measurableSet_Ioi)).mpr (gamma_ae_pos _ _)
  have hobs : ∀ᵐ ω ∂P, ∀ i : ℕ, sample.obs i ω = obs i ω := ae_all_iff.mpr fun i ↦
    (sample.law i).aemeasurable.ae_eq_mk
  filter_upwards [hpos, hobs, ae_exists_unique_mle ha hr sample hn] with ω hω hmk hmax
  obtain ⟨q, ⟨hq, hqmax⟩, _⟩ := hmax
  have hn' : 0 < n := by omega
  have hx : x n ω = fun i : Fin n ↦ sample.obs i ω := funext fun i ↦ (hmk i).symm
  have hxpos (i : Fin n) : 0 < x n ω i := by rw [hx]; exact hω i
  rw [← hx] at hqmax
  have hne := (exists_mle_iff_nonconstant hn' hxpos).mp ⟨q, hq, hqmax⟩
  have hgap : 0 < UnivariateML.Gamma.jensenGap (x n ω) := by
    obtain ⟨i, j, hij⟩ := hne
    obtain ⟨hge, heq⟩ := UnivariateML.Gamma.jensenGap_spec hn' hxpos
    exact hge.lt_of_ne fun h ↦ hij (heq.mp h.symm i j)
  obtain ⟨hqa, hqr⟩ := jointMLE_profile_spec hn' hxpos hq hqmax
  have hs := shapeOfLogGap_spec (Real.log (UnivariateML.Gamma.jensenGap (x n ω)))
  rw [Real.exp_log hgap] at hs
  have heq : a n ω = q.1 :=
    UnivariateML.Gamma.scoreGap_strictAnti.injOn hs.1 hq.1 (hs.2.trans hqa.symm)
  have hcoords : coords (m n ω) = q := Prod.ext heq (by
    change UnivariateML.Gamma.rate (x n ω) (a n ω) = q.2
    rw [heq, hqr])
  refine ⟨?_, ?_⟩
  · change coords (m n ω) ∈ UnivariateML.Gamma.domain
    rwa [hcoords]
  · intro u hu
    change sampleLogLikelihood sample logDensity n ω u ≤
      sampleLogLikelihood sample logDensity n ω (m n ω)
    rw [sampleLogLikelihood_eq sample hn', sampleLogLikelihood_eq sample hn', ← hx]
    apply mul_le_mul_of_nonneg_left _ (Nat.cast_nonneg _)
    change UnivariateML.Gamma.logLik (x n ω) (coords u).1 (coords u).2 ≤
      UnivariateML.Gamma.logLik (x n ω) (coords (m n ω)).1 (coords (m n ω)).2
    rw [hcoords]
    exact hqmax (show coords u ∈ UnivariateML.Gamma.domain from hu)

/-- The measurable gamma MLE exists almost surely from sample size two
onwards and has the regular inverse-information limit. -/
theorem exists_efficient_mle {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P]
    {p : E} (ha : 0 < p 0) (hr : 0 < p 1) (sample : IIDSample P (gammaMeasure (p 0) (p 1))) :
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

end Asymptotics.Gamma

end
