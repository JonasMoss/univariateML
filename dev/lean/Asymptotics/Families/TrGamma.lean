module

public import Asymptotics.Families.GenGamma
public import Asymptotics.Special.Binet
public import Asymptotics.Confine.Basic
public import UnivariateML.Family.TransformedGamma
public import UnivariateML.Family.GBTTrGamma
import Mathlib.Analysis.SpecialFunctions.Gamma.Deriv
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

/-! # Transformed gamma: reported-coordinate chart into Prentice gamma. -/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped InnerProductSpace
open scoped ENNReal

namespace Asymptotics.TrGamma

noncomputable section

abbrev Parameter := EuclideanSpace ℝ (Fin 3)

def domain : Set Parameter := {p | 0 < p 0 ∧ 0 < p 1 ∧ 0 < p 2}

/-- Gamma shape, power, and scale, in that order. -/
def chart (p : Parameter) : Parameter :=
  WithLp.toLp 2 ![Real.log (p 2) + Real.log (p 0) / p 1,
    1 / (p 1 * Real.sqrt (p 0)), 1 / Real.sqrt (p 0)]

def logDensity (y : ℝ) (p : Parameter) : ℝ :=
  Real.log (p 1) - Real.log (Real.Gamma (p 0)) -
    UnivariateML.TransformedGamma.loss (p 0) (p 1 * (y - Real.log (p 2)))

theorem chart_mem {p : Parameter} (hp : p ∈ domain) :
    chart p ∈ GenGamma.domain := by
  change 0 < 1 / (p 1 * Real.sqrt (p 0))
  exact one_div_pos.mpr (mul_pos hp.2.1 (Real.sqrt_pos.mpr hp.1))

theorem logDensity_eq_chart {p : Parameter} (hp : p ∈ domain) (y : ℝ) :
    logDensity y p = GenGamma.logDensity y (chart p) := by
  have hk : 0 < p 0 := hp.1
  have hb : 0 < p 1 := hp.2.1
  have hs : 0 < Real.sqrt (p 0) := Real.sqrt_pos.mpr hk
  have hsq := Real.sq_sqrt hk.le
  have hK : 1 / (1 / Real.sqrt (p 0)) ^ 2 = p 0 := by
    rw [div_pow, one_pow, hsq, one_div_one_div]
  have hQ : 1 / Real.sqrt (p 0) ≠ 0 := one_div_ne_zero hs.ne'
  have hR : |1 / Real.sqrt (p 0)| / (1 / (p 1 * Real.sqrt (p 0))) = p 1 := by
    rw [abs_of_pos (one_div_pos.mpr hs)]
    field_simp
  have hW : (1 / Real.sqrt (p 0)) / (1 / (p 1 * Real.sqrt (p 0))) *
      (y - (Real.log (p 2) + Real.log (p 0) / p 1)) =
      p 1 * (y - Real.log (p 2)) - Real.log (p 0) := by
    field_simp
    ring
  change _ = UnivariateML.GenGammaTwoPoint.logDensity
    (Real.log (p 2) + Real.log (p 0) / p 1)
    (1 / (p 1 * Real.sqrt (p 0))) (1 / Real.sqrt (p 0)) y
  rw [UnivariateML.GenGammaTwoPoint.logDensity, ite_eq_right hQ]
  dsimp only
  rw [hK, hR, hW]
  unfold logDensity UnivariateML.TransformedGamma.loss
  rw [Real.exp_sub, Real.exp_log hk]
  field_simp
  ring

def law (p : Parameter) : Measure ℝ := GenGamma.law (chart p)

theorem law_isProbabilityMeasure {p : Parameter} (hp : p ∈ domain) :
    IsProbabilityMeasure (law p) :=
  GenGamma.law_isProbabilityMeasure (chart_mem hp)

theorem integrable_logDensity_truth {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun y ↦ logDensity y p) (law p) := by
  simp_rw [logDensity_eq_chart hp]
  exact GenGamma.integrable_logDensity_truth (chart_mem hp)

/-- The inverse chart on the positive signed-shape component. -/
def unchart (q : Parameter) : Parameter :=
  WithLp.toLp 2 ![1 / (q 2)^2, q 2 / q 1,
    Real.exp (q 0 - Real.log (1 / (q 2)^2) / (q 2 / q 1))]

theorem unchart_chart {p : Parameter} (hp : p ∈ domain) :
    unchart (chart p) = p := by
  have hk : 0 < p 0 := hp.1
  have hb : 0 < p 1 := hp.2.1
  have ha : 0 < p 2 := hp.2.2
  have hs := Real.sqrt_pos.mpr hk
  have hK : 1 / (1 / Real.sqrt (p 0)) ^ 2 = p 0 := by
    rw [div_pow, one_pow, Real.sq_sqrt hk.le, one_div_one_div]
  have hB : (1 / Real.sqrt (p 0)) / (1 / (p 1 * Real.sqrt (p 0))) = p 1 := by
    field_simp
  apply WithLp.ofLp_injective
  funext i
  fin_cases i
  · exact hK
  · exact hB
  · change Real.exp (Real.log (p 2) + Real.log (p 0) / p 1 -
      Real.log (1 / (1 / Real.sqrt (p 0))^2) /
      ((1 / Real.sqrt (p 0)) / (1 / (p 1 * Real.sqrt (p 0))))) = p 2
    rw [hK, hB, add_sub_cancel_right, Real.exp_log ha]

theorem logDensity_identifiable {p q : Parameter} (hp : p ∈ domain) (hq : q ∈ domain)
    (h : (fun y ↦ logDensity y p) = fun y ↦ logDensity y q) : p = q := by
  simp_rw [logDensity_eq_chart hp, logDensity_eq_chart hq] at h
  have he := GenGamma.logDensity_identifiable (chart_mem hp) (chart_mem hq) h
  rw [← unchart_chart hp, ← unchart_chart hq, he]

theorem continuousOn_logDensity (y : ℝ) : ContinuousOn (logDensity y) domain := by
  unfold logDensity UnivariateML.TransformedGamma.loss
  have h0 := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).continuousOn (s := domain)
  have h1 := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).continuousOn (s := domain)
  have h2 := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).continuousOn (s := domain)
  have hg : ContinuousOn (fun p : Parameter ↦ Real.Gamma (p 0)) domain :=
    fun p hp ↦ ((Real.hasDerivAt_Gamma_of_pos hp.1).continuousAt.comp (f := fun r : Parameter ↦ r 0) (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).continuousAt).continuousWithinAt
  have hl := h1.log (fun p hp ↦ hp.2.1.ne')
  have ha := h2.log (fun p hp ↦ hp.2.2.ne')
  have hw := h1.mul ((continuousOn_const (c := y)).sub ha)
  exact (hl.sub (hg.log (fun p hp ↦ (Real.Gamma_pos_of_pos hp.1).ne'))).sub
    (Real.continuous_exp.comp_continuousOn hw |>.sub (h0.mul hw))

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


theorem contDiffOn_logDensity (y : ℝ) : ContDiffOn ℝ 2 (logDensity y) domain := by
  unfold logDensity UnivariateML.TransformedGamma.loss
  have h0 : ContDiff ℝ 2 (fun p : Parameter ↦ p 0) :=
    (EuclideanSpace.proj (𝕜 := ℝ) (ι := Fin 3) 0).contDiff
  have h1 : ContDiff ℝ 2 (fun p : Parameter ↦ p 1) :=
    (EuclideanSpace.proj (𝕜 := ℝ) (ι := Fin 3) 1).contDiff
  have h2 : ContDiff ℝ 2 (fun p : Parameter ↦ p 2) :=
    (EuclideanSpace.proj (𝕜 := ℝ) (ι := Fin 3) 2).contDiff
  have hg : ContDiffOn ℝ 2 (fun p : Parameter ↦ Real.log (Real.Gamma (p 0))) domain := by
    intro p hp
    exact ((analyticAt_logGamma hp.1).contDiffAt.comp p h0.contDiffAt).contDiffWithinAt
  have hl := h1.contDiffOn (s := domain) |>.log (fun p hp ↦ hp.2.1.ne')
  have ha := h2.contDiffOn (s := domain) |>.log (fun p hp ↦ hp.2.2.ne')
  have hw := h1.contDiffOn (s := domain) |>.mul ((contDiffOn_const (c := y)).sub ha)
  exact (hl.sub hg).sub (hw.exp.sub (h0.contDiffOn.mul hw))

/-- A constant envelope catches every escape whose peak tends to minus infinity. -/
def peak (p : Parameter) : ℝ :=
  Real.log (p 1) - Real.log (Real.Gamma (p 0)) +
    p 0 * Real.log (p 0) - p 0

theorem logDensity_le_peak {p : Parameter} (hp : p ∈ domain) (y : ℝ) :
    logDensity y p ≤ peak p := by
  let w := p 1 * (y - Real.log (p 2))
  have hk : 0 < p 0 := hp.1
  have h := mul_le_mul_of_nonneg_left (Real.add_one_le_exp (w - Real.log (p 0))) hk.le
  rw [Real.exp_sub, Real.exp_log hk] at h
  rw [mul_div_cancel₀ _ hk.ne'] at h
  unfold logDensity UnivariateML.TransformedGamma.loss peak
  change _ - (Real.exp w - p 0 * w) ≤ _
  linarith

theorem gamma_lower {k : ℝ} (hk : 0 < k) :
    Real.exp (-k) * k^k/k ≤ Real.Gamma k := by
  rw [Real.Gamma_eq_integral hk]
  let f (x : ℝ) := Real.exp (-x) * x^(k-1)
  let g (x : ℝ) := Real.exp (-k) * x^(k-1)
  have hf : IntegrableOn f (Ioi 0) := Real.GammaIntegral_convergent hk
  have hg : IntervalIntegrable (fun x : ℝ ↦ x^(k-1)) volume 0 k :=
    intervalIntegral.intervalIntegrable_rpow' (by linarith)
  have hg' : IntegrableOn g (Ioc 0 k) :=
    ((intervalIntegrable_iff_integrableOn_Ioc_of_le hk.le).mp hg).const_mul _
  have he : (∫ x in Ioc 0 k, g x) = Real.exp (-k)*k^k/k := by
    unfold g
    rw [integral_const_mul, ← intervalIntegral.integral_of_le hk.le,
      integral_rpow (Or.inl (by linarith : -1 < k-1))]
    rw [sub_add_cancel, Real.zero_rpow hk.ne', sub_zero]
    ring
  rw [← he]
  calc
    _ ≤ ∫ x in Ioc 0 k, f x := by
      apply integral_mono_ae hg' (hf.mono_set Ioc_subset_Ioi_self)
      filter_upwards [ae_restrict_mem measurableSet_Ioc] with x hx
      exact mul_le_mul_of_nonneg_right (Real.exp_le_exp.mpr (neg_le_neg hx.2))
        (Real.rpow_nonneg hx.1.le _)
    _ ≤ ∫ x in Ioi 0, f x := by
      apply setIntegral_mono_set hf
      · filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
        exact mul_nonneg (Real.exp_pos _).le (Real.rpow_nonneg hx.le _)
      · exact Eventually.of_forall fun _ hx ↦ hx.1

theorem peak_le_log_shape_power {p : Parameter} (hp : p ∈ domain) :
    peak p ≤ Real.log (p 1 * p 0) := by
  have hk : 0 < p 0 := hp.1
  have hb : 0 < p 1 := hp.2.1
  have h := Real.log_le_log (div_pos (mul_pos (Real.exp_pos _) (Real.rpow_pos_of_pos hk _)) hk)
    (gamma_lower hk)
  rw [Real.log_div (mul_ne_zero (Real.exp_ne_zero _) (Real.rpow_pos_of_pos hk _).ne') hk.ne',
    Real.log_mul (Real.exp_ne_zero _) (Real.rpow_pos_of_pos hk _).ne',
    Real.log_exp, Real.log_rpow hk] at h
  rw [Real.log_mul hb.ne' hk.ne']
  unfold peak
  linarith


private theorem standardize {μ σ Q y m d : ℝ} (hσ : 0 < σ) (hd : 0 < d) :
    UnivariateML.GenGammaTwoPoint.logDensity μ σ Q y =
      UnivariateML.GenGammaTwoPoint.logDensity ((μ - m) / d) (σ / d) Q ((y - m) / d) - Real.log d := by
  have harg : (((y - m) / d) - ((μ - m) / d)) / (σ / d) = (y - μ) / σ := by
    field_simp
    ring
  by_cases hQ : Q = 0
  · simp only [UnivariateML.GenGammaTwoPoint.logDensity, ite_eq_left hQ, harg]
    rw [Real.log_div hσ.ne' hd.ne']
    ring
  · have he : Q / (σ / d) * (((y - m) / d) - ((μ - m) / d)) = Q / σ * (y - μ) := by
      calc
        _ = Q * ((((y - m) / d) - ((μ - m) / d)) / (σ / d)) := by ring
        _ = _ := by rw [harg]; ring
    have hlog : Real.log (|Q| / (σ / d)) = Real.log (|Q| / σ) + Real.log d := by
      rw [div_div_eq_mul_div, mul_div_assoc, Real.log_mul (abs_ne_zero.mpr hQ)
        (div_ne_zero hd.ne' hσ.ne'), Real.log_div hd.ne' hσ.ne',
        Real.log_div (abs_ne_zero.mpr hQ) hσ.ne']
      ring
    simp only [UnivariateML.GenGammaTwoPoint.logDensity, ite_eq_right hQ, he, hlog]
    ring


/-- A uniform two-observation envelope, including the high-peak regimes.
The observations here are on the logarithmic scale. -/
theorem pairLogDensity_lt {p : Parameter} (hp : p ∈ domain) {x y : ℝ} (hxy : x < y) :
    (logDensity x p + logDensity y p) / 2 < -1 - Real.log ((y-x)/2) := by
  let q := chart p
  let m := (x+y)/2
  let d := (y-x)/2
  have hd : 0 < d := by dsimp [d]; linarith
  have hσ : 0 < q 1 := chart_mem hp
  have hx : (x-m)/d = -1 := by dsimp [m,d]; field_simp; ring
  have hy : (y-m)/d = 1 := by dsimp [m,d]; field_simp; ring
  rw [logDensity_eq_chart hp, logDensity_eq_chart hp]
  change (UnivariateML.GenGammaTwoPoint.logDensity (q 0) (q 1) (q 2) x +
    UnivariateML.GenGammaTwoPoint.logDensity (q 0) (q 1) (q 2) y)/2 < _
  rw [standardize hσ hd (m := m), standardize hσ hd (m := m), hx, hy]
  have h := UnivariateML.GenGammaTwoPoint.logLik_lt_face
    (p := ((q 0-m)/d,q 1/d,q 2)) (div_pos hσ hd)
  unfold UnivariateML.GenGammaTwoPoint.logLik at h
  change _ < -1 - Real.log d
  linarith

/-- Exponential and exponential times the coordinate are independent
of the affine functions when the exponential rate is nonzero. -/
private theorem exp_affine_independent {b A B C D K : ℝ} (hb : b ≠ 0)
    (h : ∀ z : ℝ, A + B*z + (C+D*z)*Real.exp (b*z) = K) :
    B = 0 ∧ C = 0 ∧ D = 0 := by
  let f (z : ℝ) := A + B*z + (C+D*z)*Real.exp (b*z)
  let g (z : ℝ) := B + (D + b*(C+D*z))*Real.exp (b*z)
  have hd (z : ℝ) : HasDerivAt f (g z) z := by
    have hz := hasDerivAt_id z
    have hB := (hz.const_mul B).const_add A
    have hC := (hz.const_mul D).const_add C
    have he := (hz.const_mul b).exp
    refine (hB.add (hC.mul he)).congr_deriv ?_
    simp only [g, id_eq, mul_one]
    ring
  have hg (z : ℝ) : g z = 0 := by
    have hf : f = fun _ ↦ K := funext h
    rw [← (hd z).deriv, hf, deriv_const]
  have hd2 (z : ℝ) : HasDerivAt g
      ((2*b*D+b^2*(C+D*z))*Real.exp (b*z)) z := by
    have hz := hasDerivAt_id z
    have hC := (((hz.const_mul D).const_add C).const_mul b).const_add D
    have he := (hz.const_mul b).exp
    refine ((hC.mul he).const_add B).congr_deriv ?_
    simp only [id_eq, mul_one]
    ring
  have hz (z : ℝ) : 2*b*D+b^2*(C+D*z) = 0 := by
    have heq : g = fun _ ↦ 0 := funext hg
    have he := (hd2 z).deriv
    rw [heq, deriv_const] at he
    exact (mul_eq_zero.mp he.symm).resolve_right (Real.exp_ne_zero _)
  have hD : D = 0 := by
    have he : b^2*D = 0 := by
      linear_combination hz 1 - hz 0
    exact (mul_eq_zero.mp he).resolve_left (pow_ne_zero 2 hb)
  have hC : C = 0 := by
    have he := hz 0
    simp [hD, hb] at he
    exact he
  have hB := hg 0
  simp [g, hC, hD] at hB
  exact ⟨hB,hC,hD⟩

/-- Score coordinates for shape, power and scale. -/
def score (y : ℝ) (p : Parameter) : Parameter :=
  let z := y - Real.log (p 2)
  let E := Real.exp (p 1*z)
  WithLp.toLp 2 ![p 1*z - deriv Real.Gamma (p 0)/Real.Gamma (p 0),
    1/p 1 + (p 0-E)*z, p 1*(E-p 0)/p 2]

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)

theorem hasFDerivAt_logDensity {p : Parameter} (hp : p ∈ domain) (y : ℝ) :
    HasFDerivAt (logDensity y) (innerSL ℝ (score y p)) p := by
  have h0 := (pr 0).hasFDerivAt (x := p)
  have h1 := (pr 1).hasFDerivAt (x := p)
  have h2 := (pr 2).hasFDerivAt (x := p)
  have hg := ((Real.hasDerivAt_Gamma_of_pos hp.1).log
    (Real.Gamma_pos_of_pos hp.1).ne').comp_hasFDerivAt p h0
  rw [← (Real.hasDerivAt_Gamma_of_pos hp.1).deriv] at hg
  have hz := (h2.log hp.2.2.ne').const_sub y
  have hw := h1.mul hz
  have h := ((h1.log hp.2.1.ne').sub hg).sub (hw.exp.sub (h0.mul hw))
  unfold logDensity UnivariateML.TransformedGamma.loss
  refine h.congr_fderiv ?_
  apply ContinuousLinearMap.ext
  intro v
  simp [score, PiLp.inner_apply, Fin.sum_univ_three, sub_apply, smul_apply]
  ring

/-- No nonzero linear combination of reported-coordinate scores is constant. -/
theorem score_projection_constant {p : Parameter} (hp : p ∈ domain)
    (v : Parameter) {K : ℝ}
    (h : ∀ y : ℝ, ∑ i, score y p i * v i = K) : v = 0 := by
  have hb : p 1 ≠ 0 := hp.2.1.ne'
  have ha : p 2 ≠ 0 := hp.2.2.ne'
  have he (z : ℝ) :
      (-(deriv Real.Gamma (p 0)/Real.Gamma (p 0))*v 0 + (1/p 1)*v 1 -
        p 1*p 0/p 2*v 2) +
      (p 1*v 0+p 0*v 1)*z +
      (p 1/p 2*v 2 + (-v 1)*z)*Real.exp (p 1*z) = K := by
    have hh := h (z + Real.log (p 2))
    rw [Fin.sum_univ_three] at hh
    change (p 1*(z + Real.log (p 2)-Real.log (p 2)) -
        deriv Real.Gamma (p 0)/Real.Gamma (p 0))*v 0 +
      (1/p 1 + (p 0-Real.exp (p 1*(z + Real.log (p 2)-Real.log (p 2))))*
        (z + Real.log (p 2)-Real.log (p 2)))*v 1 +
      (p 1*(Real.exp (p 1*(z + Real.log (p 2)-Real.log (p 2)))-p 0)/p 2)*v 2 = K at hh
    rw [add_sub_cancel_right] at hh
    linear_combination hh
  obtain ⟨hB,hC,hD⟩ := exp_affine_independent hb he
  have hv1 : v 1 = 0 := neg_eq_zero.mp hD
  have hv0 : v 0 = 0 := by
    simpa [hv1,hb] using hB
  have hv2 : v 2 = 0 := by
    simpa [hb,ha] using hC
  apply WithLp.ofLp_injective
  funext i
  fin_cases i
  · exact hv0
  · exact hv1
  · exact hv2


theorem isOpen_domain : IsOpen domain := by
  have ho (i : Fin 3) : IsOpen {p : Parameter | 0 < p i} :=
    isOpen_lt continuous_const (PiLp.continuous_apply 2 _ i)
  exact (ho 0).inter ((ho 1).inter (ho 2))

theorem differentiableAt_chart {p : Parameter} (hp : p ∈ domain) :
    DifferentiableAt ℝ chart p := by
  have h0 : DifferentiableAt ℝ (fun q : Parameter ↦ q 0) p := (pr 0).differentiableAt
  have h1 : DifferentiableAt ℝ (fun q : Parameter ↦ q 1) p := (pr 1).differentiableAt
  have h2 : DifferentiableAt ℝ (fun q : Parameter ↦ q 2) p := (pr 2).differentiableAt
  have hs : DifferentiableAt ℝ (fun q : Parameter ↦ Real.sqrt (q 0)) p := h0.sqrt hp.1.ne'
  have hsp := Real.sqrt_pos.mpr hp.1
  have hlog0 : DifferentiableAt ℝ (fun q : Parameter ↦ Real.log (q 0)) p := h0.log hp.1.ne'
  have h01 : DifferentiableAt ℝ (fun q : Parameter ↦ Real.log (q 0) / q 1) p := by
    have hi : DifferentiableAt ℝ (fun q : Parameter ↦ (q 1)⁻¹) p :=
      ((hasDerivAt_inv hp.2.1.ne').comp_hasFDerivAt p (pr 1).hasFDerivAt).differentiableAt
    simpa only [div_eq_mul_inv] using hlog0.fun_mul hi
  have h12 : DifferentiableAt ℝ (fun q : Parameter ↦ q 1 * Real.sqrt (q 0)) p := h1.fun_mul hs
  have ha : DifferentiableAt ℝ (fun q : Parameter ↦ Real.log (q 2) + Real.log (q 0) / q 1) p :=
    (h2.log hp.2.2.ne').fun_add h01
  have hb : DifferentiableAt ℝ (fun q : Parameter ↦ 1 / (q 1 * Real.sqrt (q 0))) p := by
    simpa only [one_div, Function.comp_def] using
      ((hasDerivAt_inv (mul_ne_zero hp.2.1.ne' hsp.ne')).comp_hasFDerivAt p h12.hasFDerivAt).differentiableAt
  have hq : DifferentiableAt ℝ (fun q : Parameter ↦ 1 / Real.sqrt (q 0)) p := by
    simpa only [one_div, Function.comp_def] using
      ((hasDerivAt_inv hsp.ne').comp_hasFDerivAt p hs.hasFDerivAt).differentiableAt
  rw [← differentiableWithinAt_univ, differentiableWithinAt_piLp]
  intro i
  fin_cases i
  · exact ha.differentiableWithinAt
  · exact hb.differentiableWithinAt
  · exact hq.differentiableWithinAt

theorem score_projection_eq_chart {p : Parameter} (hp : p ∈ domain)
    (y : ℝ) (v : Parameter) :
    ⟪score y p,v⟫_ℝ = ⟪GenGamma.score y (chart p),fderiv ℝ chart p v⟫_ℝ := by
  have hq : chart p 2 ≠ 0 := one_div_ne_zero (Real.sqrt_pos.mpr hp.1).ne'
  have hd := (GenGamma.hasFDerivAt_logDensity_of_ne_zero (chart_mem hp) hq y).comp p
      (differentiableAt_chart hp).hasFDerivAt
  have he : (GenGamma.logDensity y) ∘ chart =ᶠ[𝓝 p] logDensity y := by
    filter_upwards [isOpen_domain.mem_nhds hp] with q hq
    exact (logDensity_eq_chart hq y).symm
  have h := (hasFDerivAt_logDensity hp y).unique (hd.congr_of_eventuallyEq he.symm)
  exact congrArg (fun f : Parameter →L[ℝ] ℝ ↦ f v) h

theorem continuous_score (p : Parameter) : Continuous (fun y ↦ score y p) := by
  unfold score
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i <;> fun_prop

theorem score_projection_memLp {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    MemLp (fun y ↦ ⟪score y p,v⟫_ℝ) 2 (law p) := by
  simp_rw [score_projection_eq_chart hp]
  exact GenGamma.score_projection_memLp (GenGamma.score_memLp (chart_mem hp)) _

theorem score_mean {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    (∫ y, ⟪score y p,v⟫_ℝ ∂law p) = 0 := by
  simp_rw [score_projection_eq_chart hp]
  exact GenGamma.score_mean (chart_mem hp) _


theorem score_memLp {p : Parameter} (hp : p ∈ domain) (i : Fin 3) :
    MemLp (fun y ↦ score y p i) 2 (law p) := by
  let v : Parameter := WithLp.toLp 2 (Pi.single i 1)
  have h := score_projection_memLp hp v
  convert h using 1
  funext y
  simp [PiLp.inner_apply, v, Finset.sum_ite_eq']

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)


def information (p : Parameter) : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ cov[fun y ↦ score y p i, fun y ↦ score y p j; law p]

theorem score_variance {p : Parameter} (hp : p ∈ domain) (v : Parameter) :
    Var[fun y ↦ ⟪score y p, v⟫_ℝ; law p] = ⟪op (information p) v, v⟫_ℝ := by
  let := law_isProbabilityMeasure hp
  have h := score_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v), Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply, Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left, covariance_mul_const_right, Matrix.mulVec, dotProduct,
    Finset.mul_sum, information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem information_posDef {p : Parameter} (hp : p ∈ domain) :
    (information p).PosDef := by
  let := law_isProbabilityMeasure hp
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_, ?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply, information, covariance_comm]
  intro x hx
  let v : Parameter := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun y ↦ ⟪score y p, v⟫_ℝ; law p] by
    rw [score_variance hp, real_inner_comm, Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp v) hzero
  have hac : (volume : Measure ℝ) ≪ law p := by
    unfold law GenGamma.law
    apply withDensity_absolutelyContinuous'
      (GenGamma.measurable_logDensity (chart p) |>.exp.ennreal_ofReal.aemeasurable)
    exact Filter.Eventually.of_forall fun y ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    ((continuous_score p).inner continuous_const) continuous_const
  have hc (y : ℝ) : ∑ i, score y p i * v i = ∫ y, ⟪score y p, v⟫_ℝ ∂law p := by
    simpa [PiLp.inner_apply, Real.inner_apply, mul_comm] using congrFun he y
  exact hx (congrArg WithLp.ofLp (score_projection_constant hp v hc))

theorem scoreMoments {p : Parameter} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun y ↦ score y p) (information p) :=
  ⟨information_posDef hp, (continuous_score p).measurable,
    score_projection_memLp hp, score_mean hp, score_variance hp⟩


theorem inverse_information_score_clt {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) :
    TendstoInDistribution
      (fun n ω ↦ op (information p)⁻¹ (normalizedScore sample (fun y ↦ score y p) n ω))
      atTop id (fun _ ↦ P) (multivariateGaussian 0 (information p)⁻¹) :=
  (scoreMoments hp).inverse_information_clt sample

theorem measurable_logDensity (p : Parameter) : Measurable (fun y ↦ logDensity y p) := by
  unfold logDensity UnivariateML.TransformedGamma.loss
  fun_prop

theorem law_eq_withDensity {p : Parameter} (hp : p ∈ domain) :
    law p = volume.withDensity (fun y ↦ ENNReal.ofReal (Real.exp (logDensity y p))) := by
  unfold law GenGamma.law
  simp_rw [logDensity_eq_chart hp]

/-- Exponential moments on the log-data axis, from an exact gamma-shape tilt.
This supplies all positive exponential moments and sufficiently small
negative exponential moments at every interior truth. -/
theorem integrable_exp {p : Parameter} (hp : p ∈ domain) {t : ℝ}
    (ht : 0 < p 0 + t / p 1) :
    Integrable (fun y ↦ Real.exp (t*y)) (law p) := by
  let q : Parameter := WithLp.toLp 2 ![p 0 + t/p 1,p 1,p 2]
  have hq : q ∈ domain := ⟨ht,hp.2.1,hp.2.2⟩
  let c := Real.log (Real.Gamma (q 0)) - Real.log (Real.Gamma (p 0)) + t*Real.log (p 2)
  have he (y : ℝ) : logDensity y p + t*y = c + logDensity y q := by
    unfold logDensity UnivariateML.TransformedGamma.loss c
    change _ = Real.log (Real.Gamma (p 0 + t/p 1)) - Real.log (Real.Gamma (p 0)) +
        t*Real.log (p 2) + (Real.log (p 1) - Real.log (Real.Gamma (p 0 + t/p 1)) -
        (Real.exp (p 1*(y-Real.log (p 2))) - (p 0+t/p 1)*(p 1*(y-Real.log (p 2)))))
    field_simp [hp.2.1.ne']
    ring
  have hqprob := law_isProbabilityMeasure hq
  have hnorm : (∫⁻ y, ENNReal.ofReal (Real.exp (logDensity y q))) = 1 := by
    have hh : law q univ = 1 := hqprob.measure_univ
    rw [law_eq_withDensity hq, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ] at hh
    exact hh
  refine (lintegral_ofReal_ne_top_iff_integrable (by fun_prop)
    (ae_of_all _ fun y ↦ (Real.exp_pos (t*y)).le)).mp ?_
  rw [law_eq_withDensity hp, lintegral_withDensity_eq_lintegral_mul _
    (measurable_logDensity p |>.exp.ennreal_ofReal) (by fun_prop)]
  change (∫⁻ y : ℝ, ENNReal.ofReal (Real.exp (logDensity y p)) *
    ENNReal.ofReal (Real.exp (t*y))) ≠ ⊤
  simp_rw [← ENNReal.ofReal_mul (Real.exp_pos _).le, ← Real.exp_add, he,
    Real.exp_add, ENNReal.ofReal_mul (Real.exp_pos _).le]
  rw [lintegral_const_mul' _ _ ENNReal.ofReal_ne_top, hnorm, mul_one]
  exact ENNReal.ofReal_ne_top


theorem expSet_interior {p : Parameter} (hp : p ∈ domain) {t : ℝ}
    (ht : 0 < p 0 + t / p 1) :
    t ∈ _root_.interior (integrableExpSet (fun y : ℝ ↦ y) (law p)) := by
  apply interior_mono (s := {u : ℝ | 0 < p 0 + u/p 1})
  · intro u hu
    exact integrable_exp hp hu
  · have ho : IsOpen {u : ℝ | 0 < p 0 + u/p 1} :=
      isOpen_lt continuous_const (by fun_prop)
    exact ho.interior_eq.symm ▸ ht

theorem integrable_logDensity {p q : Parameter} (hp : p ∈ domain) (hq : q ∈ domain) :
    Integrable (fun y ↦ logDensity y q) (law p) := by
  let := law_isProbabilityMeasure hp
  have hy : Integrable (fun y : ℝ ↦ y) (law p) :=
    integrable_of_mem_interior_integrableExpSet
      (expSet_interior hp (by simpa using hp.1 : 0 < p 0 + 0 / p 1))
  have he : Integrable (fun y ↦ Real.exp (q 1*y)) (law p) :=
    integrable_exp hp (add_pos hp.1 (div_pos hq.2.1 hp.2.1))
  have he' : Integrable (fun y ↦ Real.exp (q 1*(y-Real.log (q 2)))) (law p) := by
    refine (he.mul_const (Real.exp (-(q 1*Real.log (q 2))))).congr (ae_of_all _ fun y ↦ ?_)
    change Real.exp (q 1*y) * Real.exp (-(q 1*Real.log (q 2))) = _
    rw [← Real.exp_add]
    congr 1
    ring
  have hz := ((hy.sub (integrable_const (Real.log (q 2)))).const_mul (q 1)).const_mul (q 0)
  exact (integrable_const (Real.log (q 1)-Real.log (Real.Gamma (q 0)))).sub (he'.sub hz)

theorem continuous_logDensity (p : Parameter) : Continuous (fun y ↦ logDensity y p) := by
  unfold logDensity UnivariateML.TransformedGamma.loss
  fun_prop

theorem integral_exp_logDensity {p : Parameter} (hp : p ∈ domain) :
    (∫ y, Real.exp (logDensity y p)) = 1 := by
  have hprob := law_isProbabilityMeasure hp
  have hl : (∫⁻ y, ENNReal.ofReal (Real.exp (logDensity y p))) = 1 := by
    have hh : law p univ = 1 := hprob.measure_univ
    rw [law_eq_withDensity hp, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ] at hh
    exact hh
  rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun _ ↦ (Real.exp_pos _).le)
    (measurable_logDensity p).exp.aestronglyMeasurable, hl]
  simp

theorem integrable_exp_logDensity {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun y ↦ Real.exp (logDensity y p)) := by
  have hprob := law_isProbabilityMeasure hp
  have hl : (∫⁻ y, ENNReal.ofReal (Real.exp (logDensity y p))) = 1 := by
    have hh : law p univ = 1 := hprob.measure_univ
    rw [law_eq_withDensity hp, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ] at hh
    exact hh
  exact (lintegral_ofReal_ne_top_iff_integrable (measurable_logDensity p).exp.aestronglyMeasurable
    (ae_of_all _ fun _ ↦ (Real.exp_pos _).le)).mp (by rw [hl]; exact ENNReal.one_ne_top)


/-- Strict population separation by normalized, identifiable densities. -/
theorem integral_logDensity_lt {p q : Parameter} (hp : p ∈ domain) (hq : q ∈ domain)
    (hne : q ≠ p) :
    (∫ y, logDensity y q ∂law p) < ∫ y, logDensity y p ∂law p := by
  let f := fun y : ℝ ↦ Real.exp (logDensity y p)
  let r := fun y : ℝ ↦ Real.exp (logDensity y q)
  let F := fun y ↦ r y - f y - f y * (logDensity y q - logDensity y p)
  have hf (y : ℝ) : 0 < f y := Real.exp_pos _
  have hr (y : ℝ) : 0 < r y := Real.exp_pos _
  have hc1 : Continuous f := Real.continuous_exp.comp (continuous_logDensity p)
  have hc2 : Continuous r := Real.continuous_exp.comp (continuous_logDensity q)
  have hF : Continuous F := (hc2.sub hc1).sub
    (hc1.mul ((continuous_logDensity q).sub (continuous_logDensity p)))
  have hweight : Integrable (fun y ↦ f y * (logDensity y q - logDensity y p)) := by
    have h := (integrable_logDensity hp hq).sub (integrable_logDensity hp hp)
    rw [law_eq_withDensity hp, integrable_withDensity_iff_integrable_smul'
      ((measurable_logDensity p).exp.ennreal_ofReal)
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at h
    simpa [f, ENNReal.toReal_ofReal (hf _).le, smul_eq_mul] using h
  have hf_i : Integrable f := integrable_exp_logDensity hp
  have hr_i : Integrable r := integrable_exp_logDensity hq
  have he (y : ℝ) : F y = f y * (r y / f y - 1 - Real.log (r y / f y)) := by
    change r y - f y - f y * (logDensity y q - logDensity y p) = _
    rw [Real.log_div (hr y).ne' (hf y).ne']
    change _ = f y * (r y / f y - 1 -
      (Real.log (Real.exp (logDensity y q)) - Real.log (Real.exp (logDensity y p))))
    rw [Real.log_exp, Real.log_exp]
    field_simp [(hf y).ne']
  have hn (y : ℝ) : 0 ≤ F y := by
    rw [he]
    exact mul_nonneg (hf y).le (sub_nonneg.mpr (Real.log_le_sub_one_of_pos (div_pos (hr y) (hf y))))
  obtain ⟨y,hy⟩ : ∃ y, f y ≠ r y := by
    by_contra! h
    exact hne ((logDensity_identifiable hp hq
      (funext fun y ↦ Real.exp_injective (h y))).symm)
  have hstrict : 0 < F y := by
    rw [he]
    have hd : r y / f y ≠ 1 := by
      intro h
      exact hy ((div_eq_iff (hf y).ne').mp h |>.trans (one_mul _) |>.symm)
    exact mul_pos (hf y) (sub_pos.mpr (Real.log_lt_sub_one_of_pos (div_pos (hr y) (hf y)) hd))
  have hpos := integral_pos_of_integrable_nonneg_ne_zero hF ((hr_i.sub hf_i).sub hweight)
    hn (x := y) hstrict.ne'
  have hI (g : ℝ → ℝ) : (∫ y, g y ∂law p) = ∫ y, f y * g y := by
    rw [law_eq_withDensity hp, integral_withDensity_eq_integral_toReal_smul
      ((measurable_logDensity p).exp.ennreal_ofReal)
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    congr 1
    funext y
    simp [f, ENNReal.toReal_ofReal (hf y).le, smul_eq_mul]
  rw [show (∫ y, F y) = (∫ y, r y - f y) -
      ∫ y, f y * (logDensity y q - logDensity y p) from
      integral_sub (hr_i.sub hf_i) hweight,
    integral_sub hr_i hf_i,
    show (∫ y, r y) = 1 from integral_exp_logDensity hq,
    show (∫ y, f y) = 1 from integral_exp_logDensity hp,
    ← hI, integral_sub (integrable_logDensity hp hq) (integrable_logDensity hp hp)] at hpos
  linarith


theorem continuousOn_peak : ContinuousOn peak domain := by
  have h0 := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 0).continuousOn (s := domain)
  have h1 := (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1).continuousOn (s := domain)
  have hg : ContinuousOn (fun p : Parameter ↦ Real.log (Real.Gamma (p 0))) domain := by
    intro p hp
    exact ((analyticAt_logGamma hp.1).continuousAt.comp
      (f := fun q : Parameter ↦ q 0)
      (PiLp.continuous_apply 2 _ 0).continuousAt).continuousWithinAt
  unfold peak
  exact ((h1.log (fun p hp ↦ hp.2.1.ne')).sub hg |>.add
    (h0.mul (h0.log (fun p hp ↦ hp.1.ne')))).sub h0

/-- The compact part of Wald separation, on any compact subset of the
positive parameter domain. -/
theorem compact_excludes {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) {K A : Set Parameter}
    (hK : IsCompact K) (hKD : K ⊆ domain) (hA : IsCompact A) (hAK : A ⊆ K)
    (hpA : p ∉ A) : ∃ δ > 0, Excludes P (meanGap sample logDensity p) A δ := by
  let := law_isProbabilityMeasure hp
  obtain ⟨c,hc⟩ := hK.bddAbove_image (continuousOn_peak.mono hKD)
  apply compact_excludes_of_continuous sample hA hAK hpA (measurable_logDensity p)
    (integrable_logDensity_truth hp) (fun q _ ↦ measurable_logDensity q)
    (fun q hq ↦ integrable_logDensity hp (hKD hq))
    (fun y ↦ (continuousOn_logDensity y).mono hKD)
  · intro q hq
    refine ⟨univ,fun _ ↦ c,isOpen_univ,mem_univ _,integrable_const _,?_⟩
    exact ae_of_all _ fun y r hr ↦ (logDensity_le_peak (hKD hr.1) y).trans
      (hc (mem_image_of_mem _ hr.1))
  · exact fun q hq hn ↦ integral_logDensity_lt hp (hKD hq) hn


/-- Exact transfer of the existing finite-sample objective to log observations. -/
theorem mean_logDensity_eq_logLik {n : ℕ} (x : Fin n → ℝ) (hn : 0 < n)
    (p : Parameter) :
    (∑ i, logDensity (Real.log (x i)) p) / n =
      UnivariateML.TransformedGamma.logLik x (p 0) (p 1) (p 2) +
      UnivariateML.Gamma.avgLog x := by
  have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  unfold logDensity UnivariateML.TransformedGamma.logLik UnivariateML.Gamma.avg
  simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
    nsmul_eq_mul]
  field_simp
  ring


/-- The existence-library large-power bound in the log-observation chart.
The collar radius can depend on the block. -/
theorem power_exterior {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (j : Fin n) (hj : ∀ i, y i ≤ y j)
    {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ b : ℝ in atTop, ∀ k > 0, ∀ a > 0,
      (∑ i, logDensity (y i) (WithLp.toLp 2 ![k,b,a])) / n <
        Real.log (y j - UnivariateML.Gamma.avg y)⁻¹ - 1 + ε := by
  let x : Fin n → ℝ := fun i ↦ Real.exp (y i)
  have hx : ∀ i, 0 < x i := fun i ↦ Real.exp_pos _
  have hxne : ∃ i j, x i ≠ x j := by
    obtain ⟨i,j,h⟩ := hne
    exact ⟨i,j,fun he ↦ h (Real.exp_injective he)⟩
  have hj' : ∀ i, Real.log (x i) ≤ Real.log (x j) := by
    simpa [x] using hj
  have he : UnivariateML.Gamma.avgLog x = UnivariateML.Gamma.avg y := by
    simp [UnivariateML.Gamma.avgLog,x]
  filter_upwards [UnivariateML.GBTTrGamma.power_exterior hn hx hxne j hj' hε] with b hb
  intro k hk a ha
  let p : Parameter := WithLp.toLp 2 ![k,b,a]
  have h := mean_logDensity_eq_logLik x hn p
  have hh := hb k hk a ha
  change _ < _ at hh
  simp only [x, Real.log_exp, he] at h hh
  change (∑ i, logDensity (y i) p) / n = _ at h
  change (∑ i, logDensity (y i) p) / n < _
  rw [h]
  change UnivariateML.TransformedGamma.logLik x k b a + _ < _
  linarith


/-- The lognormal collar, with the variance of the log data in the bound. -/
theorem lognormal_exterior {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {ε : ℝ} (hε : 0 < ε) :
    let V := UnivariateML.Gamma.avg (fun i ↦ (y i - UnivariateML.Gamma.avg y)^2)
    ∀ᶠ b : ℝ in 𝓝[>] 0, ∀ k > 0, ∀ a > 0,
      (∑ i, logDensity (y i) (WithLp.toLp 2 ![k,b,a])) / n <
        -Real.log (2 * Real.pi) / 2 - Real.log V / 2 - 1/2 + ε := by
  intro V
  let x : Fin n → ℝ := fun i ↦ Real.exp (y i)
  have hx : ∀ i, 0 < x i := fun i ↦ Real.exp_pos _
  have hxne : ∃ i j, x i ≠ x j := by
    obtain ⟨i,j,h⟩ := hne
    exact ⟨i,j,fun he ↦ h (Real.exp_injective he)⟩
  have he : UnivariateML.Gamma.avgLog x = UnivariateML.Gamma.avg y := by
    simp [UnivariateML.Gamma.avgLog,x]
  filter_upwards [UnivariateML.GBTTrGamma.lognormal_exterior hn hx hxne hε] with b hb
  intro k hk a ha
  let p : Parameter := WithLp.toLp 2 ![k,b,a]
  have h := mean_logDensity_eq_logLik x hn p
  have hh := hb k hk a ha
  change _ < _ at hh
  simp only [x, Real.log_exp, he] at h hh
  change (∑ i, logDensity (y i) p) / n = _ at h
  change (∑ i, logDensity (y i) p) / n < _
  rw [h]
  change UnivariateML.TransformedGamma.logLik x k b a + _ < _
  dsimp [V]
  linarith


/-- Large-power likelihood bound from only an empirical mean and the
empirical mass above a fixed threshold. No sample-maximum radius occurs. -/
theorem mean_logDensity_le_of_upper_mass {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {ν : Measure ℝ} (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n) (ω : Ω)
    {q : Parameter} (hq : q ∈ domain) {T m r M : ℝ}
    (hr : 0 < r) (hM : 0 < M)
    (hm : empiricalMean sample id n ω ≤ m)
    (hMass : r ≤ empiricalMean sample ((Ici T).indicator (fun _ ↦ (1 : ℝ))) n ω)
    (hgap : q 1 * M ≤ q 1 * (T-m) + Real.log r) :
    empiricalMean sample (fun y ↦ logDensity y q) n ω ≤ -Real.log M - 1 := by
  let k := q 0
  let b := q 1
  let a := q 2
  let W := Real.exp (b*(T-Real.log a))
  have hk : 0 < k := hq.1
  have hb : 0 < b := hq.2.1
  have hw : 0 < W := Real.exp_pos _
  have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have hW : r*W ≤ empiricalMean sample (fun y ↦ Real.exp (b*(y-Real.log a))) n ω := by
    calc
      r*W ≤ empiricalMean sample ((Ici T).indicator (fun _ ↦ (1 : ℝ))) n ω * W :=
        mul_le_mul_of_nonneg_right hMass hw.le
      _ ≤ _ := by
        unfold empiricalMean
        simp only [smul_eq_mul, mul_assoc, Finset.sum_mul]
        apply mul_le_mul_of_nonneg_left _ (by positivity)
        apply Finset.sum_le_sum
        intro j hj
        by_cases h : T ≤ sample.obs j ω
        · rw [Set.indicator_of_mem (show sample.obs j ω ∈ Ici T from h), one_mul]
          exact Real.exp_le_exp.mpr (mul_le_mul_of_nonneg_left (sub_le_sub_right h _) hb.le)
        · simp [Set.indicator_of_notMem (show sample.obs j ω ∉ Ici T from h), Real.exp_nonneg]
  have hmean :
      empiricalMean sample (fun y ↦ logDensity y q) n ω =
        Real.log b - Real.log (Real.Gamma k) +
          k*b*(empiricalMean sample id n ω-Real.log a) -
          empiricalMean sample (fun y ↦ Real.exp (b*(y-Real.log a))) n ω := by
    unfold empiricalMean logDensity UnivariateML.TransformedGamma.loss
    simp only [smul_eq_mul, Finset.sum_sub_distrib, Finset.sum_const,
      Finset.card_range, nsmul_eq_mul, ← Finset.mul_sum]
    dsimp [k,b,a,id]
    field_simp
    ring
  have hlog := Real.log_le_sub_one_of_pos (div_pos (mul_pos hr hw) hk)
  have hlog' : k*Real.log W - r*W ≤ k*Real.log k-k-k*Real.log r := by
    rw [Real.log_div (mul_ne_zero hr.ne' hw.ne') hk.ne',
      Real.log_mul hr.ne' hw.ne'] at hlog
    have hmul := mul_le_mul_of_nonneg_left hlog hk.le
    have he : k*(r*W/k-1) = r*W-k := by field_simp
    rw [he] at hmul
    linarith
  have hWlog : Real.log W = b*(T-Real.log a) := Real.log_exp _
  have h : empiricalMean sample (fun y ↦ logDensity y q) n ω ≤
      peak q - k*(b*(T-m)+Real.log r) := by
    rw [hmean]
    unfold peak
    change _ ≤ Real.log b - Real.log (Real.Gamma k) + k*Real.log k-k -
      k*(b*(T-m)+Real.log r)
    rw [hWlog] at hlog'
    have hm' := mul_le_mul_of_nonneg_left hm (mul_pos hk hb).le
    linarith
  have h' := h.trans (sub_le_sub (peak_le_log_shape_power hq)
    (mul_le_mul_of_nonneg_left hgap hk.le))
  have hfinal := Real.log_le_sub_one_of_pos (mul_pos (mul_pos hb hk) hM)
  rw [Real.log_mul (mul_pos hb hk).ne' hM.ne'] at hfinal
  change _ ≤ Real.log (b*k) - k*(b*M) at h'
  linarith


/-- Uniform positive-margin exclusion of the whole large-power collar. -/
theorem excludes_large_power {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) :
    ∃ B > 0, ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      {q ∈ domain | B ≤ q 1} δ := by
  let := law_isProbabilityMeasure hp
  let μ := ∫ y : ℝ, y ∂law p
  let l := ∫ y, logDensity y p ∂law p
  let M := Real.exp (-l+1)
  have hM : 0 < M := Real.exp_pos _
  let T := μ+1+M+1
  let f : ℝ → ℝ := (Ici T).indicator (fun _ ↦ 1)
  have hf : Measurable f := measurable_const.indicator measurableSet_Ici
  have hfi : Integrable f (law p) := (integrable_const 1).indicator measurableSet_Ici
  have hyi : Integrable (fun y : ℝ ↦ y) (law p) :=
    integrable_of_mem_interior_integrableExpSet
      (expSet_interior hp (by simpa using hp.1 : 0 < p 0 + 0 / p 1))
  have hac : (volume : Measure ℝ) ≪ law p := by
    rw [law_eq_withDensity hp]
    apply withDensity_absolutelyContinuous' ((measurable_logDensity p).exp.ennreal_ofReal.aemeasurable)
    exact ae_of_all _ fun y ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
  have hmpos : law p (Ici T) ≠ 0 := by
    intro h
    have hv := hac h
    simp at hv
  have hF : 0 < (∫ y, f y ∂law p) := by
    rw [show f = (Ici T).indicator (fun _ ↦ (1:ℝ)) from rfl,
      integral_indicator measurableSet_Ici]
    simp only [integral_const, smul_eq_mul, mul_one]
    change 0 < (((law p).restrict (Ici T)) univ).toReal
    rw [Measure.restrict_apply MeasurableSet.univ, univ_inter]
    exact ENNReal.toReal_pos hmpos (measure_ne_top _ _)
  let r := (∫ y, f y ∂law p)/2
  have hr : 0 < r := half_pos hF
  let B := max 1 (-Real.log r)
  refine ⟨B,lt_of_lt_of_le one_pos (le_max_left _ _),?_⟩
  let H (n : ℕ) : Set Ω := {ω | 0 < n ∧ empiricalMean sample id n ω < μ+1 ∧
    r < empiricalMean sample f n ω}
  have mm {g : ℝ → ℝ} (hg : Measurable g) (n : ℕ) :
      AEMeasurable (empiricalMean sample g n) P := by
    unfold empiricalMean
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hg.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul (n : ℝ)⁻¹
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    apply nullEvent_failure
    · intro n
      by_cases hn : 0 < n
      · have he : H n = {ω | empiricalMean sample id n ω < μ+1} ∩
            {ω | r < empiricalMean sample f n ω} := by
          ext ω
          simp [H,hn]
        rw [he]
        exact (nullMeasurableSet_lt (mm measurable_id n)
          (aemeasurable_const (b := μ+1))).inter
          (nullMeasurableSet_lt (aemeasurable_const (b := r)) (mm hf n))
      · simp [H,hn]
    · filter_upwards [sample.empiricalMean_tendsto_ae measurable_id hyi,
        sample.empiricalMean_tendsto_ae hf hfi] with ω hω hω'
      have hm := hω.eventually (Iio_mem_nhds (show μ < μ+1 by linarith))
      have hr' := hω'.eventually (Ioi_mem_nhds (show r < ∫ y, f y ∂law p by
        dsimp [r]; linarith))
      filter_upwards [eventually_gt_atTop 0,hm,hr'] with n hn hmn hrn
      exact ⟨hn,hmn,hrn⟩
  refine excludes_of_mean_bound sample (C := meanGap sample logDensity p)
    (t := fun y ↦ logDensity y p) (g := fun _ ↦ -Real.log M-1)
    (measurable_logDensity p) (integrable_logDensity_truth hp) measurable_const
    (integrable_const _) ?_ H hH ?_
  · simp [M,l]
    linarith
  · intro n ω hw q hq
    have hb : -Real.log r ≤ q 1 := (le_max_right _ _).trans hq.2
    have hgap : q 1*M ≤ q 1*(T-(μ+1))+Real.log r := by
      dsimp [T]
      nlinarith
    have hbound := mean_logDensity_le_of_upper_mass sample hw.1 ω hq.1 hr hM
      hw.2.1.le hw.2.2.le hgap
    have he : empiricalMean sample (fun _ ↦ -Real.log M-1) n ω = -Real.log M-1 := by
      unfold empiricalMean
      simp [smul_eq_mul]
      field_simp [show (n:ℝ) ≠ 0 by exact_mod_cast hw.1.ne']
    rw [he]
    unfold meanGap
    linarith


/-- A sample-level profile bound expressed by the centered empirical
exponential moment. This is uniform in the free scale. -/
theorem mean_logDensity_le_centered_profile {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} {ν : Measure ℝ} (sample : IIDSample P ν)
    {n : ℕ} (hn : 0 < n) (ω : Ω) {q : Parameter} (hq : q ∈ domain) :
    let m := empiricalMean sample id n ω
    let A := empiricalMean sample (fun y ↦ Real.exp (q 1*(y-m))) n ω
    empiricalMean sample (fun y ↦ logDensity y q) n ω ≤ peak q - q 0*Real.log A := by
  intro m A
  let k := q 0
  let b := q 1
  let a := q 2
  let W := Real.exp (b*(m-Real.log a))
  have hk : 0 < k := hq.1
  have hW : 0 < W := Real.exp_pos _
  have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have hA : 0 < A := by
    dsimp [A,empiricalMean]
    apply mul_pos (inv_pos.mpr (by exact_mod_cast hn))
    apply Finset.sum_pos (fun _ _ ↦ Real.exp_pos _) ⟨0,Finset.mem_range.mpr hn⟩
  have he : empiricalMean sample (fun y ↦ Real.exp (b*(y-Real.log a))) n ω = A*W := by
    unfold A empiricalMean
    simp only [smul_eq_mul,mul_assoc,Finset.sum_mul]
    congr 1
    apply Finset.sum_congr rfl
    intro j hj
    rw [← Real.exp_add]
    congr 1
    dsimp [W]
    ring
  have hmean :
      empiricalMean sample (fun y ↦ logDensity y q) n ω =
        Real.log b - Real.log (Real.Gamma k) +
          k*b*(m-Real.log a) -
          empiricalMean sample (fun y ↦ Real.exp (b*(y-Real.log a))) n ω := by
    unfold m empiricalMean logDensity UnivariateML.TransformedGamma.loss
    simp only [smul_eq_mul, Finset.sum_sub_distrib, Finset.sum_const,
      Finset.card_range,nsmul_eq_mul,← Finset.mul_sum]
    dsimp [k,b,a,id]
    field_simp
    ring
  have hlog := Real.log_le_sub_one_of_pos (div_pos (mul_pos hA hW) hk)
  rw [Real.log_div (mul_ne_zero hA.ne' hW.ne') hk.ne',Real.log_mul hA.ne' hW.ne'] at hlog
  have hmul := mul_le_mul_of_nonneg_left hlog hk.le
  have hs : k*(A*W/k-1) = A*W-k := by field_simp
  rw [hs,show Real.log W = b*(m-Real.log a) from Real.log_exp _] at hmul
  rw [hmean,he]
  unfold peak
  change _ ≤ Real.log b - Real.log (Real.Gamma k) + k*Real.log k-k-k*Real.log A
  linarith


/-- A strictly positive Jensen gap, uniform over powers bounded below,
from mass one unit above an upper bound on the sample mean. -/
theorem centered_moment_lower {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {ν : Measure ℝ} (sample : IIDSample P ν) {n : ℕ} (hn : 0 < n) (ω : Ω)
    {b b₀ T r : ℝ} (hb₀ : 0 < b₀) (hb : b₀ ≤ b)
    (hm : empiricalMean sample id n ω + 1 ≤ T)
    (hMass : r ≤ empiricalMean sample ((Ici T).indicator (fun _ ↦ (1 : ℝ))) n ω) :
    let m := empiricalMean sample id n ω
    1 + r*(Real.exp b₀-1-b₀) ≤
      empiricalMean sample (fun y ↦ Real.exp (b*(y-m))) n ω := by
  intro m
  let D := Real.exp b₀-1-b₀
  have hD : 0 ≤ D := by linarith [Real.add_one_le_exp b₀]
  have hbpos : 0 < b := hb₀.trans_le hb
  have hn' : (n:ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have he (y : ℝ) : 1+b*(y-m) + D*((Ici T).indicator (fun _ ↦ (1:ℝ))) y ≤
      Real.exp (b*(y-m)) := by
    by_cases hy : y ∈ Ici T
    · rw [Set.indicator_of_mem hy, mul_one]
      have hz : b₀ ≤ b*(y-m) := by
        have hmy : 1 ≤ y-m := by dsimp [m]; linarith [show T ≤ y from hy]
        calc
          b₀ ≤ b := hb
          _ = b*1 := by ring
          _ ≤ _ := mul_le_mul_of_nonneg_left hmy hbpos.le
      have h := mul_le_mul_of_nonneg_left (Real.add_one_le_exp (b*(y-m)-b₀))
        (Real.exp_pos b₀).le
      rw [← Real.exp_add, show b₀+(b*(y-m)-b₀) = b*(y-m) by ring] at h
      have hp := mul_nonneg (sub_nonneg.mpr (Real.one_le_exp_iff.mpr hb₀.le))
        (sub_nonneg.mpr hz)
      dsimp [D]
      nlinarith
    · rw [Set.indicator_of_notMem hy, mul_zero, add_zero]
      linarith [Real.add_one_le_exp (b*(y-m))]
  have hsum : empiricalMean sample
      (fun y ↦ 1+b*(y-m)+D*((Ici T).indicator (fun _ ↦ (1:ℝ))) y) n ω
    ≤ empiricalMean sample (fun y ↦ Real.exp (b*(y-m))) n ω := by
    unfold empiricalMean
    exact mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun j _ ↦ he _) (by positivity)
  have hmean : empiricalMean sample
      (fun y ↦ 1+b*(y-m)+D*((Ici T).indicator (fun _ ↦ (1:ℝ))) y) n ω =
      1+D*empiricalMean sample ((Ici T).indicator (fun _ ↦ (1:ℝ))) n ω := by
    unfold m empiricalMean
    simp only [id_eq]
    simp only [smul_eq_mul,Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,
      nsmul_eq_mul,← Finset.mul_sum,Finset.sum_sub_distrib]
    field_simp
    ring
  rw [hmean] at hsum
  calc
    _ = 1+D*r := by dsimp [D]; ring
    _ ≤ 1+D*empiricalMean sample ((Ici T).indicator (fun _ ↦ (1:ℝ))) n ω :=
      add_le_add_right (mul_le_mul_of_nonneg_left hMass hD) 1
    _ ≤ _ := hsum


/-- A common high-probability event for the sample mean and a fixed upper-tail
mass, available at every transformed-gamma truth. -/
theorem upper_mass_event {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) {m : ℝ} (hm : (∫ y : ℝ, y ∂law p) < m)
    (T : ℝ) :
    ∃ r > 0, ∃ H : ℕ → Set Ω, Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ H n → 0 < n ∧ empiricalMean sample id n ω ≤ m ∧
        r ≤ empiricalMean sample ((Ici T).indicator (fun _ ↦ (1:ℝ))) n ω := by
  let := law_isProbabilityMeasure hp
  let f : ℝ → ℝ := (Ici T).indicator (fun _ ↦ 1)
  have hf : Measurable f := measurable_const.indicator measurableSet_Ici
  have hfi : Integrable f (law p) := (integrable_const 1).indicator measurableSet_Ici
  have hyi : Integrable (fun y : ℝ ↦ y) (law p) :=
    integrable_of_mem_interior_integrableExpSet
      (expSet_interior hp (by simpa using hp.1 : 0 < p 0 + 0 / p 1))
  have hac : (volume : Measure ℝ) ≪ law p := by
    rw [law_eq_withDensity hp]
    apply withDensity_absolutelyContinuous' ((measurable_logDensity p).exp.ennreal_ofReal.aemeasurable)
    exact ae_of_all _ fun y ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
  have hmpos : law p (Ici T) ≠ 0 := by
    intro h
    have hv := hac h
    simp at hv
  have hF : 0 < (∫ y, f y ∂law p) := by
    rw [show f = (Ici T).indicator (fun _ ↦ (1:ℝ)) from rfl,
      integral_indicator measurableSet_Ici]
    simp only [integral_const, smul_eq_mul, mul_one]
    change 0 < (((law p).restrict (Ici T)) univ).toReal
    rw [Measure.restrict_apply MeasurableSet.univ, univ_inter]
    exact ENNReal.toReal_pos hmpos (measure_ne_top _ _)
  let r := (∫ y, f y ∂law p)/2
  have hr : 0 < r := half_pos hF
  let H (n : ℕ) : Set Ω := {ω | 0 < n ∧ empiricalMean sample id n ω < m ∧
    r < empiricalMean sample f n ω}
  have mm {g : ℝ → ℝ} (hg : Measurable g) (n : ℕ) :
      AEMeasurable (empiricalMean sample g n) P := by
    unfold empiricalMean
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ hg.comp_aemeasurable
      (sample.law i).aemeasurable).const_smul (n : ℝ)⁻¹
  refine ⟨r,hr,H,?_,fun n ω hw ↦ ⟨hw.1,hw.2.1.le,hw.2.2.le⟩⟩
  apply nullEvent_failure
  · intro n
    by_cases hn : 0 < n
    · have he : H n = {ω | empiricalMean sample id n ω < m} ∩
          {ω | r < empiricalMean sample f n ω} := by
        ext ω
        simp [H,hn]
      rw [he]
      exact (nullMeasurableSet_lt (mm measurable_id n)
        (aemeasurable_const (b := m))).inter
        (nullMeasurableSet_lt (aemeasurable_const (b := r)) (mm hf n))
    · simp [H,hn]
  · filter_upwards [sample.empiricalMean_tendsto_ae measurable_id hyi,
      sample.empiricalMean_tendsto_ae hf hfi] with ω hω hω'
    have hm' := hω.eventually (Iio_mem_nhds hm)
    have hr' := hω'.eventually (Ioi_mem_nhds (show r < ∫ y, f y ∂law p by
      dsimp [r]; linarith))
    filter_upwards [eventually_gt_atTop 0,hm',hr'] with n hn hmn hrn
    exact ⟨hn,hmn,hrn⟩

/-- Both shape extremes are excluded uniformly when power lies in a
fixed compact positive interval, independently of scale. -/
theorem excludes_shape_extremes {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) {b₀ B : ℝ} (hb₀ : 0 < b₀) (hB : 0 < B) :
    ∃ k₀ > 0, ∃ K > 0, ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      {q ∈ domain | b₀ ≤ q 1 ∧ q 1 ≤ B ∧ (q 0 ≤ k₀ ∨ K ≤ q 0)} δ := by
  let := law_isProbabilityMeasure hp
  let m := (∫ y : ℝ, y ∂law p)+1
  let l := ∫ y, logDensity y p ∂law p
  obtain ⟨r,hr,H,hH,hMass⟩ := upper_mass_event hp sample
    (m := m) (by dsimp [m]; linarith) (m+1)
  let c := Real.log (1+r*(Real.exp b₀-1-b₀))
  have hc : 0 < c := by
    apply Real.log_pos
    have h := Real.add_one_lt_exp hb₀.ne'
    linarith [mul_pos hr (show 0 < Real.exp b₀-1-b₀ by linarith)]
  let k₀ := Real.exp (l-1)/B
  let K := max 1 ((Real.log B - Real.log (c/2) - l)/(c/2))
  refine ⟨k₀,div_pos (Real.exp_pos _) hB,K,lt_of_lt_of_le one_pos (le_max_left _ _),?_⟩
  refine excludes_of_mean_bound sample (C := meanGap sample logDensity p)
    (t := fun y ↦ logDensity y p) (g := fun _ ↦ l-1)
    (measurable_logDensity p) (integrable_logDensity_truth hp) measurable_const
    (integrable_const _) (by simp [l]) H hH ?_
  intro n ω hw q hq
  have hn := (hMass n ω hw).1
  have hk : 0 < q 0 := hq.1.1
  have hb : 0 < q 1 := hq.1.2.1
  have hmean := (hMass n ω hw).2.1
  have htail := (hMass n ω hw).2.2
  have hmoment := centered_moment_lower sample hn ω hb₀ hq.2.1
    (add_le_add_left hmean 1) htail
  have hlog : c ≤ Real.log (empiricalMean sample
      (fun y ↦ Real.exp (q 1*(y-empiricalMean sample id n ω))) n ω) := by
    exact Real.log_le_log (by
      have hd := Real.add_one_lt_exp hb₀.ne'
      linarith [mul_pos hr (show 0 < Real.exp b₀-1-b₀ by linarith)]) hmoment
  have hprof := mean_logDensity_le_centered_profile sample hn ω hq.1
  dsimp only at hprof
  have hbnd : empiricalMean sample (fun y ↦ logDensity y q) n ω ≤
      Real.log (B*q 0) - q 0*c :=
    hprof.trans (sub_le_sub ((peak_le_log_shape_power hq.1).trans
      (Real.log_le_log (mul_pos hb hk) (mul_le_mul_of_nonneg_right hq.2.2.1 hk.le)))
      (mul_le_mul_of_nonneg_left hlog hk.le))
  have hbound : empiricalMean sample (fun y ↦ logDensity y q) n ω ≤ l-1 := by
    rcases hq.2.2.2 with hs | hs
    · have he : B*q 0 ≤ Real.exp (l-1) := by
        have he := mul_le_mul_of_nonneg_left hs hB.le
        dsimp [k₀] at he
        rwa [mul_div_cancel₀ _ hB.ne'] at he
      have hh := Real.log_le_log (mul_pos hB hk) he
      rw [Real.log_exp] at hh
      linarith [mul_nonneg hk.le hc.le]
    · have hh := Real.log_le_sub_one_of_pos (mul_pos hk (half_pos hc))
      rw [Real.log_mul hk.ne' (half_pos hc).ne'] at hh
      rw [Real.log_mul hB.ne' hk.ne'] at hbnd
      have hK : (Real.log B - Real.log (c/2) - l)/(c/2) ≤ q 0 :=
        (le_max_right _ _).trans hs
      have hK' := (div_le_iff₀ (half_pos hc)).mp hK
      linarith
  have he : empiricalMean sample (fun _ ↦ l-1) n ω = l-1 := by
    unfold empiricalMean
    simp [smul_eq_mul]
    field_simp [show (n:ℝ) ≠ 0 by exact_mod_cast hn.ne']
  rw [he]
  unfold meanGap
  linarith


/-- Once the two shape coordinates lie in compact positive intervals,
both scale extremes are excluded with one deterministic event. -/
theorem excludes_scale_extremes {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) {k₀ K b₀ B : ℝ}
    (hk₀ : 0 < k₀) (_hK : 0 < K) (hb₀ : 0 < b₀) (hB : 0 < B) :
    ∃ a₀ > 0, ∃ A > 0, ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      {q ∈ domain | k₀ ≤ q 0 ∧ q 0 ≤ K ∧ b₀ ≤ q 1 ∧ q 1 ≤ B ∧
        (q 2 ≤ a₀ ∨ A ≤ q 2)} δ := by
  let := law_isProbabilityMeasure hp
  let m := (∫ y : ℝ, y ∂law p)+1
  let l := ∫ y, logDensity y p ∂law p
  obtain ⟨r,hr,H,hH,hMass⟩ := upper_mass_event hp sample
    (m := m) (by dsimp [m]; linarith) m
  let C := Real.log (B*K)+1
  let W₀ := max 1 (4*(K+|C-l|+1)/r)
  have hW₀ : 0 < W₀ := lt_of_lt_of_le one_pos (le_max_left _ _)
  let X₀ := max 1 ((C-l+1)/(k₀*b₀))
  have hX₀ : 0 < X₀ := lt_of_lt_of_le one_pos (le_max_left _ _)
  let a₀ := Real.exp (m-W₀/b₀)
  let A := Real.exp (m+X₀)
  refine ⟨a₀,Real.exp_pos _,A,Real.exp_pos _,?_⟩
  refine excludes_of_mean_bound sample (C := meanGap sample logDensity p)
    (t := fun y ↦ logDensity y p) (g := fun _ ↦ l-1)
    (measurable_logDensity p) (integrable_logDensity_truth hp) measurable_const
    (integrable_const _) (by simp [l]) H hH ?_
  intro n ω hw q hq
  have hn := (hMass n ω hw).1
  have hm := (hMass n ω hw).2.1
  have ht := (hMass n ω hw).2.2
  have hk : 0 < q 0 := hq.1.1
  have hb : 0 < q 1 := hq.1.2.1
  have ha : 0 < q 2 := hq.1.2.2
  have hn' : (n:ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have hnorm : Real.log (q 1) - Real.log (Real.Gamma (q 0)) ≤ C := by
    have h := Real.log_le_sub_one_of_pos (inv_pos.mpr hk)
    rw [Real.log_inv] at h
    have hh := mul_le_mul_of_nonneg_left h hk.le
    rw [mul_sub,mul_inv_cancel₀ hk.ne',mul_one] at hh
    have hpk := (peak_le_log_shape_power hq.1).trans
      (Real.log_le_log (mul_pos hb hk)
        (mul_le_mul hq.2.2.2.2.1 hq.2.2.1 hk.le hB.le))
    unfold peak at hpk
    dsimp [C]
    linarith
  have hmean :
      empiricalMean sample (fun y ↦ logDensity y q) n ω =
        Real.log (q 1) - Real.log (Real.Gamma (q 0)) +
          q 0*q 1*(empiricalMean sample id n ω-Real.log (q 2)) -
          empiricalMean sample (fun y ↦ Real.exp (q 1*(y-Real.log (q 2)))) n ω := by
    unfold empiricalMean logDensity UnivariateML.TransformedGamma.loss
    simp only [smul_eq_mul, Finset.sum_sub_distrib, Finset.sum_const,
      Finset.card_range,nsmul_eq_mul,← Finset.mul_sum,id_eq]
    field_simp
    ring
  have hnonneg : 0 ≤ empiricalMean sample (fun y ↦ Real.exp (q 1*(y-Real.log (q 2)))) n ω := by
    unfold empiricalMean
    positivity
  have hbound : empiricalMean sample (fun y ↦ logDensity y q) n ω ≤ l-1 := by
    rw [hmean]
    rcases hq.2.2.2.2.2 with hs | hs
    · let w := q 1*(m-Real.log (q 2))
      have hlog := Real.log_le_log ha hs
      rw [show Real.log a₀ = m-W₀/b₀ from Real.log_exp _] at hlog
      have hW : W₀ ≤ w := by
        have he : W₀/b₀ ≤ m-Real.log (q 2) := by linarith
        have h1 := (div_le_iff₀ hb₀).mp he
        exact h1.trans (mul_le_mul_of_nonneg_left hq.2.2.2.1 (by
          have := div_pos hW₀ hb₀
          linarith)) |>.trans_eq (by dsimp [w]; ring)
      have hE : r*Real.exp w ≤
          empiricalMean sample (fun y ↦ Real.exp (q 1*(y-Real.log (q 2)))) n ω := by
        calc
          _ ≤ empiricalMean sample ((Ici m).indicator (fun _ ↦ (1:ℝ))) n ω * Real.exp w :=
            mul_le_mul_of_nonneg_right ht (Real.exp_pos _).le
          _ ≤ _ := by
            unfold empiricalMean
            simp only [smul_eq_mul,mul_assoc,Finset.sum_mul]
            apply mul_le_mul_of_nonneg_left _ (by positivity)
            apply Finset.sum_le_sum
            intro j hj
            by_cases hh : m ≤ sample.obs j ω
            · rw [Set.indicator_of_mem (show sample.obs j ω ∈ Ici m from hh),one_mul]
              exact Real.exp_le_exp.mpr (mul_le_mul_of_nonneg_left (sub_le_sub_right hh _) hb.le)
            · simp [Set.indicator_of_notMem (show sample.obs j ω ∉ Ici m from hh),Real.exp_nonneg]
      have hwpos : 0 < w := hW₀.trans_le hW
      have hW1 : 1 ≤ w := (le_max_left _ _).trans hW
      have he := Real.add_one_le_exp (w/2)
      have hsq : w^2/4 ≤ Real.exp w := by
        rw [show w = w/2+w/2 by ring,Real.exp_add]
        nlinarith [mul_nonneg (sub_nonneg.mpr he) (show 0 ≤ Real.exp (w/2)+w/2+1 by positivity)]
      have hcut : 4*(K+|C-l|+1)/r ≤ w := (le_max_right _ _).trans hW
      have hcut' := (div_le_iff₀ hr).mp hcut
      have hprod := mul_le_mul_of_nonneg_right hcut' hwpos.le
      have hE' := mul_le_mul_of_nonneg_left hsq hr.le
      have hlinear := mul_le_mul_of_nonneg_left hm (mul_pos hk hb).le
      have hK' := mul_le_mul_of_nonneg_right hq.2.2.1 hwpos.le
      have habs := le_abs_self (C-l)
      have haux := mul_le_mul_of_nonneg_left hW1 (show 0 ≤ |C-l|+1 by positivity)
      dsimp [w] at hE hK'
      nlinarith
    · have hlog := Real.log_le_log (Real.exp_pos (m+X₀)) hs
      rw [Real.log_exp] at hlog
      have hX : empiricalMean sample id n ω - Real.log (q 2) ≤ -X₀ := by linarith
      have hlin := mul_le_mul_of_nonneg_left hX (mul_pos hk hb).le
      have hkb := mul_le_mul hq.2.1 hq.2.2.2.1 hb₀.le hk.le
      have hkb' := mul_le_mul_of_nonneg_right hkb hX₀.le
      have hcut : (C-l+1)/(k₀*b₀) ≤ X₀ := le_max_right _ _
      have hcut' := (div_le_iff₀ (mul_pos hk₀ hb₀)).mp hcut
      nlinarith
  have he : empiricalMean sample (fun _ ↦ l-1) n ω = l-1 := by
    unfold empiricalMean
    simp [smul_eq_mul]
    field_simp
  rw [he]
  unfold meanGap
  linarith


/-- Binet's kernel is nonnegative on its positive integration axis. -/
theorem binet_kernel_nonneg {t : ℝ} (ht : 0 < t) :
    0 ≤ (1/(Real.exp t-1)-1/t+1/2)/t := by
  let F (s : ℝ) := (s-2)*Real.exp s+s+2
  let G (s : ℝ) := (s-1)*Real.exp s+1
  have hF (s : ℝ) : HasDerivAt F (G s) s := by
    have h := ((((hasDerivAt_id s).sub_const 2).mul (Real.hasDerivAt_exp s)).add
      (hasDerivAt_id s)).add_const 2
    refine h.congr_deriv ?_
    dsimp [G]
    ring
  have hG (s : ℝ) : HasDerivAt G (s*Real.exp s) s := by
    refine ((((hasDerivAt_id s).sub_const 1).mul (Real.hasDerivAt_exp s)).add_const 1).congr_deriv ?_
    simp only [id_eq]
    ring
  have hmG : MonotoneOn G (Ici 0) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ici _)
      (fun s _ ↦ (hG s).continuousAt.continuousWithinAt)
      (fun s _ ↦ (hG s).differentiableAt.differentiableWithinAt)
    intro s hs
    rw [(hG s).deriv]
    exact mul_nonneg (interior_subset hs : 0 ≤ s) (Real.exp_pos _).le
  have hG0 : G 0 = 0 := by simp [G]
  have hmF : MonotoneOn F (Ici 0) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ici _)
      (fun s _ ↦ (hF s).continuousAt.continuousWithinAt)
      (fun s _ ↦ (hF s).differentiableAt.differentiableWithinAt)
    intro s hs
    rw [(hF s).deriv, ← hG0]
    exact hmG (by simp) (interior_subset hs) (interior_subset hs)
  have hF0 : F 0 = 0 := by simp [F]
  have h := hmF (show 0 ∈ Ici (0:ℝ) by simp) ht.le ht.le
  rw [hF0] at h
  have he : 0 < Real.exp t-1 := sub_pos.mpr (Real.one_lt_exp_iff.mpr ht)
  apply div_nonneg _ ht.le
  apply (mul_nonneg_iff_of_pos_right (mul_pos ht he)).mp
  dsimp [F] at h
  field_simp
  nlinarith

theorem peak_le_normalization {p : Parameter} (hp : p ∈ domain) :
    peak p ≤ Real.log (p 1 * Real.sqrt (p 0))-Real.log (2*Real.pi)/2 := by
  have hk : 0 < p 0 := hp.1
  have hb : 0 < p 1 := hp.2.1
  have hr : 0 ≤ ∫ t in Ioi (0:ℝ), Real.exp (-(p 0*t)) *
      ((1/(Real.exp t-1)-1/t+1/2)/t) := by
    apply integral_nonneg_of_ae
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with t ht
    exact mul_nonneg (Real.exp_pos _).le (binet_kernel_nonneg ht)
  have hB := Azurite.DLMF.dlmf_5_9_10_2_real hk
  rw [Real.log_mul hb.ne' (Real.sqrt_pos.mpr hk).ne',Real.log_sqrt hk.le]
  unfold peak
  linarith


/-- Low peak values cannot be competitive, uniformly over the full fit domain. -/
theorem excludes_low_peak {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) {c : ℝ}
    (hc : c < ∫ y, logDensity y p ∂law p) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      {q ∈ domain | peak q ≤ c} δ := by
  let := law_isProbabilityMeasure hp
  have hm : Measurable (fun y ↦ logDensity y p) := by
    simp_rw [logDensity_eq_chart hp]
    exact GenGamma.measurable_logDensity _
  apply excludes_of_envelope sample hm (integrable_logDensity_truth hp)
    (g := fun _ ↦ c) measurable_const (integrable_const c)
  · exact ae_of_all _ fun y q hq ↦ (logDensity_le_peak hq.1 y).trans hq.2
  · simpa using hc

end

end Asymptotics.TrGamma
