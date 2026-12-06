module

public import UnivariateML.Family.Lomax
public import Asymptotics.Confine.Basic
import Mathlib.Analysis.SpecialFunctions.Integrals.Basic
public import Mathlib.Probability.Distributions.Exponential
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Probability.Moments.MGFAnalytic
public import Mathlib.Probability.Moments.Variance
import Mathlib.Analysis.Calculus.ContDiff.Basic
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.GCongr
import Mathlib.Tactic.LinearCombination

set_option linter.style.header false

public section

namespace Asymptotics.Lomax

open Real Set _root_.Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

/-- Reported shape and rate, with no parameter-dependent support. -/
abbrev domain := UnivariateML.Lomax.domain

@[expose] noncomputable def logDensity (x : ℝ) (p : ℝ × ℝ) : ℝ :=
  UnivariateML.Lomax.logDensity p.1 p.2 x

@[expose] noncomputable def shapeScore (x : ℝ) (p : ℝ × ℝ) : ℝ :=
  p.1⁻¹ - log (1 + p.2 * x)

@[expose] noncomputable def rateScore (x : ℝ) (p : ℝ × ℝ) : ℝ :=
  p.2⁻¹ - (p.1 + 1) * x / (1 + p.2 * x)

theorem hasDerivAt_shape (x : ℝ) {p : ℝ × ℝ} (hp : p ∈ domain) :
    HasDerivAt (fun k ↦ logDensity x (k, p.2)) (shapeScore x p) p.1 := by
  have hk : 0 < p.1 := hp.1
  unfold logDensity UnivariateML.Lomax.logDensity shapeScore
  convert (((hasDerivAt_log hk.ne').add_const (log p.2)).sub
    (((hasDerivAt_id p.1).add_const 1).mul_const (log (1 + p.2 * x)))) using 1
  · rfl
  · ring

theorem hasDerivAt_rate {x : ℝ} (hx : 0 < x) {p : ℝ × ℝ} (hp : p ∈ domain) :
    HasDerivAt (fun r ↦ logDensity x (p.1, r)) (rateScore x p) p.2 := by
  have hr : 0 < p.2 := hp.2
  have hu : 0 < 1 + p.2 * x := by positivity
  unfold logDensity UnivariateML.Lomax.logDensity rateScore
  convert (((hasDerivAt_log hr.ne').const_add (log p.1)).sub
    (HasDerivAt.const_mul (p.1 + 1) ((((hasDerivAt_id p.2).mul_const x).const_add 1).log hu.ne'))) using 1
  · rfl
  · simp only [id_eq]; ring

/-- Linear independence modulo constants of the two reported scores.
Differentiating a putative constant projection twice at distinct positive
observations reduces the assertion to an affine identity. -/
theorem score_projection_constant {p : ℝ × ℝ} (hp : p ∈ domain)
    {a b c : ℝ} (h : ∀ x > 0, a * shapeScore x p + b * rateScore x p = c) :
    a = 0 ∧ b = 0 := by
  have hk : 0 < p.1 := hp.1
  have hr : 0 < p.2 := hp.2
  have hd (x : ℝ) (hx : 0 < x) :
      a * p.2 * (1 + p.2 * x) + b * (p.1 + 1) = 0 := by
    have hu : 0 < 1 + p.2 * x := by positivity
    have hf : HasDerivAt (fun y ↦ 1 + p.2 * y) p.2 x := by
      simpa using ((hasDerivAt_id x).const_mul p.2).const_add 1
    have hs := (hf.log hu.ne').const_sub p.1⁻¹
    have ht := (((hasDerivAt_id x).const_mul (p.1 + 1)).div hf hu.ne').const_sub p.2⁻¹
    have hder := (hs.const_mul a).add (ht.const_mul b)
    have he : (fun y ↦ a * shapeScore y p + b * rateScore y p) =ᶠ[𝓝 x] (fun _ ↦ c) :=
      (show ∀ᶠ y : ℝ in 𝓝 x, y ∈ Ioi 0 from Ioi_mem_nhds hx).mono fun y hy ↦ h y hy
    have hh := hder.deriv
    change deriv (fun y ↦ a * shapeScore y p + b * rateScore y p) x = _ at hh
    rw [he.deriv_eq, deriv_const] at hh
    field_simp [hu.ne'] at hh
    simp only [id_eq] at hh
    nlinarith
  have h1 := hd 1 (by norm_num)
  have h2 := hd 2 (by norm_num)
  have ha : a * p.2 * p.2 = 0 := by nlinarith
  have ha' : a = 0 := by
    rcases mul_eq_zero.mp ha with hh | hh
    · exact (mul_eq_zero.mp hh).resolve_right hr.ne'
    · exact (hr.ne' hh).elim
  subst a
  simp at h1
  exact ⟨rfl, h1.resolve_right (by linarith)⟩

/-- Twice continuous differentiability in the open reported parameter domain. -/
theorem contDiffAt_logDensity {x : ℝ} (hx : 0 < x) {p : ℝ × ℝ}
    (hp : p ∈ domain) : ContDiffAt ℝ 2 (logDensity x) p := by
  have hk : 0 < p.1 := hp.1
  have hr : 0 < p.2 := hp.2
  have hu : 0 < 1 + p.2 * x := by positivity
  unfold logDensity UnivariateML.Lomax.logDensity
  fun_prop (disch := positivity)

/-- Shape-shape entry of the Hessian. -/
theorem hasDerivAt_shapeScore_shape (x : ℝ) {p : ℝ × ℝ} (hp : p ∈ domain) :
    HasDerivAt (fun k ↦ shapeScore x (k, p.2)) (-p.1⁻¹ ^ 2) p.1 := by
  have hk : 0 < p.1 := hp.1
  unfold shapeScore
  convert ((hasDerivAt_id p.1).inv hk.ne').sub_const (log (1 + p.2 * x)) using 1
  · rfl
  · simp [div_eq_mul_inv, inv_pow]

/-- Shape-rate entry of the Hessian. -/
theorem hasDerivAt_shapeScore_rate {x : ℝ} (hx : 0 < x) {p : ℝ × ℝ}
    (hp : p ∈ domain) :
    HasDerivAt (fun r ↦ shapeScore x (p.1, r)) (-x / (1 + p.2 * x)) p.2 := by
  have hr : 0 < p.2 := hp.2
  have hu : 0 < 1 + p.2 * x := by positivity
  unfold shapeScore
  simpa [neg_div] using ((((hasDerivAt_id p.2).mul_const x).const_add 1).log hu.ne').const_sub p.1⁻¹

/-- The other mixed entry is identical. -/
theorem hasDerivAt_rateScore_shape (x : ℝ) (p : ℝ × ℝ) :
    HasDerivAt (fun k ↦ rateScore x (k, p.2)) (-x / (1 + p.2 * x)) p.1 := by
  unfold rateScore
  have h := (((hasDerivAt_id p.1).add_const 1).mul_const x).div_const (1 + p.2 * x)
  simpa [neg_div] using h.const_sub p.2⁻¹

/-- Rate-rate Hessian entry. -/
theorem hasDerivAt_rateScore_rate {x : ℝ} (hx : 0 < x) {p : ℝ × ℝ}
    (hp : p ∈ domain) :
    HasDerivAt (fun r ↦ rateScore x (p.1, r))
      (-p.2⁻¹ ^ 2 + (p.1 + 1) * (x / (1 + p.2 * x)) ^ 2) p.2 := by
  have hr : 0 < p.2 := hp.2
  have hu : 0 < 1 + p.2 * x := by positivity
  unfold rateScore
  have h := ((hasDerivAt_const p.2 ((p.1 + 1) * x)).div
    (((hasDerivAt_id p.2).mul_const x).const_add 1) hu.ne')
  convert ((hasDerivAt_id p.2).inv hr.ne').sub h using 1
  · rfl
  · simp only [id_eq, one_mul, zero_mul, zero_sub, neg_div, sub_neg_eq_add]
    field_simp

/-- The sole observation-dependent factor of the Hessian is uniformly
bounded on any positive rate interval, even under infinite-mean truths. -/
theorem ratio_bound {x r lo : ℝ} (hx : 0 < x) (hlo : 0 < lo) (hr : lo ≤ r) :
    0 ≤ x / (1 + r * x) ∧ x / (1 + r * x) ≤ lo⁻¹ := by
  have hu : 0 < 1 + r * x := by
    have hr' := hlo.trans_le hr
    positivity
  refine ⟨(div_pos hx hu).le, ?_⟩
  rw [div_le_iff₀ hu, ← div_eq_inv_mul]
  apply (le_div_iff₀ hlo).mpr
  nlinarith [mul_le_mul_of_nonneg_right hr hx.le]

/-- The law in reported coordinates, supported on the positive half-line. -/
@[expose] noncomputable def law (p : ℝ × ℝ) : Measure ℝ :=
  volume.withDensity (fun x ↦ if 0 < x then ENNReal.ofReal (exp (logDensity x p)) else 0)

/-- The exponential observation chart at a fixed parameter. -/
@[expose] noncomputable def chart (p : ℝ × ℝ) (x : ℝ) : ℝ := log (1 + p.2 * x)

theorem measurable_chart (p : ℝ × ℝ) : Measurable (chart p) := by
  unfold chart
  fun_prop

theorem chart_hasDerivAt {p : ℝ × ℝ} (hp : p ∈ domain) {x : ℝ} (hx : 0 < x) :
    HasDerivAt (chart p) (p.2 / (1 + p.2 * x)) x := by
  have hr : 0 < p.2 := hp.2
  have hu : 0 < 1 + p.2 * x := by positivity
  unfold chart
  simpa using (((hasDerivAt_id x).const_mul p.2).const_add 1).log hu.ne'

theorem chart_injOn {p : ℝ × ℝ} (hp : p ∈ domain) : InjOn (chart p) (Ioi 0) := by
  have hr : 0 < p.2 := hp.2
  intro x hx y hy he
  have hx' : 0 < x := hx
  have hy' : 0 < y := hy
  have hu : 0 < 1 + p.2 * x := by positivity
  have hv : 0 < 1 + p.2 * y := by positivity
  unfold chart at he
  have h := congrArg exp he
  rw [exp_log hu, exp_log hv] at h
  exact mul_left_cancel₀ hr.ne' (add_left_cancel h)

theorem chart_image {p : ℝ × ℝ} (hp : p ∈ domain) : chart p '' Ioi 0 = Ioi 0 := by
  have hr : 0 < p.2 := hp.2
  ext t
  constructor
  · rintro ⟨x, hx, rfl⟩
    have hx' : 0 < x := hx
    exact log_pos (by linarith [mul_pos hr hx'])
  · intro ht
    have ht' : 0 < t := ht
    have he : 1 < exp t := one_lt_exp_iff.mpr ht'
    refine ⟨(exp t - 1) / p.2, div_pos (by linarith) hr, ?_⟩
    unfold chart
    rw [show 1 + p.2 * ((exp t - 1) / p.2) = exp t by field_simp; ring, log_exp]

/-- The reported Lomax density is precisely the transformed exponential
density, including the Jacobian of the chart. -/
theorem density_eq_exponential {p : ℝ × ℝ} (hp : p ∈ domain) {x : ℝ} (hx : 0 < x) :
    ENNReal.ofReal (exp (logDensity x p)) =
      ENNReal.ofReal |p.2 / (1 + p.2 * x)| * exponentialPDF p.1 (chart p x) := by
  have hk : 0 < p.1 := hp.1
  have hr : 0 < p.2 := hp.2
  have hu : 0 < 1 + p.2 * x := by positivity
  have ht : 0 ≤ chart p x := (log_pos (by linarith [mul_pos hr hx])).le
  rw [exponentialPDF_of_nonneg ht, abs_of_pos (div_pos hr hu),
    ← ENNReal.ofReal_mul (div_pos hr hu).le]
  congr 1
  unfold logDensity UnivariateML.Lomax.logDensity chart
  rw [show log p.1 + log p.2 - (p.1 + 1) * log (1 + p.2 * x) =
      log p.1 + log p.2 - log (1 + p.2 * x) + -(p.1 * log (1 + p.2 * x)) by ring,
      exp_add, exp_sub, exp_add, exp_log hk, exp_log hr, exp_log hu]
  ring

private theorem exponentialPDF_zero_off_positive (k : ℝ) :
    (Ioi (0 : ℝ)).indicator (exponentialPDF k) =ᵐ[volume] exponentialPDF k := by
  filter_upwards [(volume : Measure ℝ).ae_ne 0] with t ht
  rcases lt_or_gt_of_ne ht with h | h
  · simp [show t ∉ Ioi (0 : ℝ) from not_lt.mpr h.le, exponentialPDF_of_neg h]
  · simp [show t ∈ Ioi (0 : ℝ) from h]

/-- Exact pushforward of the observation law; no moment assumptions. -/
theorem map_chart_law {p : ℝ × ℝ} (hp : p ∈ domain) :
    (law p).map (chart p) = expMeasure p.1 := by
  apply Measure.ext
  intro A hA
  rw [Measure.map_apply (measurable_chart p) hA, law,
    withDensity_apply _ ((measurable_chart p) hA)]
  let S := Ioi (0 : ℝ) ∩ chart p ⁻¹' A
  have hS : MeasurableSet S := measurableSet_Ioi.inter ((measurable_chart p) hA)
  have himage : chart p '' S = Ioi 0 ∩ A := by
    rw [show chart p '' S = chart p '' Ioi 0 ∩ A by exact image_inter_preimage _ _ _, chart_image hp]
  have hj := lintegral_image_eq_lintegral_abs_deriv_mul hS
    (fun x hx ↦ (chart_hasDerivAt hp hx.1).hasDerivWithinAt)
    ((chart_injOn hp).mono inter_subset_left) (exponentialPDF p.1)
  rw [himage] at hj
  calc
    _ = ∫⁻ x in S, ENNReal.ofReal (exp (logDensity x p)) := by
      rw [← lintegral_indicator ((measurable_chart p) hA), ← lintegral_indicator hS]
      apply lintegral_congr
      intro x
      by_cases hx : 0 < x <;> by_cases ha : chart p x ∈ A <;> simp [S,hx,ha]
    _ = _ := by
      have hh : (∫⁻ x in S, ENNReal.ofReal (exp (logDensity x p))) =
          ∫⁻ x in S, ENNReal.ofReal |p.2 / (1 + p.2 * x)| * exponentialPDF p.1 (chart p x) :=
        setLIntegral_congr_fun hS (fun x hx ↦ density_eq_exponential hp hx.1)
      rw [hh, ← hj]
      change _ = (volume.withDensity (exponentialPDF p.1)) A
      rw [withDensity_apply _ hA, ← lintegral_indicator hA,
        ← lintegral_indicator (measurableSet_Ioi.inter hA)]
      apply lintegral_congr_ae
      filter_upwards [exponentialPDF_zero_off_positive p.1] with x hx
      by_cases hAx : x ∈ A
      · simpa [hAx, Set.indicator_apply] using hx.symm
      · simp [hAx]

/-- The density defines a probability measure. -/
theorem law_isProbabilityMeasure {p : ℝ × ℝ} (hp : p ∈ domain) :
    IsProbabilityMeasure (law p) := by
  let := isProbabilityMeasure_expMeasure (show 0 < p.1 from hp.1)
  constructor
  have h := congrArg (fun m : Measure ℝ ↦ m univ) (map_chart_law hp)
  rw [Measure.map_apply (measurable_chart p) MeasurableSet.univ, preimage_univ] at h
  rw [measure_univ (μ := expMeasure p.1)] at h
  exact h

theorem law_support (p : ℝ × ℝ) : ∀ᵐ x ∂law p, 0 < x := by
  rw [law]
  apply (ae_withDensity_iff (by
    apply Measurable.ite measurableSet_Ioi
    · unfold logDensity UnivariateML.Lomax.logDensity
      fun_prop
    · exact measurable_const)).mpr
  filter_upwards with x hx
  by_contra hn
  simp [hn] at hx

/-- Exact exponential tilt of the transformed observation. -/
theorem exponential_tilt {p : ℝ × ℝ} (hp : p ∈ domain) {t : ℝ}
    (ht : t < p.1) :
    Integrable (fun x ↦ exp (t * chart p x)) (law p) ∧
      (∫ x, exp (t * chart p x) ∂law p) = p.1 / (p.1 - t) := by
  have hk : 0 < p.1 := hp.1
  have hkt : 0 < p.1 - t := sub_pos.mpr ht
  have hC : 0 < p.1 / (p.1 - t) := div_pos hk hkt
  have hmeas : Measurable (fun x : ℝ ↦ exp (t * x)) := by fun_prop
  have hpdf (k : ℝ) : Measurable (exponentialPDF k) :=
    (measurable_exponentialPDFReal _).ennreal_ofReal
  have hlin : (∫⁻ x, ENNReal.ofReal (exp (t * x)) ∂expMeasure p.1) =
      ENNReal.ofReal (p.1 / (p.1 - t)) := by
    change (∫⁻ x, ENNReal.ofReal (exp (t * x))
      ∂volume.withDensity (exponentialPDF p.1)) = _
    rw [lintegral_withDensity_eq_lintegral_mul _ (hpdf _) hmeas.ennreal_ofReal]
    have he : (fun x : ℝ ↦ exponentialPDF p.1 x * ENNReal.ofReal (exp (t * x))) =
        fun x ↦ ENNReal.ofReal (p.1 / (p.1 - t)) * exponentialPDF (p.1 - t) x := by
      funext x
      by_cases hx : 0 ≤ x
      · rw [exponentialPDF_of_nonneg hx, exponentialPDF_of_nonneg hx,
          ← ENNReal.ofReal_mul (mul_pos hk (exp_pos _)).le,
          ← ENNReal.ofReal_mul hC.le]
        congr 1
        rw [mul_assoc, ← exp_add, show -(p.1 * x) + t * x = -((p.1 - t) * x) by ring]
        field_simp
      · rw [exponentialPDF_of_neg (lt_of_not_ge hx), exponentialPDF_of_neg (lt_of_not_ge hx)]
        simp
    simp only [Pi.mul_apply]
    rw [he, lintegral_const_mul _ (hpdf _), lintegral_exponentialPDF_eq_one hkt, mul_one]
  have hi : Integrable (fun x : ℝ ↦ exp (t * x)) (expMeasure p.1) :=
    (lintegral_ofReal_ne_top_iff_integrable hmeas.aestronglyMeasurable
      (ae_of_all _ fun x ↦ (exp_pos _).le)).mp (hlin ▸ ENNReal.ofReal_ne_top)
  have hvalue : (∫ x, exp (t * x) ∂expMeasure p.1) = p.1 / (p.1 - t) := by
    rw [integral_eq_lintegral_of_nonneg_ae (ae_of_all _ fun x ↦ (exp_pos _).le)
      hmeas.aestronglyMeasurable, hlin, ENNReal.toReal_ofReal hC.le]
  have hmap := map_chart_law hp
  rw [← hmap] at hi hvalue
  refine ⟨hi.comp_measurable (measurable_chart p), ?_⟩
  rw [integral_map (measurable_chart p).aemeasurable hmeas.aestronglyMeasurable] at hvalue
  exact hvalue

theorem chart_moments {p : ℝ × ℝ} (hp : p ∈ domain) :
    MemLp (chart p) 2 (law p) ∧
      (∫ x, chart p x ∂law p) = p.1⁻¹ ∧
      Var[chart p; law p] = p.1⁻¹ ^ 2 := by
  let := law_isProbabilityMeasure hp
  have hk : 0 < p.1 := hp.1
  have hint : 0 ∈ _root_.interior (integrableExpSet (chart p) (law p)) := by
    apply interior_mono (s := Iio p.1)
    · exact fun t ht ↦ (exponential_tilt hp ht).1
    · rwa [isOpen_Iio.interior_eq]
  have he : cgf (chart p) (law p) =ᶠ[𝓝 0]
      fun t ↦ log p.1 - log (p.1 - t) := by
    filter_upwards [show ∀ᶠ t : ℝ in 𝓝 0, t ∈ Iio p.1 from Iio_mem_nhds hk] with t ht
    rw [cgf, mgf, (exponential_tilt hp ht).2, log_div hk.ne' (sub_pos.mpr ht).ne']
  have hd (t : ℝ) (ht : t < p.1) :
      HasDerivAt (fun s ↦ log p.1 - log (p.1 - s)) (p.1 - t)⁻¹ t := by
    convert ((((hasDerivAt_id t).const_sub p.1).log (sub_pos.mpr ht).ne').const_sub (log p.1)) using 1
    · rfl
    · simp only [id_eq]; ring
  refine ⟨memLp_of_mem_interior_integrableExpSet hint 2, ?_, ?_⟩
  · have h := he.deriv_eq
    rw [deriv_cgf_zero hint, (hd 0 hk).deriv, sub_zero] at h
    simpa [Measure.real] using h
  · have h := he.iteratedDeriv_eq 2
    rw [iteratedDeriv_two_cgf_eq_integral hint, deriv_cgf_zero hint, iteratedDeriv_succ, iteratedDeriv_one] at h
    simp only [Measure.real, measure_univ, ENNReal.toReal_one, div_one] at h
    rw [variance_eq_integral (memLp_of_mem_interior_integrableExpSet hint 2).aemeasurable]
    have he' : deriv (fun s ↦ log p.1 - log (p.1 - s)) =ᶠ[𝓝 0]
        fun t ↦ (p.1 - t)⁻¹ := by
      filter_upwards [show ∀ᶠ t : ℝ in 𝓝 0, t ∈ Iio p.1 from Iio_mem_nhds hk] with t ht
      exact (hd t ht).deriv
    rw [he'.deriv_eq] at h
    have hder := ((hasDerivAt_id (0 : ℝ)).const_sub p.1).inv (by simpa using hk.ne')
    have hder' := hder.deriv
    change deriv (fun t : ℝ ↦ (p.1 - t)⁻¹) 0 = _ at hder'
    rw [hder'] at h
    simpa [inv_pow, div_eq_mul_inv, mgf_zero, Measure.real] using h

/-- Mixed exponential moment obtained by differentiating the exact tilt. -/
theorem chart_exp_moment {p : ℝ × ℝ} (hp : p ∈ domain) {t : ℝ}
    (ht : t < p.1) :
    (∫ x, chart p x * exp (t * chart p x) ∂law p) = p.1 / (p.1 - t)^2 := by
  have hint : t ∈ _root_.interior (integrableExpSet (chart p) (law p)) := by
    apply interior_mono (s := Iio p.1)
    · exact fun u hu ↦ (exponential_tilt hp hu).1
    · rwa [isOpen_Iio.interior_eq]
  have he : mgf (chart p) (law p) =ᶠ[𝓝 t] fun u ↦ p.1 / (p.1 - u) := by
    filter_upwards [show ∀ᶠ u : ℝ in 𝓝 t, u ∈ Iio p.1 from Iio_mem_nhds ht] with u hu
    exact (exponential_tilt hp hu).2
  have hd := ((hasDerivAt_id t).const_sub p.1).inv (sub_pos.mpr ht).ne'
  have hd' := hd.const_mul p.1
  have hh := he.deriv_eq
  rw [deriv_mgf hint] at hh
  have hform : HasDerivAt (fun u ↦ p.1 / (p.1 - u)) (p.1 / (p.1 - t)^2) t := by
    convert hd' using 1
    · funext u
      rw [div_eq_mul_inv]
      rfl
    · simp only [id_eq]
      ring
  rwa [hform.deriv] at hh

/-- Both score components have square-integrable moments at every
interior truth; the bounded rate score does not need E[X] finite. -/
theorem score_memLp {p : ℝ × ℝ} (hp : p ∈ domain) :
    MemLp (fun x ↦ shapeScore x p) 2 (law p) ∧
      MemLp (fun x ↦ rateScore x p) 2 (law p) := by
  let := law_isProbabilityMeasure hp
  have hk : 0 < p.1 := hp.1
  have hr : 0 < p.2 := hp.2
  refine ⟨(memLp_const p.1⁻¹).sub (chart_moments hp).1, ?_⟩
  have hm : Measurable (fun x ↦ rateScore x p) := by unfold rateScore; fun_prop
  refine (memLp_const (p.2⁻¹ + (p.1 + 1) * p.2⁻¹)).mono' hm.aestronglyMeasurable ?_
  filter_upwards [law_support p] with x hx
  have h := ratio_bound hx hr le_rfl
  unfold rateScore
  rw [Real.norm_eq_abs]
  calc
    _ ≤ |p.2⁻¹| + |(p.1 + 1) * x / (1 + p.2 * x)| := abs_sub _ _
    _ = p.2⁻¹ + (p.1 + 1) * (x / (1 + p.2 * x)) := by
      rw [mul_div_assoc, abs_of_nonneg (inv_nonneg.mpr hr.le),
        abs_of_nonneg (mul_nonneg (by linarith) h.1)]
    _ ≤ _ := by gcongr; exact h.2

/-- The shape score is centered. -/
theorem shape_score_mean {p : ℝ × ℝ} (hp : p ∈ domain) :
    (∫ x, shapeScore x p ∂law p) = 0 := by
  let := law_isProbabilityMeasure hp
  have hi := (chart_moments hp).1.integrable (by norm_num)
  change (∫ x, p.1⁻¹ - chart p x ∂law p) = 0
  rw [integral_sub (integrable_const _) hi, integral_const, (chart_moments hp).2.1]
  simp

/-- Express the rate score using the exponential chart. -/
theorem rate_score_chart {p : ℝ × ℝ} (hp : p ∈ domain) {x : ℝ} (hx : 0 < x) :
    rateScore x p = ((p.1 + 1) * exp (-chart p x) - p.1) / p.2 := by
  have hr : 0 < p.2 := hp.2
  have hu : 0 < 1 + p.2 * x := by positivity
  unfold rateScore chart
  rw [exp_neg, exp_log hu]
  field_simp
  ring

theorem rate_score_mean {p : ℝ × ℝ} (hp : p ∈ domain) :
    (∫ x, rateScore x p ∂law p) = 0 := by
  let := law_isProbabilityMeasure hp
  have hk : 0 < p.1 := hp.1
  have hr : 0 < p.2 := hp.2
  have h := exponential_tilt hp (t := -1) (by linarith)
  have hi : Integrable (fun x ↦ exp (-chart p x)) (law p) := by simpa using h.1
  have hv : (∫ x, exp (-chart p x) ∂law p) = p.1 / (p.1 + 1) := by
    simpa using h.2
  calc
    _ = ∫ x, ((p.1 + 1) * exp (-chart p x) - p.1) / p.2 ∂law p :=
      integral_congr_ae ((law_support p).mono fun x hx ↦ rate_score_chart hp hx)
    _ = _ := by
      rw [integral_div, integral_sub (hi.const_mul _) (integrable_const _),
        integral_const_mul, hv, integral_const]
      simp only [Measure.real, measure_univ, ENNReal.toReal_one, one_smul]
      field_simp
      ring

/-- The directional score variance is strictly positive in every
nonzero reported-coordinate direction. -/
theorem directional_variance_pos {p : ℝ × ℝ} (hp : p ∈ domain)
    {a b : ℝ} (hab : a ≠ 0 ∨ b ≠ 0) :
    0 < Var[fun x ↦ a * shapeScore x p + b * rateScore x p; law p] := by
  let := law_isProbabilityMeasure hp
  let f := fun x ↦ a * shapeScore x p + b * rateScore x p
  let c := ∫ x, f x ∂law p
  have h₂ : MemLp f 2 (law p) :=
    ((score_memLp hp).1.const_mul a).add ((score_memLp hp).2.const_mul b)
  refine (variance_nonneg _ _).lt_of_ne' ?_
  intro hv
  have he := ae_eq_integral_of_variance_eq_zero h₂ hv
  have hmeas : Measurable (fun x ↦ if 0 < x then ENNReal.ofReal (exp (logDensity x p)) else 0) := by
    apply Measurable.ite measurableSet_Ioi
    · unfold logDensity UnivariateML.Lomax.logDensity
      fun_prop
    · exact measurable_const
  have hae : ∀ᵐ x : ℝ ∂volume, 0 < x → f x = c := by
    have he' := (ae_withDensity_iff hmeas).mp he
    refine he'.mono fun x hx hpos ↦ hx ?_
    simp [hpos, exp_pos]
  have hc : ContinuousOn f (Ioi 0) := by
    intro x hx
    have hr : 0 < p.2 := hp.2
    have hx' : 0 < x := hx
    have hu : 0 < 1 + p.2 * x := by positivity
    apply ContinuousAt.continuousWithinAt
    unfold f shapeScore rateScore
    fun_prop (disch := positivity)
  have hall (x : ℝ) (hx : 0 < x) : f x = c := by
    by_contra hn
    let W := Ioi (0 : ℝ) ∩ f ⁻¹' ({c} : Set ℝ)ᶜ
    have ho : IsOpen W := hc.isOpen_inter_preimage isOpen_Ioi isClosed_singleton.isOpen_compl
    have hnon : W.Nonempty := ⟨x, hx, hn⟩
    have hz : volume W = 0 := by
      have hav : ∀ᵐ y : ℝ ∂volume, y ∉ W :=
        hae.mono fun y hy hw ↦ hw.2 (hy hw.1)
      simpa only [not_not, ofPred_mem_eq] using ae_iff.mp hav
    exact (ho.measure_pos (μ := (volume : Measure ℝ)) hnon).ne' hz
  have hh := score_projection_constant hp hall
  exact hab.elim (fun hn ↦ hn hh.1) (fun hn ↦ hn hh.2)

theorem shape_score_second {p : ℝ × ℝ} (hp : p ∈ domain) :
    (∫ x, (shapeScore x p)^2 ∂law p) = p.1⁻¹ ^ 2 := by
  let := law_isProbabilityMeasure hp
  have h : Var[fun x ↦ shapeScore x p; law p] = Var[chart p; law p] :=
    variance_const_sub (chart_moments hp).1.aestronglyMeasurable _
  rw [variance_eq_sub (score_memLp hp).1, shape_score_mean hp,
    (chart_moments hp).2.2] at h
  simpa using h

theorem rate_score_second {p : ℝ × ℝ} (hp : p ∈ domain) :
    (∫ x, (rateScore x p)^2 ∂law p) = p.1 / (p.2^2 * (p.1+2)) := by
  let := law_isProbabilityMeasure hp
  have hk : 0 < p.1 := hp.1
  have hr : 0 < p.2 := hp.2
  let e := fun x ↦ exp (-chart p x)
  have h₁ := exponential_tilt hp (t := -1) (by linarith)
  have h₂ := exponential_tilt hp (t := -2) (by linarith)
  have hi : Integrable e (law p) := by simpa [e] using h₁.1
  have hi₂ : Integrable (fun x ↦ e x ^ 2) (law p) := by
    simpa [e, ← exp_nat_mul] using h₂.1
  have hv : (∫ x, e x ∂law p) = p.1 / (p.1+1) := by simpa [e] using h₁.2
  have hv₂ : (∫ x, e x ^ 2 ∂law p) = p.1 / (p.1+2) := by
    simpa [e, ← exp_nat_mul] using h₂.2
  calc
    _ = ∫ x, ((p.1+1)^2 * e x ^ 2 - (2*p.1*(p.1+1)) * e x + p.1^2) / p.2^2 ∂law p := by
      apply integral_congr_ae
      filter_upwards [law_support p] with x hx
      rw [rate_score_chart hp hx]
      unfold e
      ring
    _ = _ := by
      rw [integral_div, integral_add (f := fun x ↦ (p.1+1)^2 * e x ^ 2 - (2*p.1*(p.1+1))*e x)
        ((hi₂.const_mul _).sub (hi.const_mul _)) (integrable_const _),
        integral_sub (f := fun x ↦ (p.1+1)^2 * e x ^ 2) (hi₂.const_mul _) (hi.const_mul _), integral_const_mul,
        integral_const_mul, hv, hv₂, integral_const]
      simp only [Measure.real, measure_univ, ENNReal.toReal_one, one_smul]
      field_simp
      ring

theorem cross_score_second {p : ℝ × ℝ} (hp : p ∈ domain) :
    (∫ x, shapeScore x p * rateScore x p ∂law p) = 1 / (p.2*(p.1+1)) := by
  let := law_isProbabilityMeasure hp
  have hk : 0 < p.1 := hp.1
  have hr : 0 < p.2 := hp.2
  let e := fun x ↦ exp (-chart p x)
  have h₁ := exponential_tilt hp (t := -1) (by linarith)
  have hi : Integrable e (law p) := by simpa [e] using h₁.1
  have hv : (∫ x, e x ∂law p) = p.1 / (p.1+1) := by simpa [e] using h₁.2
  have ht := (chart_moments hp).1.integrable (by norm_num)
  have hc : Integrable (fun x ↦ chart p x * e x) (law p) := by
    have hint : (-1 : ℝ) ∈ _root_.interior (integrableExpSet (chart p) (law p)) := by
      apply interior_mono (s := Iio p.1)
      · exact fun t ht ↦ (exponential_tilt hp ht).1
      · rw [isOpen_Iio.interior_eq]; exact show -1 < p.1 by linarith
    simpa [e] using integrable_pow_mul_exp_of_mem_interior_integrableExpSet hint 1
  have hcv : (∫ x, chart p x * e x ∂law p) = p.1 / (p.1+1)^2 := by
    simpa [e] using chart_exp_moment hp (t := -1) (by linarith)
  calc
    _ = ∫ x, (p.1⁻¹*(p.1+1)*e x - 1 -
      (p.1+1)*(chart p x*e x) + p.1*chart p x) / p.2 ∂law p := by
      apply integral_congr_ae
      filter_upwards [law_support p] with x hx
      rw [rate_score_chart hp hx]
      unfold e shapeScore chart
      field_simp
      ring
    _ = _ := by
      rw [integral_div, integral_add (f := fun x ↦ p.1⁻¹*(p.1+1)*e x - 1 - (p.1+1)*(chart p x*e x))
        (((hi.const_mul _).sub (integrable_const _)).sub (hc.const_mul _)) (ht.const_mul _),
        integral_sub (f := fun x ↦ p.1⁻¹*(p.1+1)*e x - 1) ((hi.const_mul _).sub (integrable_const _)) (hc.const_mul _),
        integral_sub (f := fun x ↦ p.1⁻¹*(p.1+1)*e x) (hi.const_mul _) (integrable_const _),
        integral_const_mul, integral_const_mul, integral_const_mul,
        hv, hcv, (chart_moments hp).2.1, integral_const]
      simp only [Measure.real, measure_univ, ENNReal.toReal_one, one_smul]
      field_simp
      ring

set_option maxHeartbeats 500000 in
/-- The first two moments of the observation-dependent Hessian factor. -/
theorem ratio_moments {p : ℝ × ℝ} (hp : p ∈ domain) :
    (∫ x, x / (1 + p.2*x) ∂law p) = 1 / (p.2*(p.1+1)) ∧
    (∫ x, (x / (1 + p.2*x))^2 ∂law p) =
      2 / (p.2^2*(p.1+1)*(p.1+2)) := by
  let := law_isProbabilityMeasure hp
  have hk : 0 < p.1 := hp.1
  have hr : 0 < p.2 := hp.2
  let q := fun x : ℝ ↦ x / (1 + p.2*x)
  have hm : Measurable q := by unfold q; fun_prop
  have hq : MemLp q 2 (law p) := by
    refine (memLp_const p.2⁻¹).mono' hm.aestronglyMeasurable ?_
    filter_upwards [law_support p] with x hx
    have h := ratio_bound hx hr le_rfl
    change ‖q x‖ ≤ p.2⁻¹
    rw [Real.norm_eq_abs, abs_of_nonneg h.1]; exact h.2
  have hqi := hq.integrable (by norm_num)
  have hq₂ := hq.integrable_sq
  have hmean := rate_score_mean hp
  have he : (fun x ↦ rateScore x p) = fun x ↦ p.2⁻¹ - (p.1+1)*q x := by
    funext x
    unfold rateScore q
    ring
  rw [he, integral_sub (integrable_const _) (hqi.const_mul _), integral_const,
    integral_const_mul] at hmean
  simp only [Measure.real, measure_univ, ENNReal.toReal_one, one_smul] at hmean
  have hqmean : (∫ x, q x ∂law p) = 1 / (p.2*(p.1+1)) := by
    apply (eq_div_iff (by positivity)).mpr
    have h := congrArg (fun z : ℝ ↦ p.2*z) hmean
    field_simp at h
    linear_combination -h
  have hsecond := rate_score_second hp
  have he₂ (x : ℝ) : (rateScore x p)^2 =
      p.2⁻¹^2 - (2*p.2⁻¹*(p.1+1))*q x + (p.1+1)^2*q x^2 := by
    rw [congrFun he x]
    ring
  simp_rw [he₂] at hsecond
  rw [integral_add (f := fun x ↦ p.2⁻¹^2 - (2*p.2⁻¹*(p.1+1))*q x)
    ((integrable_const _).sub (hqi.const_mul _)) (hq₂.const_mul _),
    integral_sub (integrable_const _) (hqi.const_mul _),
    integral_const, integral_const_mul, integral_const_mul, hqmean] at hsecond
  simp only [Measure.real, measure_univ, ENNReal.toReal_one, one_smul] at hsecond
  refine ⟨hqmean, ?_⟩
  apply (eq_div_iff (by positivity)).mpr
  field_simp at hsecond
  change (∫ x, q x^2 ∂law p) * (p.2^2*(p.1+1)*(p.1+2)) = 2
  have hh : ((∫ x, q x^2 ∂law p) * (p.2^2*(p.1+1)*(p.1+2)) - 2) * (p.1+1) = 0 := by
    linear_combination hsecond
  exact sub_eq_zero.mp ((mul_eq_zero.mp hh).resolve_right (by positivity))

theorem measurable_logDensity (p : ℝ × ℝ) : Measurable (fun x ↦ logDensity x p) := by
  unfold logDensity UnivariateML.Lomax.logDensity
  fun_prop

theorem integrable_logDensity_truth {p : ℝ × ℝ} (hp : p ∈ domain) :
    Integrable (fun x ↦ logDensity x p) (law p) := by
  let := law_isProbabilityMeasure hp
  change Integrable (fun x ↦ log p.1 + log p.2 - (p.1+1)*chart p x) (law p)
  exact (integrable_const _).sub (((chart_moments hp).1.integrable (by norm_num)).const_mul _)

theorem mean_logDensity_truth {p : ℝ × ℝ} (hp : p ∈ domain) :
    (∫ x, logDensity x p ∂law p) = log p.1 + log p.2 - (p.1+1)/p.1 := by
  let := law_isProbabilityMeasure hp
  change (∫ x, log p.1 + log p.2 - (p.1+1)*chart p x ∂law p) = _
  rw [integral_sub (integrable_const _) (((chart_moments hp).1.integrable (by norm_num)).const_mul _),
    integral_const, integral_const_mul, (chart_moments hp).2.1]
  simp [Measure.real, div_eq_mul_inv]

/-- Log observations have a first absolute moment even at infinite-mean
Lomax truths. The chart transforms to an exponential; its log moment is
the already formalized gamma log sufficient-statistic moment. -/
theorem integrable_log_observation {p : ℝ × ℝ} (hp : p ∈ domain) :
    Integrable log (law p) := by
  have hk : 0 < p.1 := hp.1
  have hr : 0 < p.2 := hp.2
  let := law_isProbabilityMeasure hp
  let := isProbabilityMeasure_expMeasure hk
  let g := (Icc (0 : ℝ) 1).indicator log
  have hgmeas : Measurable g := measurable_log.indicator measurableSet_Icc
  have hg0 : Integrable g volume := by
    apply (integrable_indicator_iff measurableSet_Icc).mpr
    exact (intervalIntegrable_iff_integrableOn_Icc_of_le (by norm_num)).mp
      intervalIntegral.intervalIntegrable_log'
  have hpdf : Measurable (exponentialPDF p.1) :=
    (measurable_exponentialPDFReal _).ennreal_ofReal
  have hg : Integrable g (expMeasure p.1) := by
    change Integrable g (volume.withDensity (exponentialPDF p.1))
    rw [integrable_withDensity_iff_integrable_smul' hpdf (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    refine (hg0.norm.const_mul p.1).mono' ((hpdf.ennreal_toReal).smul hgmeas).aestronglyMeasurable ?_
    filter_upwards with t
    by_cases ht : 0 ≤ t
    · rw [exponentialPDF_of_nonneg ht, ENNReal.toReal_ofReal (mul_nonneg hk.le (exp_pos _).le),
        norm_smul, Real.norm_eq_abs, abs_of_nonneg (mul_nonneg hk.le (exp_pos _).le)]
      have he : exp (-(p.1*t)) ≤ 1 := exp_le_one_iff.mpr (neg_nonpos.mpr (mul_nonneg hk.le ht))
      change p.1 * exp (-(p.1*t)) * ‖g t‖ ≤ p.1 * ‖g t‖
      nlinarith [mul_nonneg (mul_nonneg hk.le (sub_nonneg.mpr he)) (norm_nonneg (g t))]
    · simp [exponentialPDF_of_neg (lt_of_not_ge ht)]
      positivity
  have hg' : Integrable (g ∘ chart p) (law p) := by
    rw [← map_chart_law hp] at hg
    exact hg.comp_measurable (measurable_chart p)
  have ht := (chart_moments hp).1.integrable (by norm_num)
  have hlog' : Integrable (log ∘ chart p) (law p) := by
    refine (hg'.norm.add ht.norm).mono' (measurable_log.comp (measurable_chart p)).aestronglyMeasurable ?_
    filter_upwards [law_support p] with x hx
    have hpos : 0 < chart p x := log_pos (by linarith [mul_pos hr hx])
    change ‖log (chart p x)‖ ≤ ‖g (chart p x)‖ + ‖chart p x‖
    by_cases h : chart p x ≤ 1
    · rw [show g (chart p x) = log (chart p x) from indicator_of_mem (s := Icc (0 : ℝ) 1) ⟨hpos.le,h⟩ _]
      exact le_add_of_nonneg_right (norm_nonneg _)
    · rw [show g (chart p x) = 0 from indicator_of_notMem (s := Icc (0 : ℝ) 1) (fun hh ↦ h hh.2) _, norm_zero,zero_add,
        Real.norm_eq_abs, Real.norm_eq_abs, abs_of_nonneg (log_nonneg (le_of_not_ge h)),
        abs_of_nonneg hpos.le]
      linarith [log_le_sub_one_of_pos hpos]
  have ht := (chart_moments hp).1.integrable (by norm_num)
  refine ((hlog'.norm.add ht.norm).add (integrable_const |log p.2|)).mono' (measurable_log.aestronglyMeasurable) ?_
  filter_upwards [law_support p] with x hx
  have hpos : 0 < chart p x := log_pos (by linarith [mul_pos hr hx])
  have hu : 0 < 1 + p.2*x := by positivity
  have hc : chart p x ≤ p.2*x := by
    have hh := log_le_sub_one_of_pos hu
    unfold chart
    linarith
  have hlow : log (chart p x) - log p.2 ≤ log x := by
    rw [← log_div hpos.ne' hr.ne']
    exact log_le_log (div_pos hpos hr) ((div_le_iff₀ hr).mpr (by linarith))
  have hup : log x ≤ chart p x - log p.2 := by
    rw [le_sub_iff_add_le, ← log_mul hx.ne' hr.ne', chart, mul_comm x]
    exact log_le_log (mul_pos hr hx) (by linarith)
  change ‖log x‖ ≤ ‖log (chart p x)‖ + ‖chart p x‖ + |log p.2|
  simp only [Real.norm_eq_abs]
  rw [abs_le]
  constructor <;> linarith [neg_abs_le (log (chart p x)), le_abs_self (log (chart p x)),
    neg_abs_le (log p.2), le_abs_self (log p.2), le_abs_self (chart p x)]

end Asymptotics.Lomax

end
