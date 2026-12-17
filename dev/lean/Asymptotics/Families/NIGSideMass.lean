module

public import Asymptotics.Families.NIGSideBase
public import Mathlib.Probability.Moments.Basic
import Asymptotics.Families.NIGContinuousTrace
import Mathlib.Tactic

set_option linter.style.header false

/-! # The positive skew-Cauchy side law

Tilting a side density by a negative exponent gives an interior NIG density.
Its mass determines the exact transform. Fatou's lemma gives finite mass at
the side and the same tilt supplies domination to pass to zero.

## Deviations

These statements use oriented observations. Location is arbitrary.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
open UnivariateML.NIG2Escape UnivariateML.NIGCollapse
namespace Asymptotics.NIGSide
open NIGDistinctEscape (observationDensity observationLaw observationLaw_probability
  observationDensity_pos observationDensity_continuous closedCone_density_continuous)

private theorem tilt_feasible {p : V} (hp : p ∈ domain) {t : ℝ}
    (ht : 0 < t) (ht' : t < 2 * p 0) : (p 0, p 0-t, p 1, p 2) ∈ feasible :=
  ⟨hp.2, abs_lt.mpr ⟨by dsimp; linarith, by dsimp; linarith⟩⟩

theorem laplace {p : V} (hp : p ∈ domain) {t : ℝ} (ht : 0 < t) (ht' : t < 2 * p 0) :
    mgf id (law p) (-t) = exp (-t * p 2 - p 1 * sqrt (t*(2 * p 0-t))) := by
  let q : Param := (p 0, p 0-t, p 1, p 2)
  have hq : q ∈ feasible := tilt_feasible hp ht ht'
  let := observationLaw_probability hq
  let c := exp (-t * p 2 - p 1 * sqrt (t*(2 * p 0-t)))
  have hd : Continuous (observationDensity (point p 0)) := by
    simp only [point, add_zero]
    exact (closedCone_density_continuous hp.1.le hp.2).comp
      (continuous_id.sub continuous_const)
  have hpos := density_pos hp
  have hm : (∫ _ : ℝ, c ∂observationLaw q) = c := by simp
  change _ = c
  rw [← hm, mgf, law_eq hp, observationLaw, observationLaw,
    integral_withDensity_eq_integral_toReal_smul hd.measurable.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),
    integral_withDensity_eq_integral_toReal_smul
      (observationDensity_continuous hq).measurable.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  apply integral_congr_ae
  refine ae_of_all _ fun x ↦ ?_
  have hpos' := observationDensity_pos hq x
  simp only [ENNReal.toReal_ofReal (hpos x).le, ENNReal.toReal_ofReal hpos'.le,
    id_eq, smul_eq_mul]
  have hr : log (observationDensity q x) - log (observationDensity (point p 0) x) =
      p 1 * sqrt (t*(2 * p 0-t)) - t*(x-p 2) := by
    simp only [q, observationDensity, point, add_zero]
    exact NIGBoundaryProfiles.skew_log_ratio hp.1 hp.2 ht.le ht'.le
  conv_lhs => lhs; rw [← exp_log (hpos x)]
  conv_rhs => lhs; rw [← exp_log hpos']
  unfold c
  rw [← exp_add, ← exp_add]
  exact congrArg exp (by linarith)

theorem laplace_integrable {p : V} (hp : p ∈ domain) {t : ℝ} (ht : 0 < t)
    (ht' : t < 2 * p 0) : Integrable (fun x ↦ exp (-t*x)) (law p) :=
  Integrable.of_integral_ne_zero ((laplace hp ht ht').trans_ne (exp_pos _).ne')

theorem probability {p : V} (hp : p ∈ domain) : IsProbabilityMeasure (law p) := by
  have ha : 0 < p 0 := hp.1
  obtain ⟨u, -, hu, hlim⟩ := exists_seq_strictAnti_tendsto' ha
  have hta : p 0 < 2 * p 0 := by linarith
  have hfinite : IsFiniteMeasure (law p) := by
    let q (n : ℕ) : Param := (p 0, p 0-u n, p 1, p 2)
    have hq (n : ℕ) : q n ∈ feasible :=
      tilt_feasible hp (hu n).1 ((hu n).2.trans hta)
    have hβ : Tendsto (fun n ↦ p 0-u n) atTop (𝓝 (p 0)) := by
      simpa using (hlim.const_sub (p 0))
    have hd (x : ℝ) : Tendsto (fun n ↦ observationDensity (q n) x) atTop
        (𝓝 (observationDensity (point p 0) x)) := by
      simp only [q, observationDensity, point, add_zero]
      exact UnivariateML.NIGFaces.bounded_shape_face ha.le hp.2 tendsto_const_nhds hβ
        tendsto_const_nhds tendsto_const_nhds (Eventually.of_forall fun _ ↦ ha.le)
    constructor
    rw [law_eq hp, observationLaw, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ]
    exact lt_of_le_of_lt (NIGDistinctEscape.trace_subprobability hq hd).2 ENNReal.one_lt_top
  have hL : Tendsto (fun n ↦ ∫ x, exp (-u n*x) ∂law p) atTop
      (𝓝 (∫ _ : ℝ, (1 : ℝ) ∂law p)) := by
    refine tendsto_integral_of_dominated_convergence (fun x ↦ 1 + exp (-p 0*x))
      (fun _ ↦ by fun_prop) ((integrable_const _).add (laplace_integrable hp ha hta)) ?_ ?_
    · intro n
      refine ae_of_all _ fun x ↦ ?_
      rw [norm_of_nonneg (exp_pos _).le]
      rcases le_total 0 x with hx|hx
      · exact (exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr
          (hu n).1.le) hx)).trans (le_add_of_nonneg_right (exp_pos _).le)
      · exact (exp_le_exp.mpr (mul_le_mul_of_nonpos_right (neg_le_neg (hu n).2.le) hx)).trans
          (le_add_of_nonneg_left zero_le_one)
    · exact ae_of_all _ fun x ↦ by simpa using (hlim.neg.mul_const x).rexp
  have hR : Tendsto (fun n ↦ ∫ x, exp (-u n*x) ∂law p) atTop (𝓝 1) := by
    have ht := ((hlim.neg.mul_const (p 2)).sub
      ((hlim.mul (hlim.const_sub (2 * p 0))).sqrt.const_mul (p 1))).rexp
    refine (show Tendsto (fun n ↦ exp (-u n*p 2 - p 1 * sqrt (u n*(2 * p 0-u n))))
      atTop (𝓝 1) from by simpa using ht).congr' ?_
    exact Eventually.of_forall fun n ↦ (laplace hp (hu n).1 ((hu n).2.trans hta)).symm
  have h := tendsto_nhds_unique hL hR
  rw [integral_const, smul_eq_mul, mul_one, Measure.real] at h
  constructor
  rw [← ENNReal.ofReal_toReal (measure_ne_top (law p) univ), h, ENNReal.ofReal_one]

theorem neg_integrable {p : V} (hp : p ∈ domain) : Integrable neg (law p) := by
  have ha : 0 < p 0 := hp.1
  refine ((laplace_integrable hp ha (by linarith)).div_const (p 0)).mono'
    (by unfold neg; fun_prop) ?_
  refine ae_of_all _ fun x ↦ ?_
  rw [norm_of_nonneg (show 0 ≤ neg x from le_max_right _ _)]
  apply max_le _ (by positivity)
  rw [le_div_iff₀ ha]
  linarith [Real.add_one_le_exp (-p 0*x)]

/-- A tilted envelope for any polynomial in the light tail. -/
theorem neg_exp_integrable {p : V} (hp : p ∈ domain) {t : ℝ} (ht : t < 2 * p 0)
    (k : ℕ) : Integrable (fun x ↦ (1 + neg x)^k * exp (t * neg x)) (law p) := by
  have ha : 0 < p 0 := hp.1
  obtain ⟨s, hs, hs'⟩ := exists_between (max_lt ht (by positivity : 0 < 2 * p 0))
  have hs₀ : 0 < s := (le_max_right _ _).trans_lt hs
  have hst : 0 < s-t := sub_pos.mpr ((le_max_left _ _).trans_lt hs)
  let := probability hp
  have hi : Integrable (fun x ↦ exp (s * neg x)) (law p) := by
    refine ((integrable_const (1 : ℝ)).add (laplace_integrable hp hs₀ hs')).mono'
      (by unfold neg; fun_prop) ?_
    refine ae_of_all _ fun x ↦ ?_
    rw [norm_of_nonneg (exp_pos _).le]
    rcases le_total 0 (-x) with hx|hx
    · rw [neg, max_eq_left hx, mul_neg, ← neg_mul]
      exact le_add_of_nonneg_left zero_le_one
    · rw [neg, max_eq_right hx, mul_zero, exp_zero]
      exact le_add_of_nonneg_right (exp_pos _).le
  refine (hi.const_mul ((k.factorial : ℝ) * exp (s-t) / (s-t)^k)).mono'
    (by unfold neg; fun_prop) ?_
  refine ae_of_all _ fun x ↦ ?_
  have hn : 0 ≤ neg x := le_max_right _ _
  rw [norm_of_nonneg (by positivity)]
  have h := Real.pow_div_factorial_le_exp _ (by positivity : 0 ≤ (s-t)*(1 + neg x)) k
  rw [div_le_iff₀ (by positivity), mul_pow] at h
  calc
    _ = ((s-t)^k*(1 + neg x)^k)*exp (t*neg x)/(s-t)^k := by field_simp
    _ ≤ (exp ((s-t)*(1 + neg x)) * k.factorial)*exp (t*neg x)/(s-t)^k := by gcongr
    _ = _ := by
      rw [mul_right_comm (exp _), ← exp_add, show (s-t)*(1 + neg x) + t*neg x =
        s-t+s*neg x by ring, exp_add]
      ring

end Asymptotics.NIGSide
