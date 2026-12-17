module

public import Asymptotics.Families.NIGSideBase
import Asymptotics.Families.NIGContinuousTrace
import all UnivariateML.Family.NIGCollapse
import Mathlib.Analysis.SpecialFunctions.JapaneseBracket
import Mathlib.Tactic

set_option linter.style.header false

/-! # Density envelopes on a skew-Cauchy side

The density has an integrable power tail on the heavy side. The light
side also has exponential decay. Keeping both factors permits comparison
of every compact set of side densities with a single reference law.

## Deviations

The observation has been oriented so the heavy tail is on the right.
No centering is required.
-/

@[expose] public section
open Real Set MeasureTheory
open scoped ENNReal
open UnivariateML.NIG2Escape UnivariateML.NIGExponent UnivariateML.NIGCollapse
open UnivariateML.NIGBessel
namespace Asymptotics.NIGSide
open NIGDistinctEscape (observationDensity observationLaw closedCone_density_continuous)

private noncomputable def height (p : V) : ℝ :=
  √((p 0 * p 1 ^ 2 / (2 * π) + 3 * p 1 / (8 * π)) *
    (1 + (1 + |p 2|) / p 1) ^ 3) * exp (2 * p 0 * |p 2|)

private theorem height_pos {p : V} (hp : p ∈ domain) : 0 < height p := by
  have ha : 0 < p 0 := hp.1
  have hd : 0 < p 1 := hp.2
  unfold height
  positivity

private theorem density_upper {p : V} (hp : p ∈ domain) (x : ℝ) :
    observationDensity (point p 0) x ≤
      height p * (1 + |x|) ^ (-(3 / 2) : ℝ) * exp (-2 * p 0 * neg x) := by
  have ha : 0 < p 0 := hp.1
  have hd : 0 < p 1 := hp.2
  let Q := q (p 1) (x - p 2)
  let A := p 0 * p 1 ^ 2 / (2 * π) + 3 * p 1 / (8 * π)
  let B := 1 + (1 + |p 2|) / p 1
  have hA : 0 < A := by unfold A; positivity
  have hB : 0 < B := by unfold B; positivity
  have hQ : 0 < Q := qpos hd _
  have hdQ : p 1 ≤ Q :=
    le_sqrt_of_sq_le (le_add_of_nonneg_right (sq_nonneg _))
  have hyQ : |x - p 2| ≤ Q := (q_bounds hd _).1
  have hQx : 1 + |x| ≤ B * Q := by
    have ht : |x| ≤ |x - p 2| + |p 2| := by simpa using abs_add_le (x - p 2) (p 2)
    have h := mul_le_mul_of_nonneg_left hdQ (by positivity : 0 ≤ (1 + |p 2|) / p 1)
    rw [div_mul_cancel₀ _ hd.ne'] at h
    unfold B
    linarith
  have hD : prefactor (p 0) (p 1) Q ≤ √(A * B ^ 3) * (1 + |x|) ^ (-(3 / 2) : ℝ) := by
    refine (prefactor_bounds ha hd hQ).2.1.trans ?_
    rw [rpow_neg (by positivity), ← div_eq_mul_inv]
    have he : (1 + |x|) ^ (3 / 2 : ℝ) = √((1 + |x|)^3) := by
      rw [sqrt_eq_rpow, ← rpow_natCast_mul (by positivity)]
      norm_num
    rw [he, ← sqrt_div (by positivity)]
    apply sqrt_le_sqrt
    calc
      _ ≤ A / Q ^ 3 := by
        unfold A
        field_simp
        nlinarith
      _ ≤ A * B ^ 3 / (1 + |x|) ^ 3 := by
        apply (div_le_div_iff₀ (by positivity) (by positivity)).mpr
        rw [mul_assoc, ← mul_pow]
        exact mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (by positivity) hQx 3) hA.le
  have he : exp (-exponent (p 0) (p 0) (p 1) (x - p 2)) ≤
      exp (2 * p 0 * |p 2|) * exp (-2 * p 0 * neg x) := by
    have h : 2 * neg x ≤ Q - (x - p 2) + 2 * |p 2| := by
      unfold neg
      rcases le_total (-x) 0 with hx | hx
      · rw [max_eq_right hx]
        linarith [(le_abs_self _).trans hyQ, abs_nonneg (p 2)]
      · rw [max_eq_left hx]
        linarith [(neg_le_abs _).trans hyQ, neg_le_abs (p 2)]
    rw [← exp_add]
    apply exp_le_exp.mpr
    simp only [exponent, sub_self, sqrt_zero, mul_zero, sub_zero]
    change -(p 0 * Q - p 0 * (x - p 2)) ≤ _
    linarith [mul_le_mul_of_nonneg_left h ha.le]
  simp only [observationDensity, point, add_zero, density]
  exact (mul_le_mul hD he (exp_nonneg _) (by positivity)).trans_eq
    (by unfold height A B; ring)

private theorem density_polynomial {p : V} (hp : p ∈ domain) (x : ℝ) :
    observationDensity (point p 0) x ≤ height p * (1 + |x|) ^ (-(3 / 2) : ℝ) := by
  have h := height_pos hp
  have hn : 0 ≤ neg x := le_max_right _ _
  refine (density_upper hp x).trans (mul_le_of_le_one_right (by positivity) ?_)
  exact exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg
    (mul_nonpos_of_nonpos_of_nonneg (by norm_num) hp.1.le) hn)

theorem d_bound {p : V} (hp : p ∈ domain) :
    ∃ C : ℝ, ∀ x, observationDensity (point p 0) x ≤ C := by
  refine ⟨height p, fun x ↦ (density_polynomial hp x).trans ?_⟩
  exact mul_le_of_le_one_right (height_pos hp).le
    (rpow_le_one_of_one_le_of_nonpos (le_add_of_nonneg_right (abs_nonneg _)) (by norm_num))

private theorem density_cont {p : V} (hp : p ∈ domain) :
    Continuous (observationDensity (point p 0)) := by
  simp only [point, add_zero]
  exact (closedCone_density_continuous hp.1.le hp.2).comp
    (continuous_id.sub continuous_const)

private theorem integrable_power {p : V} (hp : p ∈ domain) {r : ℝ} (hr : 2 / 3 < r) :
    Integrable (fun x ↦ observationDensity (point p 0) x ^ r) := by
  have h := height_pos hp
  have h' : 0 < r := by linarith
  have hi : Integrable (fun x : ℝ ↦ (1 + ‖x‖) ^ (-(3 / 2 * r) : ℝ)) :=
    integrable_one_add_norm (by simp; linarith)
  apply (hi.const_mul (height p ^ r)).mono'
    ((density_cont hp).measurable.pow_const _).aestronglyMeasurable
  refine ae_of_all _ fun x ↦ ?_
  have hd := density_pos hp x
  rw [norm_of_nonneg (by positivity), Real.norm_eq_abs]
  apply (rpow_le_rpow hd.le (density_polynomial hp x) h'.le).trans_eq
  rw [mul_rpow h.le (by positivity), ← rpow_mul (by positivity), neg_mul]

theorem d_log_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ log (observationDensity (point p 0) x)) (law p) := by
  have hm := (density_cont hp).measurable
  rw [law_eq hp, observationLaw, integrable_withDensity_iff_integrable_smul'
    hm.ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [ENNReal.toReal_ofReal (density_pos hp _).le, smul_eq_mul]
  apply ((integrable_power hp (by norm_num : (2 / 3 : ℝ) < 2)).add
    ((integrable_power hp (by norm_num : (2 / 3 : ℝ) < 5 / 6)).const_mul 6)).mono'
      (hm.mul hm.log).aestronglyMeasurable
  refine ae_of_all _ fun x ↦ ?_
  let d := observationDensity (point p 0) x
  have hd : 0 < d := density_pos hp x
  change ‖d * log d‖ ≤ d ^ (2 : ℝ) + 6 * d ^ (5 / 6 : ℝ)
  rw [norm_mul, norm_of_nonneg hd.le, Real.norm_eq_abs, rpow_two]
  rcases le_total 0 (log d) with hl | hl
  · rw [abs_of_nonneg hl]
    refine le_trans ?_ (le_add_of_nonneg_right (by positivity))
    nlinarith [log_le_sub_one_of_pos hd]
  · rw [abs_of_nonpos hl]
    refine le_trans ?_ (le_add_of_nonneg_left (sq_nonneg _))
    have h := log_le_rpow_div (inv_nonneg.mpr hd.le) (by norm_num : (0 : ℝ) < 1 / 6)
    rw [log_inv, ← rpow_neg_eq_inv_rpow] at h
    rw [show (5 / 6 : ℝ) = 1 + -(1 / 6) by norm_num, rpow_add hd, rpow_one]
    linarith [mul_le_mul_of_nonneg_left h hd.le]

theorem log_integrable {p : V} (hp : p ∈ domain) :
    Integrable (fun x ↦ logDensity x p) (law p) := by
  simpa only [logDensity, ite_eq_left hp, NIGDistinctEscape.nigLog] using d_log_integrable hp

private noncomputable def reference (a : ℝ) : V := WithLp.toLp 2 ![a, 1, 0]

private theorem reference_lower {a : ℝ} (ha : 0 < a) (x : ℝ) :
    (√(a / (2 * π)) / 2 * exp (-a)) * (1 + |x|) ^ (-(3 / 2) : ℝ) *
      exp (-2 * a * neg x) ≤ observationDensity (point (reference a) 0) x := by
  have hQ := qpos one_pos x
  have hx := (q_bounds one_pos x).2
  have hpre : √(a / (2 * π)) / 2 * (1 + |x|) ^ (-(3 / 2) : ℝ) ≤
      prefactor a 1 (q 1 x) := by
    refine le_trans ?_ (prefactor_bounds ha one_pos hQ).1
    have hle : √(a / (2 * π)) * (1 + |x|) ^ (-(3 / 2) : ℝ) ≤
        √(a * 1 ^ 2 / (2 * π * q 1 x ^ 3)) := by
      rw [rpow_neg (by positivity), ← div_eq_mul_inv]
      have he : (1 + |x|) ^ (3 / 2 : ℝ) = √((1 + |x|) ^ 3) := by
        rw [sqrt_eq_rpow, ← rpow_natCast_mul (by positivity)]
        norm_num
      rw [he, ← sqrt_div (by positivity), one_pow, mul_one]
      apply sqrt_le_sqrt
      field_simp
      exact pow_le_pow_left₀ hQ.le hx 3
    linarith [show 0 < 1 / (π * q 1 x ^ 2) by positivity]
  have hex : exp (-a) * exp (-2 * a * neg x) ≤ exp (-exponent a a 1 x) := by
    have h : q 1 x - x ≤ 1 + 2 * neg x := by
      rcases le_total 0 x with h | h
      · rw [abs_of_nonneg h] at hx
        linarith [show 0 ≤ neg x from le_max_right _ _]
      · rw [abs_of_nonpos h] at hx
        linarith [show -x ≤ neg x from le_max_left _ _]
    simp only [← exp_add, exp_le_exp, exponent, sub_self, sqrt_zero, mul_zero, sub_zero]
    linarith [mul_le_mul_of_nonneg_left h ha.le]
  change _ ≤ density (a + 0) a 1 (x - 0)
  rw [add_zero, sub_zero, density]
  exact le_trans (le_of_eq (by ring)) (mul_le_mul hpre hex (by positivity)
    ((by positivity : 0 ≤ √(a / (2 * π)) / 2 * (1 + |x|) ^ (-(3 / 2) : ℝ)).trans hpre))

private theorem continuous_height : ContinuousOn height domain := by
  have hc (i : Fin 3) : Continuous (fun p : V ↦ p i) :=
    (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).continuous
  have hh : ContinuousOn (fun p : V ↦ (1 + |p 2|) / p 1) domain :=
    (continuous_const.add (hc 2).abs).continuousOn.div (hc 1).continuousOn
      (fun _ hp ↦ hp.2.ne')
  unfold height
  fun_prop

/-- A single side law with lighter tilt dominates all densities on a compact set. -/
theorem ratio_bound {S : Set V} (hS : IsCompact S) (hn : S.Nonempty)
    (hSD : S ⊆ domain) :
    ∃ r ∈ domain, ∃ C > 0, ∀ x p, p ∈ S → LocalDensity.ratio logDensity r p x ≤ C := by
  have hc : Continuous (fun p : V ↦ p 0) :=
    (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) 0).continuous
  obtain ⟨v, hv, hmin⟩ := hS.exists_isMinOn hn hc.continuousOn
  obtain ⟨C, hC⟩ := hS.bddAbove_image (continuous_height.mono hSD)
  have hC' : 0 < C := (height_pos (hSD hv)).trans_le (hC (mem_image_of_mem _ hv))
  have ha : 0 < v 0 := (hSD hv).1
  let r := reference (v 0)
  let A := √(v 0 / (2 * π)) / 2 * exp (-v 0)
  have hA : 0 < A := by unfold A; positivity
  have hr : r ∈ domain := ⟨ha, one_pos⟩
  refine ⟨r, hr, C / A, by positivity, fun x p hp ↦ ?_⟩
  have hn : 0 ≤ neg x := le_max_right _ _
  have ht : v 0 ≤ p 0 := hmin hp
  have he : exp (-2 * p 0 * neg x) ≤ exp (-2 * v 0 * neg x) :=
    exp_le_exp.mpr (mul_le_mul_of_nonneg_right
      (mul_le_mul_of_nonpos_left ht (by norm_num)) hn)
  unfold LocalDensity.ratio
  rw [logDensity, ite_eq_left (hSD hp), logDensity, ite_eq_left hr,
    NIGDistinctEscape.nigLog, NIGDistinctEscape.nigLog, exp_sub,
    exp_log (density_pos (hSD hp) x), exp_log (density_pos hr x)]
  apply (div_le_iff₀ (density_pos hr x)).mpr
  calc
    _ ≤ C * (1 + |x|) ^ (-(3 / 2) : ℝ) * exp (-2 * v 0 * neg x) := by
      refine (density_upper (hSD hp) x).trans ?_
      exact mul_le_mul (mul_le_mul_of_nonneg_right (hC (mem_image_of_mem _ hp))
        (by positivity)) he (exp_nonneg _) (by positivity)
    _ = C / A * (A * (1 + |x|) ^ (-(3 / 2) : ℝ) * exp (-2 * v 0 * neg x)) := by
      field_simp
    _ ≤ _ := mul_le_mul_of_nonneg_left (reference_lower ha x) (by positivity)

end Asymptotics.NIGSide
