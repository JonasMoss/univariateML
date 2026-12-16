module

public import Asymptotics.Families.GEVUnitSmooth
public import Asymptotics.Families.GEVLocationContact
import all Asymptotics.Families.GEVHeldChord
import all Asymptotics.Endpoint.GEVScore
import all Asymptotics.LocScale.Gumbel

set_option linter.style.header false

/-!
# Quadratic exponent expansion with GEV location held

At the true endpoint the distance scale is fixed, so varying the exponent
has nuisance direction (0,1). Its curvature agrees pointwise with the
Gumbel source curvature. The uniform law and Taylor bound are shared with
the held-scale problem.

## Deviations

This expansion applies at endpoint displacement zero. It controls a
one-sided neighborhood of exponent one.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GEV.UnitLocation

open Face UnitProfile RealInnerProductSpace Matrix

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {n : ℕ} {a b d : ℝ}

noncomputable def info (a : ℝ) := heldChordInformation a 1 0

theorem info_pos (ha : 0 < a) : 0 < info a := heldChordInformation_pos_one_le ha le_rfl _

noncomputable def step (s : IIDSample P (distanceLaw a 1)) (n : ℕ) (w : Ω) :=
  normalizedScore s (nuisanceScore a 1) n w 1 / info a

noncomputable def slope (a d b : ℝ) : ℝ :=
  1/b + (1 - (d/a)^b) * log (d/a)

noncomputable def curvature (a d b : ℝ) : ℝ :=
  1/b^2 + (d/a)^b * (log (d/a))^2

theorem derivatives (ha : 0 < a) (hd : 0 < d) (hb : 0 < b) :
    HasDerivAt (term a d 0) (slope a d b) b ∧
    HasDerivAt (slope a d) (-curvature a d b) b := by
  have hi := hasDerivAt_id' b
  have hp := hi.const_rpow (div_pos hd ha)
  constructor
  · rw [show term a d 0 = fun x ↦ log x - x * log a + (x-1) * log d - (d/a)^x by
      funext x; simp [term, ratio]]
    convert ((((hi.log hb.ne').sub (hi.mul_const (log a))).add
      ((hi.sub_const 1).mul_const (log d))).sub hp) using 1
    unfold slope
    rw [log_div hd.ne' ha.ne']
    ring
  have hr := (hasDerivAt_const b (1 : ℝ)).fun_div hi hb.ne'
  convert (hr.add ((hp.const_sub 1).mul_const (log (d/a)))) using 1
  · rfl
  unfold curvature
  ring

theorem slope_one (a d : ℝ) : slope a d 1 = nuisanceScore a 1 d 1 := by
  simp [slope, nuisanceScore]

theorem curvature_integral (ha : 0 < a) :
    (∫ d, curvature a d 1 ∂distanceLaw a 1) = heldChordInformation a 1 0 := by
  let t : Nuisance := !₂[0,1]
  let v : Nuisance := !₂[1,-log a]
  let p := latentTruth a 1
  let ν := LocScale.law Gumbel.loss p
  let H := LocScale.sourceCurvature Gumbel.loss (LocScale.toSource p) v
  have hp := latentTruth_mem_one_le ha le_rfl
  let := Gumbel.isProbabilityMeasure_law hp
  let := distanceLaw_probability (α := 1) ha
  have hg := LocScale.scoreMoments_and_curvature Gumbel.contDiff_loss hp
    Gumbel.integrable_score_weight (fun z ↦ by rw [Gumbel.second_deriv]; positivity)
    (by rw [Gumbel.second_deriv]; positivity)
  have hn := nuisance_score_moments_one_le ha le_rfl
  have hs : (∫ x, H x ∂ν) = heldChordInformation a 1 0 := by
    have he := hn.variance t
    have hm : Measurable (fun d ↦ ⟪nuisanceScore a 1 d, t⟫) :=
      hn.measurable_score.inner measurable_const
    rw [← latent_map_eq_one_le ha le_rfl, variance_map hm.aemeasurable
      (show Measurable (fun x : ℝ ↦ exp (-x)) by fun_prop).aemeasurable] at he
    have ht : (!₂[t 1,-(1:ℝ)/a*t 0-log a*t 1] : Nuisance) = v := by
      ext i
      fin_cases i <;> simp [t, v, neg_div]
    simp only [Function.comp_def, nuisance_projection_one_le ha le_rfl, ht] at he
    rw [show (∫ x, H x ∂ν) = _ from hg.2 v, ← hg.1.variance v, he,
      real_inner_comm, Matrix.inner_toEuclideanCLM]
    rfl
  have hf (x : ℝ) : curvature a (exp (-x)) 1 = H x := by
    unfold H p LocScale.sourceCurvature
    rw [latentTruth_eq_one_le ha le_rfl, Gumbel.second_deriv]
    simp only [curvature, ne_eq, one_ne_zero, not_false_eq_true, div_self, one_pow,
      rpow_one, log_div (exp_pos _).ne' ha.ne', log_exp, Fin.isValue, cons_val_zero,
      LocScale.toSource, inv_one, cons_val_one, cons_val_fin_one, div_one, one_mul,
      sub_neg_eq_add, neg_add_rev, v]
    rw [show -log a + -x = -x - log a by ring, exp_sub, exp_log ha]
    ring
  rw [← latent_map_eq_one_le ha le_rfl, integral_map (by fun_prop)
    (show Measurable (fun x ↦ curvature a x 1) by unfold curvature; fun_prop).aestronglyMeasurable]
  simp only [hf]
  exact hs

theorem curvature_bound (ha : 0 < a) (hd : 0 < d) (hb : 1 ≤ b) (hb' : b ≤ 2) :
    |curvature a d b| ≤ 8 + 2 * (d/a)^4 := by
  let x := d/a
  have hx : 0 < x := div_pos hd ha
  have hb0 : 0 < b := one_pos.trans_le hb
  have h2 : 1/b^2 ≤ 1 := (div_le_iff₀ (by positivity : 0 < b^2)).mpr (by nlinarith)
  change |1/b^2 + x^b * (log x)^2| ≤ 8 + 2 * x^4
  rw [abs_of_nonneg (by positivity)]
  rcases le_total x 1 with h | h
  · have he := log_le_sub_one_of_pos (inv_pos.mpr (sqrt_pos.mpr hx))
    rw [log_inv, log_sqrt hx.le] at he
    have hlog : |log x| ≤ 2 * (sqrt x)⁻¹ := by
      rw [abs_of_nonpos (log_nonpos hx.le h)]
      linarith
    have hq := pow_le_pow_left₀ (abs_nonneg _) hlog 2
    rw [sq_abs, mul_pow, inv_pow, sq_sqrt hx.le] at hq
    have hp := rpow_le_rpow_of_exponent_ge hx h hb
    rw [rpow_one] at hp
    have H := mul_le_mul hp hq (sq_nonneg _) hx.le
    rw [← mul_assoc, mul_comm x, mul_assoc, mul_inv_cancel₀ hx.ne'] at H
    linarith [pow_nonneg hx.le 4]
  have hq := pow_le_pow_left₀ (log_nonneg h)
    (show log x ≤ x by linarith [log_le_sub_one_of_pos hx]) 2
  have hp := rpow_le_rpow_of_exponent_le h hb'
  rw [rpow_two] at hp
  have H := mul_le_mul hp hq (sq_nonneg _) (sq_nonneg _)
  nlinarith only [H, h2, pow_nonneg hx.le 4]

variable [IsProbabilityMeasure P]

theorem uniform_curvature (ha : 0 < a) (s : IIDSample P (distanceLaw a 1))
    {ε : ℝ} (hε : 0 < ε) :
    ∃ η > (0 : ℝ), ∀ᶠ nw in highProbability P, ∀ b : ℝ, 1 ≤ b → b < 1 + η →
      |(∑ i : Fin nw.1, curvature a (s.obs i nw.2) b) - nw.1 * info a| ≤ nw.1 * ε := by
  refine UnitScale.uniform_curvature_of ha s (H := curvature a) ?_
    (fun b ↦ by unfold curvature; fun_prop) (curvature_bound ha) (curvature_integral ha) hε
  intro d hd
  apply continuous_iff_continuousAt.mpr
  intro b
  have hb : 0 < (b : ℝ) := one_pos.trans_le b.prop.1
  have hx := div_pos hd ha
  unfold curvature
  fun_prop (disch := positivity)

omit [IsProbabilityMeasure P] in
theorem score_sum (ha : 0 < a) (s : IIDSample P (distanceLaw a 1)) (hn : 0 < n) (w : Ω) :
    ∑ i : Fin n, slope a (s.obs i w) 1 = sqrt n * (info a * step s n w) := by
  have hJ := info_pos ha
  unfold step
  rw [mul_div_cancel₀ _ hJ.ne']
  simp only [normalizedScore, PiLp.smul_apply, smul_eq_mul, WithLp.ofLp_sum, Finset.sum_apply,
    ← Fin.sum_univ_eq_sum_range, slope_one]
  have hN : 0 < sqrt (n : ℝ) := by positivity
  field_simp

omit [IsProbabilityMeasure P] in
theorem fixed_expansion (ha : 0 < a) (s : IIDSample P (distanceLaw a 1)) (hn : 0 < n)
    (w : Ω) (hd : ∀ i : Fin n, 0 < s.obs i w) (hb : 1 ≤ b) {ε : ℝ} (hε : 0 < ε)
    (hc : ∀ x ∈ Icc 1 b,
      |(∑ i : Fin n, curvature a (s.obs i w) x) - n * info a| ≤ n * ε) :
    let D := fun i : Fin n ↦ s.obs i w
    let t := sqrt n * (b-1)
    |2 * ((∑ i, term a (D i) 0 b) - ∑ i, term a (D i) 0 1) -
      info a * (2 * step s n w * t - t^2)| ≤ 2 * ε * t^2 :=
  UnitScale.fixed_expansion_of (fun i : Fin n ↦ s.obs i w) (f := fun d ↦ term a d 0)
    (g := slope a) (k := curvature a) hb hε (fun i _ hx ↦ derivatives ha (hd i) hx)
    (score_sum ha s hn w) hc

end Asymptotics.Endpoint.GEV.UnitLocation

end
