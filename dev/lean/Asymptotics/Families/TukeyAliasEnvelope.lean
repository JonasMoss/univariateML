module

public import Asymptotics.Families.TukeyAliasScore
public import Asymptotics.Families.TukeyFractionalResidual
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Families.TukeyUniformShapeScore
import all UnivariateML.Family.AE10TukeyLambda
import all UnivariateML.Family.AE4TukeyLambda
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
import Mathlib.Analysis.SpecialFunctions.Trigonometric.Series
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A quadratic envelope at the uniform Tukey boundary

## Deviations

Only the fixed-support log density is varied. The observation is 2u
on the standardized support (0,2). The analytic continuation in shape
is used for differentiation only, and the bounds apply on [1 / 2,1].
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

open UnivariateML.AE10TukeyLambda
open UnivariateML.AE4TukeyLambda (quantileExtended)
variable {u s t : ℝ}

def rank (u s : ℝ) := interiorCDF (s, (2*u-1)/s)

def gain (u s : ℝ) :=
  -log (s * (rank u s ^ (s-1) + (1-rank u s) ^ (s-1))) + log 2

def weight (u : ℝ) := 1 - log u - log (1-u)

theorem weight_one (hu : u ∈ Ioo (0 : ℝ) 1) : 1 ≤ weight u := by
  unfold weight
  linarith [log_nonpos hu.1.le hu.2.le,
    log_nonpos (sub_nonneg.mpr hu.2.le) (sub_le_self 1 hu.1.le)]

private theorem rank_spec (hu : u ∈ Ioo (0 : ℝ) 1) (hs : 0 < s) :
    rank u s ∈ Ioo (0 : ℝ) 1 ∧ quantileExtended s (rank u s) = (2*u-1)/s ∧
    physical (subuniformParam s) (rank u s) = 2*u := by
  obtain ⟨ht, he⟩ := subuniform_quantile_inverse hs
    (show 2*u ∈ Ioo (0 : ℝ) 2 from ⟨by linarith [hu.1], by linarith [hu.2]⟩)
  let v := clampedCDF hs ((2*u-1)/s)
  have hh : quantileExtended s v = (2*u-1)/s := by
    change 1 + s * quantileExtended s v = 2*u at he
    exact (eq_div_iff hs.ne').mpr (by linarith)
  rw [rank, interiorCDF_eq ht hh]
  exact ⟨ht, hh, he⟩

theorem gain_zero (u : ℝ) : gain u 1 = 0 := by norm_num [gain]

theorem gain_deriv (hu : u ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt (gain u) (-score u) 1 := by
  rw [score, neg_neg]
  exact (fixed_endpoint_score hu).add_const (log 2)

private theorem split_gain (hs : 0 < s) (ht : rank u s ∈ Ioo (0 : ℝ) 1) :
    gain u s = -log s + -log (rank u s ^ (s-1) + (1-rank u s) ^ (s-1)) + log 2 := by
  have := ht.1
  have := sub_pos.mpr ht.2
  rw [gain, log_mul hs.ne' (by positivity), neg_add]

theorem gain_analytic (hu : u ∈ Ioo (0 : ℝ) 1) (hs : 0 < s) :
    AnalyticAt ℝ (gain u) s := by
  have h := rank_spec hu hs
  have ha := standard_logWeight_analytic (l := s) h.1
  rw [h.2.1] at ha
  have hc : AnalyticAt ℝ (fun t ↦ (t, (2*u-1)/t)) s :=
    analyticAt_id.prod (analyticAt_const.div analyticAt_id hs.ne')
  apply (((analyticAt_log hs).neg.add (ha.comp (x := s) hc)).add
    (analyticAt_const (v := log 2))).congr
  filter_upwards [Ioi_mem_nhds hs] with t ht using (split_gain ht (rank_spec hu ht).1).symm

theorem gain_density (hu : u ∈ Ioo (0 : ℝ) 1) (hs : 0 < s) (h1 : s < 1) :
    gain u s = log (density (2*u) (subuniformParam s)) + log 2 := by
  obtain ⟨ht, hq, _⟩ := rank_spec hu hs
  have h := boundedCap_density_graph_exp h1 (subuniformParam_cap hs h1) ht hq
  rw [split_gain hs ht, h, log_exp]
  exact congrArg (· + log 2) (sub_eq_add_neg _ _).symm

private theorem log_shape (hs : 1 / 2 ≤ s) :
    1-s ≤ -log s ∧ -log s ≤ 1-s + 2*(1-s)^2 := by
  have h : 0 < s := by linarith
  have hi := log_le_sub_one_of_pos (inv_pos.mpr h)
  rw [log_inv] at hi
  refine ⟨by linarith [log_le_sub_one_of_pos h], hi.trans ?_⟩
  rw [sub_le_iff_le_add, inv_eq_one_div, div_le_iff₀ h]
  nlinarith only [mul_nonneg (sq_nonneg (1-s)) (sub_nonneg.mpr hs)]

private theorem log_rank (hu : u ∈ Ioo (0 : ℝ) 1) (hs : 1 / 2 ≤ s) (h1 : s ≤ 1)
    (ht : t ∈ Ioo (0 : ℝ) 1) (he : t ^ s + 1 - (1 - t) ^ s = 2 * u) :
    log t ≤ 0 ∧ 2*log u ≤ log t ∧
    |log t - log u| ≤ 2*(1-s)*(1-log u) := by
  have hp : 0 < s := by linarith
  have hl := rpow_one_add_le_one_add_mul_self
    (s := -t) (by linarith [ht.2]) hp.le h1
  rw [← sub_eq_add_neg] at hl
  have ht' : t ≤ t^s := by simpa using rpow_le_rpow_of_exponent_ge ht.1 ht.2.le h1
  have hv : 1-t ≤ (1-t)^s := by
    simpa using rpow_le_rpow_of_exponent_ge (sub_pos.mpr ht.2) (sub_le_self 1 ht.1.le) h1
  have lo := log_le_log (mul_pos hp ht.1)
    (show s*t ≤ u by nlinarith [mul_le_of_le_one_left ht.1.le h1])
  have hi := log_le_log hu.1 (show u ≤ t^s by linarith)
  rw [log_mul hp.ne' ht.1.ne'] at lo
  rw [log_rpow ht.1] at hi
  have hln := log_nonpos hu.1.le hu.2.le
  have hlt := log_nonpos ht.1.le ht.2.le
  have h2 : 2 * log u ≤ log t := by nlinarith
  refine ⟨hlt, h2, abs_le.mpr ⟨?_, ?_⟩⟩
  · nlinarith [mul_nonneg (sub_nonneg.mpr h1) (sub_nonneg.mpr h2)]
  · nlinarith [(log_shape hs).2, mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr h1) hln]

private theorem log_pair {a b : ℝ} (ha : 0 ≤ a) (hb : 0 ≤ b) :
    let m := log (exp a + exp b) - log 2
    (a+b)/2 ≤ m ∧ m ≤ a+b ∧ m ≤ (a+b)/2 + (a+b)^2 := by
  intro m
  have hmid : m = (a+b)/2 + log (cosh ((a-b)/2)) := by
    rw [← Real.exp_injective.eq_iff, exp_add, exp_log (cosh_pos _), Real.cosh_eq]
    unfold m
    rw [exp_sub, exp_log (by positivity), exp_log (by norm_num),
      ← mul_div_assoc, mul_add, ← exp_add, ← exp_add]
    ring_nf
  have hhi := log_le_log (cosh_pos _) (cosh_le_exp_half_sq ((a-b)/2))
  rw [log_exp] at hhi
  refine ⟨by rw [hmid]; exact le_add_of_nonneg_right (Real.log_nonneg (one_le_cosh _)), ?_, ?_⟩
  · unfold m
    rw [sub_le_iff_le_add, ← Real.exp_le_exp, exp_log (by positivity), exp_add,
      exp_log (by norm_num)]
    linarith [Real.exp_le_exp.mpr (le_add_of_nonneg_right hb : a ≤ a+b),
      Real.exp_le_exp.mpr (le_add_of_nonneg_left ha : b ≤ a+b)]
  · rw [hmid]
    nlinarith [mul_nonneg ha hb, sq_nonneg (a+b)]

/-- Uniform control through shape one by a square-integrable log envelope.
No restriction links distance from the edge to the shape perturbation. -/
theorem gain_bounds (hu : u ∈ Ioo (0 : ℝ) 1) (hs : s ∈ Icc (1 / 2 : ℝ) 1) :
    |gain u s| ≤ 2 * (1-s) * weight u ∧
    |gain u s - (1-s) * score u| ≤ (1-s)^2 * (8 * weight u ^ 2) := by
  have hp : 0 < s := by linarith [hs.1]
  obtain ⟨ht, _, he⟩ := rank_spec hu hp
  rw [subuniform_physical_formula hp] at he
  let t := rank u s
  have hv : 1-u ∈ Ioo (0 : ℝ) 1 := ⟨sub_pos.mpr hu.2, sub_lt_self _ hu.1⟩
  have ht' : 1-t ∈ Ioo (0 : ℝ) 1 := ⟨sub_pos.mpr ht.2, sub_lt_self _ ht.1⟩
  obtain ⟨hl, hL, hd⟩ := log_rank hu hs.1 hs.2 ht he
  obtain ⟨hr, hR, hd'⟩ := log_rank hv hs.1 hs.2 ht' (by
    rw [sub_sub_cancel]; unfold t; linarith)
  let a := log t * (s-1)
  let b := log (1-t) * (s-1)
  let m := log (exp a + exp b) - log 2
  have ha : 0 ≤ a := mul_nonneg_of_nonpos_of_nonpos hl (sub_nonpos.mpr hs.2)
  have hb : 0 ≤ b := mul_nonneg_of_nonpos_of_nonpos hr (sub_nonpos.mpr hs.2)
  obtain ⟨hm, hm', hq⟩ := log_pair ha hb
  have hg : gain u s = -log s - m := by
    rw [split_gain hp ht, Real.rpow_def_of_pos ht.1, Real.rpow_def_of_pos ht'.1]
    unfold m a b t
    ring
  have hw := weight_one hu
  have h0 := sub_nonneg.mpr hs.2
  have hc : a+b ≤ 2*(1-s)*weight u := by
    unfold a b t weight
    unfold t at hR
    linarith only [mul_le_mul_of_nonneg_left hL h0, mul_le_mul_of_nonneg_left hR h0, h0]
  have hs' := log_shape hs.1
  rw [hg]
  constructor
  · apply abs_le.mpr
    constructor
    · linarith only [hs'.1, hm', hc, h0]
    · nlinarith only [hs'.2, hs.1, h0, ha, hb, hm, mul_le_mul_of_nonneg_left hw h0,
        mul_nonneg h0 (sub_nonneg.mpr hs.1)]
  have hdif : |(a+b)/2 + (1-s)*(score u - 1)| ≤ 2*(1-s)^2 * weight u := by
    have hh := abs_le.mp hd
    have hh' := abs_le.mp hd'
    unfold a b score shapeScore weight
    unfold weight at hw
    unfold t at hh'
    apply abs_le.mpr
    constructor <;> linarith only [mul_le_mul_of_nonneg_left hh.1 h0,
      mul_le_mul_of_nonneg_left hh.2 h0, mul_le_mul_of_nonneg_left hh'.1 h0,
      mul_le_mul_of_nonneg_left hh'.2 h0, mul_le_mul_of_nonneg_left hw (sq_nonneg (1-s))]
  have hsq := pow_le_pow_left₀ (add_nonneg ha hb) hc 2
  have hw' : weight u ≤ weight u ^ 2 := by nlinarith
  have h0' := mul_le_mul_of_nonneg_left hw (sq_nonneg (1-s))
  have h1' := mul_le_mul_of_nonneg_left hw' (sq_nonneg (1-s))
  apply abs_le.mpr
  constructor
  · linarith only [hs'.1, hq, hsq, h0', h1', (abs_le.mp hdif).2, sq_nonneg (1-s)]
  · linarith only [hs'.2, hm, h0', h1', (abs_le.mp hdif).1, sq_nonneg (1-s)]

theorem gain_eq (hu : u ∈ Ioo (0 : ℝ) 1) (hs : s ∈ Icc (1 / 2 : ℝ) 1) :
    gain u s = log (density (2*u) (subuniformParam s)) + log 2 := by
  rcases hs.2.eq_or_lt with h | h
  · subst s
    have hx : |2*u-1| ≤ 1 := abs_le.mpr ⟨by linarith [hu.1], by linarith [hu.2]⟩
    have hd : density (2*u) (subuniformParam 1) = 1 / (2*1) :=
      (ite_eq_left (show subuniformParam 1 2 = 1 from rfl)).trans (ite_eq_left hx)
    rw [gain_zero, hd, mul_one, one_div, log_inv, neg_add_cancel]
  exact gain_density hu (by linarith [hs.1]) h

theorem weight_integrable : Integrable (fun u ↦ weight u ^ 2) (uniformLaw 0 1) := by
  let := uniformLaw_probability zero_lt_one
  have he : weight = fun u ↦ 3 - 2 * score u := by
    funext u
    unfold weight score shapeScore
    ring
  rw [he]
  have hm : MemLp (fun u ↦ 3 - 2 * score u) 2 (uniformLaw 0 1) :=
    (memLp_const 3).sub (moments.1.const_mul 2)
  exact hm.integrable_sq

end Asymptotics.TukeyLambdaRegular.Alias
end
end
