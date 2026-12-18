module

public import Asymptotics.Endpoint.GEVStationary
import Asymptotics.Inference.Variance

public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Edge.General
public import Asymptotics.Confine.Basic
import Asymptotics.Monotone.Crossings
import Asymptotics.Local.Uniform
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Threshold.JumpJoint
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.MeasureTheory.Measure.Real
import Mathlib.MeasureTheory.Integral.Gamma
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
public import Asymptotics.LogLocScale.Weibull
import all Asymptotics.LogLocScale.Weibull
import all Asymptotics.LocScale.Gumbel
import Mathlib.MeasureTheory.SpecificCodomains.WithLp
import Mathlib.MeasureTheory.Function.SpecialFunctions.Inner
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.Convex.Deriv
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import all UnivariateML.Family.JoinsGEV
import all UnivariateML.Family.EVGEV

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix

namespace Asymptotics.Endpoint.GEV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The sample minimum is tight at the same normalization as the endpoint oracle. -/
theorem minimum_scaled_tight {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (s : IIDSample P (distanceLaw a α)) :
    BoundedInProbability P (fun n ω ↦ Edge.scale (coefficient a α) α n*Threshold.sampleMin s n ω) := by
  let := distanceLaw_probability (α:=α) ha
  have hc : 0 < coefficient a α := Real.rpow_pos_of_pos (inv_pos.mpr ha) _
  let := Threshold.weibullExtremeLaw_probability (α:=α) hc
  have hα : 0 < α := by linarith
  have h : Tendsto (fun t : ℝ ↦ cdf (distanceLaw a α) (0+t)/t^α) (𝓝[>] 0) (𝓝 (coefficient a α)) := by
    simpa only [zero_add,cdf_eq_real] using (edgeLaw ha hα).tail
  have hh := Threshold.lower_endpoint_power_limit s hc hα h
  have ht := boundedInProbability_of_limit hh
  intro η hη
  obtain ⟨R,hR,hRt⟩ := ht η hη
  refine ⟨R/a,div_nonneg hR ha.le,?_⟩
  filter_upwards [hRt] with n hn
  refine (measure_mono ?_).trans_lt hn
  intro ω hw
  change R/a < ‖Edge.scale (coefficient a α) α n*Threshold.sampleMin s n ω‖ at hw
  rw [scale_eq ha hα,div_mul_eq_mul_div,Real.norm_eq_abs,abs_div,abs_of_pos ha] at hw
  have hx := (div_lt_div_iff_of_pos_right ha).mp hw
  simpa only [mem_setOf_eq,zero_add,sub_zero,Real.norm_eq_abs] using hx

/-- Square-root rate is negligible relative to the fractional edge rate. -/
theorem sqrt_div_edge_scale {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2) :
    Tendsto (fun n : ℕ ↦ Real.sqrt (n:ℝ)/Edge.scale (coefficient a α) α n) atTop (𝓝 0) := by
  have hh := Real.continuous_sqrt.continuousAt.tendsto.comp (fractional_rate_ratio ha h1 h2)
  rw [Real.sqrt_zero] at hh
  refine hh.congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hr : 0 < Edge.scale (coefficient a α) α n := by
    rw [scale_eq ha (by linarith : 0 < α)]
    exact div_pos (Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn) _) ha
  simp only [Function.comp_apply,Real.sqrt_div (Nat.cast_nonneg n),Real.sqrt_sq_eq_abs,abs_of_pos hr]

theorem logChart_truth {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) :
    logChart (unchart (0,a,α)) = (0,Real.log a,α) := by
  unfold logChart
  rw [chart_roundtrip (by linarith : α ≠ 0)]

theorem logChart_continuousAt_truth {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) :
    ContinuousAt logChart (unchart (0,a,α)) := by
  let t := unchart (0,a,α)
  have hξ : t.2.2 ≠ 0 := div_ne_zero (by norm_num) (by linarith)
  have h1' : ContinuousAt (fun p : Param ↦ p.1-p.2.1/p.2.2) t :=
    continuous_fst.continuousAt.sub (continuous_snd.fst.continuousAt.div continuous_snd.snd.continuousAt hξ)
  have h2' : ContinuousAt (fun p : Param ↦ -p.2.1/p.2.2) t :=
    continuous_snd.fst.continuousAt.neg.div continuous_snd.snd.continuousAt hξ
  have h3' : ContinuousAt (fun p : Param ↦ -1/p.2.2) t :=
    continuousAt_const.div continuous_snd.snd.continuousAt hξ
  have hscale : -t.2.1/t.2.2 = a := congrArg (fun p : Param ↦ p.2.1) (chart_roundtrip (q:=(0,a,α)) (by linarith : α ≠ 0))
  have hh : ContinuousAt (fun p : Param ↦ Real.log (-p.2.1/p.2.2)) t :=
    h2'.log (by rw [hscale]; exact ha.ne')
  exact h1'.prodMk (hh.prodMk h3')

theorem logChart_consistency {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (m : EstimatorSequence Ω Param) (hm : GlobalFits s m) :
    TendstoInMeasure P (fun n ω ↦ logChart (m.estimate n ω)) atTop (fun _ ↦ (0,Real.log a,α)) := by
  have hh := consistent_map (consistency ha h1 h2 s m hm) (logChart_continuousAt_truth ha h1)
  rwa [logChart_truth ha h1] at hh

theorem log_lipschitz_near {a v : ℝ} (ha : 0 < a) (hv : |v-a| ≤ a/2) :
    |Real.log v-Real.log a| ≤ (2/a)*|v-a| := by
  have hv' : 0 < v := by linarith [(abs_le.mp hv).1]
  by_cases h : a ≤ v
  · rw [abs_of_nonneg (sub_nonneg.mpr (Real.log_le_log ha h)),abs_of_nonneg (sub_nonneg.mpr h)]
    have hh := Real.log_le_sub_one_of_pos (div_pos hv' ha)
    rw [Real.log_div hv'.ne' ha.ne'] at hh
    have hh' : v/a-1 ≤ (2/a)*(v-a) := by
      apply (le_of_sub_nonneg)
      field_simp [ha.ne']
      linarith
    exact hh.trans hh'
  · have hvle : v ≤ a := le_of_not_ge h
    rw [abs_of_nonpos (sub_nonpos.mpr (Real.log_le_log hv' hvle)),abs_of_nonpos (sub_nonpos.mpr hvle)]
    have hh := Real.log_le_sub_one_of_pos (div_pos ha hv')
    rw [Real.log_div ha.ne' hv'.ne'] at hh
    have hh' : a/v-1 ≤ (2/a)*(-(v-a)) := by
      have hcoef : 1/v ≤ 2/a := (div_le_div_iff₀ hv' ha).mpr (by linarith [(abs_le.mp hv).1])
      have hmul := mul_le_mul_of_nonneg_right hcoef (sub_nonneg.mpr hvle)
      calc
        a/v-1 = (1/v)*(a-v) := by field_simp [hv'.ne']
        _ ≤ _ := by simpa [neg_sub] using hmul
    linarith only [hh,hh']

theorem logChart_coord_bound {q : Param} {a α δ : ℝ} (hq : dist q (0,Real.log a,α) < δ) :
    |q.1| < δ ∧ |q.2.1-Real.log a| < δ ∧ |q.2.2-α| < δ := by
  rw [Prod.dist_eq,Prod.dist_eq] at hq
  have he := (le_max_left _ _).trans_lt hq
  have hw := (le_max_left _ _).trans_lt ((le_max_right _ _).trans_lt hq)
  have hb := (le_max_right _ _).trans_lt ((le_max_right _ _).trans_lt hq)
  change dist q.1 0 < δ at he
  change dist q.2.1 (Real.log a) < δ at hw
  change dist q.2.2 α < δ at hb
  rw [Real.dist_eq,sub_zero] at he
  rw [Real.dist_eq] at hw hb
  exact ⟨he,hw,hb⟩

theorem logChart_dist_of_coords {q : Param} {a α δ : ℝ}
    (he : |q.1| < δ) (hw : |q.2.1-Real.log a| < δ) (hb : |q.2.2-α| < δ) :
    dist q (0,Real.log a,α) < δ := by
  rw [Prod.dist_eq,Prod.dist_eq]
  change max (dist q.1 0) (max (dist q.2.1 (Real.log a)) (dist q.2.2 α)) < δ
  simpa only [Real.dist_eq,sub_zero,max_lt_iff] using ⟨he,hw,hb⟩

/-- Oracle tightness bounds each physical coordinate separately. -/
theorem oracleError_coord_bounds {a α : ℝ} (ha : 0 < a) (h1 : 1 < α)
    (b : EstimatorSequence Ω ℝ) (v : EstimatorSequence Ω (ℝ × ℝ)) (n : ℕ) (ω : Ω) :
    let r := Edge.scale (coefficient a α) α n
    let N := Real.sqrt (n:ℝ)
    r*|b.estimate n ω| ≤ ‖oracleError (a:=a) (α:=α) b v n ω‖ ∧
    N*|(v.estimate n ω).1-a| ≤ ‖oracleError (a:=a) (α:=α) b v n ω‖ ∧
    N*|(v.estimate n ω).2-α| ≤ ‖oracleError (a:=a) (α:=α) b v n ω‖ := by
  let E := oracleError (a:=a) (α:=α) b v n ω
  have hr : 0 ≤ Edge.scale (coefficient a α) α n := by
    rw [scale_eq ha (by linarith : 0 < α)]
    exact div_nonneg (Real.rpow_nonneg (Nat.cast_nonneg _) _) ha.le
  have h1' : ‖E.1‖ ≤ ‖E‖ := by rw [Prod.norm_def]; exact le_max_left _ _
  have h2' : ‖E.2‖ ≤ ‖E‖ := by rw [Prod.norm_def]; exact le_max_right _ _
  have h10 := (PiLp.norm_apply_le E.2 (0:Fin 2)).trans h2'
  have h11 := (PiLp.norm_apply_le E.2 (1:Fin 2)).trans h2'
  refine ⟨?_,?_,?_⟩
  · simpa [E,oracleError,Real.norm_eq_abs,abs_mul,abs_of_nonneg hr] using h1'
  · simpa [E,oracleError,nuisance,Real.norm_eq_abs,abs_mul,abs_of_nonneg (Real.sqrt_nonneg _)] using h10
  · simpa [E,oracleError,nuisance,Real.norm_eq_abs,abs_mul,abs_of_nonneg (Real.sqrt_nonneg _)] using h11


end Asymptotics.Endpoint.GEV

end
