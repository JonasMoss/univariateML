module

public import Asymptotics.Families.SgedScalarLaw

set_option linter.style.header false

/-! # Positive probability of a soft SGED edge

At temperature exp(2 − γ), the limiting profile strictly improves on
zero as soon as the scaled tail sum is small. Holding the first arrival
and all spacings after the second fixed, increasing the second spacing
drives this sum to zero. The exponential law assigns positive probability
to every such upper tail.

## Deviations

The argument concerns a single edge. Combining the two decisions
requires their separate independence result.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SgedScalar
open Twopiece4GedPathLaw Twopiece4GedGlobalPoisson Twopiece4UniformSoftmin

private theorem profile_meas (t : ℝ) : Measurable fun z : Z ↦ globalProfile z t := by
  have h : Measurable fun z : Z ↦ tail (fun i ↦ z.2.1 + z.2.2 + offset z.1 i) z.2.1 t := by
    unfold tail
    refine Measurable.tsum fun i ↦ ?_
    by_cases ht : t = 0
    · simp only [ite_eq_left ht]
      exact measurable_const
    · simp only [ite_eq_right ht]
      exact ((measurable_snd.fst.sub ((measurable_snd.fst.add measurable_snd.snd).add
        ((offset_measurable i).comp measurable_fst))).div_const _).exp
  exact ((measurable_snd.fst.add_const _).add_const _).sub
    ((h.const_add _).log.const_mul _)

private theorem improves (y : ℕ → ℝ) (a : ℝ) :
    ∀ᶠ u : ℝ in atTop, globalProfile (y,a,u) 0 <
      globalProfile (y,a,u) (exp (2-eulerMascheroniConstant)) := by
  let t := exp (2-eulerMascheroniConstant)
  have ht : 0 < t := exp_pos _
  let f (u : ℝ) := tail (fun i ↦ a+u+offset y i) a t
  have he (u : ℝ) : f u = exp (-(u/t)) * ∑' i, exp (-offset y i / t) := by
    rw [← tsum_mul_left]
    unfold f tail
    apply tsum_congr
    intro i
    rw [ite_eq_right ht.ne', ← exp_add]
    congr 1
    ring
  have hf : Tendsto f atTop (𝓝 0) := by
    simp_rw [show f = _ from funext he]
    simpa only [zero_mul] using!
      (tendsto_exp_neg_atTop_nhds_zero.comp
        (tendsto_id.atTop_div_const ht)).mul_const (∑' i, exp (-offset y i / t))
  have hg := (hf.const_add 1).log (by norm_num)
  rw [add_zero, log_one] at hg
  filter_upwards [hg.eventually (gt_mem_nhds zero_lt_one)] with u hu
  change log (1 + f u) < 1 at hu
  have ht' : log t = 2 - eulerMascheroniConstant := log_exp _
  change globalProfile (y,a,u) 0 < globalProfile (y,a,u) t
  simp only [globalProfile, edgeProfile, mul_zero, zero_mul, add_zero, sub_zero, ht']
  unfold f at hu
  linarith only [mul_lt_mul_of_pos_left hu ht]

theorem soft_positive : 0 < stdExpSpace {x | choose x ≠ 0} := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  by_contra! h
  have he : ∀ᵐ x ∂stdExpSpace, choose x = 0 := ae_iff.mpr (nonpos_iff_eq_zero.mp h)
  let t := exp (2-eulerMascheroniConstant)
  have hmax : ∀ᵐ z ∂law, globalProfile z t ≤ globalProfile z 0 := by
    rw [← headTail_law, ae_map_iff headTail_measurable.aemeasurable
      (measurableSet_le (profile_meas t) (profile_meas 0))]
    filter_upwards [he,choose_spec] with x hzero hx
    rw [← hzero]
    exact hx.2.1 (exp_pos _).le
  obtain ⟨y,hy⟩ := (Measure.ae_ae_of_ae_prod hmax).exists
  obtain ⟨a,ha⟩ := (Measure.ae_ae_of_ae_prod hy).exists
  obtain ⟨N,hN⟩ := eventually_atTop.mp (improves y a)
  have hnull : expMeasure 1 (Ioi N) = 0 := by
    apply measure_mono_null _ (ae_iff.mp ha)
    intro u hu h
    exact (hN u (le_of_lt hu)).not_ge h
  rw [TauCeti.Probability.measure_Ioi_expMeasure one_pos] at hnull
  exact (ENNReal.ofReal_pos.mpr (by split <;> positivity)).ne' hnull

theorem hard_lt_one (b : Bool) : BhattRace.law {w | winner w b = 0} < 1 := by
  have he := congrArg (fun μ : Measure ℝ ↦ μ {0}) (winner_law b)
  simp only [Measure.map_apply (winner_measurable b) (measurableSet_singleton _),
    Measure.map_apply choose_measurable (measurableSet_singleton _)] at he
  have h : stdExpSpace {x | choose x = 0} < 1 := by
    have hs : 0 < stdExpSpace {x | choose x = 0}ᶜ := soft_positive
    rw [measure_compl (measurableSet_eq_fun choose_measurable measurable_const)
      (measure_ne_top _ _), measure_univ] at hs
    exact tsub_pos_iff_lt.mp hs
  exact he.trans_lt h

end Asymptotics.SgedScalar
