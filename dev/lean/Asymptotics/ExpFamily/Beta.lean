module

public import Asymptotics.ExpFamily.Basic
public import Asymptotics.Families.Beta
import all Asymptotics.Families.Beta
import Mathlib.LinearAlgebra.Matrix.Notation

set_option linter.style.header false

/-! # Beta as an exponential family -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix

namespace Asymptotics.ExpFamily.Beta

open Asymptotics.Beta

local notation "V" => EuclideanSpace ℝ (Fin 2)

private noncomputable def statistic (x : ℝ) : V := !₂[Real.log x, Real.log (1 - x)]

private theorem statistic_inner (x : ℝ) (h : V) :
    ⟪statistic x, h⟫ = directionStatistic (h 0, h 1) x := by
  simp only [PiLp.inner_apply, Fin.sum_univ_two, RCLike.inner_apply, conj_trivial]
  change h 0 * Real.log x + h 1 * (Real.log (1 - x)) = _
  unfold directionStatistic
  ring

private def support : Set ℝ := Ioo 0 1

private noncomputable def carrierLog (x : ℝ) : ℝ := -Real.log x - Real.log (1 - x)

private noncomputable def base : Measure ℝ :=
  (volume.restrict support).withDensity fun x ↦ ENNReal.ofReal (Real.exp (carrierLog x))

private theorem withDensity_eq (p : V) (hp : 0 < p 0 ∧ 0 < p 1) :
    base.withDensity
      (fun x ↦ ENNReal.ofReal (Real.exp (⟪statistic x, p⟫ - logPartition (p 0, p 1)))) =
      betaMeasure (p 0) (p 1) := by
  have hm : Measurable (fun x ↦
      ENNReal.ofReal (Real.exp (⟪statistic x, p⟫ - logPartition (p 0, p 1)))) := by
    simp_rw [statistic_inner]
    unfold directionStatistic
    fun_prop
  rw [base, ← withDensity_mul _ (by unfold carrierLog; fun_prop) hm,
    ← withDensity_indicator (show MeasurableSet support from measurableSet_Ioo), betaMeasure]
  apply withDensity_congr_ae
  filter_upwards with x
  by_cases hs : x ∈ support
  · rw [indicator_of_mem hs, Pi.mul_apply, betaPDF, betaPDFReal_eq_exp (p := (p 0, p 1)) hp hs,
      ← ENNReal.ofReal_mul (Real.exp_pos _).le, ← Real.exp_add, statistic_inner]
    unfold carrierLog directionStatistic
    congr 2
    ring
  · rw [indicator_of_notMem hs]
    have hs' : ¬ (0 < x ∧ x < 1) := hs
    simp [betaPDF, betaPDFReal, hs']

/-- The shape parameters are natural coefficients with respect to the chosen carrier. -/
noncomputable def model : Model ℝ 2 where
  base := base
  statistic := statistic
  measurable_statistic := by
    apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
    apply Measurable.of_eval
    intro i
    fin_cases i
    · change Measurable Real.log
      fun_prop
    · change Measurable (fun x : ℝ ↦ Real.log (1 - x))
      fun_prop
  domain := {p | 0 < p 0 ∧ 0 < p 1}
  isOpen_domain := (isOpen_lt continuous_const (EuclideanSpace.proj 0).continuous).inter
    (isOpen_lt continuous_const (EuclideanSpace.proj 1).continuous)
  convex_domain := by
    intro x hx y hy a b ha hb hab
    obtain ⟨hx₀, hx₁⟩ := hx
    obtain ⟨hy₀, hy₁⟩ := hy
    constructor
    all_goals
      simp only [PiLp.add_apply, PiLp.smul_apply, smul_eq_mul]
      rcases eq_or_lt_of_le ha with rfl | ha'
      · have hb' : b = 1 := by linarith
        simp_all
      · positivity
  partition p := logPartition (p 0, p 1)
  normalized p hp := by
    rw [← Measure.restrict_univ (μ := base), ← withDensity_apply _ MeasurableSet.univ,
      withDensity_eq p hp]
    exact (isProbabilityMeasureBeta hp.1 hp.2).measure_univ

theorem law_eq {p : V} (hp : 0 < p 0 ∧ 0 < p 1) :
    model.law p = betaMeasure (p 0) (p 1) := withDensity_eq p hp

theorem information_eq {p : V} (hp : 0 < p 0 ∧ 0 < p 1) :
    model.information p = information p := by
  have hp' : coords p ∈ UnivariateML.Beta.domain := hp
  apply model.information_eq_of_variance hp (information_posDef hp').isHermitian
  intro h
  rw [law_eq hp, information_form]
  change Var[fun x ↦ ⟪statistic x, h⟫; betaMeasure (p 0) (p 1)] = _
  simp_rw [statistic_inner]
  exact directional_variance_eq hp' (h 0, h 1)

theorem mle_limit_natural {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : 0 < p 0 ∧ 0 < p 1) (sample : IIDSample P (model.law p))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample model.logDensity model.domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  rw [← information_eq hp]
  apply model.mle_limit hp _ sample m hmax
  change (model.information p).PosDef
  rw [information_eq hp]
  exact information_posDef (show coords p ∈ UnivariateML.Beta.domain from hp)

private theorem logDensity_eq (x : ℝ) (p : V) :
    logDensity x p = model.logDensity x p + carrierLog x := by
  change logDensity x p = ⟪statistic x, p⟫ - logPartition (p 0, p 1) + carrierLog x
  rw [statistic_inner]
  unfold directionStatistic carrierLog logDensity pairLogDensity
  ring

/-- The generic limit with the existing log likelihood and reported information. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : 0 < p 0 ∧ 0 < p 1) (sample : IIDSample P (betaMeasure (p 0) (p 1)))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity (parameter p hp.1 hp.2).domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  revert hmax sample
  rw [← law_eq hp]
  intro sample hmax
  apply mle_limit_natural hp sample m
  exact (maximizesInProbability_iff_add sample (D := model.domain)
    (fun x q _ ↦ logDensity_eq x q) m).mp hmax

end Asymptotics.ExpFamily.Beta

end
