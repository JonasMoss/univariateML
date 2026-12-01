module

public import Asymptotics.ExpFamily.Basic
public import Asymptotics.Families.Gamma
import all Asymptotics.Families.Gamma
import Mathlib.LinearAlgebra.Matrix.Notation

set_option linter.style.header false

/-! # Gamma as an exponential family -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix

namespace Asymptotics.ExpFamily.Gamma

open Asymptotics.Gamma

local notation "V" => EuclideanSpace ℝ (Fin 2)

private noncomputable def statistic (x : ℝ) : V := !₂[Real.log x, -x]

private theorem statistic_inner (x : ℝ) (h : V) :
    ⟪statistic x, h⟫ = directionStatistic (h 0, h 1) x := by
  simp only [PiLp.inner_apply, Fin.sum_univ_two, RCLike.inner_apply, conj_trivial]
  change h 0 * Real.log x + h 1 * (-x) = _
  unfold directionStatistic
  ring

private def support : Set ℝ := Ioi 0

private noncomputable def carrierLog (x : ℝ) : ℝ := -Real.log x

private noncomputable def base : Measure ℝ :=
  (volume.restrict support).withDensity fun x ↦ ENNReal.ofReal (Real.exp (carrierLog x))

private theorem withDensity_eq (p : V) (hp : 0 < p 0 ∧ 0 < p 1) :
    base.withDensity
      (fun x ↦ ENNReal.ofReal (Real.exp (⟪statistic x, p⟫ - logPartition (p 0, p 1)))) =
      gammaMeasure (p 0) (p 1) := by
  have hm : Measurable (fun x ↦
      ENNReal.ofReal (Real.exp (⟪statistic x, p⟫ - logPartition (p 0, p 1)))) := by
    simp_rw [statistic_inner]
    unfold directionStatistic
    fun_prop
  rw [base, ← withDensity_mul _ (by unfold carrierLog; fun_prop) hm,
    ← withDensity_indicator (show MeasurableSet support from measurableSet_Ioi), gammaMeasure]
  apply withDensity_congr_ae
  filter_upwards [(volume : Measure ℝ).ae_ne 0] with x hx
  by_cases hs : x ∈ support
  · rw [indicator_of_mem hs, Pi.mul_apply, gammaPDF, gammaPDFReal_eq_exp (p := (p 0, p 1)) hp hs,
      ← ENNReal.ofReal_mul (Real.exp_pos _).le, ← Real.exp_add, statistic_inner]
    unfold carrierLog directionStatistic
    congr 2
    ring
  · rw [indicator_of_notMem hs]
    have hs' : ¬ 0 ≤ x := fun h ↦ hs (lt_of_le_of_ne h (Ne.symm hx))
    simp [gammaPDF, gammaPDFReal, hs']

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
    · change Measurable (fun x : ℝ ↦ -x)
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
    exact (isProbabilityMeasure_gammaMeasure hp.1 hp.2).measure_univ

theorem law_eq {p : V} (hp : 0 < p 0 ∧ 0 < p 1) :
    model.law p = gammaMeasure (p 0) (p 1) := withDensity_eq p hp

theorem information_eq {p : V} (hp : 0 < p 0 ∧ 0 < p 1) :
    model.information p = information p := by
  have hp' : coords p ∈ UnivariateML.Gamma.domain := hp
  apply model.information_eq_of_variance hp (information_posDef hp').isHermitian
  intro h
  rw [law_eq hp, information_form]
  change Var[fun x ↦ ⟪statistic x, h⟫; gammaMeasure (p 0) (p 1)] = _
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
  exact information_posDef (show coords p ∈ UnivariateML.Gamma.domain from hp)

private theorem logDensity_eq (x : ℝ) (p : V) :
    logDensity x p = model.logDensity x p + carrierLog x := by
  change logDensity x p = ⟪statistic x, p⟫ - logPartition (p 0, p 1) + carrierLog x
  rw [statistic_inner]
  unfold directionStatistic carrierLog logDensity UnivariateML.Gamma.logDensity logPartition
  ring

/-- The generic limit with the existing log likelihood and reported information. -/
theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : 0 < p 0 ∧ 0 < p 1) (sample : IIDSample P (gammaMeasure (p 0) (p 1)))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample logDensity (parameter p hp.1 hp.2).domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  revert hmax sample
  rw [← law_eq hp]
  intro sample hmax
  apply mle_limit_natural hp sample m
  exact (maximizesInProbability_iff_add sample (D := model.domain)
    (fun x q _ ↦ logDensity_eq x q) m).mp hmax

end Asymptotics.ExpFamily.Gamma

end
