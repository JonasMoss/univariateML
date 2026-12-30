module

public import Asymptotics.ExpFamily.FullSupport
public import UnivariateML.Family.Powbend
import Mathlib.LinearAlgebra.Matrix.Notation

set_option linter.style.header false

/-!
# Power-bend at positive cutoff

The natural coordinates are exactly the reported exponent and cutoff.
The information quadratic form is the variance of a linear combination
of log rank and rank. The first three atoms have positive mass and
noncollinear statistics, so this variance is strictly positive in each
nonzero direction.

## Deviations

This file constructs the open model. The domain for maximization in
`Powbend.lean` also includes the summable zero-cutoff face.
-/

@[expose] public section

open Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped Matrix

namespace Asymptotics.Powbend

open ExpFamily UnivariateML.Powbend

local notation "V" => EuclideanSpace ℝ (Fin 2)

noncomputable def coord (q : V) : Param := (q 0, q 1)

theorem coord_injective : Function.Injective coord := by
  intro p q h
  ext i
  fin_cases i
  · exact congrArg Prod.fst h
  · exact congrArg Prod.snd h

noncomputable def statistic (k : ℕ) : V := !₂[-Real.log (rank k), -rank k]

theorem statistic_inner (k : ℕ) (q : V) :
    ⟪statistic k, q⟫ = potential (coord q) k := by
  simp [PiLp.inner_apply, RCLike.inner_apply, Fin.sum_univ_two, statistic, potential, coord]
  ring

def interiorDomain : Set V := {q | 0 < q 1}

theorem admissible {q : V} (hq : q ∈ interiorDomain) : coord q ∈ domain := Or.inl hq

/-- A probability law for all admissible pairs, including the zeta face. -/
noncomputable def law (p : Param) : Measure ℕ :=
  Measure.count.withDensity fun k ↦ ENNReal.ofReal (Real.exp (logMass k p))

theorem singleton_mass (p : Param) (k : ℕ) :
    law p {k} = ENNReal.ofReal (Real.exp (logMass k p)) := by
  rw [law, withDensity_apply _ (measurableSet_singleton k), lintegral_singleton,
    Measure.count_singleton, mul_one]

theorem sum_mass {p : Param} (hp : p ∈ domain) :
    Summable (fun k ↦ Real.exp (logMass k p)) := by
  simp only [logMass, Real.exp_sub, Real.exp_log (Z_pos hp)]
  exact (summable_weight hp).div_const _

theorem prob {p : Param} (hp : p ∈ domain) : IsProbabilityMeasure (law p) := by
  constructor
  rw [law, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ,
    lintegral_count, ← ENNReal.ofReal_tsum_of_nonneg
      (fun i ↦ (Real.exp_pos _).le) (sum_mass hp), normalized hp, ENNReal.ofReal_one]

noncomputable def model : Model ℕ 2 where
  base := Measure.count
  statistic := statistic
  measurable_statistic := Measurable.of_discrete
  domain := interiorDomain
  isOpen_domain := isOpen_lt continuous_const (EuclideanSpace.proj 1).continuous
  convex_domain := by
    intro p hp q hq a b ha hb hab
    change 0 < a * p 1 + b * q 1
    change 0 < p 1 at hp
    change 0 < q 1 at hq
    rcases eq_or_lt_of_le ha with rfl|ha
    · simpa [show b = 1 by linarith] using hq
    exact add_pos_of_pos_of_nonneg (mul_pos ha hp) (mul_nonneg hb hq.le)
  partition q := Real.log (Z (coord q))
  normalized q hq := by
    have h := (prob (admissible hq)).measure_univ
    rw [law, withDensity_apply _ MeasurableSet.univ, Measure.restrict_univ] at h
    simp_rw [statistic_inner]
    exact h

theorem logDensity_eq (k : ℕ) (q : V) : model.logDensity k q = logMass k (coord q) := by
  change ⟪statistic k, q⟫ - Real.log (Z (coord q)) = _
  rw [statistic_inner, logMass]

theorem model_law (q : V) : model.law q = law (coord q) := by
  simp only [Model.law, logDensity_eq]
  rfl

theorem projection (h : V) (k : ℕ) : model.projection h k = potential (coord h) k :=
  statistic_inner k h

theorem minimal {q : V} (hq : q ∈ interiorDomain) : model.MinimalAt q := by
  refine model.minimalOfFullSupport ?_ (continuous_of_discreteTopology) ?_ hq
  · change (Measure.count : Measure ℕ).IsOpenPosMeasure
    refine ⟨fun s _ hs hz ↦ ?_⟩
    obtain ⟨k,hk⟩ := hs
    have h := measure_mono_null (singleton_subset_iff.mpr hk) hz
    rw [Measure.count_singleton] at h
    exact one_ne_zero h
  · intro h he
    apply coord_injective
    apply identifies (a := model.projection h 0)
    intro k
    rw [show potential (coord 0) k = 0 by simp [potential, coord], sub_zero, ← projection]
    exact he k 0

end Asymptotics.Powbend

end
