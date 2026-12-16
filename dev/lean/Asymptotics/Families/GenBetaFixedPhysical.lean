module

public import Asymptotics.Families.GenBetaEndpointGlobal
public import Asymptotics.Basic.ExtendedArgmax
import all Asymptotics.Families.FiniteNear

set_option linter.style.header false

/-!
# Generalized beta fits with a held physical endpoint

The observation transform adds the same finite Jacobian term to every
log density. All parameter comparisons and all fixed positive loss
tolerances are therefore preserved on the same event of probability one.

## Deviations

The endpoint is held at its true positive value throughout. The physical
log density is evaluated on the shared open support of the candidates,
which contains every observation almost surely.
-/

public section

open Filter Topology MeasureTheory Real

namespace Asymptotics.GenBetaFixed

open GenBetaPowerLocal

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {k : ℕ}

local notation "F" => EuclideanSpace ℝ (Fin k)

/-- The trial shape chart is in power, lower shape, upper shape order.
The held physical scale equals exp(-t). -/
@[expose] noncomputable def physicalLog (t : ℝ) (φ : F → V) (x : ℝ) (z : F) :=
  UnivariateML.Endpoint2GeneralizedBeta.logLik (fun _ : Fin 1 ↦ x)
    (exp (-t)) (φ z 1) (φ z 2) (φ z 0)

theorem physicalLog_eq (t : ℝ) (φ : F → V) (y : ℝ) (z : F) :
    physicalLog t φ (exp (-(t + exp y))) z = logDensity y (φ z) + (t + exp y - y) := by
  unfold physicalLog UnivariateML.Endpoint2GeneralizedBeta.logLik
    UnivariateML.Endpoint2GeneralizedBeta.unitData logDensity Kumar.base
  simp only [Fin.sum_univ_one, log_exp]
  rw [← exp_sub, Real.rpow_def_of_pos (exp_pos _), log_exp, log_exp,
    show (-(t + exp y) - -t) * φ z 0 = -(φ z 0 * exp y) by ring]
  ring

/-- One transformed sample gives simultaneous equivalences on all slices,
for exact maximizers and for total log likelihood losses tending to zero
in probability. -/
theorem lift_physical (t : ℝ) (p : V) (φ : F → V)
    (s : IIDSample P (GenBetaEndpointGlobal.scaleLaw t p)) :
    ∃ v : IIDSample P (law p), ∀ (D : Set F) (m : EstimatorSequence Ω F),
      (MaximizesInProbability s (physicalLog t φ) D m ↔
        MaximizesInProbability v (fun y z ↦ logDensity y (φ z)) D m) ∧
      (FiniteNear.NearMaximizes s (physicalLog t φ) D m ↔
        FiniteNear.NearMaximizes v (fun y z ↦ logDensity y (φ z)) D m) := by
  have hf : Measurable (fun y : ℝ ↦ exp (-(t + exp y))) := by fun_prop
  have hg : Measurable (fun x : ℝ ↦ log (-log x - t)) := by fun_prop
  obtain ⟨v,hv⟩ := IIDSample.lift_map (ν := law p) hf hg (by intro y; simp) rfl s
  refine ⟨v, ?_⟩
  intro D m
  let L := fun y z ↦ logDensity y (φ z)
  let A := sampleLogLikelihood s (physicalLog t φ)
  let B := sampleLogLikelihood v L
  let J (n : ℕ) (ω : Ω) :=
    ∑ i ∈ Finset.range n, (t + exp (v.obs i ω) - v.obs i ω)
  have hadd : ∀ᵐ ω ∂P, ∀ n z, A n ω z = B n ω z + J n ω := by
    filter_upwards [hv] with ω hw
    intro n z
    unfold A B J L sampleLogLikelihood
    simp only [← hw, physicalLog_eq, Finset.sum_add_distrib]
  constructor
  · unfold MaximizesInProbability
    apply tendsto_congr'
    refine Eventually.of_forall fun n ↦ measure_congr ?_
    filter_upwards [hadd] with ω hω
    change (¬ (m.estimate n ω ∈ D ∧ IsMaxOn (A n ω) D (m.estimate n ω))) ↔
      ¬ (m.estimate n ω ∈ D ∧ IsMaxOn (B n ω) D (m.estimate n ω))
    simp only [IsMaxOn, IsMaxFilter, eventually_principal, hω, add_le_add_iff_right]
  · unfold FiniteNear.NearMaximizes
    refine forall_congr' fun ε ↦ forall_congr' fun _ ↦ ?_
    apply tendsto_congr'
    refine Eventually.of_forall fun n ↦ measure_congr ?_
    filter_upwards [hadd] with ω hω
    change (¬ (m.estimate n ω ∈ D ∧ ∀ z ∈ D, A n ω z ≤ A n ω (m.estimate n ω) + ε)) ↔
      ¬ (m.estimate n ω ∈ D ∧ ∀ z ∈ D, B n ω z ≤ B n ω (m.estimate n ω) + ε)
    simp only [hω, add_right_comm _ (J n ω) ε, add_le_add_iff_right]

end Asymptotics.GenBetaFixed
end
