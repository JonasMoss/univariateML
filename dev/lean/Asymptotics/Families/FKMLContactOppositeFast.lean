module

public import Asymptotics.Families.FKMLContactRegularOpposite
public import Asymptotics.Families.FKMLContactGapOpposite
public import Asymptotics.Families.FKMLContactOppositeResidual
public import Asymptotics.Families.FKMLContactLocOpposite
public import Asymptotics.Families.FKMLContactGapFractional
public import Asymptotics.Families.FKMLContactGapCritical
import all Asymptotics.Families.FKMLContactRegularCriticalTrial
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-! # Location and the free shape opposite an FKML contact

Issue #142. Derive the critical and fractional opposite-endpoint limits
through the exact nonlinear displacement, retaining the contact spacing.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.Face Asymptotics.Threshold
open Asymptotics.Endpoint Asymptotics.Edge
namespace Asymptotics.FKMLContact

attribute [local instance] poissonLaw_probability

variable {Ω Ω' : Type*} [MeasurableSpace Ω] [MeasurableSpace Ω']
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure Ω'} [IsProbabilityMeasure ν]
  (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

local notation "c" => (1/2:ℝ)

theorem opposite_pole (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locOpposite Q) : RelativePole s t (oppositeShift s t Q) :=
  opposite_relative s ht hm h (fun _ hk ↦ opposite_drift ht hk)

theorem critical_loc_opposite_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s c locOpposite Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).1.1-1),
      criticalRate n*((Q n w).2.2-c))) atTop
      (fun z : ℝ × ℝ ↦ (z.1,-z.2*c)) (fun _ ↦ P) (contactLaw.prod (gaussianReal 0 1)) :=
  critical_loc_opposite_of_error s hm h
    (critical_of_relative s (opposite_pole s (by constructor <;> norm_num)
      hm h))

theorem critical_loc_opposite_right_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s c locOpposite Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(1-(Q n w).1.1),
      criticalRate n*((Q n w).2.1-c))) atTop
      (fun z : ℝ × ℝ ↦ (z.1,-z.2*c)) (fun _ ↦ P) (contactLaw.prod (gaussianReal 0 1)) :=
  critical_loc_opposite_right_of_error s hm h
    (critical_of_relative (orientedRight s) (opposite_pole (orientedRight s) (by constructor <;> norm_num)
      (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h)))

variable (ht : t ∈ Ioo (1/2:ℝ) 1)

include ht

theorem fractional_loc_opposite_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locOpposite Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).1.1-1),
      (n:ℝ)^t*((Q n w).2.2-t))) atTop
      (fun z : PoissonSpace × ℝ ↦ (z.2,-poissonRoot (1/t) z.1*t))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod contactLaw) :=
  fractional_loc_opposite_of_accurate s ht hm h
    (fractional_of_relative s ht (opposite_pole s ⟨ht.1.le,ht.2⟩
      hm h))

theorem fractional_loc_opposite_right_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s t locOpposite Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(1-(Q n w).1.1),
      (n:ℝ)^t*((Q n w).2.1-t))) atTop
      (fun z : PoissonSpace × ℝ ↦ (z.2,-poissonRoot (1/t) z.1*t))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod contactLaw) :=
  fractional_loc_opposite_right_of_accurate s ht hm h
    (fractional_of_relative (orientedRight s) ht (opposite_pole (orientedRight s) ⟨ht.1.le,ht.2⟩
      (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h)))

end Asymptotics.FKMLContact
