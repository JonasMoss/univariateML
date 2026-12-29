module

public import Asymptotics.Families.FKMLContactScaleOppositeTransfer
public import Asymptotics.Families.FKMLContactScaleOppositePin
public import Asymptotics.Families.FKMLContactScaleOppositeSample
public import Asymptotics.Families.FKMLContactRegularOpposite
import all Asymptotics.Families.FKMLContactRegularCriticalTrial
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-! # Scale and the free shape opposite an FKML contact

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

theorem critical_scale_opposite_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s c scaleOpposite Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(1-(Q n w).1.2),
      criticalRate n*((Q n w).2.2-c))) atTop
      (fun z : ℝ × ℝ ↦ (z.1,-z.2*c)) (fun _ ↦ P) (contactLaw.prod (gaussianReal 0 1)) := by
  have hp := scale_opposite_pin s (by constructor <;> norm_num)
    hm h
  have he := scale_opposite_relative s (by constructor <;> norm_num)
    hm h
  exact critical_scale_opposite_of_error s hm h hp
    (critical_of_relative s he)

theorem critical_scale_opposite_right_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s c scaleOpposite Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(1-(Q n w).1.2),
      criticalRate n*((Q n w).2.1-c))) atTop
      (fun z : ℝ × ℝ ↦ (z.1,-z.2*c)) (fun _ ↦ P) (contactLaw.prod (gaussianReal 0 1)) := by
  have hp := scale_opposite_pin (orientedRight s) (by constructor <;> norm_num)
    (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h)
  have he := scale_opposite_relative (orientedRight s) (by constructor <;> norm_num)
    (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h)
  exact critical_scale_opposite_right_of_error s hm h hp
    (critical_of_relative (orientedRight s) he)

variable (ht : t ∈ Ioo (1/2:ℝ) 1)

include ht

theorem fractional_scale_opposite_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t scaleOpposite Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(1-(Q n w).1.2),
      (n:ℝ)^t*((Q n w).2.2-t))) atTop
      (fun z : PoissonSpace × ℝ ↦ (z.2,-poissonRoot (1/t) z.1*t))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod contactLaw) := by
  have hp := scale_opposite_pin s ⟨by linarith [ht.1],ht.2⟩
    hm h
  have he := scale_opposite_relative s ⟨ht.1.le,ht.2⟩
    hm h
  exact fractional_scale_opposite_of_accurate s ht hm h hp
    (fractional_of_relative s ht he)

theorem fractional_scale_opposite_right_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s t scaleOpposite Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(1-(Q n w).1.2),
      (n:ℝ)^t*((Q n w).2.1-t))) atTop
      (fun z : PoissonSpace × ℝ ↦ (z.2,-poissonRoot (1/t) z.1*t))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod contactLaw) := by
  have hp := scale_opposite_pin (orientedRight s) ⟨by linarith [ht.1],ht.2⟩
    (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h)
  have he := scale_opposite_relative (orientedRight s) ⟨ht.1.le,ht.2⟩
    (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h)
  exact fractional_scale_opposite_right_of_accurate s ht hm h hp
    (fractional_of_relative (orientedRight s) ht he)

end Asymptotics.FKMLContact
