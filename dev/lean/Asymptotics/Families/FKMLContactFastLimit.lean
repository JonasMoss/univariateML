module

public import Asymptotics.Families.FKMLContactGapFastTransferLaws
public import Asymptotics.Families.FKMLContactFastEquation
public import Asymptotics.Families.FKMLContactFastSmall
public import Asymptotics.Families.FKMLContactFastAccurate
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint global FKML fits at the critical and fractional rates, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.Face Asymptotics.Threshold
open Asymptotics.Endpoint Asymptotics.Edge
namespace Asymptotics.FKMLContact
open Fast

attribute [local instance] poissonLaw_probability
local notation "c" => (1/2:ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

theorem critical_loc_scale_opposite_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s c locScaleOpposite Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).1.1-(Q n w).1.2),
      criticalRate n * tripleShift s c Q n w,√(n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).1.2-1),
      √(n:ℝ)*((Q n w).2.2-c))) atTop (target c) (fun _ ↦ P)
      (contactLaw.prod ((gaussianReal 0 1).prod (gaussianReal 0 (info c).toNNReal))) := by
  have ha := equation s FKMLDouble.half_closed hm h
  have hy := critical_accurate s hm h ha
  have hs := Fast.critical_shift_small s hm hy
  exact critical_triple_of_error s hm h hy (shape_error s FKMLDouble.half_closed ha hs)

theorem fractional_loc_scale_opposite_limit (ht : t ∈ Ioo (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locScaleOpposite Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*((Q n w).1.1-(Q n w).1.2),
      (n:ℝ)^t * tripleShift s t Q n w,√(n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).1.2-1),
      √(n:ℝ)*((Q n w).2.2-t))) atTop
      (fun z : PoissonSpace × ℝ × ℝ ↦ target t (z.2.1,poissonRoot (1/t) z.1,z.2.2))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod (contactLaw.prod (gaussianReal 0 (info t).toNNReal))) := by
  have ha := equation s ⟨ht.1.le,ht.2⟩ hm h
  have hy := fractional_accurate s ht hm h ha
  have hs := Fast.fractional_shift_small s ht hm hy
  exact fractional_triple_of_error s ht hm h hy (shape_error s ⟨ht.1.le,ht.2⟩ ha hs)

theorem critical_loc_scale_opposite_right_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s c locScaleOpposite Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(2-(Q n w).1.1-(Q n w).1.2),
      criticalRate n * tripleShift (orientedRight s) c (FKMLTransition.reflected Q) n w,
      √(n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).1.2-1),
      √(n:ℝ)*((Q n w).2.1-c))) atTop (mirror ∘ target c) (fun _ ↦ P)
      (contactLaw.prod ((gaussianReal 0 1).prod (gaussianReal 0 (info c).toNNReal))) := by
  have hm' := FKMLTransition.reflected_measurable hm
  have h' := (right_iff s).mp h
  have ha := equation (orientedRight s) FKMLDouble.half_closed hm' h'
  have hy := critical_accurate (orientedRight s) hm' h' ha
  have hs := Fast.critical_shift_small (orientedRight s) hm' hy
  exact critical_triple_right_of_error s hm h hy (shape_error (Q:=FKMLTransition.reflected Q) (orientedRight s) FKMLDouble.half_closed ha hs)

theorem fractional_loc_scale_opposite_right_limit (ht : t ∈ Ioo (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s t locScaleOpposite Q) :
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n:ℝ)*(2-(Q n w).1.1-(Q n w).1.2),
      (n:ℝ)^t * tripleShift (orientedRight s) t (FKMLTransition.reflected Q) n w,
      √(n:ℝ)*((Q n w).1.1-1),√(n:ℝ)*((Q n w).1.2-1),
      √(n:ℝ)*((Q n w).2.1-t))) atTop
      (fun z : PoissonSpace × ℝ × ℝ ↦ mirror (target t (z.2.1,poissonRoot (1/t) z.1,z.2.2)))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod (contactLaw.prod (gaussianReal 0 (info t).toNNReal))) := by
  have hm' := FKMLTransition.reflected_measurable hm
  have h' := (right_iff s).mp h
  have ha := equation (orientedRight s) ⟨ht.1.le,ht.2⟩ hm' h'
  have hy := fractional_accurate (orientedRight s) ht hm' h' ha
  have hs := Fast.fractional_shift_small (orientedRight s) ht hm' hy
  exact fractional_triple_right_of_error s ht hm h hy (shape_error (Q:=FKMLTransition.reflected Q) (orientedRight s) ⟨ht.1.le,ht.2⟩ ha hs)

end Asymptotics.FKMLContact
