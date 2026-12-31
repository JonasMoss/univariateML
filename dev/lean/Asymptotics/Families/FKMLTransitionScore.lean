module

public import Asymptotics.Families.FKMLDoubleCross
public import Asymptotics.Families.FKMLMixedPeak
import Asymptotics.Families.FKMLRegularWindow
import all Asymptotics.Families.FKMLCriticalJoint
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Critical and fractional FKML endpoints on the same sample

## Deviations
Issue #142. The critical side is on the left. The central score varies
both shapes with the physical endpoints held fixed.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Edge.Joint Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ}

def law (t : ℝ) := (gaussianReal 0 1).prod (multivariateGaussian 0 (info c t))

instance (t : ℝ) : IsProbabilityMeasure (law t) := by unfold law; infer_instance

def scores (t : ℝ) (n : ℕ) (w : Ω) :=
  (reference (leftGaps s c t) n w, normalizedScore s (central c t) n w)

def summand (t : ℝ) (n : ℕ) (p : ℝ) :=
  ((criticalRate n)⁻¹ * basePole c t p, (√(n:ℝ))⁻¹ • central c t p)

theorem summand_measurable (t : ℝ) (n : ℕ) : Measurable (summand t n) :=
  (measurable_const.mul (basePole_measurable c t)).prodMk
    ((measurable_central c t).const_smul ((√(n:ℝ))⁻¹))

omit [IsProbabilityMeasure P] in
theorem sum_eq (t : ℝ) (n : ℕ) : rows s (summand t) n =ᵐ[P] scores s t n := by
  filter_upwards [FKMLRegular.sample_interior s] with w hw
  apply Prod.ext <;> simp only [scores,rows,summand,Prod.fst_sum,Prod.snd_sum,normalizedScore,Finset.smul_sum,← Finset.mul_sum,
    reference,Edge.score,leftGaps,basePole,poleTerm,inside,hw,ite_true,
    add_zero,mul_inv,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  ring

theorem joint_score (ht : t ∈ Ico (1/2:ℝ) 1) :
    TendstoInDistribution (scores s t) atTop id (fun _ ↦ P) (law t) := by
  have hd : t ∈ Icc (-1:ℝ) 1 := ⟨by linarith [ht.1],ht.2.le⟩
  have hm := moments_closed FKMLDouble.half_closed ht
  let u (n : ℕ) := (criticalRate n)⁻¹
  have he (n) : rowSum s (basePole c t) u n =ᵐ[P] reference (leftGaps s c t) n := by
    filter_upwards [sum_eq s t n] with w hw
    simpa only [rows,summand,Prod.fst_sum,scores,rowSum,u,← Finset.mul_sum]
      using congrArg Prod.fst hw
  have hF := (reference_limit (leftGaps s c t) hd).congr
    (fun n ↦ (he n).symm) (ae_of_all _ fun _ ↦ rfl)
  have hj := rowSum_score s (basePole_measurable c t) hm.measurable_score
    (basePole_integrable half_mem hd) (hm.memLp.integrable one_le_two)
    (fun v ↦ by
      have hf := basePole_measurable c t
      have hg := hm.measurable_score
      apply ((FKMLDouble.critical_shape_cross ht).mul_const ‖v‖).mono' (by fun_prop)
      filter_upwards with p
      rw [Real.norm_eq_abs,abs_mul,abs_abs,abs_abs,abs_norm,mul_assoc]
      exact mul_le_mul_of_nonneg_left (abs_real_inner_le_norm _ _) (abs_nonneg _)) u FKMLCritical.cross_scale hF (hm.clt s)
  refine hj.congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  filter_upwards [he n] with w hw using Prod.ext hw rfl

end Asymptotics.FKMLTransition
