module

public import Asymptotics.Families.FKMLContactLeftInformation
public import Asymptotics.Families.FKMLContactFreeJMove
public import Asymptotics.Families.FKMLContactGapFractionalRoot
public import Asymptotics.Families.FKMLContactGapFastScore
import all Asymptotics.Edge.Poisson
import all Asymptotics.Families.FKMLRegularInverse
import Mathlib.Tactic

set_option linter.style.header false

/-! # Independent limits for the free contact score and both endpoints, issue #142

The contact score at fixed endpoints stays bounded near the opposite
endpoint. This permits the critical product estimate at shape one half.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLMixed
open Asymptotics.FKMLCritical Asymptotics.Endpoint Asymptotics.Edge
open Asymptotics.Edge.Window Asymptotics.RandomDomain
namespace Asymptotics.FKMLContact

def spanInfo (t : ℝ) := ∫ p, J t p ^ 2 ∂unitLaw

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ}

theorem spanInfo_pos (ht : t ∈ Ico (1/2:ℝ) 1) : 0 < spanInfo t := by
  have hp := joint_information_pos ht (w:=(1,0)) (by simp)
  apply hp.trans_eq
  apply integral_congr_ae
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hu
  simp [J_component (by linarith [ht.1] : 0 < t) hu,FKMLJoint.score]

theorem span_clt (ht : t ∈ Ico (1/2:ℝ) 1) :
    TendstoInDistribution (normalizedScore s (J t)) atTop id
      (fun _ ↦ P) (gaussianReal 0 (spanInfo t).toNNReal) :=
  centered_clt s (J_measurable t) (J_memLp ht) (J_mean ht)

local notation "c" => (1/2:ℝ)

private theorem reflected_scaled_J :
    Tendsto (fun p : ℝ ↦ p ^ ((1:ℝ)/4) * J c (1-p)) (𝓝[>] 0) (𝓝 0) := by
  have h := (power_zero (by norm_num : (0:ℝ) < 1/4)).mul_const (21+10*|log c|)
  rw [zero_mul] at h
  apply squeeze_zero_norm' _ h
  filter_upwards [Ioo_mem_nhdsGT (by norm_num : 0 < c)] with p hp
  rw [norm_eq_abs,abs_mul,abs_of_pos (rpow_pos_of_pos hp.1 _)]
  exact mul_le_mul_of_nonneg_left
    (J_right_bound FKMLDouble.half_closed ⟨by linarith [hp.2],sub_lt_self _ hp.1⟩)
    (rpow_pos_of_pos hp.1 _).le

theorem critical_span_joint :
    TendstoInDistribution (fun n w ↦ (spacing s c n w,
      reference (rightGaps s 1 c) n w,normalizedScore s (J c) n w)) atTop id
      (fun _ ↦ P) (contactLaw.prod ((gaussianReal 0 1).prod
        (gaussianReal 0 (spanInfo c).toNNReal))) := by
  refine critical_joint s (J_measurable c) (J_memLp FKMLDouble.half_closed)
    (span_clt s FKMLDouble.half_closed) ?_
  simpa only [sub_sub_cancel,norm_eq_abs] using FKMLDouble.reflected
    (pole_product (by constructor <;> norm_num : (1:ℝ) ∈ Icc (-1) 1)
      (FKMLDouble.reflected ((J_memLp FKMLDouble.half_closed).integrable one_le_two))
      reflected_scaled_J)

attribute [local instance] poissonLaw_probability

theorem fractional_span_joint (ht : t ∈ Ioo (1/2:ℝ) 1) :
    TendstoInDistribution (fun n w ↦ (spacing s t n w,empiricalRoot s t n w,
      normalizedScore s (J t) n w)) atTop
      (fun z : PoissonSpace × ℝ × ℝ ↦ (z.2.1,poissonRoot (1/t) z.1,z.2.2))
      (fun _ ↦ P) ((poissonLaw (1/t)).prod
        (contactLaw.prod (gaussianReal 0 (spanInfo t).toNNReal))) := by
  have ht' : t ∈ Ico (1/2:ℝ) 1 := ⟨ht.1.le,ht.2⟩
  have hl := fractional_transfer s ht (J_measurable t) (J_memLp ht') (span_clt s ht')
    (empirical_meas s ht) (fun _ he ↦ empirical_accurate s ht he)
  exact hl.continuous_comp (show Continuous
    (fun x : (ℝ × ℝ) × ℝ × ℝ ↦ (x.2.1,x.1.1,x.2.2)) by fun_prop)

end Asymptotics.FKMLContact
