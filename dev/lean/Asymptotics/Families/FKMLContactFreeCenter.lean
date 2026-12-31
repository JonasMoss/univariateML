module

public import Asymptotics.Families.FKMLContactLeftProfile
public import Asymptotics.Families.FKMLJointScore
import all Asymptotics.Families.FKMLJointScore
import Mathlib.Tactic

set_option linter.style.header false

/-! # Centering the contact shape score

Issue #142. The combination of location, scale and shape scores
agrees with the fixed-endpoint component at shape one. The uniform
logarithmic bound lets its interior mean identity pass to contact.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLContact

variable {t p : ℝ}

theorem J_component (ht : 0 < t) (hp : p ∈ Ioo (0:ℝ) 1) :
    J t p = FKMLJoint.component 1 t p := by
  have hv := FKMLMixed.fast_velocity (a:=1) one_pos hp
  have hx := sub_pos.mpr hp.2
  have hD : 0 < 1+(1-p)^(t-1) := by positivity
  simp only [J,anchoredScore_eq,leftScore,locationScore,contribution,displacement,hv,
    FKMLJoint.component,FKMLJoint.numerator,FKMLFractionalDensity.score,
    show tail t (1-p) = (1-(1-p)^t)/t by simp [tail,ht.ne'],
    sub_self,rpow_zero,rpow_one,zero_mul,zero_div,sub_zero,one_mul,add_comm ((1-p)^(t-1)) 1]
  field_simp
  ring

private theorem J_limit (ht : 0 < t) (hp : p ∈ Ioo (0:ℝ) 1) :
    Tendsto (fun a ↦ FKMLJoint.component a t p) (𝓝[<] 1) (𝓝 (J t p)) := by
  rw [J_component ht hp]
  have hp₁ := hp.1
  have hp₂ := sub_pos.mpr hp.2
  have hc : ContinuousAt (fun a ↦ FKMLJoint.component a t p) 1 := by
    unfold FKMLJoint.component FKMLJoint.numerator FKMLFractionalDensity.score
    fun_prop (disch := first | left; positivity | positivity)
  exact hc.continuousWithinAt.tendsto

theorem J_measurable (t : ℝ) : Measurable (J t) := by
  have h := measurable_leftScore 1 t
  have h' := anchored_measurable t
  unfold J locationScore contribution
  fun_prop

theorem J_memLp (ht : t ∈ Ico (1/2:ℝ) 1) : MemLp (J t) 2 unitLaw := by
  have ht' : t ∈ FKMLJoint.ShapeRange := ⟨by linarith [ht.1],ht.2⟩
  apply ((memLp_const (21:ℝ)).add (FKMLJoint.log_memLp.abs.const_mul 10)).mono'
    (J_measurable t).aestronglyMeasurable
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  apply le_of_tendsto (J_limit (by linarith [ht.1] : 0 < t) hp).norm
  filter_upwards [Ioo_mem_nhdsLT (by norm_num : (1/3:ℝ)<1)] with a ha
  rw [norm_eq_abs]
  exact FKMLJoint.component_bound_wide ha ht' hp

theorem J_mean (ht : t ∈ Ico (1/2:ℝ) 1) : ∫ p, J t p ∂unitLaw = 0 := by
  have ht' : t ∈ FKMLJoint.ShapeRange := ⟨by linarith [ht.1],ht.2⟩
  have h : Tendsto (fun a ↦ ∫ p, FKMLJoint.component a t p ∂unitLaw)
      (𝓝[<] 1) (𝓝 (∫ p, J t p ∂unitLaw)) := by
    refine tendsto_integral_filter_of_dominated_convergence (fun p ↦ 21+10*|log p|)
      (.of_forall fun a ↦ (FKMLJoint.measurable_score a t).fst.aestronglyMeasurable) ?_
      ((integrable_const _).add ((FKMLJoint.log_memLp.abs.integrable (by norm_num)).const_mul 10)) ?_
    · filter_upwards [Ioo_mem_nhdsLT (by norm_num : (1/3:ℝ)<1)] with a ha
      filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
      rw [norm_eq_abs]
      exact FKMLJoint.component_bound_wide ha ht' hp
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
    exact J_limit (by linarith [ht.1]) hp
  apply tendsto_nhds_unique h
  apply tendsto_const_nhds.congr'
  filter_upwards [Ioo_mem_nhdsLT (by norm_num : (1/3:ℝ)<1)] with a ha
  have hi := (FKMLJoint.score_memLp_wide ha ht').integrable (by norm_num)
  exact ((fst_integral hi).symm.trans (congrArg Prod.fst (FKMLJoint.score_mean_wide ha ht'))).symm

end Asymptotics.FKMLContact
