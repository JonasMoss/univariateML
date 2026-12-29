module

public import Asymptotics.Families.FKMLContactFreeCenter
public import Asymptotics.Families.FKMLContactFastScoreMoments
import all Asymptotics.Families.FKMLContactFreeCenter
import all Asymptotics.Families.FKMLJointScore
import all Asymptotics.Families.FKMLFractionalProbe
import Mathlib.Tactic

set_option linter.style.header false

/-! # Fixed-endpoint FKML shape information with a left contact

Issue #142. Dominated convergence extends the accumulated score formula
to the contact face. The opposite shape remains strictly below one, so
its singular power separates the two score directions.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint
namespace Asymptotics.FKMLContact

variable {t p : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1)
include ht

private theorem components_lp :
    MemLp (component 1 t) 2 unitLaw ∧ MemLp (component t 1) 2 unitLaw := by
  constructor
  · apply (J_memLp ht).ae_eq
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
    exact J_component (by linarith [ht.1]) hu
  apply (Fast.J_memLp ht).ae_eq
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
  exact (Fast.component_eq t ⟨hu.1,hu.2.le⟩).symm

theorem joint_memLp : MemLp (score 1 t) 2 unitLaw := by
  obtain ⟨hl,hr⟩ := components_lp ht
  apply (hl.norm.add (hr.comp_measurePreserving FKMLRegular.reflection).norm).mono'
    (measurable_score 1 t).aestronglyMeasurable
  filter_upwards with u
  rw [Prod.norm_def]
  exact max_le (le_add_of_nonneg_right (norm_nonneg _)) (le_add_of_nonneg_left (norm_nonneg _))

theorem joint_projection_memLp (w : ℝ × ℝ) :
    MemLp (fun u ↦ w.1 * (score 1 t u).1 + w.2 * (score 1 t u).2) 2 unitLaw :=
  ((components_lp ht).1.const_mul w.1).add
    (((components_lp ht).2.comp_measurePreserving FKMLRegular.reflection).const_mul w.2)

private theorem score_limit (hp : p ∈ Ioo (0:ℝ) 1) :
    Tendsto (fun a ↦ score a t p) (𝓝[<] 1) (𝓝 (score 1 t p)) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hl := J_limit ht0 hp
  rw [J_component ht0 hp] at hl
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have hr : ContinuousAt (fun a ↦ component t a (1-p)) 1 := by
    simp only [component,numerator,FKMLFractionalDensity.score,sub_sub_cancel]
    fun_prop (disch := first | left; positivity | positivity)
  exact hl.prodMk_nhds hr.continuousWithinAt.tendsto

theorem joint_integral (hp : p ∈ Ioc (0:ℝ) 1) :
    (∫ u in Ioo 0 p, score 1 t u) = displacement 1 t p := by
  have ht' : t ∈ ShapeRange := ⟨by linarith [ht.1],ht.2⟩
  let B := fun u : ℝ ↦ 21+10*|log u|
  have hb : Integrable B unitLaw :=
    (integrable_const _).add ((FKMLJoint.log_memLp.abs.integrable (by norm_num)).const_mul 10)
  have hi : Integrable (fun u ↦ B u + B (1-u)) unitLaw :=
    hb.add ((FKMLRegular.reflection.integrable_comp hb.aestronglyMeasurable).mpr hb)
  have h : Tendsto (fun a ↦ ∫ u in Ioo 0 p, score a t u)
      (𝓝[<] 1) (𝓝 (∫ u in Ioo 0 p, score 1 t u)) := by
    refine tendsto_integral_filter_of_dominated_convergence (fun u ↦ B u + B (1-u))
      (.of_forall fun a ↦ (measurable_score a t).aestronglyMeasurable) ?_
      (hi.mono_measure (Measure.restrict_mono (Ioo_subset_Ioo le_rfl hp.2) le_rfl)) ?_
    · filter_upwards [Ioo_mem_nhdsLT (by norm_num : (1/3:ℝ)<1)] with a ha
      filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
      have hu' : u ∈ Ioo (0:ℝ) 1 := ⟨hu.1,hu.2.trans_le hp.2⟩
      have hv : 1-u ∈ Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hu'.2,sub_lt_self _ hu.1⟩
      rw [Prod.norm_def]
      apply (max_le (le_add_of_nonneg_right (norm_nonneg _))
        (le_add_of_nonneg_left (norm_nonneg _))).trans
      exact add_le_add (component_bound_wide ha ht' hu') (component_bound_wide ht' ha hv)
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
    exact score_limit ht ⟨hu.1,hu.2.trans_le hp.2⟩
  apply tendsto_nhds_unique h
  have hd : Tendsto (fun a ↦ displacement a t p) (𝓝[<] 1) (𝓝 (displacement 1 t p)) := by
    have ht0 : 0 < t := by linarith [ht.1]
    rcases hp.2.eq_or_lt with he|he
    · subst p
      have hz (a : ℝ) : displacement a t 1 = 0 := by
        simp [displacement,flux,numerator,zero_rpow ht0.ne']
      rw [hz 1]
      apply tendsto_const_nhds.congr'
      filter_upwards [Ioo_mem_nhdsLT zero_lt_one] with a ha using (hz a).symm
    have hx := hp.1
    have hy := sub_pos.mpr he
    have hc : ContinuousAt (fun a ↦ displacement a t p) 1 := by
      simp only [displacement,flux,numerator,jac,sub_sub_cancel]
      fun_prop (disch := first | left; positivity | positivity)
    exact hc.continuousWithinAt.tendsto
  apply hd.congr'
  filter_upwards [Ioo_mem_nhdsLT (by norm_num : (1/3:ℝ)<1)] with a ha
  exact (score_integral_wide ha ht' hp).symm

theorem joint_mean : (∫ u, score 1 t u ∂unitLaw) = 0 := by
  have ht0 : 0 < t := by linarith [ht.1]
  rw [unitLaw,joint_integral ht ⟨one_pos,le_rfl⟩]
  simp [displacement,flux,numerator,zero_rpow ht0.ne']

private theorem separates_at_contact {r : ℝ} (hr : 0 < r) {w : ℝ × ℝ}
    (he : ∀ p ∈ Ioo (0:ℝ) 1, w.1 * flux t r p - w.2 * flux r t (1-p) = 0) : w = 0 := by
  have ht0 : 0 < t := by linarith [ht.1]
  let B := (w.1/t-w.2/r)/(t+r)
  let D := -(w.1/t)
  let E := w.2/r
  have h := singular (B := B) (D := D)
    (f := fun p : ℝ ↦ B - (1-p)^r * (B + E * log (1-p))) ⟨ht0,ht.2⟩
    (by fun_prop (disch := norm_num))
  have hh (x : ℝ) (hx : x ∈ Ioo (0:ℝ) 1) :
      B - (1-x)^r * (B + E * log (1-x)) = x^t * (B + D * log x) := by
    have hx0 := hx.1
    have hx1 := sub_pos.mpr hx.2
    have hj := he x hx
    simp only [flux,numerator,jac,sub_sub_cancel,add_comm r t,add_comm ((1-x)^(r-1))] at hj
    unfold B D E
    field_simp at hj ⊢
    linear_combination -hj
  have h1 := (div_eq_zero_iff.mp (neg_eq_zero.mp (h hh).1)).resolve_right ht0.ne'
  have h2 := (div_eq_zero_iff.mp (h hh).2.1).resolve_right (by positivity)
  rw [h1,zero_div,zero_sub,neg_eq_zero] at h2
  exact Prod.ext h1 ((div_eq_zero_iff.mp h2).resolve_right hr.ne')

theorem joint_information_pos {w : ℝ × ℝ} (hw : w ≠ 0) :
    0 < ∫ u, (w.1 * (score 1 t u).1 + w.2 * (score 1 t u).2)^2 ∂unitLaw := by
  apply lt_of_le_of_ne' (integral_nonneg fun _ ↦ sq_nonneg _)
  intro hz
  have he := (integral_eq_zero_iff_of_nonneg_ae (ae_of_all _ fun _ ↦ sq_nonneg _)
    (joint_projection_memLp ht w).integrable_sq).mp hz
  apply hw
  suffices w.swap = 0 by simpa using congrArg Prod.swap this
  apply separates_at_contact ht one_pos
  intro p hp
  have hu : 1-p ∈ Ioc (0:ℝ) 1 := ⟨sub_pos.mpr hp.2,sub_le_self _ hp.1.le⟩
  have hm : volume.restrict (Ioo 0 (1-p)) ≤ unitLaw :=
    Measure.restrict_mono (Ioo_subset_Ioo le_rfl hu.2) le_rfl
  have hi := ((joint_memLp ht).integrable one_le_two).mono_measure hm
  have h : (∫ u in Ioo 0 (1-p), w.1 * (score 1 t u).1 + w.2 * (score 1 t u).2) = 0 := by
    apply integral_eq_zero_of_ae
    filter_upwards [ae_mono hm he] with u H using sq_eq_zero_iff.mp H
  rw [integral_add (hi.fst.const_mul _) (hi.snd.const_mul _),integral_const_mul,
    integral_const_mul,← fst_integral hi,← snd_integral hi,joint_integral ht hu] at h
  simp only [displacement,sub_sub_cancel] at h
  simp only [Prod.fst_swap,Prod.snd_swap]
  linarith

end Asymptotics.FKMLContact
