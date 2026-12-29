module

public import Asymptotics.Families.FKMLContactFreeCenter
public import Asymptotics.Families.FKMLJointPopulation
import all Asymptotics.Families.FKMLJointDerivative
import all Asymptotics.Families.FKMLJointScore
import Mathlib.Tactic

set_option linter.style.header false

/-! # Fixed-endpoint information at a free FKML contact, issue #142

Interior probability derivatives extend continuously to shape one.
The square logarithmic envelope for the Jacobian also dominates the
outer product, so the information identity passes to this endpoint.
-/

public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint
namespace Asymptotics.FKMLContact

variable {a b t p : ℝ} {v : Pair}

theorem raw_smooth (ha : 0 < a) (hb : 0 < b) (hp : p ∈ Ioo (0:ℝ) 1) :
    ContDiffAt ℝ 1 raw ((a,b),p) := by
  have hp0 := hp.1
  have hq := sub_pos.mpr hp.2
  unfold raw score component numerator FKMLFractionalDensity.score
  fun_prop (disch := simp only [sub_sub_cancel]; positivity)

theorem cont_H (ha : 0 < a) (hb : 0 < b) (hp : p ∈ Ioo (0:ℝ) 1) (v : Pair) :
    ContinuousAt (fun x : Pair × ℝ ↦ H x.1.1 x.1.2 x.2 v) ((a,b),p) := by
  have hp0 := hp.1
  have hq := sub_pos.mpr hp.2
  apply ((raw_smooth ha hb hp).continuousAt_fderiv one_ne_zero).clm_apply
    (g := fun x : Pair × ℝ ↦ (v,project v (displacement x.1.1 x.1.2 x.2)))
  apply ContDiffAt.continuousAt (𝕜 := ℝ) (n := 1)
  unfold project displacement flux numerator jac
  fun_prop (disch := simp only [sub_sub_cancel]; positivity)

private theorem approach (t p : ℝ) :
    Tendsto (fun a ↦ ((a,t),p)) (𝓝[<] 1) (𝓝 (((1:ℝ),t),p)) :=
  (show ContinuousAt (fun a : ℝ ↦ ((a,t),p)) 1 by fun_prop).continuousWithinAt.tendsto

private theorem shape_left : ∀ᶠ a in 𝓝[<] (1:ℝ), a ∈ ShapeRange :=
  Ioo_mem_nhdsLT (by norm_num : (1/3:ℝ)<1)

theorem H_le (ha : a ∈ Ioc (1/3:ℝ) 1) (ht : t ∈ ShapeRange)
    (hp : p ∈ Ioo (0:ℝ) 1) (hv : ‖v‖ ≤ 1) :
    ‖H a t p v‖ ≤ 50000 * L p ^ 2 := by
  rcases ha.2.eq_or_lt with h|h
  · subst a
    apply le_of_tendsto (((cont_H one_pos (by linarith [ht.1] : 0 < t) hp v).tendsto.comp
      (approach t p)).norm)
    filter_upwards [shape_left] with a ha using bounds.H_le ha ht hp hv
  exact bounds.H_le ⟨ha.1,h⟩ ht hp hv

private theorem shape_interior (ht : t ∈ Ico (1/2:ℝ) 1) : t ∈ ShapeRange :=
  ⟨by linarith [ht.1],ht.2⟩

theorem integrable_H (ht : t ∈ Ico (1/2:ℝ) 1) (hv : ‖v‖ ≤ 1) :
    Integrable (fun p ↦ H 1 t p v) unitLaw := by
  have hc : ContinuousOn (fun p ↦ H 1 t p v) (Ioo (0:ℝ) 1) := by
    intro p hp
    exact ((cont_H one_pos (by linarith [ht.1] : 0 < t) hp v).comp
      (f := fun p ↦ (((1:ℝ),t),p)) (by fun_prop)).continuousWithinAt
  apply (L_integrable.const_mul 50000).mono' (hc.aestronglyMeasurable measurableSet_Ioo)
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  exact H_le ⟨by norm_num,le_rfl⟩ (shape_interior ht) hp hv

theorem contact_score_limit (ht : 0 < t) (hp : p ∈ Ioo (0:ℝ) 1) :
    Tendsto (fun a ↦ score a t p) (𝓝[<] 1) (𝓝 (score 1 t p)) :=
  (raw_smooth one_pos ht hp).continuousAt.tendsto.comp (approach t p)

private theorem outer_bound {w : Pair} (hv : ‖v‖ ≤ 1) (hw : ‖w‖ ≤ 21 * L p) :
    ‖project v w • w‖ ≤ 882 * L p ^ 2 := by
  rw [norm_smul,Real.norm_eq_abs]
  have hw' := hw
  rw [Prod.norm_def,max_le_iff,norm_eq_abs,norm_eq_abs] at hv hw'
  have h : |project v w| ≤ 42 * L p := by
    refine (abs_add_le _ _).trans ?_
    rw [abs_mul,abs_mul]
    linarith [mul_le_of_le_one_left (abs_nonneg w.1) hv.1,
      mul_le_of_le_one_left (abs_nonneg w.2) hv.2,hw'.1,hw'.2]
  exact (mul_le_mul h hw (norm_nonneg _) ((abs_nonneg _).trans h)).trans_eq (by ring)

theorem population (ht : t ∈ Ico (1/2:ℝ) 1) (hv : ‖v‖ ≤ 1) :
    (∫ p, H 1 t p v ∂unitLaw) = -(∫ p, project v (score 1 t p) • score 1 t p ∂unitLaw) := by
  have ht' := shape_interior ht
  have ht0 : 0 < t := by linarith [ht.1]
  have hh : Tendsto (fun a ↦ ∫ p, H a t p v ∂unitLaw) (𝓝[<] 1)
      (𝓝 (∫ p, H 1 t p v ∂unitLaw)) := by
    refine tendsto_integral_filter_of_dominated_convergence (fun p ↦ 50000 * L p ^ 2)
      ?_ ?_ (L_integrable.const_mul 50000) ?_
    · filter_upwards [shape_left] with a ha using (bounds.integrable_H ha ht' hv).1
    · filter_upwards [shape_left] with a ha
      filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp using bounds.H_le ha ht' hp hv
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
    exact (cont_H one_pos ht0 hp v).tendsto.comp (approach t p)
  have ho : Tendsto (fun a ↦ ∫ p, project v (score a t p) • score a t p ∂unitLaw) (𝓝[<] 1)
      (𝓝 (∫ p, project v (score 1 t p) • score 1 t p ∂unitLaw)) := by
    refine tendsto_integral_filter_of_dominated_convergence (fun p ↦ 882 * L p ^ 2)
      ?_ ?_ (L_integrable.const_mul 882) ?_
    · filter_upwards [shape_left] with a ha using (outer_integrable ha ht' v).1
    · filter_upwards [shape_left] with a ha
      filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
      exact outer_bound hv (score_le ha ht' hp)
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
    exact (show Continuous (fun w ↦ project v w • w) by unfold project; fun_prop
      ).continuousAt.tendsto.comp (contact_score_limit ht0 hp)
  apply tendsto_nhds_unique hh
  apply ho.neg.congr'
  filter_upwards [shape_left] with a ha using (FKMLJoint.population ha ht' hv).symm

private theorem contact_L_memLp : MemLp L 2 unitLaw :=
  (memLp_two_iff_integrable_sq (show Measurable L by unfold L; fun_prop).aestronglyMeasurable
    ).mpr L_integrable

theorem contact_score_memLp (ht : t ∈ Ico (1/2:ℝ) 1) : MemLp (score 1 t) 2 unitLaw := by
  have hm := contact_L_memLp
  apply (hm.const_mul 21).mono' (measurable_score 1 t).aestronglyMeasurable
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  apply le_of_tendsto (contact_score_limit (by linarith [ht.1] : 0 < t) hp).norm
  filter_upwards [shape_left] with a ha using score_le ha (shape_interior ht) hp

theorem contact_score_mean (ht : t ∈ Ico (1/2:ℝ) 1) : (∫ p, score 1 t p ∂unitLaw) = 0 := by
  have ht' := shape_interior ht
  have hm := contact_L_memLp
  have hs : Tendsto (fun a ↦ ∫ p, score a t p ∂unitLaw) (𝓝[<] 1)
      (𝓝 (∫ p, score 1 t p ∂unitLaw)) := by
    refine tendsto_integral_filter_of_dominated_convergence (fun p ↦ 21 * L p)
      (.of_forall fun a ↦ (measurable_score a t).aestronglyMeasurable) ?_
      ((hm.integrable (by norm_num)).const_mul 21) ?_
    · filter_upwards [shape_left] with a ha
      filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp using score_le ha ht' hp
    filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
    exact contact_score_limit (by linarith [ht.1]) hp
  apply tendsto_nhds_unique hs
  apply tendsto_const_nhds.congr'
  filter_upwards [shape_left] with a ha using (score_mean_wide ha ht').symm

theorem contact_outer_integrable (ht : t ∈ Ico (1/2:ℝ) 1) (v : Pair) :
    Integrable (fun p ↦ project v (score 1 t p) • score 1 t p) unitLaw := by
  rw [← memLp_one_iff_integrable]
  have hs := contact_score_memLp ht
  exact ((hs.fst.const_mul v.1).add (hs.snd.const_mul v.2)).smul hs

theorem contact_H_fst (ht : t ∈ Ico (1/2:ℝ) 1) :
    (∫ p, (H 1 t p (1,0)).1 ∂unitLaw) = -(∫ p, J t p ^ 2 ∂unitLaw) := by
  have hv : ‖((1,0) : Pair)‖ ≤ 1 := by simp [Prod.norm_def]
  rw [← fst_integral (integrable_H ht hv),population ht hv,Prod.fst_neg,
    fst_integral (contact_outer_integrable ht (1,0))]
  congr 1
  apply integral_congr_ae
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  simp [project,score,J_component (by linarith [ht.1] : 0 < t) hp,sq]

theorem contact_mean_info (ht : t ∈ Ico (1/2:ℝ) 1) (v : Pair) (hv : ‖v‖ ≤ 1) :
    vec (∫ p, H 1 t p v ∂unitLaw) = -Matrix.toEuclideanCLM (𝕜 := ℝ) (info 1 t) (vec v) := by
  have hs := contact_score_memLp ht
  have hi := hs.integrable (by norm_num)
  have hm (i : Fin 2) : MemLp (fun p ↦ central 1 t p i) 2 unitLaw := by
    fin_cases i
    · exact (ContinuousLinearMap.fst ℝ ℝ ℝ).comp_memLp' hs
    · exact (ContinuousLinearMap.snd ℝ ℝ ℝ).comp_memLp' hs
  have hz (i : Fin 2) : (∫ p, central 1 t p i ∂unitLaw) = 0 := by
    fin_cases i
    · exact (fst_integral hi).symm.trans (congrArg Prod.fst (contact_score_mean ht))
    · exact (snd_integral hi).symm.trans (congrArg Prod.snd (contact_score_mean ht))
  have he (i j : Fin 2) :
      info 1 t i j = ∫ p, central 1 t p i * central 1 t p j ∂unitLaw := by
    unfold info scoreCovariance
    rw [covariance_eq_sub (hm i) (hm j),hz i,zero_mul,sub_zero]
    rfl
  rw [population ht hv]
  ext i
  have ho := contact_outer_integrable ht v
  have hc : vec (∫ p, project v (score 1 t p) • score 1 t p ∂unitLaw) i =
      ∫ p, project v (score 1 t p) * central 1 t p i ∂unitLaw := by
    fin_cases i
    · exact fst_integral ho
    · exact snd_integral ho
  have hneg (x : Pair) : vec (-x) i = -vec x i := by fin_cases i <;> rfl
  rw [hneg,hc]
  change -_ = -((info 1 t).mulVec (vec v) i)
  congr 1
  have hi2 (j : Fin 2) : Integrable (fun p ↦ central 1 t p i * central 1 t p j * vec v j)
      unitLaw := ((hm i).integrable_mul (hm j)).mul_const _
  rw [Matrix.mulVec,dotProduct,Fin.sum_univ_two,he,he,← integral_mul_const,← integral_mul_const,
    ← integral_add (hi2 0) (hi2 1)]
  refine integral_congr_ae (ae_of_all _ fun p ↦ ?_)
  change (v.1 * (score 1 t p).1 + v.2 * (score 1 t p).2) * central 1 t p i =
    central 1 t p i * (score 1 t p).1 * v.1 + central 1 t p i * (score 1 t p).2 * v.2
  ring

end Asymptotics.FKMLContact
