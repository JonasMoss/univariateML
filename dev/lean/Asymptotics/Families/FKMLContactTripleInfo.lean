module

public import Asymptotics.Families.FKMLContactGapTripleMoments
import Mathlib.Tactic

set_option linter.style.header false

/-! # Positive information for FKML scale and opposite shape at fixed contact

Issue #142. At the contact the scale score equals −1 and the shape
score vanishes. Continuity there isolates the scale coefficient in any
almost surely zero projection. The scalar shape information then
isolates the other coefficient.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Triple

variable {t : ℝ} (ht : t ∈ Ico (-1:ℝ) (1/2))

private theorem anchored_cont (t : ℝ) : ContinuousAt (anchoredScore t) 0 := by
  have hh : ContinuousAt (tail t) (1-0) := (tail_deriv t (by norm_num)).continuousAt
  have hc : ContinuousAt (fun x : ℝ ↦ tail t (1-x)) 0 :=
    hh.comp (show ContinuousAt (fun x : ℝ ↦ 1-x) 0 by fun_prop)
  rw [funext (anchoredScore_eq t)]
  simp only [contribution,sub_self,rpow_zero]
  fun_prop (disch := norm_num)

private theorem shape_cont (t : ℝ) : ContinuousAt (rightScore 1 t) 0 := by
  have hv : ContinuousAt (velocity t) 1 :=
    (velocity_deriv ⟨one_pos,le_rfl⟩ t).continuousAt
  have he : leftScore t 1 = fun x ↦ x^(t-1)*log x*(-(x^(t-1)+1)⁻¹) -
      velocity t x * ((1-t)*x^(t-2)/(x^(t-1)+1)^2) := by
    funext x
    simp [leftScore,displacement,locationScore,contribution,sub_eq_add_neg]
  have hc : ContinuousAt (leftScore t 1) 1 := by
    rw [he]
    fun_prop (disch := norm_num)
  exact (show ContinuousAt (leftScore t 1) (1-0) by simpa using hc).comp
    (show ContinuousAt (fun x : ℝ ↦ 1-x) 0 by fun_prop)

private theorem value_zero {f : ℝ → ℝ} (hc : ContinuousAt f 0)
    (hf : ∀ᵐ u ∂unitLaw, f u = 0) : f 0 = 0 := by
  by_contra hn
  obtain ⟨δ,hδ,h⟩ := Metric.eventually_nhds_iff.mp (hc.eventually (eventually_ne_nhds hn))
  have h0 : volume (Ioo (0:ℝ) (min 1 δ)) = 0 := by
    apply measure_mono_null _ (show volume ({u | ¬ f u = 0} ∩ Ioo 0 1) = 0 by
      simpa only [unitLaw,Measure.restrict_apply' measurableSet_Ioo] using ae_iff.mp hf)
    intro u hu
    obtain ⟨hu1,huδ⟩ := lt_min_iff.mp hu.2
    exact ⟨h (by rwa [Real.dist_eq,sub_zero,abs_of_pos hu.1]),hu.1,hu1⟩
  rw [Real.volume_Ioo,sub_zero] at h0
  exact (ENNReal.ofReal_pos.mpr (lt_min one_pos hδ)).ne' h0

include ht in
theorem pair_rank (v : V) (h : ∀ᵐ u ∂unitLaw, ⟪pairScore t u,v⟫ = 0) : v = 0 := by
  let f := fun u ↦ anchoredScore t u * v 0 + rightScore 1 t u * v 1
  have hf : ∀ᵐ u ∂unitLaw, f u = 0 := by
    filter_upwards [h] with u hu
    simpa only [pair_inner,f] using hu
  have hc : ContinuousAt f 0 :=
    ((anchored_cont t).mul continuousAt_const).add ((shape_cont t).mul continuousAt_const)
  have h0 : v 0 = 0 := by
    simpa [f,anchoredScore_eq,tail,rightScore,leftScore,velocity] using value_zero hc hf
  have h1 : v 1 = 0 := by
    by_contra hn
    apply (rightScore_contact_pos ht.2).ne'
    apply integral_eq_zero_of_ae
    filter_upwards [hf] with u hu
    simp only [f,h0,mul_zero,zero_add] at hu
    rw [(mul_eq_zero.mp hu).resolve_right hn]
    norm_num
  ext i
  fin_cases i
  · exact h0
  · exact h1

include ht in
theorem moments : ScoreMoments unitLaw (pairScore t) (info t) :=
  ScoreMoments.of_projections (pair_measurable t) (pair_inner_memLp ht)
    (pair_inner_mean ht) (pair_rank ht)

include ht in
theorem info_pos : (info t).PosDef := (moments ht).posDef

include ht in
theorem info_det_pos : 0 < (info t).det := (info_pos ht).det_pos

end Asymptotics.FKMLContact.Triple
