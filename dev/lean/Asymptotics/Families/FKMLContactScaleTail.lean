module

public import Asymptotics.Families.FKMLContactScaleMean
public import Asymptotics.Families.FKMLRegularTail
public import Asymptotics.Face.BoundProbability
import Mathlib.Tactic

set_option linter.style.header false

/-! # Empirical sign of the one-contact scale score

Issue #142. A fixed central interval suffices for all fitted probabilities
satisfying the complementary probability bound and the core approximation.
-/

public section
noncomputable section
open Real MeasureTheory Set Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem negative_sum (s : IIDSample P unitLaw) {f : ℝ → ℝ}
    (hi : Integrable f unitLaw) (hn : (∫ u, f u ∂unitLaw) < -(1/8)) :
    ∀ᶠ i in highProbability P, ∑ j ∈ Finset.range i.1, f (s.obs j i.2) < 0 := by
  let g := hi.aemeasurable.mk f
  have he : f =ᵐ[unitLaw] g := hi.aemeasurable.ae_eq_mk
  have ho : ∀ᶠ i in highProbability P, ∀ j, f (s.obs j i.2) = g (s.obs j i.2) := by
    apply highProbability_of_ae
    filter_upwards with n
    refine ae_all_iff.mpr fun j ↦ ae_of_ae_map (s.law j).aemeasurable
      (p:=fun u ↦ f u = g u) ?_
    rwa [(s.law j).map_eq]
  rw [integral_congr_ae he] at hn
  filter_upwards [ho,s.empiricalMean_highProbability hi.aemeasurable.measurable_mk
    (hi.congr he) (by norm_num : (0:ℝ) < 1/8)] with i hi' h
  have hu : empiricalMean s g i.1 i.2 < 0 := by linarith [(abs_lt.mp h).2]
  simp_rw [hi']
  by_contra! hsum
  rw [empiricalMean,smul_eq_mul] at hu
  exact hu.not_ge (mul_nonneg (by positivity) hsum)

theorem scale_tail (s : IIDSample P unitLaw) {r : ℝ} (hr : r ∈ Ico (-1:ℝ) 1) :
    ∃ d : ℝ, 0 < d ∧ d < 1/2 ∧ ∀ᶠ i in highProbability P, ∀ v : ℕ → ℝ,
      (∀ j < i.1, let u := s.obs j i.2
                  u ∈ Ioo (0:ℝ) 1 ∧ v j ∈ Ioo (0:ℝ) 1 ∧ (1/2:ℝ)*(1-u) ≤ 1-v j ∧
                  (u ∈ core d → |scaleScore 1 r (v j) - scaleScore 1 r u| < 1/8)) →
      ∑ j ∈ Finset.range i.1, scaleScore 1 r (v j) < 0 := by
  obtain ⟨H,hH,hb⟩ := scale_envelope hr.2 (by norm_num : (0:ℝ)<1/2)
  have hs := scale_integrable hr
  let B := fun u ↦ H u + |scaleScore 1 r u|
  have hi : Integrable B unitLaw := hH.add hs.abs
  obtain ⟨d,hd,hd',ht⟩ := outside_small hi (by norm_num : (0:ℝ)<1/8)
  refine ⟨d,hd,hd',?_⟩
  let f := fun u ↦ scaleScore 1 r u + outside d B u + 1/8
  have ho : Integrable (outside d B) unitLaw := hi.indicator measurableSet_Icc.compl
  have hf : Integrable f unitLaw := (hs.add ho).add (integrable_const _)
  have hn : (∫ u, f u ∂unitLaw) < -(1/8) := by
    unfold f
    have ha : Integrable (fun u ↦ scaleScore 1 r u + outside d B u) unitLaw := hs.add ho
    rw [integral_add ha (integrable_const _),integral_add hs ho,scale_mean hr]
    simp only [integral_const,probReal_univ,one_smul]
    linarith
  filter_upwards [negative_sum s hf hn] with i h v hv
  refine lt_of_le_of_lt (Finset.sum_le_sum ?_) h
  intro j hj
  obtain ⟨hu,hv',hc,he⟩ := hv j (Finset.mem_range.mp hj)
  by_cases hx : s.obs j i.2 ∈ core d
  · simp only [f,outside,indicator_of_notMem (notMem_compl_iff.mpr hx),add_zero]
    linarith [(abs_lt.mp (he hx)).2]
  simp only [f,outside,indicator_of_mem (mem_compl hx),B]
  have ha := hb _ hu _ hv' r ⟨hr.1,le_rfl⟩ hc
  linarith [le_abs_self (scaleScore 1 r (v j)),neg_le_abs (scaleScore 1 r (s.obs j i.2))]

end Asymptotics.FKMLContact
