module

public import Asymptotics.Families.GEVPositiveLimit

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.Frechet

local notation "V" => EuclideanSpace ℝ (Fin 3)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem good_inter {G H : ℕ → Set Ω}
    (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (G n ∩ H n)ᶜ) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hG.add hH) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le (μ:=P) _ _

/-- Positive shape GEV, with all three reported coordinates free and
competitors allowed *all* shapes in the library domain. -/
theorem gev_positive_mle_limit_near {p : V} (hp : p∈vectorInterior)
    (s : IIDSample P (law (physicalV p))) (m : EstimatorSequence Ω V)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : ExtendedNearMaximizes s gevVectorLog gevVectorDomain m slack) :
    Consistent P m.estimate (gevReport p) ∧ Efficient P m.estimate (gevReport p)
      (Reparam.targetInformation (gevJacobian p) (information (p 0) (p 2))) := by
  have hpD := vectorInterior_subset hp
  let C := extendedMeanGap s (truthLog (physicalV p)) gevVectorLog
  let F (n : ℕ) : Set Ω := {w | m.estimate n w∈gevVectorDomain ∧
    ∀ q∈gevVectorDomain,
      (∑ i∈Finset.range n,gevVectorLog (s.obs i w) q)≤
      (∑ i∈Finset.range n,gevVectorLog (s.obs i w) (m.estimate n w))+(slack n w:EReal)}
  have hF : Tendsto (fun n ↦ P (F n)ᶜ) atTop (𝓝 0) := hm
  let T : Set Ω := {w | ∀ i : ℕ, p 1<s.obs i w}
  have hT : Tendsto (fun _ : ℕ ↦ P Tᶜ) atTop (𝓝 0) := by
    rw [show P Tᶜ=0 from mem_ae_iff.mp (all_above_truth_ae p s)]
    exact tendsto_const_nhds
  have hcons : Consistent P m.estimate (gevReport p) := by
    apply consistent_of_positive_excludes m (K:=gevVectorDomain) (C:=C)
      (domain:=gevVectorDomain) (slack:=slack) ?_ ?_ hs ?_
    · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
      intro n w hw q hq
      exact False.elim (hq.2 hq.1)
    · exact fun ε hε ↦ gev_vector_full_excludes hpD s hε
    · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
        (good_inter hF hT) (Eventually.of_forall fun _ ↦ bot_le)
      filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      apply measure_mono
      intro w hw hgood
      have hfit := hgood.1
      have hobs := hgood.2
      have he := hfit.2 (gevReport p) (gevReport_mem hpD)
      have hsum : (∑ i∈Finset.range n,gevVectorLog (s.obs i w) (gevReport p)) =
          ((∑ i∈Finset.range n,truthLog (physicalV p) (s.obs i w)):ℝ) := by
        rw [coe_sum_ereal]
        apply Finset.sum_congr rfl
        intro i hi
        rw [gevVectorLog_report hpD]
        exact truthLog_eq (physicalV_mem.mpr hpD) (hobs i)
      change (∑ i∈Finset.range n,gevVectorLog (s.obs i w) (gevReport p))≤_ at he
      rw [hsum] at he
      apply hw
      refine ⟨hfit.1,?_⟩
      apply extendedMeanGap_le_of_competitive s hn (hs0 n w)
      apply he.trans
      apply add_le_add_right
      apply EReal.coe_le_coe_iff.mpr
      have hnR : (1:ℝ)≤n := by exact_mod_cast hn
      nlinarith [mul_nonneg (sub_nonneg.mpr hnR) (hs0 n w)]
  let H (n : ℕ) : Set Ω := {w | 0<(m.estimate n w) 2}
  have hξ : 0<(gevReport p) 2 := inv_pos.mpr (zero_lt_one.trans hp.1)
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      ((tendstoInMeasure_iff_dist.mp hcons) ((gevReport p) 2) hξ)
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw ↦ by
      have hh : (m.estimate n w) 2≤0 := le_of_not_gt hw
      change (gevReport p) 2≤dist (m.estimate n w) (gevReport p)
      rw [dist_eq_norm]
      have he := PiLp.norm_apply_le (m.estimate n w-gevReport p) (2:Fin 3)
      change |(m.estimate n w) 2-(gevReport p) 2|≤_ at he
      exact (show (gevReport p) 2≤|(m.estimate n w) 2-(gevReport p) 2| by
        rw [abs_of_nonpos (by linarith)]; linarith).trans he)
  let mF : EstimatorSequence Ω V := ⟨fun n w ↦ gevBack (m.estimate n w),
    fun n ↦ measurable_gevBack.comp (m.measurable_estimate n)⟩
  have hmf : ExtendedNearMaximizes s VLogE vectorDomain mF slack := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (good_inter hF hH) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw hgood ↦ by
      have hf := hgood.1
      have hshape := hgood.2
      have hmem := gevBack_mem hf.1 hshape
      apply hw
      refine ⟨hmem,?_⟩
      intro q hq
      have hcomp := hf.2 (gevReport q) (gevReport_mem hq)
      change (∑ i∈Finset.range n,gevVectorLog (s.obs i w) (gevReport q))≤
        (∑ i∈Finset.range n,gevVectorLog (s.obs i w) (m.estimate n w))+(slack n w:EReal) at hcomp
      rw [← gevReport_back hf.1 hshape] at hcomp
      simp_rw [gevVectorLog_report hq,gevVectorLog_report hmem] at hcomp
      exact hcomp)
  have hlim := mle_limit_near hp s mF slack hs0 hs hmf
  have he := Reparam.efficient_map (m:=mF) (gevReport_derivative hpD)
    measurable_gevReport (gevJacobian_isUnit hpD) hlim.2
  refine ⟨hcons,he.1,?_⟩
  apply limit_of_sub_tendstoInMeasure he.2 (fun n ↦ (((m.measurable_estimate n).sub_const
    (gevReport p)).const_smul (Real.sqrt (n:ℝ))).aemeasurable)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (good_inter hF hH) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ measure_mono (fun w hw hgood ↦ by
    have h := gevReport_back hgood.1.1 hgood.2
    have hz : gevReport (mF.estimate n w)=m.estimate n w := h
    have hw' : ε≤‖rootNError m.estimate (gevReport p) n w -
      rootNError (fun n ↦ gevReport ∘ mF.estimate n) (gevReport p) n w - 0‖ := hw
    simp [rootNError,Function.comp_def,hz,hε.not_ge] at hw')

end Asymptotics.Frechet
end
