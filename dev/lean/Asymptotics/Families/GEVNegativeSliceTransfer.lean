module

public import Asymptotics.Families.GEVNegativeSliceConsistency

public import Asymptotics.Inference.Variance

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.GEVRegular.Negative
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "F" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem good_inter {G H : ℕ → Set Ω}
    (hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0))
    (hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P (G n ∩ H n)ᶜ) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (by simpa using hG.add hH) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le _ _

/-- Transfer a reported coordinate slice to an affine signed slice.
The two charts must correspond on the regular sign component. -/
theorem gev_slice_transfer {p : V} (hp : p∈vectorInterior) (hzero : p 1=0)
    (s : IIDSample P (law (physicalV p))) (e : Fin 2 ↪ Fin 3)
    (A : F →L[ℝ] V) (ha : Isometry A)
    (hforward : ∀ v : F, Held.chart A p 0 v∈vectorDomain →
      gevReport (Held.chart A p 0 v) ∈ range (Held.chart (Held.includeCoordinates e)
        (gevReport p) (Held.freeTruth e (gevReport p))))
    (hback : ∀ q ∈ gevVectorDomain, -1/2<q 2 ∧ q 2<0 →
      q ∈ range (Held.chart (Held.includeCoordinates e)
        (gevReport p) (Held.freeTruth e (gevReport p))) →
      gevBack q ∈ range (Held.chart A p 0))
    (B : Matrix (Fin 2) (Fin 2) ℝ) (hB : IsUnit B)
    (hder : HasFDerivAt (fun v : F ↦ Held.freeTruth e (gevReport (Held.chart A p 0 v))) (op B) 0)
    (m : EstimatorSequence Ω F)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w, 0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s
      (fun x z ↦ gevVectorLog x (Held.chart (Held.includeCoordinates e) (gevReport p)
        (Held.freeTruth e (gevReport p)) z))
      (Held.chart (Held.includeCoordinates e) (gevReport p)
        (Held.freeTruth e (gevReport p)) ⁻¹' gevVectorDomain) m slack) :
    Consistent P m.estimate (Held.freeTruth e (gevReport p)) ∧
    Efficient P m.estimate (Held.freeTruth e (gevReport p))
      (Reparam.targetInformation B (Held.information A (Frechet.information (p 0) (p 2)))) := by
  let g := Held.chart (Held.includeCoordinates e) (gevReport p) (Held.freeTruth e (gevReport p))
  let f := Held.chart A p 0
  let proj := (Held.includeCoordinates e).adjoint
  have hproj (q : V) : proj q=Held.freeTruth e q := by
    ext j; exact Held.includeCoordinates_adjoint_apply e q j
  have hg (z : F) : proj (g z)=z := by
    rw [hproj]; ext j; exact Held.chart_free e _ z j
  have hgr {q : V} (hq : q∈range g) : g (proj q)=q := by
    obtain ⟨z,rfl⟩ := hq
    rw [hg]
  have hf (v : F) : A.adjoint (f v-p)=v := by
    have hA := A.isometry_iff_adjoint_comp_self.mp ha
    simp only [f,Held.chart,sub_zero,add_sub_cancel_left]
    exact DFunLike.congr_fun hA v
  let M : EstimatorSequence Ω V := ⟨fun n w ↦ g (m.estimate n w),
    fun n ↦ (show Continuous g by unfold g Held.chart; fun_prop).measurable.comp (m.measurable_estimate n)⟩
  have hM : Frechet.ExtendedNearMaximizes s gevVectorLog (gevVectorDomain ∩ range g) M slack := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw hgood ↦ by
      apply hw
      refine ⟨⟨hgood.1,⟨_,rfl⟩⟩,?_⟩
      intro q hq
      obtain ⟨z,rfl⟩ := hq.2
      exact hgood.2 z hq.1)
  have hgt : g (Held.freeTruth e (gevReport p))=gevReport p := by simp [g,Held.chart]
  have hpD := vectorInterior_subset hp
  have hC := gev_slice_consistent_near hp hzero s M slack hs0 hs (gevVectorDomain ∩ range g)
    (fun q hq ↦ hq.1) ⟨gevReport_mem hpD,⟨_,hgt⟩⟩ hM
  have hcons : Consistent P m.estimate (Held.freeTruth e (gevReport p)) := by
    have H := consistent_map hC proj.continuous.continuousAt
    change Consistent P (fun n w ↦ proj (g (m.estimate n w))) (proj (gevReport p)) at H
    simpa only [hg,hproj] using H
  have hξ : (gevReport p) 2≠0 := inv_ne_zero (by linarith [hp.1])
  let S (n : ℕ) : Set Ω := {w | -1/2<(M.estimate n w) 2 ∧ (M.estimate n w) 2<0}
  have hneg : (gevReport p) 2<0 := inv_lt_zero.mpr (by linarith [hp.1])
  have hξ' : -1/2<(gevReport p) 2 := by change -1/2<(p 0)⁻¹; linarith [neg_tilt_threshold hp.1]
  let r := min (-(gevReport p) 2) ((gevReport p) 2+1/2)
  have hr : 0<r := lt_min (neg_pos.mpr hneg) (by linarith)
  have hS : Tendsto (fun n ↦ P (S n)ᶜ) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      ((tendstoInMeasure_iff_dist.mp hC) r hr) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw ↦ by
      change r≤dist (M.estimate n w) (gevReport p)
      rw [dist_eq_norm]
      have he := PiLp.norm_apply_le (M.estimate n w-gevReport p) (2:Fin 3)
      change |(M.estimate n w) 2-(gevReport p) 2|≤_ at he
      apply le_trans _ he
      by_cases h : (M.estimate n w) 2<0
      · have hh : (M.estimate n w) 2≤ -1/2 := le_of_not_gt (fun h' ↦ hw ⟨h',h⟩)
        exact (min_le_right _ _).trans (by rw [abs_of_nonpos (by linarith)]; linarith)
      · exact (min_le_left _ _).trans (by rw [abs_of_nonneg (by linarith [le_of_not_gt h])]; linarith [le_of_not_gt h]))

  let back (q : V) : F := A.adjoint (gevBack q-p)
  let mF : EstimatorSequence Ω F := ⟨fun n w ↦ back (M.estimate n w),
    fun n ↦ (A.adjoint.continuous.measurable.comp (measurable_gevBack.sub_const p)).comp (M.measurable_estimate n)⟩
  have hbackC : ContinuousAt back (gevReport p) := A.adjoint.continuous.continuousAt.comp
    ((gevBack_continuousAt hξ).sub continuousAt_const)
  have hbackt : back (gevReport p)=0 := by
    unfold back
    have hP := gevBack_report hpD
    simp [hP]
  have hconsF : Consistent P mF.estimate 0 := by
    have H := consistent_map hC hbackC
    change TendstoInMeasure P (fun n w ↦ back (M.estimate n w)) atTop (fun _ ↦ (0:F))
    simpa only [hbackt] using H
  let T (n : ℕ) : Set Ω := {w | M.estimate n w∈gevVectorDomain ∩ range g ∧
    ∀ q∈gevVectorDomain ∩ range g,
      (∑ i∈Finset.range n,gevVectorLog (s.obs i w) q)≤
      (∑ i∈Finset.range n,gevVectorLog (s.obs i w) (M.estimate n w))+(slack n w:EReal)}
  have hT : Tendsto (fun n ↦ P (T n)ᶜ) atTop (𝓝 0) := hM
  have heq (n : ℕ) (w : Ω) (hw : w∈T n∩S n) : f (mF.estimate n w)=gevBack (M.estimate n w) := by
    obtain ⟨z,hz⟩ := hback _ hw.1.1.1 hw.2 hw.1.1.2
    change f (back (M.estimate n w))=_
    unfold back
    rw [← hz]
    exact congrArg f (hf z)
  have hmf : Frechet.ExtendedNearMaximizes s (fun x z ↦ VLogE x (f z))
      (f ⁻¹' vectorDomain) mF slack := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (good_inter hT hS) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw hgood ↦ by
      have he := heq n w hgood
      have hmem : f (mF.estimate n w)∈vectorDomain := by
        rw [he]
        exact gevBack_mem hgood.1.1.1 hgood.2.2 hgood.2.1
      apply hw
      refine ⟨hmem,?_⟩
      intro z hz
      have hzD : f z∈vectorDomain := hz
      have hcomp := hgood.1.2 (gevReport (f z)) ⟨gevReport_mem hzD,hforward z hzD⟩
      have hrep : gevReport (f (mF.estimate n w))=M.estimate n w := by
        rw [he]
        exact gevReport_back hgood.2.2.ne
      rw [← hrep] at hcomp
      simp_rw [gevVectorLog_report hzD,gevVectorLog_report hmem] at hcomp
      exact hcomp)
  have hlim := slice_mle_limit_near_of_consistent hp hzero s A ha 0 mF slack hs0 hs hconsF hmf
  let φ (v : F) := Held.freeTruth e (gevReport (f v))
  have hφ : Measurable φ := by
    have h : φ=proj ∘ gevReport ∘ f := by funext v; exact (hproj _).symm
    rw [h]
    exact proj.continuous.measurable.comp (measurable_gevReport.comp
      (show Continuous f by unfold f Held.chart; fun_prop).measurable)
  have hφt : φ 0=Held.freeTruth e (gevReport p) := by simp [φ,f,Held.chart]
  have hE := Reparam.efficient_map (m:=mF) hder hφ hB hlim.2
  change Efficient P (fun n ↦ φ ∘ mF.estimate n) (φ 0) _ at hE
  rw [hφt] at hE
  refine ⟨hcons,hE.1,?_⟩
  apply limit_of_sub_tendstoInMeasure hE.2 (fun n ↦ (((m.measurable_estimate n).sub_const
    (Held.freeTruth e (gevReport p))).const_smul (Real.sqrt (n:ℝ))).aemeasurable)
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (good_inter hT hS) (Eventually.of_forall fun _ ↦ bot_le)
  exact Eventually.of_forall fun n ↦ measure_mono (fun w hw hgood ↦ by
    have hz : φ (mF.estimate n w)=m.estimate n w := by
      unfold φ
      rw [heq n w hgood,gevReport_back hgood.2.2.ne,← hproj,hg]
    have hw' : ε≤‖rootNError m.estimate (Held.freeTruth e (gevReport p)) n w -
      rootNError (fun n ↦ φ ∘ mF.estimate n) (Held.freeTruth e (gevReport p)) n w - 0‖ := hw
    simp [rootNError,Function.comp_def,hz,hε.not_ge] at hw')

end Asymptotics.GEVRegular.Negative
end
