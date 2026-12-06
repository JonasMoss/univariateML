module
public import Asymptotics.Families.LeftLayerSmallSplice

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftLayerSmallJoint
open Twopiece4GedRaceConvergence Twopiece4GedPathLaw Twopiece4UniformSoftmin
open LeftGammaJointRace LeftLayerRace LeftLayerSmallSplice LeftLayerJoint
theorem splice_joint_of {E : Type*} [NormedAddCommGroup E] [SecondCountableTopology E]
    [MeasurableSpace E] [BorelSpace E] (F : ℕ→(ℕ→ℝ)→E) (G : (ℕ→ℝ)→E)
    (hF : ∀ n,Measurable (F n)) (hG : Measurable G)
    (B : ℕ→(ℕ→ℝ)→ℝ) (hBm : ∀ n,Measurable (B n))
    (hCLT : TendstoInDistribution B atTop id (fun _ ↦ stdExpSpace) (gaussianReal 0 1))
    (hBconv : ∀ᵐ w ∂stdExpSpace,Tendsto (fun n ↦ B n (smallSplice n w)-B n (odd w)) atTop (𝓝 0))
    (hconv : ∀ᵐ w ∂stdExpSpace,Tendsto (fun n ↦ F n (smallSplice n w)) atTop (𝓝 (G (even w)))) :
    TendstoInDistribution (fun n w ↦ (F n (smallSplice n w),B n (smallSplice n w)))
      atTop (fun z : (ℕ→ℝ)×ℝ ↦ (G z.1,z.2)) (fun _ ↦ stdExpSpace) LeftLayerJoint.jointLaw := by
  let A (w : ℕ→ℝ) := G (even w)
  let D (n : ℕ) (w : ℕ→ℝ) := B n (odd w)
  have hA : Measurable A := hG.comp even_meas
  have hB (n : ℕ) : Measurable (D n) := (hBm n).comp odd_meas
  have hAB (n : ℕ) : stdExpSpace.map (fun w ↦ (A w,D n w))=
      (stdExpSpace.map G).prod (stdExpSpace.map (B n)) := by
    change stdExpSpace.map ((Prod.map G (B n)) ∘ (fun w ↦ (even w,odd w)))=_
    rw [← Measure.map_map (hG.prodMap (hBm n)) (even_meas.prodMk odd_meas),
      even_odd_law,← Measure.map_prod_map _ _ hG (hBm n)]
  let target (z : (ℕ→ℝ)×ℝ) := (G z.1,z.2)
  have htarget := (hG.comp measurable_fst).prodMk (measurable_snd : Measurable (Prod.snd : (ℕ→ℝ)×ℝ→ℝ))
  have hT : LeftLayerJoint.jointLaw.map target=(stdExpSpace.map G).prod (gaussianReal 0 1) := by
    unfold LeftLayerJoint.jointLaw target
    change (stdExpSpace.prod (gaussianReal 0 1)).map (Prod.map G id)=_
    rw [← Measure.map_prod_map _ _ hG measurable_id,Measure.map_id]
  have hlim : TendstoInDistribution (fun n w ↦ (A w,D n w)) atTop target
      (fun _ ↦ stdExpSpace) LeftLayerJoint.jointLaw := by
    refine ⟨fun n ↦ (hA.prodMk (hB n)).aemeasurable,htarget.aemeasurable,?_⟩
    let Q : ProbabilityMeasure E :=
      ⟨stdExpSpace.map G,(Measure.isProbabilityMeasure_map_iff hG.aemeasurable).mpr inferInstance⟩
    have H := ProbabilityMeasure.continuous_prod.continuousAt.tendsto.comp
      ((tendsto_const_nhds (x:=Q) (f:=atTop)).prodMk_nhds hCLT.tendsto)
    have hEq : (⟨LeftLayerJoint.jointLaw.map target,inferInstance⟩ : ProbabilityMeasure (E×ℝ))=
        ProbabilityMeasure.prod Q (⟨(gaussianReal 0 1).map id,inferInstance⟩ : ProbabilityMeasure ℝ) := by
      apply Subtype.ext
      change LeftLayerJoint.jointLaw.map target=(stdExpSpace.map G).prod ((gaussianReal 0 1).map id)
      rw [hT,Measure.map_id]
    rw [hEq]
    apply H.congr
    intro n
    apply Subtype.ext
    exact (hAB n).symm
  have hma (n : ℕ) : Measurable (fun w ↦ (F n (smallSplice n w),B n (smallSplice n w))) :=
    ((hF n).comp (small_meas n)).prodMk ((hBm n).comp (small_meas n))
  apply limit_of_sub_tendstoInMeasure hlim (fun n ↦ (hma n).aemeasurable)
  apply tendstoInMeasure_of_tendsto_ae
  · exact fun n ↦ ((hma n).sub (hA.prodMk (hB n))).aestronglyMeasurable
  filter_upwards [hconv,hBconv] with w hw hb
  have h : Tendsto (fun n ↦ F n (smallSplice n w)-A w) atTop (𝓝 (0:E)) := by
    have H := hw.sub (tendsto_const_nhds (x:=A w) (f:=atTop))
    change Tendsto _ _ (𝓝 (A w-A w)) at H
    simpa only [sub_self] using H
  exact h.prodMk_nhds hb


#print axioms splice_joint_of
end Asymptotics.LeftLayerSmallJoint
