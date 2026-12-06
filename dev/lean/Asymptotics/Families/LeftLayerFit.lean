module
public import Asymptotics.Families.LeftLayerGlobal
public import Asymptotics.Families.LeftEWLayerFit

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftLayerFit
open LeftLayerKernel LeftLayerGlobal Twopiece4GedPathLaw
variable [LayerKernel]
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
abbrev E := ((ℝ×ℝ)×ℝ)×ℝ

noncomputable def winJoint (R : ℝ) (z : (ℕ→ℝ)×ℝ) :=
  ((win R z.1,z.1 0),z.2)

theorem winJoint_meas (R : ℝ) : Measurable (winJoint R) :=
  (((win_meas R).comp measurable_fst).prodMk ((measurable_pi_apply 0).comp measurable_fst)).prodMk measurable_snd

noncomputable def globalJoint (z : (ℕ→ℝ)×ℝ) :=
  ((globalStat z.1,z.1 0),z.2)

theorem globalJoint_meas (hloc : ∀ᵐ x ∂stdExpSpace,localized x) : AEMeasurable globalJoint LeftLayerJoint.jointLaw := by
  have H : AEMeasurable (fun z : (ℕ→ℝ)×ℝ ↦ globalStat z.1) LeftLayerJoint.jointLaw := by
    change AEMeasurable (globalStat ∘ Prod.fst) LeftLayerJoint.jointLaw
    exact AEMeasurable.comp_measurable (μ:=LeftLayerJoint.jointLaw)
      (by simpa [LeftLayerJoint.jointLaw] using globalStat_meas hloc) measurable_fst
  exact (H.prodMk (((measurable_pi_apply 0).comp measurable_fst).aemeasurable)).prodMk measurable_snd.aemeasurable

theorem winJoint_limit (hloc : ∀ᵐ x ∂stdExpSpace,localized x) : TendstoInDistribution winJoint atTop globalJoint
    (fun _ ↦ LeftLayerJoint.jointLaw) LeftLayerJoint.jointLaw := by
  have H : ∀ᵐ z ∂LeftLayerJoint.jointLaw,∀ᶠ R : ℝ in atTop,win R z.1=globalStat z.1 :=
    ae_of_ae_map (f:=Prod.fst) (μ:=LeftLayerJoint.jointLaw)
      (p:=fun x ↦ ∀ᶠ R : ℝ in atTop,win R x=globalStat x) measurable_fst.aemeasurable
      (by simpa [LeftLayerJoint.jointLaw] using win_eventually hloc)
  apply tendstoInDistribution_of_ae_tendsto (fun R ↦ (winJoint_meas R).aemeasurable) (globalJoint_meas hloc)
  filter_upwards [H] with z hz
  apply (tendsto_const_nhds (x:=globalJoint z) (f:=atTop)).congr'
  filter_upwards [hz] with R h
  simp [winJoint,globalJoint,h]


/-- Transfer a family-specific compact-window maximizer law to the
global closed fit, once both sample and limit compact containment
have been established. -/
theorem global_joint_of (hloc : ∀ᵐ x ∂stdExpSpace,localized x)
    (X : ℕ→Ω→E) (hX : ∀ n,AEMeasurable (X n) P)
    (Y : ℝ→ℕ→Ω→E)
    (hY : ∀ R>0,TendstoInDistribution (Y R) atTop (winJoint R)
      (fun _ ↦ P) LeftLayerJoint.jointLaw)
    (happrox : ∀ ε>0,∀ᶠ R : ℝ in atTop,∀ᶠ n : ℕ in atTop,
      P {w | X n w≠Y R n w}≤ENNReal.ofReal ε) :
    TendstoInDistribution X atTop globalJoint (fun _ ↦ P) LeftLayerJoint.jointLaw := by
  let Q (R : ℝ) : ProbabilityMeasure E :=
    ⟨LeftLayerJoint.jointLaw.map (winJoint R),(Measure.isProbabilityMeasure_map_iff (winJoint_meas R).aemeasurable).2 inferInstance⟩
  let L : ProbabilityMeasure E :=
    ⟨LeftLayerJoint.jointLaw.map globalJoint,(Measure.isProbabilityMeasure_map_iff (globalJoint_meas hloc)).2 inferInstance⟩
  have hY' (R : ℝ) (hR : 0<R) :
      TendstoInDistribution (Y R) atTop id (fun _ ↦ P) (Q R : Measure E) := by
    have h := hY R hR
    refine ⟨h.forall_aemeasurable,aemeasurable_id,?_⟩
    simpa only [Measure.map_id,Q,ProbabilityMeasure.coe_mk] using h.tendsto
  have H := RateupMarkedArgmax.window_transfer X hX Y Q L hY' (winJoint_limit hloc).tendsto happrox
  refine ⟨H.forall_aemeasurable,globalJoint_meas hloc,?_⟩
  simpa only [Measure.map_id,L,ProbabilityMeasure.coe_mk] using H.tendsto

#print axioms global_joint_of
end Asymptotics.LeftLayerFit
