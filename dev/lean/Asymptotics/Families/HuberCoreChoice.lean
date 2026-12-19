module

public import Asymptotics.Families.HuberCoreEscape
public import Asymptotics.Basic.ExtendedArgmax
import TauCeti.MeasureTheory.Constructions.BorelSpace.ContinuousMap
import Mathlib.Topology.Instances.EReal.Lemmas

set_option linter.style.header false

/-! # Attainment and measurable selection at Laplace truth

On every closed part of the chart containing the truth, select a
maximizer in the closed unit ball. Confinement puts every trial matching
or beating truth in this ball with probability tending to one. In
particular, both the closure maximum and the Laplace maximum have
a.e. measurable representatives.

## Deviations

The selection and the value use the compact restriction on exceptional
samples. No uniqueness of the maximizing parameters is assumed.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.HuberCore
open Face LeftHuberLaplaceMoments
open HuberRegular (chartDomain chartLog chartLog_continuousOn chartLog_continuous)
noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 3)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def Wins (s : IIDSample P law) (n : ℕ) (ω : Ω) (q : V) :=
  q ∈ chartDomain ∧ ∀ p ∈ chartDomain, score s n ω p ≤ score s n ω q

def Choice (s : IIDSample P law) (q : ℕ → Ω → V) :=
  (∀ n, AEMeasurable (q n) P) ∧ ∀ᶠ i in highProbability P, Wins s i.1 i.2 (q i.1 i.2)

open HuberRegular (cut width lossExt normExt)
open UnivariateML.LocScaleHuber (normalizer)

private theorem norm_meas : Measurable normExt := by
  have hf : Continuous (fun t : ℝ ↦ exp (-(t^2/2))) := by fun_prop
  have hi : Measurable (fun c : ℝ ↦ ∫ t in (0 : ℝ)..c, exp (-(t^2/2))) :=
    (intervalIntegral.continuous_primitive hf.intervalIntegrable 0).measurable
  have hn : Measurable normalizer := (hi.const_mul 2).add ((hf.measurable.const_mul 2).div
    measurable_id)
  have hc : Measurable cut := measurable_id.div (measurable_id.const_sub 1)
  have hw : Measurable width := measurable_const.min measurable_id
  exact Measurable.ite (measurableSet_eq_fun measurable_id measurable_const) measurable_const
    (Measurable.ite (measurableSet_eq_fun measurable_id measurable_const) measurable_const
      ((hw.comp hc).mul (hn.comp hc)))

theorem chartLog_meas : Measurable (Function.uncurry chartLog) := by
  have hp (i : Fin 3) : Measurable (fun y : ℝ × V ↦ y.2 i) :=
    ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i).comp continuous_snd).measurable
  have hz := (measurable_fst.sub (hp 0)).mul (hp 1).neg.exp
  have hc : Measurable (fun y : ℝ × V ↦ cut (y.2 2)) := (hp 2).div ((hp 2).const_sub 1)
  have hw : Measurable (fun y : ℝ × V ↦ width (cut (y.2 2))) := measurable_const.min hc
  have hr : Continuous (Function.uncurry UnivariateML.Huber.rho) := by
    unfold Function.uncurry UnivariateML.Huber.rho UnivariateML.Huber.clip
    fun_prop
  exact ((hp 1).neg.sub (norm_meas.comp (hp 2)).log).sub
    (Measurable.ite (measurableSet_eq_fun (hp 2) measurable_const)
      (continuous_abs.measurable.comp hz)
      (Measurable.ite (measurableSet_eq_fun (hp 2) measurable_const) ((hz.pow_const 2).div_const 2)
        (hr.measurable.comp (hc.prodMk (hz.div hw)))))

theorem score_meas (s : IIDSample P law) {q : ℕ → Ω → V}
    (hq : ∀ n, AEMeasurable (q n) P) (n : ℕ) :
    AEMeasurable (fun ω ↦ score s n ω (q n ω)) P :=
  Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦
    chartLog_meas.comp_aemeasurable ((s.law i).aemeasurable.prodMk (hq n))

/-- The selector on a compact chart restriction uses no assumption on
the observation law. It applies to either endpoint. -/
theorem compact_select {ν : Measure ℝ} (s : IIDSample P ν) {K : Set V}
    (hk : IsCompact K) (h0 : K.Nonempty) (hd : K ⊆ chartDomain) :
    ∃ q : ℕ → Ω → V, (∀ n, AEMeasurable (q n) P) ∧
      (∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood s chartLog n ω (q n ω)) P) ∧
      ∀ n ω, q n ω ∈ K ∧ ∀ p ∈ K,
        sampleLogLikelihood s chartLog n ω p ≤ sampleLogLikelihood s chartLog n ω (q n ω) := by
  let _ : CompactSpace K := isCompact_iff_compactSpace.mp hk
  let _ : Nonempty K := h0.to_subtype
  let F (n : ℕ) (ω : Ω) : C(K, ℝ) :=
    ⟨fun p ↦ sampleLogLikelihood s chartLog n ω p.val,
      continuous_finsetSum (Finset.range n) fun i _ ↦
      (chartLog_continuousOn (s.obs i ω)).comp_continuous continuous_subtype_val
        (fun p ↦ hd p.property)⟩
  have hf (n : ℕ) : AEMeasurable (F n) P := by
    apply ContinuousMap.aemeasurable_iff_eval.mpr
    intro p
    exact Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦
      (chartLog_continuous (hd p.property)).measurable.comp_aemeasurable (s.law i).aemeasurable
  obtain ⟨a,ha,hm⟩ := exists_measurable_extended_argmax
    (F := fun (f : C(K, ℝ)) (q : K) ↦ (f q : EReal)) isCompact_univ univ_nonempty
    ((continuous_coe_real_ereal.comp continuous_eval).upperSemicontinuous.upperSemicontinuousOn _)
  refine ⟨fun n ω ↦ (a (F n ω)).val,
    fun n ↦ (measurable_subtype_coe.comp ha).comp_aemeasurable (hf n),
    fun n ↦ continuous_eval.measurable.comp_aemeasurable
      ((hf n).prodMk (ha.comp_aemeasurable (hf n))),?_⟩
  intro n ω
  exact ⟨(a (F n ω)).property,fun p hp ↦
    EReal.coe_le_coe_iff.mp ((hm (F n ω)).2 (mem_univ (⟨p,hp⟩ : K)))⟩

variable [IsProbabilityMeasure P]

theorem exists_restricted (s : IIDSample P law) {S : Set V}
    (hc : IsClosed S) (h0 : (0 : V) ∈ S) (hd : S ⊆ chartDomain) :
    ∃ q : ℕ → Ω → V, (∀ n, AEMeasurable (q n) P) ∧
      (∀ n, AEMeasurable (fun ω ↦ score s n ω (q n ω)) P) ∧
      ∀ᶠ i in highProbability P, q i.1 i.2 ∈ S ∧
        ∀ p ∈ S, score s i.1 i.2 p ≤ score s i.1 i.2 (q i.1 i.2) := by
  let K := S ∩ Metric.closedBall (0:V) 1
  have hk : IsCompact K := (isCompact_closedBall _ _).inter_left hc
  have hz : (0:V) ∈ K := ⟨h0,Metric.mem_closedBall_self zero_le_one⟩
  obtain ⟨q,hq,hv,hw⟩ := compact_select s hk ⟨_,hz⟩ (fun _ h ↦ hd h.1)
  refine ⟨q,hq,hv,?_⟩
  filter_upwards [confine s 0 one_pos] with i hi
  obtain ⟨hq',hm⟩ := hw i.1 i.2
  refine ⟨hq'.1,?_⟩
  intro p hp
  rcases le_total (score s i.1 i.2 p) (score s i.1 i.2 0) with h|h
  · exact h.trans (hm 0 hz)
  exact hm p ⟨hp,Metric.mem_closedBall.mpr (hi p ⟨hd hp,by simpa using h⟩).le⟩

theorem exists_choice_value (s : IIDSample P law) :
    ∃ q, Choice s q ∧ ∀ n, AEMeasurable (fun ω ↦ score s n ω (q n ω)) P := by
  obtain ⟨q,hq,hv,hw⟩ := exists_restricted s (StudentSmallDf.closedDomain_closed 1)
    truth_mem (Subset.refl chartDomain)
  exact ⟨q,⟨hq,hw⟩,hv⟩

theorem exists_choice (s : IIDSample P law) : ∃ q, Choice s q := by
  obtain ⟨q,hq,_⟩ := exists_choice_value s
  exact ⟨q,hq⟩

theorem exists_face_value (s : IIDSample P law) :
    ∃ v : ℕ → Ω → ℝ, (∀ n, AEMeasurable (v n) P) ∧
      ∀ᶠ i in highProbability P, ∃ q ∈ chartDomain, q 2 = 0 ∧
        v i.1 i.2 = score s i.1 i.2 q ∧
        ∀ p ∈ chartDomain, p 2 = 0 → score s i.1 i.2 p ≤ v i.1 i.2 := by
  let S := chartDomain ∩ {q : V | q 2 = 0}
  have hc : IsClosed S := (StudentSmallDf.closedDomain_closed 1).inter
    (isClosed_eq (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2) continuous_const)
  obtain ⟨q,_,hv,hw⟩ := exists_restricted s hc ⟨truth_mem,rfl⟩ inter_subset_left
  refine ⟨_,hv,?_⟩
  filter_upwards [hw] with i hi
  exact ⟨q i.1 i.2,hi.1.1,hi.1.2,rfl,fun p hp hz ↦ hi.2 p ⟨hp,hz⟩⟩

end
end Asymptotics.HuberCore
end
