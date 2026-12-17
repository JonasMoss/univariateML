module

public import Asymptotics.Families.NIGCauchyConfine
public import Asymptotics.Basic.ExtendedArgmax
import Mathlib.Topology.Instances.EReal.Lemmas
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Attainment and measurable selection on the NIG cone at Cauchy truth

A small compact neighborhood contains all competitive points with
probability tending to one. The measurable choice on the full domain
uses only the data and the feasible set, including on exceptional samples
where a distant maximizer exists.

## Deviations

The cone and its Cauchy apex include only positive scales.
The result does not assert uniqueness or selection of the open branch.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGCauchy
open NIGDistinctEscape (nigLog)
open Face
open NIGSide (log_continuousOn)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private def constraints (U : Submodule ℝ V) (held apex : Bool) : Set Param :=
  {q | |q.2.1| ≤ q.1 ∧ base q - center ∈ U ∧
    (held = true → q.2.1 = 0) ∧ (apex = true → q.1 = 0)}

private theorem constraints_closed (U : Submodule ℝ V) (held apex : Bool) :
    IsClosed (constraints U held apex) := by
  have ht : IsClosed {q : Param | held = true → q.2.1 = 0} := by
    cases held
    · simp
    · simp only [true_implies]
      exact isClosed_eq continuous_snd.fst continuous_const
  have ha : IsClosed {q : Param | apex = true → q.1 = 0} := by
    cases apex
    · simp
    · simp only [true_implies]
      exact isClosed_eq continuous_fst continuous_const
  exact (isClosed_le continuous_snd.fst.abs continuous_fst).inter
    ((U.isClosed_of_finiteDimensional.preimage
      (base_continuous.sub continuous_const)).inter (ht.inter ha))

theorem feasibleSet_measurable (U : Submodule ℝ V) (held apex : Bool) :
    MeasurableSet (feasibleSet U held apex) := by
  have ho : IsOpen {q : Param | 0 < q.2.2.1} := isOpen_lt continuous_const continuous_snd.snd.fst
  exact ho.measurableSet.inter (constraints_closed U held apex).measurableSet

theorem feasibleSet_sigma (U : Submodule ℝ V) (held apex : Bool) :
    IsSigmaCompact (feasibleSet U held apex) := by
  let D := {q : Param | 0 < q.2.2.1}
  have ho : IsOpen D := isOpen_lt continuous_const continuous_snd.snd.fst
  have hl : IsLocallyClosed (feasibleSet U held apex) :=
    ho.isLocallyClosed.inter (constraints_closed U held apex).isLocallyClosed
  let _ := hl.locallyCompactSpace
  simpa only [image_univ, Subtype.range_val] using
    (isSigmaCompact_univ (X := feasibleSet U held apex)).image continuous_subtype_val

theorem selector (U : Submodule ℝ V) (held apex : Bool) (n : ℕ) :
    ∃ a : (Fin n → ℝ) → Param, Measurable a ∧ ∀ x, a x ∈ feasibleSet U held apex ∧
      ((∃ q ∈ feasibleSet U held apex, IsMaxOn (finLogLikelihood nigLog x)
        (feasibleSet U held apex) q) →
        IsMaxOn (finLogLikelihood nigLog x) (feasibleSet U held apex) (a x)) := by
  let F (x : Fin n → ℝ) (q : Param) : EReal := finLogLikelihood nigLog x q
  have hc : ContinuousOn (fun z : (Fin n → ℝ) × Param ↦ finLogLikelihood nigLog z.1 z.2)
      (univ ×ˢ feasibleSet U held apex) := by
    unfold finLogLikelihood
    refine continuousOn_finsetSum _ fun i _ ↦ ?_
    let g (z : (Fin n → ℝ) × Param) := (z.1 i,z.2)
    have hg : Continuous g :=
      ((continuous_apply i).comp continuous_fst).prodMk continuous_snd
    have hm : MapsTo g (univ ×ˢ feasibleSet U held apex) (univ ×ˢ NIGSide.cone) :=
      fun _ h ↦ ⟨trivial,h.2.1,h.2.2.1⟩
    exact log_continuousOn.comp hg.continuousOn hm
  have he : ContinuousOn (Function.uncurry F) (univ ×ˢ feasibleSet U held apex) :=
    continuous_coe_real_ereal.comp_continuousOn hc
  obtain ⟨a,ha,hs⟩ := exists_measurable_argmax_when_attained
    (feasibleSet_sigma U held apex) ⟨_,truth_mem U held apex⟩ (F := F)
    (fun _ h _ _ ↦ he.upperSemicontinuousOn.mono fun _ hz ↦ ⟨hz.1,h hz.2⟩)
  refine ⟨a,ha,fun x ↦ ⟨(hs x).1,?_⟩⟩
  rintro ⟨q,hq,hmax⟩
  have hm : IsMaxOn (F x) (feasibleSet U held apex) q :=
    isMaxOn_iff.mpr fun _ h ↦ EReal.coe_le_coe_iff.mpr (hmax h)
  exact isMaxOn_iff.mpr fun _ h ↦ EReal.coe_le_coe_iff.mp ((hs x).2 ⟨q,hq,hm⟩ h)

variable [IsProbabilityMeasure P]

theorem attainment (s : IIDSample P (cauchyMeasure 0 1)) (U : Submodule ℝ V)
    (held apex : Bool) :
    ∀ᶠ i in highProbability P, ∃ q, Wins s U held apex i.1 i.2 q := by
  have ho : IsOpen {q : Param | 0 < q.2.2.1} :=
    isOpen_lt continuous_const continuous_snd.snd.fst
  obtain ⟨δ,hd,hd'⟩ := Metric.nhds_basis_closedBall.mem_iff.mp
    (ho.mem_nhds (show truth ∈ {q : Param | 0 < q.2.2.1} from (zero_lt_one : (0:ℝ) < 1)))
  let K := Metric.closedBall truth δ ∩ constraints U held apex
  have hc : IsCompact K :=
    (isCompact_closedBall _ _).inter_right (constraints_closed U held apex)
  have hK : K ⊆ feasibleSet U held apex := fun _ h ↦ ⟨hd' h.1,h.2⟩
  have ht : truth ∈ K := ⟨Metric.mem_closedBall_self hd.le,(truth_mem U held apex).2⟩
  filter_upwards [localize s hd] with i hi
  obtain ⟨q,hq,hm⟩ := hc.exists_isMaxOn ⟨_, ht⟩
    ((sample_continuousOn s i.1 i.2).mono (fun _ h ↦ ⟨(hK h).1,(hK h).2.1⟩))
  refine ⟨q,hK hq,isMaxOn_iff.mpr ?_⟩
  intro r hr
  by_contra! hh
  have ht' := lt_of_le_of_lt (hm ht) hh
  have hh' := hi r hr.1 hr.2.1 (ht'.le.trans (le_add_of_nonneg_right zero_le_one))
  exact hh.not_ge (hm (show r ∈ K from ⟨Metric.mem_closedBall.mpr hh'.le,hr.2⟩))

theorem selection (s : IIDSample P (cauchyMeasure 0 1)) (U : Submodule ℝ V)
    (held apex : Bool) : ∃ f : ℕ → Ω → Param, (∀ n, Measurable (f n)) ∧
      ∀ᶠ i in highProbability P, Wins s U held apex i.1 i.2 (f i.1 i.2) := by
  choose a ha hs using selector U held apex
  let g (n : ℕ) (ω : Ω) := a n (fun j ↦ s.obs j ω)
  have hg (n : ℕ) : AEMeasurable (g n) P := (ha n).comp_aemeasurable
    (AEMeasurable.of_eval fun j ↦ (s.law j).aemeasurable)
  let f (n : ℕ) := (hg n).mk (g n)
  refine ⟨f,fun n ↦ (hg n).measurable_mk,?_⟩
  have he : ∀ᶠ i in highProbability P, g i.1 i.2 = f i.1 i.2 := by
    rw [highProbability_iff]
    exact tendsto_const_nhds.congr fun n ↦ (ae_iff.mp (hg n).ae_eq_mk).symm
  filter_upwards [attainment s U held apex,he] with i hi hie
  obtain ⟨q,hq,hm⟩ := hi
  rw [← hie]
  have hl : sampleLogLikelihood s nigLog i.1 i.2 =
      finLogLikelihood nigLog (fun j : Fin i.1 ↦ s.obs j i.2) :=
    funext (sampleLogLikelihood_eq_fin s nigLog i.1 i.2)
  unfold Wins
  rw [hl] at hm ⊢
  exact ⟨(hs i.1 _).1, (hs i.1 _).2 ⟨q,hq,hm⟩⟩

end Asymptotics.NIGCauchy
