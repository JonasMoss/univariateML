module

public import Asymptotics.Families.NIGSideConfine
public import Asymptotics.Basic.ExtendedArgmax
import Mathlib.Topology.Instances.EReal.Lemmas
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Attainment and measurable selection on the NIG cone

A small compact neighborhood contains all competitive points with
probability tending to one. The measurable choice on the full domain
uses only the data and the feasible set, including on exceptional samples
where a distant maximizer exists.

## Deviations

The cone includes finite positive-scale parameter values on its boundary.
The result does not assert uniqueness or selection of the open branch.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGSide
open NIGDistinctEscape (nigLog)
open Face

variable {p : V} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private def constraints (p : V) (U : Submodule ℝ V) (side : Bool) : Set Param :=
  {q | |q.2.1| ≤ q.1 ∧ base q - p ∈ U ∧ (side = true → q.1 = q.2.1)}

private theorem constraints_closed (p : V) (U : Submodule ℝ V) (side : Bool) :
    IsClosed (constraints p U side) := by
  have hc : IsClosed {q : Param | side = true → q.1 = q.2.1} := by
    cases side
    · simp
    · simp only [true_implies]
      exact isClosed_eq continuous_fst continuous_snd.fst
  exact (isClosed_le continuous_snd.fst.abs continuous_fst).inter
    ((U.isClosed_of_finiteDimensional.preimage (base_continuous.sub continuous_const)).inter hc)

theorem feasibleSet_sigma (p : V) (U : Submodule ℝ V) (side : Bool) :
    IsSigmaCompact (feasibleSet p U side) := by
  let D := {q : Param | 0 < q.2.2.1}
  have ho : IsOpen D := isOpen_lt continuous_const continuous_snd.snd.fst
  have hl : IsLocallyClosed (feasibleSet p U side) :=
    ho.isLocallyClosed.inter (constraints_closed p U side).isLocallyClosed
  let _ := hl.locallyCompactSpace
  simpa only [image_univ, Subtype.range_val] using
    (isSigmaCompact_univ (X := feasibleSet p U side)).image continuous_subtype_val

theorem selector (hp : p ∈ domain) (U : Submodule ℝ V) (side : Bool) (n : ℕ) :
    ∃ a : (Fin n → ℝ) → Param, Measurable a ∧ ∀ x, a x ∈ feasibleSet p U side ∧
      ((∃ q ∈ feasibleSet p U side, IsMaxOn (finLogLikelihood nigLog x)
        (feasibleSet p U side) q) →
        IsMaxOn (finLogLikelihood nigLog x) (feasibleSet p U side) (a x)) := by
  let F (x : Fin n → ℝ) (q : Param) : EReal := finLogLikelihood nigLog x q
  have hc : ContinuousOn (fun z : (Fin n → ℝ) × Param ↦ finLogLikelihood nigLog z.1 z.2)
      (univ ×ˢ feasibleSet p U side) := by
    unfold finLogLikelihood
    refine continuousOn_finsetSum _ fun i _ ↦ ?_
    let g (z : (Fin n → ℝ) × Param) := (z.1 i,z.2)
    have hg : Continuous g :=
      ((continuous_apply i).comp continuous_fst).prodMk continuous_snd
    have hm : MapsTo g (univ ×ˢ feasibleSet p U side) (univ ×ˢ cone) :=
      fun _ h ↦ ⟨trivial,h.2.1,h.2.2.1⟩
    exact log_continuousOn.comp hg.continuousOn hm
  have he : ContinuousOn (Function.uncurry F) (univ ×ˢ feasibleSet p U side) :=
    continuous_coe_real_ereal.comp_continuousOn hc
  obtain ⟨a,ha,hs⟩ := exists_measurable_argmax_when_attained
    (feasibleSet_sigma p U side) ⟨_,point_mem hp U side⟩ (F := F)
    (fun _ h _ _ ↦ he.upperSemicontinuousOn.mono fun _ hz ↦ ⟨hz.1,h hz.2⟩)
  refine ⟨a,ha,fun x ↦ ⟨(hs x).1,?_⟩⟩
  rintro ⟨q,hq,hmax⟩
  have hm : IsMaxOn (F x) (feasibleSet p U side) q :=
    isMaxOn_iff.mpr fun _ h ↦ EReal.coe_le_coe_iff.mpr (hmax h)
  exact isMaxOn_iff.mpr fun _ h ↦ EReal.coe_le_coe_iff.mp ((hs x).2 ⟨q,hq,hm⟩ h)

variable [IsProbabilityMeasure P]

theorem attainment (hp : p ∈ domain) (s : IIDSample P (law p)) (U : Submodule ℝ V)
    (side : Bool) : ∀ᶠ i in highProbability P, ∃ q, Wins s U side i.1 i.2 q := by
  have ho : IsOpen {q : Param | 0 < q.2.2.1} :=
    isOpen_lt continuous_const continuous_snd.snd.fst
  obtain ⟨δ,hd,hd'⟩ := Metric.nhds_basis_closedBall.mem_iff.mp
    (ho.mem_nhds (show point p 0 ∈ _ from hp.2))
  let K := Metric.closedBall (point p 0) δ ∩ constraints p U side
  have hc : IsCompact K :=
    (isCompact_closedBall _ _).inter_right (constraints_closed p U side)
  have hK : K ⊆ feasibleSet p U side := fun _ h ↦ ⟨hd' h.1,h.2⟩
  have ht : point p 0 ∈ K := ⟨Metric.mem_closedBall_self hd.le,(point_mem hp U side).2⟩
  filter_upwards [localize hp s hd] with i hi
  obtain ⟨q,hq,hm⟩ := hc.exists_isMaxOn ⟨_, ht⟩
    ((sample_continuousOn s i.1 i.2).mono (fun _ h ↦ ⟨(hK h).1,(hK h).2.1⟩))
  refine ⟨q,hK hq,isMaxOn_iff.mpr ?_⟩
  intro r hr
  by_contra! hh
  have ht' := lt_of_le_of_lt (hm ht) hh
  have hh' := hi r hr.1 hr.2.1 (ht'.le.trans (le_add_of_nonneg_right zero_le_one))
  exact hh.not_ge (hm (show r ∈ K from ⟨Metric.mem_closedBall.mpr hh'.le,hr.2⟩))

theorem selection (hp : p ∈ domain) (s : IIDSample P (law p)) (U : Submodule ℝ V)
    (side : Bool) : ∃ f : ℕ → Ω → Param, (∀ n, Measurable (f n)) ∧
      ∀ᶠ i in highProbability P, Wins s U side i.1 i.2 (f i.1 i.2) := by
  choose a ha hs using selector hp U side
  let g (n : ℕ) (ω : Ω) := a n (fun j ↦ s.obs j ω)
  have hg (n : ℕ) : AEMeasurable (g n) P := (ha n).comp_aemeasurable
    (AEMeasurable.of_eval fun j ↦ (s.law j).aemeasurable)
  let f (n : ℕ) := (hg n).mk (g n)
  refine ⟨f,fun n ↦ (hg n).measurable_mk,?_⟩
  have he : ∀ᶠ i in highProbability P, g i.1 i.2 = f i.1 i.2 := by
    rw [highProbability_iff]
    exact tendsto_const_nhds.congr fun n ↦ (ae_iff.mp (hg n).ae_eq_mk).symm
  filter_upwards [attainment hp s U side,he] with i hi hie
  obtain ⟨q,hq,hm⟩ := hi
  rw [← hie]
  have hl : sampleLogLikelihood s nigLog i.1 i.2 =
      finLogLikelihood nigLog (fun j : Fin i.1 ↦ s.obs j i.2) :=
    funext (sampleLogLikelihood_eq_fin s nigLog i.1 i.2)
  unfold Wins
  rw [hl] at hm ⊢
  exact ⟨(hs i.1 _).1, (hs i.1 _).2 ⟨q,hq,hm⟩⟩

end Asymptotics.NIGSide
