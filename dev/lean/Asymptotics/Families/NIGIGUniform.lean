module

public import Asymptotics.Families.NIGIGClose
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform localization of finite maximizers at IG truth

An open violation of the localization bound can be selected measurably
from a countable dense set. Relaxing the likelihood tolerance and the
distance threshold makes the violation open. The projected score law
for the selected sequence then excludes all violations at once.

## Deviations

The shape and rate are positive. The likelihood tolerance is 1/(2n)
on the total log likelihood of the ordinary four-parameter family.
All observations are oriented distances from the true threshold.
-/

public section
open Real Set Filter Topology MeasureTheory TopologicalSpace
open UnivariateML.NIG2Escape
namespace Asymptotics

/-- Search a separable parameter set for a strict violation, using
a given measurable fallback whenever the open section is empty. -/
theorem ApproxSelector.open_rule {X Θ : Type*} [MeasurableSpace X]
    [MeasurableSpace Θ] [TopologicalSpace Θ] {D : Set Θ} [SeparableSpace D]
    (hd : D.Nonempty) (g : X → Θ) (hg : Measurable g) (A : X → Θ → Prop)
    (hm : ∀ p ∈ D, MeasurableSet {x | A x p})
    (ho : ∀ x, IsOpen {p : D | A x p}) :
    ∃ f : X → Θ, Measurable f ∧ ∀ x,
      (f x = g x ∨ (f x ∈ D ∧ A x (f x))) ∧
      ((∃ p ∈ D, A x p) → A x (f x)) := by
  classical
  let _ : Nonempty D := hd.to_subtype
  let a := denseSeq D
  let S := {x | ∃ i, A x (a i)}
  have hs : MeasurableSet S := by
    unfold S
    rw [ofPred_exists]
    exact MeasurableSet.iUnion fun i ↦ hm _ (a i).2
  have hex (x) : ∃ k, A x (a k) ∨ x ∉ S := by
    by_cases h : x ∈ S
    · obtain ⟨i, hi⟩ := h
      exact ⟨i, Or.inl hi⟩
    · exact ⟨0, Or.inr h⟩
  let k (x) := Nat.find (hex x)
  have hk : Measurable k :=
    measurable_find hex (fun i ↦ (hm _ (a i).2).union hs.compl)
  let f := S.piecewise (fun x ↦ (a (k x)).val) g
  refine ⟨f, Measurable.piecewise hs
    ((measurable_of_countable fun i ↦ (a i).val).comp hk) hg, fun x ↦ ?_⟩
  by_cases h : x ∈ S
  · have ha := (Nat.find_spec (hex x)).resolve_right (not_not.mpr h)
    rw [show f x = (a (k x)).val from piecewise_eq_of_mem _ _ _ h]
    exact ⟨Or.inr ⟨(a _).2, ha⟩, fun _ ↦ ha⟩
  · refine ⟨Or.inl (piecewise_eq_of_notMem _ _ _ h), ?_⟩
    rintro ⟨p, hp, ha⟩
    exact (h ((denseRange_denseSeq D).exists_mem_open (ho x) ⟨⟨p, hp⟩, ha⟩)).elim

namespace NIGIGApprox
open NIGDistinctEscape NIGContinuationIGLaw NIGContinuationIGScoreMoments Face
open NIGSecondIGTrace

variable {h t : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private def bad (h t ε : ℝ) (n : ℕ) (z : V) (p : Param) : Prop :=
  p.2.1 < 0 ∨ ε < ‖√(n : ℝ) • shift h t (chart p) - z‖

private theorem bad_open (h t ε : ℝ) (n : ℕ) (z : V) :
    IsOpen {p : feasible | bad h t ε n z p} := by
  have hc : Continuous (fun p : feasible ↦ chart p.val) := by
    have hpos (p : feasible) : p.val.1 ≠ 0 :=
      ((abs_nonneg _).trans_lt p.2.2).ne'
    unfold chart
    fun_prop (disch := exact hpos _)
  simp only [bad, ofPred_or]
  apply IsOpen.union
  · exact isOpen_lt (by fun_prop) continuous_const
  · apply isOpen_lt continuous_const
    apply Continuous.norm
    apply Continuous.sub _ continuous_const
    exact (show Continuous (fun _ : feasible ↦ √(n : ℝ)) from continuous_const).smul
      ((shift_continuous h t).comp hc)

private theorem search (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t)) (ε : ℝ)
    (m : EstimatorSequence Ω Param) (n : ℕ) :
    ∃ f : Ω → Param, Measurable f ∧ ∀ᵐ ω ∂P,
      let A := fun p ↦ supLog (fun i : Fin n ↦ s.obs i ω) <
        sampleLogLikelihood s nigLog n ω p + (n : ℝ)⁻¹ ∧ bad h t ε n (projected s n ω) p
      (f ω = m.estimate n ω ∨ (f ω ∈ feasible ∧ A (f ω))) ∧
      ((∃ p ∈ feasible, A p) → A (f ω)) := by
  have hz : AEMeasurable (projected s n) P :=
    (NIGNoiseDecision.continuous_fit (information h t) 3).measurable.comp_aemeasurable
      (((scoreMoments hh ht).clt s).forall_aemeasurable n)
  have hy : AEMeasurable (fun ω (i : Fin n) ↦ s.obs i ω) P :=
    AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable
  let z := hz.mk _
  let y := hy.mk _
  have hz' : Measurable z := hz.measurable_mk
  have hy' : Measurable y := hy.measurable_mk
  let A := fun ω p ↦ supLog (y ω) <
    finLogLikelihood nigLog (y ω) p + (n : ℝ)⁻¹ ∧ bad h t ε n (z ω) p
  have hd : feasible.Nonempty := ⟨(1,0,1,0), by norm_num [feasible]⟩
  have hm (p) (hp : p ∈ feasible) : MeasurableSet {ω | A ω p} := by
    have hL : Measurable fun ω ↦ finLogLikelihood nigLog (y ω) p := by
      unfold finLogLikelihood nigLog
      exact Finset.measurable_fun_sum _ fun i _ ↦
        ((observationDensity_continuous hp).measurable.comp
          ((measurable_pi_apply i).comp hy')).log
    simp only [A, bad, ofPred_and, ofPred_or]
    apply MeasurableSet.inter
    · exact measurableSet_lt ((supLog_measurable n).comp hy') (hL.add_const _)
    apply MeasurableSet.union
    · exact measurableSet_lt measurable_const measurable_const
    exact measurableSet_lt measurable_const (measurable_const.sub hz').norm
  have ho (ω) : IsOpen {p : feasible | A ω p} := by
    have hc : ContinuousOn (finLogLikelihood nigLog (y ω)) feasible := by
      unfold finLogLikelihood nigLog
      exact continuousOn_finsetSum _ fun i _ ↦ log_continuousOn_param (y ω i)
    exact (isOpen_lt continuous_const (hc.domRestrict.add continuous_const)).inter
      (bad_open h t ε n (z ω))
  obtain ⟨f, hf, hs⟩ := ApproxSelector.open_rule hd _ (m.measurable_estimate n) A hm ho
  refine ⟨f, hf, ?_⟩
  filter_upwards [hy.ae_eq_mk, hz.ae_eq_mk] with ω hw hu
  simp only [sampleLogLikelihood_eq_fin, hw, hu]
  exact hs ω

/-- Every sufficiently accurate ordinary fit is correctly oriented and
approaches the same projected score, simultaneously with high probability. -/
theorem uniform (hh : 0 < h) (ht : 0 < t) (s : IIDSample P (law h t))
    {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ p, Close s i.1 i.2 p → 0 ≤ p.2.1 ∧
      ‖√(i.1 : ℝ) • shift h t (chart p) - projected s i.1 i.2‖ < ε := by
  obtain ⟨m, hm⟩ := exists_near s
  choose f hf hs using search hh ht s (ε/2) m
  let e : EstimatorSequence Ω Param := ⟨f, hf⟩
  have hS : ∀ᶠ i in highProbability P,
      let A := fun p ↦ supLog (fun j : Fin i.1 ↦ s.obs j i.2) <
        sampleLogLikelihood s nigLog i.1 i.2 p + (i.1 : ℝ)⁻¹ ∧
          bad h t (ε/2) i.1 (projected s i.1 i.2) p
      (f i.1 i.2 = m.estimate i.1 i.2 ∨ (f i.1 i.2 ∈ feasible ∧ A (f i.1 i.2))) ∧
      ((∃ p ∈ feasible, A p) → A (f i.1 i.2)) := by
    rw [highProbability_iff]
    exact tendsto_const_nhds.congr fun n ↦ (ae_iff.mp (hs n)).symm
  have hn : ∀ᶠ i in highProbability P, m.estimate i.1 i.2 ∈ feasible ∧ ∀ p ∈ feasible,
      sampleLogLikelihood s nigLog i.1 i.2 p ≤
      sampleLogLikelihood s nigLog i.1 i.2 (m.estimate i.1 i.2) + (i.1 : ℝ)⁻¹ := hm
  have hnear : Near s e := by
    change ∀ᶠ i in highProbability P, f i.1 i.2 ∈ feasible ∧ ∀ p ∈ feasible,
      sampleLogLikelihood s nigLog i.1 i.2 p ≤
      sampleLogLikelihood s nigLog i.1 i.2 (f i.1 i.2) + (i.1 : ℝ)⁻¹
    filter_upwards [hS, hn] with i hi hu
    rcases hi.1 with hf | ⟨hf, ha, _⟩
    · rw [hf]
      exact hu
    refine ⟨hf, fun q hq ↦ le_trans ?_ ha.le⟩
    simp only [sampleLogLikelihood_eq_fin] at hu ⊢
    apply le_csSup _ (mem_image_of_mem _ hq)
    refine ⟨finLogLikelihood nigLog (fun j : Fin i.1 ↦ s.obs j i.2)
      (m.estimate i.1 i.2) + (i.1 : ℝ)⁻¹, ?_⟩
    rintro _ ⟨p, hp, rfl⟩
    exact hu.2 p hp
  have hclose : ∀ᶠ i in highProbability P,
      ‖scaled h t e i.1 i.2 - projected s i.1 i.2‖ < ε/2 := by
    rw [highProbability_iff]
    simpa only [not_lt, sub_zero] using
      (tendstoInMeasure_iff_norm.mp (approximation hh ht s e hnear) (ε/2) (half_pos he))
  filter_upwards [hS, hclose, NIGIGNear.localization hh ht s e hnear one_pos,
    highProbability_atTop P (eventually_gt_atTop 0)] with i hs hc ho hn p hp
  have hn' : 0 < (i.1 : ℝ)⁻¹ := by positivity
  have hbad : ¬ bad h t (ε/2) i.1 (projected s i.1 i.2) p := by
    intro hb
    have hd : supLog (fun j : Fin i.1 ↦ s.obs j i.2) <
        sampleLogLikelihood s nigLog i.1 i.2 p + (i.1 : ℝ)⁻¹ := by
      refine lt_of_le_of_lt (b := sampleLogLikelihood s nigLog i.1 i.2 p +
        (i.1 : ℝ)⁻¹ / 2) ?_ (add_lt_add_right (half_lt_self hn') _)
      obtain ⟨hp, hu⟩ := hp
      simp only [sampleLogLikelihood_eq_fin] at hu ⊢
      apply csSup_le ⟨_, mem_image_of_mem _ hp⟩
      rintro _ ⟨q, hq, rfl⟩
      exact hu q hq
    exact ((hs.2 ⟨p, hp.1, hd, hb⟩).2).elim ho.2.not_gt hc.not_gt
  exact ⟨not_lt.mp fun hl ↦ hbad (.inl hl),
    lt_of_le_of_lt (not_lt.mp fun hl ↦ hbad (.inr hl)) (half_lt_self he)⟩

end NIGIGApprox
end Asymptotics
