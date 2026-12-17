module

public import Asymptotics.Families.SgedDataRule
import Asymptotics.Threshold.Contact
import all Asymptotics.Threshold.Uniform

set_option linter.style.header false

/-! # Global SGED selection with a preferred set of trials

Among tied maximizers, select one in a prescribed sigma-compact set
whenever possible. A candidate optimized on the preferred region must
pass the global optimality test before it can replace the default fit.

## Deviations

The sample rule assumes nonconstant data. The probabilistic version
applies almost surely from sample size two, including on translated
and rescaled uniform intervals. It does not require uniqueness.
-/

@[expose] public section
open Set MeasureTheory
namespace Asymptotics.SgedData
open SgedFree Threshold

private theorem sigma_inter {S T : Set Trial} (hs : IsSigmaCompact S) (ht : IsSigmaCompact T) :
    IsSigmaCompact (S ∩ T) := by
  obtain ⟨K,hk,he⟩ := hs
  obtain ⟨B,hb,hu⟩ := ht
  rw [← he, ← hu, iUnion_inter]
  apply isSigmaCompact_iUnion
  intro i
  rw [inter_iUnion]
  exact isSigmaCompact_iUnion_of_isCompact _ fun j ↦ (hk i).inter_right (hb j).isClosed

theorem prefer_rule (S : Set Trial) (hS : IsSigmaCompact S) (n : ℕ) :
    ∃ f : (Fin n → ℝ) → Trial, Measurable f ∧ ∀ y, (∃ i j, y i ≠ y j) →
      win y (f y) ∧ ((∃ q, win y q ∧ q ∈ S) ↔ f y ∈ S) := by
  classical
  obtain ⟨g,hg,hw⟩ := rule n
  rcases n.eq_zero_or_pos with rfl|hn
  · exact ⟨g,hg,fun _ ⟨i,_⟩ ↦ Fin.elim0 i⟩
  by_cases hne : (box n ∩ S).Nonempty
  · obtain ⟨f,hf,hm⟩ := exists_measurable_argmax_when_attained
      (F := value (n := n)) (sigma_inter (box_sigma n) hS) hne
      (fun _ hs _ _ ↦ (usc hn).mono fun _ h ↦ ⟨h.1,(hs h.2).1⟩)
    let W := {y | win y (f y)}
    have hW : MeasurableSet W := (win_meas n hn).preimage (measurable_id.prodMk hf)
    refine ⟨W.piecewise f g,Measurable.piecewise hW hf hg,?_⟩
    intro y hy
    by_cases h : y ∈ W
    · rw [piecewise_eq_of_mem _ _ _ h]
      exact ⟨h,iff_of_true ⟨f y,h,(hm y).1.2⟩ (hm y).1.2⟩
    rw [piecewise_eq_of_notMem _ _ _ h]
    refine ⟨hw y hy,?_,fun hs ↦ ⟨_,hw y hy,hs⟩⟩
    rintro ⟨q,hq,hs⟩
    have hq' : q ∈ box n ∩ S := ⟨hq.1.1,hs⟩
    have ha := (hm y).2 ⟨q,hq',isMaxOn_iff.mpr fun p hp ↦ hq.2 hp.1⟩
    have hv := (isMaxOn_iff.mp ha) q hq'
    exfalso
    apply h
    refine ⟨?_,isMaxOn_iff.mpr fun p hp ↦ ((isMaxOn_iff.mp hq.2) p hp).trans hv⟩
    by_contra he
    simp [value,hq.1,he] at hv
  · refine ⟨g,hg,fun y hy ↦ ⟨hw y hy,?_,fun hs ↦ ⟨_,hw y hy,hs⟩⟩⟩
    rintro ⟨q,hq,hs⟩
    exact (hne ⟨q,hq.1.1,hs⟩).elim

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem prefer {L B : ℝ} (s : IIDSample P (uniformLaw L (L + B)))
    (S : Set Trial) (hS : IsSigmaCompact S) :
    ∃ e : EstimatorSequence Ω Trial, ∀ n, 2 ≤ n → ∀ᵐ ω ∂P,
      win (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω) ∧
      ((∃ q, win (fun i : Fin n ↦ s.obs i.val ω) q ∧ q ∈ S) ↔ e.estimate n ω ∈ S) := by
  let _ : NullSingletonClass (uniformLaw L (L + B)) := by
    constructor
    intro x
    rw [uniformLaw, smul_apply, Measure.restrict_apply (measurableSet_singleton x),
      measure_mono_null inter_subset_left (measure_singleton x), smul_zero]
  choose f hf hm using prefer_rule S hS
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have ho (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n ω ↦ f n (fun i ↦ obs i ω),
    fun n ↦ (hf n).comp (Measurable.of_eval fun i : Fin n ↦ ho i)⟩, fun n hn ↦ ?_⟩
  have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  filter_upwards [he,Threshold.ae_injective_obs s] with ω hω hi
  simp_rw [hω]
  apply hm
  refine ⟨⟨0,by omega⟩,⟨1,by omega⟩,?_⟩
  change obs 0 ω ≠ obs 1 ω
  rw [← hω,← hω]
  exact fun h ↦ Nat.zero_ne_one (hi h)

end Asymptotics.SgedData
