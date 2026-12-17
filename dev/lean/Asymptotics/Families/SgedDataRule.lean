module

public import Asymptotics.Families.SgedDataMeasurable
public import Asymptotics.Families.SgedUscCompact
public import Asymptotics.Threshold.Uniform
import Asymptotics.Threshold.Contact

set_option linter.style.header false

/-! # A measurable closed SGED fit at every nonconstant sample

On each compact window a measurable maximizing rule determines the
optimal value. A trial is a global maximizer if it dominates this
countable sequence of values. This also makes arbitrary choices among
ties accessible to the coupling.

## Deviations

The selection is in endpoint coordinates. It may lie on a half-GED
or uniform face and need not be unique.
-/

@[expose] public section
open Set Filter Topology MeasureTheory
namespace Asymptotics

/-- Measurable graph of the maximizing relation on a sigma-compact domain. -/
theorem measurableSet_isMaxOn_extended {D A : Type*} [TopologicalSpace D]
    [MeasurableSpace D] [OpensMeasurableSpace D] [TopologicalSpace A] [PolishSpace A]
    [MeasurableSpace A] [BorelSpace A] {S : Set A} (hs : IsSigmaCompact S)
    (hne : S.Nonempty) {F : D → A → EReal} (hm : Measurable (Function.uncurry F))
    (hu : UpperSemicontinuousOn (Function.uncurry F) (univ ×ˢ S)) :
    MeasurableSet {z : D × A | IsMaxOn (F z.1) S z.2} := by
  obtain ⟨c,hc⟩ := hne
  obtain ⟨B,hB,hU⟩ := hs
  let K (j : ℕ) := insert c (B j)
  have hk (j) : K j ⊆ S := insert_subset hc ((subset_iUnion B j).trans_eq hU)
  have h (j) := exists_measurable_extended_argmax (F := F)
    ((hB j).insert c) ⟨c,mem_insert _ _⟩
    (hu.mono (fun _ hz ↦ ⟨hz.1,hk j hz.2⟩))
  choose f hf hmax using h
  have he (x : D) (p : A) : IsMaxOn (F x) S p ↔ ∀ j, F x (f j x) ≤ F x p := by
    refine ⟨fun h j ↦ h (hk j (hmax j x).1),?_⟩
    intro ha
    refine isMaxOn_iff.mpr fun q hq ↦ ?_
    rw [← hU,mem_iUnion] at hq
    obtain ⟨j,hj⟩ := hq
    exact ((isMaxOn_iff.mp (hmax j x).2) q (mem_insert_of_mem _ hj)).trans (ha j)
  simp only [he,ofPred_forall]
  exact MeasurableSet.iInter fun j ↦ measurableSet_le
    (hm.comp (measurable_fst.prodMk ((hf j).comp measurable_fst))) hm

namespace SgedData
open SgedFree

theorem win_meas (n : ℕ) (hn : 0 < n) :
    MeasurableSet {z : (Fin n → ℝ) × Trial | win z.1 z.2} :=
  (feasible_meas n).inter
    (measurableSet_isMaxOn_extended (box_sigma n) (box_ne n) (value_meas n) (usc hn))

theorem rule (n : ℕ) : ∃ f : (Fin n → ℝ) → Trial, Measurable f ∧
    ∀ y, (∃ i j, y i ≠ y j) → win y (f y) := by
  rcases n.eq_zero_or_pos with rfl|hn
  · exact ⟨fun _ ↦ 0,measurable_const,fun _ ⟨i,_⟩ ↦ Fin.elim0 i⟩
  obtain ⟨f,hf,hm⟩ := exists_measurable_argmax_when_attained
    (F := value (n := n)) (box_sigma n) (box_ne n)
    (fun _ hs _ _ ↦ (usc hn).mono (fun _ hz ↦ ⟨hz.1,hs hz.2⟩))
  refine ⟨f,hf,?_⟩
  intro y hy
  obtain ⟨p,hp,hmax⟩ := attain hy
  have h := (hm y).2 ⟨p,hp.1,hmax⟩
  refine ⟨?_,h⟩
  by_contra hbad
  have hh := (isMaxOn_iff.mp h) p hp.1
  simp [value,hp,hbad] at hh

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem exists_global_ae_of_diffuse {μ : Measure ℝ} [NullSingletonClass μ]
    (s : IIDSample P μ) :
    ∃ e : EstimatorSequence Ω Trial, ∀ n, 2 ≤ n → ∀ᵐ ω ∂P,
      win (fun i : Fin n ↦ s.obs i.val ω) (e.estimate n ω) := by
  choose f hf hm using rule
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

end SgedData
end Asymptotics
