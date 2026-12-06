module

public import Mathlib.MeasureTheory.Measure.Lebesgue.Basic
public import Mathlib.MeasureTheory.Measure.ProbabilityMeasure
public import Mathlib.Topology.MetricSpace.Polish

import Mathlib.MeasureTheory.Constructions.BorelSpace.Metrizable
import Mathlib.MeasureTheory.Function.ConvergenceInDistribution
import Mathlib.MeasureTheory.Measure.Portmanteau
import Mathlib.MeasureTheory.Measure.Regular
import TauCeti.MeasureTheory.Measure.Portmanteau

/-!
# Skorokhod Representation Theorem on Polish Spaces

This module proves Skorokhod's representation theorem on Polish Borel spaces under standard Lean
axioms via Billingsley's hierarchical continuity-set quantization on the half-open unit interval
`[0, 1)`:

1. **Hierarchical continuity-set coding and single-law quantization**: given a Polish space `X`
   endowed with its Borel σ-algebra, Lebesgue measure restricted to `[0, 1) ⊆ ℝ` is a probability
   measure, and every Borel probability measure `P` on `X` is the pushforward law of a
   Borel-measurable map `Y : ℝ → X` under `volume.restrict (Set.Ico 0 1)`.
2. **Skorokhod's representation theorem**: for any sequence `Ps : ℕ → ProbabilityMeasure X`
   converging weakly to `P : ProbabilityMeasure X` on a Polish Borel space `X`, there exist
   Borel-measurable maps `Ys : ℕ → ℝ → X` and `Y : ℝ → X` whose pushforward laws under
   `volume.restrict (Set.Ico 0 1)` are `Ps n` and `P` and which satisfy `Ys n ω → Y ω` for
   `volume.restrict (Set.Ico 0 1)`-almost every `ω`, yielding in particular an abstract common
   probability space representation.
3. **Converse and equivalence characterization**: almost-sure convergence of coupled random
   elements along any countably generated filter implies weak convergence of their laws, making
   weak convergence of sequences of Borel probability measures on a Polish space equivalent to the
   existence of an almost-surely convergent coupling.
4. **Concrete Dirac witnesses**: explicit convergent and non-convergent point-mass sequences on
   `ℝ` illustrating non-degenerate applicability and sharpness of weak convergence.

## Main declarations

* `MeasureTheory.ProbabilityMeasure.isProbabilityMeasure_volume_restrict_Ico_zero_one`:
  `volume.restrict (Set.Ico (0 : ℝ) 1)` is a probability measure.
* `MeasureTheory.ProbabilityMeasure.exists_measurable_map_volume_restrict_Ico_eq`: every Borel
  probability measure on a Polish space is a measurable pushforward of
  `volume.restrict (Set.Ico (0 : ℝ) 1)`.
* `MeasureTheory.ProbabilityMeasure.exists_ae_tendsto_of_tendsto`: Skorokhod's representation
  theorem realized concretely on `(ℝ, volume.restrict (Set.Ico (0 : ℝ) 1))`.
* `MeasureTheory.ProbabilityMeasure.exists_skorokhod_representation`: Skorokhod's representation
  theorem on an abstract probability space `(Ω, μ)`.
* `MeasureTheory.ProbabilityMeasure.tendsto_of_ae_tendsto_map`: almost-sure convergence of coupled
  random elements along a countably generated filter implies weak convergence of their laws.
* `MeasureTheory.ProbabilityMeasure.tendsto_iff_exists_ae_tendsto_Ico`,
  `MeasureTheory.ProbabilityMeasure.tendsto_iff_exists_skorokhod_representation`: equivalence
  between sequential weak convergence and almost-surely convergent couplings on Polish Borel
  spaces.
* `MeasureTheory.ProbabilityMeasure.exists_ae_tendsto_dirac_inv_succ`,
  `MeasureTheory.ProbabilityMeasure.not_exists_skorokhod_representation_alternating`: concrete
  convergent and non-convergent Dirac sequence witnesses on `ℝ`.
-/

public section

open Filter Function MeasureTheory Metric Set TopologicalSpace
open scoped ENNReal NNReal Topology

universe u v

namespace MeasureTheory.ProbabilityMeasure

/-- Lebesgue measure restricted to the half-open unit interval `[0, 1) ⊆ ℝ` is a probability
measure. -/
theorem isProbabilityMeasure_volume_restrict_Ico_zero_one :
    IsProbabilityMeasure (volume.restrict (Set.Ico (0 : ℝ) 1)) := by
  refine ⟨?_⟩
  rw [Measure.restrict_apply_univ, Real.volume_Ico]
  norm_num

/-! ### Internal hierarchical continuity-set coding on complete separable metric spaces -/

private lemma nonempty_of_isProbabilityMeasure {X : Type u} [MeasurableSpace X] (μ : Measure X)
    [IsProbabilityMeasure μ] : Nonempty X := by
  by_contra! h
  have huniv : (Set.univ : Set X) = ∅ := Set.univ_eq_empty_iff.mpr h
  have h1 : μ Set.univ = 1 := measure_univ
  rw [huniv, measure_empty] at h1
  exact zero_ne_one h1

private lemma measure_eq_of_forall_isOpen_le {X : Type u} [TopologicalSpace X]
    [PseudoMetrizableSpace X] [MeasurableSpace X] [BorelSpace X] {μ ν : Measure X}
    [IsProbabilityMeasure μ] [IsProbabilityMeasure ν] (h_open : ∀ U : Set X, IsOpen U → μ U ≤ ν U) :
    μ = ν := by
  have h_all : ∀ B : Set X, μ B ≤ ν B := fun B ↦ by
    rw [B.measure_eq_iInf_isOpen ν]
    exact le_iInf fun U ↦ le_iInf fun hBU ↦ le_iInf fun hU ↦ (measure_mono hBU).trans (h_open U hU)
  ext B hB
  have hle1 : μ.real B ≤ ν.real B := ENNReal.toReal_mono (measure_ne_top ν B) (h_all B)
  have hle2 : μ.real Bᶜ ≤ ν.real Bᶜ := ENNReal.toReal_mono (measure_ne_top ν Bᶜ) (h_all Bᶜ)
  have hsum_μ : μ.real B + μ.real Bᶜ = 1 := by
    rw [← measureReal_union disjoint_compl_right hB.compl, union_compl_self, probReal_univ]
  have hsum_ν : ν.real B + ν.real Bᶜ = 1 := by
    rw [← measureReal_union disjoint_compl_right hB.compl, union_compl_self, probReal_univ]
  have hreal : μ.real B = ν.real B := by linarith
  rw [← MeasureTheory.ofReal_measureReal (μ := μ), ← MeasureTheory.ofReal_measureReal (μ := ν),
    hreal]

private def scalePiece {X : Type u} [MetricSpace X] (u : ℕ → X) (r : ℕ → ℝ) (k m : ℕ) : Set X :=
  disjointed (fun j ↦ Metric.ball (u j) (r k)) m

private lemma scalePiece_eq_disjointed {X : Type u} [MetricSpace X] (u : ℕ → X) (r : ℕ → ℝ)
    (k : ℕ) : scalePiece u r k = disjointed (fun j ↦ Metric.ball (u j) (r k)) := rfl

private lemma measurableSet_scalePiece {X : Type u} [MetricSpace X] [MeasurableSpace X]
    [BorelSpace X] (u : ℕ → X) (r : ℕ → ℝ) (k m : ℕ) :
    MeasurableSet (scalePiece u r k m) :=
  disjointedRec (p := MeasurableSet) (fun _ _ ht ↦ ht.diff measurableSet_ball) measurableSet_ball

private lemma pairwise_disjoint_scalePiece {X : Type u} [MetricSpace X] (u : ℕ → X) (r : ℕ → ℝ)
    (k : ℕ) : Pairwise (Disjoint on scalePiece u r k) :=
  disjoint_disjointed _

private lemma scalePiece_subset_ball {X : Type u} [MetricSpace X] (u : ℕ → X) (r : ℕ → ℝ)
    (k m : ℕ) : scalePiece u r k m ⊆ Metric.ball (u m) (r k) :=
  disjointed_subset _ _

private lemma iUnion_scalePiece {X : Type u} [MetricSpace X] {u : ℕ → X} {r : ℕ → ℝ}
    (hu : DenseRange u) {k : ℕ} (hr : 0 < r k) :
    (⋃ m, scalePiece u r k m) = Set.univ := by
  rw [scalePiece_eq_disjointed, iUnion_disjointed, eq_univ_iff_forall]
  intro x
  obtain ⟨m, hm⟩ := Metric.denseRange_iff.mp hu x (r k) hr
  exact mem_iUnion.mpr ⟨m, by simpa [dist_comm] using hm⟩

private lemma null_frontier_scalePiece {X : Type u} [MetricSpace X] [MeasurableSpace X]
    {u : ℕ → X} {r : ℕ → ℝ} {μ : Measure X} {k : ℕ}
    (hnull : ∀ m, μ (frontier (Metric.ball (u m) (r k))) = 0) (m : ℕ) :
    μ (frontier (scalePiece u r k m)) = 0 := by
  refine disjointedRec (p := fun t ↦ μ (frontier t) = 0) (fun t j ht ↦ ?_) (hnull m)
  rw [Set.sdiff_eq]
  exact null_frontier_inter ht (by rw [frontier_compl]; exact hnull j)

private lemma dist_le_of_mem_closure_scalePiece {X : Type u} [MetricSpace X] {u : ℕ → X}
    {r : ℕ → ℝ} {k m : ℕ} (hr : r k ≤ (1 / 2 : ℝ) ^ (k + 1)) {y z : X}
    (hy : y ∈ closure (scalePiece u r k m)) (hz : z ∈ closure (scalePiece u r k m)) :
    dist y z ≤ (1 / 2 : ℝ) ^ k := by
  have hsub : closure (scalePiece u r k m) ⊆ Metric.closedBall (u m) (r k) :=
    (closure_mono (scalePiece_subset_ball u r k m)).trans Metric.closure_ball_subset_closedBall
  have hy' : dist y (u m) ≤ r k := Metric.mem_closedBall.mp (hsub hy)
  have hz' : dist (u m) z ≤ r k := by
    rw [dist_comm]
    exact Metric.mem_closedBall.mp (hsub hz)
  have htwo : 2 * (1 / 2 : ℝ) ^ (k + 1) = (1 / 2 : ℝ) ^ k := by ring
  calc
    dist y z ≤ dist y (u m) + dist (u m) z := dist_triangle y (u m) z
    _ ≤ r k + r k := add_le_add hy' hz'
    _ ≤ 2 * (1 / 2 : ℝ) ^ (k + 1) := by linarith
    _ = (1 / 2 : ℝ) ^ k := htwo

private def cellAux {X : Type u} [MetricSpace X] (u : ℕ → X) (r : ℕ → ℝ) : ℕ → List ℕ → Set X
  | _, [] => Set.univ
  | k, m :: w => scalePiece u r k m ∩ cellAux u r (k + 1) w

private def cell {X : Type u} [MetricSpace X] (u : ℕ → X) (r : ℕ → ℝ) (w : List ℕ) : Set X :=
  cellAux u r 0 w

private lemma cellAux_append_singleton {X : Type u} [MetricSpace X] (u : ℕ → X) (r : ℕ → ℝ) :
    ∀ (w : List ℕ) (k m : ℕ),
      cellAux u r k (w ++ [m]) = cellAux u r k w ∩ scalePiece u r (k + w.length) m
  | [], k, m => by simp [cellAux]
  | a :: w, k, m => by
      simp only [List.cons_append, cellAux, cellAux_append_singleton u r w (k + 1) m,
        List.length_cons]
      have hk : k + 1 + w.length = k + (w.length + 1) := by omega
      rw [hk, Set.inter_assoc]

private lemma cell_nil {X : Type u} [MetricSpace X] (u : ℕ → X) (r : ℕ → ℝ) :
    cell u r [] = Set.univ := rfl

private lemma cell_append_singleton {X : Type u} [MetricSpace X] (u : ℕ → X) (r : ℕ → ℝ)
    (w : List ℕ) (m : ℕ) :
    cell u r (w ++ [m]) = cell u r w ∩ scalePiece u r w.length m := by
  simpa [cell] using cellAux_append_singleton u r w 0 m

private lemma measurableSet_cell {X : Type u} [MetricSpace X] [MeasurableSpace X] [BorelSpace X]
    (u : ℕ → X) (r : ℕ → ℝ) (w : List ℕ) :
    MeasurableSet (cell u r w) := by
  induction w using List.reverseRecOn with
  | nil => exact MeasurableSet.univ
  | append_singleton w m ih =>
      rw [cell_append_singleton]
      exact ih.inter (measurableSet_scalePiece u r w.length m)

private lemma null_frontier_cell {X : Type u} [MetricSpace X] [MeasurableSpace X]
    {u : ℕ → X} {r : ℕ → ℝ} {μ : Measure X}
    (hnull : ∀ k m, μ (frontier (Metric.ball (u m) (r k))) = 0) (w : List ℕ) :
    μ (frontier (cell u r w)) = 0 := by
  induction w using List.reverseRecOn with
  | nil => simp [cell_nil]
  | append_singleton w m ih =>
      rw [cell_append_singleton]
      exact null_frontier_inter ih (null_frontier_scalePiece (hnull w.length) m)

private lemma pairwise_disjoint_cell_append {X : Type u} [MetricSpace X] (u : ℕ → X) (r : ℕ → ℝ)
    (w : List ℕ) : Pairwise (Disjoint on fun m ↦ cell u r (w ++ [m])) := by
  intro i j hij
  simp only [Function.onFun, cell_append_singleton]
  exact (pairwise_disjoint_scalePiece u r w.length hij).mono inter_subset_right inter_subset_right

private lemma iUnion_cell_append {X : Type u} [MetricSpace X] {u : ℕ → X} {r : ℕ → ℝ}
    (hu : DenseRange u) (hr : ∀ k, 0 < r k) (w : List ℕ) :
    (⋃ m, cell u r (w ++ [m])) = cell u r w := by
  simp_rw [cell_append_singleton, ← inter_iUnion, iUnion_scalePiece hu (hr w.length), inter_univ]

private lemma cell_subset_of_isPrefix {X : Type u} [MetricSpace X] (u : ℕ → X) (r : ℕ → ℝ)
    {w₁ w₂ : List ℕ} (h : w₁ <+: w₂) : cell u r w₂ ⊆ cell u r w₁ := by
  rcases h with ⟨t, rfl⟩
  induction t using List.reverseRecOn with
  | nil => simp
  | append_singleton t m ih =>
      rw [← List.append_assoc, cell_append_singleton]
      exact inter_subset_left.trans ih

private lemma disjoint_cell_of_length_eq {X : Type u} [MetricSpace X] (u : ℕ → X) (r : ℕ → ℝ) :
    ∀ {w₁ w₂ : List ℕ}, w₁.length = w₂.length → w₁ ≠ w₂ →
      Disjoint (cell u r w₁) (cell u r w₂) := by
  intro w₁
  induction w₁ using List.reverseRecOn with
  | nil =>
      intro w₂ hlen hne
      cases List.length_eq_zero_iff.mp hlen.symm
      exact (hne rfl).elim
  | append_singleton u₁ m₁ ih =>
      intro w₂ hlen hne
      induction w₂ using List.reverseRecOn with
      | nil => simp at hlen
      | append_singleton u₂ m₂ _ =>
          simp only [List.length_append, List.length_singleton, Nat.add_right_cancel_iff] at hlen
          by_cases hu : u₁ = u₂
          · subst hu
            have hm : m₁ ≠ m₂ := fun hm ↦ hne (by simp [hm])
            exact pairwise_disjoint_cell_append u r u₁ hm
          · exact (ih hlen hu).mono (cell_subset_of_isPrefix u r ⟨[m₁], rfl⟩)
              (cell_subset_of_isPrefix u r ⟨[m₂], rfl⟩)

private lemma disjoint_cell_of_not_isPrefix {X : Type u} [MetricSpace X] (u : ℕ → X) (r : ℕ → ℝ)
    {w₁ w₂ : List ℕ} (h12 : ¬ w₁ <+: w₂) (h21 : ¬ w₂ <+: w₁) :
    Disjoint (cell u r w₁) (cell u r w₂) := by
  let k := min w₁.length w₂.length
  have hv1 : w₁.take k <+: w₁ := List.take_prefix k w₁
  have hv2 : w₂.take k <+: w₂ := List.take_prefix k w₂
  have hlen1 : (w₁.take k).length = k := by simp [k]
  have hlen2 : (w₂.take k).length = k := by simp [k]
  have hne : w₁.take k ≠ w₂.take k := by
    intro heq
    rcases le_total w₁.length w₂.length with hle | hle
    · have h1 : w₁.take k = w₁ := by simp [k, min_eq_left hle]
      exact h12 ((h1.symm.trans heq) ▸ hv2)
    · have h2 : w₂.take k = w₂ := by simp [k, min_eq_right hle]
      exact h21 ((h2.symm.trans heq.symm) ▸ hv1)
  exact (disjoint_cell_of_length_eq u r (hlen1.trans hlen2.symm) hne).mono
    (cell_subset_of_isPrefix u r hv1) (cell_subset_of_isPrefix u r hv2)

private lemma dist_le_of_mem_closure_cell {X : Type u} [MetricSpace X] {u : ℕ → X} {r : ℕ → ℝ}
    (hr : ∀ k, r k ≤ (1 / 2 : ℝ) ^ (k + 1)) {w : List ℕ} (hw : 1 ≤ w.length) {y z : X}
    (hy : y ∈ closure (cell u r w)) (hz : z ∈ closure (cell u r w)) :
    dist y z ≤ (1 / 2 : ℝ) ^ (w.length - 1) := by
  induction w using List.reverseRecOn with
  | nil => simp at hw
  | append_singleton w₀ m _ =>
      have hsub : closure (cell u r (w₀ ++ [m])) ⊆ closure (scalePiece u r w₀.length m) := by
        rw [cell_append_singleton]
        exact closure_mono inter_subset_right
      simpa using dist_le_of_mem_closure_scalePiece (hr w₀.length) (hsub hy) (hsub hz)

/-! ### Interval endpoints and word coding on `[0, 1)` -/

private noncomputable def leftEndRev {X : Type u} [MetricSpace X] [MeasurableSpace X]
    (u : ℕ → X) (r : ℕ → ℝ) (Q : Measure X) : List ℕ → ℝ
  | [] => 0
  | m :: revW =>
      leftEndRev u r Q revW + ∑ j ∈ Finset.range m, Q.real (cell u r (revW.reverse ++ [j]))

private noncomputable def leftEnd {X : Type u} [MetricSpace X] [MeasurableSpace X]
    (u : ℕ → X) (r : ℕ → ℝ) (Q : Measure X) (w : List ℕ) : ℝ :=
  leftEndRev u r Q w.reverse

private noncomputable def rightEnd {X : Type u} [MetricSpace X] [MeasurableSpace X]
    (u : ℕ → X) (r : ℕ → ℝ) (Q : Measure X) (w : List ℕ) : ℝ :=
  leftEnd u r Q w + Q.real (cell u r w)

private lemma leftEnd_nil {X : Type u} [MetricSpace X] [MeasurableSpace X] (u : ℕ → X)
    (r : ℕ → ℝ) (Q : Measure X) : leftEnd u r Q [] = 0 := rfl

private lemma rightEnd_nil {X : Type u} [MetricSpace X] [MeasurableSpace X] (u : ℕ → X)
    (r : ℕ → ℝ) (Q : Measure X) [IsProbabilityMeasure Q] : rightEnd u r Q [] = 1 := by
  simp [rightEnd, leftEnd, leftEndRev, cell_nil]

private lemma leftEnd_append_singleton {X : Type u} [MetricSpace X] [MeasurableSpace X]
    (u : ℕ → X) (r : ℕ → ℝ) (Q : Measure X) (w : List ℕ) (m : ℕ) :
    leftEnd u r Q (w ++ [m]) =
      leftEnd u r Q w + ∑ j ∈ Finset.range m, Q.real (cell u r (w ++ [j])) := by
  simp [leftEnd, leftEndRev]

private lemma leftEnd_append_zero {X : Type u} [MetricSpace X] [MeasurableSpace X] (u : ℕ → X)
    (r : ℕ → ℝ) (Q : Measure X) (w : List ℕ) :
    leftEnd u r Q (w ++ [0]) = leftEnd u r Q w := by
  simp [leftEnd_append_singleton]

private lemma leftEnd_append_succ {X : Type u} [MetricSpace X] [MeasurableSpace X] (u : ℕ → X)
    (r : ℕ → ℝ) (Q : Measure X) (w : List ℕ) (m : ℕ) :
    leftEnd u r Q (w ++ [m + 1]) = rightEnd u r Q (w ++ [m]) := by
  rw [leftEnd_append_singleton, Finset.sum_range_succ, ← add_assoc, ← leftEnd_append_singleton,
    rightEnd]

private lemma monotone_leftEnd_append {X : Type u} [MetricSpace X] [MeasurableSpace X]
    (u : ℕ → X) (r : ℕ → ℝ) (Q : Measure X) (w : List ℕ) :
    Monotone (fun m ↦ leftEnd u r Q (w ++ [m])) := by
  refine monotone_nat_of_le_succ fun m ↦ ?_
  rw [leftEnd_append_succ, rightEnd]
  linarith [measureReal_nonneg (μ := Q) (s := cell u r (w ++ [m]))]

private lemma hasSum_measureReal_cell_append {X : Type u} [MetricSpace X] [MeasurableSpace X]
    [BorelSpace X] {u : ℕ → X} {r : ℕ → ℝ} (hu : DenseRange u) (hr : ∀ k, 0 < r k) (Q : Measure X)
    [IsFiniteMeasure Q] (w : List ℕ) :
    HasSum (fun m ↦ Q.real (cell u r (w ++ [m]))) (Q.real (cell u r w)) := by
  have h_enn : HasSum (fun m ↦ Q (cell u r (w ++ [m]))) (Q (cell u r w)) := by
    rw [← iUnion_cell_append hu hr w,
      measure_iUnion (pairwise_disjoint_cell_append u r w)
        (fun m ↦ measurableSet_cell u r (w ++ [m]))]
    exact CompleteLattice.summable.hasSum
  have hne_top : ∑' m, Q (cell u r (w ++ [m])) ≠ ⊤ := by
    rw [h_enn.tsum_eq]
    exact measure_ne_top Q _
  have htsum : ∑' m, (Q (cell u r (w ++ [m]))).toReal = Q.real (cell u r w) := by
    rw [← ENNReal.tsum_toReal_eq (fun m ↦ measure_ne_top Q _), h_enn.tsum_eq, Measure.real]
  simpa only [Measure.real, htsum] using ENNReal.hasSum_toReal hne_top

private lemma tendsto_leftEnd_append {X : Type u} [MetricSpace X] [MeasurableSpace X]
    [BorelSpace X] {u : ℕ → X} {r : ℕ → ℝ} (hu : DenseRange u) (hr : ∀ k, 0 < r k) (Q : Measure X)
    [IsFiniteMeasure Q] (w : List ℕ) :
    Tendsto (fun m ↦ leftEnd u r Q (w ++ [m])) atTop (𝓝 (rightEnd u r Q w)) := by
  simp_rw [leftEnd_append_singleton]
  exact tendsto_const_nhds.add (hasSum_measureReal_cell_append hu hr Q w).tendsto_sum_nat

private lemma rightEnd_append_le {X : Type u} [MetricSpace X] [MeasurableSpace X] [BorelSpace X]
    {u : ℕ → X} {r : ℕ → ℝ} (hu : DenseRange u) (hr : ∀ k, 0 < r k) (Q : Measure X)
    [IsFiniteMeasure Q] (w : List ℕ) (m : ℕ) :
    rightEnd u r Q (w ++ [m]) ≤ rightEnd u r Q w := by
  rw [← leftEnd_append_succ]
  exact (monotone_leftEnd_append u r Q w).ge_of_tendsto (tendsto_leftEnd_append hu hr Q w) (m + 1)

private lemma Ico_ends_append_subset {X : Type u} [MetricSpace X] [MeasurableSpace X]
    [BorelSpace X] {u : ℕ → X} {r : ℕ → ℝ} (hu : DenseRange u) (hr : ∀ k, 0 < r k) (Q : Measure X)
    [IsFiniteMeasure Q] (w : List ℕ) (m : ℕ) :
    Set.Ico (leftEnd u r Q (w ++ [m])) (rightEnd u r Q (w ++ [m])) ⊆
      Set.Ico (leftEnd u r Q w) (rightEnd u r Q w) := by
  refine Set.Ico_subset_Ico ?_ (rightEnd_append_le hu hr Q w m)
  simpa [leftEnd_append_zero] using monotone_leftEnd_append u r Q w (Nat.zero_le m)

private lemma Ico_ends_subset_of_isPrefix {X : Type u} [MetricSpace X] [MeasurableSpace X]
    [BorelSpace X] {u : ℕ → X} {r : ℕ → ℝ} (hu : DenseRange u) (hr : ∀ k, 0 < r k) (Q : Measure X)
    [IsFiniteMeasure Q] {w₁ w₂ : List ℕ} (h : w₁ <+: w₂) :
    Set.Ico (leftEnd u r Q w₂) (rightEnd u r Q w₂) ⊆
      Set.Ico (leftEnd u r Q w₁) (rightEnd u r Q w₁) := by
  rcases h with ⟨t, rfl⟩
  induction t using List.reverseRecOn with
  | nil => simp
  | append_singleton t m ih =>
      rw [← List.append_assoc]
      exact (Ico_ends_append_subset hu hr Q (w₁ ++ t) m).trans ih

private lemma Ico_ends_subset_Ico_zero_one {X : Type u} [MetricSpace X] [MeasurableSpace X]
    [BorelSpace X] {u : ℕ → X} {r : ℕ → ℝ} (hu : DenseRange u) (hr : ∀ k, 0 < r k) (Q : Measure X)
    [IsProbabilityMeasure Q] (w : List ℕ) :
    Set.Ico (leftEnd u r Q w) (rightEnd u r Q w) ⊆ Set.Ico (0 : ℝ) 1 := by
  simpa [leftEnd_nil, rightEnd_nil] using Ico_ends_subset_of_isPrefix hu hr Q List.nil_prefix

private lemma pairwise_disjoint_Ico_ends_append {X : Type u} [MetricSpace X] [MeasurableSpace X]
    (u : ℕ → X) (r : ℕ → ℝ) (Q : Measure X) (w : List ℕ) :
    Pairwise (Disjoint on fun m ↦
      Set.Ico (leftEnd u r Q (w ++ [m])) (rightEnd u r Q (w ++ [m]))) := by
  have hlt : ∀ {i j : ℕ}, i < j →
      Disjoint (Set.Ico (leftEnd u r Q (w ++ [i])) (rightEnd u r Q (w ++ [i])))
        (Set.Ico (leftEnd u r Q (w ++ [j])) (rightEnd u r Q (w ++ [j]))) := by
    intro i j hij
    rw [Set.disjoint_iff_inter_eq_empty, Set.Ico_inter_Ico, Set.Ico_eq_empty_iff]
    push Not
    have hle : rightEnd u r Q (w ++ [i]) ≤ leftEnd u r Q (w ++ [j]) := by
      rw [← leftEnd_append_succ]
      exact monotone_leftEnd_append u r Q w hij
    exact le_trans (min_le_left _ _) (hle.trans (le_max_right _ _))
  intro i j hij
  rcases lt_or_gt_of_ne hij with h | h
  · exact hlt h
  · exact (hlt h).symm

private lemma disjoint_Ico_ends_of_length_eq {X : Type u} [MetricSpace X] [MeasurableSpace X]
    [BorelSpace X] {u : ℕ → X} {r : ℕ → ℝ} (hu : DenseRange u) (hr : ∀ k, 0 < r k) (Q : Measure X)
    [IsFiniteMeasure Q] :
    ∀ {w₁ w₂ : List ℕ}, w₁.length = w₂.length → w₁ ≠ w₂ →
      Disjoint (Set.Ico (leftEnd u r Q w₁) (rightEnd u r Q w₁))
        (Set.Ico (leftEnd u r Q w₂) (rightEnd u r Q w₂)) := by
  intro w₁
  induction w₁ using List.reverseRecOn with
  | nil =>
      intro w₂ hlen hne
      cases List.length_eq_zero_iff.mp hlen.symm
      exact (hne rfl).elim
  | append_singleton u₁ m₁ ih =>
      intro w₂ hlen hne
      induction w₂ using List.reverseRecOn with
      | nil => simp at hlen
      | append_singleton u₂ m₂ _ =>
          simp only [List.length_append, List.length_singleton, Nat.add_right_cancel_iff] at hlen
          by_cases hu_eq : u₁ = u₂
          · subst hu_eq
            have hm : m₁ ≠ m₂ := fun hm ↦ hne (by simp [hm])
            exact pairwise_disjoint_Ico_ends_append u r Q u₁ hm
          · exact (ih hlen hu_eq).mono (Ico_ends_append_subset hu hr Q u₁ m₁)
              (Ico_ends_append_subset hu hr Q u₂ m₂)

private lemma exists_mem_Ico_ends_append {X : Type u} [MetricSpace X] [MeasurableSpace X]
    [BorelSpace X] {u : ℕ → X} {r : ℕ → ℝ} (hu : DenseRange u) (hr : ∀ k, 0 < r k) (Q : Measure X)
    [IsFiniteMeasure Q] (w : List ℕ) {ω : ℝ}
    (hω : ω ∈ Set.Ico (leftEnd u r Q w) (rightEnd u r Q w)) :
    ∃ m : ℕ, ω ∈ Set.Ico (leftEnd u r Q (w ++ [m])) (rightEnd u r Q (w ++ [m])) := by
  classical
  have hex : ∃ n : ℕ, ω < leftEnd u r Q (w ++ [n]) :=
    ((tendsto_leftEnd_append hu hr Q w).eventually (Ioi_mem_nhds hω.2)).exists
  have hn_lt : ω < leftEnd u r Q (w ++ [Nat.find hex]) := Nat.find_spec hex
  have hn_ne : Nat.find hex ≠ 0 := by
    intro h0
    rw [h0, leftEnd_append_zero] at hn_lt
    exact not_lt_of_ge hω.1 hn_lt
  obtain ⟨m, hm⟩ := Nat.exists_eq_succ_of_ne_zero hn_ne
  refine ⟨m, ?_, ?_⟩
  · exact not_lt.mp (Nat.find_min hex (hm ▸ Nat.lt_succ_self m))
  · rw [← leftEnd_append_succ]
    simpa [hm] using hn_lt

private noncomputable def nextDigit {X : Type u} [MetricSpace X] [MeasurableSpace X]
    (u : ℕ → X) (r : ℕ → ℝ) (Q : Measure X) (w : List ℕ) (ω : ℝ) : ℕ := by
  classical
  exact if h : ∃ m : ℕ, ω ∈ Set.Ico (leftEnd u r Q (w ++ [m])) (rightEnd u r Q (w ++ [m])) then
    Nat.find h
  else 0

private lemma mem_Ico_ends_nextDigit {X : Type u} [MetricSpace X] [MeasurableSpace X]
    {u : ℕ → X} {r : ℕ → ℝ} {Q : Measure X} {w : List ℕ} {ω : ℝ}
    (hex : ∃ m : ℕ, ω ∈ Set.Ico (leftEnd u r Q (w ++ [m])) (rightEnd u r Q (w ++ [m]))) :
    ω ∈ Set.Ico (leftEnd u r Q (w ++ [nextDigit u r Q w ω]))
      (rightEnd u r Q (w ++ [nextDigit u r Q w ω])) := by
  classical
  have hdef : nextDigit u r Q w ω =
      if h : ∃ m : ℕ, ω ∈ Set.Ico (leftEnd u r Q (w ++ [m])) (rightEnd u r Q (w ++ [m])) then
        Nat.find h
      else 0 := rfl
  rw [hdef]
  split_ifs
  exact Nat.find_spec hex

private noncomputable def wordAt {X : Type u} [MetricSpace X] [MeasurableSpace X]
    (u : ℕ → X) (r : ℕ → ℝ) (Q : Measure X) : ℕ → ℝ → List ℕ
  | 0, _ => []
  | k + 1, ω =>
      let w := wordAt u r Q k ω
      w ++ [nextDigit u r Q w ω]

private lemma length_wordAt {X : Type u} [MetricSpace X] [MeasurableSpace X] (u : ℕ → X)
    (r : ℕ → ℝ) (Q : Measure X) (k : ℕ) (ω : ℝ) :
    (wordAt u r Q k ω).length = k := by
  induction k with
  | zero => rfl
  | succ k ih => simp [wordAt, ih]

private lemma wordAt_isPrefix {X : Type u} [MetricSpace X] [MeasurableSpace X] (u : ℕ → X)
    (r : ℕ → ℝ) (Q : Measure X) {k n : ℕ} (hkn : k ≤ n) (ω : ℝ) :
    wordAt u r Q k ω <+: wordAt u r Q n ω := by
  obtain ⟨d, rfl⟩ := Nat.exists_eq_add_of_le hkn
  clear hkn
  induction d with
  | zero => simp
  | succ d ih =>
      rw [Nat.add_succ, wordAt]
      exact ih.trans ⟨[nextDigit u r Q (wordAt u r Q (k + d) ω) ω], rfl⟩

private lemma mem_Ico_ends_wordAt {X : Type u} [MetricSpace X] [MeasurableSpace X] [BorelSpace X]
    {u : ℕ → X} {r : ℕ → ℝ} (hu : DenseRange u) (hr : ∀ k, 0 < r k) (Q : Measure X)
    [IsProbabilityMeasure Q] (k : ℕ) {ω : ℝ} (hω : ω ∈ Set.Ico (0 : ℝ) 1) :
    ω ∈ Set.Ico (leftEnd u r Q (wordAt u r Q k ω)) (rightEnd u r Q (wordAt u r Q k ω)) := by
  induction k with
  | zero => simpa [wordAt, leftEnd_nil, rightEnd_nil] using hω
  | succ k ih =>
      simp only [wordAt]
      exact mem_Ico_ends_nextDigit (exists_mem_Ico_ends_append hu hr Q (wordAt u r Q k ω) ih)

private lemma wordAt_eq_of_mem_Ico_ends {X : Type u} [MetricSpace X] [MeasurableSpace X]
    [BorelSpace X] {u : ℕ → X} {r : ℕ → ℝ} (hu : DenseRange u) (hr : ∀ k, 0 < r k) (Q : Measure X)
    [IsProbabilityMeasure Q] {w : List ℕ} {k : ℕ} {ω : ℝ} (hlen : w.length = k)
    (hω : ω ∈ Set.Ico (leftEnd u r Q w) (rightEnd u r Q w)) :
    wordAt u r Q k ω = w := by
  have hω01 : ω ∈ Set.Ico (0 : ℝ) 1 := Ico_ends_subset_Ico_zero_one hu hr Q w hω
  have hω' := mem_Ico_ends_wordAt hu hr Q k hω01
  by_contra hne
  have hdisj := disjoint_Ico_ends_of_length_eq hu hr Q
    ((length_wordAt u r Q k ω).trans hlen.symm) hne
  exact Set.disjoint_left.mp hdisj hω' hω

private lemma cell_wordAt_nonempty {X : Type u} [MetricSpace X] [MeasurableSpace X] [BorelSpace X]
    {u : ℕ → X} {r : ℕ → ℝ} (hu : DenseRange u) (hr : ∀ k, 0 < r k) (Q : Measure X)
    [IsProbabilityMeasure Q] (k : ℕ) {ω : ℝ} (hω : ω ∈ Set.Ico (0 : ℝ) 1) :
    (cell u r (wordAt u r Q k ω)).Nonempty := by
  have hmem := mem_Ico_ends_wordAt hu hr Q k hω
  have hpos : 0 < Q.real (cell u r (wordAt u r Q k ω)) := by
    have hlt : leftEnd u r Q (wordAt u r Q k ω) < rightEnd u r Q (wordAt u r Q k ω) :=
      hmem.1.trans_lt hmem.2
    rw [rightEnd] at hlt
    linarith
  by_contra! hempty
  simp [hempty] at hpos

private lemma volume_Ico_ends {X : Type u} [MetricSpace X] [MeasurableSpace X] (u : ℕ → X)
    (r : ℕ → ℝ) (Q : Measure X) [IsFiniteMeasure Q] (w : List ℕ) :
    volume (Set.Ico (leftEnd u r Q w) (rightEnd u r Q w)) = Q (cell u r w) := by
  rw [Real.volume_Ico, rightEnd, add_sub_cancel_left, MeasureTheory.ofReal_measureReal]

/-! ### Representative approximations, pointwise limit, and exact pushforward law -/

private noncomputable def repPt {X : Type u} [MetricSpace X] (u : ℕ → X) (r : ℕ → ℝ) (x₀ : X)
    (w : List ℕ) : X := by
  classical
  exact if h : (cell u r w).Nonempty then h.some else x₀

private lemma repPt_mem_cell {X : Type u} [MetricSpace X] {u : ℕ → X} {r : ℕ → ℝ} {x₀ : X}
    {w : List ℕ} (h : (cell u r w).Nonempty) : repPt u r x₀ w ∈ cell u r w := by
  classical
  have hdef : repPt u r x₀ w = if h' : (cell u r w).Nonempty then h'.some else x₀ := rfl
  rw [hdef]
  split_ifs
  exact h.some_mem

private noncomputable def approxY {X : Type u} [MetricSpace X] [MeasurableSpace X]
    (u : ℕ → X) (r : ℕ → ℝ) (x₀ : X) (Q : Measure X) (k : ℕ) (ω : ℝ) : X := by
  classical
  exact if ω ∈ Set.Ico (0 : ℝ) 1 then repPt u r x₀ (wordAt u r Q k ω) else x₀

private lemma measurable_approxY {X : Type u} [MetricSpace X] [MeasurableSpace X] [BorelSpace X]
    {u : ℕ → X} {r : ℕ → ℝ} (hu : DenseRange u) (hr : ∀ k, 0 < r k) (x₀ : X) (Q : Measure X)
    [IsProbabilityMeasure Q] (k : ℕ) :
    Measurable (approxY u r x₀ Q k) := by
  classical
  intro S _
  have hpre : approxY u r x₀ Q k ⁻¹' S =
      (if x₀ ∈ S then (Set.Ico (0 : ℝ) 1)ᶜ else ∅) ∪
        ⋃ w : {w : List ℕ // w.length = k ∧ repPt u r x₀ w ∈ S},
          Set.Ico (leftEnd u r Q w.1) (rightEnd u r Q w.1) := by
    ext ω
    simp only [mem_preimage, approxY, mem_union, mem_iUnion, Subtype.exists]
    by_cases hω : ω ∈ Set.Ico (0 : ℝ) 1
    · have hnotc : ω ∉ (if x₀ ∈ S then (Set.Ico (0 : ℝ) 1)ᶜ else ∅) := by
        split_ifs <;> simp [hω]
      simp only [hω, ite_true, hnotc, false_or]
      constructor
      · intro hrep
        exact ⟨wordAt u r Q k ω, ⟨length_wordAt u r Q k ω, hrep⟩,
          mem_Ico_ends_wordAt hu hr Q k hω⟩
      · rintro ⟨w, ⟨hlen, hrep⟩, hwω⟩
        rwa [wordAt_eq_of_mem_Ico_ends hu hr Q hlen hwω]
    · simp only [hω, ite_false]
      have hno_w : ¬ ∃ a : List ℕ, ∃ _ : a.length = k ∧ repPt u r x₀ a ∈ S,
          ω ∈ Set.Ico (leftEnd u r Q a) (rightEnd u r Q a) := by
        rintro ⟨w, -, hwω⟩
        exact hω (Ico_ends_subset_Ico_zero_one hu hr Q w hwω)
      simp only [hno_w, or_false]
      split_ifs with hx₀ <;> simp [hx₀, hω]
  rw [hpre]
  refine MeasurableSet.union ?_ (MeasurableSet.iUnion fun _ ↦ measurableSet_Ico)
  split_ifs
  exacts [measurableSet_Ico.compl, MeasurableSet.empty]

private lemma approxY_mem_cell_of_le {X : Type u} [MetricSpace X] [MeasurableSpace X]
    [BorelSpace X] {u : ℕ → X} {r : ℕ → ℝ} (hu : DenseRange u) (hr : ∀ k, 0 < r k) (x₀ : X)
    (Q : Measure X) [IsProbabilityMeasure Q] {k n : ℕ} (hkn : k ≤ n) {ω : ℝ}
    (hω : ω ∈ Set.Ico (0 : ℝ) 1) :
    approxY u r x₀ Q n ω ∈ cell u r (wordAt u r Q k ω) := by
  have h1 : approxY u r x₀ Q n ω = repPt u r x₀ (wordAt u r Q n ω) := by simp [approxY, hω]
  rw [h1]
  exact cell_subset_of_isPrefix u r (wordAt_isPrefix u r Q hkn ω)
    (repPt_mem_cell (cell_wordAt_nonempty hu hr Q n hω))

private lemma cauchySeq_approxY {X : Type u} [MetricSpace X] [MeasurableSpace X] [BorelSpace X]
    {u : ℕ → X} {r : ℕ → ℝ} (hu : DenseRange u) (hr_pos : ∀ k, 0 < r k)
    (hr_ub : ∀ k, r k ≤ (1 / 2 : ℝ) ^ (k + 1)) (x₀ : X) (Q : Measure X) [IsProbabilityMeasure Q]
    (ω : ℝ) : CauchySeq (fun n ↦ approxY u r x₀ Q n ω) := by
  by_cases hω : ω ∈ Set.Ico (0 : ℝ) 1
  · rw [Metric.cauchySeq_iff]
    intro ε hε
    obtain ⟨m, hm⟩ := exists_pow_lt_of_lt_one hε (by norm_num : (1 / 2 : ℝ) < 1)
    refine ⟨m + 1, fun n₁ hn₁ n₂ hn₂ ↦ ?_⟩
    have hlen : 1 ≤ (wordAt u r Q (m + 1) ω).length := by simp [length_wordAt]
    have hy : approxY u r x₀ Q n₁ ω ∈ closure (cell u r (wordAt u r Q (m + 1) ω)) :=
      subset_closure (approxY_mem_cell_of_le hu hr_pos x₀ Q hn₁ hω)
    have hz : approxY u r x₀ Q n₂ ω ∈ closure (cell u r (wordAt u r Q (m + 1) ω)) :=
      subset_closure (approxY_mem_cell_of_le hu hr_pos x₀ Q hn₂ hω)
    have hd := dist_le_of_mem_closure_cell hr_ub hlen hy hz
    rw [length_wordAt] at hd
    exact hd.trans_lt hm
  · have hconst : (fun n ↦ approxY u r x₀ Q n ω) = fun _ ↦ x₀ := by
      ext n
      simp [approxY, hω]
    rw [hconst]
    exact cauchySeq_const x₀

private noncomputable def limitY {X : Type u} [MetricSpace X] [CompleteSpace X]
    [MeasurableSpace X] [BorelSpace X] {u : ℕ → X} {r : ℕ → ℝ} (hu : DenseRange u)
    (hr_pos : ∀ k, 0 < r k) (hr_ub : ∀ k, r k ≤ (1 / 2 : ℝ) ^ (k + 1)) (x₀ : X)
    (Q : Measure X) [IsProbabilityMeasure Q] (ω : ℝ) : X :=
  (cauchySeq_tendsto_of_complete (cauchySeq_approxY hu hr_pos hr_ub x₀ Q ω)).choose

private lemma tendsto_approxY {X : Type u} [MetricSpace X] [CompleteSpace X] [MeasurableSpace X]
    [BorelSpace X] {u : ℕ → X} {r : ℕ → ℝ} (hu : DenseRange u) (hr_pos : ∀ k, 0 < r k)
    (hr_ub : ∀ k, r k ≤ (1 / 2 : ℝ) ^ (k + 1)) (x₀ : X) (Q : Measure X) [IsProbabilityMeasure Q]
    (ω : ℝ) :
    Tendsto (fun n ↦ approxY u r x₀ Q n ω) atTop (𝓝 (limitY hu hr_pos hr_ub x₀ Q ω)) :=
  (cauchySeq_tendsto_of_complete (cauchySeq_approxY hu hr_pos hr_ub x₀ Q ω)).choose_spec

private lemma measurable_limitY {X : Type u} [MetricSpace X] [CompleteSpace X] [MeasurableSpace X]
    [BorelSpace X] {u : ℕ → X} {r : ℕ → ℝ} (hu : DenseRange u) (hr_pos : ∀ k, 0 < r k)
    (hr_ub : ∀ k, r k ≤ (1 / 2 : ℝ) ^ (k + 1)) (x₀ : X) (Q : Measure X) [IsProbabilityMeasure Q] :
    Measurable (limitY hu hr_pos hr_ub x₀ Q) :=
  measurable_of_tendsto_metrizable (fun n ↦ measurable_approxY hu hr_pos x₀ Q n)
    (tendsto_pi_nhds.mpr (tendsto_approxY hu hr_pos hr_ub x₀ Q))

private lemma limitY_mem_closure_cell_wordAt {X : Type u} [MetricSpace X] [CompleteSpace X]
    [MeasurableSpace X] [BorelSpace X] {u : ℕ → X} {r : ℕ → ℝ} (hu : DenseRange u)
    (hr_pos : ∀ k, 0 < r k) (hr_ub : ∀ k, r k ≤ (1 / 2 : ℝ) ^ (k + 1)) (x₀ : X)
    (Q : Measure X) [IsProbabilityMeasure Q] (k : ℕ) {ω : ℝ} (hω : ω ∈ Set.Ico (0 : ℝ) 1) :
    limitY hu hr_pos hr_ub x₀ Q ω ∈ closure (cell u r (wordAt u r Q k ω)) := by
  refine isClosed_closure.mem_of_tendsto (tendsto_approxY hu hr_pos hr_ub x₀ Q ω) ?_
  filter_upwards [eventually_ge_atTop k] with n hkn
  exact subset_closure (approxY_mem_cell_of_le hu hr_pos x₀ Q hkn hω)

private def minWords {X : Type u} [MetricSpace X] (u : ℕ → X) (r : ℕ → ℝ) (U : Set X) :
    Set (List ℕ) :=
  {v : List ℕ | closure (cell u r v) ⊆ U ∧
    ∀ w : List ℕ, w <+: v → w ≠ v → ¬ closure (cell u r w) ⊆ U}

private lemma not_isPrefix_of_mem_minWords {X : Type u} [MetricSpace X] {u : ℕ → X} {r : ℕ → ℝ}
    {U : Set X} {v₁ v₂ : List ℕ} (hv₁ : v₁ ∈ minWords u r U) (hv₂ : v₂ ∈ minWords u r U)
    (hne : v₁ ≠ v₂) : ¬ v₁ <+: v₂ :=
  fun hpre ↦ hv₂.2 v₁ hpre hne hv₁.1

private lemma exists_mem_minWords_of_isOpen {X : Type u} [MetricSpace X] [CompleteSpace X]
    [MeasurableSpace X] [BorelSpace X] {u : ℕ → X} {r : ℕ → ℝ} (hu : DenseRange u)
    (hr_pos : ∀ k, 0 < r k) (hr_ub : ∀ k, r k ≤ (1 / 2 : ℝ) ^ (k + 1)) (x₀ : X)
    (Q : Measure X) [IsProbabilityMeasure Q] {U : Set X} (hU : IsOpen U) {ω : ℝ}
    (hω : ω ∈ Set.Ico (0 : ℝ) 1) (hY : limitY hu hr_pos hr_ub x₀ Q ω ∈ U) :
    ∃ v ∈ minWords u r U, ω ∈ Set.Ico (leftEnd u r Q v) (rightEnd u r Q v) := by
  classical
  obtain ⟨ε, hε, hball⟩ := Metric.isOpen_iff.mp hU _ hY
  obtain ⟨m, hm⟩ := exists_pow_lt_of_lt_one hε (by norm_num : (1 / 2 : ℝ) < 1)
  have hex : ∃ j : ℕ, closure (cell u r (wordAt u r Q j ω)) ⊆ U := by
    refine ⟨m + 1, fun z hz ↦ hball (Metric.mem_ball.mpr ?_)⟩
    have hlen : 1 ≤ (wordAt u r Q (m + 1) ω).length := by simp [length_wordAt]
    have hy := limitY_mem_closure_cell_wordAt hu hr_pos hr_ub x₀ Q (m + 1) hω
    have hd := dist_le_of_mem_closure_cell hr_ub hlen hz hy
    rw [length_wordAt] at hd
    exact hd.trans_lt hm
  let j₀ := Nat.find hex
  refine ⟨wordAt u r Q j₀ ω, ⟨Nat.find_spec hex, ?_⟩, mem_Ico_ends_wordAt hu hr_pos Q j₀ hω⟩
  intro w hw_pre hw_ne
  have hlen_le : w.length ≤ j₀ := by
    simpa [length_wordAt] using hw_pre.length_le
  have hlen_lt : w.length < j₀ := lt_of_le_of_ne hlen_le fun hlen_eq ↦ hw_ne <| by
    rcases hw_pre with ⟨t, ht⟩
    have ht0 : t.length = 0 := by
      have := congr_arg List.length ht
      simp [length_wordAt] at this
      omega
    rw [List.length_eq_zero_iff.mp ht0, List.append_nil] at ht
    exact ht
  have hw_eq : w = wordAt u r Q w.length ω := by
    have h1 : w = (wordAt u r Q j₀ ω).take w.length := by
      rcases hw_pre with ⟨t, ht⟩
      rw [← ht, List.take_left]
    have h2 : wordAt u r Q w.length ω = (wordAt u r Q j₀ ω).take w.length := by
      rcases wordAt_isPrefix u r Q hlen_le ω with ⟨t, ht⟩
      rw [← ht]
      simp [length_wordAt]
    exact h1.trans h2.symm
  rw [hw_eq]
  exact Nat.find_min hex hlen_lt

private lemma map_limitY_eq {X : Type u} [MetricSpace X] [CompleteSpace X] [MeasurableSpace X]
    [BorelSpace X] {u : ℕ → X} {r : ℕ → ℝ} (hu : DenseRange u) (hr_pos : ∀ k, 0 < r k)
    (hr_ub : ∀ k, r k ≤ (1 / 2 : ℝ) ^ (k + 1)) (x₀ : X) (Q : Measure X) [IsProbabilityMeasure Q] :
    (volume.restrict (Set.Ico (0 : ℝ) 1)).map (limitY hu hr_pos hr_ub x₀ Q) = Q := by
  have hprob₀ : IsProbabilityMeasure (volume.restrict (Set.Ico (0 : ℝ) 1)) :=
    isProbabilityMeasure_volume_restrict_Ico_zero_one
  have hmeas := measurable_limitY hu hr_pos hr_ub x₀ Q
  have hprob_map : IsProbabilityMeasure
      ((volume.restrict (Set.Ico (0 : ℝ) 1)).map (limitY hu hr_pos hr_ub x₀ Q)) :=
    (Measure.isProbabilityMeasure_map_iff hmeas.aemeasurable).mpr hprob₀
  refine measure_eq_of_forall_isOpen_le fun U hU ↦ ?_
  rw [Measure.map_apply hmeas hU.measurableSet, Measure.restrict_apply (hmeas hU.measurableSet)]
  have hcov : limitY hu hr_pos hr_ub x₀ Q ⁻¹' U ∩ Set.Ico (0 : ℝ) 1 ⊆
      ⋃ v : minWords u r U, Set.Ico (leftEnd u r Q v.1) (rightEnd u r Q v.1) := by
    rintro ω ⟨hY, hω⟩
    obtain ⟨v, hv, hωv⟩ := exists_mem_minWords_of_isOpen hu hr_pos hr_ub x₀ Q hU hω hY
    exact mem_iUnion.mpr ⟨⟨v, hv⟩, hωv⟩
  have hdisj_cell : Pairwise (Disjoint on fun v : minWords u r U ↦ cell u r v.1) := by
    intro v₁ v₂ hne
    have hval : v₁.1 ≠ v₂.1 := Subtype.coe_ne_coe.mpr hne
    exact disjoint_cell_of_not_isPrefix u r
      (not_isPrefix_of_mem_minWords v₁.2 v₂.2 hval)
      (not_isPrefix_of_mem_minWords v₂.2 v₁.2 hval.symm)
  calc
    volume (limitY hu hr_pos hr_ub x₀ Q ⁻¹' U ∩ Set.Ico (0 : ℝ) 1)
      ≤ volume (⋃ v : minWords u r U, Set.Ico (leftEnd u r Q v.1) (rightEnd u r Q v.1)) :=
        measure_mono hcov
    _ ≤ ∑' v : minWords u r U, volume (Set.Ico (leftEnd u r Q v.1) (rightEnd u r Q v.1)) :=
        measure_iUnion_le _
    _ = ∑' v : minWords u r U, Q (cell u r v.1) := by
        simp_rw [volume_Ico_ends u r Q]
    _ = Q (⋃ v : minWords u r U, cell u r v.1) :=
        (measure_iUnion hdisj_cell fun v ↦ measurableSet_cell u r v.1).symm
    _ ≤ Q U := by
        refine measure_mono (iUnion_subset fun v ↦ ?_)
        exact subset_closure.trans v.2.1

/-! ### Almost-sure convergence along a weakly convergent sequence -/

private lemma tendsto_sum_range_real {f : ℕ → ℕ → ℝ} {g : ℕ → ℝ}
    (hf : ∀ j, Tendsto (f j) atTop (𝓝 (g j))) (m : ℕ) :
    Tendsto (fun n ↦ ∑ j ∈ Finset.range m, f j n) atTop (𝓝 (∑ j ∈ Finset.range m, g j)) := by
  induction m with
  | zero => simp
  | succ m ih =>
      simp_rw [Finset.sum_range_succ]
      exact ih.add (hf m)

private lemma tendsto_leftEndRev_of_tendsto {X : Type u} [MetricSpace X] [MeasurableSpace X]
    [BorelSpace X] {u : ℕ → X} {r : ℕ → ℝ} {Ps : ℕ → ProbabilityMeasure X}
    {P : ProbabilityMeasure X} (hlim : Tendsto Ps atTop (𝓝 P))
    (hnull : ∀ k m, (P : Measure X) (frontier (Metric.ball (u m) (r k))) = 0) :
    ∀ revW : List ℕ,
      Tendsto (fun n ↦ leftEndRev u r (Ps n : Measure X) revW) atTop
        (𝓝 (leftEndRev u r (P : Measure X) revW))
  | [] => tendsto_const_nhds
  | m :: revW => by
      simp only [leftEndRev]
      refine (tendsto_leftEndRev_of_tendsto hlim hnull revW).add
        (tendsto_sum_range_real (fun j ↦ ?_) m)
      have hcell := null_frontier_cell hnull (revW.reverse ++ [j])
      have h_enn := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' hlim hcell
      exact (ENNReal.tendsto_toReal (measure_ne_top (P : Measure X) _)).comp h_enn

private lemma exists_ae_tendsto_metric {X : Type u} [MetricSpace X] [CompleteSpace X]
    [SeparableSpace X] [MeasurableSpace X] [BorelSpace X] {Ps : ℕ → ProbabilityMeasure X}
    {P : ProbabilityMeasure X} (hlim : Tendsto Ps atTop (𝓝 P)) :
    ∃ (Ys : ℕ → ℝ → X) (Y : ℝ → X),
      (∀ n, Measurable (Ys n)) ∧ Measurable Y ∧
      (∀ n, (volume.restrict (Set.Ico (0 : ℝ) 1)).map (Ys n) = (Ps n : Measure X)) ∧
      (volume.restrict (Set.Ico (0 : ℝ) 1)).map Y = (P : Measure X) ∧
      ∀ᵐ ω ∂volume.restrict (Set.Ico (0 : ℝ) 1), Tendsto (fun n ↦ Ys n ω) atTop (𝓝 (Y ω)) := by
  have : Nonempty X := nonempty_of_isProbabilityMeasure (P : Measure X)
  obtain ⟨x₀⟩ := ‹Nonempty X›
  obtain ⟨u, hu⟩ := TopologicalSpace.exists_dense_seq X
  have hex_r : ∀ k : ℕ, ∃ rk ∈ Set.Ioo ((1 / 2 : ℝ) ^ (k + 2)) ((1 / 2 : ℝ) ^ (k + 1)),
      ∀ m : ℕ, (P : Measure X) (frontier (Metric.ball (u m) rk)) = 0 := by
    intro k
    have hlt : (1 / 2 : ℝ) ^ (k + 2) < (1 / 2 : ℝ) ^ (k + 1) := by
      have hpos : (0 : ℝ) < (1 / 2 : ℝ) ^ (k + 1) := by positivity
      rw [pow_succ]
      linarith
    obtain ⟨rk, hrk_mem, hrk_null⟩ :=
      (P : Measure X).exists_forall_null_frontier_thickening (fun m : ℕ ↦ ({u m} : Set X)) hlt
    simp only [Metric.thickening_singleton] at hrk_null
    exact ⟨rk, hrk_mem, hrk_null⟩
  choose r hr_mem hr_null using hex_r
  have hr_pos : ∀ k, 0 < r k := fun k ↦ lt_trans (by positivity) (hr_mem k).1
  have hr_ub : ∀ k, r k ≤ (1 / 2 : ℝ) ^ (k + 1) := fun k ↦ (hr_mem k).2.le
  let Ys : ℕ → ℝ → X := fun n ↦ limitY hu hr_pos hr_ub x₀ (Ps n : Measure X)
  let Y : ℝ → X := limitY hu hr_pos hr_ub x₀ (P : Measure X)
  refine ⟨Ys, Y, fun n ↦ measurable_limitY hu hr_pos hr_ub x₀ (Ps n : Measure X),
    measurable_limitY hu hr_pos hr_ub x₀ (P : Measure X),
    fun n ↦ map_limitY_eq hu hr_pos hr_ub x₀ (Ps n : Measure X),
    map_limitY_eq hu hr_pos hr_ub x₀ (P : Measure X), ?_⟩
  let bad : Set ℝ := ⋃ w : List ℕ,
    ({leftEnd u r (P : Measure X) w, rightEnd u r (P : Measure X) w} : Set ℝ)
  have hbad_count : bad.Countable :=
    countable_iUnion fun w ↦ (countable_singleton _).insert _
  have hbad_null : (volume.restrict (Set.Ico (0 : ℝ) 1)) bad = 0 :=
    nonpos_iff_eq_zero.mp
      ((Measure.restrict_apply_le _ _).trans (hbad_count.measure_zero volume).le)
  have hIco_ae : ∀ᵐ ω ∂volume.restrict (Set.Ico (0 : ℝ) 1), ω ∈ Set.Ico (0 : ℝ) 1 :=
    ae_restrict_mem measurableSet_Ico
  have hbad_ae : ∀ᵐ ω ∂volume.restrict (Set.Ico (0 : ℝ) 1), ω ∉ bad :=
    compl_mem_ae_iff.mpr (by simpa using hbad_null)
  filter_upwards [hIco_ae, hbad_ae] with ω hω hnotbad
  rw [Metric.tendsto_atTop]
  intro ε hε
  obtain ⟨m, hm⟩ := exists_pow_lt_of_lt_one hε (by norm_num : (1 / 2 : ℝ) < 1)
  let k := m + 1
  let w := wordAt u r (P : Measure X) k ω
  have hmemP : ω ∈ Set.Ico (leftEnd u r (P : Measure X) w) (rightEnd u r (P : Measure X) w) :=
    mem_Ico_ends_wordAt hu hr_pos (P : Measure X) k hω
  have hne_left : ω ≠ leftEnd u r (P : Measure X) w := fun heq ↦
    hnotbad (mem_iUnion.mpr ⟨w, by simp [heq]⟩)
  have hlt_left : leftEnd u r (P : Measure X) w < ω := lt_of_le_of_ne hmemP.1 hne_left.symm
  have hlt_right : ω < rightEnd u r (P : Measure X) w := hmemP.2
  have htend_left : Tendsto (fun n ↦ leftEnd u r (Ps n : Measure X) w) atTop
      (𝓝 (leftEnd u r (P : Measure X) w)) :=
    tendsto_leftEndRev_of_tendsto hlim hr_null w.reverse
  have htend_cell : Tendsto (fun n ↦ (Ps n : Measure X).real (cell u r w)) atTop
      (𝓝 ((P : Measure X).real (cell u r w))) := by
    have h_enn := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' hlim
      (null_frontier_cell hr_null w)
    exact (ENNReal.tendsto_toReal (measure_ne_top (P : Measure X) _)).comp h_enn
  have htend_right : Tendsto (fun n ↦ rightEnd u r (Ps n : Measure X) w) atTop
      (𝓝 (rightEnd u r (P : Measure X) w)) :=
    htend_left.add htend_cell
  have hev : ∀ᶠ n in atTop,
      ω ∈ Set.Ico (leftEnd u r (Ps n : Measure X) w) (rightEnd u r (Ps n : Measure X) w) := by
    filter_upwards [htend_left.eventually (Iio_mem_nhds hlt_left),
      htend_right.eventually (Ioi_mem_nhds hlt_right)] with n hn1 hn2
    exact ⟨hn1.le, hn2⟩
  obtain ⟨N, hN⟩ := eventually_atTop.mp hev
  refine ⟨N, fun n hn ↦ ?_⟩
  have hlen : w.length = k := length_wordAt u r (P : Measure X) k ω
  have hword_eq : wordAt u r (Ps n : Measure X) k ω = w :=
    wordAt_eq_of_mem_Ico_ends hu hr_pos (Ps n : Measure X) hlen (hN n hn)
  have hy : Ys n ω ∈ closure (cell u r w) := by
    have := limitY_mem_closure_cell_wordAt hu hr_pos hr_ub x₀ (Ps n : Measure X) k hω
    rwa [hword_eq] at this
  have hz : Y ω ∈ closure (cell u r w) :=
    limitY_mem_closure_cell_wordAt hu hr_pos hr_ub x₀ (P : Measure X) k hω
  have hlen1 : 1 ≤ w.length := by simp [hlen, k]
  have hd := dist_le_of_mem_closure_cell hr_ub hlen1 hy hz
  rw [hlen] at hd
  exact hd.trans_lt hm

/-! ### Public Skorokhod representation theorems and weak-convergence characterization -/

/-- **Skorokhod's Representation Theorem on `[0, 1)`**: if a sequence `Ps` of Borel probability
measures on a Polish space `X` converges weakly to `P`, then there exist Borel-measurable maps
`Ys : ℕ → ℝ → X` and `Y : ℝ → X` whose pushforward laws under
`volume.restrict (Set.Ico (0 : ℝ) 1)` equal `Ps n` and `P` and which converge almost surely on
`[0, 1)` to `Y`. -/
theorem exists_ae_tendsto_of_tendsto {X : Type u} [TopologicalSpace X] [PolishSpace X]
    [MeasurableSpace X] [BorelSpace X] {Ps : ℕ → ProbabilityMeasure X} {P : ProbabilityMeasure X}
    (hlim : Tendsto Ps atTop (𝓝 P)) :
    ∃ (Ys : ℕ → ℝ → X) (Y : ℝ → X),
      (∀ n, Measurable (Ys n)) ∧ Measurable Y ∧
      (∀ n, (volume.restrict (Set.Ico (0 : ℝ) 1)).map (Ys n) = (Ps n : Measure X)) ∧
      (volume.restrict (Set.Ico (0 : ℝ) 1)).map Y = (P : Measure X) ∧
      ∀ᵐ ω ∂volume.restrict (Set.Ico (0 : ℝ) 1), Tendsto (fun n ↦ Ys n ω) atTop (𝓝 (Y ω)) := by
  let _ := upgradeIsCompletelyMetrizable X
  exact exists_ae_tendsto_metric hlim

/-- Every Borel probability measure `P` on a Polish space `X` arises as the pushforward of
Lebesgue measure restricted to `[0, 1) ⊆ ℝ` along a Borel-measurable map `Y : ℝ → X`. -/
theorem exists_measurable_map_volume_restrict_Ico_eq {X : Type u} [TopologicalSpace X]
    [PolishSpace X] [MeasurableSpace X] [BorelSpace X] (P : ProbabilityMeasure X) :
    ∃ Y : ℝ → X, Measurable Y ∧
      (volume.restrict (Set.Ico (0 : ℝ) 1)).map Y = (P : Measure X) := by
  obtain ⟨_, Y, -, hY, -, hmap, -⟩ :=
    exists_ae_tendsto_of_tendsto (Ps := fun _ ↦ P) (P := P) tendsto_const_nhds
  exact ⟨Y, hY, hmap⟩

/-- **Skorokhod's Representation Theorem**: if a sequence `Ps` of Borel probability measures on a
Polish space `X` converges weakly to `P`, then there exist a probability space `(Ω, μ)` and
measurable maps `Ys : ℕ → Ω → X` and `Y : Ω → X` with pushforward laws `Ps n` and `P` such that
`Ys n ω → Y ω` for `μ`-almost every `ω`. -/
theorem exists_skorokhod_representation {X : Type u} [TopologicalSpace X] [PolishSpace X]
    [MeasurableSpace X] [BorelSpace X] {Ps : ℕ → ProbabilityMeasure X} {P : ProbabilityMeasure X}
    (hlim : Tendsto Ps atTop (𝓝 P)) :
    ∃ (Ω : Type) (_ : MeasurableSpace Ω) (μ : Measure Ω) (_ : IsProbabilityMeasure μ)
      (Ys : ℕ → Ω → X) (Y : Ω → X),
      (∀ n, Measurable (Ys n)) ∧ Measurable Y ∧
      (∀ n, μ.map (Ys n) = (Ps n : Measure X)) ∧
      μ.map Y = (P : Measure X) ∧
      ∀ᵐ ω ∂μ, Tendsto (fun n ↦ Ys n ω) atTop (𝓝 (Y ω)) := by
  obtain ⟨Ys, Y, hYs, hY, hmap_n, hmap, hae⟩ := exists_ae_tendsto_of_tendsto hlim
  exact ⟨ℝ, inferInstance, volume.restrict (Set.Ico (0 : ℝ) 1),
    isProbabilityMeasure_volume_restrict_Ico_zero_one, Ys, Y, hYs, hY, hmap_n, hmap, hae⟩

/-- Almost-sure convergence of coupled random elements along a countably generated filter implies
weak convergence of their pushforward probability measures. -/
theorem tendsto_of_ae_tendsto_map {X : Type u} {Ω : Type v} {ι : Type*} {l : Filter ι}
    [l.IsCountablyGenerated] [TopologicalSpace X] [MeasurableSpace X] [OpensMeasurableSpace X]
    [MeasurableSpace Ω] {μ : Measure Ω} [IsProbabilityMeasure μ] {Ps : ι → ProbabilityMeasure X}
    {P : ProbabilityMeasure X} {Ys : ι → Ω → X} {Y : Ω → X} (hYs : ∀ i, AEMeasurable (Ys i) μ)
    (hY : AEMeasurable Y μ) (hlaw_n : ∀ i, μ.map (Ys i) = (Ps i : Measure X))
    (hlaw : μ.map Y = (P : Measure X)) (hae : ∀ᵐ ω ∂μ, Tendsto (fun i ↦ Ys i ω) l (𝓝 (Y ω))) :
    Tendsto Ps l (𝓝 P) := by
  have hdist := tendstoInDistribution_of_ae_tendsto hYs hY hae
  have hPs : Ps = fun i ↦
      ⟨μ.map (Ys i), (Measure.isProbabilityMeasure_map_iff (hYs i)).mpr ‹_›⟩ := by
    ext i s hs
    exact (congr_arg (fun ν : Measure X ↦ ν s) (hlaw_n i)).symm
  have hP : P = ⟨μ.map Y, (Measure.isProbabilityMeasure_map_iff hY).mpr ‹_›⟩ := by
    ext s hs
    exact (congr_arg (fun ν : Measure X ↦ ν s) hlaw).symm
  rw [hPs, hP]
  exact hdist.tendsto

/-- Sequential weak convergence of Borel probability measures on a Polish space is equivalent to
the existence of an almost-surely convergent measurable representation on
`(ℝ, volume.restrict (Set.Ico (0 : ℝ) 1))`. -/
theorem tendsto_iff_exists_ae_tendsto_Ico {X : Type u} [TopologicalSpace X] [PolishSpace X]
    [MeasurableSpace X] [BorelSpace X] {Ps : ℕ → ProbabilityMeasure X} {P : ProbabilityMeasure X} :
    Tendsto Ps atTop (𝓝 P) ↔
      ∃ (Ys : ℕ → ℝ → X) (Y : ℝ → X),
        (∀ n, Measurable (Ys n)) ∧ Measurable Y ∧
        (∀ n, (volume.restrict (Set.Ico (0 : ℝ) 1)).map (Ys n) = (Ps n : Measure X)) ∧
        (volume.restrict (Set.Ico (0 : ℝ) 1)).map Y = (P : Measure X) ∧
        ∀ᵐ ω ∂volume.restrict (Set.Ico (0 : ℝ) 1), Tendsto (fun n ↦ Ys n ω) atTop (𝓝 (Y ω)) := by
  have _ : IsProbabilityMeasure (volume.restrict (Set.Ico (0 : ℝ) 1)) :=
    isProbabilityMeasure_volume_restrict_Ico_zero_one
  refine ⟨exists_ae_tendsto_of_tendsto, ?_⟩
  rintro ⟨Ys, Y, hYs, hY, hmap_n, hmap, hae⟩
  exact tendsto_of_ae_tendsto_map (fun n ↦ (hYs n).aemeasurable) hY.aemeasurable hmap_n hmap hae

/-- Sequential weak convergence of Borel probability measures on a Polish space is equivalent to
the existence of an almost-surely convergent measurable coupling on a common probability space. -/
theorem tendsto_iff_exists_skorokhod_representation {X : Type u} [TopologicalSpace X]
    [PolishSpace X] [MeasurableSpace X] [BorelSpace X] {Ps : ℕ → ProbabilityMeasure X}
    {P : ProbabilityMeasure X} :
    Tendsto Ps atTop (𝓝 P) ↔
      ∃ (Ω : Type) (_ : MeasurableSpace Ω) (μ : Measure Ω) (_ : IsProbabilityMeasure μ)
        (Ys : ℕ → Ω → X) (Y : Ω → X),
        (∀ n, Measurable (Ys n)) ∧ Measurable Y ∧
        (∀ n, μ.map (Ys n) = (Ps n : Measure X)) ∧
        μ.map Y = (P : Measure X) ∧
        ∀ᵐ ω ∂μ, Tendsto (fun n ↦ Ys n ω) atTop (𝓝 (Y ω)) := by
  refine ⟨exists_skorokhod_representation, ?_⟩
  rintro ⟨Ω, _, μ, _, Ys, Y, hYs, hY, hmap_n, hmap, hae⟩
  exact tendsto_of_ae_tendsto_map (fun n ↦ (hYs n).aemeasurable) hY.aemeasurable hmap_n hmap hae

/-! ### Concrete convergent and non-convergent Dirac witnesses on `ℝ` -/

/-- Concrete Skorokhod representation witness on `ℝ` for the sequence of distinct point masses
`δ_{1/(n+1)}` converging weakly to `δ_0`. -/
theorem exists_ae_tendsto_dirac_inv_succ :
    ∃ (Ps : ℕ → ProbabilityMeasure ℝ) (P : ProbabilityMeasure ℝ) (Ys : ℕ → ℝ → ℝ) (Y : ℝ → ℝ),
      (∀ n, Ps n ≠ P) ∧
      (∀ n, (Ps n : Measure ℝ) = Measure.dirac (1 / ((n : ℝ) + 1))) ∧
      (P : Measure ℝ) = Measure.dirac (0 : ℝ) ∧
      (∀ n, Measurable (Ys n)) ∧ Measurable Y ∧
      (∀ n, (volume.restrict (Set.Ico (0 : ℝ) 1)).map (Ys n) = (Ps n : Measure ℝ)) ∧
      (volume.restrict (Set.Ico (0 : ℝ) 1)).map Y = (P : Measure ℝ) ∧
      ∀ᵐ ω ∂volume.restrict (Set.Ico (0 : ℝ) 1), Tendsto (fun n ↦ Ys n ω) atTop (𝓝 (Y ω)) := by
  let Ps : ℕ → ProbabilityMeasure ℝ := fun n ↦
    (Measure.dirac (1 / ((n : ℝ) + 1))).toProbabilityMeasure
  let P : ProbabilityMeasure ℝ := (Measure.dirac (0 : ℝ)).toProbabilityMeasure
  have hne : ∀ n, Ps n ≠ P := by
    intro n heq
    have hval := congr_arg (fun Q : ProbabilityMeasure ℝ ↦ (Q : Measure ℝ) {(0 : ℝ)}) heq
    have hpos : ((n : ℝ) + 1)⁻¹ ≠ 0 := by positivity
    simp [Ps, P, Measure.dirac_apply' _ (measurableSet_singleton (0 : ℝ)),
      Pi.single_eq_of_ne hpos] at hval
  have hlim_pt : Tendsto (fun n : ℕ ↦ (1 / ((n : ℝ) + 1) : ℝ)) atTop (𝓝 (0 : ℝ)) :=
    tendsto_one_div_add_atTop_nhds_zero_nat
  have hlim : Tendsto Ps atTop (𝓝 P) := by
    rw [ProbabilityMeasure.tendsto_iff_forall_lintegral_tendsto]
    intro f
    have hmf : Measurable (fun ω : ℝ ↦ (f ω : ℝ≥0∞)) :=
      (ENNReal.continuous_coe.comp f.continuous).measurable
    simp_rw [Ps, P, Measure.coe_toProbabilityMeasure, lintegral_dirac' _ hmf]
    exact (ENNReal.continuous_coe.tendsto _).comp ((f.continuous.tendsto 0).comp hlim_pt)
  obtain ⟨Ys, Y, hYs, hY, hmap_n, hmap, hae⟩ := exists_ae_tendsto_of_tendsto hlim
  exact ⟨Ps, P, Ys, Y, hne, fun n ↦ rfl, rfl, hYs, hY, hmap_n, hmap, hae⟩

/-- Hypothesis-sharpness witness on `ℝ`: the tight alternating point-mass sequence `δ_0, δ_1,
δ_0, δ_1, ...` fails weak convergence and admits no almost-surely convergent coupling on any
probability space `(Ω : Type v)`. -/
theorem not_exists_skorokhod_representation_alternating :
    ¬ ∃ (Ω : Type v) (_ : MeasurableSpace Ω) (μ : Measure Ω) (_ : IsProbabilityMeasure μ)
      (Ys : ℕ → Ω → ℝ) (Y : Ω → ℝ),
      (∀ n, Measurable (Ys n)) ∧ Measurable Y ∧
      (∀ n, μ.map (Ys n) = Measure.dirac (if Even n then (0 : ℝ) else 1)) ∧
      ∀ᵐ ω ∂μ, Tendsto (fun n ↦ Ys n ω) atTop (𝓝 (Y ω)) := by
  rintro ⟨Ω, _, μ, _, Ys, Y, hYs, hY, hmap_n, hae⟩
  let Qs : ℕ → ProbabilityMeasure ℝ := fun n ↦
    (Measure.dirac (if Even n then (0 : ℝ) else 1)).toProbabilityMeasure
  have hprobY : IsProbabilityMeasure (μ.map Y) :=
    (Measure.isProbabilityMeasure_map_iff hY.aemeasurable).mpr ‹_›
  let Q : ProbabilityMeasure ℝ := (μ.map Y).toProbabilityMeasure
  have hlim : Tendsto Qs atTop (𝓝 Q) :=
    tendsto_of_ae_tendsto_map (fun n ↦ (hYs n).aemeasurable) hY.aemeasurable
      (fun n ↦ hmap_n n) rfl hae
  have heven_sub : Tendsto (fun k : ℕ ↦ 2 * k) atTop atTop :=
    StrictMono.tendsto_atTop fun a b hab ↦ by omega
  have hodd_sub : Tendsto (fun k : ℕ ↦ 2 * k + 1) atTop atTop :=
    StrictMono.tendsto_atTop fun a b hab ↦ by omega
  have heven_lim : Tendsto (fun k : ℕ ↦ Qs (2 * k)) atTop
      (𝓝 ((Measure.dirac (0 : ℝ)).toProbabilityMeasure)) := by
    have heq : (fun k : ℕ ↦ Qs (2 * k)) =
        fun _ ↦ (Measure.dirac (0 : ℝ)).toProbabilityMeasure := by
      ext k s hs
      simp [Qs]
    rw [heq]
    exact tendsto_const_nhds
  have hodd_lim : Tendsto (fun k : ℕ ↦ Qs (2 * k + 1)) atTop
      (𝓝 ((Measure.dirac (1 : ℝ)).toProbabilityMeasure)) := by
    have heq : (fun k : ℕ ↦ Qs (2 * k + 1)) =
        fun _ ↦ (Measure.dirac (1 : ℝ)).toProbabilityMeasure := by
      ext k s hs
      simp [Qs]
    rw [heq]
    exact tendsto_const_nhds
  have hQ0 : Q = (Measure.dirac (0 : ℝ)).toProbabilityMeasure :=
    tendsto_nhds_unique (show Tendsto (fun k ↦ Qs (2 * k)) atTop (𝓝 Q) from hlim.comp heven_sub)
      heven_lim
  have hQ1 : Q = (Measure.dirac (1 : ℝ)).toProbabilityMeasure :=
    tendsto_nhds_unique
      (show Tendsto (fun k ↦ Qs (2 * k + 1)) atTop (𝓝 Q) from hlim.comp hodd_sub) hodd_lim
  have h01 := hQ0.symm.trans hQ1
  have hval := congr_arg (fun R : ProbabilityMeasure ℝ ↦ (R : Measure ℝ) {(0 : ℝ)}) h01
  simp [Measure.dirac_apply' _ (measurableSet_singleton (0 : ℝ))] at hval

end MeasureTheory.ProbabilityMeasure
