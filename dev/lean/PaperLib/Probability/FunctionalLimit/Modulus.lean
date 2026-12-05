module

public import Mathlib.Analysis.Normed.Lp.lpSpace
public import Mathlib.MeasureTheory.Constructions.BorelSpace.ContinuousMap
public import Mathlib.MeasureTheory.Measure.Tight
public import Mathlib.Topology.ContinuousMap.Compact

import TauCeti.Analysis.Normed.Lp.AscoliCounterexample
import TauCeti.MeasureTheory.Measure.Tight.ContinuousMap

/-!
# Uniform Modulus of Continuity, Grid Chaining, and Basepoint Tightness

Pathwise uniform modulus of continuity `ContinuousMap.modulusOfContinuity`, interval subadditivity
and Billingsley's `3 * M` uniform grid-chaining estimate on compact intervals, the single-basepoint
Arzelà–Ascoli tightness characterization on `C([a, b], E)` and `C([0, 1], E)` for proper metric
targets, and sharpness counterexamples showing that neither connectedness of the compact domain nor
properness of the Polish target can be omitted.

## Main declarations

* `ContinuousMap.modulusOfContinuity`, `ContinuousMap.modulusOfContinuity_def`:
  pathwise modulus `ω(γ, δ) = sup { dist (γ s) (γ t) : dist s t ≤ max 0 δ }` on `C(T, E)`.
* `ContinuousMap.modulusOfContinuity_of_nonpos`, `ContinuousMap.modulusOfContinuity_const`,
  `ContinuousMap.modulusOfContinuity_of_isEmpty`, `ContinuousMap.modulusOfContinuity_nonneg`,
  `ContinuousMap.dist_le_modulusOfContinuity`, `ContinuousMap.modulusOfContinuity_le_iff`,
  `ContinuousMap.exists_dist_eq_modulusOfContinuity`, `ContinuousMap.modulusOfContinuity_mono`,
  `ContinuousMap.modulusOfContinuity_le_of_lipschitzWith`,
  `ContinuousMap.modulusOfContinuity_id_unitInterval`.
* `ContinuousMap.abs_modulusOfContinuity_sub_le`,
  `ContinuousMap.lipschitzWith_two_modulusOfContinuity`,
  `ContinuousMap.continuous_modulusOfContinuity`, `ContinuousMap.measurable_modulusOfContinuity`,
  `ContinuousMap.tendsto_modulusOfContinuity_zero`,
  `ContinuousMap.tendsto_modulusOfContinuity_nhdsWithin_zero`.
* `ContinuousMap.modulusOfContinuity_add_le`, `ContinuousMap.modulusOfContinuity_nsmul_le`,
  `ContinuousMap.dist_apply_sub_left_le_mul_modulusOfContinuity`,
  `ContinuousMap.modulusOfContinuity_le_three_mul_of_grid`,
  `ContinuousMap.setOf_modulusOfContinuity_ge_subset_iUnion_unitInterval`,
  `MeasureTheory.measure_modulusOfContinuity_ge_le_sum_unitInterval`.
* `MeasureTheory.forall_modulusOfContinuity_le_iff_continuity_modulus`,
  `MeasureTheory.isTightMeasureSet_continuousMap_Icc_iff_eval_left_and_modulus`,
  `MeasureTheory.isTightMeasureSet_continuousMap_unitInterval_iff_eval_zero_and_modulus`,
  `MeasureTheory.exists_tight_eval_false_and_modulus_not_isTightMeasureSet_bool`,
  `MeasureTheory.exists_tight_eval_zero_and_modulus_not_isTightMeasureSet_lp`.
-/

public section

open Filter MeasureTheory Metric Set Topology
open scoped ENNReal NNReal

namespace ContinuousMap

section PseudoMetricDomain

variable {T E : Type*} [PseudoMetricSpace T] [PseudoMetricSpace E]

/-- Pathwise uniform modulus of continuity of `γ : C(T, E)` at scale `δ : ℝ`, defined as
`sSup ((fun p : T × T ↦ dist (γ p.1) (γ p.2)) '' {p : T × T | dist p.1 p.2 ≤ max 0 δ})`. -/
noncomputable def modulusOfContinuity (γ : C(T, E)) (δ : ℝ) : ℝ :=
  sSup ((fun p : T × T ↦ dist (γ p.1) (γ p.2)) '' {p : T × T | dist p.1 p.2 ≤ max 0 δ})

/-- Definitional expansion of `ContinuousMap.modulusOfContinuity`. -/
theorem modulusOfContinuity_def (γ : C(T, E)) (δ : ℝ) :
    γ.modulusOfContinuity δ =
      sSup ((fun p : T × T ↦ dist (γ p.1) (γ p.2)) '' {p : T × T | dist p.1 p.2 ≤ max 0 δ}) := by
  rfl

/-- The modulus of continuity `γ.modulusOfContinuity δ` is always nonnegative. -/
theorem modulusOfContinuity_nonneg (γ : C(T, E)) (δ : ℝ) :
    0 ≤ γ.modulusOfContinuity δ :=
  Real.sSup_nonneg <| by rintro _ ⟨_, -, rfl⟩; exact dist_nonneg

/-- For `δ ≤ 0`, the modulus of continuity `γ.modulusOfContinuity δ` vanishes. -/
@[simp, grind =]
theorem modulusOfContinuity_of_nonpos {γ : C(T, E)} {δ : ℝ} (hδ : δ ≤ 0) :
    γ.modulusOfContinuity δ = 0 := by
  refine le_antisymm (Real.sSup_le ?_ le_rfl) (γ.modulusOfContinuity_nonneg δ)
  rintro _ ⟨⟨s, t⟩, hst, rfl⟩
  change dist s t ≤ max 0 δ at hst
  rw [max_eq_left hδ] at hst
  have h0 : dist s t = 0 := le_antisymm hst dist_nonneg
  exact (Metric.inseparable_iff.mp ((Metric.inseparable_iff.mpr h0).map γ.continuous)).le

/-- The modulus of continuity of a constant map vanishes at every scale `δ`. -/
@[simp, grind =]
theorem modulusOfContinuity_const (c : E) (δ : ℝ) :
    (ContinuousMap.const T c).modulusOfContinuity δ = 0 :=
  le_antisymm (Real.sSup_le (by rintro _ ⟨⟨_, _⟩, -, rfl⟩; simp) le_rfl)
    ((ContinuousMap.const T c).modulusOfContinuity_nonneg δ)

/-- On an empty domain `T`, `γ.modulusOfContinuity δ` vanishes for every `δ`. -/
@[simp, grind =]
theorem modulusOfContinuity_of_isEmpty [IsEmpty T] (γ : C(T, E)) (δ : ℝ) :
    γ.modulusOfContinuity δ = 0 := by
  rw [modulusOfContinuity_def, Set.eq_empty_of_isEmpty {p : T × T | dist p.1 p.2 ≤ max 0 δ},
    Set.image_empty, Real.sSup_empty]

end PseudoMetricDomain

section CompactDomain

variable {T E : Type*} [PseudoMetricSpace T] [CompactSpace T] [PseudoMetricSpace E]

private lemma isCompact_image_dist_le (γ : C(T, E)) (r : ℝ) :
    IsCompact ((fun p : T × T ↦ dist (γ p.1) (γ p.2)) '' {p : T × T | dist p.1 p.2 ≤ r}) :=
  (isClosed_le (continuous_fst.dist continuous_snd) continuous_const).isCompact.image
    ((γ.continuous.comp continuous_fst).dist (γ.continuous.comp continuous_snd))

/-- For `0 ≤ δ` and `dist s t ≤ δ`, `dist (γ s) (γ t)` is bounded by `γ.modulusOfContinuity δ`. -/
theorem dist_le_modulusOfContinuity {γ : C(T, E)} {δ : ℝ} (hδ : 0 ≤ δ) {s t : T}
    (hst : dist s t ≤ δ) :
    dist (γ s) (γ t) ≤ γ.modulusOfContinuity δ := by
  rw [modulusOfContinuity_def, max_eq_right hδ]
  exact le_csSup (isCompact_image_dist_le γ δ).bddAbove ⟨(s, t), hst, rfl⟩

/-- For `0 ≤ δ` and `0 ≤ C`, `γ.modulusOfContinuity δ ≤ C` if and only if every pair `s, t : T`
at distance at most `δ` satisfies `dist (γ s) (γ t) ≤ C`. -/
theorem modulusOfContinuity_le_iff {γ : C(T, E)} {δ C : ℝ} (hδ : 0 ≤ δ) (hC : 0 ≤ C) :
    γ.modulusOfContinuity δ ≤ C ↔ ∀ s t : T, dist s t ≤ δ → dist (γ s) (γ t) ≤ C := by
  refine ⟨fun h s t hst ↦ (dist_le_modulusOfContinuity hδ hst).trans h, fun h ↦ ?_⟩
  rw [modulusOfContinuity_def, max_eq_right hδ]
  exact Real.sSup_le (by rintro _ ⟨⟨s, t⟩, hst, rfl⟩; exact h s t hst) hC

/-- On a nonempty compact pseudometric domain `T`, for every `0 ≤ δ` there exist `s, t : T` with
`dist s t ≤ δ` attaining `dist (γ s) (γ t) = γ.modulusOfContinuity δ`. -/
theorem exists_dist_eq_modulusOfContinuity [Nonempty T] (γ : C(T, E)) {δ : ℝ} (hδ : 0 ≤ δ) :
    ∃ s t : T, dist s t ≤ δ ∧ dist (γ s) (γ t) = γ.modulusOfContinuity δ := by
  let t₀ : T := Classical.arbitrary T
  have hne : ((fun p : T × T ↦ dist (γ p.1) (γ p.2)) ''
      {p : T × T | dist p.1 p.2 ≤ max 0 δ}).Nonempty :=
    ⟨dist (γ t₀) (γ t₀), (t₀, t₀), by simp, rfl⟩
  obtain ⟨⟨s, t⟩, hst, hEq⟩ := (isCompact_image_dist_le γ (max 0 δ)).sSup_mem hne
  change dist s t ≤ max 0 δ at hst
  rw [max_eq_right hδ] at hst
  exact ⟨s, t, hst, hEq⟩

/-- The modulus of continuity `δ ↦ γ.modulusOfContinuity δ` is monotone on `ℝ`. -/
theorem modulusOfContinuity_mono (γ : C(T, E)) : Monotone γ.modulusOfContinuity := by
  intro δ₁ δ₂ h₁₂
  refine Real.sSup_le ?_ (γ.modulusOfContinuity_nonneg δ₂)
  rintro _ ⟨⟨s, t⟩, hst, rfl⟩
  exact le_csSup (isCompact_image_dist_le γ (max 0 δ₂)).bddAbove
    ⟨(s, t), hst.trans (max_le_max_left 0 h₁₂), rfl⟩

/-- If `γ : C(T, E)` is `K`-Lipschitz and `0 ≤ δ`, then `γ.modulusOfContinuity δ ≤ K * δ`. -/
theorem modulusOfContinuity_le_of_lipschitzWith {γ : C(T, E)} {K : ℝ≥0}
    (hγ : LipschitzWith K γ) {δ : ℝ} (hδ : 0 ≤ δ) :
    γ.modulusOfContinuity δ ≤ K * δ :=
  (γ.modulusOfContinuity_le_iff hδ (by positivity)).mpr fun s t hst ↦
    (hγ.dist_le_mul s t).trans (by gcongr)

private lemma modulusOfContinuity_le_add_two_mul_dist (γ₁ γ₂ : C(T, E)) (δ : ℝ) :
    γ₁.modulusOfContinuity δ ≤ γ₂.modulusOfContinuity δ + 2 * dist γ₁ γ₂ := by
  refine Real.sSup_le ?_
    (add_nonneg (γ₂.modulusOfContinuity_nonneg δ) (mul_nonneg zero_le_two dist_nonneg))
  rintro _ ⟨⟨s, t⟩, hst, rfl⟩
  have h₂ : dist (γ₂ s) (γ₂ t) ≤ γ₂.modulusOfContinuity δ :=
    le_csSup (isCompact_image_dist_le γ₂ (max 0 δ)).bddAbove ⟨(s, t), hst, rfl⟩
  have hs : dist (γ₁ s) (γ₂ s) ≤ dist γ₁ γ₂ := dist_apply_le_dist s
  have ht : dist (γ₂ t) (γ₁ t) ≤ dist γ₁ γ₂ := dist_comm (γ₂ t) (γ₁ t) ▸ dist_apply_le_dist t
  linarith [dist_triangle4 (γ₁ s) (γ₂ s) (γ₂ t) (γ₁ t)]

/-- At every scale `δ`, the map `γ ↦ γ.modulusOfContinuity δ` satisfies
`|γ₁.modulusOfContinuity δ - γ₂.modulusOfContinuity δ| ≤ 2 * dist γ₁ γ₂`. -/
theorem abs_modulusOfContinuity_sub_le (γ₁ γ₂ : C(T, E)) (δ : ℝ) :
    |γ₁.modulusOfContinuity δ - γ₂.modulusOfContinuity δ| ≤ 2 * dist γ₁ γ₂ := by
  rw [abs_sub_le_iff]
  refine ⟨by linarith [modulusOfContinuity_le_add_two_mul_dist γ₁ γ₂ δ], ?_⟩
  linarith [dist_comm γ₂ γ₁ ▸ modulusOfContinuity_le_add_two_mul_dist γ₂ γ₁ δ]

/-- For fixed `δ : ℝ`, `γ ↦ γ.modulusOfContinuity δ` is `2`-Lipschitz on `C(T, E)`. -/
theorem lipschitzWith_two_modulusOfContinuity (δ : ℝ) :
    LipschitzWith 2 (fun γ : C(T, E) ↦ γ.modulusOfContinuity δ) :=
  LipschitzWith.of_dist_le_mul fun γ₁ γ₂ ↦ by
    simpa [Real.dist_eq] using abs_modulusOfContinuity_sub_le γ₁ γ₂ δ

/-- For fixed `δ : ℝ`, `γ ↦ γ.modulusOfContinuity δ` is continuous on `C(T, E)`. -/
@[continuity, fun_prop]
theorem continuous_modulusOfContinuity (δ : ℝ) :
    Continuous (fun γ : C(T, E) ↦ γ.modulusOfContinuity δ) :=
  (lipschitzWith_two_modulusOfContinuity δ).continuous

/-- For fixed `δ : ℝ`, `γ ↦ γ.modulusOfContinuity δ` is Borel-measurable on `C(T, E)`. -/
@[fun_prop]
theorem measurable_modulusOfContinuity (δ : ℝ) :
    Measurable (fun γ : C(T, E) ↦ γ.modulusOfContinuity δ) :=
  (continuous_modulusOfContinuity δ).measurable

/-- Because `T` is compact, every continuous map `γ : C(T, E)` is uniformly continuous and its
modulus of continuity tends to `0` as `δ → 0`. -/
theorem tendsto_modulusOfContinuity_zero (γ : C(T, E)) :
    Tendsto γ.modulusOfContinuity (𝓝 0) (𝓝 0) := by
  rw [Metric.tendsto_nhds_nhds]
  intro ε hε
  obtain ⟨δ₀, hδ₀, hunif⟩ :=
    Metric.uniformContinuous_iff.mp (CompactSpace.uniformContinuous_of_continuous γ.continuous)
      (ε / 2) (half_pos hε)
  refine ⟨δ₀ / 2, half_pos hδ₀, fun δ hδ ↦ ?_⟩
  rw [Real.dist_eq, sub_zero, abs_of_nonneg (γ.modulusOfContinuity_nonneg δ)]
  rcases le_or_gt δ 0 with hle | hgt
  · simp [modulusOfContinuity_of_nonpos hle, hε]
  · rw [Real.dist_eq, sub_zero, abs_of_pos hgt] at hδ
    have hle_half : γ.modulusOfContinuity δ ≤ ε / 2 :=
      (γ.modulusOfContinuity_le_iff hgt.le (half_pos hε).le).mpr fun s t hst ↦
        (hunif (hst.trans_lt (hδ.trans (half_lt_self hδ₀)))).le
    linarith [half_lt_self hε]

/-- Right-hand limit `γ.modulusOfContinuity δ → 0` as `δ → 0⁺`. -/
theorem tendsto_modulusOfContinuity_nhdsWithin_zero (γ : C(T, E)) :
    Tendsto γ.modulusOfContinuity (𝓝[>] 0) (𝓝 0) :=
  γ.tendsto_modulusOfContinuity_zero.mono_left nhdsWithin_le_nhds

end CompactDomain

/-- For `0 ≤ δ ≤ 1`, the identity map on `unitInterval` has modulus of continuity equal to `δ`. -/
@[simp]
theorem modulusOfContinuity_id_unitInterval {δ : ℝ} (hδ₀ : 0 ≤ δ) (hδ₁ : δ ≤ 1) :
    (ContinuousMap.id unitInterval).modulusOfContinuity δ = δ := by
  refine le_antisymm ?_ ?_
  · simpa using modulusOfContinuity_le_of_lipschitzWith
      (γ := ContinuousMap.id unitInterval) LipschitzWith.id hδ₀
  · have hdist : dist (0 : unitInterval) ⟨δ, ⟨hδ₀, hδ₁⟩⟩ ≤ δ := by
      simp [Subtype.dist_eq, Real.dist_eq, abs_of_nonneg hδ₀]
    simpa [Subtype.dist_eq, Real.dist_eq, abs_of_nonneg hδ₀] using
      dist_le_modulusOfContinuity (γ := ContinuousMap.id unitInterval) hδ₀ hdist

section IntervalChaining

variable {E : Type*} [PseudoMetricSpace E] {a b : ℝ}

private lemma dist_le_add_modulusOfContinuity_of_le (γ : C(Set.Icc a b, E))
    {δ₁ δ₂ : ℝ} (h₁ : 0 ≤ δ₁) (h₂ : 0 ≤ δ₂) {s t : Set.Icc a b}
    (hle : (s : ℝ) ≤ t) (hst : (t : ℝ) - s ≤ δ₁ + δ₂) :
    dist (γ s) (γ t) ≤ γ.modulusOfContinuity δ₁ + γ.modulusOfContinuity δ₂ := by
  let u : Set.Icc a b := ⟨min (t : ℝ) ((s : ℝ) + δ₁),
    le_min t.2.1 (by linarith [s.2.1]), (min_le_left _ _).trans t.2.2⟩
  have hsu : dist s u ≤ δ₁ := by
    rw [Subtype.dist_eq, Real.dist_eq, abs_sub_comm,
      abs_of_nonneg (sub_nonneg.mpr (le_min hle (by linarith)))]
    linarith [min_le_right (t : ℝ) ((s : ℝ) + δ₁)]
  have hut : dist u t ≤ δ₂ := by
    rw [Subtype.dist_eq, Real.dist_eq, abs_sub_comm,
      abs_of_nonneg (sub_nonneg.mpr (min_le_left (t : ℝ) ((s : ℝ) + δ₁)))]
    rcases le_total (t : ℝ) ((s : ℝ) + δ₁) with h | h
    · simpa [min_eq_left h] using h₂
    · simp only [min_eq_right h]; linarith
  exact (dist_triangle (γ s) (γ u) (γ t)).trans
    (add_le_add (dist_le_modulusOfContinuity h₁ hsu) (dist_le_modulusOfContinuity h₂ hut))

/-- Subadditivity of `ContinuousMap.modulusOfContinuity` on a compact real interval `[a, b]`
(`a ≤ b`): for `0 ≤ δ₁` and `0 ≤ δ₂`,
`γ.modulusOfContinuity (δ₁ + δ₂) ≤ γ.modulusOfContinuity δ₁ + γ.modulusOfContinuity δ₂`. -/
theorem modulusOfContinuity_add_le (hab : a ≤ b) (γ : C(Set.Icc a b, E))
    {δ₁ δ₂ : ℝ} (h₁ : 0 ≤ δ₁) (h₂ : 0 ≤ δ₂) :
    γ.modulusOfContinuity (δ₁ + δ₂) ≤ γ.modulusOfContinuity δ₁ + γ.modulusOfContinuity δ₂ := by
  let : Nonempty (Set.Icc a b) := ⟨⟨a, Set.left_mem_Icc.mpr hab⟩⟩
  obtain ⟨s, t, hst, hEq⟩ := γ.exists_dist_eq_modulusOfContinuity (add_nonneg h₁ h₂)
  rw [← hEq]
  rw [Subtype.dist_eq, Real.dist_eq] at hst
  rcases le_total (s : ℝ) t with hle | hle
  · rw [abs_sub_comm, abs_of_nonneg (sub_nonneg.mpr hle)] at hst
    exact dist_le_add_modulusOfContinuity_of_le γ h₁ h₂ hle hst
  · rw [abs_of_nonneg (sub_nonneg.mpr hle)] at hst
    exact dist_comm (γ s) (γ t) ▸ dist_le_add_modulusOfContinuity_of_le γ h₁ h₂ hle hst

/-- Integer-multiple subadditivity of `ContinuousMap.modulusOfContinuity` on `[a, b]` (`a ≤ b`):
for `k : ℕ` and `0 ≤ δ`, `γ.modulusOfContinuity (k * δ) ≤ k * γ.modulusOfContinuity δ`. -/
theorem modulusOfContinuity_nsmul_le (hab : a ≤ b) (γ : C(Set.Icc a b, E)) (k : ℕ)
    {δ : ℝ} (hδ : 0 ≤ δ) :
    γ.modulusOfContinuity (k * δ) ≤ k * γ.modulusOfContinuity δ := by
  induction k with
  | zero => simp
  | succ k ih =>
    have hsplit : ((k + 1 : ℕ) : ℝ) * δ = (k : ℝ) * δ + δ := by push_cast; ring
    rw [hsplit, Nat.cast_succ, add_one_mul]
    exact (modulusOfContinuity_add_le hab γ (mul_nonneg (Nat.cast_nonneg k) hδ) hδ).trans
      (by linarith)

/-- On `[a, b]` (`a ≤ b`), the displacement `dist (γ t) (γ a)` from the left endpoint at any time
`t ∈ [a, b]` is at most `(⌊(b - a) / δ⌋₊ + 1) * γ.modulusOfContinuity δ` for every `0 < δ`. -/
theorem dist_apply_sub_left_le_mul_modulusOfContinuity (hab : a ≤ b) (γ : C(Set.Icc a b, E))
    {δ : ℝ} (hδ : 0 < δ) (t : Set.Icc a b) :
    dist (γ t) (γ ⟨a, Set.left_mem_Icc.mpr hab⟩) ≤
      (⌊(b - a) / δ⌋₊ + 1 : ℕ) * γ.modulusOfContinuity δ := by
  let N : ℕ := ⌊(b - a) / δ⌋₊ + 1
  have hba : b - a ≤ (N : ℝ) * δ := by
    rw [← div_le_iff₀ hδ]
    exact (Nat.lt_floor_add_one ((b - a) / δ)).le.trans_eq (by simp [N])
  have hdist : dist t ⟨a, Set.left_mem_Icc.mpr hab⟩ ≤ (N : ℝ) * δ := by
    rw [Subtype.dist_eq, Real.dist_eq, abs_of_nonneg (sub_nonneg.mpr t.2.1)]
    exact (sub_le_sub_right t.2.2 a).trans hba
  exact (dist_le_modulusOfContinuity (mul_nonneg (Nat.cast_nonneg N) hδ.le) hdist).trans
    (modulusOfContinuity_nsmul_le hab γ N hδ.le)

private lemma gridPoint_mem_Icc_aux (hab : a ≤ b) {m : ℕ} (j : Fin m) :
    a + (j : ℝ) * ((b - a) / m) ∈ Set.Icc a b := by
  refine ⟨le_add_of_nonneg_right (mul_nonneg (Nat.cast_nonneg j)
    (div_nonneg (sub_nonneg.mpr hab) (Nat.cast_nonneg m))), ?_⟩
  rw [mul_div_left_comm]
  linarith [mul_le_of_le_one_right (sub_nonneg.mpr hab)
    (div_le_one_of_le₀ (Nat.cast_le.mpr j.isLt.le) (Nat.cast_nonneg m))]

private lemma dist_le_three_mul_of_grid_of_le (hab : a < b) (γ : C(Set.Icc a b, E))
    {m : ℕ} (hm : 0 < m) {δ M : ℝ} (hδ : δ ≤ (b - a) / m) (hM : 0 ≤ M)
    (hgrid : ∀ (j : Fin m) (t : Set.Icc a b),
      a + (j : ℝ) * ((b - a) / m) ≤ t.1 ∧ t.1 ≤ a + ((j : ℝ) + 1) * ((b - a) / m) →
        dist (γ t) (γ ⟨a + (j : ℝ) * ((b - a) / m), gridPoint_mem_Icc_aux hab.le j⟩) ≤ M)
    {s t : Set.Icc a b} (hle : (s : ℝ) ≤ t) (hst : (t : ℝ) - s ≤ δ) :
    dist (γ s) (γ t) ≤ 3 * M := by
  rcases eq_or_lt_of_le s.2.2 with hs_eq | hs_lt
  · rw [show s = t from Subtype.ext (by linarith [t.2.2])]; simpa using mul_nonneg zero_le_three hM
  · set w : ℝ := (b - a) / m
    have hmR : (0 : ℝ) < m := Nat.cast_pos.mpr hm
    have hw : 0 < w := div_pos (sub_pos.mpr hab) hmR
    have hmw : (m : ℝ) * w = b - a := mul_div_cancel₀ (b - a) hmR.ne'
    have hq_nonneg : 0 ≤ ((s : ℝ) - a) / w := div_nonneg (sub_nonneg.mpr s.2.1) hw.le
    have hq_lt : ((s : ℝ) - a) / w < m := by rw [div_lt_iff₀ hw, hmw]; linarith
    let k : ℕ := ⌊((s : ℝ) - a) / w⌋₊
    have hk : k < m := (Nat.floor_lt hq_nonneg).mpr hq_lt
    let j : Fin m := ⟨k, hk⟩
    let xj : Set.Icc a b := ⟨a + (j : ℝ) * w, gridPoint_mem_Icc_aux hab.le j⟩
    have hs_lo : a + (j : ℝ) * w ≤ s.1 := by
      have := (le_div_iff₀ hw).mp (Nat.floor_le hq_nonneg); dsimp [j, k]; linarith
    have hs_hi : s.1 < a + ((j : ℝ) + 1) * w := by
      have := (div_lt_iff₀ hw).mp (Nat.lt_floor_add_one (((s : ℝ) - a) / w))
      dsimp [j, k]; linarith
    have hds : dist (γ s) (γ xj) ≤ M := hgrid j s ⟨hs_lo, hs_hi.le⟩
    rcases le_or_gt t.1 (a + ((j : ℝ) + 1) * w) with ht_in | ht_out
    · have hdt : dist (γ t) (γ xj) ≤ M := hgrid j t ⟨hs_lo.trans hle, ht_in⟩
      have htri := dist_triangle (γ s) (γ xj) (γ t)
      rw [dist_comm (γ xj) (γ t)] at htri
      linarith
    · have hk1 : k + 1 < m := by
        by_contra hge
        have hkm : k + 1 = m := by omega
        have hcast : (j : ℝ) + 1 = m := by exact_mod_cast hkm
        linarith [t.2.2, show a + ((j : ℝ) + 1) * w = b by rw [hcast, hmw]; ring]
      let j' : Fin m := ⟨k + 1, hk1⟩
      let xj' : Set.Icc a b := ⟨a + (j' : ℝ) * w, gridPoint_mem_Icc_aux hab.le j'⟩
      have hmid : dist (γ xj') (γ xj) ≤ M :=
        hgrid j xj' ⟨by dsimp [xj', j', j]; push_cast; linarith,
          by dsimp [xj', j', j]; push_cast; exact le_rfl⟩
      have hdt' : dist (γ t) (γ xj') ≤ M :=
        hgrid j' t ⟨by dsimp [j']; push_cast; exact ht_out.le,
          by dsimp [j']; push_cast; linarith [hst, hδ]⟩
      have htri := dist_triangle4 (γ s) (γ xj) (γ xj') (γ t)
      rw [dist_comm (γ xj) (γ xj'), dist_comm (γ xj') (γ t)] at htri
      linarith

/-- **Uniform grid-chaining bound on `[a, b]`** (Billingsley). If `[a, b]` (`a ≤ b`) is partitioned
into `m > 0` equal subintervals of width `(b - a) / m`, `0 ≤ δ ≤ (b - a) / m`, `0 ≤ M`, and the
oscillation of `γ : C(Set.Icc a b, E)` from the left endpoint of each grid cell across that cell is
at most `M`, then `γ.modulusOfContinuity δ ≤ 3 * M`. -/
theorem modulusOfContinuity_le_three_mul_of_grid (hab : a ≤ b) (γ : C(Set.Icc a b, E))
    {m : ℕ} (hm : 0 < m) {δ M : ℝ} (hδ₀ : 0 ≤ δ) (hδ : δ ≤ (b - a) / m) (hM : 0 ≤ M)
    (hgrid : ∀ (j : Fin m) (t : Set.Icc a b),
      a + (j : ℝ) * ((b - a) / m) ≤ t.1 ∧ t.1 ≤ a + ((j : ℝ) + 1) * ((b - a) / m) →
        dist (γ t) (γ ⟨a + (j : ℝ) * ((b - a) / m),
          ⟨le_add_of_nonneg_right (mul_nonneg (Nat.cast_nonneg j)
            (div_nonneg (sub_nonneg.mpr hab) (Nat.cast_nonneg m))),
            by
              rw [mul_div_left_comm]
              linarith [mul_le_of_le_one_right (sub_nonneg.mpr hab)
                (div_le_one_of_le₀ (Nat.cast_le.mpr j.isLt.le) (Nat.cast_nonneg m))]⟩⟩) ≤ M) :
    γ.modulusOfContinuity δ ≤ 3 * M := by
  refine (γ.modulusOfContinuity_le_iff hδ₀ (mul_nonneg zero_le_three hM)).mpr fun s t hst ↦ ?_
  rcases eq_or_lt_of_le hab with rfl | hab_lt
  · rw [show s = t from Subtype.ext (by linarith [s.2.1, s.2.2, t.2.1, t.2.2])]
    simpa using mul_nonneg zero_le_three hM
  · rw [Subtype.dist_eq, Real.dist_eq] at hst
    rcases le_total (s : ℝ) t with hle | hle
    · rw [abs_sub_comm, abs_of_nonneg (sub_nonneg.mpr hle)] at hst
      exact dist_le_three_mul_of_grid_of_le hab_lt γ hm hδ hM hgrid hle hst
    · rw [abs_of_nonneg (sub_nonneg.mpr hle)] at hst
      exact dist_comm (γ s) (γ t) ▸
        dist_le_three_mul_of_grid_of_le hab_lt γ hm hδ hM hgrid hle hst

/-- Contrapositive event inclusion for uniform grid chaining on `unitInterval`: for `m > 0` and
`0 ≤ δ ≤ 1 / m`, every path `γ : C(unitInterval, E)` with `η ≤ γ.modulusOfContinuity δ` exceeds
`η / 3` from the left endpoint `j / m` on at least one grid cell `[j / m, (j + 1) / m]`. -/
theorem setOf_modulusOfContinuity_ge_subset_iUnion_unitInterval {m : ℕ} (hm : 0 < m)
    {δ : ℝ} (hδ₀ : 0 ≤ δ) (hδ : δ ≤ 1 / (m : ℝ)) (η : ℝ) :
    {γ : C(unitInterval, E) | η ≤ γ.modulusOfContinuity δ} ⊆
      ⋃ j : Fin m, {γ : C(unitInterval, E) | ∃ t : unitInterval,
        ((j : ℝ) / m ≤ t.1 ∧ t.1 ≤ ((j : ℝ) + 1) / m) ∧
          η / 3 ≤ dist (γ t) (γ ⟨(j : ℝ) / m,
            unitInterval.div_mem (Nat.cast_nonneg j) (Nat.cast_nonneg m)
              (Nat.cast_le.mpr j.isLt.le)⟩)} := by
  intro γ hγη
  change η ≤ γ.modulusOfContinuity δ at hγη
  let xPt : Fin m → unitInterval := fun j ↦ ⟨(j : ℝ) / m,
    unitInterval.div_mem (Nat.cast_nonneg j) (Nat.cast_nonneg m) (Nat.cast_le.mpr j.isLt.le)⟩
  have hcell_max : ∀ j : Fin m, ∃ tj : unitInterval,
      ((j : ℝ) / m ≤ tj.1 ∧ tj.1 ≤ ((j : ℝ) + 1) / m) ∧
        ∀ t : unitInterval, ((j : ℝ) / m ≤ t.1 ∧ t.1 ≤ ((j : ℝ) + 1) / m) →
          dist (γ t) (γ (xPt j)) ≤ dist (γ tj) (γ (xPt j)) := fun j ↦ by
    let Cj : Set unitInterval := {t : unitInterval | (j : ℝ) / m ≤ t.1 ∧ t.1 ≤ ((j : ℝ) + 1) / m}
    have hCj_comp : IsCompact Cj :=
      ((isClosed_le continuous_const continuous_subtype_val).inter
        (isClosed_le continuous_subtype_val continuous_const)).isCompact
    have hCj_ne : Cj.Nonempty := ⟨xPt j, le_rfl, by
      change (j : ℝ) / m ≤ ((j : ℝ) + 1) / m; gcongr; linarith⟩
    obtain ⟨tj, htj_mem, htj_max⟩ :=
      hCj_comp.exists_isMaxOn hCj_ne (γ.continuous.dist continuous_const).continuousOn
    exact ⟨tj, htj_mem, fun t ht ↦ htj_max ht⟩
  choose tj htj_mem htj_max using hcell_max
  obtain ⟨j₀, -, hj₀_max⟩ := Finset.exists_max_image Finset.univ
    (fun j : Fin m ↦ dist (γ (tj j)) (γ (xPt j)))
    (Finset.univ_nonempty_iff.mpr (Fin.pos_iff_nonempty.mp hm))
  have hmod : γ.modulusOfContinuity δ ≤ 3 * dist (γ (tj j₀)) (γ (xPt j₀)) := by
    refine modulusOfContinuity_le_three_mul_of_grid zero_le_one γ hm hδ₀
      (by simpa using hδ) dist_nonneg fun j t ht ↦ ?_
    have ht' : (j : ℝ) / m ≤ t.1 ∧ t.1 ≤ ((j : ℝ) + 1) / m := by
      simpa [zero_add, sub_zero, div_eq_mul_inv] using ht
    convert (htj_max j t ht').trans (hj₀_max j (Finset.mem_univ j)) using 3
    ext; simp [xPt, div_eq_mul_inv]
  exact Set.mem_iUnion.mpr ⟨j₀, tj j₀, htj_mem j₀, by linarith [hγη.trans hmod]⟩

end IntervalChaining

end ContinuousMap

namespace MeasureTheory

/-- Finite-grid union bound on `unitInterval` for the tail event `{γ | η ≤ γ.modulusOfContinuity δ}`
at step size `0 ≤ δ ≤ 1 / m` (`m > 0`). -/
theorem measure_modulusOfContinuity_ge_le_sum_unitInterval
    {E : Type*} [PseudoMetricSpace E] (P : Measure C(unitInterval, E))
    {m : ℕ} (hm : 0 < m) {δ : ℝ} (hδ₀ : 0 ≤ δ) (hδ : δ ≤ 1 / (m : ℝ)) (η : ℝ) :
    P {γ : C(unitInterval, E) | η ≤ γ.modulusOfContinuity δ} ≤
      ∑ j : Fin m, P {γ : C(unitInterval, E) | ∃ t : unitInterval,
        ((j : ℝ) / m ≤ t.1 ∧ t.1 ≤ ((j : ℝ) + 1) / m) ∧
          η / 3 ≤ dist (γ t) (γ ⟨(j : ℝ) / m,
            unitInterval.div_mem (Nat.cast_nonneg j) (Nat.cast_nonneg m)
              (Nat.cast_le.mpr j.isLt.le)⟩)} :=
  (measure_mono
    (ContinuousMap.setOf_modulusOfContinuity_ge_subset_iUnion_unitInterval hm hδ₀ hδ η)).trans
    (measure_iUnion_fintype_le P _)

/-- Equivalence between uniform modulus-of-continuity tail control via
`ContinuousMap.modulusOfContinuity` and `TauCeti`'s strict-pair oscillation condition on any compact
pseudometric domain `T`. -/
theorem forall_modulusOfContinuity_le_iff_continuity_modulus
    {T E : Type*} [PseudoMetricSpace T] [CompactSpace T] [PseudoMetricSpace E]
    {S : Set (Measure C(T, E))} :
    (∀ η > 0, ∀ ε > 0, ∃ δ > 0, ∀ P ∈ S,
      P {γ : C(T, E) | η ≤ γ.modulusOfContinuity δ} ≤ ε) ↔
    (∀ η > 0, ∀ ε > 0, ∃ δ > 0, ∀ P ∈ S,
      P {γ : C(T, E) | ∃ s t : T, dist s t < δ ∧ η ≤ dist (γ s) (γ t)} ≤ ε) := by
  refine ⟨fun h η hη ε hε ↦ ?_, fun h η hη ε hε ↦ ?_⟩
  · obtain ⟨δ, hδ, hδS⟩ := h η hη ε hε
    refine ⟨δ, hδ, fun P hP ↦ (measure_mono ?_).trans (hδS P hP)⟩
    rintro γ ⟨s, t, hst, hle⟩
    exact hle.trans (ContinuousMap.dist_le_modulusOfContinuity hδ.le hst.le)
  · obtain ⟨δ, hδ, hδS⟩ := h η hη ε hε
    refine ⟨δ / 2, half_pos hδ, fun P hP ↦ (measure_mono ?_).trans (hδS P hP)⟩
    intro γ hγ
    change η ≤ γ.modulusOfContinuity (δ / 2) at hγ
    by_cases hT : Nonempty T
    · obtain ⟨s, t, hst, hEq⟩ := γ.exists_dist_eq_modulusOfContinuity (half_pos hδ).le
      exact ⟨s, t, hst.trans_lt (half_lt_self hδ), hEq ▸ hγ⟩
    · have : IsEmpty T := not_nonempty_iff.mp hT
      simp [ContinuousMap.modulusOfContinuity_of_isEmpty] at hγ
      linarith

/-- **Single-basepoint Arzelà–Ascoli tightness characterization on `C([a, b], E)`**. For `a ≤ b`
and a proper Borel metric space `E`, a family `S` of Borel measures on `C(Set.Icc a b, E)` is tight
if and only if its left-endpoint marginals `P.map (fun γ ↦ γ a)` are tight and `S` has a uniform
modulus of continuity in probability. -/
theorem isTightMeasureSet_continuousMap_Icc_iff_eval_left_and_modulus
    {a b : ℝ} (hab : a ≤ b) {E : Type*} [MetricSpace E] [ProperSpace E]
    [MeasurableSpace E] [BorelSpace E] {S : Set (Measure C(Set.Icc a b, E))} :
    IsTightMeasureSet S ↔
      IsTightMeasureSet
        ((fun P : Measure C(Set.Icc a b, E) ↦
          P.map (fun γ ↦ γ ⟨a, Set.left_mem_Icc.mpr hab⟩)) '' S) ∧
        ∀ η > 0, ∀ ε > 0, ∃ δ > 0, ∀ P ∈ S,
          P {γ | η ≤ γ.modulusOfContinuity δ} ≤ ε := by
  let a₀ : Set.Icc a b := ⟨a, Set.left_mem_Icc.mpr hab⟩
  rw [TauCeti.isTightMeasureSet_iff_map_eval_and_continuity_modulus (D := Set.univ) dense_univ,
    ← forall_modulusOfContinuity_le_iff_continuity_modulus]
  refine ⟨fun ⟨heval, hmod⟩ ↦ ⟨heval a₀ (Set.mem_univ a₀), hmod⟩, fun ⟨hleft, hmod⟩ ↦ ⟨?_, hmod⟩⟩
  intro t _
  rw [isTightMeasureSet_iff_exists_isCompact_measure_compl_le]
  intro ε hε
  by_cases hE : Nonempty E
  · obtain ⟨x₀⟩ := hE
    have hε2 : (0 : ℝ≥0∞) < ε / 2 := ENNReal.div_pos hε.ne' (by norm_num)
    obtain ⟨K₀, hK₀, hK₀S⟩ :=
      isTightMeasureSet_iff_exists_isCompact_measure_compl_le.mp hleft (ε / 2) hε2
    obtain ⟨C₀, hC₀⟩ := hK₀.isBounded.subset_closedBall x₀
    obtain ⟨δ, hδ, hδS⟩ := hmod 1 zero_lt_one (ε / 2) hε2
    let N : ℕ := ⌊(b - a) / δ⌋₊ + 1
    let Kt : Set E := Metric.closedBall x₀ ((N : ℝ) + C₀)
    refine ⟨Kt, isCompact_closedBall x₀ _, ?_⟩
    rintro _ ⟨P, hP, rfl⟩
    rw [Measure.map_apply (continuous_eval_const t).measurable
      isClosed_closedBall.measurableSet.compl]
    have hsub : (fun γ : C(Set.Icc a b, E) ↦ γ t) ⁻¹' Ktᶜ ⊆
        (fun γ : C(Set.Icc a b, E) ↦ γ a₀) ⁻¹' K₀ᶜ ∪
          {γ : C(Set.Icc a b, E) | 1 ≤ γ.modulusOfContinuity δ} := by
      intro γ hγ
      by_contra hnot
      simp only [Set.mem_union, Set.mem_preimage, Set.mem_compl_iff, Set.mem_ofPred_eq,
        not_or, not_not, not_le] at hnot
      have ha₀ : dist (γ a₀) x₀ ≤ C₀ := Metric.mem_closedBall.mp (hC₀ hnot.1)
      have hstep : dist (γ t) (γ a₀) ≤ N :=
        (ContinuousMap.dist_apply_sub_left_le_mul_modulusOfContinuity hab γ hδ t).trans
          (mul_le_of_le_one_right (Nat.cast_nonneg N) hnot.2.le)
      exact hγ (Metric.mem_closedBall.mpr
        ((dist_triangle (γ t) (γ a₀) x₀).trans (add_le_add hstep ha₀)))
    have hmap₀ : P ((fun γ : C(Set.Icc a b, E) ↦ γ a₀) ⁻¹' K₀ᶜ) ≤ ε / 2 := by
      rw [← Measure.map_apply (continuous_eval_const a₀).measurable
        hK₀.isClosed.measurableSet.compl]
      exact hK₀S _ ⟨P, hP, rfl⟩
    exact (measure_mono hsub).trans
      ((measure_union_le _ _).trans
        ((add_le_add hmap₀ (hδS P hP)).trans_eq (ENNReal.add_halves ε)))
  · have : IsEmpty E := not_nonempty_iff.mp hE
    exact ⟨∅, isCompact_empty, fun μ _ ↦ by simp [Set.eq_empty_of_isEmpty (∅ᶜ : Set E)]⟩

/-- **Single-basepoint Arzelà–Ascoli tightness characterization on `C(unitInterval, E)`**. For a
proper Borel metric space `E`, a set `S` of Borel measures on `C(unitInterval, E)` is tight if and
only if its time-`0` marginals `P.map (fun γ ↦ γ 0)` are tight and `S` has a uniform modulus of
continuity in probability. -/
theorem isTightMeasureSet_continuousMap_unitInterval_iff_eval_zero_and_modulus
    {E : Type*} [MetricSpace E] [ProperSpace E] [MeasurableSpace E] [BorelSpace E]
    {S : Set (Measure C(unitInterval, E))} :
    IsTightMeasureSet S ↔
      IsTightMeasureSet
        ((fun P : Measure C(unitInterval, E) ↦ P.map (fun γ ↦ γ 0)) '' S) ∧
        ∀ η > 0, ∀ ε > 0, ∃ δ > 0, ∀ P ∈ S,
          P {γ | η ≤ γ.modulusOfContinuity δ} ≤ ε :=
  isTightMeasureSet_continuousMap_Icc_iff_eval_left_and_modulus zero_le_one

/-- **Sharpness of connectedness of the domain**: equipping the two-point compact disconnected
space `Bool` with a compatible metric (`TopologicalSpace.metrizableSpaceMetric Bool`) and taking the
proper target `ℝ`, the Dirac laws at `γₙ(false) = 0, γₙ(true) = n` have tight `false`-marginals and
a trivial uniform modulus of continuity in probability, yet fail to be tight on `C(Bool, ℝ)`. -/
theorem exists_tight_eval_false_and_modulus_not_isTightMeasureSet_bool :
    let : MetricSpace Bool := TopologicalSpace.metrizableSpaceMetric Bool
    ∃ S : Set (Measure C(Bool, ℝ)),
      (∀ P ∈ S, IsProbabilityMeasure P) ∧
      IsTightMeasureSet ((fun P : Measure C(Bool, ℝ) ↦ P.map (fun γ ↦ γ false)) '' S) ∧
      (∀ η > 0, ∀ ε > 0, ∃ δ > 0, ∀ P ∈ S, P {γ | η ≤ γ.modulusOfContinuity δ} ≤ ε) ∧
      ¬ IsTightMeasureSet S := by
  let : MetricSpace Bool := TopologicalSpace.metrizableSpaceMetric Bool
  let g : ℕ → C(Bool, ℝ) :=
    fun n ↦ ⟨fun b ↦ if b then (n : ℝ) else 0, continuous_of_discreteTopology⟩
  let S : Set (Measure C(Bool, ℝ)) := Set.range fun n ↦ Measure.dirac (g n)
  refine ⟨S, ?_, ?_, ?_, ?_⟩
  · rintro _ ⟨n, rfl⟩; infer_instance
  · rw [isTightMeasureSet_iff_exists_isCompact_measure_compl_le]
    refine fun ε _ ↦ ⟨{(0 : ℝ)}, isCompact_singleton, ?_⟩
    rintro _ ⟨_, ⟨n, rfl⟩, rfl⟩; dsimp only
    rw [Measure.map_dirac' (continuous_eval_const false).measurable]; simp [g]
  · intro η hη ε _
    have hd : 0 < dist false true := dist_pos.mpr Bool.false_ne_true
    refine ⟨dist false true / 2, half_pos hd, fun P _ ↦ ?_⟩
    have hempty : {γ : C(Bool, ℝ) | η ≤ γ.modulusOfContinuity (dist false true / 2)} = ∅ := by
      ext γ
      simp only [Set.mem_ofPred_eq, Set.mem_empty_iff_false, iff_false, not_le]
      refine lt_of_le_of_lt ((γ.modulusOfContinuity_le_iff (half_pos hd).le le_rfl).mpr
        fun s t hst ↦ ?_) hη
      have hlt : dist s t < dist false true := hst.trans_lt (half_lt_self hd)
      cases s <;> cases t <;> simp_all [dist_comm]
    simp [hempty]
  · intro hS
    obtain ⟨K, hK, hKS⟩ := isTightMeasureSet_iff_exists_isCompact_measure_compl_le.mp
      (hS.map (continuous_eval_const true)) (1 / 2) (by norm_num)
    obtain ⟨R, hR⟩ := hK.isBounded.subset_closedBall (0 : ℝ)
    obtain ⟨n, hn⟩ := exists_nat_gt R
    have hnK : (n : ℝ) ∈ K := by
      by_contra hnK
      have hle := hKS _ ⟨_, ⟨n, rfl⟩, rfl⟩
      dsimp only at hle
      rw [Measure.map_dirac' (continuous_eval_const true).measurable] at hle
      have hgt : g n true = (n : ℝ) := rfl
      rw [hgt, Measure.dirac_apply_of_mem hnK] at hle
      norm_num at hle
    have hball := Metric.mem_closedBall.mp (hR hnK)
    rw [Real.dist_eq, sub_zero, abs_of_nonneg (Nat.cast_nonneg (α := ℝ) n)] at hball
    linarith

/-- **Sharpness of properness of the target**: on the connected unit interval `unitInterval` with
values in the separable Hilbert space `lp (fun _ : ℕ ↦ ℝ) 2` (equipped with its Borel σ-algebra),
the Dirac laws along the `1`-Lipschitz basis rays `γₙ(t) = t • eₙ` all start at `0` and share a
`1`-Lipschitz modulus of continuity, yet fail to form a tight set of measures. -/
theorem exists_tight_eval_zero_and_modulus_not_isTightMeasureSet_lp :
    let : MeasurableSpace (lp (fun _ : ℕ ↦ ℝ) 2) := borel (lp (fun _ : ℕ ↦ ℝ) 2)
    ∃ S : Set (Measure C(unitInterval, lp (fun _ : ℕ ↦ ℝ) 2)),
      (∀ P ∈ S, IsProbabilityMeasure P) ∧
      IsTightMeasureSet
        ((fun P : Measure C(unitInterval, lp (fun _ : ℕ ↦ ℝ) 2) ↦
          P.map (fun γ ↦ γ 0)) '' S) ∧
      (∀ η > 0, ∀ ε > 0, ∃ δ > 0, ∀ P ∈ S,
        P {γ | η ≤ γ.modulusOfContinuity δ} ≤ ε) ∧
      ¬ IsTightMeasureSet S := by
  let : MeasurableSpace (lp (fun _ : ℕ ↦ ℝ) 2) := borel (lp (fun _ : ℕ ↦ ℝ) 2)
  have : BorelSpace (lp (fun _ : ℕ ↦ ℝ) 2) := ⟨rfl⟩
  obtain ⟨γ, hlip, h0, hnot_comp⟩ := TauCeti.exists_lipschitzWith_one_not_isCompact_closure_range
  let S : Set (Measure C(unitInterval, lp (fun _ : ℕ ↦ ℝ) 2)) :=
    Set.range fun n ↦ Measure.dirac (γ n)
  refine ⟨S, ?_, ?_, ?_, ?_⟩
  · rintro _ ⟨n, rfl⟩; infer_instance
  · rw [isTightMeasureSet_iff_exists_isCompact_measure_compl_le]
    refine fun ε _ ↦ ⟨{0}, isCompact_singleton, ?_⟩
    rintro _ ⟨_, ⟨n, rfl⟩, rfl⟩
    dsimp only
    rw [Measure.map_dirac' (continuous_eval_const (0 : unitInterval)).measurable]
    simp [show γ n 0 = 0 from h0 n]
  · intro η hη ε _
    refine ⟨η / 2, half_pos hη, ?_⟩
    rintro _ ⟨n, rfl⟩
    have hnot : (γ n).modulusOfContinuity (η / 2) < η := by
      simpa using (ContinuousMap.modulusOfContinuity_le_of_lipschitzWith
        (hlip n) (half_pos hη).le).trans_lt (by simpa using half_lt_self hη)
    have hmem : γ n ∉ {c : C(unitInterval, lp (fun _ : ℕ ↦ ℝ) 2) |
        η ≤ c.modulusOfContinuity (η / 2)} := not_le.mpr hnot
    simp [hmem]
  · intro hS
    obtain ⟨K, hK, hKS⟩ :=
      isTightMeasureSet_iff_exists_isCompact_measure_compl_le.mp hS (1 / 2) (by norm_num)
    refine hnot_comp (hK.of_isClosed_subset isClosed_closure (closure_minimal ?_ hK.isClosed))
    rintro _ ⟨n, rfl⟩
    by_contra hnotK
    have hle := hKS _ ⟨n, rfl⟩
    rw [Measure.dirac_apply_of_mem hnotK] at hle
    norm_num at hle

end MeasureTheory
