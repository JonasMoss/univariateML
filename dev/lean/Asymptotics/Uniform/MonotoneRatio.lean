module

public import Asymptotics.Uniform.LikelihoodRatio
public import Mathlib.MeasureTheory.Integral.Lebesgue.Markov
import Mathlib.Tactic

set_option linter.style.header false

/-! # A bound for the likelihood ratio statistic under monotone likelihood ratios

Suppose every likelihood ratio against the truth is a monotone function of one real
statistic `S`, nondecreasing for some members of the model and nonincreasing for the others.
Then `P (D > c) ≤ 2 exp (-c / 2)`, whatever the sample size and whatever the model.

By Markov's inequality each single ratio exceeds `exp (c / 2)` with probability at most
`exp (-c / 2)`. For the nondecreasing ratios these events are upper sets in `S`, hence nested,
so the same bound holds for their union, however many members there are.
This is the Chernoff argument of `dev/research/uniform-wilks/rare.md` without Kullback divergences.

## Deviations

None. The result is more general than the written one, which is for exponential families
(see `Asymptotics.Uniform.ExpTail`).
-/

public section

open Set MeasureTheory
open scoped ENNReal NNReal

namespace Asymptotics.Uniform

variable {Ω Θ : Type*} [MeasurableSpace Ω] {P : Measure Ω}

/-- Upper sets of the line are nested, so a bound for each of them bounds their union.
No measurability is needed. -/
theorem measure_preimage_iUnion_upper_le {ι : Type*} (S : Ω → ℝ) {U : ι → Set ℝ}
    (hU : ∀ i, IsUpperSet (U i)) {b : ℝ≥0∞} (h : ∀ i, P (S ⁻¹' U i) ≤ b) :
    P (S ⁻¹' ⋃ i, U i) ≤ b := by
  by_cases hl : ∃ a, IsLeast (⋃ i, U i) a
  · obtain ⟨a, ha, hle⟩ := hl
    obtain ⟨i, hi⟩ := mem_iUnion.mp ha
    exact (measure_mono (preimage_mono fun x hx ↦ hU i (hle hx) hi)).trans (h i)
  · obtain ⟨T, hT, he⟩ := TopologicalSpace.isOpen_iUnion_countable
      (fun a : ⋃ i, U i ↦ Ioi (a : ℝ)) fun _ ↦ isOpen_Ioi
    have hsub : (⋃ i, U i) ⊆ ⋃ a ∈ T, Ioi (a : ℝ) := by
      intro x hx
      rw [he]
      by_contra hn
      refine hl ⟨x, hx, fun y hy ↦ not_lt.mp fun hyx ↦ hn (mem_iUnion.mpr ⟨⟨y, hy⟩, hyx⟩)⟩
    refine (measure_mono (preimage_mono hsub)).trans ?_
    rw [preimage_iUnion₂, measure_biUnion_eq_iSup hT]
    · refine iSup₂_le fun a _ ↦ ?_
      obtain ⟨i, hi⟩ := mem_iUnion.mp a.2
      exact (measure_mono (preimage_mono fun x hx ↦ hU i (le_of_lt hx) hi)).trans (h i)
    · intro a ha b hb
      rcases le_total (a : ℝ) b with hab | hab
      · exact ⟨a, ha, subset_rfl, preimage_mono (Ioi_subset_Ioi hab)⟩
      · exact ⟨b, hb, preimage_mono (Ioi_subset_Ioi hab), subset_rfl⟩

/-- One side: among nondecreasing functions of `S` with mean at most one,
the chance that any of them exceeds `k` is at most `1 / k`. -/
theorem measure_exists_monotone_gt_le {S : Ω → ℝ} (hS : AEMeasurable S P)
    {ι : Type*} {r : ι → ℝ → ℝ≥0∞} (hr : ∀ i, Monotone (r i))
    (hi : ∀ i, ∫⁻ ω, r i (S ω) ∂P ≤ 1) {k : ℝ≥0∞} (hk : k ≠ 0) (hk' : k ≠ ∞) :
    P {ω | ∃ i, k < r i (S ω)} ≤ k⁻¹ := by
  have he : {ω | ∃ i, k < r i (S ω)} = S ⁻¹' ⋃ i, {s | k < r i s} := by
    ext ω; simp
  rw [he]
  refine measure_preimage_iUnion_upper_le S (fun i s t hst hs ↦ lt_of_lt_of_le hs (hr i hst))
    fun i ↦ ?_
  calc P (S ⁻¹' {s | k < r i s}) ≤ P {ω | k ≤ r i (S ω)} :=
        measure_mono fun _ hω ↦ mem_ofPred.mpr (le_of_lt hω)
    _ ≤ (∫⁻ ω, r i (S ω) ∂P) / k :=
      meas_ge_le_lintegral_div ((hr i).measurable.comp_aemeasurable hS) hk hk'
    _ ≤ 1 / k := ENNReal.div_le_div_right (hi i) k
    _ = k⁻¹ := one_div k

/-- The same for nonincreasing functions. -/
theorem measure_exists_antitone_gt_le {S : Ω → ℝ} (hS : AEMeasurable S P)
    {ι : Type*} {r : ι → ℝ → ℝ≥0∞} (hr : ∀ i, Antitone (r i))
    (hi : ∀ i, ∫⁻ ω, r i (S ω) ∂P ≤ 1) {k : ℝ≥0∞} (hk : k ≠ 0) (hk' : k ≠ ∞) :
    P {ω | ∃ i, k < r i (S ω)} ≤ k⁻¹ := by
  simpa using measure_exists_monotone_gt_le (r := fun i s ↦ r i (-s)) hS.neg
    (fun i s t hst ↦ hr i (neg_le_neg hst)) (by simpa using hi) hk hk'

variable {L : Θ → Ω → ℝ≥0∞} {M : Set Θ} {θ₀ : Θ} {S : Ω → ℝ} {r : Θ → ℝ → ℝ≥0∞}

omit [MeasurableSpace Ω] in
private theorem exists_ratio_gt {c : ℝ≥0} {ω : Ω}
    (h0 : L θ₀ ω ≠ 0 ∧ L θ₀ ω ≠ ∞) (hL : ∀ θ ∈ M, L θ ω ≤ r θ (S ω) * L θ₀ ω)
    (hω : c < lrStat (fun θ ↦ ENNReal.log (L θ ω)) M {θ₀}) :
    ∃ θ ∈ M, ENNReal.ofReal (Real.exp (c / 2)) < r θ (S ω) := by
  rw [lt_lrStat_log_iff] at hω
  simp only [iSup_singleton, h0, false_or] at hω
  obtain ⟨θ, hθ⟩ := lt_iSup_iff.mp hω
  obtain ⟨hm, hθ⟩ := lt_iSup_iff.mp hθ
  exact ⟨θ, hm, lt_of_mul_lt_mul_right' (hθ.trans_le (hL θ hm))⟩

private theorem inv_exp (c : ℝ≥0) :
    (ENNReal.ofReal (Real.exp (c / 2)))⁻¹ = ENNReal.ofReal (Real.exp (-c / 2)) := by
  rw [← ENNReal.ofReal_inv_of_pos (Real.exp_pos _), ← Real.exp_neg, neg_div]

/-- **Monotone likelihood ratios.** If almost surely every likelihood in the model is at most
`r θ (S)` times the true one, where each `r θ` is monotone in one direction or the other and has
mean at most one, then the likelihood ratio statistic for the full parameter exceeds `c` with
probability at most `2 exp (-c / 2)`. -/
theorem lrStat_tail_of_monotone_ratio (hS : AEMeasurable S P)
    (hr : ∀ θ ∈ M, Monotone (r θ) ∨ Antitone (r θ)) (hi : ∀ θ ∈ M, ∫⁻ ω, r θ (S ω) ∂P ≤ 1)
    (h0 : ∀ᵐ ω ∂P, L θ₀ ω ≠ 0 ∧ L θ₀ ω ≠ ∞)
    (hL : ∀ᵐ ω ∂P, ∀ θ ∈ M, L θ ω ≤ r θ (S ω) * L θ₀ ω) (c : ℝ≥0) :
    P {ω | c < lrStat (fun θ ↦ ENNReal.log (L θ ω)) M {θ₀}} ≤
      2 * ENNReal.ofReal (Real.exp (-c / 2)) := by
  set k := ENNReal.ofReal (Real.exp (c / 2))
  have hk : k ≠ 0 := (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
  have hk' : k ≠ ∞ := ENNReal.ofReal_ne_top
  have hup := measure_exists_monotone_gt_le hS
    (r := fun θ : {θ // θ ∈ M ∧ Monotone (r θ)} ↦ r θ) (fun θ ↦ θ.2.2) (fun θ ↦ hi _ θ.2.1) hk hk'
  have hdn := measure_exists_antitone_gt_le hS
    (r := fun θ : {θ // θ ∈ M ∧ Antitone (r θ)} ↦ r θ) (fun θ ↦ θ.2.2) (fun θ ↦ hi _ θ.2.1) hk hk'
  rw [two_mul, ← inv_exp]
  refine le_trans (measure_mono_ae ?_) ((measure_union_le _ _).trans (add_le_add hup hdn))
  filter_upwards [h0, hL] with ω h0 hL hω
  obtain ⟨θ, hθ, hlt⟩ := exists_ratio_gt h0 hL hω
  exact (hr θ hθ).imp (fun h ↦ ⟨⟨θ, hθ, h⟩, hlt⟩) fun h ↦ ⟨⟨θ, hθ, h⟩, hlt⟩

/-- If all ratios are nondecreasing, the factor two is not needed. -/
theorem lrStat_tail_of_nondecreasing_ratio (hS : AEMeasurable S P)
    (hr : ∀ θ ∈ M, Monotone (r θ)) (hi : ∀ θ ∈ M, ∫⁻ ω, r θ (S ω) ∂P ≤ 1)
    (h0 : ∀ᵐ ω ∂P, L θ₀ ω ≠ 0 ∧ L θ₀ ω ≠ ∞)
    (hL : ∀ᵐ ω ∂P, ∀ θ ∈ M, L θ ω ≤ r θ (S ω) * L θ₀ ω) (c : ℝ≥0) :
    P {ω | c < lrStat (fun θ ↦ ENNReal.log (L θ ω)) M {θ₀}} ≤
      ENNReal.ofReal (Real.exp (-c / 2)) := by
  rw [← inv_exp]
  refine le_trans (measure_mono_ae ?_) (measure_exists_monotone_gt_le hS
    (r := fun θ : M ↦ r θ) (fun θ ↦ hr _ θ.2) (fun θ ↦ hi _ θ.2)
    (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne' ENNReal.ofReal_ne_top)
  filter_upwards [h0, hL] with ω h0 hL hω
  obtain ⟨θ, hθ, hlt⟩ := exists_ratio_gt h0 hL hω
  exact ⟨⟨θ, hθ⟩, hlt⟩

end Asymptotics.Uniform

end
