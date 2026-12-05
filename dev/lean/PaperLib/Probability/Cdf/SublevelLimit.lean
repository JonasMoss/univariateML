module

public import Mathlib.MeasureTheory.Measure.Lebesgue.Basic
public import Mathlib.Probability.CDF

import Mathlib.MeasureTheory.Function.L2Space
import Mathlib.Topology.Order.AtTopBotIxx
import TauCeti.Probability.Cdf

/-!
# Sublevel Distribution Functions, Continuous-Scale Cauchy Completeness, and Two-Scale Limits

This module develops the regularity of real-valued sublevel cumulative distribution functions
`ProbabilityTheory.sublevelCdf` (`F_D(z) = μ.real {ω | D ω ≤ z}`), bridges them to
`ProbabilityTheory.cdf` (`TauCeti.Probability.Cdf`), proves metric completeness of continuous-scale
Cauchy families in measure `ProbabilityTheory.IsCauchyInMeasure` as `ε → 0⁺` via dyadic
Borel–Cantelli subsequence extraction, and establishes restricted `L²` Chebyshev tail bounds,
two-sided sublevel perturbations, and the two-scale `(ε, δ)` sandwiching limit theorem for
convergence in distribution at continuity points and Lebesgue-almost everywhere.

## Main declarations

- `ProbabilityTheory.sublevelCdf`, `ProbabilityTheory.sublevelCdf_eq_cdf_map`,
  `ProbabilityTheory.sublevelCdf_id`, `ProbabilityTheory.continuousWithinAt_sublevelCdf_Ici`,
  `tfae_continuousAt_sublevelCdf`, `ae_continuousAt_sublevelCdf`.
- `ProbabilityTheory.IsCauchyInMeasure`, `ProbabilityTheory.IsCauchyInMeasure.cauchyScaleSeq`,
  `ProbabilityTheory.IsCauchyInMeasure.limitFun`,
  `ProbabilityTheory.IsCauchyInMeasure.tendstoInMeasure_limitFun`,
  `ProbabilityTheory.IsCauchyInMeasure.exists_measurable_tendstoInMeasure`.
- `ProbabilityTheory.measureReal_sub_ge_le_div_sq_setIntegral`,
  `ProbabilityTheory.measureReal_three_step_gt_le`,
  `ProbabilityTheory.measureReal_sublevel_upper_perturbation`,
  `ProbabilityTheory.measureReal_sublevel_lower_perturbation`,
  `ProbabilityTheory.tendsto_sublevelCdf_of_continuousAt`,
  `ProbabilityTheory.ae_tendsto_sublevelCdf`.
-/

public section

open Filter MeasureTheory Set
open scoped ENNReal Topology

namespace ProbabilityTheory

section PureSetIdentities

variable {M : Type*}

/-- The intersection of `{ω | D ω ≤ z + δ}` over all `δ > 0` equals `{ω | D ω ≤ z}`. -/
theorem iInter_Ioi_le_add_eq (D : M → ℝ) (z : ℝ) :
    (⋂ δ > (0 : ℝ), {ω : M | D ω ≤ z + δ}) = {ω : M | D ω ≤ z} := by
  ext ω
  simp only [mem_iInter, mem_ofPred_eq]
  exact ⟨fun h ↦ le_of_forall_pos_le_add fun δ hδ ↦ h δ hδ, fun h δ hδ ↦ by linarith⟩

/-- The union of `{ω | D ω ≤ z - δ}` over all `δ > 0` equals `{ω | D ω < z}`. -/
theorem iUnion_Ioi_le_sub_eq (D : M → ℝ) (z : ℝ) :
    (⋃ δ > (0 : ℝ), {ω : M | D ω ≤ z - δ}) = {ω : M | D ω < z} := by
  ext ω
  simp only [mem_iUnion, mem_ofPred_eq, exists_prop]
  exact ⟨fun ⟨δ, hδ, h⟩ ↦ by linarith, fun h ↦ ⟨(z - D ω) / 2, by linarith, by linarith⟩⟩

/-- `{ω | D ω ≤ z}` decomposes as `{ω | D ω < z} ∪ {ω | D ω = z}`. -/
theorem sublevel_le_eq_lt_union_eq (D : M → ℝ) (z : ℝ) :
    {ω : M | D ω ≤ z} = {ω : M | D ω < z} ∪ {ω : M | D ω = z} := by
  ext ω; simp [le_iff_lt_or_eq]

/-- The strict sublevel set `{ω | D ω < z}` and the level set `{ω | D ω = z}` are disjoint. -/
theorem disjoint_sublevel_lt_eq (D : M → ℝ) (z : ℝ) :
    Disjoint {ω : M | D ω < z} {ω : M | D ω = z} := by
  rw [disjoint_iff_inter_eq_empty]
  ext ω
  simp only [mem_inter_iff, mem_ofPred_eq, mem_empty_iff_false, iff_false, not_and]
  intro hlt heq; linarith

end PureSetIdentities

section SublevelCdf

variable {M : Type*} [MeasurableSpace M]

/-- Real-valued sublevel cumulative distribution function `z ↦ μ.real {ω | D ω ≤ z}` of `D : M → ℝ`
with respect to a measure `μ` on `M`. -/
noncomputable def sublevelCdf (μ : Measure M) (D : M → ℝ) (z : ℝ) : ℝ :=
  μ.real {ω | D ω ≤ z}

/-- Function-level unfolding equation for `ProbabilityTheory.sublevelCdf`. -/
theorem sublevelCdf_def (μ : Measure M) (D : M → ℝ) :
    sublevelCdf μ D = fun z ↦ μ.real {ω | D ω ≤ z} := by rfl

/-- Pointwise evaluation of `ProbabilityTheory.sublevelCdf μ D` at threshold `z : ℝ`. -/
@[simp, grind =]
theorem sublevelCdf_apply (μ : Measure M) (D : M → ℝ) (z : ℝ) :
    sublevelCdf μ D z = μ.real {ω | D ω ≤ z} := by rfl

/-- `ProbabilityTheory.sublevelCdf` is nonnegative at every threshold `z : ℝ`. -/
theorem sublevelCdf_nonneg (μ : Measure M) (D : M → ℝ) (z : ℝ) : 0 ≤ sublevelCdf μ D z := by
  rw [sublevelCdf_apply]; exact measureReal_nonneg

/-- On a finite measure space, `ProbabilityTheory.sublevelCdf` is at most `μ.real Set.univ`. -/
theorem sublevelCdf_le_measureReal_univ (μ : Measure M) [IsFiniteMeasure μ] (D : M → ℝ) (z : ℝ) :
    sublevelCdf μ D z ≤ μ.real univ := by
  rw [sublevelCdf_apply]; exact measureReal_mono (subset_univ _)

/-- On a probability space, `ProbabilityTheory.sublevelCdf` is bounded above by `1`. -/
theorem sublevelCdf_le_one (μ : Measure M) [IsProbabilityMeasure μ] (D : M → ℝ) (z : ℝ) :
    sublevelCdf μ D z ≤ 1 :=
  (sublevelCdf_le_measureReal_univ μ D z).trans_eq probReal_univ

/-- On a probability space, `sublevelCdf μ D` of an a.e. measurable `D : M → ℝ` agrees with
`ProbabilityTheory.cdf (μ.map D)`. -/
theorem sublevelCdf_eq_cdf_map {μ : Measure M} [IsProbabilityMeasure μ] {D : M → ℝ}
    (hD : AEMeasurable D μ) (z : ℝ) : sublevelCdf μ D z = cdf (μ.map D) z := by
  rw [sublevelCdf_apply, μ.cdf_map D hD z]; rfl

/-- For a real probability measure `μ`, `sublevelCdf μ id` agrees with `ProbabilityTheory.cdf μ`. -/
@[simp high]
theorem sublevelCdf_id (μ : Measure ℝ) [IsProbabilityMeasure μ] (z : ℝ) :
    sublevelCdf μ id z = cdf μ z := by
  rw [sublevelCdf_eq_cdf_map aemeasurable_id, Measure.map_id]

/-- On a first-countable linearly ordered topological space `ι`, if `s j ⊆ s i` whenever
`a < i ≤ j`, then `μ (s r)` converges along `𝓝[>] a` to `μ (⋃ r > a, s r)`. -/
theorem _root_.MeasureTheory.tendsto_measure_biUnion_gt {μ : Measure M} {ι : Type*} {s : ι → Set M}
    [LinearOrder ι] [TopologicalSpace ι] [OrderTopology ι] [FirstCountableTopology ι] {a : ι}
    (hm : ∀ i j, a < i → i ≤ j → s j ⊆ s i) :
    Tendsto (μ ∘ s) (𝓝[>] a) (𝓝 (μ (⋃ r > a, s r))) := by
  by_cases ha : Order.IsPredPrelimit a
  · have : (atBot : Filter (Ioi a)).IsCountablyGenerated := by
      rw [← comap_coe_Ioi_nhdsGT a ha]; infer_instance
    simp_rw [← map_coe_Ioi_atBot a ha, tendsto_map'_iff, ← mem_Ioi, biUnion_eq_iUnion]
    exact tendsto_measure_iUnion_atBot fun i j h ↦ hm i j i.2 h
  · obtain ⟨b, hab⟩ := Order.not_isPredPrelimit_iff.mp ha
    simp [hab.nhdsGT]

/-- `μ {ω | D ω ≤ z - δ}` converges to `μ {ω | D ω < z}` as `δ → 0⁺`. -/
theorem tendsto_measure_le_sub_nhdsGT_zero {μ : Measure M} (D : M → ℝ) (z : ℝ) :
    Tendsto (fun δ : ℝ ↦ μ {ω | D ω ≤ z - δ}) (𝓝[>] 0) (𝓝 (μ {ω | D ω < z})) := by
  rw [← iUnion_Ioi_le_sub_eq D z]
  refine MeasureTheory.tendsto_measure_biUnion_gt fun δ₁ δ₂ _ hle ω hω ↦ ?_
  simp only [mem_ofPred_eq] at hω ⊢; linarith

variable {μ : Measure M} [IsFiniteMeasure μ]

/-- On a finite measure space, `ProbabilityTheory.sublevelCdf μ D` is monotone nondecreasing. -/
theorem monotone_sublevelCdf (D : M → ℝ) : Monotone (sublevelCdf μ D) := fun _ _ hz ↦ by
  simp only [sublevelCdf_apply]
  refine measureReal_mono fun _ hω ↦ ?_
  rw [mem_ofPred_eq] at hω ⊢; exact hω.trans hz

/-- On a finite measure space, `sublevelCdf μ D (z - δ)` converges to `μ.real {ω | D ω < z}` as
`δ → 0⁺`. -/
theorem tendsto_sublevelCdf_sub_nhdsGT_zero (D : M → ℝ) (z : ℝ) :
    Tendsto (fun δ : ℝ ↦ sublevelCdf μ D (z - δ)) (𝓝[>] 0) (𝓝 (μ.real {ω | D ω < z})) := by
  simp only [sublevelCdf_apply, measureReal_def]
  exact (ENNReal.tendsto_toReal (measure_ne_top μ _)).comp (tendsto_measure_le_sub_nhdsGT_zero D z)

/-- On a finite measure space, for measurable `D : M → ℝ`, `μ {ω | D ω ≤ z + δ}` converges to
`μ {ω | D ω ≤ z}` as `δ → 0⁺`. -/
theorem tendsto_measure_le_add_nhdsGT_zero {D : M → ℝ} (hD : Measurable D) (z : ℝ) :
    Tendsto (fun δ : ℝ ↦ μ {ω | D ω ≤ z + δ}) (𝓝[>] 0) (𝓝 (μ {ω | D ω ≤ z})) := by
  rw [← iInter_Ioi_le_add_eq D z]
  refine tendsto_measure_biInter_gt (fun _ _ ↦ (hD measurableSet_Iic).nullMeasurableSet)
    (fun _ _ _ hle _ hω ↦ ?_) ⟨1, one_pos, measure_ne_top _ _⟩
  simp only [mem_ofPred_eq] at hω ⊢; linarith

/-- On a finite measure space, for measurable `D : M → ℝ`, `sublevelCdf μ D (z + δ)` converges to
`sublevelCdf μ D z` as `δ → 0⁺`. -/
theorem tendsto_sublevelCdf_add_nhdsGT_zero {D : M → ℝ} (hD : Measurable D) (z : ℝ) :
    Tendsto (fun δ : ℝ ↦ sublevelCdf μ D (z + δ)) (𝓝[>] 0) (𝓝 (sublevelCdf μ D z)) := by
  simp only [sublevelCdf_apply, measureReal_def]
  exact (ENNReal.tendsto_toReal (measure_ne_top μ _)).comp (tendsto_measure_le_add_nhdsGT_zero hD z)

/-- On a finite measure space, `sublevelCdf μ D` is right-continuous (`ContinuousWithinAt` on
`Set.Ici z`) at every `z : ℝ` whenever `D : M → ℝ` is measurable. -/
theorem continuousWithinAt_sublevelCdf_Ici {D : M → ℝ} (hD : Measurable D) (z : ℝ) :
    ContinuousWithinAt (sublevelCdf μ D) (Ici z) z := by
  rw [← continuousWithinAt_Ioi_iff_Ici]
  have hr : Tendsto (fun w : ℝ ↦ w - z) (𝓝[>] z) (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr
      ⟨((continuous_sub_right z).tendsto' z 0 (sub_self z)).mono_left nhdsWithin_le_nhds,
        eventually_nhdsWithin_of_forall fun _ ↦ sub_pos.mpr⟩
  simpa only [ContinuousWithinAt, Function.comp_def, add_sub_cancel] using
    (tendsto_sublevelCdf_add_nhdsGT_zero (μ := μ) hD z).comp hr

/-- Jump decomposition: for measurable `D : M → ℝ` on a finite measure space,
`sublevelCdf μ D z = μ.real {ω | D ω < z} + μ.real {ω | D ω = z}`. -/
theorem sublevelCdf_eq_measureReal_lt_add_eq {D : M → ℝ} (hD : Measurable D) (z : ℝ) :
    sublevelCdf μ D z = μ.real {ω | D ω < z} + μ.real {ω | D ω = z} := by
  rw [sublevelCdf_apply, sublevel_le_eq_lt_union_eq D z]
  exact measureReal_union (disjoint_sublevel_lt_eq D z) (hD (measurableSet_singleton z))

/-- On a finite measure space, for measurable `D : M → ℝ`, `sublevelCdf μ D` is continuous at `z`
if and only if `μ.real {ω | D ω < z} = sublevelCdf μ D z`. -/
theorem continuousAt_sublevelCdf_iff_measureReal_lt_eq {D : M → ℝ} (hD : Measurable D) (z : ℝ) :
    ContinuousAt (sublevelCdf μ D) z ↔ μ.real {ω | D ω < z} = sublevelCdf μ D z := by
  rw [continuousAt_iff_continuous_left'_right']
  have hl : Tendsto (fun w : ℝ ↦ z - w) (𝓝[<] z) (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr
      ⟨((continuous_sub_left z).tendsto' z 0 (sub_self z)).mono_left nhdsWithin_le_nhds,
        eventually_nhdsWithin_of_forall fun _ ↦ sub_pos.mpr⟩
  have hleft : Tendsto (sublevelCdf μ D) (𝓝[<] z) (𝓝 (μ.real {ω | D ω < z})) := by
    simpa only [Function.comp_def, sub_sub_cancel] using
      (tendsto_sublevelCdf_sub_nhdsGT_zero (μ := μ) D z).comp hl
  have hright : ContinuousWithinAt (sublevelCdf μ D) (Ioi z) z :=
    continuousWithinAt_Ioi_iff_Ici.mpr (continuousWithinAt_sublevelCdf_Ici hD z)
  refine ⟨fun ⟨h₁, _⟩ ↦ tendsto_nhds_unique hleft h₁, fun heq ↦ ⟨?_, hright⟩⟩
  simpa only [ContinuousWithinAt, ← heq] using hleft

/-- On a finite measure space, for measurable `D : M → ℝ`, `sublevelCdf μ D` is continuous at `z`
if and only if `μ.real {ω | D ω = z} = 0`. -/
theorem continuousAt_sublevelCdf_iff_measureReal_eq_zero {D : M → ℝ} (hD : Measurable D) (z : ℝ) :
    ContinuousAt (sublevelCdf μ D) z ↔ μ.real {ω | D ω = z} = 0 := by
  rw [continuousAt_sublevelCdf_iff_measureReal_lt_eq hD z,
    sublevelCdf_eq_measureReal_lt_add_eq hD z]
  constructor <;> intro h <;> linarith

/-- On a finite measure space, for measurable `D : M → ℝ`, `sublevelCdf μ D` is continuous at `z`
if and only if `μ {ω | D ω = z} = 0`. -/
theorem continuousAt_sublevelCdf_iff_measure_eq_zero {D : M → ℝ} (hD : Measurable D) (z : ℝ) :
    ContinuousAt (sublevelCdf μ D) z ↔ μ {ω | D ω = z} = 0 := by
  rw [continuousAt_sublevelCdf_iff_measureReal_eq_zero hD z, measureReal_eq_zero_iff]

/-- Four-way equivalence for continuity of `sublevelCdf μ D` of a measurable `D : M → ℝ` on a
finite measure space `(M, μ)` at `z : ℝ`. -/
theorem tfae_continuousAt_sublevelCdf {D : M → ℝ} (hD : Measurable D) (z : ℝ) :
    List.TFAE
      [ContinuousAt (sublevelCdf μ D) z,
        μ.real {ω | D ω < z} = sublevelCdf μ D z,
        μ.real {ω | D ω = z} = 0,
        μ {ω | D ω = z} = 0] := by
  have h12 := continuousAt_sublevelCdf_iff_measureReal_lt_eq (μ := μ) hD z
  have h13 := continuousAt_sublevelCdf_iff_measureReal_eq_zero (μ := μ) hD z
  have h14 := continuousAt_sublevelCdf_iff_measure_eq_zero (μ := μ) hD z
  simp only [List.TFAE, List.mem_cons, List.not_mem_nil, or_false, forall_eq_or_imp, forall_eq,
    ← h12, ← h13, ← h14, iff_self, and_self]

/-- On a finite measure space, the discontinuity set of `sublevelCdf μ D` is countable. -/
theorem countable_not_continuousAt_sublevelCdf (D : M → ℝ) :
    {z : ℝ | ¬ ContinuousAt (sublevelCdf μ D) z}.Countable :=
  (monotone_sublevelCdf D).countable_not_continuousAt

/-- On a finite measure space, the discontinuity set of `sublevelCdf μ D` has Lebesgue measure
zero. -/
@[simp]
theorem volume_not_continuousAt_sublevelCdf_eq_zero (D : M → ℝ) :
    volume {z : ℝ | ¬ ContinuousAt (sublevelCdf μ D) z} = 0 :=
  (countable_not_continuousAt_sublevelCdf D).measure_zero volume

/-- On a finite measure space, `sublevelCdf μ D` is continuous at Lebesgue-almost every `z : ℝ`. -/
theorem ae_continuousAt_sublevelCdf (D : M → ℝ) :
    ∀ᵐ z ∂volume, ContinuousAt (sublevelCdf μ D) z := by
  simp [ae_iff]

/-- For measurable `D : M → ℝ` on a finite measure space, `μ.real {ω | D ω < z} = sublevelCdf μ D z`
holds at Lebesgue-almost every `z : ℝ`. -/
theorem ae_measureReal_lt_eq_sublevelCdf {D : M → ℝ} (hD : Measurable D) :
    ∀ᵐ z ∂volume, μ.real {ω | D ω < z} = sublevelCdf μ D z := by
  filter_upwards [ae_continuousAt_sublevelCdf (μ := μ) D] with z hz
  exact (continuousAt_sublevelCdf_iff_measureReal_lt_eq hD z).mp hz

/-- For measurable `D : M → ℝ` on a finite measure space, `μ {ω | D ω = z} = 0` holds at
Lebesgue-almost every `z : ℝ`. -/
theorem ae_measure_eq_eq_zero {D : M → ℝ} (hD : Measurable D) :
    ∀ᵐ z ∂volume, μ {ω | D ω = z} = 0 := by
  filter_upwards [ae_continuousAt_sublevelCdf (μ := μ) D] with z hz
  exact (continuousAt_sublevelCdf_iff_measure_eq_zero hD z).mp hz

end SublevelCdf

section CauchyInMeasure

variable {M : Type*} [MeasurableSpace M]

/-- A one-parameter family `D : ℝ → M → ℝ` is Cauchy in `μ`-measure as `ε → 0⁺` if for all
`δ > 0` and `η > 0`, there exists `r > 0` such that `μ.real {ω | δ < |D ε ω - D ε' ω|} < η`
whenever `0 < ε < r` and `0 < ε' < r`. -/
def IsCauchyInMeasure (D : ℝ → M → ℝ) (μ : Measure M) : Prop :=
  ∀ δ > 0, ∀ η > 0, ∃ r > 0, ∀ ε, 0 < ε → ε < r → ∀ ε', 0 < ε' → ε' < r →
    μ.real {ω | δ < |D ε ω - D ε' ω|} < η

/-- Characterization of `ProbabilityTheory.IsCauchyInMeasure`. -/
@[simp, grind =]
theorem isCauchyInMeasure_iff {D : ℝ → M → ℝ} {μ : Measure M} :
    IsCauchyInMeasure D μ ↔
      ∀ δ > 0, ∀ η > 0, ∃ r > 0, ∀ ε, 0 < ε → ε < r → ∀ ε', 0 < ε' → ε' < r →
        μ.real {ω | δ < |D ε ω - D ε' ω|} < η := by rfl

/-- Every scale-independent family `fun _ ↦ f` satisfies `ProbabilityTheory.IsCauchyInMeasure`. -/
theorem isCauchyInMeasure_const (f : M → ℝ) (μ : Measure M) :
    IsCauchyInMeasure (fun _ ↦ f) μ := by
  rw [isCauchyInMeasure_iff]
  intro δ hδ η hη
  refine ⟨1, one_pos, fun _ _ _ _ _ _ ↦ ?_⟩
  have hempty : {ω : M | δ < |f ω - f ω|} = ∅ := by ext ω; simp [hδ.not_gt]
  rw [hempty, measureReal_empty]; exact hη

private lemma isProbabilityMeasure_volume_restrict_unitIcc :
    IsProbabilityMeasure (volume.restrict (Icc (0 : ℝ) 1)) :=
  ⟨by simp [Real.volume_Icc]⟩

/-- Non-vacuity witness on `ℝ`: there exist an atomless probability measure `μ` on `ℝ` and a
scale-varying family of measurable functions `D : ℝ → ℝ → ℝ` satisfying
`ProbabilityTheory.IsCauchyInMeasure D μ`. -/
theorem exists_isCauchyInMeasure :
    ∃ (μ : Measure ℝ) (_ : IsProbabilityMeasure μ) (_ : NullSingletonClass μ) (D : ℝ → ℝ → ℝ),
      (∀ ε > 0, Measurable (D ε)) ∧ (∀ ε₁ ε₂, D ε₁ = D ε₂ → ε₁ = ε₂) ∧
        IsCauchyInMeasure D μ := by
  refine ⟨volume.restrict (Icc (0 : ℝ) 1), isProbabilityMeasure_volume_restrict_unitIcc,
    inferInstance, fun ε x ↦ x + ε, fun ε _ ↦ measurable_id.add_const ε,
    fun ε₁ ε₂ h ↦ by simpa using congr_fun h 0, ?_⟩
  rw [isCauchyInMeasure_iff]
  intro δ hδ η hη
  refine ⟨δ / 2, half_pos hδ, fun ε hε_pos hε_lt ε' hε'_pos hε'_lt ↦ ?_⟩
  have hempty : {x : ℝ | δ < |(x + ε) - (x + ε')|} = ∅ := by
    ext x
    simp only [mem_ofPred_eq, mem_empty_iff_false, iff_false, not_lt]
    rw [show (x + ε) - (x + ε') = ε - ε' by ring, abs_le]
    exact ⟨by linarith, by linarith⟩
  rw [hempty, measureReal_empty]; exact hη

/-- Non-tautology witness on `ℝ`: there exist an atomless probability measure `μ` on `ℝ` and a
family of measurable functions `D : ℝ → ℝ → ℝ` failing `ProbabilityTheory.IsCauchyInMeasure D μ`. -/
theorem exists_not_isCauchyInMeasure :
    ∃ (μ : Measure ℝ) (_ : IsProbabilityMeasure μ) (_ : NullSingletonClass μ) (D : ℝ → ℝ → ℝ),
      (∀ ε > 0, Measurable (D ε)) ∧ ¬ IsCauchyInMeasure D μ := by
  let μ : Measure ℝ := volume.restrict (Icc (0 : ℝ) 1)
  have hprob : IsProbabilityMeasure μ := isProbabilityMeasure_volume_restrict_unitIcc
  refine ⟨μ, hprob, inferInstance, fun ε x ↦ x + (-1 : ℝ) ^ ⌊1 / ε⌋₊,
    fun _ _ ↦ measurable_id.add_const _, fun hC ↦ ?_⟩
  rw [isCauchyInMeasure_iff] at hC
  obtain ⟨r, hr_pos, hr⟩ := hC 1 one_pos (1 / 2) (by positivity)
  let n : ℕ := ⌊1 / r⌋₊ + 1
  let k₁ : ℕ := 2 * n
  let k₂ : ℕ := 2 * n + 1
  have hk₁_gt : 1 / r < (k₁ : ℝ) := (Nat.lt_floor_add_one (1 / r)).trans_le
    (by exact_mod_cast Nat.le_mul_of_pos_left n zero_lt_two)
  have hk₂_gt : 1 / r < (k₂ : ℝ) := hk₁_gt.trans (by exact_mod_cast Nat.lt_succ_self k₁)
  have hk₁_pos : (0 : ℝ) < k₁ := by exact_mod_cast Nat.mul_pos zero_lt_two (Nat.succ_pos _)
  have hk₂_pos : (0 : ℝ) < k₂ := by positivity
  have hε₁_lt : 1 / (k₁ : ℝ) < r :=
    (div_lt_iff₀ hk₁_pos).mpr (((div_lt_iff₀ hr_pos).mp hk₁_gt).trans_eq (mul_comm _ _))
  have hε₂_lt : 1 / (k₂ : ℝ) < r :=
    (div_lt_iff₀ hk₂_pos).mpr (((div_lt_iff₀ hr_pos).mp hk₂_gt).trans_eq (mul_comm _ _))
  have hbad := hr (1 / (k₁ : ℝ)) (by positivity) hε₁_lt (1 / (k₂ : ℝ)) (by positivity) hε₂_lt
  have huniv : {x : ℝ | 1 < |(x + (-1 : ℝ) ^ ⌊1 / (1 / (k₁ : ℝ))⌋₊) -
      (x + (-1 : ℝ) ^ ⌊1 / (1 / (k₂ : ℝ))⌋₊)|} = univ := by
    ext x
    simp only [one_div_one_div, Nat.floor_natCast, k₁, k₂, pow_add, pow_mul, mem_ofPred_eq,
      mem_univ, iff_true]
    norm_num
  rw [huniv, probReal_univ] at hbad; linarith

/-- Quantitative criterion for `ProbabilityTheory.IsCauchyInMeasure` from bounds of the form
`μ.real {ω | δ < |D ε ω - D ε' ω|} ≤ C * ((ε + ε') / δ ^ 2) + C' * (ε + ε')`. -/
theorem isCauchyInMeasure_of_add_div_sq_add_le {D : ℝ → M → ℝ} {μ : Measure M} {C C' : ℝ}
    (h : ∀ ε > 0, ∀ ε' > 0, ∀ δ > 0,
      μ.real {ω | δ < |D ε ω - D ε' ω|} ≤ C * ((ε + ε') / δ ^ 2) + C' * (ε + ε')) :
    IsCauchyInMeasure D μ := by
  rw [isCauchyInMeasure_iff]
  intro δ hδ η hη
  let B := max C 1 / δ ^ 2 + max C' 1
  have hB_pos : 0 < B := by
    have : 0 < max C 1 := zero_lt_one.trans_le (le_max_right C 1)
    have : 0 < max C' 1 := zero_lt_one.trans_le (le_max_right C' 1)
    positivity
  refine ⟨(η / B) / 4, by positivity, fun ε hε_pos hε_lt ε' hε'_pos hε'_lt ↦ ?_⟩
  calc μ.real {ω | δ < |D ε ω - D ε' ω|}
      ≤ C * ((ε + ε') / δ ^ 2) + C' * (ε + ε') := h ε hε_pos ε' hε'_pos δ hδ
    _ ≤ max C 1 * ((ε + ε') / δ ^ 2) + max C' 1 * (ε + ε') := by
      gcongr; exacts [le_max_left C 1, le_max_left C' 1]
    _ = B * (ε + ε') := by dsimp [B]; ring
    _ < B * ((η / B) / 2) := mul_lt_mul_of_pos_left (by linarith) hB_pos
    _ = η / 2 := by field_simp [hB_pos.ne']
    _ < η := by linarith

private lemma IsCauchyInMeasure.exists_dyadic_step_bound {D : ℝ → M → ℝ} {μ : Measure M}
    (hC : IsCauchyInMeasure D μ) (k : ℕ) :
    ∃ r > 0, ∀ ε, 0 < ε → ε < r → ∀ ε', 0 < ε' → ε' < r →
      μ.real {ω | (1 / 2 : ℝ) ^ k < |D ε ω - D ε' ω|} < (1 / 2 : ℝ) ^ k :=
  (isCauchyInMeasure_iff.mp hC) ((1 / 2 : ℝ) ^ k) (by positivity) ((1 / 2 : ℝ) ^ k) (by positivity)

private noncomputable def cauchyStepRadius {D : ℝ → M → ℝ} {μ : Measure M}
    (hC : IsCauchyInMeasure D μ) (k : ℕ) : ℝ :=
  Classical.choose (hC.exists_dyadic_step_bound k)

private lemma cauchyStepRadius_pos {D : ℝ → M → ℝ} {μ : Measure M}
    (hC : IsCauchyInMeasure D μ) (k : ℕ) : 0 < cauchyStepRadius hC k :=
  (Classical.choose_spec (hC.exists_dyadic_step_bound k)).1

private lemma cauchyStepRadius_spec {D : ℝ → M → ℝ} {μ : Measure M}
    (hC : IsCauchyInMeasure D μ) (k : ℕ) {ε ε' : ℝ} (hε : 0 < ε)
    (hε_lt : ε < cauchyStepRadius hC k) (hε' : 0 < ε') (hε'_lt : ε' < cauchyStepRadius hC k) :
    μ.real {ω | (1 / 2 : ℝ) ^ k < |D ε ω - D ε' ω|} < (1 / 2 : ℝ) ^ k :=
  (Classical.choose_spec (hC.exists_dyadic_step_bound k)).2 ε hε hε_lt ε' hε' hε'_lt

/-- Strictly decreasing dyadic scale sequence `ε_k > 0` tending to `0` extracted from
`hC : IsCauchyInMeasure D μ`. -/
noncomputable def IsCauchyInMeasure.cauchyScaleSeq {D : ℝ → M → ℝ} {μ : Measure M}
    (hC : IsCauchyInMeasure D μ) : ℕ → ℝ
  | 0 => min (cauchyStepRadius hC 0 / 2) 1
  | k + 1 => min (cauchyStepRadius hC (k + 1) / 2) (hC.cauchyScaleSeq k / 2)

/-- Every term of `IsCauchyInMeasure.cauchyScaleSeq` is strictly positive. -/
@[simp]
theorem IsCauchyInMeasure.cauchyScaleSeq_pos {D : ℝ → M → ℝ} {μ : Measure M}
    (hC : IsCauchyInMeasure D μ) (k : ℕ) : 0 < hC.cauchyScaleSeq k := by
  induction k with
  | zero => simp [IsCauchyInMeasure.cauchyScaleSeq, div_pos (cauchyStepRadius_pos hC 0) zero_lt_two]
  | succ k ih =>
    simp [IsCauchyInMeasure.cauchyScaleSeq, div_pos (cauchyStepRadius_pos hC (k + 1)) zero_lt_two,
      div_pos ih zero_lt_two]

private lemma cauchyScaleSeq_lt_radius {D : ℝ → M → ℝ} {μ : Measure M}
    (hC : IsCauchyInMeasure D μ) (k : ℕ) : hC.cauchyScaleSeq k < cauchyStepRadius hC k := by
  cases k <;> exact (min_le_left _ _).trans_lt (half_lt_self (cauchyStepRadius_pos hC _))

private lemma cauchyScaleSeq_succ_le_half {D : ℝ → M → ℝ} {μ : Measure M}
    (hC : IsCauchyInMeasure D μ) (k : ℕ) : hC.cauchyScaleSeq (k + 1) ≤ hC.cauchyScaleSeq k / 2 :=
  min_le_right _ _

/-- `IsCauchyInMeasure.cauchyScaleSeq` is strictly decreasing at each step. -/
@[simp]
theorem IsCauchyInMeasure.cauchyScaleSeq_succ_lt {D : ℝ → M → ℝ} {μ : Measure M}
    (hC : IsCauchyInMeasure D μ) (k : ℕ) : hC.cauchyScaleSeq (k + 1) < hC.cauchyScaleSeq k :=
  (cauchyScaleSeq_succ_le_half hC k).trans_lt (half_lt_self (hC.cauchyScaleSeq_pos k))

private lemma cauchyScaleSeq_le_half_pow {D : ℝ → M → ℝ} {μ : Measure M}
    (hC : IsCauchyInMeasure D μ) (k : ℕ) : hC.cauchyScaleSeq k ≤ (1 / 2 : ℝ) ^ k := by
  induction k with
  | zero => simp only [IsCauchyInMeasure.cauchyScaleSeq, pow_zero]; exact min_le_right _ _
  | succ k ih =>
    calc hC.cauchyScaleSeq (k + 1) ≤ hC.cauchyScaleSeq k / 2 := cauchyScaleSeq_succ_le_half hC k
      _ ≤ (1 / 2 : ℝ) ^ k / 2 := by linarith
      _ = (1 / 2 : ℝ) ^ (k + 1) := by ring

/-- As `k → ∞`, `IsCauchyInMeasure.cauchyScaleSeq` converges to `0`. -/
theorem IsCauchyInMeasure.tendsto_cauchyScaleSeq_atTop {D : ℝ → M → ℝ} {μ : Measure M}
    (hC : IsCauchyInMeasure D μ) : Tendsto hC.cauchyScaleSeq atTop (𝓝 0) :=
  squeeze_zero (fun k ↦ (hC.cauchyScaleSeq_pos k).le) (cauchyScaleSeq_le_half_pow hC)
    (tendsto_pow_atTop_nhds_zero_of_lt_one (by positivity) (by norm_num))

private lemma cauchyScaleSeq_step_measureReal_lt {D : ℝ → M → ℝ} {μ : Measure M}
    (hC : IsCauchyInMeasure D μ) (k : ℕ) :
    μ.real {ω | (1 / 2 : ℝ) ^ k <
      |D (hC.cauchyScaleSeq (k + 1)) ω - D (hC.cauchyScaleSeq k) ω|} < (1 / 2 : ℝ) ^ k :=
  cauchyStepRadius_spec hC k (hC.cauchyScaleSeq_pos (k + 1))
    ((hC.cauchyScaleSeq_succ_lt k).trans (cauchyScaleSeq_lt_radius hC k))
    (hC.cauchyScaleSeq_pos k) (cauchyScaleSeq_lt_radius hC k)

private lemma tendsto_of_eventually_dist_succ_le_half_pow {u : ℕ → ℝ}
    (h : ∃ K : ℕ, ∀ k ≥ K, |u (k + 1) - u k| ≤ (1 / 2 : ℝ) ^ k) :
    Tendsto u atTop (𝓝 (limUnder atTop u)) := by
  obtain ⟨K, hK⟩ := h
  have hcauchy_shift : CauchySeq (fun n ↦ u (n + K)) := by
    refine cauchySeq_of_le_geometric (1 / 2) ((1 / 2) ^ K) (by norm_num) fun n ↦ ?_
    rw [Real.dist_eq, abs_sub_comm, add_right_comm, ← pow_add, add_comm K n]
    exact hK (n + K) (Nat.le_add_left K n)
  obtain ⟨L, hL⟩ := cauchySeq_tendsto_of_complete hcauchy_shift
  have hu : Tendsto u atTop (𝓝 L) := (tendsto_add_atTop_iff_nat K).mp hL
  rwa [hu.limUnder_eq]

variable {μ : Measure M} [IsFiniteMeasure μ]

private lemma ae_eventually_dist_succ_le_half_pow {f : ℕ → M → ℝ}
    (hstep : ∀ k : ℕ, μ.real {ω | (1 / 2 : ℝ) ^ k < |f (k + 1) ω - f k ω|} < (1 / 2 : ℝ) ^ k) :
    ∀ᵐ ω ∂μ, ∃ K : ℕ, ∀ k ≥ K, |f (k + 1) ω - f k ω| ≤ (1 / 2 : ℝ) ^ k := by
  let S : ℕ → Set M := fun k ↦ {ω | (1 / 2 : ℝ) ^ k < |f (k + 1) ω - f k ω|}
  have hμS : ∀ k, μ (S k) ≤ (2⁻¹ : ℝ≥0∞) ^ k := fun k ↦ by
    rw [← ofReal_measureReal]
    calc ENNReal.ofReal (μ.real (S k)) ≤
          ENNReal.ofReal ((1 / 2 : ℝ) ^ k) := ENNReal.ofReal_le_ofReal (hstep k).le
      _ = (2⁻¹ : ℝ≥0∞) ^ k := by
        rw [ENNReal.ofReal_pow (by positivity), one_div, ENNReal.ofReal_inv_of_pos zero_lt_two,
          ENNReal.ofReal_ofNat]
  have hlimsup : μ (atTop.limsup S) = 0 := by
    refine measure_limsup_atTop_eq_zero (ne_top_of_le_ne_top ?_ (tsum_le_tsum hμS))
    simpa only [ENNReal.tsum_geometric, ENNReal.one_sub_inv_two, inv_inv] using ENNReal.ofNat_ne_top
  rw [ae_iff]
  refine measure_mono_null (fun ω hω ↦ ?_) hlimsup
  rw [limsup_eq_iInf_iSup_of_nat]
  simp only [S, iSup_eq_iUnion, iInf_eq_iInter, mem_iInter, mem_iUnion, mem_ofPred_eq]
  simp only [mem_ofPred_eq, not_exists, not_forall, not_le] at hω
  exact fun K ↦ hω K

private lemma ae_tendsto_cauchyScaleSeq {D : ℝ → M → ℝ} (hC : IsCauchyInMeasure D μ) :
    ∀ᵐ ω ∂μ, Tendsto (fun k ↦ D (hC.cauchyScaleSeq k) ω) atTop
      (𝓝 (limUnder atTop (fun k ↦ D (hC.cauchyScaleSeq k) ω))) := by
  filter_upwards [ae_eventually_dist_succ_le_half_pow (μ := μ)
    (f := fun k ω ↦ D (hC.cauchyScaleSeq k) ω) (cauchyScaleSeq_step_measureReal_lt hC)] with _ hω
  exact tendsto_of_eventually_dist_succ_le_half_pow hω

private lemma aemeasurable_limUnder_cauchyScaleSeq {D : ℝ → M → ℝ}
    (hC : IsCauchyInMeasure D μ) (hD : ∀ ε > 0, Measurable (D ε)) :
    AEMeasurable (fun ω ↦ limUnder atTop (fun k ↦ D (hC.cauchyScaleSeq k) ω)) μ :=
  aemeasurable_of_tendsto_metrizable_ae atTop
    (fun k ↦ (hD (hC.cauchyScaleSeq k) (hC.cauchyScaleSeq_pos k)).aemeasurable)
    (ae_tendsto_cauchyScaleSeq hC)

/-- Canonical measurable limit function `M → ℝ` extracted from `(D ε)_{ε > 0}` satisfying
`IsCauchyInMeasure D μ` on a finite measure space `(M, μ)`. -/
noncomputable def IsCauchyInMeasure.limitFun {D : ℝ → M → ℝ}
    (hC : IsCauchyInMeasure D μ) (hD : ∀ ε > 0, Measurable (D ε)) : M → ℝ :=
  (aemeasurable_limUnder_cauchyScaleSeq hC hD).mk
    (fun ω ↦ limUnder atTop (fun k ↦ D (hC.cauchyScaleSeq k) ω))

/-- The canonical limit `IsCauchyInMeasure.limitFun` is measurable. -/
@[simp, fun_prop]
theorem IsCauchyInMeasure.measurable_limitFun {D : ℝ → M → ℝ}
    (hC : IsCauchyInMeasure D μ) (hD : ∀ ε > 0, Measurable (D ε)) :
    Measurable (hC.limitFun hD) :=
  (aemeasurable_limUnder_cauchyScaleSeq hC hD).measurable_mk

private lemma ae_eq_limitFun {D : ℝ → M → ℝ}
    (hC : IsCauchyInMeasure D μ) (hD : ∀ ε > 0, Measurable (D ε)) :
    (fun ω ↦ limUnder atTop (fun k ↦ D (hC.cauchyScaleSeq k) ω)) =ᵐ[μ] hC.limitFun hD :=
  (aemeasurable_limUnder_cauchyScaleSeq hC hD).ae_eq_mk

/-- Along `IsCauchyInMeasure.cauchyScaleSeq`, `D (hC.cauchyScaleSeq k)` converges `μ`-almost
everywhere to `hC.limitFun hD`. -/
theorem IsCauchyInMeasure.ae_tendsto_cauchyScaleSeq_limitFun {D : ℝ → M → ℝ}
    (hC : IsCauchyInMeasure D μ) (hD : ∀ ε > 0, Measurable (D ε)) :
    ∀ᵐ ω ∂μ, Tendsto (fun k ↦ D (hC.cauchyScaleSeq k) ω) atTop (𝓝 (hC.limitFun hD ω)) := by
  filter_upwards [ae_tendsto_cauchyScaleSeq hC, ae_eq_limitFun hC hD] with _ hω heq
  rwa [← heq]

/-- Along `IsCauchyInMeasure.cauchyScaleSeq`, `D (hC.cauchyScaleSeq k)` converges in `μ`-measure
to `hC.limitFun hD`. -/
theorem IsCauchyInMeasure.tendstoInMeasure_cauchyScaleSeq_limitFun {D : ℝ → M → ℝ}
    (hC : IsCauchyInMeasure D μ) (hD : ∀ ε > 0, Measurable (D ε)) :
    TendstoInMeasure μ (fun k ↦ D (hC.cauchyScaleSeq k)) atTop (hC.limitFun hD) :=
  tendstoInMeasure_of_tendsto_ae
    (fun k ↦ (hD (hC.cauchyScaleSeq k) (hC.cauchyScaleSeq_pos k)).aestronglyMeasurable)
    (hC.ae_tendsto_cauchyScaleSeq_limitFun hD)

private lemma tendsto_measureReal_ge_of_seq {D : ℝ → M → ℝ} {g : M → ℝ}
    (hC : IsCauchyInMeasure D μ) {εSeq : ℕ → ℝ} (hε_pos : ∀ k, 0 < εSeq k)
    (hε_zero : Tendsto εSeq atTop (𝓝 0))
    (hseq : TendstoInMeasure μ (fun k ↦ D (εSeq k)) atTop g) {δ : ℝ} (hδ : 0 < δ) :
    Tendsto (fun ε : ℝ ↦ μ.real {ω | δ ≤ |D ε ω - g ω|}) (𝓝[>] 0) (𝓝 0) := by
  rw [Metric.tendsto_nhdsWithin_nhds]
  intro η hη
  obtain ⟨ε₀, hε₀_pos, hε₀⟩ :=
    (isCauchyInMeasure_iff.mp hC) (δ / 2) (half_pos hδ) (η / 2) (half_pos hη)
  have hseq_real := (tendstoInMeasure_iff_measureReal_norm.mp hseq) (δ / 2) (half_pos hδ)
  obtain ⟨k, hk₁, hk₂⟩ := ((hε_zero.eventually (gt_mem_nhds hε₀_pos)).and
    (hseq_real.eventually (gt_mem_nhds (half_pos hη)))).exists
  refine ⟨ε₀, hε₀_pos, fun ε hε_mem hε_dist ↦ ?_⟩
  rw [mem_Ioi] at hε_mem
  rw [Real.dist_eq, sub_zero, abs_of_pos hε_mem] at hε_dist
  rw [Real.dist_eq, sub_zero, abs_of_nonneg measureReal_nonneg]
  have h_sub : {ω : M | δ ≤ |D ε ω - g ω|} ⊆
      {ω : M | δ / 2 < |D ε ω - D (εSeq k) ω|} ∪ {ω : M | δ / 2 ≤ ‖D (εSeq k) ω - g ω‖} := by
    intro ω hω
    simp only [mem_ofPred_eq, mem_union, Real.norm_eq_abs] at hω ⊢
    by_contra! h_not
    linarith [h_not.1, h_not.2, abs_sub_le (D ε ω) (D (εSeq k) ω) (g ω)]
  calc μ.real {ω | δ ≤ |D ε ω - g ω|}
      ≤ μ.real ({ω | δ / 2 < |D ε ω - D (εSeq k) ω|} ∪
          {ω | δ / 2 ≤ ‖D (εSeq k) ω - g ω‖}) := measureReal_mono h_sub
    _ ≤ μ.real {ω | δ / 2 < |D ε ω - D (εSeq k) ω|} +
          μ.real {ω | δ / 2 ≤ ‖D (εSeq k) ω - g ω‖} := measureReal_union_le _ _
    _ < η / 2 + η / 2 := add_lt_add (hε₀ ε hε_mem hε_dist (εSeq k) (hε_pos k) hk₁) hk₂
    _ = η := add_halves η

/-- On a finite measure space, `μ.real {ω | δ ≤ |D ε ω - hC.limitFun hD ω|} → 0` as `ε → 0⁺`
for every `δ > 0`. -/
theorem IsCauchyInMeasure.tendsto_measureReal_ge_limitFun {D : ℝ → M → ℝ}
    (hC : IsCauchyInMeasure D μ) (hD : ∀ ε > 0, Measurable (D ε)) {δ : ℝ} (hδ : 0 < δ) :
    Tendsto (fun ε : ℝ ↦ μ.real {ω | δ ≤ |D ε ω - hC.limitFun hD ω|}) (𝓝[>] 0) (𝓝 0) :=
  tendsto_measureReal_ge_of_seq hC hC.cauchyScaleSeq_pos hC.tendsto_cauchyScaleSeq_atTop
    (hC.tendstoInMeasure_cauchyScaleSeq_limitFun hD) hδ

/-- On a finite measure space, `μ.real {ω | δ < |D ε ω - hC.limitFun hD ω|} → 0` as `ε → 0⁺`
for every `δ > 0`. -/
theorem IsCauchyInMeasure.tendsto_measureReal_gt_limitFun {D : ℝ → M → ℝ}
    (hC : IsCauchyInMeasure D μ) (hD : ∀ ε > 0, Measurable (D ε)) {δ : ℝ} (hδ : 0 < δ) :
    Tendsto (fun ε : ℝ ↦ μ.real {ω | δ < |D ε ω - hC.limitFun hD ω|}) (𝓝[>] 0) (𝓝 0) := by
  refine squeeze_zero (fun _ ↦ measureReal_nonneg) (fun _ ↦ measureReal_mono fun _ hω ↦ ?_)
    (hC.tendsto_measureReal_ge_limitFun hD hδ)
  simp only [mem_ofPred_eq] at hω ⊢; exact hω.le

/-- On a finite measure space, `(D ε)_{ε > 0}` converges to `hC.limitFun hD` in
`MeasureTheory.TendstoInMeasure` along `𝓝[>] 0`. -/
theorem IsCauchyInMeasure.tendstoInMeasure_limitFun {D : ℝ → M → ℝ}
    (hC : IsCauchyInMeasure D μ) (hD : ∀ ε > 0, Measurable (D ε)) :
    TendstoInMeasure μ D (𝓝[>] 0) (hC.limitFun hD) := by
  rw [tendstoInMeasure_iff_measureReal_norm]
  intro δ hδ
  simpa [Real.norm_eq_abs] using hC.tendsto_measureReal_ge_limitFun hD hδ

/-- Completeness of continuous-scale Cauchy families in measure on a finite measure space: every
family `(D ε)_{ε > 0}` of measurable functions satisfying `IsCauchyInMeasure D μ` admits a
measurable limit `D_inf : M → ℝ` in `MeasureTheory.TendstoInMeasure` along `𝓝[>] 0`. -/
theorem IsCauchyInMeasure.exists_measurable_tendstoInMeasure {D : ℝ → M → ℝ}
    (hC : IsCauchyInMeasure D μ) (hD : ∀ ε > 0, Measurable (D ε)) :
    ∃ D_inf : M → ℝ, Measurable D_inf ∧ TendstoInMeasure μ D (𝓝[>] 0) D_inf :=
  ⟨hC.limitFun hD, hC.measurable_limitFun hD, hC.tendstoInMeasure_limitFun hD⟩

end CauchyInMeasure

section RestrictedChebyshevAndPerturbation

variable {Ω : Type*} [MeasurableSpace Ω] {ν : Measure Ω}

omit [MeasurableSpace Ω] in
private lemma setOf_mem_and_le_abs_sub_eq (G : Set Ω) (f g : Ω → ℝ) {δ : ℝ} (hδ : 0 < δ) :
    {ω : Ω | ω ∈ G ∧ δ ≤ |f ω - g ω|} = {x : Ω | δ ^ 2 ≤ (f x - g x) ^ 2} ∩ G := by
  ext ω; simp [and_comm, sq_le_sq, abs_of_pos hδ]

/-- Restricted `L²` Chebyshev inequality (weak tail) on a measurable set `G ⊆ Ω` at `δ > 0`. -/
theorem measureReal_sub_ge_le_div_sq_setIntegral {G : Set Ω} (hG : MeasurableSet G)
    {f g : Ω → ℝ} (hfg : IntegrableOn (fun ω ↦ (f ω - g ω) ^ 2) G ν) {δ : ℝ} (hδ : 0 < δ) :
    ν.real {ω : Ω | ω ∈ G ∧ δ ≤ |f ω - g ω|} ≤ (∫ ω in G, (f ω - g ω) ^ 2 ∂ν) / δ ^ 2 := by
  rw [le_div_iff₀ (sq_pos_of_pos hδ), mul_comm, setOf_mem_and_le_abs_sub_eq G f g hδ]
  have hmarkov := mul_meas_ge_le_integral_of_nonneg (μ := ν.restrict G)
    (f := fun ω ↦ (f ω - g ω) ^ 2) (Eventually.of_forall fun _ ↦ sq_nonneg _) hfg (δ ^ 2)
  rwa [measureReal_restrict_apply' hG] at hmarkov

/-- Restricted `L²` Chebyshev inequality (strict tail) on a measurable set `G ⊆ Ω` at `δ > 0`. -/
theorem measureReal_sub_gt_le_div_sq_setIntegral {G : Set Ω} (hG : MeasurableSet G)
    {f g : Ω → ℝ} (hfg : IntegrableOn (fun ω ↦ (f ω - g ω) ^ 2) G ν) {δ : ℝ} (hδ : 0 < δ) :
    ν.real {ω : Ω | ω ∈ G ∧ δ < |f ω - g ω|} ≤ (∫ ω in G, (f ω - g ω) ^ 2 ∂ν) / δ ^ 2 := by
  have h_sub : {ω : Ω | ω ∈ G ∧ δ < |f ω - g ω|} ⊆ {ω : Ω | ω ∈ G ∧ δ ≤ |f ω - g ω|} :=
    fun _ hω ↦ ⟨hω.1, hω.2.le⟩
  have hlt := hfg.measure_ge_lt_top (sq_pos_of_pos hδ)
  rw [Measure.restrict_apply' hG, ← setOf_mem_and_le_abs_sub_eq G f g hδ] at hlt
  exact (measureReal_mono h_sub hlt.ne).trans (measureReal_sub_ge_le_div_sq_setIntegral hG hfg hδ)

/-- Restricted `L²` Chebyshev inequality for `f, g ∈ L²(Ω, ν)` on a measurable set `G ⊆ Ω` at
`δ > 0`. -/
theorem measureReal_sub_ge_le_div_sq_setIntegral_of_memLp {G : Set Ω} (hG : MeasurableSet G)
    {f g : Ω → ℝ} (hf : MemLp f 2 ν) (hg : MemLp g 2 ν) {δ : ℝ} (hδ : 0 < δ) :
    ν.real {ω : Ω | ω ∈ G ∧ δ ≤ |f ω - g ω|} ≤ (∫ ω in G, (f ω - g ω) ^ 2 ∂ν) / δ ^ 2 :=
  measureReal_sub_ge_le_div_sq_setIntegral hG ((hf.sub hg).integrable_sq.integrableOn) hδ

/-- Three-step triangle-inequality tail bound on any subset `G ⊆ Ω` with `ν G ≠ ∞`. -/
theorem measureReal_three_step_gt_le (G : Set Ω) (f g h k : Ω → ℝ) (δ : ℝ)
    (hfin : ν G ≠ ∞ := by finiteness) :
    ν.real {ω : Ω | ω ∈ G ∧ δ < |f ω - k ω|} ≤
      ν.real {ω : Ω | ω ∈ G ∧ δ / 3 < |f ω - g ω|} +
      ν.real {ω : Ω | ω ∈ G ∧ δ / 3 < |g ω - h ω|} +
      ν.real {ω : Ω | ω ∈ G ∧ δ / 3 < |h ω - k ω|} := by
  let A₁ := {ω : Ω | ω ∈ G ∧ δ / 3 < |f ω - g ω|}
  let A₂ := {ω : Ω | ω ∈ G ∧ δ / 3 < |g ω - h ω|}
  let A₃ := {ω : Ω | ω ∈ G ∧ δ / 3 < |h ω - k ω|}
  have h_sub : {ω : Ω | ω ∈ G ∧ δ < |f ω - k ω|} ⊆ A₁ ∪ A₂ ∪ A₃ := by
    intro ω hω
    simp only [A₁, A₂, A₃, mem_ofPred_eq, mem_union] at hω ⊢
    rcases hω with ⟨hωG, hωδ⟩
    by_contra! h_not
    linarith [h_not.1.1 hωG, h_not.1.2 hωG, h_not.2 hωG,
      abs_sub_le (f ω) (g ω) (k ω), abs_sub_le (g ω) (h ω) (k ω)]
  have h_union_sub : A₁ ∪ A₂ ∪ A₃ ⊆ G := by
    intro ω hω; rcases hω with (hω | hω) | hω <;> exact hω.1
  calc ν.real {ω : Ω | ω ∈ G ∧ δ < |f ω - k ω|}
      ≤ ν.real (A₁ ∪ A₂ ∪ A₃) := measureReal_mono h_sub (measure_ne_top_of_subset h_union_sub hfin)
    _ ≤ ν.real (A₁ ∪ A₂) + ν.real A₃ := measureReal_union_le _ _
    _ ≤ ν.real A₁ + ν.real A₂ + ν.real A₃ := by linarith [measureReal_union_le (μ := ν) A₁ A₂]

variable [IsFiniteMeasure ν]

private lemma measureReal_le_le_measureReal_le_add_ne (S Δ : Ω → ℝ) (z : ℝ) :
    ν.real {ω | S ω ≤ z} ≤ ν.real {ω | Δ ω ≤ z} + ν.real {ω | S ω ≠ Δ ω} := by
  refine (measureReal_mono fun ω hω ↦ ?_).trans (measureReal_union_le _ _)
  by_cases h_eq : S ω = Δ ω
  · exact Or.inl (by rw [mem_ofPred_eq] at hω ⊢; rwa [← h_eq])
  · exact Or.inr h_eq

private lemma measureReal_le_le_measureReal_compl_inter_add (Δ : Ω → ℝ) (E : Set Ω) (z : ℝ) :
    ν.real {ω | Δ ω ≤ z} ≤ ν.real {ω : Ω | ω ∈ Eᶜ ∧ Δ ω ≤ z} + ν.real E := by
  refine (measureReal_mono fun ω hω ↦ ?_).trans (measureReal_union_le _ _)
  by_cases hE : ω ∈ E
  · exact Or.inr hE
  · exact Or.inl ⟨hE, hω⟩

private lemma measureReal_inter_le_le_add_ge (G : Set Ω) (Δ B : Ω → ℝ) (z δ : ℝ) :
    ν.real {ω : Ω | ω ∈ G ∧ Δ ω ≤ z} ≤
      ν.real {ω : Ω | ω ∈ G ∧ B ω ≤ z + δ} + ν.real {ω : Ω | ω ∈ G ∧ δ ≤ |Δ ω - B ω|} := by
  refine (measureReal_mono fun ω hω ↦ ?_).trans (measureReal_union_le _ _)
  rw [mem_ofPred_eq] at hω
  rcases le_or_gt δ |Δ ω - B ω| with h_diff | h_diff
  · exact Or.inr ⟨hω.1, h_diff⟩
  · exact Or.inl ⟨hω.1, by linarith [hω.2, (abs_lt.mp h_diff).1]⟩

/-- Upper sublevel perturbation bound on a finite measure space outside an exceptional set `E` and
disagreement event `{S ≠ Δ}` at slack `δ > 0`. -/
theorem measureReal_sublevel_upper_perturbation {S Δ B : Ω → ℝ} {E : Set Ω}
    (hEc : MeasurableSet Eᶜ) (hInt : IntegrableOn (fun ω ↦ (Δ ω - B ω) ^ 2) Eᶜ ν)
    (z : ℝ) {δ : ℝ} (hδ : 0 < δ) :
    ν.real {ω | S ω ≤ z} ≤
      ν.real {ω | B ω ≤ z + δ} + (∫ ω in Eᶜ, (Δ ω - B ω) ^ 2 ∂ν) / δ ^ 2 +
      ν.real E + ν.real {ω | S ω ≠ Δ ω} := by
  have h1 := measureReal_le_le_measureReal_le_add_ne (ν := ν) S Δ z
  have h2 := measureReal_le_le_measureReal_compl_inter_add (ν := ν) Δ E z
  have h3 := measureReal_inter_le_le_add_ge (ν := ν) Eᶜ Δ B z δ
  have h4 : ν.real {ω : Ω | ω ∈ Eᶜ ∧ B ω ≤ z + δ} ≤ ν.real {ω | B ω ≤ z + δ} :=
    measureReal_mono fun _ hω ↦ hω.2
  have h5 := measureReal_sub_ge_le_div_sq_setIntegral hEc hInt hδ
  linarith

/-- Lower sublevel perturbation bound on a finite measure space outside an exceptional set `E` and
disagreement event `{S ≠ Δ}` at slack `δ > 0`. -/
theorem measureReal_sublevel_lower_perturbation {S Δ B : Ω → ℝ} {E : Set Ω}
    (hEc : MeasurableSet Eᶜ) (hInt : IntegrableOn (fun ω ↦ (Δ ω - B ω) ^ 2) Eᶜ ν)
    (z : ℝ) {δ : ℝ} (hδ : 0 < δ) :
    ν.real {ω | B ω ≤ z - δ} ≤
      ν.real {ω | S ω ≤ z} + (∫ ω in Eᶜ, (Δ ω - B ω) ^ 2 ∂ν) / δ ^ 2 +
      ν.real E + ν.real {ω | S ω ≠ Δ ω} := by
  have h1 := measureReal_le_le_measureReal_compl_inter_add (ν := ν) B E (z - δ)
  have h2 : ν.real {ω : Ω | ω ∈ Eᶜ ∧ B ω ≤ z - δ} ≤
      ν.real {ω : Ω | ω ∈ Eᶜ ∧ Δ ω ≤ z} + ν.real {ω : Ω | ω ∈ Eᶜ ∧ δ ≤ |Δ ω - B ω|} := by
    simpa [sub_add_cancel, abs_sub_comm] using
      measureReal_inter_le_le_add_ge (ν := ν) Eᶜ B Δ (z - δ) δ
  have h3 : ν.real {ω : Ω | ω ∈ Eᶜ ∧ Δ ω ≤ z} ≤ ν.real {ω | Δ ω ≤ z} :=
    measureReal_mono fun _ hω ↦ hω.2
  have h4 : ν.real {ω | Δ ω ≤ z} ≤ ν.real {ω | S ω ≤ z} + ν.real {ω | S ω ≠ Δ ω} := by
    simpa [ne_comm] using measureReal_le_le_measureReal_le_add_ne (ν := ν) Δ S z
  have h5 := measureReal_sub_ge_le_div_sq_setIntegral hEc hInt hδ
  linarith

end RestrictedChebyshevAndPerturbation

section TwoScaleSublevelLimit

variable {M : Type*} [MeasurableSpace M] {μ : Measure M} [IsFiniteMeasure μ]

private lemma sublevelCdf_le_add_ge (f g : M → ℝ) (a δ : ℝ) :
    sublevelCdf μ f a ≤ sublevelCdf μ g (a + δ) + μ.real {ω | δ ≤ |f ω - g ω|} := by
  simpa using measureReal_inter_le_le_add_ge (ν := μ) univ f g a δ

/-- Upper pointwise sublevel comparison at slack `δ` on a finite measure space `(M, μ)`. -/
theorem sublevelCdf_add_le_add_two_add_ge (D_eps D : M → ℝ) (z δ : ℝ) :
    sublevelCdf μ D_eps (z + δ) ≤
      sublevelCdf μ D (z + 2 * δ) + μ.real {ω' | δ ≤ |D_eps ω' - D ω'|} := by
  simpa [add_assoc, ← two_mul] using sublevelCdf_le_add_ge (μ := μ) D_eps D (z + δ) δ

/-- Lower pointwise sublevel comparison at slack `δ` on a finite measure space `(M, μ)`. -/
theorem sublevelCdf_sub_two_le_sub_add_ge (D_eps D : M → ℝ) (z δ : ℝ) :
    sublevelCdf μ D (z - 2 * δ) ≤
      sublevelCdf μ D_eps (z - δ) + μ.real {ω' | δ ≤ |D_eps ω' - D ω'|} := by
  simpa only [show z - 2 * δ + δ = z - δ by ring, abs_sub_comm] using
    sublevelCdf_le_add_ge (μ := μ) D D_eps (z - 2 * δ) δ

private lemma tendsto_mul_div_sq_add_mul_nhdsGT_zero (C C' δ : ℝ) :
    Tendsto (fun ε : ℝ ↦ C * ε / δ ^ 2 + C' * ε) (𝓝[>] 0) (𝓝 0) :=
  ((by fun_prop : Continuous fun ε : ℝ ↦ C * ε / δ ^ 2 + C' * ε).tendsto' 0 0
    (by ring)).mono_left nhdsWithin_le_nhds

private lemma tendsto_two_mul_nhdsGT_zero : Tendsto (fun δ : ℝ ↦ 2 * δ) (𝓝[>] 0) (𝓝[>] 0) :=
  tendsto_nhdsWithin_iff.mpr
    ⟨((by fun_prop : Continuous fun δ : ℝ ↦ 2 * δ).tendsto' 0 0 (mul_zero 2)).mono_left
      nhdsWithin_le_nhds, eventually_nhdsWithin_of_forall fun _ ↦ mul_pos zero_lt_two⟩

/-- First upper limit step (`ε → 0⁺` at fixed `δ : ℝ`) on a finite measure space `(M, μ)`. -/
theorem le_sublevelCdf_add_two_mul {D_eps : ℝ → M → ℝ} {D : M → ℝ} {a C C' z δ : ℝ}
    (h_upper : ∀ ε > 0, a ≤ sublevelCdf μ (D_eps ε) (z + δ) + C * ε / δ ^ 2 + C' * ε)
    (h_conv : Tendsto (fun ε : ℝ ↦ μ.real {ω' | δ ≤ |D_eps ε ω' - D ω'|}) (𝓝[>] 0) (𝓝 0)) :
    a ≤ sublevelCdf μ D (z + 2 * δ) := by
  have h_tendsto : Tendsto (fun ε ↦ sublevelCdf μ D (z + 2 * δ) +
      μ.real {ω' | δ ≤ |D_eps ε ω' - D ω'|} + (C * ε / δ ^ 2 + C' * ε))
      (𝓝[>] 0) (𝓝 (sublevelCdf μ D (z + 2 * δ))) := by
    simpa using (tendsto_const_nhds.add h_conv).add
      (tendsto_mul_div_sq_add_mul_nhdsGT_zero C C' δ)
  refine ge_of_tendsto h_tendsto (eventually_nhdsWithin_of_forall fun ε hε ↦ ?_)
  linarith [h_upper ε hε, sublevelCdf_add_le_add_two_add_ge (μ := μ) (D_eps ε) D z δ]

/-- First lower limit step (`ε → 0⁺` at fixed `δ : ℝ`) on a finite measure space `(M, μ)`. -/
theorem sublevelCdf_sub_two_mul_le {D_eps : ℝ → M → ℝ} {D : M → ℝ} {a C C' z δ : ℝ}
    (h_lower : ∀ ε > 0, sublevelCdf μ (D_eps ε) (z - δ) - C * ε / δ ^ 2 - C' * ε ≤ a)
    (h_conv : Tendsto (fun ε : ℝ ↦ μ.real {ω' | δ ≤ |D_eps ε ω' - D ω'|}) (𝓝[>] 0) (𝓝 0)) :
    sublevelCdf μ D (z - 2 * δ) ≤ a := by
  have h_tendsto : Tendsto (fun ε ↦ sublevelCdf μ D (z - 2 * δ) -
      μ.real {ω' | δ ≤ |D_eps ε ω' - D ω'|} - (C * ε / δ ^ 2 + C' * ε))
      (𝓝[>] 0) (𝓝 (sublevelCdf μ D (z - 2 * δ))) := by
    simpa using (tendsto_const_nhds.sub h_conv).sub
      (tendsto_mul_div_sq_add_mul_nhdsGT_zero C C' δ)
  refine le_of_tendsto h_tendsto (eventually_nhdsWithin_of_forall fun ε hε ↦ ?_)
  linarith [h_lower ε hε, sublevelCdf_sub_two_le_sub_add_ge (μ := μ) (D_eps ε) D z δ]

/-- Second upper limit step (`δ → 0⁺`) on a finite measure space `(M, μ)` for measurable `D`. -/
theorem le_sublevelCdf_of_forall_le {D_eps : ℝ → M → ℝ} {D : M → ℝ} (hD : Measurable D)
    {a C C' z : ℝ}
    (h_upper : ∀ ε > 0, ∀ δ > 0,
      a ≤ sublevelCdf μ (D_eps ε) (z + δ) + C * ε / δ ^ 2 + C' * ε)
    (h_conv : ∀ δ > 0,
      Tendsto (fun ε : ℝ ↦ μ.real {ω' | δ ≤ |D_eps ε ω' - D ω'|}) (𝓝[>] 0) (𝓝 0)) :
    a ≤ sublevelCdf μ D z := by
  have h_right : Tendsto (fun δ : ℝ ↦ sublevelCdf μ D (z + 2 * δ))
      (𝓝[>] 0) (𝓝 (sublevelCdf μ D z)) :=
    (tendsto_sublevelCdf_add_nhdsGT_zero (μ := μ) hD z).comp tendsto_two_mul_nhdsGT_zero
  exact ge_of_tendsto h_right (eventually_nhdsWithin_of_forall fun δ hδ ↦
    le_sublevelCdf_add_two_mul (fun ε hε ↦ h_upper ε hε δ hδ) (h_conv δ hδ))

/-- Second lower limit step (`δ → 0⁺`) on a finite measure space `(M, μ)`. -/
theorem measureReal_lt_le_of_forall_le {D_eps : ℝ → M → ℝ} {D : M → ℝ} {a C C' z : ℝ}
    (h_lower : ∀ ε > 0, ∀ δ > 0,
      sublevelCdf μ (D_eps ε) (z - δ) - C * ε / δ ^ 2 - C' * ε ≤ a)
    (h_conv : ∀ δ > 0,
      Tendsto (fun ε : ℝ ↦ μ.real {ω' | δ ≤ |D_eps ε ω' - D ω'|}) (𝓝[>] 0) (𝓝 0)) :
    μ.real {ω' | D ω' < z} ≤ a := by
  have h_left : Tendsto (fun δ : ℝ ↦ sublevelCdf μ D (z - 2 * δ))
      (𝓝[>] 0) (𝓝 (μ.real {ω' | D ω' < z})) :=
    (tendsto_sublevelCdf_sub_nhdsGT_zero (μ := μ) D z).comp tendsto_two_mul_nhdsGT_zero
  exact le_of_tendsto h_left (eventually_nhdsWithin_of_forall fun δ hδ ↦
    sublevelCdf_sub_two_mul_le (fun ε hε ↦ h_lower ε hε δ hδ) (h_conv δ hδ))

variable {Ω : Type*} [MeasurableSpace Ω] {ν : Measure Ω} [IsFiniteMeasure ν]

/-- On a finite measure space `(Ω, ν)`, `liminf` is at most `limsup` along `Filter.atTop` for any
sequence of real event measures `N ↦ ν.real (A N)`. -/
theorem liminf_measureReal_le_limsup_measureReal (A : ℕ → Set Ω) :
    liminf (fun N : ℕ ↦ ν.real (A N)) atTop ≤ limsup (fun N : ℕ ↦ ν.real (A N)) atTop :=
  liminf_le_limsup (isBoundedUnder_of ⟨ν.real univ, fun _ ↦ measureReal_mono (subset_univ _)⟩)
    (isBoundedUnder_of ⟨0, fun _ ↦ measureReal_nonneg⟩)

/-- Two-scale sublevel limit theorem at a continuity point: on finite measure spaces `(Ω, ν)` and
`(M, μ)`, if `D : M → ℝ` is measurable, `D_eps ε → D` in `μ`-measure as `ε → 0⁺`, the upper and
lower two-scale sublevel bounds hold at `z` for all `ε, δ > 0`, and `sublevelCdf μ D` is
continuous at `z`, then `sublevelCdf ν (X N) z → sublevelCdf μ D z` as `N → ∞`. -/
theorem tendsto_sublevelCdf_of_continuousAt {X : ℕ → Ω → ℝ} {D_eps : ℝ → M → ℝ} {D : M → ℝ}
    (hD : Measurable D) {C C' z : ℝ}
    (h_upper : ∀ ε > 0, ∀ δ > 0, limsup (fun N : ℕ ↦ sublevelCdf ν (X N) z) atTop ≤
      sublevelCdf μ (D_eps ε) (z + δ) + C * ε / δ ^ 2 + C' * ε)
    (h_lower : ∀ ε > 0, ∀ δ > 0,
      sublevelCdf μ (D_eps ε) (z - δ) - C * ε / δ ^ 2 - C' * ε ≤
        liminf (fun N : ℕ ↦ sublevelCdf ν (X N) z) atTop)
    (h_conv : ∀ δ > 0,
      Tendsto (fun ε : ℝ ↦ μ.real {ω' | δ ≤ |D_eps ε ω' - D ω'|}) (𝓝[>] 0) (𝓝 0))
    (h_cont : ContinuousAt (sublevelCdf μ D) z) :
    Tendsto (fun N : ℕ ↦ sublevelCdf ν (X N) z) atTop (𝓝 (sublevelCdf μ D z)) := by
  have h_sup := le_sublevelCdf_of_forall_le hD h_upper h_conv
  have h_inf := measureReal_lt_le_of_forall_le h_lower h_conv
  rw [(continuousAt_sublevelCdf_iff_measureReal_lt_eq hD z).mp h_cont] at h_inf
  have h_inf_le_sup := liminf_measureReal_le_limsup_measureReal (ν := ν) fun N ↦ {ω | X N ω ≤ z}
  have h_bdd_le : IsBoundedUnder (· ≤ ·) atTop (fun N : ℕ ↦ sublevelCdf ν (X N) z) :=
    isBoundedUnder_of ⟨ν.real univ, fun _ ↦ measureReal_mono (subset_univ _)⟩
  have h_bdd_ge : IsBoundedUnder (· ≥ ·) atTop (fun N : ℕ ↦ sublevelCdf ν (X N) z) :=
    isBoundedUnder_of ⟨0, fun _ ↦ measureReal_nonneg⟩
  simp_rw [← sublevelCdf_apply] at h_inf_le_sup
  exact tendsto_of_liminf_eq_limsup (by linarith) (by linarith) h_bdd_le h_bdd_ge

/-- Two-scale sublevel limit theorem almost everywhere: on finite measure spaces `(Ω, ν)` and
`(M, μ)`, if `D : M → ℝ` is measurable, `D_eps ε → D` in `μ`-measure as `ε → 0⁺`, and the upper
and lower two-scale sublevel bounds hold for all `z : ℝ` and `ε, δ > 0`, then
`sublevelCdf ν (X N) z → sublevelCdf μ D z` as `N → ∞` at Lebesgue-almost every `z : ℝ`. -/
theorem ae_tendsto_sublevelCdf {X : ℕ → Ω → ℝ} {D_eps : ℝ → M → ℝ} {D : M → ℝ}
    (hD : Measurable D) {C C' : ℝ}
    (h_upper : ∀ z : ℝ, ∀ ε > 0, ∀ δ > 0, limsup (fun N : ℕ ↦ sublevelCdf ν (X N) z) atTop ≤
      sublevelCdf μ (D_eps ε) (z + δ) + C * ε / δ ^ 2 + C' * ε)
    (h_lower : ∀ z : ℝ, ∀ ε > 0, ∀ δ > 0,
      sublevelCdf μ (D_eps ε) (z - δ) - C * ε / δ ^ 2 - C' * ε ≤
        liminf (fun N : ℕ ↦ sublevelCdf ν (X N) z) atTop)
    (h_conv : ∀ δ > 0,
      Tendsto (fun ε : ℝ ↦ μ.real {ω' | δ ≤ |D_eps ε ω' - D ω'|}) (𝓝[>] 0) (𝓝 0)) :
    ∀ᵐ z ∂volume,
      Tendsto (fun N : ℕ ↦ sublevelCdf ν (X N) z) atTop (𝓝 (sublevelCdf μ D z)) := by
  filter_upwards [ae_continuousAt_sublevelCdf (μ := μ) D] with z hz
  exact tendsto_sublevelCdf_of_continuousAt hD (h_upper z) (h_lower z) h_conv hz

end TwoScaleSublevelLimit

end ProbabilityTheory
