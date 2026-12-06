module

public import Mathlib.MeasureTheory.Function.ConvergenceInDistribution
public import Mathlib.Probability.Distributions.Gaussian.Real

import TauCeti.MeasureTheory.Measure.ProbabilityMeasure.Separable
import TauCeti.MeasureTheory.Measure.Prokhorov

/-!
# Almost-Sure Continuous Mapping and Prokhorov Subsequence Convergence

This module develops two foundational pillars of weak convergence of probability measures and
convergence in distribution on topological and Polish spaces:

1. **Topological preimage inclusions away from discontinuity sets**: for an arbitrary map
   `g : X → Y` between topological spaces, the preimage of an open set lies in the union of its
   interior and the discontinuity locus `{x | ¬ ContinuousAt g x}`, the closure of the preimage of
   a closed set lies in the union of that preimage and `{x | ¬ ContinuousAt g x}`, and the frontier
   of any preimage lies in the union of the preimage of the frontier and `{x | ¬ ContinuousAt g x}`.
2. **Mann–Wald–Rubin almost-sure continuous mapping theorem**: weak convergence of probability
   measures `μs → μ` along a countably generated filter is preserved under pushforward by a
   measurable (or a.e.-measurable) map `g : X → Y` whose discontinuity set has `μ`-measure zero,
   together with `TendstoInDistribution` formulations and a concrete non-continuous threshold
   indicator witness under the standard Gaussian measure `ProbabilityTheory.gaussianReal 0 1`.
3. **Prokhorov subsequence convergence criterion**: a tight sequence of Borel probability measures
   on a Hausdorff space with first-countable weak topology converges weakly to `μ` as soon as every
   weakly convergent subsequence has limit `μ`; on a Polish Borel space, weak convergence is
   equivalent to tightness together with subsequential limit uniqueness.

## Main declarations

* `subset_interior_preimage_union_compl_continuousAt`,
  `closure_preimage_subset_preimage_union_compl_continuousAt`,
  `frontier_preimage_subset_preimage_frontier_union_compl_continuousAt`: topological preimage
  interior, closure, and frontier inclusions up to `{x | ¬ ContinuousAt g x}`.
* `MeasureTheory.ProbabilityMeasure.tendsto_map_of_tendsto_of_ae_continuousAt`,
  `MeasureTheory.ProbabilityMeasure.tendsto_map_of_tendsto_of_measurable_of_ae_continuousAt`:
  Mann–Wald–Rubin continuous mapping theorem for `MeasureTheory.ProbabilityMeasure`.
* `MeasureTheory.TendstoInDistribution.comp_of_ae_continuousAt`,
  `MeasureTheory.TendstoInDistribution.comp_of_ae_continuousAt_eval`: almost-sure continuous
  mapping theorems for `MeasureTheory.TendstoInDistribution`.
* `MeasureTheory.ProbabilityMeasure.not_continuous_indicator_Ici_zero_one`,
  `MeasureTheory.ProbabilityMeasure.ae_continuousAt_indicator_Ici_zero_one_gaussianReal`,
  `MeasureTheory.ProbabilityMeasure.exists_tendsto_map_indicator_Ici_zero_one`: discontinuous
  threshold indicator witness for the almost-sure continuous mapping theorem.
* `MeasureTheory.ProbabilityMeasure.tendsto_of_isTightMeasureSet_of_subseq_tendsto`,
  `MeasureTheory.ProbabilityMeasure.tendsto_iff_isTightMeasureSet_and_subseq_tendsto`,
  `MeasureTheory.tendstoInDistribution_of_isTightMeasureSet_of_subseq`,
  `MeasureTheory.tendstoInDistribution_iff_isTightMeasureSet_and_subseq`: Prokhorov tightness and
  subsequential uniqueness criteria for weak convergence and convergence in distribution.
-/

public section

open Filter MeasureTheory Set TopologicalSpace
open scoped ENNReal NNReal Topology

/-! ### Topological preimage inclusions away from discontinuity sets -/

section PreimageDiscontinuity

variable {X Y : Type*} [TopologicalSpace X] [TopologicalSpace Y] {g : X → Y}

/-- For an open set `U ⊆ Y` and an arbitrary map `g : X → Y`, every point of `g ⁻¹' U` either lies
in `interior (g ⁻¹' U)` or is a point at which `g` fails to be continuous. -/
theorem subset_interior_preimage_union_compl_continuousAt {U : Set Y} (hU : IsOpen U) :
    g ⁻¹' U ⊆ interior (g ⁻¹' U) ∪ {x | ¬ ContinuousAt g x} := by
  intro x hx
  by_cases hcont : ContinuousAt g x
  · exact Or.inl <| mem_interior_iff_mem_nhds.mpr <| hcont.preimage_mem_nhds (hU.mem_nhds hx)
  · exact Or.inr hcont

/-- For a closed set `F ⊆ Y` and an arbitrary map `g : X → Y`, every point in `closure (g ⁻¹' F)`
either lies in `g ⁻¹' F` or is a point at which `g` fails to be continuous. -/
theorem closure_preimage_subset_preimage_union_compl_continuousAt {F : Set Y} (hF : IsClosed F) :
    closure (g ⁻¹' F) ⊆ g ⁻¹' F ∪ {x | ¬ ContinuousAt g x} := by
  intro x hx
  by_cases hcont : ContinuousAt g x
  · by_contra hnot
    have hxF : x ∈ g ⁻¹' Fᶜ := fun hgF ↦ hnot (Or.inl hgF)
    rcases subset_interior_preimage_union_compl_continuousAt (g := g) hF.isOpen_compl hxF with
      hint | hdisc
    · rw [preimage_compl, interior_compl] at hint
      exact hint hx
    · exact hdisc hcont
  · exact Or.inr hcont

/-- For an arbitrary subset `B ⊆ Y` and map `g : X → Y`, every point of `frontier (g ⁻¹' B)` either
maps into `frontier B` or is a point at which `g` fails to be continuous. -/
theorem frontier_preimage_subset_preimage_frontier_union_compl_continuousAt (B : Set Y) :
    frontier (g ⁻¹' B) ⊆ g ⁻¹' frontier B ∪ {x | ¬ ContinuousAt g x} := by
  rintro x ⟨hx_cl, hx_int⟩
  by_cases hcont : ContinuousAt g x
  · refine Or.inl ⟨?_, ?_⟩
    · have hx_cl' : x ∈ closure (g ⁻¹' closure B) :=
        closure_mono (preimage_mono subset_closure) hx_cl
      rcases closure_preimage_subset_preimage_union_compl_continuousAt (g := g)
        isClosed_closure hx_cl' with hmem | hdisc
      · exact hmem
      · exact absurd hcont hdisc
    · intro hmem_int
      rcases subset_interior_preimage_union_compl_continuousAt (g := g)
        isOpen_interior hmem_int with hint | hdisc
      · exact hx_int (interior_mono (preimage_mono interior_subset) hint)
      · exact hdisc hcont
  · exact Or.inr hcont

end PreimageDiscontinuity

/-! ### Mann–Wald–Rubin almost-sure continuous mapping theorem -/

namespace MeasureTheory.ProbabilityMeasure

section ContinuousMapping

variable {X Y ι : Type*} [TopologicalSpace X] [MeasurableSpace X] [OpensMeasurableSpace X]
  [HasOuterApproxClosed X] [TopologicalSpace Y] [MeasurableSpace Y] [OpensMeasurableSpace Y]
  {L : Filter ι} [L.IsCountablyGenerated]
  {μs : ι → ProbabilityMeasure X} {μ : ProbabilityMeasure X} {g : X → Y}

/-- **Mann–Wald–Rubin continuous mapping theorem** for `ProbabilityMeasure`s: if `μs` converges
weakly to `μ` along a countably generated filter `L`, `g` is a.e.-measurable under each `μs i` and
under `μ`, and `g` is continuous at `μ`-almost every point, then `(μs i).map g` converges weakly to
`μ.map g`. -/
theorem tendsto_map_of_tendsto_of_ae_continuousAt
    (hlim : Tendsto μs L (𝓝 μ)) (hgi : ∀ i, AEMeasurable g (μs i)) (hg : AEMeasurable g μ)
    (hcont : ∀ᵐ x ∂(μ : Measure X), ContinuousAt g x) :
    Tendsto (fun i ↦ (μs i).map g) L (𝓝 (μ.map g)) := by
  refine tendsto_of_forall_isOpen_le_liminf' fun U hU ↦ ?_
  have hdisc : (μ : Measure X) {x | ¬ ContinuousAt g x} = 0 := ae_iff.mp hcont
  calc
    ((μ.map g : ProbabilityMeasure Y) : Measure Y) U
        = (μ : Measure X) (g ⁻¹' U) := μ.map_apply' hg hU.measurableSet
    _ ≤ (μ : Measure X) (interior (g ⁻¹' U) ∪ {x | ¬ ContinuousAt g x}) :=
      measure_mono (subset_interior_preimage_union_compl_continuousAt hU)
    _ ≤ (μ : Measure X) (interior (g ⁻¹' U)) + (μ : Measure X) {x | ¬ ContinuousAt g x} :=
      measure_union_le _ _
    _ = (μ : Measure X) (interior (g ⁻¹' U)) := by rw [hdisc, add_zero]
    _ ≤ L.liminf (fun i ↦ (μs i : Measure X) (interior (g ⁻¹' U))) :=
      le_liminf_measure_open_of_tendsto hlim isOpen_interior
    _ ≤ L.liminf (fun i ↦ ((μs i).map g : Measure Y) U) := by
      refine liminf_le_liminf (.of_forall fun i ↦ ?_)
      rw [(μs i).map_apply' (hgi i) hU.measurableSet]
      exact measure_mono interior_subset

/-- **Mann–Wald–Rubin continuous mapping theorem** for a measurable map `g : X → Y`: weak
convergence `μs → μ` along a countably generated filter `L` and `μ`-almost-everywhere continuity of
`g` imply weak convergence `(μs i).map g → μ.map g`. -/
theorem tendsto_map_of_tendsto_of_measurable_of_ae_continuousAt
    (hlim : Tendsto μs L (𝓝 μ)) (hg : Measurable g)
    (hcont : ∀ᵐ x ∂(μ : Measure X), ContinuousAt g x) :
    Tendsto (fun i ↦ (μs i).map g) L (𝓝 (μ.map g)) :=
  tendsto_map_of_tendsto_of_ae_continuousAt hlim (fun _ ↦ hg.aemeasurable) hg.aemeasurable hcont

end ContinuousMapping

end MeasureTheory.ProbabilityMeasure

namespace MeasureTheory.TendstoInDistribution

section ContinuousMapping

variable {ι E F Ω' : Type*} {Ω : ι → Type*} [∀ i, MeasurableSpace (Ω i)]
  {μ : (i : ι) → Measure (Ω i)} [∀ i, IsProbabilityMeasure (μ i)]
  [MeasurableSpace Ω'] {μ' : Measure Ω'} [IsProbabilityMeasure μ']
  {X : (i : ι) → Ω i → E} {Z : Ω' → E} {l : Filter ι} [l.IsCountablyGenerated]

/-- **Almost-sure continuous mapping theorem** for `TendstoInDistribution` stated via the limit law
`μ'.map Z`: if `X i` converges in distribution to `Z` along `l`, `g : E → F` is measurable, and `g`
is continuous `(μ'.map Z)`-almost everywhere, then `g ∘ X i` converges in distribution to
`g ∘ Z`. -/
theorem comp_of_ae_continuousAt
    [TopologicalSpace E] [MeasurableSpace E] [OpensMeasurableSpace E] [HasOuterApproxClosed E]
    [TopologicalSpace F] [MeasurableSpace F] [OpensMeasurableSpace F]
    {g : E → F} (h : TendstoInDistribution X l Z μ μ') (hg : Measurable g)
    (hcont : ∀ᵐ x ∂(μ'.map Z), ContinuousAt g x) :
    TendstoInDistribution (fun i ↦ g ∘ X i) l (g ∘ Z) μ μ' where
  forall_aemeasurable i := hg.comp_aemeasurable (h.forall_aemeasurable i)
  aemeasurable_limit := hg.comp_aemeasurable h.aemeasurable_limit
  tendsto := by
    have htend : Tendsto (fun i ↦ ((μ i).map (X i)).toProbabilityMeasure) l
        (𝓝 (μ'.map Z).toProbabilityMeasure) := h.tendsto
    have hmap :=
      ProbabilityMeasure.tendsto_map_of_tendsto_of_measurable_of_ae_continuousAt htend hg hcont
    have hlim_eq :
        (μ'.map Z).toProbabilityMeasure.map g = (μ'.map (g ∘ Z)).toProbabilityMeasure :=
      ProbabilityMeasure.toMeasure_injective <| by
        simpa using AEMeasurable.map_map_of_aemeasurable hg.aemeasurable h.aemeasurable_limit
    change Tendsto (fun i ↦ ((μ i).map (g ∘ X i)).toProbabilityMeasure) l
      (𝓝 (μ'.map (g ∘ Z)).toProbabilityMeasure)
    rw [← hlim_eq]
    refine hmap.congr fun i ↦ ProbabilityMeasure.toMeasure_injective ?_
    simpa using AEMeasurable.map_map_of_aemeasurable hg.aemeasurable (h.forall_aemeasurable i)

/-- **Almost-sure continuous mapping theorem** for `TendstoInDistribution` stated on the sample
space of `Z`: when `F` is pseudometrizable so that `{x | ContinuousAt g x}` is a `Gδ` (hence
measurable) subset of `E`, `μ'`-almost-sure continuity of `g` at `Z ω` transfers `X i →ᵈ Z` to
`g ∘ X i →ᵈ g ∘ Z`. -/
theorem comp_of_ae_continuousAt_eval
    [TopologicalSpace E] [MeasurableSpace E] [OpensMeasurableSpace E] [HasOuterApproxClosed E]
    [TopologicalSpace F] [PseudoMetrizableSpace F] [MeasurableSpace F] [OpensMeasurableSpace F]
    {g : E → F} (h : TendstoInDistribution X l Z μ μ') (hg : Measurable g)
    (hcont : ∀ᵐ ω ∂μ', ContinuousAt g (Z ω)) :
    TendstoInDistribution (fun i ↦ g ∘ X i) l (g ∘ Z) μ μ' := by
  refine h.comp_of_ae_continuousAt hg ?_
  exact (ae_map_iff h.aemeasurable_limit (IsGδ.setOfPred_continuousAt g).measurableSet).mpr hcont

end ContinuousMapping

end MeasureTheory.TendstoInDistribution

/-! ### Non-tautology witness: discontinuous threshold indicator under standard Gaussian law -/

namespace MeasureTheory.ProbabilityMeasure

/-- The threshold indicator `𝟙_{[0, ∞)} : ℝ → ℝ` is not globally continuous (it jumps at `0`),
showing that Mathlib's `ProbabilityMeasure.tendsto_map_of_tendsto_of_continuous` does not apply to
it. -/
theorem not_continuous_indicator_Ici_zero_one :
    ¬ Continuous (Set.indicator (Set.Ici (0 : ℝ)) (1 : ℝ → ℝ)) := by
  intro hcont
  have h0 : ContinuousAt (Set.indicator (Set.Ici (0 : ℝ)) (1 : ℝ → ℝ)) 0 := hcont.continuousAt
  have hneg : Tendsto (fun n : ℕ ↦ -(1 / (n + 1 : ℝ))) atTop (𝓝 0) := by
    simpa only [neg_zero] using (tendsto_one_div_add_atTop_nhds_zero_nat (𝕜 := ℝ)).neg
  have hlim1 :
      Tendsto (fun n : ℕ ↦ Set.indicator (Set.Ici (0 : ℝ)) (1 : ℝ → ℝ) (-(1 / (n + 1 : ℝ))))
        atTop (𝓝 1) := by
    have hg0 : Set.indicator (Set.Ici (0 : ℝ)) (1 : ℝ → ℝ) 0 = 1 := by simp
    simpa only [Function.comp_def, hg0] using h0.tendsto.comp hneg
  have hlim0 :
      Tendsto (fun n : ℕ ↦ Set.indicator (Set.Ici (0 : ℝ)) (1 : ℝ → ℝ) (-(1 / (n + 1 : ℝ))))
        atTop (𝓝 0) := by
    refine tendsto_const_nhds.congr' <| .of_forall fun n ↦ ?_
    have hn : -(1 / (n + 1 : ℝ)) < 0 := neg_neg_of_pos (by positivity)
    exact (Set.indicator_of_notMem (not_le.mpr hn) _).symm
  exact zero_ne_one (tendsto_nhds_unique hlim0 hlim1)

/-- Under the standard Gaussian measure `ProbabilityTheory.gaussianReal 0 1`, the discontinuous
threshold indicator `𝟙_{[0, ∞)} : ℝ → ℝ` is continuous almost everywhere. -/
theorem ae_continuousAt_indicator_Ici_zero_one_gaussianReal :
    ∀ᵐ x ∂ProbabilityTheory.gaussianReal 0 1,
      ContinuousAt (Set.indicator (Set.Ici (0 : ℝ)) (1 : ℝ → ℝ)) x := by
  have : NullSingletonClass (ProbabilityTheory.gaussianReal 0 1) :=
    ProbabilityTheory.nullSingletonClass_gaussianReal one_ne_zero
  have hne : ∀ᵐ x ∂ProbabilityTheory.gaussianReal 0 1, x ≠ (0 : ℝ) := by
    rw [ae_iff]
    simp
  filter_upwards [hne] with x hx
  rcases hx.lt_or_gt with hlt | hgt
  · refine (continuousAt_const (y := (0 : ℝ))).congr ?_
    filter_upwards [Iio_mem_nhds hlt] with y (hy : y < 0)
    exact (Set.indicator_of_notMem (not_le.mpr hy) (1 : ℝ → ℝ)).symm
  · refine (continuousAt_const (y := (1 : ℝ))).congr ?_
    filter_upwards [Ioi_mem_nhds hgt] with y (hy : 0 < y)
    exact (Set.indicator_of_mem (Set.mem_Ici.mpr hy.le) (1 : ℝ → ℝ)).symm

/-- Non-vacuity and non-tautology witness for the Mann–Wald–Rubin theorem: the shifted Gaussian laws
`N(1 / (n + 1), 1)` form a sequence of probability measures distinct from `N(0, 1)` whose
pushforwards under the discontinuous threshold indicator `𝟙_{[0, ∞)}` are all distinct from the
limiting Bernoulli pushforward yet converge weakly to it. -/
theorem exists_tendsto_map_indicator_Ici_zero_one :
    ∃ (μs : ℕ → ProbabilityMeasure ℝ) (μ : ProbabilityMeasure ℝ),
      (∀ n, μs n ≠ μ) ∧
      (∀ n, (μs n).map (Set.indicator (Set.Ici (0 : ℝ)) (1 : ℝ → ℝ)) ≠
        μ.map (Set.indicator (Set.Ici (0 : ℝ)) (1 : ℝ → ℝ))) ∧
      Tendsto μs atTop (𝓝 μ) ∧
      Tendsto (fun n ↦ (μs n).map (Set.indicator (Set.Ici (0 : ℝ)) (1 : ℝ → ℝ))) atTop
        (𝓝 (μ.map (Set.indicator (Set.Ici (0 : ℝ)) (1 : ℝ → ℝ)))) := by
  let g : ℝ → ℝ := Set.indicator (Set.Ici (0 : ℝ)) (1 : ℝ → ℝ)
  have hg : Measurable g := measurable_const.indicator measurableSet_Ici
  let γ : Measure ℝ := ProbabilityTheory.gaussianReal 0 1
  let μ : ProbabilityMeasure ℝ := γ.toProbabilityMeasure
  let shift (n : ℕ) (x : ℝ) : ℝ := x + 1 / (n + 1 : ℝ)
  have hshift_meas (n : ℕ) : Measurable (shift n) := by fun_prop
  let μs : ℕ → ProbabilityMeasure ℝ := fun n ↦ μ.map (shift n)
  have hlim_dist : TendstoInDistribution shift atTop id (fun _ ↦ γ) γ := by
    refine tendstoInDistribution_of_ae_tendsto (fun n ↦ (hshift_meas n).aemeasurable)
      measurable_id.aemeasurable <| .of_forall fun x ↦ ?_
    simpa only [shift, id_eq, add_zero] using
      (tendsto_const_nhds (x := x)).add tendsto_one_div_add_atTop_nhds_zero_nat
  have hlim : Tendsto μs atTop (𝓝 μ) := by
    have ht := hlim_dist.tendsto
    have hid : (γ.map id).toProbabilityMeasure = μ :=
      ProbabilityMeasure.toMeasure_injective Measure.map_id
    change Tendsto (fun n ↦ (γ.map (shift n)).toProbabilityMeasure) atTop
      (𝓝 (γ.map id).toProbabilityMeasure) at ht
    rwa [hid] at ht
  have hlim_map : Tendsto (fun n ↦ (μs n).map g) atTop (𝓝 (μ.map g)) :=
    tendsto_map_of_tendsto_of_measurable_of_ae_continuousAt hlim hg
      ae_continuousAt_indicator_Ici_zero_one_gaussianReal
  have hne_map (n : ℕ) : (μs n).map g ≠ μ.map g := by
    intro heq
    have hval := congrArg (fun ν : ProbabilityMeasure ℝ ↦ (ν : Measure ℝ) (Set.Ici (1 / 2 : ℝ))) heq
    have hpre_g : g ⁻¹' Set.Ici (1 / 2 : ℝ) = Set.Ici (0 : ℝ) := by
      ext x
      by_cases hx : 0 ≤ x
      · simp only [g, mem_preimage, mem_Ici, Set.indicator_of_mem (mem_Ici.mpr hx), Pi.one_apply]
        exact ⟨fun _ ↦ hx, fun _ ↦ by norm_num⟩
      · simp only [g, mem_preimage, mem_Ici, Set.indicator_of_notMem (mem_Ici.not.mpr hx)]
        exact ⟨fun h ↦ absurd (by linarith : (0 : ℝ) < 1 / 2) (not_lt.mpr h), fun h ↦ absurd h hx⟩
    have hpre_shift : shift n ⁻¹' Set.Ici (0 : ℝ) = Set.Ici (-(1 / (n + 1 : ℝ))) := by
      ext x
      simp only [shift, mem_preimage, mem_Ici]
      constructor <;> intro h <;> linarith
    have hlhs : (((μs n).map g : ProbabilityMeasure ℝ) : Measure ℝ) (Set.Ici (1 / 2 : ℝ)) =
        γ (Set.Ici (-(1 / (n + 1 : ℝ)))) := by
      rw [(μs n).map_apply' hg.aemeasurable measurableSet_Ici, hpre_g,
        μ.map_apply' (hshift_meas n).aemeasurable measurableSet_Ici, hpre_shift]
      rfl
    have hrhs : ((μ.map g : ProbabilityMeasure ℝ) : Measure ℝ) (Set.Ici (1 / 2 : ℝ)) =
        γ (Set.Ici (0 : ℝ)) := by
      rw [μ.map_apply' hg.aemeasurable measurableSet_Ici, hpre_g]
      rfl
    rw [hlhs, hrhs] at hval
    have hunion : Set.Ici (-(1 / (n + 1 : ℝ))) =
        Set.Ico (-(1 / (n + 1 : ℝ))) 0 ∪ Set.Ici 0 :=
      (Ico_union_Ici_eq_Ici (neg_nonpos.mpr (by positivity))).symm
    have hdisj : Disjoint (Set.Ico (-(1 / (n + 1 : ℝ))) 0) (Set.Ici 0) :=
      Set.disjoint_left.mpr fun _ hx₁ hx₂ ↦ hx₁.2.not_ge hx₂
    rw [hunion, measure_union hdisj measurableSet_Ici] at hval
    have hzero : γ (Set.Ico (-(1 / (n + 1 : ℝ))) 0) = 0 := by
      have hval' : γ (Set.Ici 0) + γ (Set.Ico (-(1 / (n + 1 : ℝ))) 0) = γ (Set.Ici 0) + 0 := by
        rw [add_comm, hval, add_zero]
      exact (ENNReal.add_right_inj (measure_ne_top γ _)).mp hval'
    have hvol_zero : volume (Set.Ico (-(1 / (n + 1 : ℝ))) 0) = 0 :=
      ProbabilityTheory.gaussianReal_absolutelyContinuous' 0 one_ne_zero hzero
    rw [Real.volume_Ico, sub_neg_eq_add, zero_add, ENNReal.ofReal_eq_zero] at hvol_zero
    linarith [show (0 : ℝ) < 1 / (n + 1 : ℝ) by positivity]
  have hne (n : ℕ) : μs n ≠ μ := fun h ↦ hne_map n (congrArg (·.map g) h)
  exact ⟨μs, μ, hne, hne_map, hlim, hlim_map⟩

end MeasureTheory.ProbabilityMeasure

/-! ### Prokhorov subsequence convergence criterion -/

namespace MeasureTheory.ProbabilityMeasure

section SubseqCriterion

/-- **Prokhorov subsequence convergence criterion**: on a Hausdorff Borel space `E` whose weak
probability-measure topology is first-countable, a tight sequence `μs` of probability measures
converges weakly to `μ` provided every weakly convergent subsequence of `μs` has limit `μ`. -/
theorem tendsto_of_isTightMeasureSet_of_subseq_tendsto
    {E : Type*} [TopologicalSpace E] [T2Space E] [MeasurableSpace E] [BorelSpace E]
    [FirstCountableTopology (ProbabilityMeasure E)]
    {μs : ℕ → ProbabilityMeasure E} {μ : ProbabilityMeasure E}
    (hTight : IsTightMeasureSet (Set.range fun n ↦ (μs n : Measure E)))
    (hsub : ∀ (φ : ℕ → ℕ) (ν : ProbabilityMeasure E),
      StrictMono φ → Tendsto (μs ∘ φ) atTop (𝓝 ν) → ν = μ) :
    Tendsto μs atTop (𝓝 μ) := by
  by_contra hnot
  rw [Filter.tendsto_def] at hnot
  push Not at hnot
  obtain ⟨U, hU_nhds, hnot_ev⟩ := hnot
  have hfreq : ∃ᶠ n in atTop, μs n ∉ U := Filter.not_eventually.mp hnot_ev
  obtain ⟨ψ, hψ_mono, hψ_out⟩ := Filter.extraction_of_frequently_atTop hfreq
  have hcomp : IsCompact (closure (Set.range μs)) := by
    refine isCompact_closure_of_isTightMeasureSet ?_
    refine hTight.subset ?_
    rintro - ⟨ν, ⟨n, rfl⟩, rfl⟩
    exact ⟨n, rfl⟩
  obtain ⟨ν, -, θ, hθ_mono, hlim⟩ :=
    hcomp.isSeqCompact fun k ↦ subset_closure (mem_range_self (ψ k))
  have hν_eq : ν = μ := hsub (ψ ∘ θ) ν (hψ_mono.comp hθ_mono) hlim
  subst hν_eq
  obtain ⟨k, hk⟩ := (hlim.eventually hU_nhds).exists
  exact hψ_out (θ k) hk

/-- **Prokhorov subsequence characterization of weak convergence** on a Polish Borel space: a
sequence `μs` of probability measures converges weakly to `μ` if and only if `{μs n}` is tight and
every weakly convergent subsequence of `μs` converges to `μ`. -/
theorem tendsto_iff_isTightMeasureSet_and_subseq_tendsto
    {E : Type*} [TopologicalSpace E] [PolishSpace E] [MeasurableSpace E] [BorelSpace E]
    {μs : ℕ → ProbabilityMeasure E} {μ : ProbabilityMeasure E} :
    Tendsto μs atTop (𝓝 μ) ↔
      IsTightMeasureSet (Set.range fun n ↦ (μs n : Measure E)) ∧
        ∀ (φ : ℕ → ℕ) (ν : ProbabilityMeasure E),
          StrictMono φ → Tendsto (μs ∘ φ) atTop (𝓝 ν) → ν = μ := by
  refine ⟨fun h ↦ ⟨TauCeti.isTightMeasureSet_range_of_tendsto h, fun φ ν hφ hν ↦ ?_⟩,
    fun ⟨hTight, hsub⟩ ↦ tendsto_of_isTightMeasureSet_of_subseq_tendsto hTight hsub⟩
  exact tendsto_nhds_unique hν (h.comp hφ.tendsto_atTop)

end SubseqCriterion

end MeasureTheory.ProbabilityMeasure

namespace MeasureTheory

section SubseqTendstoInDistribution

variable {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)]
  {μ : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (μ n)]
  {Ω' : Type*} [MeasurableSpace Ω'] {μ' : Measure Ω'} [IsProbabilityMeasure μ']
  {E : Type*} [TopologicalSpace E] [PolishSpace E] [MeasurableSpace E] [BorelSpace E]
  {X : (n : ℕ) → Ω n → E} {Z : Ω' → E}

/-- **Prokhorov subsequence criterion for convergence in distribution** on a Polish Borel space: if
the laws `(μ n).map (X n)` form a tight family and every weakly convergent subsequence of those
laws has limit `μ'.map Z`, then `X n` converges in distribution to `Z`. -/
theorem tendstoInDistribution_of_isTightMeasureSet_of_subseq
    (hX : ∀ n, AEMeasurable (X n) (μ n)) (hZ : AEMeasurable Z μ')
    (hTight : IsTightMeasureSet (Set.range fun n ↦ (μ n).map (X n)))
    (hsub : ∀ (φ : ℕ → ℕ) (ν : ProbabilityMeasure E), StrictMono φ →
      Tendsto (fun k ↦ ((μ (φ k)).map (X (φ k))).toProbabilityMeasure)
        atTop (𝓝 ν) → (ν : Measure E) = μ'.map Z) :
    TendstoInDistribution X atTop Z μ μ' where
  forall_aemeasurable := hX
  aemeasurable_limit := hZ
  tendsto :=
    ProbabilityMeasure.tendsto_of_isTightMeasureSet_of_subseq_tendsto hTight fun φ ν hφ hν ↦
      ProbabilityMeasure.toMeasure_injective (hsub φ ν hφ hν)

/-- Equivalence form of the Prokhorov subsequence criterion for `TendstoInDistribution` on a Polish
Borel space. -/
theorem tendstoInDistribution_iff_isTightMeasureSet_and_subseq
    (hX : ∀ n, AEMeasurable (X n) (μ n)) (hZ : AEMeasurable Z μ') :
    TendstoInDistribution X atTop Z μ μ' ↔
      IsTightMeasureSet (Set.range fun n ↦ (μ n).map (X n)) ∧
        ∀ (φ : ℕ → ℕ) (ν : ProbabilityMeasure E), StrictMono φ →
          Tendsto (fun k ↦ ((μ (φ k)).map (X (φ k))).toProbabilityMeasure)
            atTop (𝓝 ν) → (ν : Measure E) = μ'.map Z := by
  refine ⟨fun h ↦ ?_, fun ⟨hTight, hsub⟩ ↦
    tendstoInDistribution_of_isTightMeasureSet_of_subseq hX hZ hTight hsub⟩
  have hiff := ProbabilityMeasure.tendsto_iff_isTightMeasureSet_and_subseq_tendsto.mp h.tendsto
  refine ⟨hiff.1, fun φ ν hφ hν ↦ ?_⟩
  exact congrArg ProbabilityMeasure.toMeasure (hiff.2 φ ν hφ hν)

end SubseqTendstoInDistribution

end MeasureTheory
