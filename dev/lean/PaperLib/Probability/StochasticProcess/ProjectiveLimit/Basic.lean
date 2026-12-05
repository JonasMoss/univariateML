module

public import Mathlib.MeasureTheory.Constructions.ClosedCompactCylinders
public import Mathlib.MeasureTheory.Constructions.Polish.Basic
public import Mathlib.MeasureTheory.Constructions.ProjectiveFamilyContent
public import Mathlib.MeasureTheory.Measure.Regular

import Mathlib.MeasureTheory.Measure.RegularityCompacts
import TauCeti.MeasureTheory.Measure.ProjectiveLimit.Countable

/-!
# Projective Measure Family Operations and `σ`-Additivity of Cylinder Contents

This module develops coordinate-pullback and scaling operations on projective families of measures
and proves continuity at `∅`, countable additivity, and `σ`-subadditivity for
`MeasureTheory.projectiveFamilyContent` under both compact inner regularity of finite-dimensional
marginals and standard Borel coordinate assumptions:

1. **Pullback and Scaling of Projective Families**: measurable coordinate equivalence
   `MeasureTheory.embedPiEquiv`, pullback `MeasureTheory.comapProjectiveFamily` along an injection
   `f : κ ↪ ι`, preservation of `IsProjectiveMeasureFamily` under pullback and `ℝ≥0∞`-scaling.
2. **Compact-Cylinder Inner Regularity and `σ`-Additivity**: the finite intersection property for
   `MeasureTheory.closedCompactCylinders` (`MeasureTheory.nonempty_iInter_closedCompactCylinders`),
   inner approximation of measurable cylinders by closed-compact cylinders
   (`MeasureTheory.exists_closedCompactCylinder_sdiff_lt_of_innerRegularWRT`,
   `MeasureTheory.exists_closedCompactCylinder_sdiff_lt_of_innerRegular`,
   `MeasureTheory.exists_closedCompactCylinder_sdiff_lt`), and countable-coordinate reduction to
   `TauCeti.Measure.exists_isProjectiveLimit_of_countable` yielding continuity at `∅`, countable
   additivity, and `σ`-subadditivity of `MeasureTheory.projectiveFamilyContent`.

## Main declarations

* `MeasureTheory.embedPiEquiv`, `MeasureTheory.comapProjectiveFamily`,
  `MeasureTheory.comapProjectiveFamily_def`, `MeasureTheory.isProjectiveMeasureFamily_comap`,
  `MeasureTheory.IsProjectiveMeasureFamily.smul`.
* `MeasureTheory.nonempty_iInter_closedCompactCylinders`,
  `MeasureTheory.exists_closedCompactCylinder_sdiff_lt_of_innerRegularWRT`,
  `MeasureTheory.exists_closedCompactCylinder_sdiff_lt_of_innerRegular`,
  `MeasureTheory.exists_closedCompactCylinder_sdiff_lt`.
* `MeasureTheory.projectiveFamilyContent_tendsto_zero_of_innerRegularWRT`,
  `MeasureTheory.projectiveFamilyContent_iUnion_eq_tsum_of_innerRegularWRT`,
  `MeasureTheory.isSigmaSubadditive_projectiveFamilyContent_of_innerRegularWRT`,
  `MeasureTheory.projectiveFamilyContent_tendsto_zero_of_innerRegular`,
  `MeasureTheory.projectiveFamilyContent_iUnion_eq_tsum_of_innerRegular`,
  `MeasureTheory.isSigmaSubadditive_projectiveFamilyContent_of_innerRegular`,
  `MeasureTheory.projectiveFamilyContent_tendsto_zero`,
  `MeasureTheory.projectiveFamilyContent_iUnion_eq_tsum`,
  `MeasureTheory.isSigmaSubadditive_projectiveFamilyContent`.
-/

@[expose] public section

open Filter Finset Function MeasureTheory Set
open scoped ENNReal Topology

namespace MeasureTheory

/-! ### Pullback and scaling of projective measure families -/

section ProjectiveFamilyOperations

variable {ι κ : Type*} {α : ι → Type*} [∀ i, MeasurableSpace (α i)]

/-- Measurable equivalence between finite dependent subproducts indexed by `J : Finset κ` and
`J.map f : Finset ι` along an injective coordinate map `f : κ ↪ ι`. -/
noncomputable def embedPiEquiv (α : ι → Type*) [∀ i, MeasurableSpace (α i)] (f : κ ↪ ι)
    (J : Finset κ) : (∀ j : J, α (f j)) ≃ᵐ (∀ i : J.map f, α i) :=
  MeasurableEquiv.piCongrLeft (fun i : J.map f ↦ α i) (J.equivMap f)

/-- Evaluating `embedPiEquiv α f J x` at `J.equivMap f j` returns `x j`. -/
@[simp]
theorem embedPiEquiv_apply (f : κ ↪ ι) (J : Finset κ) (x : ∀ j : J, α (f j)) (j : J) :
    embedPiEquiv α f J x (J.equivMap f j) = x j :=
  MeasurableEquiv.piCongrLeft_apply_apply (β := fun i : J.map f ↦ α i) (J.equivMap f) x j

/-- Evaluating `(embedPiEquiv α f J).symm x` at `j` returns `x (J.equivMap f j)`. -/
@[simp]
theorem embedPiEquiv_symm_apply (f : κ ↪ ι) (J : Finset κ) (x : ∀ i : J.map f, α i) (j : J) :
    (embedPiEquiv α f J).symm x j = x (J.equivMap f j) :=
  Equiv.piCongrLeft_symm_apply (fun i : J.map f ↦ α i) (J.equivMap f) x j

/-- Pull back a family of finite-dimensional marginal measures `P` on `α : ι → Type*` along an
injective coordinate map `f : κ ↪ ι`. -/
noncomputable def comapProjectiveFamily (f : κ ↪ ι)
    (P : ∀ I : Finset ι, Measure (∀ i : I, α i)) (J : Finset κ) : Measure (∀ j : J, α (f j)) :=
  (P (J.map f)).map (embedPiEquiv α f J).symm

/-- Explicit formula for `comapProjectiveFamily`. -/
theorem comapProjectiveFamily_def (f : κ ↪ ι)
    (P : ∀ I : Finset ι, Measure (∀ i : I, α i)) (J : Finset κ) :
    comapProjectiveFamily f P J = (P (J.map f)).map (embedPiEquiv α f J).symm := rfl

/-- Evaluation of `comapProjectiveFamily f P J` on a measurable set `S`. -/
@[simp, grind =]
theorem comapProjectiveFamily_apply (f : κ ↪ ι) (P : ∀ I : Finset ι, Measure (∀ i : I, α i))
    (J : Finset κ) {S : Set (∀ j : J, α (f j))} (hS : MeasurableSet S) :
    comapProjectiveFamily f P J S = P (J.map f) ((embedPiEquiv α f J).symm ⁻¹' S) :=
  Measure.map_apply (embedPiEquiv α f J).symm.measurable hS

/-- `comapProjectiveFamily` preserves finite-measure marginals. -/
instance instIsFiniteMeasureComapProjectiveFamily (f : κ ↪ ι)
    (P : ∀ I : Finset ι, Measure (∀ i : I, α i)) [∀ I, IsFiniteMeasure (P I)] (J : Finset κ) :
    IsFiniteMeasure (comapProjectiveFamily f P J) :=
  Measure.isFiniteMeasure_map (P (J.map f)) (embedPiEquiv α f J).symm

/-- `comapProjectiveFamily` preserves probability-measure marginals. -/
instance instIsProbabilityMeasureComapProjectiveFamily (f : κ ↪ ι)
    (P : ∀ I : Finset ι, Measure (∀ i : I, α i)) [∀ I, IsProbabilityMeasure (P I)]
    (J : Finset κ) : IsProbabilityMeasure (comapProjectiveFamily f P J) :=
  ⟨by rw [comapProjectiveFamily_apply f P J MeasurableSet.univ, preimage_univ, measure_univ]⟩

/-- Pulling back a projective measure family along an injection `f : κ ↪ ι` yields a projective
measure family on `fun k ↦ α (f k)`. -/
theorem isProjectiveMeasureFamily_comap (f : κ ↪ ι)
    {P : ∀ I : Finset ι, Measure (∀ i : I, α i)} (hP : IsProjectiveMeasureFamily P) :
    IsProjectiveMeasureFamily (α := fun k ↦ α (f k)) (comapProjectiveFamily f P) := by
  intro I J hJI
  have hmap : J.map f ⊆ I.map f := Finset.map_subset_map.mpr hJI
  rw [comapProjectiveFamily, comapProjectiveFamily, hP (I.map f) (J.map f) hmap,
    Measure.map_map (embedPiEquiv α f J).symm.measurable (Finset.measurable_restrict₂ hmap),
    Measure.map_map (Finset.measurable_restrict₂ (X := fun k ↦ α (f k)) hJI)
      (embedPiEquiv α f I).symm.measurable]
  congr 1

/-- Scaling every finite-dimensional marginal of a projective family by a constant `c : ℝ≥0∞`
preserves `IsProjectiveMeasureFamily`. -/
theorem IsProjectiveMeasureFamily.smul {P : ∀ J : Finset ι, Measure (∀ j : J, α j)}
    (hP : IsProjectiveMeasureFamily P) (c : ℝ≥0∞) :
    IsProjectiveMeasureFamily (fun J ↦ c • P J) := by
  intro I J hJI; dsimp only
  rw [hP I J hJI, Measure.map_smul c (Finset.measurable_restrict₂ hJI).aemeasurable]

end ProjectiveFamilyOperations

/-! ### Compact-cylinder inner regularity and countable additivity of `projectiveFamilyContent` -/

section ProjectiveContentSigmaAdditivity

/-- **Finite intersection property for closed-compact cylinders**: any sequence of cylinders in
`closedCompactCylinders α` over arbitrary topological spaces whose finite intersections are all
nonempty has nonempty countable intersection. -/
theorem nonempty_iInter_closedCompactCylinders {ι : Type*} {α : ι → Type*}
    [∀ i, TopologicalSpace (α i)]
    {D : ℕ → Set (∀ i, α i)} (hD : ∀ n, D n ∈ closedCompactCylinders α)
    (hfip : ∀ u : Finset ℕ, (⋂ n ∈ u, D n).Nonempty) :
    (⋂ n, D n).Nonempty := by
  classical
  obtain ⟨x₀, _⟩ := hfip ∅
  choose I K hK_cl hK_comp hD_eq using fun n ↦ (mem_closedCompactCylinders (D n)).mp (hD n)
  have hK_ne (n : ℕ) : (K n).Nonempty := by
    obtain ⟨z, hz⟩ := hfip {n}
    rw [Finset.set_biInter_singleton, hD_eq n] at hz
    exact ⟨(I n).restrict z, hz⟩
  let U : Set ι := ⋃ n, (I n : Set ι)
  let n_of (u : U) : ℕ := Nat.find (Set.mem_iUnion.mp u.2)
  have hu_mem (u : U) : u.1 ∈ I (n_of u) := Nat.find_spec (Set.mem_iUnion.mp u.2)
  have hn_of_le (u : U) {n : ℕ} (hn : u.1 ∈ I n) : n_of u ≤ n := Nat.find_min' _ hn
  let idx (u : U) : I (n_of u) := ⟨u.1, hu_mem u⟩
  let Ku (u : U) : Set (α u.1) := (fun y : ∀ i : I (n_of u), α i ↦ y (idx u)) '' K (n_of u)
  have hKu_comp (u : U) : IsCompact (Ku u) := (hK_comp (n_of u)).image (continuous_apply (idx u))
  have hKu_ne (u : U) : (Ku u).Nonempty := (hK_ne (n_of u)).image _
  let Kprod : Set (∀ u : U, α u.1) := univ.pi Ku
  have hKprod_comp : IsCompact Kprod := isCompact_univ_pi hKu_comp
  let embedIdx (n : ℕ) (i : I n) : U := ⟨i.1, Set.mem_iUnion.mpr ⟨n, i.2⟩⟩
  let proj (n : ℕ) (y : ∀ u : U, α u.1) : ∀ i : I n, α i := fun i ↦ y (embedIdx n i)
  have hproj_cont (n : ℕ) : Continuous (proj n) :=
    continuous_pi fun i ↦ continuous_apply (embedIdx n i)
  let E (n : ℕ) : Set (∀ u : U, α u.1) := proj n ⁻¹' K n
  have hE_closed (n : ℕ) : IsClosed (E n) := (hK_cl n).preimage (hproj_cont n)
  have hsub_fip (v : Finset ℕ) : (Kprod ∩ ⋂ n ∈ v, E n).Nonempty := by
    let N : ℕ := v.sup id
    obtain ⟨z, hz⟩ := hfip (Finset.range (N + 1))
    have hz_mem {k : ℕ} (hk : k ≤ N) : (I k).restrict z ∈ K k := by
      have hzk : z ∈ D k := (Set.mem_iInter₂.mp hz) k (Finset.mem_range.mpr (Nat.lt_succ_of_le hk))
      rwa [hD_eq k] at hzk
    let y : ∀ u : U, α u.1 := fun u ↦ if n_of u ≤ N then z u.1 else (hKu_ne u).some
    refine ⟨y, fun u _ ↦ ?_, Set.mem_iInter₂.mpr fun n hnv ↦ ?_⟩
    · dsimp only [y]
      split_ifs with h
      · exact ⟨(I (n_of u)).restrict z, hz_mem h, rfl⟩
      · exact (hKu_ne u).some_mem
    · have hnN : n ≤ N := Finset.le_sup (f := id) hnv
      have hproj_eq : proj n y = (I n).restrict z := by
        ext i
        have huN : n_of (embedIdx n i) ≤ N := (hn_of_le (embedIdx n i) i.2).trans hnN
        simp only [proj, y, ite_eq_left_iff.mpr fun h ↦ (h huN).elim, Finset.restrict_def,
          embedIdx]
      change proj n y ∈ K n
      rw [hproj_eq]
      exact hz_mem hnN
  obtain ⟨y, _, hyE⟩ := hKprod_comp.inter_iInter_nonempty E hE_closed hsub_fip
  refine ⟨fun i ↦ if hi : i ∈ U then y ⟨i, hi⟩ else x₀ i, Set.mem_iInter.mpr fun n ↦ ?_⟩
  rw [hD_eq n, mem_cylinder]
  have heq : (I n).restrict (fun i ↦ if hi : i ∈ U then y ⟨i, hi⟩ else x₀ i) = proj n y := by
    ext i
    have hiU : i.1 ∈ U := Set.mem_iUnion.mpr ⟨n, i.2⟩
    simp [proj, embedIdx, hiU]
  rw [heq]
  exact Set.mem_iInter.mp hyE n

/-- **Inner-regular closed-compact cylinder approximation (`InnerRegularWRT`)**: when every
finite-dimensional marginal `P J` is inner regular on measurable sets with respect to measurable
closed compact subsets, every measurable cylinder can be approximated from inside in
`projectiveFamilyContent` up to any `ε ≠ 0` by a measurable closed-compact cylinder. -/
theorem exists_closedCompactCylinder_sdiff_lt_of_innerRegularWRT {ι : Type*} {α : ι → Type*}
    [∀ i, TopologicalSpace (α i)] [∀ i, MeasurableSpace (α i)]
    {P : ∀ J : Finset ι, Measure (∀ j : J, α j)} [∀ J, IsFiniteMeasure (P J)]
    (hP : IsProjectiveMeasureFamily P)
    (hreg : ∀ J : Finset ι, (P J).InnerRegularWRT
      (fun K ↦ IsCompact K ∧ IsClosed K ∧ MeasurableSet K) MeasurableSet)
    {s : Set (∀ i, α i)} (hs : s ∈ measurableCylinders α) {ε : ℝ≥0∞} (hε : ε ≠ 0) :
    ∃ K ∈ closedCompactCylinders α, K ∈ measurableCylinders α ∧ K ⊆ s ∧
      projectiveFamilyContent hP (s \ K) < ε := by
  obtain ⟨I, S, hS, rfl⟩ := (mem_measurableCylinders s).mp hs
  obtain ⟨C, hCS, ⟨hC_comp, hC_closed, hC_meas⟩, hlt⟩ :=
    (hreg I).exists_subset_lt_add ⟨isCompact_empty, isClosed_empty, MeasurableSet.empty⟩ hS
      (measure_ne_top (P I) S) hε
  refine ⟨cylinder I C, cylinder_mem_closedCompactCylinders I C hC_closed hC_comp,
    cylinder_mem_measurableCylinders I C hC_meas, preimage_mono hCS, ?_⟩
  rw [sdiff_cylinder_same, projectiveFamilyContent_cylinder hP (hS.diff hC_meas)]
  exact measure_sdiff_lt_of_lt_add hC_meas.nullMeasurableSet hCS (measure_ne_top (P I) C) hlt

private lemma innerRegularWRT_of_innerRegularCompactLTTop {ι : Type*} {α : ι → Type*}
    [∀ i, TopologicalSpace (α i)] [∀ i, T2Space (α i)] [∀ i, MeasurableSpace (α i)]
    (P : ∀ J : Finset ι, Measure (∀ j : J, α j)) [∀ J, IsFiniteMeasure (P J)]
    [∀ J : Finset ι, OpensMeasurableSpace (∀ j : J, α j.1)]
    [∀ J, (P J).InnerRegularCompactLTTop] :
    ∀ J : Finset ι, (P J).InnerRegularWRT
      (fun K ↦ IsCompact K ∧ IsClosed K ∧ MeasurableSet K) MeasurableSet :=
  fun J _ hS _ hr ↦
    let ⟨K, hKS, hKc, hKr⟩ := hS.exists_lt_isCompact_of_ne_top (measure_ne_top (P J) _) hr
    ⟨K, hKS, ⟨hKc, hKc.isClosed, hKc.isClosed.measurableSet⟩, hKr⟩

/-- **Inner-regular closed-compact cylinder approximation on Hausdorff spaces**: when each `α i`
is Hausdorff and every finite-dimensional marginal `P J` satisfies `InnerRegularCompactLTTop` with
measurable open sets on `∀ j : J, α j`, every measurable cylinder is inner-approximated by a
measurable closed-compact cylinder. -/
theorem exists_closedCompactCylinder_sdiff_lt_of_innerRegular {ι : Type*} {α : ι → Type*}
    [∀ i, TopologicalSpace (α i)] [∀ i, T2Space (α i)] [∀ i, MeasurableSpace (α i)]
    {P : ∀ J : Finset ι, Measure (∀ j : J, α j)} [∀ J, IsFiniteMeasure (P J)]
    [∀ J : Finset ι, OpensMeasurableSpace (∀ j : J, α j.1)] [∀ J, (P J).InnerRegularCompactLTTop]
    (hP : IsProjectiveMeasureFamily P)
    {s : Set (∀ i, α i)} (hs : s ∈ measurableCylinders α) {ε : ℝ≥0∞} (hε : ε ≠ 0) :
    ∃ K ∈ closedCompactCylinders α, K ∈ measurableCylinders α ∧ K ⊆ s ∧
      projectiveFamilyContent hP (s \ K) < ε :=
  exists_closedCompactCylinder_sdiff_lt_of_innerRegularWRT hP
    (innerRegularWRT_of_innerRegularCompactLTTop P) hs hε

/-- **Continuity at `∅` of `projectiveFamilyContent` under closed-compact inner regularity**: for
any projective family of finite measures whose marginals are inner regular with respect to
measurable closed compact subsets, the content of any antitone sequence of measurable cylinders
with empty intersection converges to `0`. -/
theorem projectiveFamilyContent_tendsto_zero_of_innerRegularWRT
    {ι : Type*} {α : ι → Type*} [∀ i, TopologicalSpace (α i)] [∀ i, MeasurableSpace (α i)]
    {P : ∀ J : Finset ι, Measure (∀ j : J, α j)} [∀ J, IsFiniteMeasure (P J)]
    (hP : IsProjectiveMeasureFamily P)
    (hreg : ∀ J : Finset ι, (P J).InnerRegularWRT
      (fun K ↦ IsCompact K ∧ IsClosed K ∧ MeasurableSet K) MeasurableSet)
    {A : ℕ → Set (∀ i, α i)} (hA : ∀ n, A n ∈ measurableCylinders α)
    (hanti : Antitone A) (hinter : (⋂ n, A n) = ∅) :
    Tendsto (fun n ↦ projectiveFamilyContent hP (A n)) atTop (𝓝 0) := by
  refine ENNReal.tendsto_atTop_zero.mpr fun ε hε ↦ ?_
  obtain ⟨δ, hδ_pos, hδ_sum⟩ := ENNReal.exists_pos_sum_of_countable' hε.ne' ℕ
  choose D hD_cc hD_mc hDA hAD_lt using fun n ↦
    exists_closedCompactCylinder_sdiff_lt_of_innerRegularWRT hP hreg (hA n) (hδ_pos n).ne'
  have hD_empty : (⋂ n, D n) = ∅ := eq_empty_of_subset (Set.iInter_mono hDA) hinter
  have hex_fin : ∃ u : Finset ℕ, (⋂ n ∈ u, D n) = ∅ := by
    by_contra! hall
    exact (nonempty_iInter_closedCompactCylinders hD_cc hall).ne_empty hD_empty
  obtain ⟨u, hu_empty⟩ := hex_fin
  let N : ℕ := u.sup id
  refine ⟨N, fun m hm ↦ ?_⟩
  have hAm_sub : A m ⊆ ⋃ k ≤ N, (A k \ D k) := fun x hx ↦ by
    have hx_not : x ∉ ⋂ k ∈ u, D k := by rw [hu_empty]; exact notMem_empty x
    rw [Set.mem_iInter₂] at hx_not; push Not at hx_not
    obtain ⟨k, hku, hxk⟩ := hx_not
    have hkN : k ≤ N := Finset.le_sup (f := id) hku
    exact Set.mem_iUnion₂.mpr ⟨k, hkN, hanti (hkN.trans hm) hx, hxk⟩
  have hdiff_mc (k : ℕ) : A k \ D k ∈ measurableCylinders α :=
    isSetRing_measurableCylinders.sdiff_mem (hA k) (hD_mc k)
  have hU_mc : (⋃ k ≤ N, (A k \ D k)) ∈ measurableCylinders α := by
    simpa only [Finset.mem_range_succ_iff] using
      isSetRing_measurableCylinders.biUnion_mem (Finset.range (N + 1)) fun k _ ↦ hdiff_mc k
  calc projectiveFamilyContent hP (A m)
      ≤ projectiveFamilyContent hP (⋃ k ≤ N, (A k \ D k)) :=
        projectiveFamilyContent_mono hP (hA m) hU_mc hAm_sub
    _ ≤ ∑ k ∈ Finset.range (N + 1), projectiveFamilyContent hP (A k \ D k) :=
        projectiveFamilyContent_iUnion_le hP hdiff_mc N
    _ ≤ ∑ k ∈ Finset.range (N + 1), δ k := Finset.sum_le_sum fun k _ ↦ (hAD_lt k).le
    _ ≤ ∑' k : ℕ, δ k := sum_le_tsum (Finset.range (N + 1))
    _ ≤ ε := hδ_sum.le

/-- **Countable additivity of `projectiveFamilyContent` under closed-compact inner regularity**. -/
theorem projectiveFamilyContent_iUnion_eq_tsum_of_innerRegularWRT
    {ι : Type*} {α : ι → Type*} [∀ i, TopologicalSpace (α i)] [∀ i, MeasurableSpace (α i)]
    {P : ∀ J : Finset ι, Measure (∀ j : J, α j)} [∀ J, IsFiniteMeasure (P J)]
    (hP : IsProjectiveMeasureFamily P)
    (hreg : ∀ J : Finset ι, (P J).InnerRegularWRT
      (fun K ↦ IsCompact K ∧ IsClosed K ∧ MeasurableSet K) MeasurableSet)
    {f : ℕ → Set (∀ i, α i)} (hf : ∀ n, f n ∈ measurableCylinders α)
    (hUf : (⋃ n, f n) ∈ measurableCylinders α) (hdisj : Pairwise (Disjoint on f)) :
    projectiveFamilyContent hP (⋃ n, f n) = ∑' n, projectiveFamilyContent hP (f n) :=
  addContent_iUnion_eq_sum_of_tendsto_zero isSetRing_measurableCylinders
    (projectiveFamilyContent hP) (fun _ _ ↦ projectiveFamilyContent_ne_top hP)
    (fun _ hs hanti hinter ↦
      projectiveFamilyContent_tendsto_zero_of_innerRegularWRT hP hreg hs hanti hinter)
    hf hUf hdisj

/-- **`σ`-subadditivity of `projectiveFamilyContent` under closed-compact inner regularity**. -/
theorem isSigmaSubadditive_projectiveFamilyContent_of_innerRegularWRT
    {ι : Type*} {α : ι → Type*} [∀ i, TopologicalSpace (α i)] [∀ i, MeasurableSpace (α i)]
    {P : ∀ J : Finset ι, Measure (∀ j : J, α j)} [∀ J, IsFiniteMeasure (P J)]
    (hP : IsProjectiveMeasureFamily P)
    (hreg : ∀ J : Finset ι, (P J).InnerRegularWRT
      (fun K ↦ IsCompact K ∧ IsClosed K ∧ MeasurableSet K) MeasurableSet) :
    (projectiveFamilyContent hP).IsSigmaSubadditive :=
  isSigmaSubadditive_of_addContent_iUnion_eq_tsum isSetRing_measurableCylinders
    fun _ hf hUf hdisj ↦
      projectiveFamilyContent_iUnion_eq_tsum_of_innerRegularWRT hP hreg hf hUf hdisj

/-- **Continuity at `∅` of `projectiveFamilyContent` on Hausdorff coordinate spaces** when every
finite-dimensional marginal satisfies `InnerRegularCompactLTTop`. -/
theorem projectiveFamilyContent_tendsto_zero_of_innerRegular
    {ι : Type*} {α : ι → Type*} [∀ i, TopologicalSpace (α i)] [∀ i, T2Space (α i)]
    [∀ i, MeasurableSpace (α i)]
    {P : ∀ J : Finset ι, Measure (∀ j : J, α j)} [∀ J, IsFiniteMeasure (P J)]
    [∀ J : Finset ι, OpensMeasurableSpace (∀ j : J, α j.1)] [∀ J, (P J).InnerRegularCompactLTTop]
    (hP : IsProjectiveMeasureFamily P)
    {A : ℕ → Set (∀ i, α i)} (hA : ∀ n, A n ∈ measurableCylinders α)
    (hanti : Antitone A) (hinter : (⋂ n, A n) = ∅) :
    Tendsto (fun n ↦ projectiveFamilyContent hP (A n)) atTop (𝓝 0) :=
  projectiveFamilyContent_tendsto_zero_of_innerRegularWRT hP
    (innerRegularWRT_of_innerRegularCompactLTTop P) hA hanti hinter

/-- **Countable additivity of `projectiveFamilyContent` on Hausdorff coordinate spaces** under
compact inner regularity of finite-dimensional marginals. -/
theorem projectiveFamilyContent_iUnion_eq_tsum_of_innerRegular
    {ι : Type*} {α : ι → Type*} [∀ i, TopologicalSpace (α i)] [∀ i, T2Space (α i)]
    [∀ i, MeasurableSpace (α i)]
    {P : ∀ J : Finset ι, Measure (∀ j : J, α j)} [∀ J, IsFiniteMeasure (P J)]
    [∀ J : Finset ι, OpensMeasurableSpace (∀ j : J, α j.1)] [∀ J, (P J).InnerRegularCompactLTTop]
    (hP : IsProjectiveMeasureFamily P)
    {f : ℕ → Set (∀ i, α i)} (hf : ∀ n, f n ∈ measurableCylinders α)
    (hUf : (⋃ n, f n) ∈ measurableCylinders α) (hdisj : Pairwise (Disjoint on f)) :
    projectiveFamilyContent hP (⋃ n, f n) = ∑' n, projectiveFamilyContent hP (f n) :=
  projectiveFamilyContent_iUnion_eq_tsum_of_innerRegularWRT hP
    (innerRegularWRT_of_innerRegularCompactLTTop P) hf hUf hdisj

/-- **`σ`-subadditivity of `projectiveFamilyContent` on Hausdorff coordinate spaces** under
compact inner regularity of finite-dimensional marginals. -/
theorem isSigmaSubadditive_projectiveFamilyContent_of_innerRegular
    {ι : Type*} {α : ι → Type*} [∀ i, TopologicalSpace (α i)] [∀ i, T2Space (α i)]
    [∀ i, MeasurableSpace (α i)]
    {P : ∀ J : Finset ι, Measure (∀ j : J, α j)} [∀ J, IsFiniteMeasure (P J)]
    [∀ J : Finset ι, OpensMeasurableSpace (∀ j : J, α j.1)] [∀ J, (P J).InnerRegularCompactLTTop]
    (hP : IsProjectiveMeasureFamily P) :
    (projectiveFamilyContent hP).IsSigmaSubadditive :=
  isSigmaSubadditive_projectiveFamilyContent_of_innerRegularWRT hP
    (innerRegularWRT_of_innerRegularCompactLTTop P)

/-- On completely pseudo-metrizable second-countable Borel coordinate spaces, every measurable
cylinder can be approximated from inside in `projectiveFamilyContent` up to any `ε ≠ 0` by a
closed-compact cylinder (`closedCompactCylinders`). -/
theorem exists_closedCompactCylinder_sdiff_lt {ι : Type*} {α : ι → Type*}
    [∀ i, TopologicalSpace (α i)] [∀ i, SecondCountableTopology (α i)]
    [∀ i, TopologicalSpace.IsCompletelyPseudoMetrizableSpace (α i)]
    [∀ i, MeasurableSpace (α i)] [∀ i, BorelSpace (α i)]
    {P : ∀ J : Finset ι, Measure (∀ j : J, α j)} [∀ J, IsFiniteMeasure (P J)]
    (hP : IsProjectiveMeasureFamily P)
    {s : Set (∀ i, α i)} (hs : s ∈ measurableCylinders α) {ε : ℝ≥0∞} (hε : ε ≠ 0) :
    ∃ K ∈ closedCompactCylinders α, K ⊆ s ∧ projectiveFamilyContent hP (s \ K) < ε := by
  obtain ⟨I, S, hS, rfl⟩ := (mem_measurableCylinders s).mp hs
  obtain ⟨C, hCS, hC_comp, hC_closed, hlt⟩ :=
    hS.exists_isCompact_isClosed_sdiff_lt (measure_ne_top (P I) S) hε
  refine ⟨cylinder I C, cylinder_mem_closedCompactCylinders I C hC_closed hC_comp,
    preimage_mono hCS, ?_⟩
  rwa [sdiff_cylinder_same, projectiveFamilyContent_cylinder hP (hS.diff hC_closed.measurableSet)]

private theorem projectiveFamilyContent_tendsto_zero_of_isProbabilityMeasure
    {ι : Type*} {α : ι → Type*} [∀ i, MeasurableSpace (α i)] [∀ i, StandardBorelSpace (α i)]
    {P : ∀ J : Finset ι, Measure (∀ j : J, α j)} [∀ J, IsProbabilityMeasure (P J)]
    (hP : IsProjectiveMeasureFamily P)
    {A : ℕ → Set (∀ i, α i)} (hA : ∀ n, A n ∈ measurableCylinders α)
    (hanti : Antitone A) (hinter : (⋂ n, A n) = ∅) :
    Tendsto (fun n ↦ projectiveFamilyContent hP (A n)) atTop (𝓝 0) := by
  cases isEmpty_or_nonempty (∀ i, α i) with
  | inl hempty =>
    have h0 : ∀ n, projectiveFamilyContent hP (A n) = 0 := fun n ↦ by
      obtain ⟨I, S, hS, hAn⟩ := (mem_measurableCylinders _).mp (hA n)
      rw [hAn, projectiveFamilyContent_cylinder hP hS, hP.eq_zero_of_isEmpty I]; simp
    simp [h0]
  | inr hne =>
    obtain ⟨x₀⟩ := hne
    choose I S hS hA_eq using fun n ↦ (mem_measurableCylinders (A n)).mp (hA n)
    let u : Set ι := ⋃ n, (I n : Set ι)
    have hu_count : Countable u := Set.countable_iUnion fun n ↦ (I n).countable_toSet
    let emb : u ↪ ι := ⟨Subtype.val, Subtype.val_injective⟩
    let Q : ∀ J : Finset u, Measure (∀ j : J, α j.1.1) := comapProjectiveFamily emb P
    obtain ⟨ν, hν_prob, hν⟩ := TauCeti.Measure.exists_isProjectiveLimit_of_countable
      (X := fun k : u ↦ α k.1) Q (isProjectiveMeasureFamily_comap emb hP)
    classical
    let extFun : (∀ k : u, α k.1) → (∀ i, α i) :=
      fun y i ↦ if hi : i ∈ u then y ⟨i, hi⟩ else x₀ i
    let B : ℕ → Set (∀ k : u, α k.1) := fun n ↦ extFun ⁻¹' A n
    have hB_anti : Antitone B := fun m n hmn ↦ Set.preimage_mono (hanti hmn)
    have hB_inter : (⋂ n, B n) = ∅ := by
      simp_rw [B, ← Set.preimage_iInter, hinter, Set.preimage_empty]
    have hB_eq : ∀ n, ν (B n) = projectiveFamilyContent hP (A n) ∧ MeasurableSet (B n) := by
      intro n
      let Jn : Finset u := (I n).preimage Subtype.val Subtype.val_injective.injOn
      have hsub : I n ⊆ Jn.map emb := fun i hi ↦ by
        simp only [Jn, emb, Finset.mem_map, Finset.mem_preimage, Function.Embedding.coeFn_mk,
          Subtype.exists]
        exact ⟨i, Set.mem_iUnion.mpr ⟨n, hi⟩, hi, rfl⟩
      let S' : Set (∀ i : Jn.map emb, α i) := Finset.restrict₂ hsub ⁻¹' S n
      have hS'_meas : MeasurableSet S' := (Finset.measurable_restrict₂ hsub) (hS n)
      have hA_eq' : A n = cylinder (Jn.map emb) S' := by
        rw [hA_eq n]; ext x; simp [S', cylinder, Finset.restrict_def, Finset.restrict₂_def]
      let T : Set (∀ j : Jn, α j.1.1) := embedPiEquiv α emb Jn ⁻¹' S'
      have hT_meas : MeasurableSet T := hS'_meas.preimage (embedPiEquiv α emb Jn).measurable
      have hBn_cyl : B n = cylinder Jn T := by
        ext y; simp only [B, hA_eq', Set.mem_preimage, mem_cylinder, T]
        have h_eq : (Jn.map emb).restrict (extFun y) = embedPiEquiv α emb Jn (Jn.restrict y) := by
          funext i; obtain ⟨j, rfl⟩ := (Jn.equivMap emb).surjective i
          rw [embedPiEquiv_apply]
          change (if hi : j.1.1 ∈ u then y ⟨j.1.1, hi⟩ else x₀ j.1.1) = y j.1
          rw [dite_eq_left j.1.2]
        exact Iff.of_eq (congrArg (· ∈ S') h_eq)
      refine ⟨?_, hBn_cyl ▸ hT_meas.cylinder⟩
      rw [hBn_cyl, hν.measure_cylinder Jn hT_meas, hA_eq',
        projectiveFamilyContent_cylinder hP hS'_meas]
      dsimp [Q, T]
      rw [comapProjectiveFamily_apply emb P Jn hT_meas]
      congr 1; ext z; simp [T]
    simp_rw [← fun n ↦ (hB_eq n).1]
    have hlim := tendsto_measure_iInter_atTop (μ := ν)
      (fun n ↦ (hB_eq n).2.nullMeasurableSet) hB_anti ⟨0, measure_ne_top ν _⟩
    rwa [hB_inter, measure_empty] at hlim

/-- **Continuity at `∅` of `projectiveFamilyContent`**: for any projective family `P` of finite
measures on standard Borel coordinate spaces indexed by an arbitrary type `ι`, the content of any
antitone sequence of measurable cylinders with empty intersection converges to `0`. -/
theorem projectiveFamilyContent_tendsto_zero
    {ι : Type*} {α : ι → Type*} [∀ i, MeasurableSpace (α i)] [∀ i, StandardBorelSpace (α i)]
    {P : ∀ J : Finset ι, Measure (∀ j : J, α j)} [∀ J, IsFiniteMeasure (P J)]
    (hP : IsProjectiveMeasureFamily P)
    {A : ℕ → Set (∀ i, α i)} (hA : ∀ n, A n ∈ measurableCylinders α)
    (hanti : Antitone A) (hinter : (⋂ n, A n) = ∅) :
    Tendsto (fun n ↦ projectiveFamilyContent hP (A n)) atTop (𝓝 0) := by
  let c : ℝ≥0∞ := P ∅ univ
  rcases eq_or_ne c 0 with hc0 | hc0
  · have h0 : ∀ n, projectiveFamilyContent hP (A n) = 0 := fun n ↦ by
      obtain ⟨I, S, hS, hAn⟩ := (mem_measurableCylinders _).mp (hA n)
      rw [hAn, projectiveFamilyContent_cylinder hP hS]
      exact measure_mono_null (subset_univ S) (by rw [hP.measure_univ_eq I ∅]; exact hc0)
    simp [h0]
  · have hc_top : c ≠ ∞ := measure_ne_top (P ∅) univ
    let P' : ∀ J : Finset ι, Measure (∀ j : J, α j) := fun J ↦ c⁻¹ • P J
    have hP'_prob : ∀ J, IsProbabilityMeasure (P' J) := fun J ↦ ⟨by
      simp only [P', smul_apply, smul_eq_mul, hP.measure_univ_eq J ∅]
      exact ENNReal.inv_mul_cancel hc0 hc_top⟩
    have hP' : IsProjectiveMeasureFamily P' := hP.smul c⁻¹
    have hlim := projectiveFamilyContent_tendsto_zero_of_isProbabilityMeasure hP' hA hanti hinter
    have hrel : ∀ n, projectiveFamilyContent hP (A n) = c * projectiveFamilyContent hP' (A n) := by
      intro n
      obtain ⟨I, S, hS, hAn⟩ := (mem_measurableCylinders _).mp (hA n)
      rw [hAn, projectiveFamilyContent_cylinder hP hS, projectiveFamilyContent_cylinder hP' hS]
      simp only [P', smul_apply, smul_eq_mul, ← mul_assoc,
        ENNReal.mul_inv_cancel hc0 hc_top, one_mul]
    simp_rw [hrel]
    simpa [mul_zero] using ENNReal.Tendsto.const_mul hlim (Or.inr hc_top)

/-- **Countable additivity of `projectiveFamilyContent`** on pairwise disjoint sequences of
measurable cylinders whose union is a measurable cylinder. -/
theorem projectiveFamilyContent_iUnion_eq_tsum
    {ι : Type*} {α : ι → Type*} [∀ i, MeasurableSpace (α i)] [∀ i, StandardBorelSpace (α i)]
    {P : ∀ J : Finset ι, Measure (∀ j : J, α j)} [∀ J, IsFiniteMeasure (P J)]
    (hP : IsProjectiveMeasureFamily P)
    {f : ℕ → Set (∀ i, α i)} (hf : ∀ n, f n ∈ measurableCylinders α)
    (hUf : (⋃ n, f n) ∈ measurableCylinders α) (hdisj : Pairwise (Disjoint on f)) :
    projectiveFamilyContent hP (⋃ n, f n) = ∑' n, projectiveFamilyContent hP (f n) :=
  addContent_iUnion_eq_sum_of_tendsto_zero isSetRing_measurableCylinders
    (projectiveFamilyContent hP) (fun _ _ ↦ projectiveFamilyContent_ne_top hP)
    (fun _ hs hanti hinter ↦ projectiveFamilyContent_tendsto_zero hP hs hanti hinter)
    hf hUf hdisj

/-- **`σ`-subadditivity of `projectiveFamilyContent`** on `measurableCylinders α` for any finite
projective measure family over standard Borel coordinate spaces. -/
theorem isSigmaSubadditive_projectiveFamilyContent
    {ι : Type*} {α : ι → Type*} [∀ i, MeasurableSpace (α i)] [∀ i, StandardBorelSpace (α i)]
    {P : ∀ J : Finset ι, Measure (∀ j : J, α j)} [∀ J, IsFiniteMeasure (P J)]
    (hP : IsProjectiveMeasureFamily P) :
    (projectiveFamilyContent hP).IsSigmaSubadditive :=
  isSigmaSubadditive_of_addContent_iUnion_eq_tsum isSetRing_measurableCylinders
    fun _ hf hUf hdisj ↦ projectiveFamilyContent_iUnion_eq_tsum hP hf hUf hdisj

end ProjectiveContentSigmaAdditivity

end MeasureTheory
