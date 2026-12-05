module

public import PaperLib.Probability.StochasticProcess.ProjectiveLimit.Basic
public import Mathlib.Probability.ProductMeasure

/-!
# Kolmogorov's Projective Extension Theorem and Functoriality

This module proves Kolmogorov's projective extension theorem for finite and probability measure
families over arbitrary index sets, first under compact inner regularity of finite-dimensional
marginals and then on standard Borel coordinate spaces, and establishes functoriality of the
canonical projective limit under coordinate embeddings, subset restrictions, and independent
products:

1. **Inner-Regular Projective Limits**: Carathéodory extension
   `MeasureTheory.projectiveLimitOfInnerRegularWRT` and
   `MeasureTheory.projectiveLimitOfInnerRegular` with uniqueness, cylinder evaluations, and
   finite/probability measure instances.
2. **Standard Borel Kolmogorov Extension and Functoriality**: canonical projective limit
   `MeasureTheory.projectiveLimitExtension P hP` on `∀ i, α i`, uniqueness
   (`MeasureTheory.existsUnique_isProjectiveLimit`,
   `MeasureTheory.projectiveLimit_eq_of_isProjectiveLimit`), coordinate pullback
   (`MeasureTheory.map_piComap_projectiveLimit`), subset restriction
   (`MeasureTheory.map_domRestrict_projectiveLimit`), and compatibility with independent product
   measures (`MeasureTheory.projectiveLimit_pi`).

## Main declarations

* `MeasureTheory.projectiveLimitOfInnerRegularWRT`,
  `MeasureTheory.projectiveLimitOfInnerRegularWRT_def`,
  `MeasureTheory.isProjectiveLimit_projectiveLimitOfInnerRegularWRT`,
  `MeasureTheory.existsUnique_isProjectiveLimit_of_innerRegularWRT`.
* `MeasureTheory.projectiveLimitOfInnerRegular`,
  `MeasureTheory.projectiveLimitOfInnerRegular_def`,
  `MeasureTheory.isProjectiveLimit_projectiveLimitOfInnerRegular`,
  `MeasureTheory.projectiveLimitOfInnerRegular_cylinder`,
  `MeasureTheory.projectiveLimitOfInnerRegular_univ`,
  `MeasureTheory.existsUnique_isProjectiveLimit_of_innerRegular`.
* `MeasureTheory.projectiveLimitExtension`, `MeasureTheory.projectiveLimit_def`,
  `MeasureTheory.isProjectiveLimit_projectiveLimit_extension`,
  `MeasureTheory.projectiveLimit_cylinder`, `MeasureTheory.map_restrict_projectiveLimit`,
  `MeasureTheory.projectiveLimit_univ`, `MeasureTheory.exists_isProjectiveLimit`,
  `MeasureTheory.existsUnique_isProjectiveLimit`,
  `MeasureTheory.projectiveLimit_eq_of_isProjectiveLimit`,
  `MeasureTheory.map_piComap_projectiveLimit`, `MeasureTheory.map_domRestrict_projectiveLimit`,
  `MeasureTheory.projectiveLimit_pi`.
-/

@[expose] public section

open Finset MeasureTheory Set

namespace MeasureTheory

/-! ### Kolmogorov's extension theorem and functoriality on arbitrary index sets -/

section InnerRegularProjectiveLimit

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

/-- **Kolmogorov's projective limit measure under closed-compact inner regularity**: extends any
projective family `P` of finite measures whose finite-dimensional marginals are inner regular with
respect to measurable closed compact sets to a measure on `∀ i, α i`. -/
noncomputable def projectiveLimitOfInnerRegularWRT {ι : Type*} {α : ι → Type*}
    [∀ i, TopologicalSpace (α i)] [∀ i, MeasurableSpace (α i)]
    (P : ∀ J : Finset ι, Measure (∀ j : J, α j)) [∀ J, IsFiniteMeasure (P J)]
    (hP : IsProjectiveMeasureFamily P)
    (hreg : ∀ J : Finset ι, (P J).InnerRegularWRT
      (fun K ↦ IsCompact K ∧ IsClosed K ∧ MeasurableSet K) MeasurableSet) :
    Measure (∀ i, α i) :=
  (projectiveFamilyContent hP).measure isSetSemiring_measurableCylinders
    generateFrom_measurableCylinders.ge
    (isSigmaSubadditive_projectiveFamilyContent_of_innerRegularWRT hP hreg)

/-- Unfolded Carathéodory definition of `projectiveLimitOfInnerRegularWRT`. -/
theorem projectiveLimitOfInnerRegularWRT_def {ι : Type*} {α : ι → Type*}
    [∀ i, TopologicalSpace (α i)] [∀ i, MeasurableSpace (α i)]
    (P : ∀ J : Finset ι, Measure (∀ j : J, α j)) [∀ J, IsFiniteMeasure (P J)]
    (hP : IsProjectiveMeasureFamily P)
    (hreg : ∀ J : Finset ι, (P J).InnerRegularWRT
      (fun K ↦ IsCompact K ∧ IsClosed K ∧ MeasurableSet K) MeasurableSet) :
    projectiveLimitOfInnerRegularWRT P hP hreg =
      (projectiveFamilyContent hP).measure isSetSemiring_measurableCylinders
        generateFrom_measurableCylinders.ge
        (isSigmaSubadditive_projectiveFamilyContent_of_innerRegularWRT hP hreg) := rfl

/-- `projectiveLimitOfInnerRegularWRT P hP hreg` is a projective limit of `P`. -/
theorem isProjectiveLimit_projectiveLimitOfInnerRegularWRT {ι : Type*} {α : ι → Type*}
    [∀ i, TopologicalSpace (α i)] [∀ i, MeasurableSpace (α i)]
    (P : ∀ J : Finset ι, Measure (∀ j : J, α j)) [∀ J, IsFiniteMeasure (P J)]
    (hP : IsProjectiveMeasureFamily P)
    (hreg : ∀ J : Finset ι, (P J).InnerRegularWRT
      (fun K ↦ IsCompact K ∧ IsClosed K ∧ MeasurableSet K) MeasurableSet) :
    IsProjectiveLimit (projectiveLimitOfInnerRegularWRT P hP hreg) P := fun I ↦ by
  ext S hS
  rw [Measure.map_apply (Finset.measurable_restrict I) hS, ← cylinder,
    projectiveLimitOfInnerRegularWRT,
    AddContent.measure_eq _ _ generateFrom_measurableCylinders.symm _
      (cylinder_mem_measurableCylinders I S hS),
    projectiveFamilyContent_cylinder hP hS]

/-- Existence and uniqueness (`∃!`) of the projective limit under closed-compact inner
regularity of finite-dimensional marginals. -/
theorem existsUnique_isProjectiveLimit_of_innerRegularWRT {ι : Type*} {α : ι → Type*}
    [∀ i, TopologicalSpace (α i)] [∀ i, MeasurableSpace (α i)]
    (P : ∀ J : Finset ι, Measure (∀ j : J, α j)) [∀ J, IsFiniteMeasure (P J)]
    (hP : IsProjectiveMeasureFamily P)
    (hreg : ∀ J : Finset ι, (P J).InnerRegularWRT
      (fun K ↦ IsCompact K ∧ IsClosed K ∧ MeasurableSet K) MeasurableSet) :
    ∃! μ : Measure (∀ i, α i), IsProjectiveLimit μ P :=
  ⟨projectiveLimitOfInnerRegularWRT P hP hreg,
    isProjectiveLimit_projectiveLimitOfInnerRegularWRT P hP hreg,
    fun _ hμ ↦ hμ.unique (isProjectiveLimit_projectiveLimitOfInnerRegularWRT P hP hreg)⟩

/-- **Kolmogorov's projective limit measure on Hausdorff coordinate spaces** when every
finite-dimensional marginal satisfies `InnerRegularCompactLTTop`. -/
noncomputable def projectiveLimitOfInnerRegular {ι : Type*} {α : ι → Type*}
    [∀ i, TopologicalSpace (α i)] [∀ i, T2Space (α i)] [∀ i, MeasurableSpace (α i)]
    (P : ∀ J : Finset ι, Measure (∀ j : J, α j)) [∀ J, IsFiniteMeasure (P J)]
    [∀ J : Finset ι, OpensMeasurableSpace (∀ j : J, α j.1)] [∀ J, (P J).InnerRegularCompactLTTop]
    (hP : IsProjectiveMeasureFamily P) : Measure (∀ i, α i) :=
  projectiveLimitOfInnerRegularWRT P hP (by exact innerRegularWRT_of_innerRegularCompactLTTop P)

/-- Unfolded Carathéodory definition of `projectiveLimitOfInnerRegular`. -/
theorem projectiveLimitOfInnerRegular_def {ι : Type*} {α : ι → Type*}
    [∀ i, TopologicalSpace (α i)] [∀ i, T2Space (α i)] [∀ i, MeasurableSpace (α i)]
    (P : ∀ J : Finset ι, Measure (∀ j : J, α j)) [∀ J, IsFiniteMeasure (P J)]
    [∀ J : Finset ι, OpensMeasurableSpace (∀ j : J, α j.1)] [∀ J, (P J).InnerRegularCompactLTTop]
    (hP : IsProjectiveMeasureFamily P) :
    projectiveLimitOfInnerRegular P hP =
      (projectiveFamilyContent hP).measure isSetSemiring_measurableCylinders
        generateFrom_measurableCylinders.ge
        (isSigmaSubadditive_projectiveFamilyContent_of_innerRegular hP) := rfl

/-- **Kolmogorov's Extension Theorem on Hausdorff Spaces with Compact-Inner-Regular Marginals**:
`projectiveLimitOfInnerRegular P hP` is a projective limit of `P`. -/
theorem isProjectiveLimit_projectiveLimitOfInnerRegular {ι : Type*} {α : ι → Type*}
    [∀ i, TopologicalSpace (α i)] [∀ i, T2Space (α i)] [∀ i, MeasurableSpace (α i)]
    (P : ∀ J : Finset ι, Measure (∀ j : J, α j)) [∀ J, IsFiniteMeasure (P J)]
    [∀ J : Finset ι, OpensMeasurableSpace (∀ j : J, α j.1)] [∀ J, (P J).InnerRegularCompactLTTop]
    (hP : IsProjectiveMeasureFamily P) :
    IsProjectiveLimit (projectiveLimitOfInnerRegular P hP) P :=
  isProjectiveLimit_projectiveLimitOfInnerRegularWRT P hP
    (innerRegularWRT_of_innerRegularCompactLTTop P)

/-- Evaluation of `projectiveLimitOfInnerRegular P hP` on a measurable cylinder `cylinder I S`. -/
@[simp, grind =]
theorem projectiveLimitOfInnerRegular_cylinder {ι : Type*} {α : ι → Type*}
    [∀ i, TopologicalSpace (α i)] [∀ i, T2Space (α i)] [∀ i, MeasurableSpace (α i)]
    (P : ∀ J : Finset ι, Measure (∀ j : J, α j)) [∀ J, IsFiniteMeasure (P J)]
    [∀ J : Finset ι, OpensMeasurableSpace (∀ j : J, α j.1)] [∀ J, (P J).InnerRegularCompactLTTop]
    (hP : IsProjectiveMeasureFamily P) (I : Finset ι) {S : Set (∀ i : I, α i)}
    (hS : MeasurableSet S) :
    projectiveLimitOfInnerRegular P hP (cylinder I S) = P I S :=
  (isProjectiveLimit_projectiveLimitOfInnerRegular P hP).measure_cylinder I hS

/-- Total mass of `projectiveLimitOfInnerRegular P hP` equals `P ∅ univ`. -/
@[simp, grind =]
theorem projectiveLimitOfInnerRegular_univ {ι : Type*} {α : ι → Type*}
    [∀ i, TopologicalSpace (α i)] [∀ i, T2Space (α i)] [∀ i, MeasurableSpace (α i)]
    (P : ∀ J : Finset ι, Measure (∀ j : J, α j)) [∀ J, IsFiniteMeasure (P J)]
    [∀ J : Finset ι, OpensMeasurableSpace (∀ j : J, α j.1)] [∀ J, (P J).InnerRegularCompactLTTop]
    (hP : IsProjectiveMeasureFamily P) :
    projectiveLimitOfInnerRegular P hP univ = P ∅ univ :=
  (isProjectiveLimit_projectiveLimitOfInnerRegular P hP).measure_univ_eq ∅

/-- `projectiveLimitOfInnerRegular P hP` is a finite measure. -/
instance instIsFiniteMeasureProjectiveLimitOfInnerRegular {ι : Type*} {α : ι → Type*}
    [∀ i, TopologicalSpace (α i)] [∀ i, T2Space (α i)] [∀ i, MeasurableSpace (α i)]
    (P : ∀ J : Finset ι, Measure (∀ j : J, α j)) [∀ J, IsFiniteMeasure (P J)]
    [∀ J : Finset ι, OpensMeasurableSpace (∀ j : J, α j.1)] [∀ J, (P J).InnerRegularCompactLTTop]
    (hP : IsProjectiveMeasureFamily P) :
    IsFiniteMeasure (projectiveLimitOfInnerRegular P hP) :=
  (isProjectiveLimit_projectiveLimitOfInnerRegular P hP).isFiniteMeasure

/-- `projectiveLimitOfInnerRegular P hP` is a probability measure when each marginal is a
probability measure. -/
instance instIsProbabilityMeasureProjectiveLimitOfInnerRegular {ι : Type*} {α : ι → Type*}
    [∀ i, TopologicalSpace (α i)] [∀ i, T2Space (α i)] [∀ i, MeasurableSpace (α i)]
    (P : ∀ J : Finset ι, Measure (∀ j : J, α j)) [∀ J, IsProbabilityMeasure (P J)]
    [∀ J : Finset ι, OpensMeasurableSpace (∀ j : J, α j.1)] [∀ J, (P J).InnerRegularCompactLTTop]
    (hP : IsProjectiveMeasureFamily P) :
    IsProbabilityMeasure (projectiveLimitOfInnerRegular P hP) :=
  (isProjectiveLimit_projectiveLimitOfInnerRegular P hP).isProbabilityMeasure

/-- Existence and uniqueness (`∃!`) of the projective limit on Hausdorff coordinate spaces with
compact-inner-regular finite-dimensional marginals. -/
theorem existsUnique_isProjectiveLimit_of_innerRegular {ι : Type*} {α : ι → Type*}
    [∀ i, TopologicalSpace (α i)] [∀ i, T2Space (α i)] [∀ i, MeasurableSpace (α i)]
    (P : ∀ J : Finset ι, Measure (∀ j : J, α j)) [∀ J, IsFiniteMeasure (P J)]
    [∀ J : Finset ι, OpensMeasurableSpace (∀ j : J, α j.1)] [∀ J, (P J).InnerRegularCompactLTTop]
    (hP : IsProjectiveMeasureFamily P) :
    ∃! μ : Measure (∀ i, α i), IsProjectiveLimit μ P :=
  existsUnique_isProjectiveLimit_of_innerRegularWRT P hP
    (innerRegularWRT_of_innerRegularCompactLTTop P)

end InnerRegularProjectiveLimit

section ProjectiveLimit

variable {ι : Type*} {α : ι → Type*} [∀ i, MeasurableSpace (α i)] [∀ i, StandardBorelSpace (α i)]

/-- **Kolmogorov's projective limit measure** on `∀ i, α i` for a projective family `P` of finite
measures on standard Borel spaces `α i` indexed by an arbitrary type `ι`. -/
noncomputable def projectiveLimitExtension (P : ∀ J : Finset ι, Measure (∀ j : J, α j))
    [∀ J, IsFiniteMeasure (P J)] (hP : IsProjectiveMeasureFamily P) : Measure (∀ i, α i) :=
  (projectiveFamilyContent hP).measure isSetSemiring_measurableCylinders
    generateFrom_measurableCylinders.ge
    (isSigmaSubadditive_projectiveFamilyContent hP)

/-- Explicit Carathéodory extension definition of `projectiveLimitExtension`. -/
theorem projectiveLimit_def (P : ∀ J : Finset ι, Measure (∀ j : J, α j))
    [∀ J, IsFiniteMeasure (P J)] (hP : IsProjectiveMeasureFamily P) :
    projectiveLimitExtension P hP =
      (projectiveFamilyContent hP).measure isSetSemiring_measurableCylinders
        generateFrom_measurableCylinders.ge
        (isSigmaSubadditive_projectiveFamilyContent hP) := rfl

/-- Evaluation of `projectiveLimitExtension P hP` on a measurable cylinder `cylinder I S`. -/
@[simp, grind =]
theorem projectiveLimit_cylinder (P : ∀ J : Finset ι, Measure (∀ j : J, α j))
    [∀ J, IsFiniteMeasure (P J)] (hP : IsProjectiveMeasureFamily P)
    (I : Finset ι) {S : Set (∀ i : I, α i)} (hS : MeasurableSet S) :
    projectiveLimitExtension P hP (cylinder I S) = P I S := by
  rw [projectiveLimitExtension, AddContent.measure_eq _ _ generateFrom_measurableCylinders.symm _
    (cylinder_mem_measurableCylinders I S hS), projectiveFamilyContent_cylinder hP hS]

/-- **Kolmogorov's Extension Theorem**: `projectiveLimitExtension P hP` is a projective limit of
`P`, i.e., pushing `projectiveLimitExtension P hP` forward along `I.restrict` recovers `P I` for
every `I : Finset ι`. -/
theorem isProjectiveLimit_projectiveLimit_extension (P : ∀ J : Finset ι, Measure (∀ j : J, α j))
    [∀ J, IsFiniteMeasure (P J)] (hP : IsProjectiveMeasureFamily P) :
    IsProjectiveLimit (projectiveLimitExtension P hP) P := fun I ↦ by
  ext S hS
  rw [Measure.map_apply (Finset.measurable_restrict I) hS, ← cylinder,
    projectiveLimit_cylinder P hP I hS]

/-- Pushing `projectiveLimitExtension P hP` forward along `I.restrict` recovers `P I`. -/
@[simp, grind =]
theorem map_restrict_projectiveLimit (P : ∀ J : Finset ι, Measure (∀ j : J, α j))
    [∀ J, IsFiniteMeasure (P J)] (hP : IsProjectiveMeasureFamily P) (I : Finset ι) :
    (projectiveLimitExtension P hP).map I.restrict = P I :=
  isProjectiveLimit_projectiveLimit_extension P hP I

/-- Total mass of `projectiveLimitExtension P hP` equals `P ∅ univ`. -/
@[simp, grind =]
theorem projectiveLimit_univ (P : ∀ J : Finset ι, Measure (∀ j : J, α j))
    [∀ J, IsFiniteMeasure (P J)] (hP : IsProjectiveMeasureFamily P) :
    projectiveLimitExtension P hP univ = P ∅ univ :=
  (isProjectiveLimit_projectiveLimit_extension P hP).measure_univ_eq ∅

/-- `projectiveLimitExtension P hP` is a finite measure whenever each `P J` is a finite measure. -/
instance instIsFiniteMeasureProjectiveLimit (P : ∀ J : Finset ι, Measure (∀ j : J, α j))
    [∀ J, IsFiniteMeasure (P J)] (hP : IsProjectiveMeasureFamily P) :
    IsFiniteMeasure (projectiveLimitExtension P hP) :=
  (isProjectiveLimit_projectiveLimit_extension P hP).isFiniteMeasure

/-- `projectiveLimitExtension P hP` is a probability measure when each `P J` is one. -/
instance instIsProbabilityMeasureProjectiveLimit (P : ∀ J : Finset ι, Measure (∀ j : J, α j))
    [∀ J, IsProbabilityMeasure (P J)] (hP : IsProjectiveMeasureFamily P) :
    IsProbabilityMeasure (projectiveLimitExtension P hP) :=
  (isProjectiveLimit_projectiveLimit_extension P hP).isProbabilityMeasure

/-- Uniqueness identification: any measure `μ` satisfying `IsProjectiveLimit μ P` equals
`projectiveLimitExtension P hP`. -/
theorem projectiveLimit_eq_of_isProjectiveLimit {μ : Measure (∀ i, α i)}
    {P : ∀ J : Finset ι, Measure (∀ j : J, α j)} [∀ J, IsFiniteMeasure (P J)]
    (hP : IsProjectiveMeasureFamily P) (hμ : IsProjectiveLimit μ P) :
    μ = projectiveLimitExtension P hP :=
  hμ.unique (isProjectiveLimit_projectiveLimit_extension P hP)

/-- Existential form of Kolmogorov's extension theorem for finite projective measure families on
arbitrary index sets of standard Borel spaces. -/
theorem exists_isProjectiveLimit (P : ∀ J : Finset ι, Measure (∀ j : J, α j))
    [∀ J, IsFiniteMeasure (P J)] (hP : IsProjectiveMeasureFamily P) :
    ∃ μ : Measure (∀ i, α i), IsFiniteMeasure μ ∧ IsProjectiveLimit μ P :=
  ⟨projectiveLimitExtension P hP, inferInstance, isProjectiveLimit_projectiveLimit_extension P hP⟩

/-- Existence and uniqueness (`∃!`) of the projective limit for any projective family of finite
measures on standard Borel coordinate spaces. -/
theorem existsUnique_isProjectiveLimit (P : ∀ J : Finset ι, Measure (∀ j : J, α j))
    [∀ J, IsFiniteMeasure (P J)] (hP : IsProjectiveMeasureFamily P) :
    ∃! μ : Measure (∀ i, α i), IsProjectiveLimit μ P :=
  ⟨projectiveLimitExtension P hP, isProjectiveLimit_projectiveLimit_extension P hP,
    fun _ hμ ↦ projectiveLimit_eq_of_isProjectiveLimit hP hμ⟩

/-- **Functoriality of `projectiveLimitExtension` along coordinate embeddings**: pushing
`projectiveLimitExtension P hP` forward along coordinate precomposition `x ↦ fun k ↦ x (f k)` for
`f : κ ↪ ι` yields the projective limit of `comapProjectiveFamily f P`. -/
theorem map_piComap_projectiveLimit {κ : Type*} (f : κ ↪ ι)
    (P : ∀ J : Finset ι, Measure (∀ j : J, α j)) [∀ J, IsFiniteMeasure (P J)]
    (hP : IsProjectiveMeasureFamily P) :
    (projectiveLimitExtension P hP).map (fun x : ∀ i, α i ↦ fun k : κ ↦ x (f k)) =
      projectiveLimitExtension (comapProjectiveFamily f P)
        (isProjectiveMeasureFamily_comap f hP) := by
  refine projectiveLimit_eq_of_isProjectiveLimit (isProjectiveMeasureFamily_comap f hP) fun J ↦ ?_
  have hm1 : Measurable (fun x : ∀ i, α i ↦ fun k : κ ↦ x (f k)) :=
    Measurable.of_eval fun k ↦ measurable_pi_apply (f k)
  rw [Measure.map_map (Finset.measurable_restrict J) hm1, comapProjectiveFamily_def,
    ← map_restrict_projectiveLimit P hP (J.map f),
    Measure.map_map (embedPiEquiv α f J).symm.measurable (Finset.measurable_restrict (J.map f))]
  congr 1

/-- **Subset restriction of `projectiveLimitExtension`**: pushing `projectiveLimitExtension P hP`
forward along `S.domRestrict` for any subset `S : Set ι` yields the projective limit of the
restricted projective family on `S`. -/
@[simp]
theorem map_domRestrict_projectiveLimit (S : Set ι)
    (P : ∀ J : Finset ι, Measure (∀ j : J, α j)) [∀ J, IsFiniteMeasure (P J)]
    (hP : IsProjectiveMeasureFamily P) :
    (projectiveLimitExtension P hP).map S.domRestrict =
      projectiveLimitExtension (comapProjectiveFamily ⟨Subtype.val, Subtype.val_injective⟩ P)
        (isProjectiveMeasureFamily_comap ⟨Subtype.val, Subtype.val_injective⟩ hP) :=
  map_piComap_projectiveLimit ⟨Subtype.val, Subtype.val_injective⟩ P hP

/-- **Compatibility with independent product measures**: for any family `μ : ∀ i, Measure (α i)` of
probability measures on standard Borel spaces, the projective limit of the finite product measures
`fun I ↦ Measure.pi (fun i : I ↦ μ i)` coincides with `Measure.infinitePi μ`. -/
@[simp]
theorem projectiveLimit_pi (μ : ∀ i, Measure (α i)) [∀ i, IsProbabilityMeasure (μ i)] :
    projectiveLimitExtension (fun I : Finset ι ↦ Measure.pi fun i : I ↦ μ i)
      (isProjectiveMeasureFamily_pi μ) = Measure.infinitePi μ :=
  (projectiveLimit_eq_of_isProjectiveLimit (isProjectiveMeasureFamily_pi μ)
    (Measure.isProjectiveLimit_infinitePi μ)).symm

end ProjectiveLimit

end MeasureTheory
