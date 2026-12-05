module

public import Mathlib.Probability.Distributions.Gaussian.IsGaussianProcess.Basic
public import Mathlib.Probability.Independence.Process.HasIndepIncrements.Basic
public import Mathlib.Probability.Process.Indistinguishable
public import Mathlib.Probability.Process.Kolmogorov
public import Mathlib.Topology.Order.Cadlag
public import TauCeti.Probability.Process.Filtration.AmbientNullAugmentation

import Mathlib.Probability.Process.FiniteDimensionalLaws

/-!
# Modifications, Indistinguishability, and Stochastic Continuity of Stochastic Processes

This module develops modifications (`ProbabilityTheory.IsModification`), path-regularity upgrades
to indistinguishability (`Indistinguishable`), strict counterexamples separating the three-tier
process equivalence hierarchy, and continuity in measure
(`ProbabilityTheory.IsContinuousInMeasureAt`, `ProbabilityTheory.IsContinuousInMeasure`) on general
measure and probability spaces.

## Main declarations

* `ProbabilityTheory.IsModification`: coordinatewise `P`-a.e. equality `∀ t, X t =ᵐ[P] Y t`.
* `ProbabilityTheory.isModificationSetoid`: `Setoid` structure of `IsModification P`.
* `ProbabilityTheory.Indistinguishable.isModification`,
  `ProbabilityTheory.isModification_iff_indistinguishable_of_countable`: bridge between
  `Indistinguishable` (`X ≡ᵐ[P] Y`) and `IsModification`, collapsing on countable index types.
* `ProbabilityTheory.IsModification.map_restrict_eq`, `ProbabilityTheory.IsModification.map_eq`,
  `ProbabilityTheory.IsModification.hasIndepIncrements_iff`,
  `ProbabilityTheory.IsModification.isGaussianProcess_iff`,
  `ProbabilityTheory.IsModification.isAEKolmogorovProcess_iff`: invariance of finite-dimensional
  laws, full path laws, independent increments, Gaussianity, and the a.e. Kolmogorov condition.
* `MeasureTheory.Adapted.of_isModification`, `MeasureTheory.StronglyAdapted.of_isModification`,
  `MeasureTheory.Adapted.ambientNullAugmentation_of_isModification`: adaptedness and strong
  adaptedness transfer across modifications.
* `IsRightContinuous.eq_of_dense_of_isolated_right`,
  `IsLeftContinuous.eq_of_dense_of_isolated_left`: deterministic uniqueness of one-sided continuous
  paths on linear orders.
* `ProbabilityTheory.isModification_iff_indistinguishable_of_continuous`,
  `ProbabilityTheory.isModification_iff_indistinguishable_of_isRightContinuous`,
  `ProbabilityTheory.isModification_iff_indistinguishable_of_isCadlag`,
  `ProbabilityTheory.isModification_iff_indistinguishable_of_isLeftContinuous`,
  `ProbabilityTheory.isModification_iff_indistinguishable_of_isCaglad`: upgrading modifications to
  indistinguishability under path regularity.
* `ProbabilityTheory.exists_isModification_not_indistinguishable`,
  `ProbabilityTheory.exists_forall_finset_map_restrict_eq_not_isModification`: strict separation of
  the three-tier process equivalence hierarchy on `(ℝ, gaussianReal 0 1)`.
* `ProbabilityTheory.IsContinuousInMeasureAt`, `ProbabilityTheory.IsContinuousInMeasure`:
  stochastic continuity at a point and globally on a topological index space.
* `ProbabilityTheory.IsModification.isContinuousInMeasureAt_iff`,
  `ProbabilityTheory.IsModification.isContinuousInMeasure_iff`,
  `ProbabilityTheory.isContinuousInMeasureAt_of_ae_continuousAt`,
  `ProbabilityTheory.IsAEKolmogorovProcess.isContinuousInMeasure`: modification invariance,
  almost-sure continuity criterion, and Kolmogorov moment criterion for continuity in measure.
* `ProbabilityTheory.exists_isContinuousInMeasure_isCadlag_not_ae_continuous`: càdlàg jump process
  continuous in measure everywhere on `ℝ` with no continuous modification.
-/

@[expose] public section

open Filter MeasureTheory Set TopologicalSpace
open scoped ENNReal NNReal Topology

/-! ### Deterministic uniqueness of one-sided continuous functions on linear orders -/

section DeterministicUniqueness

variable {ι E : Type*} [LinearOrder ι] [TopologicalSpace ι] [OrderTopology ι]
  [TopologicalSpace E] [T2Space E]

/-- Two right-continuous maps from a linearly ordered space equipped with the order topology into a
Hausdorff space coincide everywhere whenever they agree on a dense subset `D` and at every point
isolated on the right (`𝓝[>] x = ⊥`). -/
theorem IsRightContinuous.eq_of_dense_of_isolated_right {f g : ι → E}
    (hf : IsRightContinuous f) (hg : IsRightContinuous g)
    {D : Set ι} (hD : Dense D) (hD_eq : EqOn f g D)
    (h_iso : ∀ x, 𝓝[>] x = ⊥ → f x = g x) : f = g := by
  ext x
  by_cases hx : (𝓝[>] x).NeBot
  · have hfreq : ∃ᶠ y in 𝓝[>] x, f y = g y := by
      rw [frequently_iff]
      intro U hU
      obtain ⟨b, hxb⟩ := (frequently_gt_nhds x).exists
      obtain ⟨u, hxu, huU⟩ := (mem_nhdsGT_iff_exists_Ioo_subset' hxb).mp hU
      have hne : (Ioo x u).Nonempty := hx.nonempty_of_mem (Ioo_mem_nhdsGT hxu)
      obtain ⟨y, hyIoo, hyD⟩ := hD.inter_open_nonempty (Ioo x u) isOpen_Ioo hne
      exact ⟨y, huU hyIoo, hD_eq hyD⟩
    exact tendsto_nhds_unique_of_frequently_eq (hf x).tendsto (hg x).tendsto hfreq
  · exact h_iso x (not_neBot.mp hx)

/-- Two left-continuous maps from a linearly ordered space equipped with the order topology into a
Hausdorff space coincide everywhere whenever they agree on a dense subset `D` and at every point
isolated on the left (`𝓝[<] x = ⊥`). -/
theorem IsLeftContinuous.eq_of_dense_of_isolated_left {f g : ι → E}
    (hf : IsLeftContinuous f) (hg : IsLeftContinuous g)
    {D : Set ι} (hD : Dense D) (hD_eq : EqOn f g D)
    (h_iso : ∀ x, 𝓝[<] x = ⊥ → f x = g x) : f = g := by
  ext x
  by_cases hx : (𝓝[<] x).NeBot
  · have hfreq : ∃ᶠ y in 𝓝[<] x, f y = g y := by
      rw [frequently_iff]
      intro U hU
      obtain ⟨b, hbx⟩ := (frequently_lt_nhds x).exists
      obtain ⟨u, hux, huU⟩ := (mem_nhdsLT_iff_exists_Ioo_subset' hbx).mp hU
      have hne : (Ioo u x).Nonempty := hx.nonempty_of_mem (Ioo_mem_nhdsLT hux)
      obtain ⟨y, hyIoo, hyD⟩ := hD.inter_open_nonempty (Ioo u x) isOpen_Ioo hne
      exact ⟨y, huU hyIoo, hD_eq hyD⟩
    exact tendsto_nhds_unique_of_frequently_eq (hf x).tendsto (hg x).tendsto hfreq
  · exact h_iso x (not_neBot.mp hx)

end DeterministicUniqueness

namespace ProbabilityTheory

/-! ### Modifications of stochastic processes -/

section ModificationDef

variable {ι Ω : Type*} {E : ι → Type*} {mΩ : MeasurableSpace Ω}
  {P : Measure Ω} {X Y Z : (t : ι) → Ω → E t}

/-- Two stochastic processes `X` and `Y` are **modifications** (or **versions**) of each other with
respect to a measure `P` if at every fixed index `t`, `X t` and `Y t` agree `P`-almost everywhere.
The fiber `E t` may depend on `t`. -/
def IsModification (P : Measure Ω) (X Y : (t : ι) → Ω → E t) : Prop :=
  ∀ t, X t =ᵐ[P] Y t

/-- Definitional expansion of `IsModification`. -/
theorem isModification_def (P : Measure Ω) (X Y : (t : ι) → Ω → E t) :
    IsModification P X Y = ∀ t, X t =ᵐ[P] Y t :=
  rfl

/-- Equivalence characterization of `IsModification`. -/
@[grind =]
theorem isModification_iff :
    IsModification P X Y ↔ ∀ t, X t =ᵐ[P] Y t :=
  Iff.rfl

namespace IsModification

/-- Reflexivity of `IsModification`. -/
@[refl, simp]
protected theorem refl (P : Measure Ω) (X : (t : ι) → Ω → E t) :
    IsModification P X X :=
  fun _ ↦ EventuallyEq.rfl

/-- Implicit-argument reflexivity of `IsModification`. -/
protected theorem rfl : IsModification P X X :=
  .refl P X

/-- Symmetry of `IsModification`. -/
@[symm]
protected theorem symm (h : IsModification P X Y) : IsModification P Y X :=
  fun t ↦ (h t).symm

/-- Transitivity of `IsModification`. -/
@[trans]
protected theorem trans (h₁ : IsModification P X Y) (h₂ : IsModification P Y Z) :
    IsModification P X Z :=
  fun t ↦ (h₁ t).trans (h₂ t)

/-- Coordinate evaluation of a modification yields `P`-almost-everywhere equality. -/
theorem ae_eq_eval (h : IsModification P X Y) (t : ι) : X t =ᵐ[P] Y t :=
  h t

/-- Modifications are preserved under absolute continuity of measures (`Q ≪ P`). -/
theorem mono_ac {Q : Measure Ω} (h : IsModification P X Y) (hQP : Q ≪ P) :
    IsModification Q X Y :=
  fun t ↦ hQP.ae_eq (h t)

/-- Reindexing or pulling back the parameter domain along any map `κ → ι` preserves
modifications. -/
protected theorem reindex {κ : Type*} (h : IsModification P X Y) (φ : κ → ι) :
    IsModification P (fun k ↦ X (φ k)) (fun k ↦ Y (φ k)) :=
  fun k ↦ h (φ k)

/-- Restricting a process to a subset `s : Set ι` preserves modifications. -/
protected theorem restrict (h : IsModification P X Y) (s : Set ι) :
    IsModification P (fun t : s ↦ X t) (fun t : s ↦ Y t) :=
  h.reindex Subtype.val

/-- Unary coordinatewise composition preserves modifications. -/
protected theorem fun_comp {F : ι → Type*} (h : IsModification P X Y)
    (f : (t : ι) → E t → F t) :
    IsModification P (fun t ω ↦ f t (X t ω)) (fun t ω ↦ f t (Y t ω)) :=
  fun t ↦ (h t).fun_comp (f t)

/-- Binary coordinatewise composition preserves modifications. -/
protected theorem fun_comp₂ {F G : ι → Type*} {Z W : (t : ι) → Ω → F t}
    (h₁ : IsModification P X Y) (h₂ : IsModification P Z W)
    (f : (t : ι) → E t → F t → G t) :
    IsModification P (fun t ω ↦ f t (X t ω) (Z t ω)) (fun t ω ↦ f t (Y t ω) (W t ω)) :=
  fun t ↦ by filter_upwards [h₁ t, h₂ t] with ω hω₁ hω₂ using by rw [hω₁, hω₂]

/-- Coordinatewise pairing preserves modifications. -/
protected theorem prodMk {F : ι → Type*} {Z W : (t : ι) → Ω → F t}
    (h₁ : IsModification P X Y) (h₂ : IsModification P Z W) :
    IsModification P (fun t ω ↦ (X t ω, Z t ω)) (fun t ω ↦ (Y t ω, W t ω)) :=
  h₁.fun_comp₂ h₂ fun _ ↦ Prod.mk

/-- Pointwise inversion preserves modifications. -/
@[to_additive /-- Pointwise negation preserves modifications. -/]
protected theorem inv [∀ t, Inv (E t)] (h : IsModification P X Y) :
    IsModification P X⁻¹ Y⁻¹ :=
  h.fun_comp fun _ ↦ Inv.inv

/-- Pointwise multiplication preserves modifications. -/
@[to_additive /-- Pointwise addition preserves modifications. -/]
protected theorem mul [∀ t, Mul (E t)] {Z W : (t : ι) → Ω → E t}
    (h₁ : IsModification P X Y) (h₂ : IsModification P Z W) :
    IsModification P (X * Z) (Y * W) :=
  h₁.fun_comp₂ h₂ fun _ ↦ (· * ·)

/-- Pointwise division preserves modifications. -/
@[to_additive /-- Pointwise subtraction preserves modifications. -/]
protected theorem div [∀ t, Div (E t)] {Z W : (t : ι) → Ω → E t}
    (h₁ : IsModification P X Y) (h₂ : IsModification P Z W) :
    IsModification P (X / Z) (Y / W) :=
  h₁.fun_comp₂ h₂ fun _ ↦ (· / ·)

/-- Pointwise scalar multiplication of two processes preserves modifications. -/
@[to_additive /-- Pointwise vector addition of two processes preserves modifications. -/]
protected theorem smul {F : ι → Type*} {Z W : (t : ι) → Ω → F t}
    [∀ t, SMul (F t) (E t)] (h₁ : IsModification P X Y) (h₂ : IsModification P Z W) :
    IsModification P (fun t ω ↦ Z t ω • X t ω) (fun t ω ↦ W t ω • Y t ω) :=
  h₂.fun_comp₂ h₁ fun _ ↦ (· • ·)

/-- Constant scalar multiplication preserves modifications. -/
@[to_additive /-- Constant vector addition preserves modifications. -/]
protected theorem const_smul {R : Type*} [∀ t, SMul R (E t)] (c : R)
    (h : IsModification P X Y) :
    IsModification P (c • X) (c • Y) :=
  h.fun_comp fun _ ↦ (c • ·)

/-- On any countable subset `D : Set ι`, two modifications agree simultaneously at all `t ∈ D`
outside a single `P`-null set. -/
theorem ae_eqOn_of_countable {F : Type*} {U V : ι → Ω → F}
    (h : IsModification P U V) {D : Set ι} (hD : D.Countable) :
    ∀ᵐ ω ∂P, EqOn (U · ω) (V · ω) D :=
  (ae_ball_iff hD).mpr fun t _ ↦ h t

end IsModification

/-- `IsModification P` is an equivalence relation on dependent stochastic processes. -/
instance instIsEquivIsModification (P : Measure Ω) :
    IsEquiv ((t : ι) → Ω → E t) (IsModification P) where
  refl := IsModification.refl P
  trans _ _ _ := IsModification.trans
  symm _ _ := IsModification.symm

/-- `IsModification P` as a `Setoid` on dependent stochastic processes `(t : ι) → Ω → E t`. -/
def isModificationSetoid (P : Measure Ω) : Setoid ((t : ι) → Ω → E t) where
  r := IsModification P
  iseqv := ⟨IsModification.refl P, IsModification.symm, IsModification.trans⟩

/-- The underlying relation of `isModificationSetoid P` is `IsModification P`. -/
@[simp]
theorem isModificationSetoid_r_iff :
    (isModificationSetoid P).r X Y ↔ IsModification P X Y :=
  Iff.rfl

end ModificationDef

/-! ### Bridges to indistinguishability, finite-dimensional laws, and process classes -/

section HomogeneousBridges

variable {ι Ω E : Type*} {mΩ : MeasurableSpace Ω} {P : Measure Ω} {X Y : ι → Ω → E}

/-- Indistinguishable processes are modifications of each other. -/
theorem Indistinguishable.isModification (h : X ≡ᵐ[P] Y) : IsModification P X Y :=
  h.ae_eq_eval

/-- Over a countable index type, modification and indistinguishability are equivalent. -/
theorem isModification_iff_indistinguishable_of_countable [Countable ι] :
    IsModification P X Y ↔ X ≡ᵐ[P] Y :=
  ⟨fun h ↦ ae_all_iff.mpr h, Indistinguishable.isModification⟩

/-- Over a countable index type, any modification upgrades to indistinguishability. -/
theorem IsModification.indistinguishable_of_countable [Countable ι]
    (h : IsModification P X Y) : X ≡ᵐ[P] Y :=
  isModification_iff_indistinguishable_of_countable.mp h

end HomogeneousBridges

section DistributionalInvariance

variable {ι Ω : Type*} {E : ι → Type*} {mΩ : MeasurableSpace Ω}
  [∀ t, MeasurableSpace (E t)] {P : Measure Ω} {X Y : (t : ι) → Ω → E t}

/-- Modifications have identical one-dimensional marginal pushforward laws at every index `t`. -/
theorem IsModification.map_eval_eq (h : IsModification P X Y) (t : ι) :
    P.map (X t) = P.map (Y t) :=
  Measure.map_congr (h t)

/-- Modifications have identically distributed one-dimensional marginals whenever `X t` is
`P`-almost everywhere measurable. -/
theorem IsModification.identDistrib_eval (h : IsModification P X Y) {t : ι}
    (hX : AEMeasurable (X t) P) :
    IdentDistrib (X t) (Y t) P P :=
  IdentDistrib.of_ae_eq hX (h t)

/-- Modifications have identical finite-dimensional distributions on every `I : Finset ι`. -/
theorem IsModification.map_restrict_eq (h : IsModification P X Y) (I : Finset ι) :
    P.map (fun ω ↦ I.restrict (X · ω)) = P.map (fun ω ↦ I.restrict (Y · ω)) :=
  map_restrict_eq_of_forall_ae_eq h I

/-- Indistinguishable processes have identical finite-dimensional distributions on every
`I : Finset ι`. -/
theorem Indistinguishable.map_restrict_eq {F : Type*} [MeasurableSpace F]
    {U V : ι → Ω → F} (h : U ≡ᵐ[P] V) (I : Finset ι) :
    P.map (fun ω ↦ I.restrict (U · ω)) = P.map (fun ω ↦ I.restrict (V · ω)) :=
  h.isModification.map_restrict_eq I

/-- Under a finite measure `P`, `P`-a.e. measurable modifications have identical full path laws on
the product space `(t : ι) → E t`. -/
theorem IsModification.map_eq [IsFiniteMeasure P]
    (hX : AEMeasurable (fun ω ↦ (X · ω)) P) (hY : AEMeasurable (fun ω ↦ (Y · ω)) P)
    (h : IsModification P X Y) :
    P.map (fun ω ↦ (X · ω)) = P.map (fun ω ↦ (Y · ω)) :=
  map_eq_of_forall_ae_eq hX hY h

/-- Independent increments are preserved under modifications. -/
theorem IsModification.hasIndepIncrements {F : Type*} [Preorder ι] [MeasurableSpace F] [Sub F]
    {U V : ι → Ω → F} (hU : HasIndepIncrements U P) (h : IsModification P U V) :
    HasIndepIncrements V P := by
  intro n t ht
  refine (hU n t ht).congr fun i ↦ ?_
  filter_upwards [h (t i.succ), h (t i.castSucc)] with ω h₁ h₂ using by rw [h₁, h₂]

/-- Equivalence of `HasIndepIncrements` across modifications. -/
theorem IsModification.hasIndepIncrements_iff {F : Type*} [Preorder ι] [MeasurableSpace F] [Sub F]
    {U V : ι → Ω → F} (h : IsModification P U V) :
    HasIndepIncrements U P ↔ HasIndepIncrements V P :=
  ⟨fun hU ↦ h.hasIndepIncrements hU, fun hV ↦ h.symm.hasIndepIncrements hV⟩

/-- Gaussianity of a stochastic process is preserved under modifications. -/
theorem IsModification.isGaussianProcess {F : Type*} [MeasurableSpace F] [TopologicalSpace F]
    [AddCommMonoid F] [Module ℝ F] {U V : ι → Ω → F}
    (hU : IsGaussianProcess U P) (h : IsModification P U V) :
    IsGaussianProcess V P :=
  hU.congr h

/-- Equivalence of `IsGaussianProcess` across modifications. -/
theorem IsModification.isGaussianProcess_iff {F : Type*} [MeasurableSpace F] [TopologicalSpace F]
    [AddCommMonoid F] [Module ℝ F] {U V : ι → Ω → F} (h : IsModification P U V) :
    IsGaussianProcess U P ↔ IsGaussianProcess V P :=
  ⟨fun hU ↦ h.isGaussianProcess hU, fun hV ↦ h.symm.isGaussianProcess hV⟩

/-- `IsAEKolmogorovProcess` is characterized directly as admitting a modification satisfying
`IsKolmogorovProcess`. -/
theorem isAEKolmogorovProcess_iff_exists_isModification {T F : Type*} [PseudoEMetricSpace T]
    [PseudoEMetricSpace F] {p q : ℝ} {M : ℝ≥0} {U : T → Ω → F} :
    IsAEKolmogorovProcess U P p q M ↔ ∃ W, IsKolmogorovProcess W P p q M ∧ IsModification P U W :=
  Iff.rfl

/-- `IsAEKolmogorovProcess` is invariant under modifications. -/
theorem IsModification.isAEKolmogorovProcess_iff {T F : Type*} [PseudoEMetricSpace T]
    [PseudoEMetricSpace F] {p q : ℝ} {M : ℝ≥0} {U V : T → Ω → F} (h : IsModification P U V) :
    IsAEKolmogorovProcess U P p q M ↔ IsAEKolmogorovProcess V P p q M :=
  ⟨fun hU ↦ hU.congr h, fun hV ↦ hV.congr h.symm⟩

end DistributionalInvariance

end ProbabilityTheory

/-! ### Adaptedness transfer on complete and ambient-null-augmented filtrations -/

namespace MeasureTheory

section FiltrationTransfer

variable {Ω ι : Type*} {m : MeasurableSpace Ω} [Preorder ι]
  {β : ι → Type*} {ℱ : Filtration ι m} {P : Measure Ω}
  {X Y : (i : ι) → Ω → β i}

/-- On a `P`-complete filtration `ℱ`, any `P`-modification of an `ℱ`-adapted process is
`ℱ`-adapted. -/
theorem Adapted.of_isModification [∀ i, MeasurableSpace (β i)] [ℱ.IsComplete P]
    (hX : Adapted ℱ X) (hXY : ProbabilityTheory.IsModification P X Y) :
    Adapted ℱ Y :=
  fun i _ hs ↦ Filtration.IsComplete.measurableSet_of_ae_eq (hX i hs) ((hXY i).symm.preimage _)

/-- Equivalence of `Adapted ℱ` across `P`-modifications when `ℱ` is `P`-complete. -/
theorem Adapted.isModification_iff [∀ i, MeasurableSpace (β i)] [ℱ.IsComplete P]
    (hXY : ProbabilityTheory.IsModification P X Y) :
    Adapted ℱ X ↔ Adapted ℱ Y :=
  ⟨fun hX ↦ hX.of_isModification hXY, fun hY ↦ hY.of_isModification hXY.symm⟩

/-- Without assuming completeness of `ℱ`, any ambient-measurable `P`-modification of an
`ℱ`-adapted process is adapted to `ℱ.ambientNullAugmentation P`. -/
theorem Adapted.ambientNullAugmentation_of_isModification [∀ i, MeasurableSpace (β i)]
    (hX : Adapted ℱ X) (hY : ∀ i, Measurable (Y i))
    (hXY : ProbabilityTheory.IsModification P X Y) :
    Adapted (ℱ.ambientNullAugmentation P) Y :=
  hX.ambientNullAugmentation_of_ae_eq hY hXY

/-- On a `P`-complete filtration `ℱ`, any `P`-modification `Y` of a strongly `ℱ`-adapted process
`X` into pseudo-metrizable fibers is strongly `ℱ`-adapted provided each range `Set.range (Y i)` is
separable. -/
theorem StronglyAdapted.of_isModification_of_isSeparable [∀ i, TopologicalSpace (β i)]
    [∀ i, PseudoMetrizableSpace (β i)] [ℱ.IsComplete P]
    (hX : StronglyAdapted ℱ X) (hY : ∀ i, IsSeparable (Set.range (Y i)))
    (hXY : ProbabilityTheory.IsModification P X Y) :
    StronglyAdapted ℱ Y := by
  intro i
  let : MeasurableSpace Ω := ℱ i
  let : MeasurableSpace (β i) := borel (β i)
  have : BorelSpace (β i) := ⟨rfl⟩
  have hXm : Measurable[ℱ i] (X i) := (hX i).measurable
  rw [stronglyMeasurable_iff_measurable_separable]
  exact ⟨fun s hs ↦ Filtration.IsComplete.measurableSet_of_ae_eq (hXm hs)
    ((hXY i).symm.preimage s), hY i⟩

/-- On a `P`-complete filtration `ℱ`, any `P`-modification of a strongly `ℱ`-adapted process
valued in second-countable pseudo-metrizable fibers is strongly `ℱ`-adapted. -/
theorem StronglyAdapted.of_isModification [∀ i, TopologicalSpace (β i)]
    [∀ i, PseudoMetrizableSpace (β i)] [∀ i, SecondCountableTopology (β i)] [ℱ.IsComplete P]
    (hX : StronglyAdapted ℱ X) (hXY : ProbabilityTheory.IsModification P X Y) :
    StronglyAdapted ℱ Y :=
  hX.of_isModification_of_isSeparable (fun _ ↦ IsSeparable.of_separableSpace _) hXY

end FiltrationTransfer

end MeasureTheory

namespace ProbabilityTheory

/-! ### Upgrading modification to indistinguishability via path regularity -/

section ContinuousPathRegularity

variable {ι Ω E : Type*} {mΩ : MeasurableSpace Ω} {P : Measure Ω}
  [TopologicalSpace ι] [SeparableSpace ι] [TopologicalSpace E] [T2Space E]
  {X Y : ι → Ω → E}

/-- If `ι` is a separable topological space, `E` is Hausdorff, and both `X` and `Y` have `P`-almost
surely continuous sample paths, then `IsModification P X Y` upgrades to `X ≡ᵐ[P] Y`. -/
theorem IsModification.indistinguishable_of_continuous (h : IsModification P X Y)
    (hX : ∀ᵐ ω ∂P, Continuous (X · ω)) (hY : ∀ᵐ ω ∂P, Continuous (Y · ω)) :
    X ≡ᵐ[P] Y := by
  obtain ⟨D, hDc, hDd⟩ := TopologicalSpace.exists_countable_dense ι
  filter_upwards [h.ae_eqOn_of_countable hDc, hX, hY] with ω hD_eq hXc hYc
  exact congr_fun (Continuous.ext_on hDd hXc hYc hD_eq)

/-- On a separable time space into a Hausdorff state space, modification and indistinguishability
coincide for processes with `P`-almost surely continuous sample paths. -/
theorem isModification_iff_indistinguishable_of_continuous
    (hX : ∀ᵐ ω ∂P, Continuous (X · ω)) (hY : ∀ᵐ ω ∂P, Continuous (Y · ω)) :
    IsModification P X Y ↔ X ≡ᵐ[P] Y :=
  ⟨fun h ↦ h.indistinguishable_of_continuous hX hY, Indistinguishable.isModification⟩

end ContinuousPathRegularity

section OrderedPathRegularity

variable {ι Ω E : Type*} [LinearOrder ι] [TopologicalSpace ι] [OrderTopology ι]
  [SecondCountableTopology ι] {mΩ : MeasurableSpace Ω} {P : Measure Ω}
  [TopologicalSpace E] [T2Space E] {X Y : ι → Ω → E}

/-- On a second-countable linearly ordered time domain equipped with its order topology and a
Hausdorff state space `E`, any modification between two `P`-almost surely right-continuous
processes upgrades to `X ≡ᵐ[P] Y`. -/
theorem IsModification.indistinguishable_of_isRightContinuous (h : IsModification P X Y)
    (hX : ∀ᵐ ω ∂P, IsRightContinuous (X · ω)) (hY : ∀ᵐ ω ∂P, IsRightContinuous (Y · ω)) :
    X ≡ᵐ[P] Y := by
  obtain ⟨D, hDc, hDd⟩ := TopologicalSpace.exists_countable_dense ι
  have hRc : {x : ι | 𝓝[>] x = ⊥}.Countable := countable_setOfPred_isolated_right
  filter_upwards [h.ae_eqOn_of_countable hDc, h.ae_eqOn_of_countable hRc, hX, hY]
    with ω hD_eq hR_eq hXr hYr
  exact congr_fun (hXr.eq_of_dense_of_isolated_right hYr hDd hD_eq fun x hx ↦ hR_eq hx)

/-- Equivalence between modification and indistinguishability for `P`-almost surely
right-continuous processes on a second-countable linearly ordered time domain. -/
theorem isModification_iff_indistinguishable_of_isRightContinuous
    (hX : ∀ᵐ ω ∂P, IsRightContinuous (X · ω)) (hY : ∀ᵐ ω ∂P, IsRightContinuous (Y · ω)) :
    IsModification P X Y ↔ X ≡ᵐ[P] Y :=
  ⟨fun h ↦ h.indistinguishable_of_isRightContinuous hX hY, Indistinguishable.isModification⟩

/-- On a second-countable linearly ordered time domain, any modification between two `P`-almost
surely càdlàg processes into a Hausdorff space upgrades to `X ≡ᵐ[P] Y`. -/
theorem IsModification.indistinguishable_of_isCadlag (h : IsModification P X Y)
    (hX : ∀ᵐ ω ∂P, IsCadlag (X · ω)) (hY : ∀ᵐ ω ∂P, IsCadlag (Y · ω)) :
    X ≡ᵐ[P] Y :=
  h.indistinguishable_of_isRightContinuous (hX.mono fun _ hω ↦ hω.isRightContinuous)
    (hY.mono fun _ hω ↦ hω.isRightContinuous)

/-- Equivalence between modification and indistinguishability for `P`-almost surely càdlàg
processes on a second-countable linearly ordered time domain. -/
theorem isModification_iff_indistinguishable_of_isCadlag
    (hX : ∀ᵐ ω ∂P, IsCadlag (X · ω)) (hY : ∀ᵐ ω ∂P, IsCadlag (Y · ω)) :
    IsModification P X Y ↔ X ≡ᵐ[P] Y :=
  ⟨fun h ↦ h.indistinguishable_of_isCadlag hX hY, Indistinguishable.isModification⟩

/-- On a second-countable linearly ordered time domain equipped with its order topology and a
Hausdorff state space `E`, any modification between two `P`-almost surely left-continuous processes
upgrades to `X ≡ᵐ[P] Y`. -/
theorem IsModification.indistinguishable_of_isLeftContinuous (h : IsModification P X Y)
    (hX : ∀ᵐ ω ∂P, IsLeftContinuous (X · ω)) (hY : ∀ᵐ ω ∂P, IsLeftContinuous (Y · ω)) :
    X ≡ᵐ[P] Y := by
  obtain ⟨D, hDc, hDd⟩ := TopologicalSpace.exists_countable_dense ι
  have hLc : {x : ι | 𝓝[<] x = ⊥}.Countable := countable_setOfPred_isolated_left
  filter_upwards [h.ae_eqOn_of_countable hDc, h.ae_eqOn_of_countable hLc, hX, hY]
    with ω hD_eq hL_eq hXl hYl
  exact congr_fun (hXl.eq_of_dense_of_isolated_left hYl hDd hD_eq fun x hx ↦ hL_eq hx)

/-- Equivalence between modification and indistinguishability for `P`-almost surely
left-continuous processes on a second-countable linearly ordered time domain. -/
theorem isModification_iff_indistinguishable_of_isLeftContinuous
    (hX : ∀ᵐ ω ∂P, IsLeftContinuous (X · ω)) (hY : ∀ᵐ ω ∂P, IsLeftContinuous (Y · ω)) :
    IsModification P X Y ↔ X ≡ᵐ[P] Y :=
  ⟨fun h ↦ h.indistinguishable_of_isLeftContinuous hX hY, Indistinguishable.isModification⟩

/-- On a second-countable linearly ordered time domain, any modification between two `P`-almost
surely càglàd processes into a Hausdorff space upgrades to `X ≡ᵐ[P] Y`. -/
theorem IsModification.indistinguishable_of_isCaglad (h : IsModification P X Y)
    (hX : ∀ᵐ ω ∂P, IsCaglad (X · ω)) (hY : ∀ᵐ ω ∂P, IsCaglad (Y · ω)) :
    X ≡ᵐ[P] Y :=
  h.indistinguishable_of_isLeftContinuous (hX.mono fun _ hω ↦ hω.isLeftContinuous)
    (hY.mono fun _ hω ↦ hω.isLeftContinuous)

/-- Equivalence between modification and indistinguishability for `P`-almost surely càglàd
processes on a second-countable linearly ordered time domain. -/
theorem isModification_iff_indistinguishable_of_isCaglad
    (hX : ∀ᵐ ω ∂P, IsCaglad (X · ω)) (hY : ∀ᵐ ω ∂P, IsCaglad (Y · ω)) :
    IsModification P X Y ↔ X ≡ᵐ[P] Y :=
  ⟨fun h ↦ h.indistinguishable_of_isCaglad hX hY, Indistinguishable.isModification⟩

end OrderedPathRegularity

/-! ### Continuity in measure (stochastic continuity) -/

section StochasticContinuity

variable {ι Ω E : Type*} [TopologicalSpace ι] {mΩ : MeasurableSpace Ω} {P : Measure Ω}

/-- A stochastic process `X : ι → Ω → E` is **continuous in `P`-measure at `t₀`** (or
**stochastically continuous at `t₀`**) if `X t` converges to `X t₀` in `P`-measure along the
neighborhood filter `𝓝 t₀`. -/
def IsContinuousInMeasureAt [EDist E] (P : Measure Ω) (X : ι → Ω → E) (t₀ : ι) : Prop :=
  TendstoInMeasure P X (𝓝 t₀) (X t₀)

/-- A stochastic process `X : ι → Ω → E` is **continuous in `P`-measure** on `ι` if it is
continuous in `P`-measure at every point `t₀ : ι`. -/
def IsContinuousInMeasure [EDist E] (P : Measure Ω) (X : ι → Ω → E) : Prop :=
  ∀ t₀ : ι, IsContinuousInMeasureAt P X t₀

/-- Definitional expansion of `IsContinuousInMeasureAt`. -/
theorem isContinuousInMeasureAt_def [EDist E] (P : Measure Ω) (X : ι → Ω → E) (t₀ : ι) :
    IsContinuousInMeasureAt P X t₀ = TendstoInMeasure P X (𝓝 t₀) (X t₀) :=
  rfl

/-- Equivalence characterization of `IsContinuousInMeasureAt` via `TendstoInMeasure`. -/
@[grind =]
theorem isContinuousInMeasureAt_iff_tendstoInMeasure [EDist E] {X : ι → Ω → E} {t₀ : ι} :
    IsContinuousInMeasureAt P X t₀ ↔ TendstoInMeasure P X (𝓝 t₀) (X t₀) :=
  Iff.rfl

/-- Extended-distance threshold characterization of `IsContinuousInMeasureAt`. -/
theorem isContinuousInMeasureAt_iff_edist [EDist E] {X : ι → Ω → E} {t₀ : ι} :
    IsContinuousInMeasureAt P X t₀ ↔
      ∀ ε : ℝ≥0∞, 0 < ε → Tendsto (fun t ↦ P {ω | ε ≤ edist (X t ω) (X t₀ ω)}) (𝓝 t₀) (𝓝 0) :=
  Iff.rfl

/-- Definitional expansion of `IsContinuousInMeasure`. -/
theorem isContinuousInMeasure_def [EDist E] (P : Measure Ω) (X : ι → Ω → E) :
    IsContinuousInMeasure P X = ∀ t₀ : ι, IsContinuousInMeasureAt P X t₀ :=
  rfl

/-- Equivalence characterization of `IsContinuousInMeasure`. -/
@[grind =]
theorem isContinuousInMeasure_iff [EDist E] {X : ι → Ω → E} :
    IsContinuousInMeasure P X ↔ ∀ t₀ : ι, IsContinuousInMeasureAt P X t₀ :=
  Iff.rfl

/-- Characterization of `IsContinuousInMeasureAt` via finite metric thresholds `dist`. -/
theorem isContinuousInMeasureAt_iff_dist [PseudoMetricSpace E] {X : ι → Ω → E} {t₀ : ι} :
    IsContinuousInMeasureAt P X t₀ ↔
      ∀ ε : ℝ, 0 < ε → Tendsto (fun t ↦ P {ω | ε ≤ dist (X t ω) (X t₀ ω)}) (𝓝 t₀) (𝓝 0) :=
  tendstoInMeasure_iff_dist

/-- Characterization of `IsContinuousInMeasureAt` via `P.real` on finite measure spaces. -/
theorem isContinuousInMeasureAt_iff_measureReal_dist [PseudoMetricSpace E] [IsFiniteMeasure P]
    {X : ι → Ω → E} {t₀ : ι} :
    IsContinuousInMeasureAt P X t₀ ↔
      ∀ ε : ℝ, 0 < ε → Tendsto (fun t ↦ P.real {ω | ε ≤ dist (X t ω) (X t₀ ω)}) (𝓝 t₀) (𝓝 0) :=
  tendstoInMeasure_iff_measureReal_dist

/-- Characterization of `IsContinuousInMeasureAt` via norms in seminormed groups. -/
theorem isContinuousInMeasureAt_iff_norm [SeminormedAddCommGroup E] {X : ι → Ω → E} {t₀ : ι} :
    IsContinuousInMeasureAt P X t₀ ↔
      ∀ ε : ℝ, 0 < ε → Tendsto (fun t ↦ P {ω | ε ≤ ‖X t ω - X t₀ ω‖}) (𝓝 t₀) (𝓝 0) :=
  tendstoInMeasure_iff_norm

/-- Constant-path processes are continuous in measure at every point. -/
@[simp]
theorem isContinuousInMeasureAt_const [PseudoEMetricSpace E] (f : Ω → E) (t₀ : ι) :
    IsContinuousInMeasureAt P (fun _ ↦ f) t₀ := by
  intro ε hε
  have hempty : (fun _ : ι ↦ P {ω | ε ≤ edist (f ω) (f ω)}) = fun _ ↦ 0 := by
    ext
    simp [not_le_of_gt hε]
  rw [hempty]
  exact tendsto_const_nhds

/-- Constant-path processes are continuous in measure everywhere. -/
@[simp]
theorem isContinuousInMeasure_const [PseudoEMetricSpace E] (f : Ω → E) :
    IsContinuousInMeasure P (fun _ : ι ↦ f) :=
  fun t₀ ↦ isContinuousInMeasureAt_const f t₀

/-- Continuity in measure at a point is preserved under modifications. -/
theorem IsModification.isContinuousInMeasureAt [EDist E] {X Y : ι → Ω → E}
    (h : IsModification P X Y) {t₀ : ι} (hX : IsContinuousInMeasureAt P X t₀) :
    IsContinuousInMeasureAt P Y t₀ :=
  TendstoInMeasure.congr h (h t₀) hX

/-- Equivalence of `IsContinuousInMeasureAt` across modifications. -/
theorem IsModification.isContinuousInMeasureAt_iff [EDist E] {X Y : ι → Ω → E}
    (h : IsModification P X Y) {t₀ : ι} :
    IsContinuousInMeasureAt P X t₀ ↔ IsContinuousInMeasureAt P Y t₀ :=
  ⟨fun hX ↦ h.isContinuousInMeasureAt hX, fun hY ↦ h.symm.isContinuousInMeasureAt hY⟩

/-- Equivalence of `IsContinuousInMeasure` across modifications. -/
theorem IsModification.isContinuousInMeasure_iff [EDist E] {X Y : ι → Ω → E}
    (h : IsModification P X Y) :
    IsContinuousInMeasure P X ↔ IsContinuousInMeasure P Y :=
  forall_congr' fun _ ↦ h.isContinuousInMeasureAt_iff

/-- Under a finite measure `P` and countably generated `𝓝 t₀`, `P`-almost-sure path continuity at
`t₀` implies continuity in `P`-measure at `t₀` whenever `ω ↦ edist (X t ω) (X t₀ ω)` is `P`-a.e.
measurable for each `t`. -/
theorem isContinuousInMeasureAt_of_ae_continuousAt' [IsFiniteMeasure P] [PseudoEMetricSpace E]
    {X : ι → Ω → E} {t₀ : ι} [(𝓝 t₀).IsCountablyGenerated]
    (hmeas : ∀ t, AEMeasurable (fun ω ↦ edist (X t ω) (X t₀ ω)) P)
    (hcont : ∀ᵐ ω ∂P, ContinuousAt (X · ω) t₀) :
    IsContinuousInMeasureAt P X t₀ := by
  intro ε hε
  rw [tendsto_iff_seq_tendsto]
  intro ts hts
  refine tendstoInMeasure_of_tendsto_ae_of_measurable_edist (fun n ↦ hmeas (ts n)) ?_ ε hε
  filter_upwards [hcont] with ω hω using hω.tendsto.comp hts

/-- Under a finite measure `P` and countably generated `𝓝 t₀` (e.g. `[FirstCountableTopology ι]`),
`P`-almost-sure path continuity at `t₀` of an a.e. strongly measurable process implies continuity
in `P`-measure at `t₀`. -/
theorem isContinuousInMeasureAt_of_ae_continuousAt [IsFiniteMeasure P] [PseudoEMetricSpace E]
    {X : ι → Ω → E} {t₀ : ι} [(𝓝 t₀).IsCountablyGenerated]
    (hmeas : ∀ t, AEStronglyMeasurable (X t) P)
    (hcont : ∀ᵐ ω ∂P, ContinuousAt (X · ω) t₀) :
    IsContinuousInMeasureAt P X t₀ :=
  isContinuousInMeasureAt_of_ae_continuousAt' (fun t ↦ (hmeas t).edist (hmeas t₀)) hcont

/-- Global `P`-almost-sure path continuity on a first-countable index space implies global
continuity in `P`-measure under a finite measure. -/
theorem isContinuousInMeasure_of_ae_continuous [FirstCountableTopology ι] [IsFiniteMeasure P]
    [PseudoEMetricSpace E] {X : ι → Ω → E}
    (hmeas : ∀ t, AEStronglyMeasurable (X t) P)
    (hcont : ∀ᵐ ω ∂P, Continuous (X · ω)) :
    IsContinuousInMeasure P X :=
  fun t₀ ↦ isContinuousInMeasureAt_of_ae_continuousAt (t₀ := t₀) hmeas
    (hcont.mono fun _ hω ↦ hω.continuousAt)

/-- Convergence in `eLpNorm` (`p ≠ 0`, `p ≠ ∞`) as `t → t₀` on a seminormed group implies
continuity in `P`-measure at `t₀`. -/
theorem isContinuousInMeasureAt_of_tendsto_eLpNorm_of_ne_top [SeminormedAddCommGroup E]
    {p : ℝ≥0∞} (hp₀ : p ≠ 0) (hp_top : p ≠ ∞) {X : ι → Ω → E} {t₀ : ι}
    (hLp : Tendsto (fun t ↦ eLpNorm (X t - X t₀) p P) (𝓝 t₀) (𝓝 0)) :
    IsContinuousInMeasureAt P X t₀ :=
  tendstoInMeasure_of_tendsto_eLpNorm_of_ne_top hp₀ hp_top hLp

/-- Convergence in `eLpNorm` (`p ≠ 0`) as `t → t₀` on a normed group implies continuity in
`P`-measure at `t₀`. -/
theorem isContinuousInMeasureAt_of_tendsto_eLpNorm [NormedAddCommGroup E]
    {p : ℝ≥0∞} (hp₀ : p ≠ 0) {X : ι → Ω → E} {t₀ : ι}
    (hLp : Tendsto (fun t ↦ eLpNorm (X t - X t₀) p P) (𝓝 t₀) (𝓝 0)) :
    IsContinuousInMeasureAt P X t₀ :=
  tendstoInMeasure_of_tendsto_eLpNorm hp₀ hLp

end StochasticContinuity

section KolmogorovContinuityInMeasure

variable {T Ω E : Type*} [PseudoEMetricSpace T] {mΩ : MeasurableSpace Ω} {P : Measure Ω}
  [PseudoEMetricSpace E] {p q : ℝ} {M : ℝ≥0} {X : T → Ω → E}

/-- Every process satisfying the a.e. Kolmogorov increment condition (`p > 0`, `q > 0`) is
continuous in `P`-measure at every point `t₀ : T`. -/
theorem IsAEKolmogorovProcess.isContinuousInMeasureAt
    (hX : IsAEKolmogorovProcess X P p q M) (t₀ : T) :
    IsContinuousInMeasureAt P X t₀ := by
  refine tendstoInMeasure_of_ne_top fun ε hε hε_top ↦ ?_
  have hp : 0 < p := hX.p_pos
  have hq : 0 < q := hX.q_pos
  have hεp_ne_zero : ε ^ p ≠ 0 := (ENNReal.rpow_pos hε hε_top).ne'
  have hεp_ne_top : ε ^ p ≠ ∞ := ENNReal.rpow_ne_top_of_nonneg hp.le hε_top
  have hmarkov (t : T) :
      P {ω | ε ≤ edist (X t ω) (X t₀ ω)} ≤ ((M : ℝ≥0∞) * edist t t₀ ^ q) / ε ^ p := by
    have hset : {ω | ε ≤ edist (X t ω) (X t₀ ω)} ⊆ {ω | ε ^ p ≤ edist (X t ω) (X t₀ ω) ^ p} :=
      fun ω hω ↦ ENNReal.rpow_le_rpow hω hp.le
    calc P {ω | ε ≤ edist (X t ω) (X t₀ ω)}
      _ ≤ P {ω | ε ^ p ≤ edist (X t ω) (X t₀ ω) ^ p} := measure_mono hset
      _ ≤ (∫⁻ ω, edist (X t ω) (X t₀ ω) ^ p ∂P) / ε ^ p :=
        meas_ge_le_lintegral_div (hX.aemeasurable_edist.pow_const p) hεp_ne_zero hεp_ne_top
      _ ≤ ((M : ℝ≥0∞) * edist t t₀ ^ q) / ε ^ p :=
        ENNReal.div_le_div_right (hX.kolmogorovCondition t t₀) (ε ^ p)
  have hlim_edist : Tendsto (fun t ↦ edist t t₀) (𝓝 t₀) (𝓝 0) :=
    edist_self t₀ ▸ (continuous_edist.tendsto (t₀, t₀)).comp
      (tendsto_id.prodMk_nhds tendsto_const_nhds)
  have hlim_rpow : Tendsto (fun t ↦ edist t t₀ ^ q) (𝓝 t₀) (𝓝 0) := by
    simpa [ENNReal.zero_rpow_of_pos hq] using hlim_edist.ennrpow_const q
  have hlim_rhs : Tendsto (fun t ↦ ((M : ℝ≥0∞) * edist t t₀ ^ q) / ε ^ p) (𝓝 t₀) (𝓝 0) := by
    simp_rw [div_eq_mul_inv]
    have h1 := ENNReal.Tendsto.const_mul (a := (M : ℝ≥0∞)) hlim_rpow (Or.inr ENNReal.coe_ne_top)
    rw [mul_zero] at h1
    have h2 := ENNReal.Tendsto.mul_const (b := (ε ^ p)⁻¹) h1
      (Or.inr (ENNReal.inv_ne_top.mpr hεp_ne_zero))
    simpa using h2
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hlim_rhs
    (fun _ ↦ zero_le) hmarkov

/-- Every process satisfying `IsAEKolmogorovProcess` is globally continuous in `P`-measure. -/
theorem IsAEKolmogorovProcess.isContinuousInMeasure (hX : IsAEKolmogorovProcess X P p q M) :
    IsContinuousInMeasure P X :=
  fun t₀ ↦ hX.isContinuousInMeasureAt t₀

/-- Every `IsKolmogorovProcess` is globally continuous in `P`-measure. -/
theorem IsKolmogorovProcess.isContinuousInMeasure (hX : IsKolmogorovProcess X P p q M) :
    IsContinuousInMeasure P X :=
  hX.IsAEKolmogorovProcess.isContinuousInMeasure

end KolmogorovContinuityInMeasure

/-! ### Strict separation of the three-tier process hierarchy and jump-process witnesses -/

section SeparationWitnesses

private noncomputable def diagIndicatorProcess (t ω : ℝ) : ℝ :=
  if t = ω then 1 else 0

private noncomputable def jumpThresholdProcess (t ω : ℝ) : ℝ :=
  if ω ≤ t then 1 else 0

private lemma diagIndicatorProcess_not_continuous (ω : ℝ) :
    ¬ Continuous (diagIndicatorProcess · ω) := by
  intro hcont
  have hlim : Tendsto (fun n : ℕ ↦ ω + (1 : ℝ) / (n + 1)) atTop (𝓝 ω) := by
    simpa using tendsto_const_nhds.add (tendsto_one_div_add_atTop_nhds_zero_nat (𝕜 := ℝ))
  have hy := (hcont.tendsto ω).comp hlim
  have h0 : (fun n : ℕ ↦ diagIndicatorProcess (ω + (1 : ℝ) / (n + 1)) ω) = fun _ ↦ 0 := by
    ext n
    have hpos : (0 : ℝ) < 1 / (n + 1) := by positivity
    exact ite_eq_right (by linarith)
  have h1 : diagIndicatorProcess ω ω = 1 := ite_eq_left rfl
  rw [Function.comp_def, h0, h1] at hy
  exact zero_ne_one (tendsto_nhds_unique tendsto_const_nhds hy)

private lemma jumpThresholdProcess_isCadlag (ω : ℝ) :
    IsCadlag (jumpThresholdProcess · ω) where
  isRightContinuous t₀ := by
    by_cases hle : ω ≤ t₀
    · have hev : (fun t ↦ jumpThresholdProcess t ω) =ᶠ[𝓝[>] t₀] fun _ ↦ (1 : ℝ) := by
        filter_upwards [self_mem_nhdsWithin] with t (ht : t₀ < t)
        exact ite_eq_left (hle.trans ht.le)
      have hval : jumpThresholdProcess t₀ ω = 1 := ite_eq_left hle
      rw [ContinuousWithinAt, hval]
      exact tendsto_const_nhds.congr' hev.symm
    · push Not at hle
      have hev : (fun t ↦ jumpThresholdProcess t ω) =ᶠ[𝓝[>] t₀] fun _ ↦ (0 : ℝ) := by
        filter_upwards [nhdsWithin_le_nhds (gt_mem_nhds hle)] with t ht
        exact ite_eq_right (not_le_of_gt ht)
      have hval : jumpThresholdProcess t₀ ω = 0 := ite_eq_right (not_le_of_gt hle)
      rw [ContinuousWithinAt, hval]
      exact tendsto_const_nhds.congr' hev.symm
  tendsto_nhdsLT t₀ := by
    by_cases hlt : ω < t₀
    · refine ⟨1, ?_⟩
      have hev : (fun t ↦ jumpThresholdProcess t ω) =ᶠ[𝓝[<] t₀] fun _ ↦ (1 : ℝ) := by
        filter_upwards [nhdsWithin_le_nhds (lt_mem_nhds hlt)] with t ht
        exact ite_eq_left ht.le
      exact tendsto_const_nhds.congr' hev.symm
    · push Not at hlt
      refine ⟨0, ?_⟩
      have hev : (fun t ↦ jumpThresholdProcess t ω) =ᶠ[𝓝[<] t₀] fun _ ↦ (0 : ℝ) := by
        filter_upwards [self_mem_nhdsWithin] with t (ht : t < t₀)
        exact ite_eq_right (not_le_of_gt (ht.trans_le hlt))
      exact tendsto_const_nhds.congr' hev.symm

private lemma jumpThresholdProcess_not_continuous (ω : ℝ) :
    ¬ Continuous (jumpThresholdProcess · ω) := by
  intro hcont
  have hlim : Tendsto (fun n : ℕ ↦ ω - (1 : ℝ) / (n + 1)) atTop (𝓝 ω) := by
    simpa using tendsto_const_nhds.sub (tendsto_one_div_add_atTop_nhds_zero_nat (𝕜 := ℝ))
  have hx := (hcont.tendsto ω).comp hlim
  have h0 : (fun n : ℕ ↦ jumpThresholdProcess (ω - (1 : ℝ) / (n + 1)) ω) = fun _ ↦ 0 := by
    ext n
    have hpos : (0 : ℝ) < 1 / (n + 1) := by positivity
    exact ite_eq_right (by linarith)
  have h1 : jumpThresholdProcess ω ω = 1 := ite_eq_left le_rfl
  rw [Function.comp_def, h0, h1] at hx
  exact zero_ne_one (tendsto_nhds_unique tendsto_const_nhds hx)

/-- **Strict separation of indistinguishability and modification**: on the nontrivial standard
Gaussian probability space `(ℝ, gaussianReal 0 1)`, there exist two real-valued processes `X, Y`
indexed by `ℝ` that are modifications of each other (`IsModification (gaussianReal 0 1) X Y`) such
that `X` has everywhere continuous paths, `Y` has everywhere discontinuous paths, and `X` and `Y`
are not indistinguishable (`¬ (X ≡ᵐ[gaussianReal 0 1] Y)`). -/
theorem exists_isModification_not_indistinguishable :
    ∃ X Y : ℝ → ℝ → ℝ,
      IsModification (gaussianReal 0 1) X Y ∧
      ¬ (X ≡ᵐ[gaussianReal 0 1] Y) ∧
      (∀ ω, Continuous (X · ω)) ∧
      (∀ ω, ¬ Continuous (Y · ω)) := by
  let P := gaussianReal 0 1
  have : NullSingletonClass P := nullSingletonClass_gaussianReal one_ne_zero
  refine ⟨fun _ _ ↦ 0, diagIndicatorProcess, fun t ↦ ?_, fun hind ↦ ?_,
    fun _ ↦ continuous_const, diagIndicatorProcess_not_continuous⟩
  · rw [EventuallyEq, ae_iff]
    refine measure_mono_null (fun ω hω ↦ ?_) (measure_singleton t)
    by_contra hne
    exact hω (ite_eq_right (Ne.symm hne)).symm
  · have hfalse : ∀ᵐ ω ∂P, False := by
      filter_upwards [hind] with ω hω
      have h := hω ω
      rw [diagIndicatorProcess, ite_eq_left rfl] at h
      exact zero_ne_one h
    simp [ae_iff] at hfalse

/-- **Strict separation of modification and equality of finite-dimensional distributions**: on the
nontrivial standard Gaussian probability space `(ℝ, gaussianReal 0 1)`, there exist two everywhere
continuous real-valued processes `X, Y` indexed by `ℝ` with identical finite-dimensional
distributions on every `I : Finset ℝ` and identical full path laws on `ℝ → ℝ` that are not
modifications of each other (`¬ IsModification (gaussianReal 0 1) X Y`). -/
theorem exists_forall_finset_map_restrict_eq_not_isModification :
    ∃ X Y : ℝ → ℝ → ℝ,
      (∀ I : Finset ℝ,
        (gaussianReal 0 1).map (fun ω ↦ I.restrict (X · ω)) =
          (gaussianReal 0 1).map (fun ω ↦ I.restrict (Y · ω))) ∧
      (gaussianReal 0 1).map (fun ω t ↦ X t ω) =
        (gaussianReal 0 1).map (fun ω t ↦ Y t ω) ∧
      ¬ IsModification (gaussianReal 0 1) X Y ∧
      (∀ ω, Continuous (X · ω)) ∧
      (∀ ω, Continuous (Y · ω)) := by
  let P := gaussianReal 0 1
  have : NullSingletonClass P := nullSingletonClass_gaussianReal one_ne_zero
  have hneg : P.map (fun ω : ℝ ↦ -ω) = P := by
    simpa [P] using gaussianReal_map_neg (μ := 0) (v := 1)
  refine ⟨fun _ ω ↦ ω, fun _ ω ↦ -ω, fun I ↦ ?_, ?_, fun hmod ↦ ?_,
    fun _ ↦ continuous_const, fun _ ↦ continuous_const⟩
  · have hcomp : (fun ω : ℝ ↦ I.restrict (fun _ : ℝ ↦ -ω)) =
        (fun ω : ℝ ↦ I.restrict (fun _ : ℝ ↦ ω)) ∘ (fun ω : ℝ ↦ -ω) := rfl
    rw [hcomp, ← Measure.map_map (by fun_prop) (by fun_prop), hneg]
  · dsimp only
    have hcomp : (fun ω _ : ℝ ↦ -ω) = (fun ω _ : ℝ ↦ ω) ∘ (fun ω : ℝ ↦ -ω) := rfl
    have hm1 : Measurable (fun ω _ : ℝ ↦ ω) := measurable_pi_iff.mpr fun _ ↦ measurable_id
    rw [hcomp, ← Measure.map_map hm1 measurable_neg, hneg]
  · have h0 : (fun ω : ℝ ↦ ω) =ᵐ[P] (fun ω : ℝ ↦ -ω) := hmod 0
    have hsub : {ω : ℝ | ω = -ω} = {0} := by
      ext ω
      simp only [mem_ofPred_eq, mem_singleton_iff]
      constructor <;> intro h <;> linarith
    have hcompl : P {ω : ℝ | ¬ ω = -ω} = 0 := h0
    have huniv : P univ ≤ P {ω : ℝ | ω = -ω} + P {ω : ℝ | ¬ ω = -ω} :=
      (measure_mono fun ω _ ↦ Classical.em (ω = -ω)).trans (measure_union_le _ _)
    rw [hsub, measure_singleton, hcompl, add_zero, measure_univ] at huniv
    exact not_le_of_gt zero_lt_one huniv

/-- **Non-tautology witness for `IsContinuousInMeasure`**: on `(ℝ, gaussianReal 0 1)`, there exist
both a nontrivial process that is continuous in measure everywhere (`X t ω = t * ω`) and a process
that fails continuity in measure at `0` (`Y t ω = if t = 0 then 1 else 0`). -/
theorem exists_isContinuousInMeasure_and_exists_not_isContinuousInMeasureAt :
    (∃ X : ℝ → ℝ → ℝ, IsContinuousInMeasure (gaussianReal 0 1) X ∧ X 0 ≠ X 1) ∧
      (∃ Y : ℝ → ℝ → ℝ, ¬ IsContinuousInMeasureAt (gaussianReal 0 1) Y 0 ∧
        ¬ IsContinuousInMeasure (gaussianReal 0 1) Y) := by
  classical
  let P := gaussianReal 0 1
  have hnot0 : ¬ IsContinuousInMeasureAt P (fun t _ ↦ if t = (0 : ℝ) then (1 : ℝ) else 0) 0 := by
    intro hcont
    have hlim := (isContinuousInMeasureAt_iff_dist.mp hcont) (1 / 2) (by positivity)
    have hseq : Tendsto (fun n : ℕ ↦ (1 : ℝ) / (n + 1)) atTop (𝓝 0) :=
      tendsto_one_div_add_atTop_nhds_zero_nat (𝕜 := ℝ)
    have hp := hlim.comp hseq
    have h1 : (fun n : ℕ ↦
        P {ω | (1 / 2 : ℝ) ≤ dist (if (1 : ℝ) / (n + 1) = 0 then (1 : ℝ) else 0)
          (if (0 : ℝ) = 0 then 1 else 0)}) = fun _ ↦ 1 := by
      ext n
      have hne : (1 : ℝ) / (n + 1) ≠ 0 := by positivity
      have hset : {ω : ℝ | (1 / 2 : ℝ) ≤ dist (if (1 : ℝ) / (n + 1) = 0 then (1 : ℝ) else 0)
          (if (0 : ℝ) = 0 then 1 else 0)} = univ := by
        ext ω
        simp only [ite_eq_right hne, ite_true, dist_zero_left, norm_one, mem_ofPred_eq, mem_univ,
          iff_true]
        norm_num
      rw [hset, measure_univ]
    rw [Function.comp_def, h1] at hp
    exact one_ne_zero (tendsto_nhds_unique tendsto_const_nhds hp)
  refine ⟨⟨fun t ω ↦ t * ω, ?_, ?_⟩,
    ⟨fun t _ ↦ if t = 0 then 1 else 0, hnot0, fun hglob ↦ hnot0 (hglob 0)⟩⟩
  · refine isContinuousInMeasure_of_ae_continuous (fun t ↦ ?_)
      (.of_forall fun ω ↦ continuous_id.mul continuous_const)
    exact (measurable_id.const_mul t).aestronglyMeasurable
  · intro h01
    have hval := congr_fun h01 1
    norm_num at hval

/-- **Separation of stochastic continuity from pathwise continuity**: on the standard Gaussian
probability space `(ℝ, gaussianReal 0 1)`, the random-threshold jump process
`J t ω = 1_{ω ≤ t}` is continuous in `gaussianReal 0 1`-measure everywhere on `ℝ` and has
everywhere càdlàg sample paths, yet every sample path is discontinuous and `J` admits no
`gaussianReal 0 1`-almost surely continuous modification. -/
theorem exists_isContinuousInMeasure_isCadlag_not_ae_continuous :
    ∃ J : ℝ → ℝ → ℝ,
      IsContinuousInMeasure (gaussianReal 0 1) J ∧
      (∀ ω, IsCadlag (J · ω)) ∧
      (∀ ω, ¬ Continuous (J · ω)) ∧
      ¬ (∃ Z : ℝ → ℝ → ℝ, IsModification (gaussianReal 0 1) J Z ∧
          ∀ᵐ ω ∂(gaussianReal 0 1), Continuous (Z · ω)) := by
  let P := gaussianReal 0 1
  have : NullSingletonClass P := nullSingletonClass_gaussianReal one_ne_zero
  have hJ_meas : ∀ t : ℝ, AEStronglyMeasurable (jumpThresholdProcess t) P := fun t ↦ by
    classical
    exact (Measurable.ite measurableSet_Iic measurable_const measurable_const).aestronglyMeasurable
  refine ⟨jumpThresholdProcess, fun t₀ ↦ ?_, jumpThresholdProcess_isCadlag,
    jumpThresholdProcess_not_continuous, ?_⟩
  · refine isContinuousInMeasureAt_of_ae_continuousAt hJ_meas ?_
    rw [ae_iff]
    refine measure_mono_null (fun ω hω ↦ ?_) (measure_singleton t₀)
    by_contra hne
    apply hω
    rcases lt_or_gt_of_ne hne with hlt | hgt
    · have hev : (jumpThresholdProcess · ω) =ᶠ[𝓝 t₀] fun _ ↦ (1 : ℝ) := by
        filter_upwards [lt_mem_nhds hlt] with t ht using ite_eq_left ht.le
      exact continuousAt_const.congr hev.symm
    · have hev : (jumpThresholdProcess · ω) =ᶠ[𝓝 t₀] fun _ ↦ (0 : ℝ) := by
        filter_upwards [gt_mem_nhds hgt] with t ht using ite_eq_right (not_le_of_gt ht)
      exact continuousAt_const.congr hev.symm
  · rintro ⟨Z, hmod, hZ_cont⟩
    have hind : jumpThresholdProcess ≡ᵐ[P] Z :=
      hmod.indistinguishable_of_isCadlag (.of_forall jumpThresholdProcess_isCadlag)
        (hZ_cont.mono fun _ hω ↦ hω.isCadlag)
    have hfalse : ∀ᵐ ω ∂P, False := by
      filter_upwards [hind, hZ_cont] with ω hω hZc
      have heq : (jumpThresholdProcess · ω) = (Z · ω) := funext hω
      exact jumpThresholdProcess_not_continuous ω (heq ▸ hZc)
    simp [ae_iff] at hfalse

end SeparationWitnesses

end ProbabilityTheory
