module

public import PaperLib.Probability.FunctionalLimit.Donsker

import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Basic
import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Independence
import Mathlib.Probability.Distributions.Gaussian.IsGaussianProcess.Basic

/-!
# Continuous-Path Markov and Strong Feller Families and Canonical Wiener Path Gluing

This module develops continuous-path shift and stopping transformations on `C(ℝ≥0, S)`, Markov and
strong Feller Borel path law families on topological state spaces, deterministic pathwise gluing
and canonical Wiener probability measure on `C(ℝ≥0, ℝ)`, and translated Wiener path law witnesses:

1. **Continuous-path shift, stopping, deterministic laws, and measurability helpers**:
   `ProbabilityTheory.pathShift` (`t ↦ ω (t + s)`), `ProbabilityTheory.pathStop`
   (`t ↦ ω (min t s)`), `ProbabilityTheory.constPathLaw`, and parametric interval-integral
   measurability (`ProbabilityTheory.measurable_intervalIntegral_zero`).
2. **Markov and strong Feller continuous-path law families**:
   `ProbabilityTheory.IsMarkovPathLawFamily`, kernel integral measurability
   (`ProbabilityTheory.measurable_integral_pathLaw`), `ProbabilityTheory.IsStrongFellerPathFamily`,
   state-independent strong Feller laws, and constant-path Markov laws on `T₁` Borel spaces.
3. **Pathwise gluing and canonical Wiener measure on `C(ℝ≥0, ℝ)`**:
   `ProbabilityTheory.gluePath`, `ProbabilityTheory.gluedWienerPath`,
   `ProbabilityTheory.canonicalWienerMeasure`, Brownian coordinate evaluations
   (`ProbabilityTheory.isBrownianReal_eval_canonicalWienerMeasure`), and product-measure gluing
   invariance (`ProbabilityTheory.map_gluePath_canonicalWienerMeasure`,
   `ProbabilityTheory.integral_canonicalWienerMeasure_gluePath`).
4. **Translated Wiener path law family and separation witnesses**:
   `ProbabilityTheory.wienerPathLaw` on `ℝ` (both Markov and strong Feller) together with positive,
   negative, and independence witnesses on `ℝ`.

## Main declarations

* `ProbabilityTheory.pathShift`, `ProbabilityTheory.pathStop`, `ProbabilityTheory.constPathLaw`,
  `ProbabilityTheory.measurable_intervalIntegral_zero`.
* `ProbabilityTheory.IsMarkovPathLawFamily`, `ProbabilityTheory.isMarkovPathLawFamily_iff`,
  `ProbabilityTheory.measurable_integral_pathLaw`,
  `ProbabilityTheory.IsStrongFellerPathFamily`, `ProbabilityTheory.isStrongFellerPathFamily_iff`,
  `ProbabilityTheory.isStrongFellerPathFamily_const`,
  `ProbabilityTheory.isMarkovPathLawFamily_constPathLaw`.
* `ProbabilityTheory.gluePath`, `ProbabilityTheory.gluedWienerPath`,
  `ProbabilityTheory.canonicalWienerMeasure`,
  `ProbabilityTheory.isPreBrownianReal_eval_canonicalWienerMeasure`,
  `ProbabilityTheory.isBrownianReal_eval_canonicalWienerMeasure`,
  `ProbabilityTheory.map_gluePath_canonicalWienerMeasure`,
  `ProbabilityTheory.integral_canonicalWienerMeasure_gluePath`.
* `ProbabilityTheory.wienerPathLaw`, `ProbabilityTheory.isMarkovPathLawFamily_wienerPathLaw`,
  `ProbabilityTheory.isStrongFellerPathFamily_wienerPathLaw`,
  `ProbabilityTheory.not_isStrongFellerPathFamily_constPathLaw_real`,
  `ProbabilityTheory.not_isMarkovPathLawFamily_const_real`,
  `ProbabilityTheory.exists_isMarkovPathLawFamily_and_isStrongFellerPathFamily`.
-/

@[expose] public section

namespace ProbabilityTheory

open MeasureTheory Set
open scoped ENNReal NNReal Topology

/-! ### Continuous-path shift, stopping, deterministic laws, and measurability helpers -/

section ContinuousPathOperations

variable {S : Type*} [TopologicalSpace S]

/-- For a topological space `S` and a shift horizon `s : ℝ≥0`, the continuous-path shift operator
maps `ω : C(ℝ≥0, S)` to `t ↦ ω (t + s)`. -/
def pathShift (s : ℝ≥0) (ω : C(ℝ≥0, S)) : C(ℝ≥0, S) :=
  ⟨fun t ↦ ω (t + s), by fun_prop⟩

/-- Definitional equality for `ProbabilityTheory.pathShift`. -/
theorem pathShift_def (s : ℝ≥0) (ω : C(ℝ≥0, S)) :
    pathShift s ω = ⟨fun t ↦ ω (t + s), by fun_prop⟩ := rfl

/-- Pointwise evaluation of `ProbabilityTheory.pathShift`. -/
@[simp, grind =]
theorem pathShift_apply (s t : ℝ≥0) (ω : C(ℝ≥0, S)) : pathShift s ω t = ω (t + s) := rfl

/-- Shifting a continuous path by horizon `0` is the identity. -/
@[simp, grind =]
theorem pathShift_zero (ω : C(ℝ≥0, S)) : pathShift 0 ω = ω := by ext t; simp

/-- Shifting a continuous path successively by `s₂` and `s₁` equals shifting by `s₁ + s₂`. -/
theorem pathShift_add (s₁ s₂ : ℝ≥0) (ω : C(ℝ≥0, S)) :
    pathShift s₁ (pathShift s₂ ω) = pathShift (s₁ + s₂) ω := by ext t; simp [add_assoc]

/-- Shifting a constant trajectory `t ↦ x` leaves it unchanged. -/
theorem pathShift_const (s : ℝ≥0) (x : S) :
    pathShift s (ContinuousMap.const ℝ≥0 x) = ContinuousMap.const ℝ≥0 x := by ext t; rfl

/-- Uncurried continuous-path shift `(s, ω) ↦ pathShift s ω` is continuous on `ℝ≥0 × C(ℝ≥0, S)`. -/
theorem continuous_uncurry_pathShift :
    Continuous (fun p : ℝ≥0 × C(ℝ≥0, S) ↦ pathShift p.1 p.2) :=
  ContinuousMap.continuous_of_continuous_uncurry _ (by
    have hc : Continuous (fun q : (ℝ≥0 × C(ℝ≥0, S)) × ℝ≥0 ↦ (q.1.2, q.2 + q.1.1)) := by fun_prop
    exact continuous_eval.comp hc)

/-- For every `s : ℝ≥0`, `pathShift s` is continuous on `C(ℝ≥0, S)`. -/
theorem continuous_pathShift (s : ℝ≥0) : Continuous (pathShift (S := S) s) :=
  continuous_uncurry_pathShift.comp (.prodMk_right s)

/-- Uncurried continuous-path shift `(s, ω) ↦ pathShift s ω` is Borel measurable on
`ℝ≥0 × C(ℝ≥0, S)`. -/
theorem measurable_uncurry_pathShift :
    Measurable (fun p : ℝ≥0 × C(ℝ≥0, S) ↦ pathShift p.1 p.2) :=
  continuous_uncurry_pathShift.measurable

/-- For every `s : ℝ≥0`, `pathShift s` is Borel measurable on `C(ℝ≥0, S)`. -/
theorem measurable_pathShift (s : ℝ≥0) : Measurable (pathShift (S := S) s) :=
  (continuous_pathShift s).measurable

/-- For a topological space `S` and a stopping horizon `s : ℝ≥0`, the continuous-path stopping
operator maps `ω : C(ℝ≥0, S)` to `t ↦ ω (min t s)`. -/
def pathStop (s : ℝ≥0) (ω : C(ℝ≥0, S)) : C(ℝ≥0, S) :=
  ⟨fun t ↦ ω (min t s), by fun_prop⟩

/-- Definitional equality for `ProbabilityTheory.pathStop`. -/
theorem pathStop_def (s : ℝ≥0) (ω : C(ℝ≥0, S)) :
    pathStop s ω = ⟨fun t ↦ ω (min t s), by fun_prop⟩ := rfl

/-- Pointwise evaluation of `ProbabilityTheory.pathStop`. -/
@[simp, grind =]
theorem pathStop_apply (s t : ℝ≥0) (ω : C(ℝ≥0, S)) : pathStop s ω t = ω (min t s) := rfl

/-- Stopping a continuous path at horizon `0` produces the constant trajectory at `ω 0`. -/
theorem pathStop_zero (ω : C(ℝ≥0, S)) : pathStop 0 ω = ContinuousMap.const ℝ≥0 (ω 0) := by
  ext t; simp

/-- Stopping a constant trajectory `t ↦ x` leaves it unchanged. -/
theorem pathStop_const (s : ℝ≥0) (x : S) :
    pathStop s (ContinuousMap.const ℝ≥0 x) = ContinuousMap.const ℝ≥0 x := by ext t; rfl

/-- Composing two stopping operators stops at the minimum of the two horizons. -/
theorem pathStop_pathStop (s₁ s₂ : ℝ≥0) (ω : C(ℝ≥0, S)) :
    pathStop s₁ (pathStop s₂ ω) = pathStop (min s₁ s₂) ω := by ext t; simp [min_assoc]

/-- Stopping a continuous path twice at the same horizon `s` is idempotent. -/
@[simp, grind =]
theorem pathStop_idem (s : ℝ≥0) (ω : C(ℝ≥0, S)) : pathStop s (pathStop s ω) = pathStop s ω := by
  rw [pathStop_pathStop, min_self]

/-- Uncurried continuous-path stopping `(s, ω) ↦ pathStop s ω` is continuous on
`ℝ≥0 × C(ℝ≥0, S)`. -/
theorem continuous_uncurry_pathStop :
    Continuous (fun p : ℝ≥0 × C(ℝ≥0, S) ↦ pathStop p.1 p.2) :=
  ContinuousMap.continuous_of_continuous_uncurry _ (by
    have hc : Continuous (fun q : (ℝ≥0 × C(ℝ≥0, S)) × ℝ≥0 ↦ (q.1.2, min q.2 q.1.1)) := by fun_prop
    exact continuous_eval.comp hc)

/-- For every `s : ℝ≥0`, `pathStop s` is continuous on `C(ℝ≥0, S)`. -/
theorem continuous_pathStop (s : ℝ≥0) : Continuous (pathStop (S := S) s) :=
  continuous_uncurry_pathStop.comp (.prodMk_right s)

/-- Uncurried continuous-path stopping `(s, ω) ↦ pathStop s ω` is Borel measurable on
`ℝ≥0 × C(ℝ≥0, S)`. -/
theorem measurable_uncurry_pathStop :
    Measurable (fun p : ℝ≥0 × C(ℝ≥0, S) ↦ pathStop p.1 p.2) :=
  continuous_uncurry_pathStop.measurable

/-- For every `s : ℝ≥0`, `pathStop s` is Borel measurable on `C(ℝ≥0, S)`. -/
theorem measurable_pathStop (s : ℝ≥0) : Measurable (pathStop (S := S) s) :=
  (continuous_pathStop s).measurable

/-- Deterministic constant-path law family on `S`, assigning to each initial state `x : S` the
Dirac probability measure on `C(ℝ≥0, S)` concentrated at `ContinuousMap.const ℝ≥0 x`. -/
noncomputable def constPathLaw (x : S) : Measure C(ℝ≥0, S) :=
  Measure.dirac (ContinuousMap.const ℝ≥0 x)

/-- Definitional equality for `ProbabilityTheory.constPathLaw`. -/
theorem constPathLaw_def (x : S) :
    constPathLaw x = Measure.dirac (ContinuousMap.const ℝ≥0 x) := rfl

/-- Evaluation of `ProbabilityTheory.constPathLaw` on a measurable set of continuous paths. -/
@[simp, grind =]
theorem constPathLaw_apply (x : S) {s : Set C(ℝ≥0, S)} (hs : MeasurableSet s) :
    constPathLaw x s = s.indicator 1 (ContinuousMap.const ℝ≥0 x) :=
  Measure.dirac_apply' _ hs

/-- For every initial state `x : S`, `constPathLaw x` is a probability measure on `C(ℝ≥0, S)`. -/
instance instIsProbabilityMeasureConstPathLaw (x : S) :
    IsProbabilityMeasure (constPathLaw x) := by rw [constPathLaw_def]; infer_instance

end ContinuousPathOperations

section ContinuousPathMeasurabilityHelpers

/-- For a measurable upper endpoint `g : α → ℝ` satisfying `0 ≤ g a` everywhere and a jointly
measurable integrand `H : α → ℝ → ℝ`, the parametric interval integral
`a ↦ ∫ s in (0 : ℝ)..g a, H a s` is measurable. -/
theorem measurable_intervalIntegral_zero {α : Type*} [MeasurableSpace α]
    {g : α → ℝ} (hg : Measurable g) (hg0 : ∀ a, 0 ≤ g a)
    {H : α → ℝ → ℝ} (hH : Measurable (Function.uncurry H)) :
    Measurable (fun a ↦ ∫ s in (0 : ℝ)..g a, H a s) := by
  have heq : (fun a ↦ ∫ s in (0 : ℝ)..g a, H a s) = fun a ↦ ∫ s : ℝ,
      {q : α × ℝ | 0 < q.2 ∧ q.2 ≤ g q.1}.indicator (Function.uncurry H) (a, s) := by
    ext a; rw [intervalIntegral.integral_of_le (hg0 a), ← integral_indicator measurableSet_Ioc]
    congr 1
  rw [heq]
  have hS : MeasurableSet {q : α × ℝ | 0 < q.2 ∧ q.2 ≤ g q.1} :=
    (measurableSet_lt measurable_const measurable_snd).inter
      (measurableSet_le measurable_snd (hg.comp measurable_fst))
  exact ((hH.indicator hS).stronglyMeasurable.integral_prod_right').measurable

end ContinuousPathMeasurabilityHelpers

/-! ### Markov and strong Feller continuous-path law families -/

section MarkovPathLawFamilies

variable {S : Type*} [TopologicalSpace S] [MeasurableSpace S]

/-- On a topological space `S` equipped with a measurable structure, a family
`P : S → Measure C(ℝ≥0, S)` is a Markov path law family if each `P x` is a probability measure
concentrated on paths starting at `x`, `x ↦ P x` is measurable, and `P` satisfies the
deterministic-time Markov property with respect to `pathStop` and `pathShift` for all bounded
measurable path functionals. -/
def IsMarkovPathLawFamily (P : S → Measure C(ℝ≥0, S)) : Prop :=
  (∀ x : S, IsProbabilityMeasure (P x)) ∧ (∀ x : S, ∀ᵐ ω ∂P x, ω 0 = x) ∧ Measurable P ∧
    ∀ (s : ℝ≥0) (x : S) (G H : C(ℝ≥0, S) → ℝ) (M₁ M₂ : ℝ),
      Measurable G → Measurable H → (∀ ω, |G ω| ≤ M₁) → (∀ ω, |H ω| ≤ M₂) →
      ∫ ω, G (pathStop s ω) * H (pathShift s ω) ∂P x =
        ∫ ω, G (pathStop s ω) * (∫ ω', H ω' ∂P (ω s)) ∂P x

/-- Unfolding equivalence for `ProbabilityTheory.IsMarkovPathLawFamily`. -/
@[simp, grind =]
theorem isMarkovPathLawFamily_iff (P : S → Measure C(ℝ≥0, S)) :
    IsMarkovPathLawFamily P ↔
      (∀ x : S, IsProbabilityMeasure (P x)) ∧ (∀ x : S, ∀ᵐ ω ∂P x, ω 0 = x) ∧ Measurable P ∧
        ∀ (s : ℝ≥0) (x : S) (G H : C(ℝ≥0, S) → ℝ) (M₁ M₂ : ℝ),
          Measurable G → Measurable H → (∀ ω, |G ω| ≤ M₁) → (∀ ω, |H ω| ≤ M₂) →
          ∫ ω, G (pathStop s ω) * H (pathShift s ω) ∂P x =
            ∫ ω, G (pathStop s ω) * (∫ ω', H ω' ∂P (ω s)) ∂P x := Iff.rfl

/-- Constructor for `ProbabilityTheory.IsMarkovPathLawFamily` from its four defining conditions. -/
theorem IsMarkovPathLawFamily.mk {P : S → Measure C(ℝ≥0, S)}
    (hprob : ∀ x : S, IsProbabilityMeasure (P x)) (hzero : ∀ x : S, ∀ᵐ ω ∂P x, ω 0 = x)
    (hmeas : Measurable P)
    (hmarkov : ∀ (s : ℝ≥0) (x : S) (G H : C(ℝ≥0, S) → ℝ) (M₁ M₂ : ℝ),
      Measurable G → Measurable H → (∀ ω, |G ω| ≤ M₁) → (∀ ω, |H ω| ≤ M₂) →
      ∫ ω, G (pathStop s ω) * H (pathShift s ω) ∂P x =
        ∫ ω, G (pathStop s ω) * (∫ ω', H ω' ∂P (ω s)) ∂P x) :
    IsMarkovPathLawFamily P :=
  ⟨hprob, hzero, hmeas, hmarkov⟩

/-- Every member `P x` of a Markov path law family is a probability measure. -/
theorem IsMarkovPathLawFamily.isProbabilityMeasure {P : S → Measure C(ℝ≥0, S)}
    (hP : IsMarkovPathLawFamily P) (x : S) : IsProbabilityMeasure (P x) :=
  hP.1 x

/-- Under `P x` for a Markov path law family `P`, sample paths start at `x` almost surely. -/
theorem IsMarkovPathLawFamily.ae_eval_zero_eq {P : S → Measure C(ℝ≥0, S)}
    (hP : IsMarkovPathLawFamily P) (x : S) : ∀ᵐ ω ∂P x, ω 0 = x :=
  hP.2.1 x

/-- For a Markov path law family `P`, the map `x ↦ P x` is measurable. -/
theorem IsMarkovPathLawFamily.measurable {P : S → Measure C(ℝ≥0, S)}
    (hP : IsMarkovPathLawFamily P) : Measurable P :=
  hP.2.2.1

/-- Deterministic-time Markov integral factorization for bounded measurable prefix and tail path
functionals under `IsMarkovPathLawFamily P`. -/
theorem IsMarkovPathLawFamily.markov_integral {P : S → Measure C(ℝ≥0, S)}
    (hP : IsMarkovPathLawFamily P) (s : ℝ≥0) (x : S) {G H : C(ℝ≥0, S) → ℝ} {M₁ M₂ : ℝ}
    (hG : Measurable G) (hH : Measurable H)
    (hG_bdd : ∀ ω, |G ω| ≤ M₁) (hH_bdd : ∀ ω, |H ω| ≤ M₂) :
    ∫ ω, G (pathStop s ω) * H (pathShift s ω) ∂P x =
      ∫ ω, G (pathStop s ω) * (∫ ω', H ω' ∂P (ω s)) ∂P x :=
  hP.2.2.2 s x G H M₁ M₂ hG hH hG_bdd hH_bdd

/-- Integrating a jointly measurable payoff `F : α × S × C(ℝ≥0, S) → ℝ` against a Markov path law
family `P` yields a measurable function on `α × S`. -/
theorem measurable_integral_pathLaw {P : S → Measure C(ℝ≥0, S)}
    (hP : IsMarkovPathLawFamily P) {α : Type*} [MeasurableSpace α]
    {F : α × S × C(ℝ≥0, S) → ℝ} (hF : Measurable F) :
    Measurable (fun p : α × S ↦ ∫ ω, F (p.1, p.2, ω) ∂P p.2) := by
  let κ : Kernel (α × S) C(ℝ≥0, S) := ⟨fun p ↦ P p.2, hP.measurable.comp measurable_snd⟩
  have : IsMarkovKernel κ := ⟨fun p ↦ hP.isProbabilityMeasure p.2⟩
  have hsm : StronglyMeasurable (fun q : (α × S) × C(ℝ≥0, S) ↦ F (q.1.1, q.1.2, q.2)) :=
    (hF.comp (measurable_fst.fst.prodMk
      (measurable_fst.snd.prodMk measurable_snd))).stronglyMeasurable
  exact (hsm.integral_kernel_prod_right' (κ := κ)).measurable

/-- On a topological space `S` equipped with a measurable structure, a family
`P : S → Measure C(ℝ≥0, S)` is a strong Feller path family if for every positive time `t > 0` and
every bounded measurable function `f : S → ℝ`, the transition expectation
`x ↦ ∫ ω, f (ω t) ∂P x` is continuous on `S`. -/
def IsStrongFellerPathFamily (P : S → Measure C(ℝ≥0, S)) : Prop :=
  ∀ (t : ℝ≥0), 0 < t → ∀ (f : S → ℝ) (M : ℝ),
    Measurable f → (∀ y, |f y| ≤ M) → Continuous (fun x ↦ ∫ ω, f (ω t) ∂P x)

/-- Unfolding equivalence for `ProbabilityTheory.IsStrongFellerPathFamily`. -/
@[simp, grind =]
theorem isStrongFellerPathFamily_iff (P : S → Measure C(ℝ≥0, S)) :
    IsStrongFellerPathFamily P ↔
      ∀ (t : ℝ≥0), 0 < t → ∀ (f : S → ℝ) (M : ℝ),
        Measurable f → (∀ y, |f y| ≤ M) → Continuous (fun x ↦ ∫ ω, f (ω t) ∂P x) := Iff.rfl

/-- For a strong Feller path family `P`, positive time `t > 0`, and bounded measurable `f`, the
map `x ↦ ∫ ω, f (ω t) ∂P x` is continuous. -/
theorem IsStrongFellerPathFamily.continuous_integral {P : S → Measure C(ℝ≥0, S)}
    (hSF : IsStrongFellerPathFamily P) {t : ℝ≥0} (ht : 0 < t) {f : S → ℝ} {M : ℝ}
    (hf : Measurable f) (hf_bdd : ∀ y, |f y| ≤ M) :
    Continuous (fun x ↦ ∫ ω, f (ω t) ∂P x) :=
  hSF t ht f M hf hf_bdd

/-- Specialization of `IsStrongFellerPathFamily.continuous_integral` to measurable functions taking
values in a compact interval `Set.Icc a b`. -/
theorem IsStrongFellerPathFamily.continuous_integral_of_mem_Icc {P : S → Measure C(ℝ≥0, S)}
    (hSF : IsStrongFellerPathFamily P) {t : ℝ≥0} (ht : 0 < t) {f : S → ℝ} {a b : ℝ}
    (hf : Measurable f) (hf_mem : ∀ y, f y ∈ Icc a b) :
    Continuous (fun x ↦ ∫ ω, f (ω t) ∂P x) := by
  refine hSF.continuous_integral ht hf (M := max |a| |b|) fun y ↦ ?_
  rcases hf_mem y with ⟨hya, hyb⟩
  exact abs_le.mpr ⟨by linarith [neg_abs_le a, le_max_left |a| |b|],
    by linarith [le_abs_self b, le_max_right |a| |b|]⟩

/-- For any topological space `S` with a measurable structure and any measure `μ` on `C(ℝ≥0, S)`,
the state-independent family `x ↦ μ` is a strong Feller path family. -/
theorem isStrongFellerPathFamily_const (μ : Measure C(ℝ≥0, S)) :
    IsStrongFellerPathFamily (fun _ : S ↦ μ) :=
  fun _ _ _ _ _ _ ↦ continuous_const

/-- On any `T₁` Borel topological space `S`, the deterministic constant-path family `constPathLaw`
is a Markov path law family. -/
theorem isMarkovPathLawFamily_constPathLaw [BorelSpace S] [T1Space S] :
    IsMarkovPathLawFamily (constPathLaw (S := S)) := by
  have hc : Continuous (ContinuousMap.const ℝ≥0 : S → C(ℝ≥0, S)) :=
    ContinuousMap.continuous_of_continuous_uncurry _ continuous_fst
  refine ⟨fun _ ↦ inferInstance, fun x ↦ ?_, Measure.measurable_dirac.comp hc.measurable,
    fun s x G H _ _ hG hH _ _ ↦ ?_⟩
  · have hmeas : MeasurableSet {ω : C(ℝ≥0, S) | ω 0 = x} :=
      (ContinuousMap.measurable_eval 0) (measurableSet_singleton x)
    rw [constPathLaw_def, ae_dirac_iff hmeas]; rfl
  · have hsmL : StronglyMeasurable (fun ω ↦ G (pathStop s ω) * H (pathShift s ω)) :=
      ((hG.comp (measurable_pathStop s)).mul (hH.comp (measurable_pathShift s))).stronglyMeasurable
    let κ : Kernel S C(ℝ≥0, S) := ⟨constPathLaw, Measure.measurable_dirac.comp hc.measurable⟩
    have hsmR : StronglyMeasurable (fun ω ↦ G (pathStop s ω) * ∫ ω', H ω' ∂constPathLaw (ω s)) :=
      (hG.comp (measurable_pathStop s)).stronglyMeasurable.mul
        ((hH.stronglyMeasurable.integral_kernel (κ := κ)).comp_measurable
          (ContinuousMap.measurable_eval s))
    rw [constPathLaw_def, integral_dirac' _ _ hsmL, integral_dirac' _ _ hsmR,
      ContinuousMap.const_apply, constPathLaw_def, integral_dirac' _ _ hH.stronglyMeasurable,
      pathStop_const, pathShift_const]

end MarkovPathLawFamilies

/-! ### Path gluing and canonical Wiener measure on `C(ℝ≥0, ℝ)` -/

section CanonicalWienerPathGluing

/-- Given a gluing horizon `s : ℝ≥0` and continuous paths `ω₁ ω₂ : C(ℝ≥0, ℝ)`, `gluePath s ω₁ ω₂`
follows `ω₁` on `[0, s]` and appends the centered increment `r ↦ ω₂ (r - s) - ω₂ 0` for `r ≥ s`. -/
def gluePath (s : ℝ≥0) (ω₁ ω₂ : C(ℝ≥0, ℝ)) : C(ℝ≥0, ℝ) :=
  ⟨fun r ↦ ω₁ (min r s) + (ω₂ (r - s) - ω₂ 0), by fun_prop⟩

/-- Definitional equality for `ProbabilityTheory.gluePath`. -/
theorem gluePath_def (s : ℝ≥0) (ω₁ ω₂ : C(ℝ≥0, ℝ)) :
    gluePath s ω₁ ω₂ = ⟨fun r ↦ ω₁ (min r s) + (ω₂ (r - s) - ω₂ 0), by fun_prop⟩ := rfl

/-- Pointwise evaluation of `ProbabilityTheory.gluePath`. -/
@[simp, grind =]
theorem gluePath_apply (s : ℝ≥0) (ω₁ ω₂ : C(ℝ≥0, ℝ)) (r : ℝ≥0) :
    gluePath s ω₁ ω₂ r = ω₁ (min r s) + (ω₂ (r - s) - ω₂ 0) := rfl

/-- On `[0, s]`, `gluePath s ω₁ ω₂` agrees with the prefix path `ω₁`. -/
theorem gluePath_apply_of_le {s r : ℝ≥0} (hr : r ≤ s) (ω₁ ω₂ : C(ℝ≥0, ℝ)) :
    gluePath s ω₁ ω₂ r = ω₁ r := by
  rw [gluePath_apply, min_eq_left hr, tsub_eq_zero_of_le hr, sub_self, add_zero]

/-- On `[s, ∞)`, `gluePath s ω₁ ω₂ r` equals `ω₁ s + (ω₂ (r - s) - ω₂ 0)`. -/
theorem gluePath_apply_of_ge {s r : ℝ≥0} (hr : s ≤ r) (ω₁ ω₂ : C(ℝ≥0, ℝ)) :
    gluePath s ω₁ ω₂ r = ω₁ s + (ω₂ (r - s) - ω₂ 0) := by
  rw [gluePath_apply, min_eq_right hr]

/-- Stopping `gluePath s ω₁ ω₂` at horizon `s` recovers `pathStop s ω₁`. -/
theorem pathStop_gluePath (s : ℝ≥0) (ω₁ ω₂ : C(ℝ≥0, ℝ)) :
    pathStop s (gluePath s ω₁ ω₂) = pathStop s ω₁ := by
  ext r; rw [pathStop_apply, gluePath_apply_of_le (min_le_right r s), pathStop_apply]

/-- When `ω₂ 0 = 0`, shifting `gluePath s ω₁ ω₂` by `s` translates `ω₂` by `ω₁ s`. -/
theorem pathShift_gluePath_of_eval_zero (s : ℝ≥0) (ω₁ : C(ℝ≥0, ℝ)) {ω₂ : C(ℝ≥0, ℝ)}
    (hω₂ : ω₂ 0 = 0) :
    pathShift s (gluePath s ω₁ ω₂) = ContinuousMap.const ℝ≥0 (ω₁ s) + ω₂ := by ext r; simp [hω₂]

/-- For every fixed horizon `s : ℝ≥0`, `(ω₁, ω₂) ↦ gluePath s ω₁ ω₂` is continuous on
`C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ)`. -/
theorem continuous_uncurry_gluePath (s : ℝ≥0) :
    Continuous (fun p : C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ) ↦ gluePath s p.1 p.2) :=
  ContinuousMap.continuous_of_continuous_uncurry _ (by
    have h₁ : Continuous (fun q : (C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ)) × ℝ≥0 ↦ q.1.1 (min q.2 s)) :=
      continuous_eval.comp (continuous_fst.fst.prodMk (continuous_snd.min continuous_const))
    have h₂ : Continuous (fun q : (C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ)) × ℝ≥0 ↦ q.1.2 (q.2 - s)) :=
      continuous_eval.comp (continuous_fst.snd.prodMk (continuous_snd.sub continuous_const))
    have h₃ : Continuous (fun q : (C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ)) × ℝ≥0 ↦ q.1.2 0) :=
      continuous_eval.comp (continuous_fst.snd.prodMk continuous_const)
    exact h₁.add (h₂.sub h₃))

/-- For every fixed horizon `s : ℝ≥0`, `(ω₁, ω₂) ↦ gluePath s ω₁ ω₂` is Borel measurable on
`C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ)`. -/
theorem measurable_uncurry_gluePath (s : ℝ≥0) :
    Measurable (fun p : C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ) ↦ gluePath s p.1 p.2) :=
  (ContinuousMap.measurable_iff_eval_of_dense dense_univ).mpr fun r _ ↦
    ((ContinuousMap.measurable_eval (min r s)).comp measurable_fst).add
      (((ContinuousMap.measurable_eval (r - s)).comp measurable_snd).sub
        ((ContinuousMap.measurable_eval 0).comp measurable_snd))

/-- Bundled continuous trajectory `t ↦ gluedWienerProcess t ω` in `C(ℝ≥0, ℝ)` associated with a
countable sequence of unit-interval paths `ω : ℕ → C(unitInterval, ℝ)`. -/
noncomputable def gluedWienerPath (ω : ℕ → C(unitInterval, ℝ)) : C(ℝ≥0, ℝ) :=
  ⟨fun t ↦ gluedWienerProcess t ω, continuous_gluedWienerProcess ω⟩

/-- Definitional equality for `ProbabilityTheory.gluedWienerPath`. -/
theorem gluedWienerPath_def (ω : ℕ → C(unitInterval, ℝ)) :
    gluedWienerPath ω = ⟨fun t ↦ gluedWienerProcess t ω, continuous_gluedWienerProcess ω⟩ := rfl

/-- Pointwise evaluation of `ProbabilityTheory.gluedWienerPath`. -/
@[simp, grind =]
theorem gluedWienerPath_apply (ω : ℕ → C(unitInterval, ℝ)) (t : ℝ≥0) :
    gluedWienerPath ω t = gluedWienerProcess t ω := rfl

/-- `gluedWienerPath` is Borel measurable from `ℕ → C(unitInterval, ℝ)` to `C(ℝ≥0, ℝ)`. -/
theorem measurable_gluedWienerPath : Measurable gluedWienerPath :=
  (ContinuousMap.measurable_iff_eval_of_dense dense_univ).mpr fun t _ ↦
    measurable_gluedWienerProcess t

/-- Canonical standard Wiener probability measure on `C(ℝ≥0, ℝ)`, defined as the pushforward of
`stdWienerInfinitePi` along `gluedWienerPath`. -/
noncomputable def canonicalWienerMeasure : Measure C(ℝ≥0, ℝ) :=
  stdWienerInfinitePi.map gluedWienerPath

/-- Definitional equality for `ProbabilityTheory.canonicalWienerMeasure`. -/
theorem canonicalWienerMeasure_def :
    canonicalWienerMeasure = stdWienerInfinitePi.map gluedWienerPath := rfl

/-- `canonicalWienerMeasure` is a Borel probability measure on `C(ℝ≥0, ℝ)`. -/
instance instIsProbabilityMeasureCanonicalWienerMeasure :
    IsProbabilityMeasure canonicalWienerMeasure := by
  rw [canonicalWienerMeasure_def]
  exact ⟨by
    rw [Measure.map_apply measurable_gluedWienerPath .univ, preimage_univ, measure_univ]⟩

/-- Under `canonicalWienerMeasure`, the coordinate evaluation process `(t, ω) ↦ ω t` on
`C(ℝ≥0, ℝ)` is a real pre-Brownian motion. -/
theorem isPreBrownianReal_eval_canonicalWienerMeasure :
    IsPreBrownianReal (fun t (ω : C(ℝ≥0, ℝ)) ↦ ω t) canonicalWienerMeasure where
  hasLaw I := by
    have hm : Measurable (fun ω : C(ℝ≥0, ℝ) ↦ I.restrict (ω ·)) :=
      Measurable.of_eval fun i ↦ ContinuousMap.measurable_eval (i : ℝ≥0)
    refine ⟨hm.aemeasurable, ?_⟩
    rw [canonicalWienerMeasure_def, Measure.map_map hm measurable_gluedWienerPath]
    exact (isPreBrownianReal_gluedWienerProcess.hasLaw I).map_eq

/-- Under `canonicalWienerMeasure`, the coordinate evaluation process `(t, ω) ↦ ω t` on
`C(ℝ≥0, ℝ)` is a standard real Brownian motion. -/
theorem isBrownianReal_eval_canonicalWienerMeasure :
    IsBrownianReal (fun t (ω : C(ℝ≥0, ℝ)) ↦ ω t) canonicalWienerMeasure where
  toIsPreBrownianReal := isPreBrownianReal_eval_canonicalWienerMeasure
  cont := .of_forall fun ω ↦ ω.continuous

private lemma isGaussianProcess_sumElim_eval_prod :
    IsGaussianProcess
      (Sum.elim (fun (t : ℝ≥0) (p : C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ)) ↦ p.1 t) (fun t p ↦ p.2 t))
      (canonicalWienerMeasure.prod canonicalWienerMeasure) where
  hasGaussianLaw I := by
    classical
    let Q := canonicalWienerMeasure.prod canonicalWienerMeasure
    let I₁ : Finset ℝ≥0 := I.toLeft
    let I₂ : Finset ℝ≥0 := I.toRight
    have hm₁ : Measurable (fun ω : C(ℝ≥0, ℝ) ↦ I₁.restrict (ω ·)) :=
      Measurable.of_eval fun i ↦ ContinuousMap.measurable_eval (i : ℝ≥0)
    have hm₂ : Measurable (fun ω : C(ℝ≥0, ℝ) ↦ I₂.restrict (ω ·)) :=
      Measurable.of_eval fun i ↦ ContinuousMap.measurable_eval (i : ℝ≥0)
    have h₁ : HasGaussianLaw (fun p : C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ) ↦ I₁.restrict (p.1 ·)) Q :=
      ((isPreBrownianReal_eval_canonicalWienerMeasure.hasLaw I₁).fun_comp
        measurePreserving_fst.hasLaw).hasGaussianLaw
    have h₂ : HasGaussianLaw (fun p : C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ) ↦ I₂.restrict (p.2 ·)) Q :=
      ((isPreBrownianReal_eval_canonicalWienerMeasure.hasLaw I₂).fun_comp
        measurePreserving_snd.hasLaw).hasGaussianLaw
    have hind : IndepFun (fun p : C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ) ↦ I₁.restrict (p.1 ·))
        (fun p : C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ) ↦ I₂.restrict (p.2 ·)) Q :=
      indepFun_prod hm₁ hm₂
    let L : ((I₁ → ℝ) × (I₂ → ℝ)) →L[ℝ] (I → ℝ) :=
      { toFun z i := match i with
          | ⟨Sum.inl r, hi⟩ => z.1 ⟨r, Finset.mem_toLeft.mpr hi⟩
          | ⟨Sum.inr r, hi⟩ => z.2 ⟨r, Finset.mem_toRight.mpr hi⟩
        map_add' _ _ := by ext ⟨r | r, _⟩ <;> rfl
        map_smul' _ _ := by ext ⟨r | r, _⟩ <;> rfl
        cont := by apply continuous_pi; rintro ⟨r | r, _⟩ <;> fun_prop }
    refine ((IndepFun.hasGaussianLaw h₁ h₂ hind).map L).congr (.of_forall fun p ↦ ?_)
    ext ⟨r | r, hi⟩ <;> simp [L]

private lemma isGaussianProcess_gluePath_prod (s : ℝ≥0) :
    IsGaussianProcess (fun t (p : C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ)) ↦ gluePath s p.1 p.2 t)
      (canonicalWienerMeasure.prod canonicalWienerMeasure) := by
  classical
  refine isGaussianProcess_sumElim_eval_prod.of_isGaussianProcess fun t ↦ ?_
  let J : Finset (ℝ≥0 ⊕ ℝ≥0) := {Sum.inl (min t s), Sum.inr (t - s), Sum.inr 0}
  let L : (J → ℝ) →L[ℝ] ℝ :=
    { toFun x := x ⟨Sum.inl (min t s), by simp [J]⟩ +
        (x ⟨Sum.inr (t - s), by simp [J]⟩ - x ⟨Sum.inr 0, by simp [J]⟩)
      map_add' x y := by simp only [Pi.add_apply]; ring
      map_smul' c x := by simp only [Pi.smul_apply, smul_eq_mul, RingHom.id_apply]; ring }
  exact ⟨J, L, fun p ↦ by simp [L, J]⟩

private lemma isPreBrownianReal_gluePath_prod (s : ℝ≥0) :
    IsPreBrownianReal (fun t (p : C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ)) ↦ gluePath s p.1 p.2 t)
      (canonicalWienerMeasure.prod canonicalWienerMeasure) := by
  let Q := canonicalWienerMeasure.prod canonicalWienerMeasure
  have hB := isPreBrownianReal_eval_canonicalWienerMeasure
  have hfst : HasLaw Prod.fst canonicalWienerMeasure Q := measurePreserving_fst.hasLaw
  have hsnd : HasLaw Prod.snd canonicalWienerMeasure Q := measurePreserving_snd.hasLaw
  have hlaw₁ (r : ℝ≥0) : HasLaw (fun p : C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ) ↦ p.1 r) (gaussianReal 0 r) Q :=
    (hB.hasLaw_eval r).fun_comp hfst
  have hlaw₂ (r : ℝ≥0) : HasLaw (fun p : C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ) ↦ p.2 r) (gaussianReal 0 r) Q :=
    (hB.hasLaw_eval r).fun_comp hsnd
  refine (isGaussianProcess_gluePath_prod s).isPreBrownianReal_of_covariance
    (fun t ↦ ?_) (fun t₁ t₂ ht ↦ ?_)
  · have hi₁ (r : ℝ≥0) : Integrable (fun p : C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ) ↦ p.1 r) Q :=
      (hlaw₁ r).hasGaussianLaw.integrable
    have hi₂ (r : ℝ≥0) : Integrable (fun p : C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ) ↦ p.2 r) Q :=
      (hlaw₂ r).hasGaussianLaw.integrable
    have hi_sub : Integrable (fun p : C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ) ↦ p.2 (t - s) - p.2 0) Q :=
      (hi₂ (t - s)).sub (hi₂ 0)
    change ∫ p, p.1 (min t s) + (p.2 (t - s) - p.2 0) ∂Q = 0
    rw [integral_add (hi₁ (min t s)) hi_sub, integral_sub (hi₂ (t - s)) (hi₂ 0),
      (hlaw₁ (min t s)).integral_eq, (hlaw₂ (t - s)).integral_eq, (hlaw₂ 0).integral_eq]
    simp only [integral_id_gaussianReal, add_zero, sub_self]
  · let U (r : ℝ≥0) (p : C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ)) : ℝ := p.1 (min r s)
    let V (r : ℝ≥0) (p : C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ)) : ℝ := p.2 (r - s) - p.2 0
    have hU_mem (r : ℝ≥0) : MemLp (U r) 2 Q := (hlaw₁ (min r s)).hasGaussianLaw.memLp_two
    have hV_mem (r : ℝ≥0) : MemLp (V r) 2 Q :=
      (hlaw₂ (r - s)).hasGaussianLaw.memLp_two.sub (hlaw₂ 0).hasGaussianLaw.memLp_two
    have hm_inc (r : ℝ≥0) : Measurable (fun ω : C(ℝ≥0, ℝ) ↦ ω (r - s) - ω 0) :=
      (ContinuousMap.measurable_eval (r - s)).sub (ContinuousMap.measurable_eval 0)
    have hUV : cov[U t₁, V t₂; Q] = 0 :=
      (indepFun_prod (ContinuousMap.measurable_eval (min t₁ s)) (hm_inc t₂)).covariance_eq_zero
        (hU_mem t₁) (hV_mem t₂)
    have hVU : cov[V t₁, U t₂; Q] = 0 :=
      (indepFun_prod (ContinuousMap.measurable_eval (min t₂ s)) (hm_inc t₁)).symm.covariance_eq_zero
        (hV_mem t₁) (hU_mem t₂)
    have hUU : cov[U t₁, U t₂; Q] = ((min t₁ s : ℝ≥0) : ℝ) := by
      rw [hfst.covariance_fun_comp (ContinuousMap.measurable_eval _).aemeasurable
          (ContinuousMap.measurable_eval _).aemeasurable,
        hB.covariance_eval, min_eq_left (min_le_min_right s ht)]
    have hVV : cov[V t₁, V t₂; Q] = ((t₁ - s : ℝ≥0) : ℝ) := by
      have hm₂ (r : ℝ≥0) : MemLp (fun ω : C(ℝ≥0, ℝ) ↦ ω r) 2 canonicalWienerMeasure :=
        (hB.isGaussianProcess.hasGaussianLaw_eval r).memLp_two
      rw [hsnd.covariance_fun_comp (hm_inc t₁).aemeasurable (hm_inc t₂).aemeasurable,
        covariance_fun_sub_fun_sub (hm₂ (t₁ - s)) (hm₂ 0) (hm₂ (t₂ - s)) (hm₂ 0),
        hB.covariance_eval, hB.covariance_eval, hB.covariance_eval, hB.covariance_eval,
        min_eq_left (tsub_le_tsub_right ht s),
        min_eq_right zero_le, min_eq_left zero_le, min_self]
      simp
    have hsum : min t₁ s + (t₁ - s) = t₁ := by
      rcases le_total t₁ s with hts | hst
      · rw [min_eq_left hts, tsub_eq_zero_of_le hts, add_zero]
      · rw [min_eq_right hst, add_tsub_cancel_of_le hst]
    change cov[U t₁ + V t₁, U t₂ + V t₂; Q] = (t₁ : ℝ)
    rw [covariance_add_left (hU_mem t₁) (hV_mem t₁) ((hU_mem t₂).add (hV_mem t₂)),
      covariance_add_right (hU_mem t₁) (hU_mem t₂) (hV_mem t₂),
      covariance_add_right (hV_mem t₁) (hU_mem t₂) (hV_mem t₂),
      hUU, hUV, hVU, hVV, add_zero, zero_add, ← NNReal.coe_add, hsum]

/-- Pushing `canonicalWienerMeasure.prod canonicalWienerMeasure` forward along
`(ω₁, ω₂) ↦ gluePath s ω₁ ω₂` recovers `canonicalWienerMeasure`. -/
theorem map_gluePath_canonicalWienerMeasure (s : ℝ≥0) :
    (canonicalWienerMeasure.prod canonicalWienerMeasure).map (fun p ↦ gluePath s p.1 p.2) =
      canonicalWienerMeasure := by
  let Q := canonicalWienerMeasure.prod canonicalWienerMeasure
  let g : C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ) → C(ℝ≥0, ℝ) := fun p ↦ gluePath s p.1 p.2
  have hg : Measurable g := measurable_uncurry_gluePath s
  have : IsProbabilityMeasure (Q.map g) :=
    ⟨by rw [Measure.map_apply hg .univ, preimage_univ, measure_univ]⟩
  refine Measure.eq_iff_forall_finset_map_evalFinset_eq.mpr fun I ↦ ?_
  have heval : ContinuousMap.evalFinset I = fun ω : C(ℝ≥0, ℝ) ↦ I.restrict (ω ·) :=
    funext (ContinuousMap.evalFinset_def I)
  rw [Measure.map_map (ContinuousMap.measurable_evalFinset I) hg, heval]
  exact ((isPreBrownianReal_gluePath_prod s).hasLaw I).map_eq.trans
    (isPreBrownianReal_eval_canonicalWienerMeasure.hasLaw I).map_eq.symm

/-- Disintegrating a `canonicalWienerMeasure`-integrable functional `F : C(ℝ≥0, ℝ) → ℝ` across an
independent prefix and increment at horizon `s : ℝ≥0` via `gluePath s`. -/
theorem integral_canonicalWienerMeasure_gluePath (s : ℝ≥0) {F : C(ℝ≥0, ℝ) → ℝ}
    (hF_meas : Measurable F) (hF_int : Integrable F canonicalWienerMeasure) :
    ∫ ω, F ω ∂canonicalWienerMeasure =
      ∫ ω₁, (∫ ω₂, F (gluePath s ω₁ ω₂) ∂canonicalWienerMeasure) ∂canonicalWienerMeasure := by
  let Q := canonicalWienerMeasure.prod canonicalWienerMeasure
  let g : C(ℝ≥0, ℝ) × C(ℝ≥0, ℝ) → C(ℝ≥0, ℝ) := fun p ↦ gluePath s p.1 p.2
  have hg : Measurable g := measurable_uncurry_gluePath s
  have hmap : Q.map g = canonicalWienerMeasure := map_gluePath_canonicalWienerMeasure s
  have hFg_int : Integrable (F ∘ g) Q := by
    rw [← integrable_map_measure hF_meas.aestronglyMeasurable hg.aemeasurable, hmap]
    exact hF_int
  calc ∫ ω, F ω ∂canonicalWienerMeasure
        = ∫ ω, F ω ∂(Q.map g) := by rw [hmap]
    _ = ∫ p, F (g p) ∂Q := integral_map hg.aemeasurable hF_meas.aestronglyMeasurable
    _ = ∫ ω₁, (∫ ω₂, F (gluePath s ω₁ ω₂) ∂canonicalWienerMeasure) ∂canonicalWienerMeasure :=
        integral_prod (F ∘ g) hFg_int

end CanonicalWienerPathGluing

/-! ### Translated Wiener path law family and separation witnesses -/

section WienerPathLaw

/-- Translated standard Wiener path law family on `ℝ`, assigning to each initial state `x : ℝ` the
pushforward of `canonicalWienerMeasure` under `ω ↦ ContinuousMap.const ℝ≥0 x + ω`. -/
noncomputable def wienerPathLaw (x : ℝ) : Measure C(ℝ≥0, ℝ) :=
  canonicalWienerMeasure.map (fun ω ↦ ContinuousMap.const ℝ≥0 x + ω)

/-- Definitional equality for `ProbabilityTheory.wienerPathLaw`. -/
theorem wienerPathLaw_def (x : ℝ) :
    wienerPathLaw x = canonicalWienerMeasure.map (fun ω ↦ ContinuousMap.const ℝ≥0 x + ω) := rfl

/-- Evaluation of `ProbabilityTheory.wienerPathLaw` on a measurable set of continuous paths. -/
@[simp, grind =]
theorem wienerPathLaw_apply (x : ℝ) {s : Set C(ℝ≥0, ℝ)} (hs : MeasurableSet s) :
    wienerPathLaw x s = canonicalWienerMeasure ((fun ω ↦ ContinuousMap.const ℝ≥0 x + ω) ⁻¹' s) :=
  Measure.map_apply (by fun_prop) hs

/-- For every initial state `x : ℝ`, `wienerPathLaw x` is a probability measure on `C(ℝ≥0, ℝ)`. -/
instance instIsProbabilityMeasureWienerPathLaw (x : ℝ) :
    IsProbabilityMeasure (wienerPathLaw x) := by
  rw [wienerPathLaw_def]
  exact ⟨by
    rw [Measure.map_apply (by fun_prop) .univ, preimage_univ, measure_univ]⟩

private lemma measurable_wienerPathLaw : Measurable wienerPathLaw := by
  refine Measure.measurable_of_measurable_coe _ fun s hs ↦ ?_
  let E : Set (ℝ × C(ℝ≥0, ℝ)) :=
    (fun p : ℝ × C(ℝ≥0, ℝ) ↦ ContinuousMap.const ℝ≥0 p.1 + p.2) ⁻¹' s
  have htr : Continuous (fun p : ℝ × C(ℝ≥0, ℝ) ↦ ContinuousMap.const ℝ≥0 p.1 + p.2) := by
    have : Continuous (ContinuousMap.const ℝ≥0 : ℝ → C(ℝ≥0, ℝ)) :=
      ContinuousMap.continuous_of_continuous_uncurry _ continuous_fst
    fun_prop
  have hE : MeasurableSet E := htr.measurable hs
  have heq : (fun x : ℝ ↦ wienerPathLaw x s) =
      fun x ↦ ∫⁻ ω, E.indicator 1 (x, ω) ∂canonicalWienerMeasure := by
    ext x
    rw [wienerPathLaw_apply x hs]
    have hpre : (fun ω ↦ ContinuousMap.const ℝ≥0 x + ω) ⁻¹' s = Prod.mk x ⁻¹' E := rfl
    have hind : (fun ω ↦ E.indicator (1 : ℝ × C(ℝ≥0, ℝ) → ℝ≥0∞) (x, ω)) =
        (Prod.mk x ⁻¹' E).indicator 1 := by
      ext ω
      by_cases h : (x, ω) ∈ E <;> simp [h]
    rw [hpre, hind, lintegral_indicator_one (hE.preimage measurable_prodMk_left)]
  rw [heq]
  exact (measurable_const.indicator hE).lintegral_prod_right'

/-- Under `wienerPathLaw x`, coordinate evaluation `ω ↦ ω t` at time `t : ℝ≥0` has Gaussian law
`gaussianReal x t`. -/
theorem hasLaw_eval_wienerPathLaw (x : ℝ) (t : ℝ≥0) :
    HasLaw (fun ω : C(ℝ≥0, ℝ) ↦ ω t) (gaussianReal x t) (wienerPathLaw x) := by
  refine ⟨(ContinuousMap.measurable_eval t).aemeasurable, ?_⟩
  rw [wienerPathLaw_def, Measure.map_map (ContinuousMap.measurable_eval t) (by fun_prop)]
  have hcomp : ((fun ω : C(ℝ≥0, ℝ) ↦ ω t) ∘ fun ω ↦ ContinuousMap.const ℝ≥0 x + ω) =
      (x + ·) ∘ fun ω : C(ℝ≥0, ℝ) ↦ ω t := by ext ω; simp
  rw [hcomp, ← Measure.map_map (measurable_const_add x) (ContinuousMap.measurable_eval t),
    (isPreBrownianReal_eval_canonicalWienerMeasure.hasLaw_eval t).map_eq,
    gaussianReal_map_const_add, zero_add]

/-- The translated standard Wiener path law family `wienerPathLaw` on `ℝ` is a Markov path law
family. -/
theorem isMarkovPathLawFamily_wienerPathLaw : IsMarkovPathLawFamily wienerPathLaw := by
  have hW := isPreBrownianReal_eval_canonicalWienerMeasure
  refine ⟨fun _ ↦ inferInstance, fun x ↦ ?_, measurable_wienerPathLaw,
    fun s x G H M₁ M₂ hG hH hG_bdd hH_bdd ↦ ?_⟩
  · have hmeas : MeasurableSet {ω : C(ℝ≥0, ℝ) | ω 0 = x} :=
      measurableSet_eq_fun (ContinuousMap.measurable_eval 0) measurable_const
    rw [wienerPathLaw_def, ae_map_iff (by fun_prop) hmeas]
    filter_upwards [hW.eval_zero_ae_eq_zero] with ω hω0
    simp [hω0]
  · let κ : Kernel ℝ C(ℝ≥0, ℝ) := ⟨wienerPathLaw, measurable_wienerPathLaw⟩
    have : IsMarkovKernel κ := ⟨fun y ↦ by dsimp [κ]; infer_instance⟩
    have hL_meas : Measurable (fun ω : C(ℝ≥0, ℝ) ↦ G (pathStop s ω) * H (pathShift s ω)) :=
      (hG.comp (measurable_pathStop s)).mul (hH.comp (measurable_pathShift s))
    have hF_meas : Measurable (fun ω : C(ℝ≥0, ℝ) ↦
        G (pathStop s (ContinuousMap.const ℝ≥0 x + ω)) *
          H (pathShift s (ContinuousMap.const ℝ≥0 x + ω))) :=
      hL_meas.comp (by fun_prop)
    have hM₁ : 0 ≤ M₁ := (abs_nonneg _).trans (hG_bdd 0)
    have hF_int : Integrable (fun ω : C(ℝ≥0, ℝ) ↦
        G (pathStop s (ContinuousMap.const ℝ≥0 x + ω)) *
          H (pathShift s (ContinuousMap.const ℝ≥0 x + ω))) canonicalWienerMeasure :=
      Integrable.mono' (integrable_const (M₁ * M₂)) hF_meas.aestronglyMeasurable
        (Filter.Eventually.of_forall fun ω ↦ by
          rw [Real.norm_eq_abs, abs_mul]
          exact mul_le_mul (hG_bdd _) (hH_bdd _) (abs_nonneg _) hM₁)
    have hR_meas : Measurable (fun ω : C(ℝ≥0, ℝ) ↦
        G (pathStop s ω) * ∫ ω', H ω' ∂wienerPathLaw (ω s)) :=
      (hG.comp (measurable_pathStop s)).mul
        ((hH.stronglyMeasurable.integral_kernel (κ := κ)).measurable.comp
          (ContinuousMap.measurable_eval s))
    rw [wienerPathLaw_def, integral_map (by fun_prop) hL_meas.aestronglyMeasurable,
      integral_map (by fun_prop) hR_meas.aestronglyMeasurable,
      integral_canonicalWienerMeasure_gluePath s hF_meas hF_int]
    refine integral_congr_ae (Filter.Eventually.of_forall fun ω₁ ↦ ?_)
    have hstop_eq (ω₂ : C(ℝ≥0, ℝ)) :
        pathStop s (ContinuousMap.const ℝ≥0 x + gluePath s ω₁ ω₂) =
          pathStop s (ContinuousMap.const ℝ≥0 x + ω₁) := by
      ext r; simp [gluePath_apply_of_le (min_le_right r s)]
    have hae_shift : (fun ω₂ ↦ G (pathStop s (ContinuousMap.const ℝ≥0 x + gluePath s ω₁ ω₂)) *
          H (pathShift s (ContinuousMap.const ℝ≥0 x + gluePath s ω₁ ω₂))) =ᵐ[canonicalWienerMeasure]
        fun ω₂ ↦ G (pathStop s (ContinuousMap.const ℝ≥0 x + ω₁)) *
          H (ContinuousMap.const ℝ≥0 ((ContinuousMap.const ℝ≥0 x + ω₁) s) + ω₂) := by
      filter_upwards [hW.eval_zero_ae_eq_zero] with ω₂ hω₂0
      rw [hstop_eq]; congr 2; ext r; simp [hω₂0, add_assoc]
    dsimp only
    rw [integral_congr_ae hae_shift, integral_const_mul, wienerPathLaw_def,
      integral_map (by fun_prop) hH.aestronglyMeasurable]

private lemma gaussianPDFReal_ball_le {t : ℝ≥0} (ht : 0 < t) (x₀ : ℝ)
    {x : ℝ} (hx : x ∈ Metric.ball x₀ 1) (y : ℝ) :
    gaussianPDFReal x t y ≤
      Real.sqrt 2 * Real.exp (1 / (2 * (t : ℝ))) * gaussianPDFReal x₀ (2 * t) y := by
  have htR : (0 : ℝ) < (t : ℝ) := ht
  have h4t : (0 : ℝ) < 4 * (t : ℝ) := by positivity
  rw [Metric.mem_ball, Real.dist_eq] at hx
  have hdx : (x - x₀) ^ 2 ≤ 1 := by nlinarith [(abs_lt.mp hx).1, (abs_lt.mp hx).2]
  have hdiv : -(y - x) ^ 2 * 2 ≤ 2 - (y - x₀) ^ 2 := by nlinarith [sq_nonneg (y - 2 * x + x₀)]
  have hexp : -(y - x) ^ 2 / (2 * (t : ℝ)) ≤
      1 / (2 * (t : ℝ)) + -(y - x₀) ^ 2 / (2 * ((2 * t : ℝ≥0) : ℝ)) := by
    calc -(y - x) ^ 2 / (2 * (t : ℝ)) = (-(y - x) ^ 2 * 2) / (4 * (t : ℝ)) := by field_simp; ring
      _ ≤ (2 - (y - x₀) ^ 2) / (4 * (t : ℝ)) := div_le_div_of_nonneg_right hdiv h4t.le
      _ = 1 / (2 * (t : ℝ)) + -(y - x₀) ^ 2 / (2 * ((2 * t : ℝ≥0) : ℝ)) := by
          push_cast; field_simp; ring
  have hmul_pi : 2 * Real.pi * (2 * (t : ℝ)) = 2 * (2 * Real.pi * (t : ℝ)) := by ring
  have hsqrt : (Real.sqrt (2 * Real.pi * (t : ℝ)))⁻¹ =
      Real.sqrt 2 * (Real.sqrt (2 * Real.pi * ((2 * t : ℝ≥0) : ℝ)))⁻¹ := by
    push_cast
    rw [hmul_pi, Real.sqrt_mul zero_le_two, mul_inv,
      mul_inv_cancel_left₀ (Real.sqrt_ne_zero'.mpr zero_lt_two)]
  rw [gaussianPDFReal_def, gaussianPDFReal_def]; dsimp only; rw [hsqrt]
  calc Real.sqrt 2 * (Real.sqrt (2 * Real.pi * ↑(2 * t)))⁻¹ * Real.exp (-(y - x) ^ 2 / (2 * ↑t))
        ≤ Real.sqrt 2 * (Real.sqrt (2 * Real.pi * ↑(2 * t)))⁻¹ *
            Real.exp (1 / (2 * ↑t) + -(y - x₀) ^ 2 / (2 * ↑(2 * t))) :=
          mul_le_mul_of_nonneg_left (Real.exp_le_exp.mpr hexp) (by positivity)
    _ = Real.sqrt 2 * Real.exp (1 / (2 * ↑t)) *
          ((Real.sqrt (2 * Real.pi * ↑(2 * t)))⁻¹ *
            Real.exp (-(y - x₀) ^ 2 / (2 * ↑(2 * t)))) := by
        rw [Real.exp_add]; ring

/-- The translated standard Wiener path law family `wienerPathLaw` on `ℝ` is a strong Feller path
family. -/
theorem isStrongFellerPathFamily_wienerPathLaw : IsStrongFellerPathFamily wienerPathLaw := by
  intro t ht f M hf hf_bdd
  have hM : 0 ≤ M := (abs_nonneg _).trans (hf_bdd 0)
  have heq : (fun x : ℝ ↦ ∫ ω, f (ω t) ∂wienerPathLaw x) =
      fun x ↦ ∫ y, gaussianPDFReal x t y * f y := by
    ext x
    rw [← integral_map (ContinuousMap.measurable_eval t).aemeasurable hf.aestronglyMeasurable,
      (hasLaw_eval_wienerPathLaw x t).map_eq, integral_gaussianReal_eq_integral_smul ht.ne']
    simp [smul_eq_mul]
  rw [heq, continuous_iff_continuousAt]
  intro x₀
  let C : ℝ := M * (Real.sqrt 2 * Real.exp (1 / (2 * (t : ℝ))))
  refine continuousAt_of_dominated
    (bound := fun y ↦ C * gaussianPDFReal x₀ (2 * t) y) ?_ ?_
    ((integrable_gaussianPDFReal x₀ (2 * t)).const_mul C) ?_
  · exact Filter.Eventually.of_forall fun x ↦
      ((measurable_gaussianPDFReal x t).mul hf).aestronglyMeasurable
  · filter_upwards [Metric.ball_mem_nhds x₀ zero_lt_one] with x hx
    refine Filter.Eventually.of_forall fun y ↦ ?_
    rw [Real.norm_eq_abs, abs_mul, abs_of_nonneg (gaussianPDFReal_nonneg x t y)]
    calc gaussianPDFReal x t y * |f y|
          ≤ (Real.sqrt 2 * Real.exp (1 / (2 * (t : ℝ))) * gaussianPDFReal x₀ (2 * t) y) * M :=
            mul_le_mul (gaussianPDFReal_ball_le ht x₀ hx y) (hf_bdd y) (abs_nonneg _)
              (mul_nonneg (by positivity) (gaussianPDFReal_nonneg x₀ (2 * t) y))
      _ = C * gaussianPDFReal x₀ (2 * t) y := by dsimp only [C]; ring
  · refine Filter.Eventually.of_forall fun y ↦ ?_
    have hc : Continuous (fun x : ℝ ↦ gaussianPDFReal x t y * f y) := by
      simp only [gaussianPDFReal_def]; fun_prop
    exact hc.continuousAt

end WienerPathLaw

section MarkovPathLawWitnesses

/-- On `ℝ` with the Euclidean topology, the deterministic constant-path family `constPathLaw` is
not a strong Feller path family. -/
theorem not_isStrongFellerPathFamily_constPathLaw_real :
    ¬ IsStrongFellerPathFamily (constPathLaw (S := ℝ)) := by
  intro hSF
  let f : ℝ → ℝ := (Ici (0 : ℝ)).indicator 1
  have hf_meas : Measurable f := measurable_const.indicator measurableSet_Ici
  have hf_bdd (y : ℝ) : |f y| ≤ 1 := by by_cases hy : y ∈ Ici (0 : ℝ) <;> simp [f, hy]
  have hcont := hSF (1 : ℝ≥0) zero_lt_one f 1 hf_meas hf_bdd
  have heq : (fun x : ℝ ↦ ∫ ω, f (ω 1) ∂constPathLaw x) = f := by ext x; simp [constPathLaw_def]
  rw [heq] at hcont
  have hf0 : f 0 = 1 := by simp [f]
  have hlim : Filter.Tendsto f (𝓝 (0 : ℝ)) (𝓝 (1 : ℝ)) := hf0 ▸ hcont.continuousAt
  have hneg : Filter.Tendsto (fun n : ℕ ↦ -(1 / ((n : ℝ) + 1))) Filter.atTop (𝓝 (0 : ℝ)) := by
    simpa using (tendsto_one_div_add_atTop_nhds_zero_nat (𝕜 := ℝ)).neg
  have hval : (fun n : ℕ ↦ f (-(1 / ((n : ℝ) + 1)))) = fun _ ↦ (0 : ℝ) := by
    ext n
    have hpos : (0 : ℝ) < (n : ℝ) + 1 := by positivity
    simp only [f, indicator_apply, mem_Ici, Pi.one_apply, ite_eq_right_iff,
      one_ne_zero, imp_false]
    linarith [div_pos one_pos hpos]
  have hzero : Filter.Tendsto (fun n : ℕ ↦ f (-(1 / ((n : ℝ) + 1)))) Filter.atTop (𝓝 (0 : ℝ)) :=
    hval ▸ tendsto_const_nhds
  exact one_ne_zero (tendsto_nhds_unique (hlim.comp hneg) hzero)

/-- On `ℝ`, the state-independent Dirac path family concentrated at the zero trajectory is not a
Markov path law family. -/
theorem not_isMarkovPathLawFamily_const_real :
    ¬ IsMarkovPathLawFamily (fun _ : ℝ ↦ Measure.dirac (ContinuousMap.const ℝ≥0 (0 : ℝ))) := by
  intro hM
  have hae := hM.ae_eval_zero_eq 1
  have hmeas : MeasurableSet {ω : C(ℝ≥0, ℝ) | ω 0 = (1 : ℝ)} :=
    measurableSet_eq_fun (ContinuousMap.measurable_eval 0) measurable_const
  rw [ae_dirac_iff hmeas] at hae; exact zero_ne_one hae

/-- Positive witness on `ℝ`: there exists a Markov path law family on `C(ℝ≥0, ℝ)`. -/
theorem exists_isMarkovPathLawFamily_real :
    ∃ P : ℝ → Measure C(ℝ≥0, ℝ), IsMarkovPathLawFamily P :=
  ⟨wienerPathLaw, isMarkovPathLawFamily_wienerPathLaw⟩

/-- Negative witness on `ℝ`: there exists a family of probability measures on `C(ℝ≥0, ℝ)` that is
not a Markov path law family. -/
theorem exists_not_isMarkovPathLawFamily_real :
    ∃ P : ℝ → Measure C(ℝ≥0, ℝ), (∀ x, IsProbabilityMeasure (P x)) ∧ ¬ IsMarkovPathLawFamily P :=
  ⟨fun _ ↦ Measure.dirac (ContinuousMap.const ℝ≥0 0), fun _ ↦ inferInstance,
    not_isMarkovPathLawFamily_const_real⟩

/-- Positive witness on `ℝ`: there exists a family of probability measures on `C(ℝ≥0, ℝ)` that is
a strong Feller path family. -/
theorem exists_isStrongFellerPathFamily_real :
    ∃ P : ℝ → Measure C(ℝ≥0, ℝ),
      (∀ x, IsProbabilityMeasure (P x)) ∧ IsStrongFellerPathFamily P :=
  ⟨wienerPathLaw, fun _ ↦ inferInstance, isStrongFellerPathFamily_wienerPathLaw⟩

/-- Separation witness on `ℝ`: there exists a Markov path law family on `C(ℝ≥0, ℝ)` that fails to
be a strong Feller path family. -/
theorem exists_isMarkovPathLawFamily_and_not_isStrongFellerPathFamily_real :
    ∃ P : ℝ → Measure C(ℝ≥0, ℝ), IsMarkovPathLawFamily P ∧ ¬ IsStrongFellerPathFamily P :=
  ⟨constPathLaw, isMarkovPathLawFamily_constPathLaw,
    not_isStrongFellerPathFamily_constPathLaw_real⟩

/-- Separation witness on `ℝ`: there exists a strong Feller family of probability measures on
`C(ℝ≥0, ℝ)` that fails to be a Markov path law family. -/
theorem exists_not_isMarkovPathLawFamily_and_isStrongFellerPathFamily_real :
    ∃ P : ℝ → Measure C(ℝ≥0, ℝ),
      (∀ x, IsProbabilityMeasure (P x)) ∧
        ¬ IsMarkovPathLawFamily P ∧ IsStrongFellerPathFamily P :=
  ⟨fun _ ↦ Measure.dirac (ContinuousMap.const ℝ≥0 0), fun _ ↦ inferInstance,
    not_isMarkovPathLawFamily_const_real, isStrongFellerPathFamily_const _⟩

/-- Non-vacuity witness: there exists a nontrivial non-discrete Borel topological state space `S`
carrying a path law family `P` that is simultaneously Markov and strong Feller. -/
theorem exists_isMarkovPathLawFamily_and_isStrongFellerPathFamily :
    ∃ (S : Type) (_ : TopologicalSpace S) (_ : MeasurableSpace S) (_ : BorelSpace S)
      (_ : Nontrivial S) (P : S → Measure C(ℝ≥0, S)),
      ¬ DiscreteTopology S ∧ IsMarkovPathLawFamily P ∧ IsStrongFellerPathFamily P :=
  ⟨ℝ, inferInstance, inferInstance, inferInstance, inferInstance, wienerPathLaw,
    fun _ ↦ not_isOpen_singleton (0 : ℝ) (isOpen_discrete _),
    isMarkovPathLawFamily_wienerPathLaw, isStrongFellerPathFamily_wienerPathLaw⟩

end MarkovPathLawWitnesses

end ProbabilityTheory
