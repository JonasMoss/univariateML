module

public import Asymptotics.Uniform.AnyFunction
import Mathlib.Tactic

set_option linter.style.header false

/-! # The uniform cutoff for every function of the parameters

The last part of Theorem 27 of `dev/research/uniform-wilks/interest.md`. Let `LL n θ ω θ'` be the
log likelihood ratio of `θ'` against the truth `θ`. Suppose that every sequence of truths has a
subsequence along which the family has a limit `ℓ` in the sense of (H1) to (H3)
(`FamilyLimitData`). Then, for every function `φ` of the parameters with visible limits of its level
sets,

* `mem_limitLaws_fiberStat_iff`: the limit laws of the statistic for `φ` are the laws of
  `2 (sup ℓ - sup_F ℓ)` for the pairs `(ℓ, F)` that arise;
* `cStar_fiberStat_eq`: `cStar` is the supremum of their upper quantiles.

Without any limits, `valid_fiberStat_of_valid_full` says that a valid cutoff for the whole
parameter is valid for every function, and `cStar_fiberStat_le` is the same for `cStar`.

## Deviations

* (H1) is a coupling, as explained in `AnyFunction`.
* The pairs `(ℓ, F)` may be restricted to a class `𝒜` of limits that is large enough to cover some
  subsequence of every sequence of truths. So one may use the limits that one has found
  and need not know that there are no others. The written statement is the
  case where `𝒜` has all limits.
* The level `α` is arbitrary. The written theorem has `α = 0.05`.
* Truths and members have the same type `Θ n`.
-/

public section

open Filter Set Topology MeasureTheory
open scoped ENNReal

universe u v

namespace Asymptotics.Uniform

variable {Ω : ℕ → Type*} [∀ n, MeasurableSpace (Ω n)] {Θ : ℕ → Type*}
  {P : ∀ n, Θ n → Measure (Ω n)} [∀ n θ, IsProbabilityMeasure (P n θ)]
  {LL : ∀ n, Θ n → Ω n → Θ n → EReal} {Φ : ℕ → Type*} {φ : ∀ n, Θ n → Φ n} {α c : ℝ≥0∞}

/-- The likelihood ratio statistic for the value of `φ` at the truth `θ`. -/
@[expose] noncomputable def fiberStat (LL : ∀ n, Θ n → Ω n → Θ n → EReal) (φ : ∀ n, Θ n → Φ n)
    (n : ℕ) (θ : Θ n) (ω : Ω n) : ℝ≥0∞ :=
  lrStat (LL n θ ω) univ {θ' | φ n θ' = φ n θ}

omit [∀ n, MeasurableSpace (Ω n)] in
/-- The statistic for a function is at most the one for the whole parameter. -/
theorem fiberStat_le_full (n : ℕ) (θ : Θ n) (ω : Ω n) :
    fiberStat LL φ n θ ω ≤ fiberStat LL (fun _ ↦ id) n θ ω :=
  lrStat_anti_null (fun _ h ↦ congrArg (φ n) h) (subset_univ _)

omit [∀ n θ, IsProbabilityMeasure (P n θ)] in
/-- **A cutoff that is valid for the whole parameter is valid for every function.** This needs no
limit theory and no measurability. -/
theorem valid_fiberStat_of_valid_full (φ : ∀ n, Θ n → Φ n)
    (h : Valid P (fiberStat LL fun _ ↦ id) α c) : Valid P (fiberStat LL φ) α c :=
  (limsup_le_limsup (.of_forall fun n ↦ iSup_mono fun θ ↦ measure_mono fun ω hω ↦
    lt_of_lt_of_le hω (fiberStat_le_full n θ ω))).trans h

/-- The uniform cutoff for a function is at most the one for the whole parameter. -/
theorem cStar_fiberStat_le (hD : ∀ n θ, AEMeasurable (fiberStat LL φ n θ) (P n θ))
    (hD' : ∀ n θ, AEMeasurable (fiberStat LL (fun _ ↦ id) n θ) (P n θ)) :
    cStar P (fiberStat LL φ) α ≤ cStar P (fiberStat LL fun _ ↦ id) α := by
  rw [cStar_eq_sInf_valid hD, cStar_eq_sInf_valid hD']
  exact sInf_le_sInf fun c hc ↦ valid_fiberStat_of_valid_full φ hc

/-- A limit of the family along the truths `θ k` at the sample sizes `ψ k`: a parameter space `H`, a
chart, a random function `ℓ` and the conditions (H1) to (H3). -/
structure FamilyLimitData (P : ∀ n, Θ n → Measure (Ω n)) [∀ n θ, IsProbabilityMeasure (P n θ)]
    (LL : ∀ n, Θ n → Ω n → Θ n → EReal) (ψ : ℕ → ℕ) (θ : ∀ k, Θ (ψ k)) where
  /-- The parameter space of the limit. -/
  H : Type u
  [topology : TopologicalSpace H]
  [secondCountable : SecondCountableTopology H]
  /-- The sample space of the limit. -/
  Ω' : Type v
  [measurableSpace : MeasurableSpace Ω']
  /-- The law of the limit sample. -/
  μ : Measure Ω'
  [isProbability : IsProbabilityMeasure μ]
  /-- The sets of chart points. -/
  T : ℕ → Set H
  /-- The charts. -/
  p : ∀ k, H → Θ (ψ k)
  /-- The chart points of the truths. -/
  o : ℕ → H
  /-- The limit of the truths. -/
  o' : H
  /-- The limit of the log likelihood ratios. -/
  ℓ : Ω' → H → EReal
  isLimit : FamilyLimit (fun k ↦ P (ψ k) (θ k)) (fun k ↦ LL (ψ k) (θ k)) θ T p o o' μ ℓ

attribute [instance] FamilyLimitData.topology FamilyLimitData.secondCountable
  FamilyLimitData.measurableSpace FamilyLimitData.isProbability

/-- `F` is a limit of the level sets of `φ` through the truth, along a subsequence. -/
@[expose] def FamilyLimitData.IsLevelLimit {ψ : ℕ → ℕ} {θ : ∀ k, Θ (ψ k)}
    (A : FamilyLimitData.{u, v} P LL ψ θ) (φ : ∀ n, Θ n → Φ n) (F : Set A.H) : Prop :=
  ∃ χ : ℕ → ℕ, StrictMono χ ∧ SetTendsto
    (fun k ↦ {t ∈ A.T (χ k) | φ (ψ (χ k)) (A.p (χ k) t) = φ (ψ (χ k)) (θ (χ k))}) F atTop

/-- The law of the limit statistic for the null `F`. -/
@[expose] noncomputable def FamilyLimitData.statLaw {ψ : ℕ → ℕ} {θ : ∀ k, Θ (ψ k)}
    (A : FamilyLimitData.{u, v} P LL ψ θ) (F : Set A.H) : Measure ℝ≥0∞ :=
  A.μ.map fun ω ↦ lrStat (A.ℓ ω) univ F

/-- The laws of the limit statistics of `φ`, over the limits of the family in the class `𝒜` and
the limits `F` of the level sets. -/
@[expose] def pairLaws
    (𝒜 : ∀ (ψ : ℕ → ℕ) (θ : ∀ k, Θ (ψ k)), Set (FamilyLimitData.{u, v} P LL ψ θ))
    (φ : ∀ n, Θ n → Φ n) : Set (Measure ℝ≥0∞) :=
  {Q | ∃ (ψ : ℕ → ℕ) (θ : ∀ k, Θ (ψ k)), StrictMono ψ ∧ ∃ A ∈ 𝒜 ψ θ, ∃ F,
    A.IsLevelLimit φ F ∧ Q = A.statLaw F}

variable {𝒜 : ∀ (ψ : ℕ → ℕ) (θ : ∀ k, Θ (ψ k)), Set (FamilyLimitData.{u, v} P LL ψ θ)}

/-- **The limit laws of the statistic for any function** are the laws of the limit statistics over
the pairs `(ℓ, F)` that arise. -/
theorem mem_limitLaws_fiberStat_iff
    (hD : ∀ n θ, AEMeasurable (fiberStat LL φ n θ) (P n θ))
    (hlim : ∀ (ψ : ℕ → ℕ) (θ : ∀ k, Θ (ψ k)), StrictMono ψ →
      ∃ χ : ℕ → ℕ, StrictMono χ ∧ (𝒜 (fun k ↦ ψ (χ k)) fun k ↦ θ (χ k)).Nonempty)
    (hvis : ∀ (ψ : ℕ → ℕ) (θ : ∀ k, Θ (ψ k)), StrictMono ψ → ∀ A ∈ 𝒜 ψ θ, ∀ F,
      A.IsLevelLimit φ F → Visible A.μ A.ℓ F) {Q : ProbabilityMeasure ℝ≥0∞} :
    Q ∈ limitLaws P (fiberStat LL φ) ↔ (Q : Measure ℝ≥0∞) ∈ pairLaws 𝒜 φ := by
  constructor
  · rintro ⟨ψ, θ, hψ, hQ⟩
    obtain ⟨χ, hχ, A, hA⟩ := hlim ψ θ hψ
    obtain ⟨κ, hκ, F, -, hF⟩ := exists_subseq_setTendsto fun k ↦
      {t ∈ A.T k | φ (ψ (χ k)) (A.p k t) = φ (ψ (χ k)) (θ (χ k))}
    have hF' : A.IsLevelLimit φ F := ⟨κ, hκ, hF⟩
    refine ⟨fun k ↦ ψ (χ k), fun k ↦ θ (χ k), hψ.comp hχ, A, hA, F, hF', ?_⟩
    have h1 := (A.isLimit.tendstoInDistribution_fiber (fun k ↦ φ (ψ (χ k))) hκ hF
      (hvis _ _ (hψ.comp hχ) A hA F hF') fun k ↦ hD _ _).2.1
    have h2 := tendstoInDistribution_subseq hQ (hχ.comp hκ)
    have h3 := tendstoInDistribution_unique _ h2 h1
    rwa [Measure.map_id] at h3
  · rintro ⟨ψ, θ, hψ, A, hA, F, hF, hQ⟩
    have hv := hvis ψ θ hψ A hA F hF
    obtain ⟨κ, hκ, hF⟩ := hF
    have h1 := (A.isLimit.tendstoInDistribution_fiber (fun k ↦ φ (ψ k)) hκ hF hv
      fun k ↦ hD _ _).2.1
    refine ⟨fun k ↦ ψ (κ k), fun k ↦ θ (κ k), hψ.comp hκ, h1.forall_aemeasurable,
      aemeasurable_id, ?_⟩
    have he : (⟨(Q : Measure ℝ≥0∞).map id, inferInstance⟩ : ProbabilityMeasure ℝ≥0∞) =
        ⟨A.μ.map fun ω ↦ lrStat (A.ℓ ω) univ F, inferInstance⟩ :=
      Subtype.ext (Measure.map_id.trans hQ)
    rw [he]
    exact h1.tendsto

/-- **Theorem 27, the uniform cutoff.** If (H1) to (H3) hold along a subsequence of every
sequence of truths, with limits in the class `𝒜`, and the limits of the level sets of `φ` are
visible, then the smallest uniformly valid cutoff for `φ` is the supremum of the upper `α`
quantiles of `2 (sup ℓ - sup_F ℓ)` over all pairs `(ℓ, F)` that arise. -/
theorem cStar_fiberStat_eq
    (hD : ∀ n θ, AEMeasurable (fiberStat LL φ n θ) (P n θ))
    (hlim : ∀ (ψ : ℕ → ℕ) (θ : ∀ k, Θ (ψ k)), StrictMono ψ →
      ∃ χ : ℕ → ℕ, StrictMono χ ∧ (𝒜 (fun k ↦ ψ (χ k)) fun k ↦ θ (χ k)).Nonempty)
    (hvis : ∀ (ψ : ℕ → ℕ) (θ : ∀ k, Θ (ψ k)), StrictMono ψ → ∀ A ∈ 𝒜 ψ θ, ∀ F,
      A.IsLevelLimit φ F → Visible A.μ A.ℓ F) :
    cStar P (fiberStat LL φ) α = ⨆ Q ∈ pairLaws 𝒜 φ, upperQuantile α Q := by
  have key {Q : ProbabilityMeasure ℝ≥0∞} := mem_limitLaws_fiberStat_iff hD hlim hvis (Q := Q)
  refine le_antisymm (iSup₂_le fun Q hQ ↦ ?_) (iSup₂_le fun Q hQ ↦ ?_)
  · exact le_biSup (fun Q ↦ upperQuantile α Q) (key.mp hQ)
  · obtain ⟨ψ, θ, hψ, A, hA, F, hF, rfl⟩ := id hQ
    have hp : IsProbabilityMeasure (A.statLaw F) := by
      unfold FamilyLimitData.statLaw
      infer_instance
    exact le_iSup₂ (f := fun L (_ : L ∈ limitLaws P (fiberStat LL φ)) ↦
      upperQuantile α (L : Measure ℝ≥0∞)) ⟨_, hp⟩ (key.mpr hQ)

end Asymptotics.Uniform

end
