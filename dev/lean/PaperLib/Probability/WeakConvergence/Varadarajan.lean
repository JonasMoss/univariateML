module

public import PaperLib.Probability.WeakConvergence.MultivariateCdf
public import Mathlib.Probability.Independence.Basic
public import Mathlib.Probability.ProductMeasure
public import TauCeti.Probability.Process.EmpiricalMeasure

import Mathlib.Probability.Independence.InfinitePi
import Mathlib.Probability.StrongLaw
import Mathlib.Topology.Algebra.Module.FiniteDimension
import Mathlib.Topology.Algebra.Order.Archimedean

/-!
# Varadarajan's Theorem on Finite-Dimensional Real Normed Spaces

This module establishes Varadarajan's theorem on the almost-sure weak convergence of empirical
probability measures for pairwise independent, identically distributed random vectors, first on
`EuclideanSpace ℝ (Fin d)` (`d ≥ 0`) and then on arbitrary finite-dimensional real normed Borel
spaces:

1. **Euclidean Varadarajan theorem**: for any pairwise independent sequence `X : ℕ → Ω →
   EuclideanSpace ℝ (Fin d)` of almost-everywhere measurable (in particular, measurable) random
   vectors with common law `P`, the empirical measures `TauCeti.Probability.empiricalMeasure
   (fun i ↦ X i ω) n` converge weakly to `P.toProbabilityMeasure` for `μ`-almost every `ω`. The
   proof applies Etemadi's strong law of large numbers (`ProbabilityTheory.strong_law_ae`) to the
   orthant indicators `1_{lowerOrthant q}` over the countable rational coordinate grid `ℚ ^ d`,
   takes the countable almost-sure intersection, and concludes via the dense-grid multivariate
   Helly–Bray criterion
   (`MeasureTheory.ProbabilityMeasure.tendsto_of_tendsto_multivariateCdf_of_forall_dense`).
2. **Transfer to finite-dimensional real normed Borel spaces and product spaces**: via a continuous
   linear equivalence `E ≃L[ℝ] EuclideanSpace ℝ (Fin (Module.finrank ℝ E))`, pushforward
   continuity of `ProbabilityMeasure.map`, and pushforward compatibility of
   `TauCeti.Probability.empiricalMeasure`, the theorem extends to any finite-dimensional real
   normed Borel space `E`, and specializes to the canonical coordinate process on
   `(ℕ → E, Measure.infinitePi fun _ ↦ P)`.
3. **Examples and necessity of hypotheses**: concrete planar examples on
   `EuclideanSpace ℝ (Fin 2)` (both a two-point symmetric distribution and an atomless distribution
   pushed forward from Lebesgue measure on `(0, 1)`), together with explicit counterexamples
   showing that neither identical distribution nor pairwise independence can be omitted.

## Main declarations

* `ProbabilityTheory.ae_tendsto_empiricalMeasure_euclideanSpace_of_aemeasurable`,
  `ProbabilityTheory.ae_tendsto_empiricalMeasure_euclideanSpace`: almost-sure weak convergence of
  empirical probability measures on `EuclideanSpace ℝ (Fin d)` for pairwise independent identically
  distributed random vectors.
* `ProbabilityTheory.ae_tendsto_empiricalMeasure_of_finiteDimensional_of_aemeasurable`,
  `ProbabilityTheory.ae_tendsto_empiricalMeasure_of_finiteDimensional`: transfer of Varadarajan's
  theorem to arbitrary finite-dimensional real normed Borel spaces `E`.
* `ProbabilityTheory.ae_tendsto_empiricalMeasure_infinitePi`: canonical product-space specialization
  on `(ℕ → E, Measure.infinitePi fun _ ↦ P)` for the coordinate projections `fun i ω ↦ ω i`.
* `ProbabilityTheory.exists_nontrivial_ae_tendsto_empiricalMeasure_planar`,
  `ProbabilityTheory.exists_atomless_ae_tendsto_empiricalMeasure_planar`: non-Dirac and atomless
  examples on `EuclideanSpace ℝ (Fin 2)`.
* `ProbabilityTheory.not_tendsto_empiricalMeasure_alternating_planar`,
  `ProbabilityTheory.exists_pairwise_indep_not_tendsto_empiricalMeasure_planar`,
  `ProbabilityTheory.exists_identDistrib_not_ae_tendsto_empiricalMeasure_planar`: counterexamples
  showing necessity of both identical distribution and pairwise independence.
-/

public section

open Filter Function MeasureTheory ProbabilityTheory Set
open scoped ENNReal NNReal Topology

namespace ProbabilityTheory

private def ratEuclidean {d : ℕ} (q : Fin d → ℚ) : EuclideanSpace ℝ (Fin d) :=
  WithLp.toLp 2 fun i ↦ (q i : ℝ)

private lemma empiricalMeasure_eq_add_one_average {d : ℕ} (x : ℕ → EuclideanSpace ℝ (Fin d))
    (z : EuclideanSpace ℝ (Fin d)) (n : ℕ) :
    multivariateCdf (TauCeti.Probability.empiricalMeasure x n : Measure _) z =
      ((n + 1 : ℕ) : ℝ)⁻¹ *
        ∑ i ∈ Finset.range (n + 1),
          (lowerOrthant z).indicator (fun _ ↦ (1 : ℝ)) (x i) := by
  rw [multivariateCdf_def, Measure.real]
  exact TauCeti.Probability.empiricalMeasure_apply_toReal (measurableSet_lowerOrthant z)

/-! ### Varadarajan's Theorem on `EuclideanSpace ℝ (Fin d)` -/

/-- **Varadarajan's theorem on `EuclideanSpace ℝ (Fin d)` (a.e.-measurable form).** If `X` is a
pairwise independent sequence of almost-everywhere measurable random vectors on a probability space
`(Ω, μ)` with common distribution `P`, then for `μ`-almost every `ω`, the empirical probability
measures `TauCeti.Probability.empiricalMeasure (fun i ↦ X i ω) n` converge weakly to
`P.toProbabilityMeasure`. -/
theorem ae_tendsto_empiricalMeasure_euclideanSpace_of_aemeasurable {d : ℕ} {Ω : Type*}
    [MeasurableSpace Ω] {μ : Measure Ω} [IsProbabilityMeasure μ]
    {P : Measure (EuclideanSpace ℝ (Fin d))} [IsProbabilityMeasure P]
    (X : ℕ → Ω → EuclideanSpace ℝ (Fin d)) (hX : ∀ i, AEMeasurable (X i) μ)
    (hindep : Pairwise (fun i j ↦ X i ⟂ᵢ[μ] X j)) (hmap : ∀ i, μ.map (X i) = P) :
    ∀ᵐ ω ∂μ,
      Tendsto (fun n ↦ TauCeti.Probability.empiricalMeasure (fun i ↦ X i ω) n)
        atTop (𝓝 P.toProbabilityMeasure) := by
  have hgrid : ∀ q : Fin d → ℚ, ∀ᵐ ω ∂μ,
      Tendsto
        (fun n ↦
          multivariateCdf (TauCeti.Probability.empiricalMeasure (fun i ↦ X i ω) n : Measure _)
            (ratEuclidean q))
        atTop (𝓝 (multivariateCdf P (ratEuclidean q))) := by
    intro q
    let z : EuclideanSpace ℝ (Fin d) := ratEuclidean q
    let f : EuclideanSpace ℝ (Fin d) → ℝ := (lowerOrthant z).indicator (fun _ ↦ (1 : ℝ))
    have hf_meas : Measurable f :=
      measurable_const.indicator (measurableSet_lowerOrthant z)
    let Y : ℕ → Ω → ℝ := fun i ω ↦ f (X i ω)
    have hY_meas : ∀ i, AEStronglyMeasurable (Y i) μ := fun i ↦
      (hf_meas.comp_aemeasurable (hX i)).aestronglyMeasurable
    have hint : Integrable (Y 0) μ := by
      refine (integrable_const (1 : ℝ)).mono' (hY_meas 0) (Eventually.of_forall fun ω ↦ ?_)
      dsimp only [Y, f]
      by_cases hmem : X 0 ω ∈ lowerOrthant z <;> simp [hmem]
    have hindepY : Pairwise ((· ⟂ᵢ[μ] ·) on Y) := fun i j hij ↦
      (hindep hij).comp hf_meas hf_meas
    have hidentY : ∀ i, IdentDistrib (Y i) (Y 0) μ μ := fun i ↦
      IdentDistrib.comp ⟨hX i, hX 0, by rw [hmap i, hmap 0]⟩ hf_meas
    have hsl := strong_law_ae Y hint hindepY hidentY
    have hmean : ∫ ω, Y 0 ω ∂μ = multivariateCdf P z := by
      change ∫ ω, f (X 0 ω) ∂μ = multivariateCdf P z
      rw [← integral_map (hX 0) hf_meas.aestronglyMeasurable, hmap 0]
      change ∫ y, (lowerOrthant z).indicator (1 : EuclideanSpace ℝ (Fin d) → ℝ) y ∂P =
        multivariateCdf P z
      rw [integral_indicator_one (measurableSet_lowerOrthant z), multivariateCdf_def]
    rw [hmean] at hsl
    filter_upwards [hsl] with ω hω
    have hshift :
        Tendsto (fun n : ℕ ↦ ((n + 1 : ℕ) : ℝ)⁻¹ • ∑ i ∈ Finset.range (n + 1), Y i ω)
          atTop (𝓝 (multivariateCdf P z)) :=
      hω.comp (tendsto_add_atTop_nat 1)
    refine hshift.congr fun n ↦ ?_
    rw [smul_eq_mul, empiricalMeasure_eq_add_one_average]
  filter_upwards [ae_all_iff.2 hgrid] with ω hω
  refine ProbabilityMeasure.tendsto_of_tendsto_multivariateCdf_of_forall_dense
    (D := fun _ ↦ Set.range ((↑) : ℚ → ℝ)) (fun _ ↦ Rat.denseRange_cast) fun x hx ↦ ?_
  choose q hq using hx
  have hqx : ratEuclidean q = x := by
    ext i
    exact hq i
  simpa only [hqx, Measure.coe_toProbabilityMeasure] using hω q

/-- **Varadarajan's theorem on `EuclideanSpace ℝ (Fin d)`.** If `X` is a pairwise independent
sequence of measurable random vectors on a probability space `(Ω, μ)` with common distribution `P`,
then for `μ`-almost every `ω`, the empirical probability measures
`TauCeti.Probability.empiricalMeasure (fun i ↦ X i ω) n` converge weakly to
`P.toProbabilityMeasure`. -/
theorem ae_tendsto_empiricalMeasure_euclideanSpace {d : ℕ} {Ω : Type*} [MeasurableSpace Ω]
    {μ : Measure Ω} [IsProbabilityMeasure μ] {P : Measure (EuclideanSpace ℝ (Fin d))}
    [IsProbabilityMeasure P] (X : ℕ → Ω → EuclideanSpace ℝ (Fin d))
    (hX : ∀ i, Measurable (X i)) (hindep : Pairwise (fun i j ↦ X i ⟂ᵢ[μ] X j))
    (hmap : ∀ i, μ.map (X i) = P) :
    ∀ᵐ ω ∂μ,
      Tendsto (fun n ↦ TauCeti.Probability.empiricalMeasure (fun i ↦ X i ω) n)
        atTop (𝓝 P.toProbabilityMeasure) :=
  ae_tendsto_empiricalMeasure_euclideanSpace_of_aemeasurable X
    (fun i ↦ (hX i).aemeasurable) hindep hmap

/-! ### Finite-Dimensional Real Normed Borel Spaces and Product Specialization -/

/-- **Varadarajan's theorem on finite-dimensional real normed Borel spaces (a.e.-measurable form).**
For any finite-dimensional real normed space `E` equipped with its Borel `σ`-algebra and any
pairwise independent sequence `X : ℕ → Ω → E` of almost-everywhere measurable random vectors with
common law `P`, the empirical probability measures
`TauCeti.Probability.empiricalMeasure (fun i ↦ X i ω) n` converge weakly to
`P.toProbabilityMeasure` for `μ`-almost every `ω`. -/
theorem ae_tendsto_empiricalMeasure_of_finiteDimensional_of_aemeasurable {E : Type*}
    [NormedAddCommGroup E] [NormedSpace ℝ E] [FiniteDimensional ℝ E] [MeasurableSpace E]
    [BorelSpace E] {Ω : Type*} [MeasurableSpace Ω] {μ : Measure Ω} [IsProbabilityMeasure μ]
    {P : Measure E} [IsProbabilityMeasure P] (X : ℕ → Ω → E)
    (hX : ∀ i, AEMeasurable (X i) μ) (hindep : Pairwise (fun i j ↦ X i ⟂ᵢ[μ] X j))
    (hmap : ∀ i, μ.map (X i) = P) :
    ∀ᵐ ω ∂μ,
      Tendsto (fun n ↦ TauCeti.Probability.empiricalMeasure (fun i ↦ X i ω) n)
        atTop (𝓝 P.toProbabilityMeasure) := by
  let d : ℕ := Module.finrank ℝ E
  let e : E ≃L[ℝ] EuclideanSpace ℝ (Fin d) :=
    ContinuousLinearEquiv.ofFinrankEq (finrank_euclideanSpace_fin (𝕜 := ℝ)).symm
  let Q : Measure (EuclideanSpace ℝ (Fin d)) := P.map e
  have hQ : IsProbabilityMeasure Q :=
    (Measure.isProbabilityMeasure_map_iff e.continuous.measurable.aemeasurable).2 inferInstance
  let Y : ℕ → Ω → EuclideanSpace ℝ (Fin d) := fun i ω ↦ e (X i ω)
  have hY : ∀ i, AEMeasurable (Y i) μ := fun i ↦ e.continuous.measurable.comp_aemeasurable (hX i)
  have hindepY : Pairwise (fun i j ↦ Y i ⟂ᵢ[μ] Y j) := fun i j hij ↦
    (hindep hij).comp e.continuous.measurable e.continuous.measurable
  have hmapY : ∀ i, μ.map (Y i) = Q := fun i ↦ by
    change μ.map (e ∘ X i) = P.map e
    rw [← AEMeasurable.map_map_of_aemeasurable e.continuous.measurable.aemeasurable (hX i), hmap i]
  have hconv := ae_tendsto_empiricalMeasure_euclideanSpace_of_aemeasurable Y hY hindepY hmapY
  filter_upwards [hconv] with ω hω
  have hlim : Q.toProbabilityMeasure.map e.symm = P.toProbabilityMeasure := by
    apply ProbabilityMeasure.toMeasure_injective
    rw [ProbabilityMeasure.toMeasure_map, Measure.coe_toProbabilityMeasure,
      Measure.coe_toProbabilityMeasure]
    change (P.map e).map e.symm = P
    rw [Measure.map_map e.symm.continuous.measurable e.continuous.measurable]
    have hcomp : (e.symm : EuclideanSpace ℝ (Fin d) → E) ∘ e = id := by
      ext x
      exact e.symm_apply_apply x
    rw [hcomp, Measure.map_id]
  have hpush :=
    ProbabilityMeasure.tendsto_map_of_tendsto_of_continuous _ Q.toProbabilityMeasure hω
      e.symm.continuous
  rw [hlim] at hpush
  refine hpush.congr fun n ↦ ?_
  apply ProbabilityMeasure.toMeasure_injective
  ext s hs
  rw [ProbabilityMeasure.toMeasure_map, Measure.map_apply e.symm.continuous.measurable hs,
    TauCeti.Probability.empiricalMeasure_apply (hs.preimage e.symm.continuous.measurable),
    TauCeti.Probability.empiricalMeasure_apply hs]
  congr 1
  refine Finset.sum_congr rfl fun i _ ↦ ?_
  dsimp only [Y]
  by_cases h : X i ω ∈ s <;> simp [h, e.symm_apply_apply]

/-- **Varadarajan's theorem on finite-dimensional real normed Borel spaces.** For any
finite-dimensional real normed space `E` equipped with its Borel `σ`-algebra and any pairwise
independent sequence `X : ℕ → Ω → E` of measurable random vectors with common distribution `P`, the
empirical probability measures `TauCeti.Probability.empiricalMeasure (fun i ↦ X i ω) n` converge
weakly to `P.toProbabilityMeasure` for `μ`-almost every `ω`. -/
theorem ae_tendsto_empiricalMeasure_of_finiteDimensional {E : Type*} [NormedAddCommGroup E]
    [NormedSpace ℝ E] [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E] {Ω : Type*}
    [MeasurableSpace Ω] {μ : Measure Ω} [IsProbabilityMeasure μ] {P : Measure E}
    [IsProbabilityMeasure P] (X : ℕ → Ω → E) (hX : ∀ i, Measurable (X i))
    (hindep : Pairwise (fun i j ↦ X i ⟂ᵢ[μ] X j)) (hmap : ∀ i, μ.map (X i) = P) :
    ∀ᵐ ω ∂μ,
      Tendsto (fun n ↦ TauCeti.Probability.empiricalMeasure (fun i ↦ X i ω) n)
        atTop (𝓝 P.toProbabilityMeasure) :=
  ae_tendsto_empiricalMeasure_of_finiteDimensional_of_aemeasurable X
    (fun i ↦ (hX i).aemeasurable) hindep hmap

/-- **Canonical product-space specialization of Varadarajan's theorem.** Under the countable power
`Measure.infinitePi fun _ : ℕ ↦ P` of a Borel probability measure `P` on a finite-dimensional real
normed space `E`, the empirical measures of the coordinate process `fun i ω ↦ ω i` converge weakly
to `P.toProbabilityMeasure` almost surely. -/
theorem ae_tendsto_empiricalMeasure_infinitePi {E : Type*} [NormedAddCommGroup E]
    [NormedSpace ℝ E] [FiniteDimensional ℝ E] [MeasurableSpace E] [BorelSpace E]
    (P : Measure E) [IsProbabilityMeasure P] :
    ∀ᵐ ω ∂(Measure.infinitePi fun _ : ℕ ↦ P),
      Tendsto (fun n ↦ TauCeti.Probability.empiricalMeasure (fun i ↦ ω i) n)
        atTop (𝓝 P.toProbabilityMeasure) := by
  have hindep :
      Pairwise fun i j ↦
        (fun ω : ℕ → E ↦ ω i) ⟂ᵢ[Measure.infinitePi fun _ : ℕ ↦ P] (fun ω : ℕ → E ↦ ω j) :=
    fun _ _ hij ↦ (iIndepFun_infinitePi (X := fun _ (x : E) ↦ x) fun _ ↦ measurable_id).indepFun hij
  exact ae_tendsto_empiricalMeasure_of_finiteDimensional (fun i (ω : ℕ → E) ↦ ω i)
    (fun i ↦ measurable_pi_apply i) hindep (fun i ↦ Measure.infinitePi_map_eval _ i)

/-! ### Planar Examples and Counterexamples -/

private lemma dirac_singleton_eq_zero_or_one {α : Type*} [MeasurableSpace α]
    [MeasurableSingletonClass α] (z x : α) :
    Measure.dirac z {x} = 0 ∨ Measure.dirac z {x} = 1 := by
  by_cases h : z = x
  · right; simp [h]
  · left; simp [Measure.dirac_apply' _ (measurableSet_singleton x), h]

/-- On `EuclideanSpace ℝ (Fin 2)`, the symmetric two-point probability measure
`P = (1 / 2) • δ₀ + (1 / 2) • δ_{e₁}` is not a Dirac mass, satisfies `P {0} = 1 / 2`,
`P {!₂[1, 0]} = 1 / 2`, and has `Measure.infinitePi (fun _ ↦ P)`-almost surely weakly convergent
empirical measures (and in particular at some sequence `ω`). -/
theorem exists_nontrivial_ae_tendsto_empiricalMeasure_planar :
    ∃ (P : Measure (EuclideanSpace ℝ (Fin 2))) (_ : IsProbabilityMeasure P),
      Nontrivial (EuclideanSpace ℝ (Fin 2)) ∧
      (∀ z : EuclideanSpace ℝ (Fin 2), P ≠ Measure.dirac z) ∧
      P {0} = 1 / 2 ∧
      P {!₂[1, 0]} = 1 / 2 ∧
      (∀ᵐ ω ∂(Measure.infinitePi fun _ : ℕ ↦ P),
        Tendsto (fun n ↦ TauCeti.Probability.empiricalMeasure (fun i ↦ ω i) n)
          atTop (𝓝 P.toProbabilityMeasure)) ∧
      (∃ ω : ℕ → EuclideanSpace ℝ (Fin 2),
        Tendsto (fun n ↦ TauCeti.Probability.empiricalMeasure (fun i ↦ ω i) n)
          atTop (𝓝 P.toProbabilityMeasure)) := by
  let e₁ : EuclideanSpace ℝ (Fin 2) := !₂[1, 0]
  have hne : e₁ ≠ (0 : EuclideanSpace ℝ (Fin 2)) := by
    intro h
    have h0 : e₁ 0 = (0 : EuclideanSpace ℝ (Fin 2)) 0 := congrArg (fun v ↦ v 0) h
    norm_num [e₁] at h0
  let P : Measure (EuclideanSpace ℝ (Fin 2)) :=
    (1 / 2 : ℝ≥0∞) • Measure.dirac 0 + (1 / 2 : ℝ≥0∞) • Measure.dirac e₁
  have hP : IsProbabilityMeasure P := ⟨by
    simp only [P, FunLike.coe_add, FunLike.coe_smul, Pi.add_apply, Pi.smul_apply, smul_eq_mul,
      measure_univ, mul_one]
    exact ENNReal.add_halves 1⟩
  have hP0 : P {0} = 1 / 2 := by
    simp [P, Measure.dirac_apply' _ (measurableSet_singleton _), hne.symm]
  have hPe₁ : P {e₁} = 1 / 2 := by
    simp [P, Measure.dirac_apply' _ (measurableSet_singleton _), hne]
  have hnot_dirac : ∀ z : EuclideanSpace ℝ (Fin 2), P ≠ Measure.dirac z := by
    intro z hz
    have hval : P {0} = Measure.dirac z {0} := congrArg (fun m : Measure _ ↦ m {0}) hz
    rw [hP0] at hval
    rcases dirac_singleton_eq_zero_or_one z (0 : EuclideanSpace ℝ (Fin 2)) with h0 | h1
    · rw [h0] at hval; norm_num at hval
    · rw [h1] at hval
      have : (1 : ℝ≥0∞) / 2 ≠ 1 := by
        intro heq
        have := congrArg ENNReal.toReal heq
        norm_num at this
      exact this hval
  have hae : ∀ᵐ ω ∂(Measure.infinitePi fun _ : ℕ ↦ P),
      Tendsto (fun n ↦ TauCeti.Probability.empiricalMeasure (fun i ↦ ω i) n)
        atTop (𝓝 P.toProbabilityMeasure) :=
    ae_tendsto_empiricalMeasure_infinitePi P
  exact ⟨P, hP, inferInstance, hnot_dirac, hP0, hPe₁, hae, hae.exists⟩

/-- Pushing the uniform measure on `(0, 1)` forward along the diagonal embedding `t ↦ !₂[t, t]`
yields an atomless Borel probability measure `P` (`∀ z, P {z} = 0`) on `EuclideanSpace ℝ (Fin 2)`
whose i.i.d. empirical measures converge weakly to `P.toProbabilityMeasure` almost surely under
`Measure.infinitePi fun _ ↦ P`. -/
theorem exists_atomless_ae_tendsto_empiricalMeasure_planar :
    ∃ (P : Measure (EuclideanSpace ℝ (Fin 2))) (_ : IsProbabilityMeasure P),
      Nontrivial (EuclideanSpace ℝ (Fin 2)) ∧
      (∀ z : EuclideanSpace ℝ (Fin 2), P {z} = 0) ∧
      (∀ᵐ ω ∂(Measure.infinitePi fun _ : ℕ ↦ P),
        Tendsto (fun n ↦ TauCeti.Probability.empiricalMeasure (fun i ↦ ω i) n)
          atTop (𝓝 P.toProbabilityMeasure)) := by
  let ν : Measure ℝ := volume.restrict (Ioo (0 : ℝ) 1)
  have hν : IsProbabilityMeasure ν := ⟨by
    rw [Measure.restrict_apply_univ, Real.volume_Ioo, sub_zero, ENNReal.ofReal_one]⟩
  let φ : ℝ → EuclideanSpace ℝ (Fin 2) := fun t ↦ !₂[t, t]
  have hφ_cont : Continuous φ :=
    (EuclideanSpace.equiv (Fin 2) ℝ).symm.continuous.comp <|
      continuous_pi fun i ↦ by fin_cases i <;> dsimp <;> fun_prop
  have hφ_meas : Measurable φ := hφ_cont.measurable
  let P : Measure (EuclideanSpace ℝ (Fin 2)) := ν.map φ
  have hP : IsProbabilityMeasure P :=
    (Measure.isProbabilityMeasure_map_iff hφ_meas.aemeasurable).2 hν
  have hatomless : ∀ z : EuclideanSpace ℝ (Fin 2), P {z} = 0 := fun z ↦ by
    dsimp only [P]
    rw [Measure.map_apply hφ_meas (measurableSet_singleton z)]
    have hsub : φ ⁻¹' {z} ⊆ {z 0} := fun t ht ↦ by
      have h0 : φ t 0 = z 0 := congrArg (fun v : EuclideanSpace ℝ (Fin 2) ↦ v 0) ht
      simpa [φ] using h0
    exact measure_mono_null hsub <| nonpos_iff_eq_zero.mp <|
      (Measure.restrict_apply_le (Ioo (0 : ℝ) 1) {z 0}).trans_eq (measure_singleton _)
  exact ⟨P, hP, inferInstance, hatomless, ae_tendsto_empiricalMeasure_infinitePi P⟩

private lemma count_even_lt_two_mul_add_two (k : ℕ) :
    ((Finset.range (2 * k + 2)).filter Even).card = k + 1 := by
  induction k with
  | zero => decide
  | succ k ih =>
    have heven : Even (2 * k + 2) := ⟨k + 1, by omega⟩
    have hodd : ¬ Even (2 * k + 3) := by
      intro ⟨m, hm⟩
      omega
    have hmul : 2 * (k + 1) + 2 = (2 * k + 2) + 1 + 1 := by omega
    rw [hmul, Finset.range_add_one, Finset.filter_insert,
      ite_eq_right_iff.mpr (fun h ↦ False.elim (hodd h)), Finset.range_add_one,
      Finset.filter_insert, ite_eq_left_iff.mpr (fun h ↦ False.elim (h heven)),
      Finset.card_insert_of_notMem (by simp), ih]

private lemma sum_indicator_alternating_odd (k : ℕ) :
    let e₁ : EuclideanSpace ℝ (Fin 2) := !₂[1, 0]
    let x : ℕ → EuclideanSpace ℝ (Fin 2) := fun i ↦ if Even i then 0 else e₁
    let z : EuclideanSpace ℝ (Fin 2) := !₂[1 / 2, 1 / 2]
    ∑ i ∈ Finset.range (2 * k + 2),
        (lowerOrthant z).indicator (fun _ ↦ (1 : ℝ)) (x i) = (k + 1 : ℝ) := by
  intro e₁ x z
  have h0_mem : (0 : EuclideanSpace ℝ (Fin 2)) ∈ lowerOrthant z :=
    mem_lowerOrthant_iff.mpr fun i ↦ by fin_cases i <;> simp [z]
  have he₁_notMem : e₁ ∉ lowerOrthant z := fun h ↦ by
    have h0 : e₁ 0 ≤ z 0 := mem_lowerOrthant_iff.mp h 0
    norm_num [e₁, z] at h0
  have hterm (i : ℕ) :
      (lowerOrthant z).indicator (fun _ ↦ (1 : ℝ)) (x i) =
        if Even i then (1 : ℝ) else 0 := by
    by_cases hi : Even i
    · simp [x, hi, h0_mem]
    · simp [x, hi, he₁_notMem]
  simp_rw [hterm, Finset.sum_boole, count_even_lt_two_mul_add_two]
  push_cast
  ring

/-- The deterministic alternating planar sequence `x i = if Even i then 0 else !₂[1, 0]` has
empirical measures that fail to converge weakly to `δ_0` (and likewise fail to converge to
`δ_{!₂[1, 0]}`), illustrating that identical distribution cannot be omitted even for pairwise
independent random vectors. -/
theorem not_tendsto_empiricalMeasure_alternating_planar :
    let e₁ : EuclideanSpace ℝ (Fin 2) := !₂[1, 0]
    let x : ℕ → EuclideanSpace ℝ (Fin 2) := fun i ↦ if Even i then 0 else e₁
    ¬ Tendsto (fun n ↦ TauCeti.Probability.empiricalMeasure x n)
        atTop (𝓝 (Measure.dirac (0 : EuclideanSpace ℝ (Fin 2))).toProbabilityMeasure) ∧
      ¬ Tendsto (fun n ↦ TauCeti.Probability.empiricalMeasure x n)
        atTop (𝓝 (Measure.dirac e₁).toProbabilityMeasure) := by
  intro e₁ x
  let z : EuclideanSpace ℝ (Fin 2) := !₂[1 / 2, 1 / 2]
  have hs (i : Fin 2) : MeasurableSet {y : EuclideanSpace ℝ (Fin 2) | y i = z i} :=
    (measurableSet_singleton _).preimage (PiLp.continuous_apply 2 _ i).measurable
  have hz_not_eq0 :
      ∀ i : Fin 2, (Measure.dirac (0 : EuclideanSpace ℝ (Fin 2))) {y | y i = z i} = 0 :=
    fun i ↦ by
      rw [Measure.dirac_apply' _ (hs i), indicator_of_notMem]
      have hne : (0 : EuclideanSpace ℝ (Fin 2)) i ≠ z i := by
        fin_cases i <;> simp [z]
      simpa using hne
  have hz_not_eqe₁ : ∀ i : Fin 2, (Measure.dirac e₁) {y | y i = z i} = 0 := fun i ↦ by
    rw [Measure.dirac_apply' _ (hs i), indicator_of_notMem]
    have hne : e₁ i ≠ z i := by
      fin_cases i <;> simp [e₁, z]
    simpa using hne
  have hodd (k : ℕ) :
      multivariateCdf (TauCeti.Probability.empiricalMeasure x (2 * k + 1) : Measure _) z =
        (1 / 2 : ℝ) := by
    rw [empiricalMeasure_eq_add_one_average]
    have hsum :
        ∑ i ∈ Finset.range (2 * k + 1 + 1),
          (lowerOrthant z).indicator (fun _ ↦ (1 : ℝ)) (x i) = (k + 1 : ℝ) := by
      simpa only [Nat.add_assoc] using sum_indicator_alternating_odd k
    rw [hsum]
    have hk : ((k : ℝ) + 1) ≠ 0 := by positivity
    push_cast
    field_simp
    ring
  have hcdf0 : multivariateCdf (Measure.dirac (0 : EuclideanSpace ℝ (Fin 2))) z = 1 := by
    have h0_mem : (0 : EuclideanSpace ℝ (Fin 2)) ∈ lowerOrthant z :=
      mem_lowerOrthant_iff.mpr fun i ↦ by fin_cases i <;> simp [z]
    rw [multivariateCdf_def, Measure.real,
      Measure.dirac_apply' _ (measurableSet_lowerOrthant z), indicator_of_mem h0_mem]
    simp
  have hcdfe₁ : multivariateCdf (Measure.dirac e₁) z = 0 := by
    have he₁_notMem : e₁ ∉ lowerOrthant z := fun h ↦ by
      have h0 : e₁ 0 ≤ z 0 := mem_lowerOrthant_iff.mp h 0
      norm_num [e₁, z] at h0
    rw [multivariateCdf_def, Measure.real,
      Measure.dirac_apply' _ (measurableSet_lowerOrthant z), indicator_of_notMem he₁_notMem]
    simp
  have h2k : Tendsto (fun k : ℕ ↦ 2 * k + 1) atTop atTop :=
    tendsto_atTop_atTop.mpr fun b ↦ ⟨b, fun k hk ↦ by omega⟩
  refine ⟨fun hlim ↦ ?_, fun hlim ↦ ?_⟩
  · have hcont := continuousAt_multivariateCdf_of_forall_coord_null
      ((Measure.dirac (0 : EuclideanSpace ℝ (Fin 2))).toProbabilityMeasure :
        Measure (EuclideanSpace ℝ (Fin 2))) hz_not_eq0
    have hcdf_tend :=
      ProbabilityMeasure.tendsto_multivariateCdf_of_tendsto_of_continuousAt hlim hcont
    have hsub : Tendsto (fun k : ℕ ↦ (1 / 2 : ℝ)) atTop (𝓝 (1 : ℝ)) := by
      have hcomp := hcdf_tend.comp h2k
      simpa only [Function.comp_def, hodd, Measure.coe_toProbabilityMeasure, hcdf0] using hcomp
    exact (by norm_num : (1 / 2 : ℝ) ≠ 1) (tendsto_nhds_unique tendsto_const_nhds hsub)
  · have hcont := continuousAt_multivariateCdf_of_forall_coord_null
      ((Measure.dirac e₁).toProbabilityMeasure : Measure (EuclideanSpace ℝ (Fin 2))) hz_not_eqe₁
    have hcdf_tend :=
      ProbabilityMeasure.tendsto_multivariateCdf_of_tendsto_of_continuousAt hlim hcont
    have hsub : Tendsto (fun k : ℕ ↦ (1 / 2 : ℝ)) atTop (𝓝 (0 : ℝ)) := by
      have hcomp := hcdf_tend.comp h2k
      simpa only [Function.comp_def, hodd, Measure.coe_toProbabilityMeasure, hcdfe₁] using hcomp
    exact (by norm_num : (1 / 2 : ℝ) ≠ 0) (tendsto_nhds_unique tendsto_const_nhds hsub)

/-- On `(Unit, Measure.dirac ())`, the deterministic alternating planar process
`X i _ = if Even i then 0 else !₂[1, 0]` is measurable and pairwise independent, yet its empirical
measures fail almost surely to converge to `μ.map (X 0) = δ_0`, showing that identical distribution
cannot be dropped. -/
theorem exists_pairwise_indep_not_tendsto_empiricalMeasure_planar :
    ∃ (Ω : Type) (_ : MeasurableSpace Ω) (μ : Measure Ω) (_ : IsProbabilityMeasure μ)
      (X : ℕ → Ω → EuclideanSpace ℝ (Fin 2)),
      (∀ i, Measurable (X i)) ∧
      Pairwise (fun i j ↦ X i ⟂ᵢ[μ] X j) ∧
      ¬ ∀ᵐ ω ∂μ,
          Tendsto (fun n ↦ TauCeti.Probability.empiricalMeasure (fun i ↦ X i ω) n)
            atTop (𝓝 (μ.map (X 0)).toProbabilityMeasure) := by
  let e₁ : EuclideanSpace ℝ (Fin 2) := !₂[1, 0]
  let X : ℕ → Unit → EuclideanSpace ℝ (Fin 2) := fun i _ ↦ if Even i then 0 else e₁
  have hmeas : ∀ i, Measurable (X i) := fun _ ↦ measurable_const
  have hindep : Pairwise (fun i j ↦ X i ⟂ᵢ[Measure.dirac ()] X j) :=
    fun i j _ ↦ indepFun_const_left (if Even i then 0 else e₁) (X j)
  have hmap0 : (Measure.dirac () : Measure Unit).map (X 0) = Measure.dirac 0 := by
    rw [Measure.map_const, measure_univ, one_smul]
    simp
  have hprob_eq :
      ((Measure.dirac () : Measure Unit).map (X 0)).toProbabilityMeasure =
        (Measure.dirac (0 : EuclideanSpace ℝ (Fin 2))).toProbabilityMeasure := by
    apply ProbabilityMeasure.toMeasure_injective
    simp [hmap0]
  refine ⟨Unit, inferInstance, Measure.dirac (), inferInstance, X, hmeas, hindep, fun hae ↦ ?_⟩
  have hpt : Tendsto (fun n ↦ TauCeti.Probability.empiricalMeasure (fun i ↦ X i ()) n)
      atTop (𝓝 ((Measure.dirac () : Measure Unit).map (X 0)).toProbabilityMeasure) := by
    simpa [ae_dirac_iff] using hae
  rw [hprob_eq] at hpt
  exact not_tendsto_empiricalMeasure_alternating_planar.1 hpt

/-- For the two-point symmetric planar distribution `P = (1 / 2) • δ_0 + (1 / 2) • δ_{!₂[1, 0]}`,
the constant-copy process `X i ω = ω` on `(EuclideanSpace ℝ (Fin 2), P)` is measurable and
identically distributed with marginal `P`, yet for every `ω` (and hence `P`-almost surely) its
empirical measure stays equal to `δ_ω` and fails to converge to `P.toProbabilityMeasure`, showing
that pairwise independence cannot be dropped. -/
theorem exists_identDistrib_not_ae_tendsto_empiricalMeasure_planar :
    ∃ (Ω : Type) (_ : MeasurableSpace Ω) (μ : Measure Ω) (_ : IsProbabilityMeasure μ)
      (P : Measure (EuclideanSpace ℝ (Fin 2))) (_ : IsProbabilityMeasure P)
      (X : ℕ → Ω → EuclideanSpace ℝ (Fin 2)),
      (∀ i, Measurable (X i)) ∧
      (∀ i, μ.map (X i) = P) ∧
      ∀ ω : Ω,
        ¬ Tendsto (fun n ↦ TauCeti.Probability.empiricalMeasure (fun i ↦ X i ω) n)
            atTop (𝓝 P.toProbabilityMeasure) := by
  let e₁ : EuclideanSpace ℝ (Fin 2) := !₂[1, 0]
  let P : Measure (EuclideanSpace ℝ (Fin 2)) :=
    (1 / 2 : ℝ≥0∞) • Measure.dirac 0 + (1 / 2 : ℝ≥0∞) • Measure.dirac e₁
  have hP : IsProbabilityMeasure P := ⟨by
    simp only [P, FunLike.coe_add, FunLike.coe_smul, Pi.add_apply, Pi.smul_apply, smul_eq_mul,
      measure_univ, mul_one]
    exact ENNReal.add_halves 1⟩
  let z : EuclideanSpace ℝ (Fin 2) := !₂[1 / 2, 1 / 2]
  have hz_null : ∀ i : Fin 2, P {y | y i = z i} = 0 := fun i ↦ by
    have h0 : (0 : EuclideanSpace ℝ (Fin 2)) i ≠ z i := by
      fin_cases i <;> simp [z]
    have h1 : e₁ i ≠ z i := by
      fin_cases i <;> simp [e₁, z]
    have hs : MeasurableSet {y : EuclideanSpace ℝ (Fin 2) | y i = z i} :=
      (measurableSet_singleton _).preimage (PiLp.continuous_apply 2 _ i).measurable
    rw [add_apply, smul_apply, smul_apply, Measure.dirac_apply' _ hs,
      Measure.dirac_apply' _ hs, indicator_of_notMem (by simpa using h0),
      indicator_of_notMem (by simpa using h1)]
    simp
  have hcont := continuousAt_multivariateCdf_of_forall_coord_null
    (P.toProbabilityMeasure : Measure (EuclideanSpace ℝ (Fin 2))) hz_null
  have hP_cdf : multivariateCdf P z = 1 / 2 := by
    have h0_mem : (0 : EuclideanSpace ℝ (Fin 2)) ∈ lowerOrthant z :=
      mem_lowerOrthant_iff.mpr fun i ↦ by fin_cases i <;> simp [z]
    have he₁_notMem : e₁ ∉ lowerOrthant z := fun h ↦ by
      have h0 : e₁ 0 ≤ z 0 := mem_lowerOrthant_iff.mp h 0
      norm_num [e₁, z] at h0
    rw [multivariateCdf_def, Measure.real, add_apply, smul_apply,
      smul_apply, Measure.dirac_apply' _ (measurableSet_lowerOrthant z),
      Measure.dirac_apply' _ (measurableSet_lowerOrthant z), indicator_of_mem h0_mem,
      indicator_of_notMem he₁_notMem]
    simp [ENNReal.toReal_inv]
  refine ⟨EuclideanSpace ℝ (Fin 2), inferInstance, P, hP, P, hP, fun _ ω ↦ ω,
    fun _ ↦ measurable_id, fun _ ↦ Measure.map_id, fun ω hlim ↦ ?_⟩
  have hcdf_tend := ProbabilityMeasure.tendsto_multivariateCdf_of_tendsto_of_continuousAt hlim hcont
  have hemp (n : ℕ) :
      (TauCeti.Probability.empiricalMeasure (fun _ ↦ ω) n : Measure _) = Measure.dirac ω := by
    rw [TauCeti.Probability.empiricalMeasure_toMeasure, Finset.sum_const, Finset.card_range,
      ← Nat.cast_smul_eq_nsmul ℝ≥0∞, smul_smul]
    have hn0 : ((n + 1 : ℕ) : ℝ≥0∞) ≠ 0 := by simp
    have hn_top : ((n + 1 : ℕ) : ℝ≥0∞) ≠ ⊤ := by simp
    rw [ENNReal.mul_inv_cancel hn0 hn_top, one_smul]
  by_cases hmem : ω ∈ lowerOrthant z
  · have hcdf_dirac (n : ℕ) :
        multivariateCdf (TauCeti.Probability.empiricalMeasure (fun _ ↦ ω) n : Measure _) z =
          1 := by
      rw [hemp n, multivariateCdf_def, Measure.real,
        Measure.dirac_apply' _ (measurableSet_lowerOrthant z), indicator_of_mem hmem]
      simp
    simp only [hcdf_dirac, Measure.coe_toProbabilityMeasure, hP_cdf] at hcdf_tend
    exact (by norm_num : (1 : ℝ) ≠ 1 / 2) (tendsto_nhds_unique tendsto_const_nhds hcdf_tend)
  · have hcdf_dirac (n : ℕ) :
        multivariateCdf (TauCeti.Probability.empiricalMeasure (fun _ ↦ ω) n : Measure _) z =
          0 := by
      rw [hemp n, multivariateCdf_def, Measure.real,
        Measure.dirac_apply' _ (measurableSet_lowerOrthant z), indicator_of_notMem hmem]
      simp
    simp only [hcdf_dirac, Measure.coe_toProbabilityMeasure, hP_cdf] at hcdf_tend
    exact (by norm_num : (0 : ℝ) ≠ 1 / 2) (tendsto_nhds_unique tendsto_const_nhds hcdf_tend)

end ProbabilityTheory
