module

public import Mathlib.Probability.Process.Filtration
public import TauCeti.Probability.Distributions.Rademacher.Basic

import Mathlib.MeasureTheory.Function.ConditionalExpectation.PullOut

/-!
# Square-Integrable Martingale Difference Arrays and Predictable Quadratic Variation

When row-wise mutual independence is relaxed to a martingale difference structure with respect to
discrete-time row filtrations `ℱ n : Filtration ℕ (mΩ n)`, characteristic functions no longer
factor into deterministic products. This module defines square-integrable martingale difference
triangular arrays `ProbabilityTheory.IsMartingaleDiffArray` in arbitrary real normed spaces and the
row predictable quadratic variation `ProbabilityTheory.rowPredictableQuadVar`, proving conditional
pull-out orthogonality, the row second-moment identity, closure under bounded predictable
multipliers and Euclidean scalar projections, and Rademacher non-vacuity and non-tautology
witnesses.

## Main declarations

* `ProbabilityTheory.IsMartingaleDiffArray`, `ProbabilityTheory.rowPredictableQuadVar`:
  square-integrable martingale difference arrays in real normed spaces and row predictable
  quadratic variation.
* `ProbabilityTheory.integral_mul_of_condExp_ae_eq_zero`,
  `ProbabilityTheory.IsMartingaleDiffArray.integral_mul_eq_zero`,
  `ProbabilityTheory.IsMartingaleDiffArray.integral_mul_sq_sub_condExp_eq_zero`,
  `ProbabilityTheory.IsMartingaleDiffArray.integral_mul_of_lt_eq_zero`,
  `ProbabilityTheory.IsMartingaleDiffArray.integral_sum_sq_eq`: conditional pull-out orthogonality
  and row second-moment identity.
* `ProbabilityTheory.IsMartingaleDiffArray.bdd_mul`,
  `ProbabilityTheory.IsMartingaleDiffArray.condExp_bdd_mul_sq_ae_eq`,
  `ProbabilityTheory.IsMartingaleDiffArray.inner_right`,
  `ProbabilityTheory.IsMartingaleDiffArray.condExp_inner_sq_ae_eq`: closure under bounded
  predictable multipliers and Euclidean scalar projections.
* `ProbabilityTheory.rademacherStepFiltration`,
  `ProbabilityTheory.isMartingaleDiffArray_id_rademacherMeasure`,
  `ProbabilityTheory.not_isMartingaleDiffArray_const_one_rademacherMeasure`: Rademacher filtration
  and non-vacuity / non-tautology witnesses.
-/

public section

open Filter Matrix MeasureTheory Set
open scoped ENNReal NNReal RealInnerProductSpace Topology

namespace ProbabilityTheory

section Helpers
/-- **Complex conditional pull-out orthogonality**: for any sub-σ-algebra `m ≤ m₀` on a probability
space `μ`, bounded strongly `m`-measurable `F : Ω₀ → ℂ`, and integrable `Y : Ω₀ → ℝ` with
`μ[Y | m] =ᵐ[μ] 0`, `∫ ω, F ω * (Y ω : ℂ) ∂μ = 0`. -/
theorem integral_mul_of_condExp_ae_eq_zero {Ω₀ : Type*} {m m₀ : MeasurableSpace Ω₀}
    {μ : Measure Ω₀} [IsProbabilityMeasure μ] (hm : m ≤ m₀) {F : Ω₀ → ℂ} {Y : Ω₀ → ℝ} {C : ℝ}
    (hF : StronglyMeasurable[m] F) (hFbdd : ∀ ω, ‖F ω‖ ≤ C) (hY : Integrable Y μ)
    (hY0 : μ[Y | m] =ᵐ[μ] 0) : ∫ ω, F ω * (Y ω : ℂ) ∂μ = 0 := by
  have hreal (h : Ω₀ → ℝ) (hh : StronglyMeasurable[m] h) (hhbdd : ∀ ω, ‖h ω‖ ≤ C) :
      ∫ ω, h ω * Y ω ∂μ = 0 := by
    have hpull : μ[fun ω ↦ h ω * Y ω | m] =ᵐ[μ] 0 :=
      (condExp_stronglyMeasurable_bilin_of_bound (.mul ℝ ℝ) hm hh hY C (.of_forall hhbdd)).trans
        (hY0.mono fun _ hω ↦ by simp [hω])
    rw [← integral_condExp hm, integral_congr_ae hpull]; simp
  have hre : StronglyMeasurable[m] (fun ω ↦ (F ω).re) :=
    Complex.continuous_re.comp_stronglyMeasurable hF
  have him : StronglyMeasurable[m] (fun ω ↦ (F ω).im) :=
    Complex.continuous_im.comp_stronglyMeasurable hF
  have hrebdd : ∀ ω, ‖(F ω).re‖ ≤ C := fun ω ↦
    (Real.norm_eq_abs _).trans_le ((Complex.abs_re_le_norm (F ω)).trans (hFbdd ω))
  have himbdd : ∀ ω, ‖(F ω).im‖ ≤ C := fun ω ↦
    (Real.norm_eq_abs _).trans_le ((Complex.abs_im_le_norm (F ω)).trans (hFbdd ω))
  have hint_re : Integrable (fun ω ↦ ((F ω).re * Y ω : ℝ) : Ω₀ → ℂ) μ :=
    Complex.ofRealCLM.integrable_comp <|
      Integrable.bdd_mul hY (hre.mono hm).aestronglyMeasurable (.of_forall hrebdd)
  have hint_im : Integrable (fun ω ↦ Complex.I * (((F ω).im * Y ω : ℝ) : ℂ)) μ :=
    (Complex.ofRealCLM.integrable_comp <|
      Integrable.bdd_mul hY (him.mono hm).aestronglyMeasurable (.of_forall himbdd)).const_mul
      Complex.I
  have hsplit : (fun ω ↦ F ω * (Y ω : ℂ)) =
      fun ω ↦ (((F ω).re * Y ω : ℝ) : ℂ) + Complex.I * (((F ω).im * Y ω : ℝ) : ℂ) := by
    ext ω; nth_rw 1 [← Complex.re_add_im (F ω)]; push_cast; ring
  rw [hsplit, integral_add hint_re hint_im, integral_complex_ofReal, integral_const_mul,
    integral_complex_ofReal, hreal _ hre hrebdd, hreal _ him himbdd]; simp
end Helpers

/-! ### Square-Integrable Martingale Difference Arrays and Row Predictable Quadratic Variation -/

section MartingaleDiffDef

variable {Ω : ℕ → Type*} {mΩ : ∀ n, MeasurableSpace (Ω n)}

/-- A triangular array `ξ : (n : ℕ) → ℕ → Ω n → E` in a real normed space `E` is a
**square-integrable martingale difference array** with respect to discrete-time filtrations
`ℱ : (n : ℕ) → Filtration ℕ (mΩ n)`, row lengths `k : ℕ → ℕ`, and measures
`P : (n : ℕ) → Measure (Ω n)` if for every row `n : ℕ` and active index `j < k n`, `ξ n j` is
strongly `ℱ n (j + 1)`-measurable, belongs to `L²(P n) ∩ L¹(P n)`, and satisfies
`(P n)[ξ n j | ℱ n j] =ᵐ[P n] 0`. Specializing `E = ℝ` and `E = EuclideanSpace ℝ ι` recovers
univariate and multivariate square-integrable martingale difference arrays simultaneously. -/
def IsMartingaleDiffArray {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    (ξ : (n : ℕ) → ℕ → Ω n → E) (ℱ : (n : ℕ) → Filtration ℕ (mΩ n)) (k : ℕ → ℕ)
    (P : (n : ℕ) → Measure (Ω n)) : Prop :=
  ∀ n, ∀ j < k n, StronglyMeasurable[ℱ n (j + 1)] (ξ n j) ∧
    MemLp (ξ n j) 2 (P n) ∧ Integrable (ξ n j) (P n) ∧ (P n)[ξ n j | ℱ n j] =ᵐ[P n] 0

/-- Definitional unfolding of `ProbabilityTheory.IsMartingaleDiffArray`. -/
theorem isMartingaleDiffArray_def {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    (ξ : (n : ℕ) → ℕ → Ω n → E) (ℱ : (n : ℕ) → Filtration ℕ (mΩ n)) (k : ℕ → ℕ)
    (P : (n : ℕ) → Measure (Ω n)) :
    IsMartingaleDiffArray ξ ℱ k P =
      (∀ n, ∀ j < k n, StronglyMeasurable[ℱ n (j + 1)] (ξ n j) ∧
        MemLp (ξ n j) 2 (P n) ∧ Integrable (ξ n j) (P n) ∧ (P n)[ξ n j | ℱ n j] =ᵐ[P n] 0) := by
  rfl

/-- Equivalence characterization of `ProbabilityTheory.IsMartingaleDiffArray`. -/
@[simp, grind =]
theorem isMartingaleDiffArray_iff {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {ξ : (n : ℕ) → ℕ → Ω n → E} {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} :
    IsMartingaleDiffArray ξ ℱ k P ↔
      ∀ n, ∀ j < k n, StronglyMeasurable[ℱ n (j + 1)] (ξ n j) ∧
        MemLp (ξ n j) 2 (P n) ∧ Integrable (ξ n j) (P n) ∧ (P n)[ξ n j | ℱ n j] =ᵐ[P n] 0 := by
  rfl

section Projections

variable {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
  {ξ : (n : ℕ) → ℕ → Ω n → E} {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ}
  {P : (n : ℕ) → Measure (Ω n)}

/-- Every active entry `ξ n j` (`j < k n`) is strongly `ℱ n (j + 1)`-measurable. -/
theorem IsMartingaleDiffArray.stronglyMeasurable (h : IsMartingaleDiffArray ξ ℱ k P) (n : ℕ)
    {j : ℕ} (hj : j < k n) : StronglyMeasurable[ℱ n (j + 1)] (ξ n j) := (h n j hj).1

/-- Every active entry `ξ n j` (`j < k n`) is strongly measurable in `mΩ n`. -/
theorem IsMartingaleDiffArray.stronglyMeasurable_ambient (h : IsMartingaleDiffArray ξ ℱ k P)
    (n : ℕ) {j : ℕ} (hj : j < k n) : StronglyMeasurable (ξ n j) :=
  (h.stronglyMeasurable n hj).mono ((ℱ n).le (j + 1))

/-- Every active entry `ξ n j` (`j < k n`) belongs to `L²(P n)`. -/
theorem IsMartingaleDiffArray.memLp (h : IsMartingaleDiffArray ξ ℱ k P) (n : ℕ) {j : ℕ}
    (hj : j < k n) : MemLp (ξ n j) 2 (P n) := (h n j hj).2.1

/-- Every active entry `ξ n j` (`j < k n`) is integrable under `P n`. -/
theorem IsMartingaleDiffArray.integrable (h : IsMartingaleDiffArray ξ ℱ k P) (n : ℕ) {j : ℕ}
    (hj : j < k n) : Integrable (ξ n j) (P n) := (h n j hj).2.2.1

/-- Every active entry `ξ n j` (`j < k n`) has `ℱ n j`-conditional expectation `0` a.e. -/
theorem IsMartingaleDiffArray.condExp_ae_eq_zero (h : IsMartingaleDiffArray ξ ℱ k P) (n : ℕ)
    {j : ℕ} (hj : j < k n) : (P n)[ξ n j | ℱ n j] =ᵐ[P n] 0 := (h n j hj).2.2.2

/-- Every active entry of a real square-integrable martingale difference array has an integrable
square. -/
theorem IsMartingaleDiffArray.integrable_sq {ξ : (n : ℕ) → ℕ → Ω n → ℝ}
    (h : IsMartingaleDiffArray ξ ℱ k P) (n : ℕ) {j : ℕ} (hj : j < k n) :
    Integrable (fun ω ↦ ξ n j ω ^ 2) (P n) := (h.memLp n hj).integrable_sq

/-- Every active entry `ξ n j` (`j < k n`) of a real martingale difference array on probability
spaces is centered: `∫ ω, ξ n j ω ∂P n = 0`. -/
theorem IsMartingaleDiffArray.integral_eq_zero {ξ : (n : ℕ) → ℕ → Ω n → ℝ}
    [∀ n, IsProbabilityMeasure (P n)] (h : IsMartingaleDiffArray ξ ℱ k P) (n : ℕ) {j : ℕ}
    (hj : j < k n) : ∫ ω, ξ n j ω ∂P n = 0 := by
  rw [← integral_condExp ((ℱ n).le j), integral_congr_ae (h.condExp_ae_eq_zero n hj)]; simp

end Projections

/-- The identically zero array is a square-integrable martingale difference array. -/
theorem isMartingaleDiffArray_zero {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    (ℱ : (n : ℕ) → Filtration ℕ (mΩ n)) (k : ℕ → ℕ) (P : (n : ℕ) → Measure (Ω n)) :
    IsMartingaleDiffArray (fun _ _ _ ↦ (0 : E)) ℱ k P :=
  fun n j _ ↦ ⟨stronglyMeasurable_const, MemLp.zero, integrable_zero _ _ _, by
    change (P n)[(0 : Ω n → E) | ℱ n j] =ᵐ[P n] 0; rw [condExp_zero]⟩

/-- Any array with identically zero row lengths is a square-integrable martingale difference
array. -/
theorem isMartingaleDiffArray_zero_length {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    (ξ : (n : ℕ) → ℕ → Ω n → E) (ℱ : (n : ℕ) → Filtration ℕ (mΩ n))
    (P : (n : ℕ) → Measure (Ω n)) : IsMartingaleDiffArray ξ ℱ (fun _ ↦ 0) P :=
  fun _ _ hj ↦ (Nat.not_lt_zero _ hj).elim

/-- The **row predictable quadratic variation** of a real triangular array `ξ` at row `n` is
`V_n(ω) = ∑ j ∈ Finset.range (k n), ((P n)[fun ω' ↦ ξ n j ω' ^ 2 | ℱ n j]) ω`. -/
noncomputable def rowPredictableQuadVar (ξ : (n : ℕ) → ℕ → Ω n → ℝ)
    (ℱ : (n : ℕ) → Filtration ℕ (mΩ n)) (k : ℕ → ℕ) (P : (n : ℕ) → Measure (Ω n))
    (n : ℕ) (ω : Ω n) : ℝ :=
  ∑ j ∈ Finset.range (k n), ((P n)[fun ω' ↦ ξ n j ω' ^ 2 | ℱ n j]) ω

/-- Definitional unfolding of `ProbabilityTheory.rowPredictableQuadVar`. -/
theorem rowPredictableQuadVar_def (ξ : (n : ℕ) → ℕ → Ω n → ℝ)
    (ℱ : (n : ℕ) → Filtration ℕ (mΩ n)) (k : ℕ → ℕ) (P : (n : ℕ) → Measure (Ω n))
    (n : ℕ) (ω : Ω n) :
    rowPredictableQuadVar ξ ℱ k P n ω =
      ∑ j ∈ Finset.range (k n), ((P n)[fun ω' ↦ ξ n j ω' ^ 2 | ℱ n j]) ω := by rfl

/-- For zero row lengths, `rowPredictableQuadVar` vanishes identically. -/
@[simp, grind =]
theorem rowPredictableQuadVar_zero_length (ξ : (n : ℕ) → ℕ → Ω n → ℝ)
    (ℱ : (n : ℕ) → Filtration ℕ (mΩ n)) (P : (n : ℕ) → Measure (Ω n)) (n : ℕ) (ω : Ω n) :
    rowPredictableQuadVar ξ ℱ (fun _ ↦ 0) P n ω = 0 := by simp [rowPredictableQuadVar_def]

/-- For the identically zero array, `rowPredictableQuadVar` vanishes identically. -/
@[simp, grind =]
theorem rowPredictableQuadVar_zero (ℱ : (n : ℕ) → Filtration ℕ (mΩ n)) (k : ℕ → ℕ)
    (P : (n : ℕ) → Measure (Ω n)) (n : ℕ) (ω : Ω n) :
    rowPredictableQuadVar (fun _ _ _ ↦ 0) ℱ k P n ω = 0 := by simp [rowPredictableQuadVar_def]

/-- For every row `n`, `rowPredictableQuadVar ξ ℱ k P n` is integrable under `P n`. -/
theorem integrable_rowPredictableQuadVar (ξ : (n : ℕ) → ℕ → Ω n → ℝ)
    (ℱ : (n : ℕ) → Filtration ℕ (mΩ n)) (k : ℕ → ℕ) (P : (n : ℕ) → Measure (Ω n)) (n : ℕ) :
    Integrable (rowPredictableQuadVar ξ ℱ k P n) (P n) :=
  integrable_finsetSum _ fun _ _ ↦ integrable_condExp

end MartingaleDiffDef

/-! ### Conditional Orthogonality, Predictable Multipliers, Projections, and Witnesses -/

section MartingaleDiffProperties

variable {Ω : ℕ → Type*} {mΩ : ∀ n, MeasurableSpace (Ω n)}

/-- **Conditional pull-out orthogonality**: for a real square-integrable martingale difference
array `ξ` on probability spaces `(P n)` and any bounded strongly `ℱ n j`-measurable complex factor
`F : Ω n → ℂ`, `∫ ω, F ω * (ξ n j ω : ℂ) ∂P n = 0` for `j < k n`. -/
theorem IsMartingaleDiffArray.integral_mul_eq_zero {ξ : (n : ℕ) → ℕ → Ω n → ℝ}
    {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] (hξ : IsMartingaleDiffArray ξ ℱ k P) {n j : ℕ}
    (hj : j < k n) {F : Ω n → ℂ} {C : ℝ} (hF : StronglyMeasurable[ℱ n j] F)
    (hFbdd : ∀ ω, ‖F ω‖ ≤ C) :
    ∫ ω, F ω * (ξ n j ω : ℂ) ∂P n = 0 :=
  integral_mul_of_condExp_ae_eq_zero ((ℱ n).le j) hF hFbdd (hξ.integrable n hj)
    (hξ.condExp_ae_eq_zero n hj)

/-- **Conditional variance pull-out identity**: for a real square-integrable martingale difference
array `ξ` on probability spaces `(P n)` and any bounded strongly `ℱ n j`-measurable complex factor
`F : Ω n → ℂ`,
`∫ ω, F ω * ((ξ n j ω ^ 2 - ((P n)[fun ω' ↦ ξ n j ω' ^ 2 | ℱ n j]) ω : ℝ) : ℂ) ∂P n = 0`. -/
theorem IsMartingaleDiffArray.integral_mul_sq_sub_condExp_eq_zero {ξ : (n : ℕ) → ℕ → Ω n → ℝ}
    {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] (hξ : IsMartingaleDiffArray ξ ℱ k P) {n j : ℕ}
    (hj : j < k n) {F : Ω n → ℂ} {C : ℝ} (hF : StronglyMeasurable[ℱ n j] F)
    (hFbdd : ∀ ω, ‖F ω‖ ≤ C) :
    ∫ ω, F ω *
      (((ξ n j ω ^ 2 - ((P n)[fun ω' ↦ ξ n j ω' ^ 2 | ℱ n j]) ω : ℝ) : ℂ)) ∂P n = 0 := by
  have hsq : Integrable (fun ω ↦ ξ n j ω ^ 2) (P n) := hξ.integrable_sq n hj
  have hdiff_int :
      Integrable (fun ω ↦ ξ n j ω ^ 2 - ((P n)[fun ω' ↦ ξ n j ω' ^ 2 | ℱ n j]) ω) (P n) :=
    hsq.sub integrable_condExp
  have hdiff_cond :
      (P n)[fun ω ↦ ξ n j ω ^ 2 - ((P n)[fun ω' ↦ ξ n j ω' ^ 2 | ℱ n j]) ω | ℱ n j] =ᵐ[P n] 0 := by
    refine (condExp_sub hsq integrable_condExp (ℱ n j)).trans ?_
    filter_upwards [condExp_condExp_of_le (μ := P n) (f := fun ω' ↦ ξ n j ω' ^ 2)
      (le_refl (ℱ n j)) ((ℱ n).le j)] with ω hω
    simp [Pi.sub_apply, hω]
  exact integral_mul_of_condExp_ae_eq_zero ((ℱ n).le j) hF hFbdd hdiff_int hdiff_cond

/-- **Pairwise orthogonality of martingale differences**: for `i < j < k n` on probability spaces
`(P n)`, `∫ ω, ξ n i ω * ξ n j ω ∂P n = 0`. -/
theorem IsMartingaleDiffArray.integral_mul_of_lt_eq_zero {ξ : (n : ℕ) → ℕ → Ω n → ℝ}
    {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] (hξ : IsMartingaleDiffArray ξ ℱ k P) (n : ℕ) {i j : ℕ}
    (hij : i < j) (hj : j < k n) :
    ∫ ω, ξ n i ω * ξ n j ω ∂P n = 0 := by
  have hi : i < k n := hij.trans hj
  have hi_sm : StronglyMeasurable[ℱ n j] (ξ n i) :=
    (hξ.stronglyMeasurable n hi).mono ((ℱ n).mono (Nat.succ_le_of_lt hij))
  have hprod_int : Integrable (ξ n i * ξ n j) (P n) :=
    (hξ.memLp n hi).integrable_mul (hξ.memLp n hj)
  have hcond : (P n)[ξ n i * ξ n j | ℱ n j] =ᵐ[P n] 0 :=
    (condExp_mul_of_stronglyMeasurable_left hi_sm hprod_int (hξ.integrable n hj)).trans
      ((hξ.condExp_ae_eq_zero n hj).mono fun _ hω ↦ by simp [hω])
  change ∫ ω, (ξ n i * ξ n j) ω ∂P n = 0
  rw [← integral_condExp ((ℱ n).le j), integral_congr_ae hcond]; simp

/-- **Row second-moment and predictable quadratic variation identity**: for a real
square-integrable martingale difference array `ξ` on probability spaces `(P n)`,
`∫ ω, (∑ j ∈ Finset.range (k n), ξ n j ω) ^ 2 ∂P n = ∫ ω, rowPredictableQuadVar ξ ℱ k P n ω ∂P n`.
-/
theorem IsMartingaleDiffArray.integral_sum_sq_eq {ξ : (n : ℕ) → ℕ → Ω n → ℝ}
    {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] (hξ : IsMartingaleDiffArray ξ ℱ k P) (n : ℕ) :
    ∫ ω, (∑ j ∈ Finset.range (k n), ξ n j ω) ^ 2 ∂P n =
      ∫ ω, rowPredictableQuadVar ξ ℱ k P n ω ∂P n := by
  have hprod_int (i j : ℕ) (hi : i ∈ Finset.range (k n)) (hj : j ∈ Finset.range (k n)) :
      Integrable (fun ω ↦ ξ n i ω * ξ n j ω) (P n) :=
    (hξ.memLp n (Finset.mem_range.mp hi)).integrable_mul (hξ.memLp n (Finset.mem_range.mp hj))
  have hexpand : (fun ω ↦ (∑ j ∈ Finset.range (k n), ξ n j ω) ^ 2) =
      fun ω ↦ ∑ i ∈ Finset.range (k n), ∑ j ∈ Finset.range (k n), ξ n i ω * ξ n j ω := by
    ext ω; rw [sq, Finset.sum_mul_sum]
  rw [hexpand, integral_finsetSum _ fun i hi ↦
    integrable_finsetSum _ fun j hj ↦ hprod_int i j hi hj]
  have hdiag (i : ℕ) (hi : i ∈ Finset.range (k n)) :
      ∫ ω, (∑ j ∈ Finset.range (k n), ξ n i ω * ξ n j ω) ∂P n =
        ∫ ω, ((P n)[fun ω' ↦ ξ n i ω' ^ 2 | ℱ n i]) ω ∂P n := by
    rw [integral_finsetSum _ fun j hj ↦ hprod_int i j hi hj]
    have hik : i < k n := Finset.mem_range.mp hi
    have hkill : ∑ j ∈ Finset.range (k n), ∫ ω, ξ n i ω * ξ n j ω ∂P n =
        ∫ ω, ξ n i ω * ξ n i ω ∂P n := by
      refine Finset.sum_eq_single i (fun j hj hji ↦ ?_) (fun hnot ↦ (hnot hi).elim)
      rcases lt_or_gt_of_ne hji with hlt | hgt
      · simp_rw [mul_comm (ξ n i _)]; exact hξ.integral_mul_of_lt_eq_zero n hlt hik
      · exact hξ.integral_mul_of_lt_eq_zero n hgt (Finset.mem_range.mp hj)
    rw [hkill, integral_condExp ((ℱ n).le i)]
    exact integral_congr_ae (.of_forall fun ω ↦ by simp [sq])
  rw [Finset.sum_congr rfl hdiag, ← integral_finsetSum _ fun _ _ ↦ integrable_condExp]; rfl

/-- **Closure under bounded predictable multipliers**: if `ξ` is a real square-integrable
martingale difference array on probability spaces `(P n)` and `H : (n : ℕ) → ℕ → Ω n → ℝ` is
row-wise strongly `ℱ n j`-measurable and bounded on active indices, then `(n, j, ω) ↦ H n j ω *
ξ n j ω` is again a square-integrable martingale difference array. -/
theorem IsMartingaleDiffArray.bdd_mul {ξ H : (n : ℕ) → ℕ → Ω n → ℝ}
    {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] (hξ : IsMartingaleDiffArray ξ ℱ k P)
    (hH_sm : ∀ n, ∀ j < k n, StronglyMeasurable[ℱ n j] (H n j))
    (hH_bdd : ∀ n, ∀ j < k n, ∃ C : ℝ, ∀ ω, |H n j ω| ≤ C) :
    IsMartingaleDiffArray (fun n j ω ↦ H n j ω * ξ n j ω) ℱ k P := by
  intro n j hj
  obtain ⟨C, hC⟩ := hH_bdd n j hj
  have hH_sm1 : StronglyMeasurable[ℱ n (j + 1)] (H n j) :=
    (hH_sm n j hj).mono ((ℱ n).mono (Nat.le_succ j))
  have hH_amb : AEStronglyMeasurable (H n j) (P n) :=
    ((hH_sm n j hj).mono ((ℱ n).le j)).aestronglyMeasurable
  have hnorm : ∀ ω, ‖H n j ω‖ ≤ C := fun ω ↦ (Real.norm_eq_abs _).trans_le (hC ω)
  have hint : Integrable (fun ω ↦ H n j ω * ξ n j ω) (P n) :=
    Integrable.bdd_mul (hξ.integrable n hj) hH_amb (.of_forall hnorm)
  have hmem : MemLp (fun ω ↦ H n j ω * ξ n j ω) 2 (P n) := by
    refine (memLp_two_iff_integrable_sq (hH_amb.mul (hξ.memLp n hj).aestronglyMeasurable)).mpr ?_
    refine (Integrable.bdd_mul (c := C ^ 2) (hξ.integrable_sq n hj) (hH_amb.pow 2)
      (.of_forall fun ω ↦ ?_)).congr
      (.of_forall fun ω ↦ by simp only [Pi.mul_apply, Pi.pow_apply]; ring)
    rw [Pi.pow_apply, Real.norm_of_nonneg (sq_nonneg _), ← sq_abs]
    exact pow_le_pow_left₀ (abs_nonneg _) (hC ω) 2
  have hcond : (P n)[fun ω ↦ H n j ω * ξ n j ω | ℱ n j] =ᵐ[P n] 0 :=
    (condExp_stronglyMeasurable_bilin_of_bound (.mul ℝ ℝ) ((ℱ n).le j) (hH_sm n j hj)
      (hξ.integrable n hj) C (.of_forall hnorm)).trans
      ((hξ.condExp_ae_eq_zero n hj).mono fun _ hω ↦ by simp [hω])
  exact ⟨hH_sm1.mul (hξ.stronglyMeasurable n hj), hmem, hint, hcond⟩

/-- **Predictable multiplier conditional-variance scaling**: under the hypotheses of
`ProbabilityTheory.IsMartingaleDiffArray.bdd_mul`,
`(P n)[fun ω ↦ (H n j ω * ξ n j ω) ^ 2 | ℱ n j] =ᵐ[P n] fun ω ↦ H n j ω ^ 2 *
((P n)[fun ω' ↦ ξ n j ω' ^ 2 | ℱ n j]) ω`. -/
theorem IsMartingaleDiffArray.condExp_bdd_mul_sq_ae_eq {ξ H : (n : ℕ) → ℕ → Ω n → ℝ}
    {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)} {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)}
    [∀ n, IsProbabilityMeasure (P n)] (hξ : IsMartingaleDiffArray ξ ℱ k P) {n j : ℕ}
    (hj : j < k n) {C : ℝ} (hH_sm : StronglyMeasurable[ℱ n j] (H n j))
    (hH_bdd : ∀ ω, |H n j ω| ≤ C) :
    (P n)[fun ω ↦ (H n j ω * ξ n j ω) ^ 2 | ℱ n j] =ᵐ[P n]
      fun ω ↦ H n j ω ^ 2 * ((P n)[fun ω' ↦ ξ n j ω' ^ 2 | ℱ n j]) ω := by
  rw [show (fun ω ↦ (H n j ω * ξ n j ω) ^ 2) = fun ω ↦ H n j ω ^ 2 * ξ n j ω ^ 2 by ext ω; ring]
  refine condExp_stronglyMeasurable_bilin_of_bound (.mul ℝ ℝ) ((ℱ n).le j) (hH_sm.pow 2)
    (hξ.integrable_sq n hj) (C ^ 2) (.of_forall fun ω ↦ ?_)
  rw [Real.norm_of_nonneg (sq_nonneg _), ← sq_abs]
  exact pow_le_pow_left₀ (abs_nonneg _) (hH_bdd ω) 2

/-- **Closure under Euclidean scalar projections**: if `Ξ : (n : ℕ) → ℕ → Ω n → EuclideanSpace ℝ ι`
is a square-integrable multivariate martingale difference array, then for every `u`, the scalar
projection `(n, j, ω) ↦ ⟪Ξ n j ω, u⟫` is a real square-integrable martingale difference array. -/
theorem IsMartingaleDiffArray.inner_right {ι : Type*} [Fintype ι]
    {Ξ : (n : ℕ) → ℕ → Ω n → EuclideanSpace ℝ ι} {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)}
    {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)} (hΞ : IsMartingaleDiffArray Ξ ℱ k P)
    (u : EuclideanSpace ℝ ι) :
    IsMartingaleDiffArray (fun n j ω ↦ ⟪Ξ n j ω, u⟫) ℱ k P := by
  intro n j hj
  obtain ⟨hsm, hmem, hint, hcond⟩ := hΞ n j hj
  let L : EuclideanSpace ℝ ι →L[ℝ] ℝ := innerSL ℝ u
  have hL : (fun ω ↦ ⟪Ξ n j ω, u⟫) = L ∘ Ξ n j := by ext ω; simp [L, real_inner_comm]
  dsimp only; rw [hL]
  refine ⟨L.continuous.comp_stronglyMeasurable hsm, L.comp_memLp' hmem, L.integrable_comp hint,
    (L.comp_condExp_comm hint).symm.trans (hcond.mono fun _ hω ↦ by simp [Function.comp_apply, hω])⟩

/-- **Conditional variance of Euclidean scalar projections**: for a square-integrable multivariate
martingale difference array `Ξ` in `EuclideanSpace ℝ ι`, every `u : EuclideanSpace ℝ ι`, `n : ℕ`,
and `j < k n`,
`(P n)[fun ω ↦ ⟪Ξ n j ω, u⟫ ^ 2 | ℱ n j] =ᵐ[P n] fun ω ↦ ∑ a, ∑ b, u a * u b *
((P n)[fun ω' ↦ Ξ n j ω' a * Ξ n j ω' b | ℱ n j]) ω`. -/
theorem IsMartingaleDiffArray.condExp_inner_sq_ae_eq {ι : Type*} [Fintype ι]
    {Ξ : (n : ℕ) → ℕ → Ω n → EuclideanSpace ℝ ι} {ℱ : (n : ℕ) → Filtration ℕ (mΩ n)}
    {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)} (hΞ : IsMartingaleDiffArray Ξ ℱ k P)
    (u : EuclideanSpace ℝ ι) (n : ℕ) {j : ℕ} (hj : j < k n) :
    (P n)[fun ω ↦ ⟪Ξ n j ω, u⟫ ^ 2 | ℱ n j] =ᵐ[P n]
      fun ω ↦ ∑ a : ι, ∑ b : ι,
        u a * u b * ((P n)[fun ω' ↦ Ξ n j ω' a * Ξ n j ω' b | ℱ n j]) ω := by
  have hcoord_mem (a : ι) : MemLp (fun ω ↦ Ξ n j ω a) 2 (P n) :=
    (EuclideanSpace.proj (𝕜 := ℝ) a).comp_memLp' (hΞ.memLp n hj)
  have hprod_int (a b : ι) : Integrable (fun ω ↦ Ξ n j ω a * Ξ n j ω b) (P n) :=
    (hcoord_mem a).integrable_mul (hcoord_mem b)
  have hexpand : (fun ω ↦ ⟪Ξ n j ω, u⟫ ^ 2) =
      ∑ a : ι, fun ω ↦ ∑ b : ι, (u a * u b) * (Ξ n j ω a * Ξ n j ω b) := by
    ext ω
    simp only [Finset.sum_apply, PiLp.inner_apply, RCLike.inner_apply, conj_trivial, sq,
      Finset.sum_mul, Finset.mul_sum]
    exact Finset.sum_congr rfl fun a _ ↦ Finset.sum_congr rfl fun b _ ↦ by ring
  rw [hexpand]
  refine (condExp_finsetSum (fun a _ ↦ integrable_finsetSum _ fun b _ ↦
    (hprod_int a b).const_mul _) _).trans ?_
  have hinner : ∀ a : ι, ∀ᵐ ω ∂P n,
      (P n)[fun ω' ↦ ∑ b : ι, (u a * u b) * (Ξ n j ω' a * Ξ n j ω' b) | ℱ n j] ω =
        ∑ b : ι, u a * u b * ((P n)[fun ω' ↦ Ξ n j ω' a * Ξ n j ω' b | ℱ n j]) ω := fun a ↦ by
    have hsum_eq : (fun ω ↦ ∑ b : ι, (u a * u b) * (Ξ n j ω a * Ξ n j ω b)) =
        ∑ b : ι, (u a * u b) • fun ω ↦ Ξ n j ω a * Ξ n j ω b := by ext ω; simp
    rw [hsum_eq]
    have h1 := condExp_finsetSum (μ := P n) (m := ℱ n j) (s := Finset.univ)
      (f := fun (b : ι) ↦ (u a * u b) • fun ω ↦ Ξ n j ω a * Ξ n j ω b)
      (fun b _ ↦ (hprod_int a b).const_mul _)
    have h2 : ∀ b : ι, ∀ᵐ ω ∂P n,
        (P n)[(u a * u b) • fun ω' ↦ Ξ n j ω' a * Ξ n j ω' b | ℱ n j] ω =
          u a * u b * ((P n)[fun ω' ↦ Ξ n j ω' a * Ξ n j ω' b | ℱ n j]) ω := fun b ↦ by
      filter_upwards [condExp_smul (μ := P n) (u a * u b)
        (fun ω' ↦ Ξ n j ω' a * Ξ n j ω' b) (ℱ n j)] with ω hω
      simpa [Pi.smul_apply] using hω
    filter_upwards [h1, eventually_all.mpr h2] with ω hω1 hω2
    rw [hω1, Finset.sum_apply]
    exact Finset.sum_congr rfl fun b _ ↦ hω2 b
  filter_upwards [eventually_all.mpr hinner] with ω hω
  simp only [Finset.sum_apply]
  exact Finset.sum_congr rfl fun a _ ↦ hω a

/-- One-step filtration on `ℝ` equal to the trivial σ-algebra `⊥` at `j = 0` and the Borel
σ-algebra at all `j ≥ 1`. -/
noncomputable def rademacherStepFiltration :
    Filtration ℕ (inferInstance : MeasurableSpace ℝ) where
  seq j := if j = 0 then ⊥ else inferInstance
  mono' i j hij := by
    by_cases hi : i = 0 <;> by_cases hj : j = 0 <;> simp [hi, hj]; omega
  le' j := by by_cases hj : j = 0 <;> simp [hj]

/-- At index `0`, `rademacherStepFiltration 0` is the trivial σ-algebra `⊥`. -/
@[simp, grind =]
theorem rademacherStepFiltration_zero : rademacherStepFiltration 0 = ⊥ := by rfl

/-- At every positive index `j + 1`, `rademacherStepFiltration (j + 1)` is the Borel σ-algebra. -/
@[simp, grind =]
theorem rademacherStepFiltration_succ (j : ℕ) :
    rademacherStepFiltration (j + 1) = (inferInstance : MeasurableSpace ℝ) := by rfl

/-- On `ℝ` equipped with `TauCeti.Probability.rademacherMeasure` and `rademacherStepFiltration`,
the non-constant identity array `ξ n j x = x` (`k n = 1`) satisfies `IsMartingaleDiffArray`. -/
theorem isMartingaleDiffArray_id_rademacherMeasure :
    IsMartingaleDiffArray (fun (_ : ℕ) (_ : ℕ) (x : ℝ) ↦ x)
      (fun _ ↦ rademacherStepFiltration) (fun _ ↦ 1)
      (fun _ ↦ TauCeti.Probability.rademacherMeasure) := by
  intro _ j hj
  obtain rfl : j = 0 := Nat.lt_one_iff.mp hj
  refine ⟨?_, (memLp_two_iff_integrable_sq (by fun_prop)).mpr
      (TauCeti.Probability.integrable_rademacherMeasure _),
    TauCeti.Probability.integrable_rademacherMeasure _, ?_⟩
  · rw [rademacherStepFiltration_succ]; exact stronglyMeasurable_id
  · rw [rademacherStepFiltration_zero, condExp_bot]
    simp [TauCeti.Probability.integral_id_rademacherMeasure]; rfl

/-- On `ℝ` equipped with `TauCeti.Probability.rademacherMeasure` and `rademacherStepFiltration`,
the constant array `ζ n j x = 1` (`k n = 1`) fails `IsMartingaleDiffArray`. -/
theorem not_isMartingaleDiffArray_const_one_rademacherMeasure :
    ¬ IsMartingaleDiffArray (fun (_ : ℕ) (_ : ℕ) (_ : ℝ) ↦ (1 : ℝ))
      (fun _ ↦ rademacherStepFiltration) (fun _ ↦ 1)
      (fun _ ↦ TauCeti.Probability.rademacherMeasure) := by
  intro h
  have hcond := h.condExp_ae_eq_zero 0 Nat.zero_lt_one
  rw [rademacherStepFiltration_zero, condExp_const bot_le] at hcond
  have hint : ∫ _ : ℝ, (1 : ℝ) ∂TauCeti.Probability.rademacherMeasure =
      ∫ _ : ℝ, (0 : ℝ) ∂TauCeti.Probability.rademacherMeasure := integral_congr_ae hcond
  simp at hint

/-- Non-vacuity witness: on `ℝ`, there exist probability measures, filtrations, positive row
lengths, and a non-constant array satisfying `ProbabilityTheory.IsMartingaleDiffArray`. -/
theorem exists_nonconst_isMartingaleDiffArray :
    ∃ (P : ℕ → Measure ℝ) (ℱ : ℕ → Filtration ℕ (inferInstance : MeasurableSpace ℝ))
      (k : ℕ → ℕ) (ξ : ℕ → ℕ → ℝ → ℝ),
      (∀ n, IsProbabilityMeasure (P n)) ∧ IsMartingaleDiffArray ξ ℱ k P ∧
        ∀ n, 0 < k n ∧ ∀ j < k n, ∃ x y : ℝ, ξ n j x ≠ ξ n j y :=
  ⟨fun _ ↦ TauCeti.Probability.rademacherMeasure, fun _ ↦ rademacherStepFiltration, fun _ ↦ 1,
    fun _ _ x ↦ x, fun _ ↦ inferInstance, isMartingaleDiffArray_id_rademacherMeasure,
    fun _ ↦ ⟨Nat.zero_lt_one, fun _ _ ↦ ⟨1, -1, by norm_num⟩⟩⟩

/-- Non-tautology witness: on `ℝ`, there exist probability measures, filtrations, and an adapted
`L²` array failing `ProbabilityTheory.IsMartingaleDiffArray`. -/
theorem exists_memLp_two_not_isMartingaleDiffArray :
    ∃ (P : ℕ → Measure ℝ) (ℱ : ℕ → Filtration ℕ (inferInstance : MeasurableSpace ℝ))
      (k : ℕ → ℕ) (ζ : ℕ → ℕ → ℝ → ℝ),
      (∀ n, IsProbabilityMeasure (P n)) ∧
        (∀ n, ∀ j < k n, StronglyMeasurable[ℱ n (j + 1)] (ζ n j) ∧ MemLp (ζ n j) 2 (P n)) ∧
        ¬ IsMartingaleDiffArray ζ ℱ k P :=
  ⟨fun _ ↦ TauCeti.Probability.rademacherMeasure, fun _ ↦ rademacherStepFiltration, fun _ ↦ 1,
    fun _ _ _ ↦ 1, fun _ ↦ inferInstance,
    fun _ _ _ ↦ ⟨stronglyMeasurable_const, memLp_const 1⟩,
    not_isMartingaleDiffArray_const_one_rademacherMeasure⟩

end MartingaleDiffProperties

end ProbabilityTheory
