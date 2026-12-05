module

public import Mathlib.MeasureTheory.Function.ConvergenceInDistribution
public import Mathlib.Probability.Distributions.Gaussian.Real
public import TauCeti.Probability.Distributions.Rademacher.Basic

import Mathlib.MeasureTheory.Measure.LevyConvergence
import Mathlib.Probability.Independence.CharacteristicFunction
import TauCeti.Analysis.Normed.Ring.ProdSubProd

/-!
# Triangular-Array Lindeberg–Feller, Lyapunov, and Weighted Central Limit Theorems

Observations with row-dependent truncations, changing sample sizes, or non-identically distributed
summands form a triangular array `X : (n : ℕ) → ℕ → Ω n → ℝ` with row lengths `k : ℕ → ℕ` on
measure spaces `(Ω n, P n)`. Under row-wise mutual independence and zero means, Gaussian weak
convergence of row sums is governed by `ProbabilityTheory.IsLindebergArray`.

## Main declarations

* `ProbabilityTheory.IsLindebergArray`, `ProbabilityTheory.isLindebergArray_iff_ge`: Lindeberg
  condition and strict-versus-weak threshold equivalence.
* `ProbabilityTheory.isLindebergArray_inv_sqrt_rademacherMeasure`,
  `ProbabilityTheory.not_isLindebergArray_id_rademacherMeasure`: Rademacher witnesses.
* `ProbabilityTheory.integral_sq_le_sq_add_setIntegral_abs_gt`,
  `ProbabilityTheory.IsLindebergArray.tendsto_fold_max_integral_sq`,
  `ProbabilityTheory.IsLindebergArray.tendsto_sum_sq_integral_sq`: row-variance negligibility.
* `ProbabilityTheory.norm_exp_mul_I_sub_quadratic_le_cube`,
  `ProbabilityTheory.abs_one_sub_sub_exp_neg_le`,
  `ProbabilityTheory.norm_charFun_map_sub_exp_le`,
  `ProbabilityTheory.IsLindebergArray.tendstoInDistribution_sum`: quadratic/cubic Taylor bounds and
  Lindeberg–Feller CLT.
* `ProbabilityTheory.isLindebergArray_of_lyapunov`,
  `ProbabilityTheory.tendstoInDistribution_inv_sqrt_mul_sum_sub_of_lyapunov`: Lyapunov CLTs.
* `ProbabilityTheory.tendstoInDistribution_sum_mul_of_identDistrib`,
  `ProbabilityTheory.tendstoInDistribution_sum_mul_of_tendsto_sum_abs_pow_three`: weighted CLTs.
-/

public section

open Filter MeasureTheory Set
open scoped ENNReal NNReal Topology

namespace ProbabilityTheory

section Helpers
private lemma nullMeasurableSet_abs_gt {Ω₀ : Type*} {mΩ₀ : MeasurableSpace Ω₀} {μ : Measure Ω₀}
    {Z : Ω₀ → ℝ} (hZ : AEMeasurable Z μ) (ε : ℝ) : NullMeasurableSet {ω | ε < |Z ω|} μ :=
  (continuous_abs.measurable.comp_aemeasurable hZ).nullMeasurable measurableSet_Ioi
private lemma fold_max_zero_nonneg {ι : Type*} (s : Finset ι) (f : ι → ℝ) :
    0 ≤ s.fold max (0 : ℝ) f := by
  classical
  induction s using Finset.induction with
  | empty => simp
  | insert _ _ _ ih => rw [Finset.fold_insert_idem]; exact le_max_of_le_right ih
private lemma fold_max_zero_le {ι : Type*} (s : Finset ι) {f : ι → ℝ} {c : ℝ} (hc : 0 ≤ c)
    (hf : ∀ j ∈ s, f j ≤ c) : s.fold max (0 : ℝ) f ≤ c := by
  classical
  induction s using Finset.induction with
  | empty => simpa using hc
  | insert a t _ ih =>
    rw [Finset.fold_insert_idem]
    exact max_le (hf a (Finset.mem_insert_self a t))
      (ih fun j hj ↦ hf j (Finset.mem_insert_of_mem hj))
private lemma le_fold_max_zero {ι : Type*} {s : Finset ι} {f : ι → ℝ} {j : ι} (hj : j ∈ s) :
    f j ≤ s.fold max (0 : ℝ) f := by
  classical
  induction s using Finset.induction with
  | empty => simp at hj
  | insert _ _ _ ih =>
    rw [Finset.fold_insert_idem]
    exact (Finset.mem_insert.mp hj).elim (fun h ↦ h ▸ le_max_left _ _)
      fun hjt ↦ (ih hjt).trans (le_max_right _ _)

private lemma hasDerivAt_exp_mul_I (x : ℝ) :
    HasDerivAt (fun y : ℝ ↦ Complex.exp (y * Complex.I))
      (Complex.exp (x * Complex.I) * (1 * Complex.I)) x :=
  (Complex.ofRealCLM.hasDerivAt.mul_const Complex.I).cexp

private lemma norm_exp_mul_I_sub_one_le (u : ℝ) : ‖Complex.exp (u * Complex.I) - 1‖ ≤ |u| := by
  simpa [mul_comm, Real.norm_eq_abs] using Real.norm_exp_I_mul_ofReal_sub_one_le (x := u)

private lemma norm_exp_mul_I_sub_linear_le (u : ℝ) :
    ‖Complex.exp (u * Complex.I) - (1 + u * Complex.I)‖ ≤ u ^ 2 / 2 := by
  wlog hu : 0 ≤ u generalizing u
  · have hconj : starRingEnd ℂ (Complex.exp ((-u : ℝ) * Complex.I) - (1 + (-u : ℝ) * Complex.I)) =
        Complex.exp (u * Complex.I) - (1 + u * Complex.I) := by simp [← Complex.exp_conj]
    rw [← hconj, RCLike.norm_conj, ← neg_sq u]; exact this (-u) (by linarith)
  let f : ℝ → ℂ := fun x ↦ Complex.exp (x * Complex.I) - (1 + x * Complex.I)
  let f' : ℝ → ℂ := fun x ↦ (Complex.exp (x * Complex.I) - 1) * Complex.I
  have hf : ∀ x : ℝ, HasDerivAt f (f' x) x := fun x ↦ by
    have hlin : HasDerivAt (fun y : ℝ ↦ (1 : ℂ) + y * Complex.I) (0 + 1 * Complex.I) x :=
      (hasDerivAt_const x (1 : ℂ)).add (Complex.ofRealCLM.hasDerivAt.mul_const Complex.I)
    exact ((hasDerivAt_exp_mul_I x).sub hlin).congr_deriv (by dsimp only [f']; ring)
  have hB (x : ℝ) : HasDerivAt (fun y : ℝ ↦ y ^ 2 / 2) x x := by
    simpa using (hasDerivAt_pow 2 x).div_const 2
  exact image_norm_le_of_norm_deriv_right_le_deriv_boundary
    (fun x _ ↦ (hf x).continuousAt.continuousWithinAt) (fun x _ ↦ (hf x).hasDerivWithinAt)
    (by simp [f]) hB
    (fun x hx ↦ by
      simp only [f', norm_mul, Complex.norm_I, mul_one]
      exact (norm_exp_mul_I_sub_one_le x).trans_eq (abs_of_nonneg hx.1)) ⟨hu, le_rfl⟩

private lemma norm_exp_mul_I_sub_quadratic_le_sq (u : ℝ) :
    ‖Complex.exp (u * Complex.I) - (1 + u * Complex.I - u ^ 2 / 2)‖ ≤ u ^ 2 := by
  have hsplit : Complex.exp (u * Complex.I) - (1 + u * Complex.I - u ^ 2 / 2) =
      (Complex.exp (u * Complex.I) - (1 + u * Complex.I)) + ((u ^ 2 / 2 : ℝ) : ℂ) := by
    push_cast; ring
  have h2 : ‖((u ^ 2 / 2 : ℝ) : ℂ)‖ = u ^ 2 / 2 := by
    rw [Complex.norm_real, Real.norm_of_nonneg (by positivity)]
  rw [hsplit]; linarith [norm_add_le (Complex.exp (u * Complex.I) - (1 + u * Complex.I))
    ((u ^ 2 / 2 : ℝ) : ℂ), norm_exp_mul_I_sub_linear_le u]

/-- Quadratic Taylor remainder bound `‖exp (u * I) - (1 + u * I - u ^ 2 / 2)‖ ≤ |u| ^ 3 / 6` for
all `u : ℝ`. -/
theorem norm_exp_mul_I_sub_quadratic_le_cube (u : ℝ) :
    ‖Complex.exp (u * Complex.I) - (1 + u * Complex.I - u ^ 2 / 2)‖ ≤ |u| ^ 3 / 6 := by
  wlog hu : 0 ≤ u generalizing u
  · have hconj : starRingEnd ℂ (Complex.exp ((-u : ℝ) * Complex.I) -
          (1 + (-u : ℝ) * Complex.I - (-u : ℝ) ^ 2 / 2)) =
        Complex.exp (u * Complex.I) - (1 + u * Complex.I - u ^ 2 / 2) := by
      simp [← Complex.exp_conj, map_ofNat]
    rw [← hconj, RCLike.norm_conj, ← abs_neg u]; exact this (-u) (by linarith)
  let f : ℝ → ℂ := fun x ↦ Complex.exp (x * Complex.I) - (1 + x * Complex.I - x ^ 2 / 2)
  let f' : ℝ → ℂ := fun x ↦ (Complex.exp (x * Complex.I) - (1 + x * Complex.I)) * Complex.I
  have hf : ∀ x : ℝ, HasDerivAt f (f' x) x := fun x ↦ by
    have hc : HasDerivAt (fun y : ℝ ↦ (y : ℂ)) 1 x := Complex.ofRealCLM.hasDerivAt
    have hsq : HasDerivAt (fun y : ℝ ↦ (y : ℂ) ^ 2 / 2) (x : ℂ) x :=
      ((hc.pow 2).div_const 2).congr_deriv (by push_cast; ring)
    have hpoly : HasDerivAt (fun y : ℝ ↦ (1 : ℂ) + y * Complex.I - (y : ℂ) ^ 2 / 2)
        (0 + 1 * Complex.I - (x : ℂ)) x :=
      ((hasDerivAt_const x (1 : ℂ)).add (hc.mul_const Complex.I)).sub hsq
    refine ((hasDerivAt_exp_mul_I x).sub hpoly).congr_deriv ?_
    dsimp only [f']; linear_combination (x : ℂ) * Complex.I_mul_I
  have hB (x : ℝ) : HasDerivAt (fun y : ℝ ↦ y ^ 3 / 6) (x ^ 2 / 2) x := by
    convert (hasDerivAt_pow 3 x).div_const 6 using 1; ring
  rw [abs_of_nonneg hu]
  exact image_norm_le_of_norm_deriv_right_le_deriv_boundary
    (fun x _ ↦ (hf x).continuousAt.continuousWithinAt) (fun x _ ↦ (hf x).hasDerivWithinAt)
    (by simp [f]) hB
    (fun x _ ↦ by
      simp only [f', norm_mul, Complex.norm_I, mul_one]
      exact norm_exp_mul_I_sub_linear_le x) ⟨hu, le_rfl⟩

/-- Linear-exponential remainder bound `|(1 - w) - exp (-w)| ≤ w ^ 2 / 2` for `0 ≤ w`. -/
theorem abs_one_sub_sub_exp_neg_le {w : ℝ} (hw : 0 ≤ w) :
    |(1 - w) - Real.exp (-w)| ≤ w ^ 2 / 2 := by
  let g : ℝ → ℝ := fun x ↦ Real.exp (-x) - (1 - x)
  have hg : ∀ x : ℝ, HasDerivAt g (1 - Real.exp (-x)) x := fun x ↦ by
    have h1 : HasDerivAt (fun y : ℝ ↦ Real.exp (-y)) (-Real.exp (-x)) x := by
      simpa using (hasDerivAt_neg x).exp
    have h2 : HasDerivAt (fun y : ℝ ↦ 1 - y) (-1) x := by simpa using (hasDerivAt_id x).const_sub 1
    exact (h1.sub h2).congr_deriv (by ring)
  have hB (x : ℝ) : HasDerivAt (fun y : ℝ ↦ y ^ 2 / 2) x x := by
    simpa using (hasDerivAt_pow 2 x).div_const 2
  rw [abs_sub_comm,
    abs_of_nonneg (show 0 ≤ Real.exp (-w) - (1 - w) by linarith [Real.add_one_le_exp (-w)])]
  exact image_le_of_deriv_right_le_deriv_boundary
    (fun x _ ↦ (hg x).continuousAt.continuousWithinAt) (fun x _ ↦ (hg x).hasDerivWithinAt)
    (by simp [g]) (fun x _ ↦ (hB x).continuousAt.continuousWithinAt)
    (fun x _ ↦ (hB x).hasDerivWithinAt) (fun x _ ↦ by linarith [Real.add_one_le_exp (-x)])
    ⟨hw, le_rfl⟩

private lemma memLp_two_of_integrable_rpow_two_add {Ω₀ : Type*} {mΩ₀ : MeasurableSpace Ω₀}
    {μ : Measure Ω₀} [IsFiniteMeasure μ] {Z : Ω₀ → ℝ} {δ : ℝ} (hδ : 0 < δ)
    (hZ : AEStronglyMeasurable Z μ) (hint : Integrable (fun ω ↦ |Z ω| ^ (2 + δ)) μ) :
    MemLp Z 2 μ := by
  refine (memLp_two_iff_integrable_sq hZ).mpr <|
    ((integrable_const (1 : ℝ)).add hint).mono' (hZ.pow 2) (.of_forall fun ω ↦ ?_)
  simp only [Pi.add_apply, Real.norm_of_nonneg (sq_nonneg (Z ω))]
  have hnonneg : 0 ≤ |Z ω| ^ (2 + δ) := Real.rpow_nonneg (abs_nonneg _) _
  rcases le_or_gt |Z ω| 1 with hle | hgt
  · have hsq : Z ω ^ 2 ≤ 1 := by rw [← sq_abs]; nlinarith [abs_nonneg (Z ω)]
    linarith
  · have hsq : Z ω ^ 2 ≤ |Z ω| ^ (2 + δ) := by
      rw [← sq_abs, ← Real.rpow_two]; exact Real.rpow_le_rpow_of_exponent_le hgt.le (by linarith)
    linarith

end Helpers

/-! ### Definition and Basic API of the Lindeberg Condition -/

section LindebergDef

variable {Ω : ℕ → Type*} {mΩ : ∀ n, MeasurableSpace (Ω n)}

/-- A real triangular array `X : (n : ℕ) → ℕ → Ω n → ℝ` with row lengths `k : ℕ → ℕ` satisfies the
**Lindeberg condition** with respect to measures `P : (n : ℕ) → Measure (Ω n)` if every active
entry `X n j` (`j < k n`) belongs to `L²(P n)` and, for every `ε > 0`, the truncated second-moment
row sums `∑ j ∈ Finset.range (k n), ∫ ω in {ω | ε < |X n j ω|}, X n j ω ^ 2 ∂P n` tend to `0`. -/
def IsLindebergArray (X : (n : ℕ) → ℕ → Ω n → ℝ) (k : ℕ → ℕ) (P : (n : ℕ) → Measure (Ω n)) :
    Prop :=
  (∀ n, ∀ j < k n, MemLp (X n j) 2 (P n)) ∧ ∀ ε : ℝ, 0 < ε →
    Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), ∫ ω in {ω | ε < |X n j ω|}, X n j ω ^ 2 ∂P n)
      atTop (𝓝 0)

/-- Definitional unfolding of `ProbabilityTheory.IsLindebergArray`. -/
theorem isLindebergArray_def (X : (n : ℕ) → ℕ → Ω n → ℝ) (k : ℕ → ℕ)
    (P : (n : ℕ) → Measure (Ω n)) :
    IsLindebergArray X k P =
      ((∀ n, ∀ j < k n, MemLp (X n j) 2 (P n)) ∧ ∀ ε : ℝ, 0 < ε →
        Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), ∫ ω in {ω | ε < |X n j ω|}, X n j ω ^ 2 ∂P n)
          atTop (𝓝 0)) := by rfl

/-- Equivalence characterization of `ProbabilityTheory.IsLindebergArray`. -/
@[simp, grind =]
theorem isLindebergArray_iff {X : (n : ℕ) → ℕ → Ω n → ℝ} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} :
    IsLindebergArray X k P ↔
      (∀ n, ∀ j < k n, MemLp (X n j) 2 (P n)) ∧ ∀ ε : ℝ, 0 < ε →
        Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), ∫ ω in {ω | ε < |X n j ω|}, X n j ω ^ 2 ∂P n)
          atTop (𝓝 0) := by rfl

/-- Every active entry `X n j` (`j < k n`) of a Lindeberg triangular array belongs to `L²(P n)`. -/
theorem IsLindebergArray.memLp {X : (n : ℕ) → ℕ → Ω n → ℝ} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} (h : IsLindebergArray X k P) (n : ℕ) {j : ℕ} (hj : j < k n) :
    MemLp (X n j) 2 (P n) := h.1 n j hj

/-- Every active entry `X n j` (`j < k n`) of a Lindeberg array has an integrable square. -/
theorem IsLindebergArray.integrable_sq {X : (n : ℕ) → ℕ → Ω n → ℝ} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} (h : IsLindebergArray X k P) (n : ℕ) {j : ℕ} (hj : j < k n) :
    Integrable (fun ω ↦ X n j ω ^ 2) (P n) := (h.memLp n hj).integrable_sq

/-- For every `ε > 0`, the truncated second-moment row sums of a Lindeberg array tend to `0`. -/
theorem IsLindebergArray.tendsto_sum_setIntegral {X : (n : ℕ) → ℕ → Ω n → ℝ} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} (h : IsLindebergArray X k P) {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), ∫ ω in {ω | ε < |X n j ω|}, X n j ω ^ 2 ∂P n)
      atTop (𝓝 0) := h.2 ε hε

/-- The Lindeberg condition is invariant under almost everywhere modification of active entries. -/
theorem IsLindebergArray.congr {X Y : (n : ℕ) → ℕ → Ω n → ℝ} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} (h : IsLindebergArray X k P)
    (hXY : ∀ n, ∀ j < k n, X n j =ᵐ[P n] Y n j) : IsLindebergArray Y k P := by
  refine ⟨fun n j hj ↦ (h.memLp n hj).ae_eq (hXY n j hj), fun ε hε ↦
    (h.tendsto_sum_setIntegral hε).congr fun n ↦ Finset.sum_congr rfl fun j hj ↦ ?_⟩
  have hjk : j < k n := Finset.mem_range.mp hj
  rw [← integral_indicator₀ (nullMeasurableSet_abs_gt (h.memLp n hjk).aemeasurable ε),
    ← integral_indicator₀
      (nullMeasurableSet_abs_gt ((h.memLp n hjk).ae_eq (hXY n j hjk)).aemeasurable ε)]
  exact integral_congr_ae ((hXY n j hjk).mono fun _ hω ↦ by simp [Set.indicator_apply, hω])

/-- Arrays agreeing almost everywhere on active entries satisfy the Lindeberg condition together. -/
theorem isLindebergArray_congr {X Y : (n : ℕ) → ℕ → Ω n → ℝ} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} (hXY : ∀ n, ∀ j < k n, X n j =ᵐ[P n] Y n j) :
    IsLindebergArray X k P ↔ IsLindebergArray Y k P :=
  ⟨fun h ↦ h.congr hXY, fun h ↦ h.congr fun n j hj ↦ (hXY n j hj).symm⟩

/-- The identically zero triangular array satisfies the Lindeberg condition. -/
theorem isLindebergArray_zero (k : ℕ → ℕ) (P : (n : ℕ) → Measure (Ω n)) :
    IsLindebergArray (fun _ _ _ ↦ 0) k P := ⟨fun _ _ _ ↦ MemLp.zero, fun _ _ ↦ by simp⟩

/-- Any triangular array with identically zero row lengths satisfies the Lindeberg condition. -/
theorem isLindebergArray_zero_length (X : (n : ℕ) → ℕ → Ω n → ℝ) (P : (n : ℕ) → Measure (Ω n)) :
    IsLindebergArray X (fun _ ↦ 0) P :=
  ⟨fun _ _ hj ↦ (Nat.not_lt_zero _ hj).elim, fun _ _ ↦ by simp⟩

/-- Scaling every entry of a Lindeberg array by a real constant preserves `IsLindebergArray`. -/
theorem IsLindebergArray.const_mul {X : (n : ℕ) → ℕ → Ω n → ℝ} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} (h : IsLindebergArray X k P) (c : ℝ) :
    IsLindebergArray (fun n j ω ↦ c * X n j ω) k P := by
  refine ⟨fun n j hj ↦ (h.memLp n hj).const_mul c, fun ε hε ↦ ?_⟩
  by_cases hc : c = 0
  · subst hc; simp
  · have hc_pos : 0 < |c| := abs_pos.mpr hc
    have hrew : (fun n ↦ ∑ j ∈ Finset.range (k n),
          ∫ ω in {ω | ε < |c * X n j ω|}, (c * X n j ω) ^ 2 ∂P n) =
        fun n ↦ c ^ 2 * ∑ j ∈ Finset.range (k n),
          ∫ ω in {ω | ε / |c| < |X n j ω|}, X n j ω ^ 2 ∂P n := by
      ext n; rw [Finset.mul_sum]; refine Finset.sum_congr rfl fun j _ ↦ ?_
      have hset : {ω : Ω n | ε < |c * X n j ω|} = {ω : Ω n | ε / |c| < |X n j ω|} := by
        ext ω; simp [abs_mul, div_lt_iff₀' hc_pos]
      simp_rw [hset, mul_pow, integral_const_mul]
    rw [hrew]; simpa using (h.tendsto_sum_setIntegral (div_pos hε hc_pos)).const_mul (c ^ 2)

end LindebergDef

/-! ### Threshold Equivalence, Rademacher Witnesses, and Negligibility of Row Variances -/

section VarianceNegligibility

variable {Ω : ℕ → Type*} {mΩ : ∀ n, MeasurableSpace (Ω n)}

/-- Strict (`ε < |X n j ω|`) and weak (`ε ≤ |X n j ω|`) thresholds define the same Lindeberg
condition. -/
theorem isLindebergArray_iff_ge {X : (n : ℕ) → ℕ → Ω n → ℝ} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} :
    IsLindebergArray X k P ↔
      (∀ n, ∀ j < k n, MemLp (X n j) 2 (P n)) ∧ ∀ ε : ℝ, 0 < ε →
        Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), ∫ ω in {ω | ε ≤ |X n j ω|}, X n j ω ^ 2 ∂P n)
          atTop (𝓝 0) := by
  rw [isLindebergArray_iff]
  refine and_congr_right fun hmem ↦ ⟨fun hlt ε hε ↦ ?_, fun hge ε hε ↦ ?_⟩
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (hlt (ε / 2) (half_pos hε))
      (fun _ ↦ Finset.sum_nonneg fun _ _ ↦ integral_nonneg fun _ ↦ sq_nonneg _) fun n ↦
      Finset.sum_le_sum fun j hj ↦ ?_
    refine setIntegral_mono_set (hmem n j (Finset.mem_range.mp hj)).integrable_sq.integrableOn
      (.of_forall fun _ ↦ sq_nonneg _) (.of_forall fun ω (hω : ε ≤ |X n j ω|) ↦ ?_)
    change ε / 2 < |X n j ω|; linarith
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (hge ε hε)
      (fun _ ↦ Finset.sum_nonneg fun _ _ ↦ integral_nonneg fun _ ↦ sq_nonneg _) fun n ↦
      Finset.sum_le_sum fun j hj ↦ ?_
    exact setIntegral_mono_set (hmem n j (Finset.mem_range.mp hj)).integrable_sq.integrableOn
      (.of_forall fun _ ↦ sq_nonneg _) (.of_forall fun _ (hω : ε < |X n j _|) ↦ hω.le)

/-- Weak-threshold (`ε ≤ |X n j ω|`) truncated second-moment sums also tend to `0` for `ε > 0`. -/
theorem IsLindebergArray.tendsto_sum_setIntegral_ge {X : (n : ℕ) → ℕ → Ω n → ℝ} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} (h : IsLindebergArray X k P) {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), ∫ ω in {ω | ε ≤ |X n j ω|}, X n j ω ^ 2 ∂P n)
      atTop (𝓝 0) := (isLindebergArray_iff_ge.mp h).2 ε hε

/-- On `ℝ` with `TauCeti.Probability.rademacherMeasure`, the non-constant array
`X n j x = (√((n : ℝ) + 1))⁻¹ * x` with `k n = n + 1` satisfies `IsLindebergArray`. -/
theorem isLindebergArray_inv_sqrt_rademacherMeasure :
    IsLindebergArray (fun (n : ℕ) (_ : ℕ) (x : ℝ) ↦ (√((n : ℝ) + 1))⁻¹ * x)
      (fun n ↦ n + 1) (fun _ ↦ TauCeti.Probability.rademacherMeasure) := by
  rw [isLindebergArray_iff]
  refine ⟨fun _ _ _ ↦ (memLp_two_iff_integrable_sq (by fun_prop)).mpr
      (TauCeti.Probability.integrable_rademacherMeasure _), fun ε hε ↦
    tendsto_const_nhds.congr' ?_⟩
  filter_upwards [eventually_gt_atTop ⌊ε⁻¹ ^ 2⌋₊] with n hn
  have hgt : ε⁻¹ ^ 2 < (n : ℝ) + 1 := (Nat.lt_floor_add_one _).trans_le <| by
    have : (⌊ε⁻¹ ^ 2⌋₊ : ℝ) + 1 ≤ (n : ℝ) := by exact_mod_cast Nat.succ_le_of_lt hn
    linarith
  have hscale_le : (√((n : ℝ) + 1))⁻¹ ≤ ε := by
    refine ((inv_lt_comm₀ hε (Real.sqrt_pos.mpr (by positivity))).mp ?_).le
    rw [← Real.sqrt_sq (inv_nonneg.mpr hε.le)]; exact Real.sqrt_lt_sqrt (sq_nonneg _) hgt
  symm; refine Finset.sum_eq_zero fun _ _ ↦ ?_
  have hs : MeasurableSet {x : ℝ | ε < |(√((n : ℝ) + 1))⁻¹ * x|} :=
    (isOpen_lt continuous_const (continuous_abs.comp (continuous_const.mul continuous_id)))
      |>.measurableSet
  rw [← integral_indicator hs, TauCeti.Probability.integral_rademacherMeasure]
  have hout : ∀ x : ℝ, |x| = 1 → x ∉ {y : ℝ | ε < |(√((n : ℝ) + 1))⁻¹ * y|} := fun x hx ↦ by
    simp only [Set.mem_ofPred_eq, abs_mul, hx, mul_one, abs_inv,
      abs_of_nonneg (Real.sqrt_nonneg _), not_lt]
    exact hscale_le
  rw [Set.indicator_of_notMem (hout (-1) (by norm_num)),
    Set.indicator_of_notMem (hout 1 (by norm_num))]; norm_num

/-- On `ℝ` with `TauCeti.Probability.rademacherMeasure`, the unscaled identity array `Y n j x = x`
with row lengths `k n = 1` fails the Lindeberg condition. -/
theorem not_isLindebergArray_id_rademacherMeasure :
    ¬ IsLindebergArray (fun (_ : ℕ) (_ : ℕ) (x : ℝ) ↦ x) (fun _ ↦ 1)
        (fun _ ↦ TauCeti.Probability.rademacherMeasure) := by
  intro h
  have htend := h.tendsto_sum_setIntegral (ε := 1 / 2) (by positivity)
  have heq : (fun _ : ℕ ↦ ∑ _ ∈ Finset.range 1,
        ∫ x in {x : ℝ | (1 / 2 : ℝ) < |x|}, x ^ 2 ∂TauCeti.Probability.rademacherMeasure) =
      fun _ : ℕ ↦ (1 : ℝ) := by
    ext _; rw [Finset.sum_range_one]
    rw [← integral_indicator (isOpen_lt continuous_const continuous_abs).measurableSet,
      TauCeti.Probability.integral_rademacherMeasure,
      Set.indicator_of_mem (show (-1 : ℝ) ∈ {x : ℝ | (1 / 2 : ℝ) < |x|} by norm_num),
      Set.indicator_of_mem (show (1 : ℝ) ∈ {x : ℝ | (1 / 2 : ℝ) < |x|} by norm_num)]; norm_num
  rw [heq] at htend
  exact zero_ne_one (tendsto_nhds_unique htend tendsto_const_nhds)

/-- Non-vacuity witness: there exist probability measures on `ℝ`, positive row lengths, and a
non-constant triangular array satisfying `ProbabilityTheory.IsLindebergArray`. -/
theorem exists_nonconst_isLindebergArray :
    ∃ (P : ℕ → Measure ℝ) (k : ℕ → ℕ) (X : ℕ → ℕ → ℝ → ℝ),
      (∀ n, IsProbabilityMeasure (P n)) ∧ IsLindebergArray X k P ∧
        ∀ n, 0 < k n ∧ ∀ j < k n, ∃ x y : ℝ, X n j x ≠ X n j y := by
  refine ⟨fun _ ↦ TauCeti.Probability.rademacherMeasure, fun n ↦ n + 1,
    fun n _ x ↦ (√((n : ℝ) + 1))⁻¹ * x, fun _ ↦ inferInstance,
    isLindebergArray_inv_sqrt_rademacherMeasure, fun n ↦ ⟨Nat.succ_pos n, fun _ _ ↦ ⟨1, -1, ?_⟩⟩⟩
  have hpos : (0 : ℝ) < (√((n : ℝ) + 1))⁻¹ := by positivity
  linarith

/-- Non-tautology witness: there exist probability measures on `ℝ` and a row-wise `L²` triangular
array failing `ProbabilityTheory.IsLindebergArray`. -/
theorem exists_memLp_two_not_isLindebergArray :
    ∃ (P : ℕ → Measure ℝ) (k : ℕ → ℕ) (Y : ℕ → ℕ → ℝ → ℝ),
      (∀ n, IsProbabilityMeasure (P n)) ∧ (∀ n, ∀ j < k n, MemLp (Y n j) 2 (P n)) ∧
        ¬ IsLindebergArray Y k P :=
  ⟨fun _ ↦ TauCeti.Probability.rademacherMeasure, fun _ ↦ 1, fun _ _ x ↦ x, fun _ ↦ inferInstance,
    fun _ _ _ ↦ (memLp_two_iff_integrable_sq (by fun_prop)).mpr
      (TauCeti.Probability.integrable_rademacherMeasure _),
    not_isLindebergArray_id_rademacherMeasure⟩

/-- **Single-variable `L²` truncation inequality**: for any `Y ∈ L²(P₀)` on a probability space
`(Ω₀, P₀)` and any `ε : ℝ`, `∫ ω, Y ω ^ 2 ∂P₀ ≤ ε ^ 2 + ∫ ω in {ω | ε < |Y ω|}, Y ω ^ 2 ∂P₀`. -/
theorem integral_sq_le_sq_add_setIntegral_abs_gt {Ω₀ : Type*} {mΩ₀ : MeasurableSpace Ω₀}
    {P₀ : Measure Ω₀} [IsProbabilityMeasure P₀] {Y : Ω₀ → ℝ} (hY : MemLp Y 2 P₀) (ε : ℝ) :
    ∫ ω, Y ω ^ 2 ∂P₀ ≤ ε ^ 2 + ∫ ω in {ω | ε < |Y ω|}, Y ω ^ 2 ∂P₀ := by
  have hs : NullMeasurableSet {ω | ε < |Y ω|} P₀ := nullMeasurableSet_abs_gt hY.aemeasurable ε
  have hsq : Integrable (fun ω ↦ Y ω ^ 2) P₀ := hY.integrable_sq
  rw [← integral_add_compl₀ hs hsq, add_comm]; gcongr
  refine (integral_mono_ae hsq.integrableOn (integrable_const (ε ^ 2)) ?_).trans ?_
  · filter_upwards [ae_restrict_mem₀ hs.compl] with ω hω
    rw [← sq_abs]; exact pow_le_pow_left₀ (abs_nonneg _) (not_lt.mp hω) 2
  · rw [setIntegral_const, smul_eq_mul]
    have hprob : P₀.real {ω | ε < |Y ω|}ᶜ ≤ 1 :=
      (measureReal_mono (Set.subset_univ _) (measure_ne_top _ _)).trans_eq probReal_univ
    nlinarith [sq_nonneg ε]

/-- **Uniform negligibility of row variances**: if `X` satisfies the Lindeberg condition on
probability spaces `(P n)`, then `(Finset.range (k n)).fold max 0 (fun j ↦ ∫ ω, X n j ω ^ 2 ∂P n)`
converges to `0` as `n → ∞`. -/
theorem IsLindebergArray.tendsto_fold_max_integral_sq {X : (n : ℕ) → ℕ → Ω n → ℝ} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)] (hX : IsLindebergArray X k P) :
    Tendsto (fun n ↦ (Finset.range (k n)).fold max (0 : ℝ) (fun j ↦ ∫ ω, X n j ω ^ 2 ∂P n))
      atTop (𝓝 0) := by
  rw [Metric.tendsto_nhds]; intro δ hδ
  have hε : 0 < √(δ / 2) := Real.sqrt_pos.mpr (half_pos hδ)
  filter_upwards [(Metric.tendsto_nhds.mp (hX.tendsto_sum_setIntegral hε)) (δ / 2) (half_pos hδ)]
    with n hn
  rw [Real.dist_eq, sub_zero,
    abs_of_nonneg (fold_max_zero_nonneg (Finset.range (k n)) fun j ↦ ∫ ω, X n j ω ^ 2 ∂P n)]
  have hsum_nn :
      0 ≤ ∑ i ∈ Finset.range (k n), ∫ ω in {ω | √(δ / 2) < |X n i ω|}, X n i ω ^ 2 ∂P n :=
    Finset.sum_nonneg fun _ _ ↦ integral_nonneg fun _ ↦ sq_nonneg _
  rw [Real.dist_eq, sub_zero, abs_of_nonneg hsum_nn] at hn
  have hbound : (Finset.range (k n)).fold max (0 : ℝ) (fun j ↦ ∫ ω, X n j ω ^ 2 ∂P n) ≤
      δ / 2 + ∑ i ∈ Finset.range (k n), ∫ ω in {ω | √(δ / 2) < |X n i ω|}, X n i ω ^ 2 ∂P n := by
    refine fold_max_zero_le (Finset.range (k n)) (add_nonneg (half_pos hδ).le hsum_nn) fun j hj ↦ ?_
    have h1 := integral_sq_le_sq_add_setIntegral_abs_gt
      (hX.memLp n (Finset.mem_range.mp hj)) (√(δ / 2))
    rw [Real.sq_sqrt (half_pos hδ).le] at h1
    have h2 := Finset.single_le_sum
      (f := fun i ↦ ∫ ω in {ω | √(δ / 2) < |X n i ω|}, X n i ω ^ 2 ∂P n)
      (fun _ _ ↦ integral_nonneg fun _ ↦ sq_nonneg _) hj
    linarith
  linarith

/-- **Quadratic row-variance negligibility**: if `X` satisfies the Lindeberg condition on
probability spaces `(P n)` and `∑ j ∈ Finset.range (k n), ∫ ω, X n j ω ^ 2 ∂P n → v`, then
`∑ j ∈ Finset.range (k n), (∫ ω, X n j ω ^ 2 ∂P n) ^ 2 → 0`. -/
theorem IsLindebergArray.tendsto_sum_sq_integral_sq {X : (n : ℕ) → ℕ → Ω n → ℝ} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)] {v : ℝ}
    (hX : IsLindebergArray X k P)
    (hvar : Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), ∫ ω, X n j ω ^ 2 ∂P n) atTop (𝓝 v)) :
    Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), (∫ ω, X n j ω ^ 2 ∂P n) ^ 2) atTop (𝓝 0) := by
  have hprod : Tendsto (fun n ↦
      (Finset.range (k n)).fold max (0 : ℝ) (fun i ↦ ∫ ω, X n i ω ^ 2 ∂P n) *
        ∑ j ∈ Finset.range (k n), ∫ ω, X n j ω ^ 2 ∂P n) atTop (𝓝 0) := by
    simpa using hX.tendsto_fold_max_integral_sq.mul hvar
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hprod
    (fun _ ↦ Finset.sum_nonneg fun _ _ ↦ sq_nonneg _) fun n ↦ ?_
  rw [Finset.mul_sum]; refine Finset.sum_le_sum fun j hj ↦ ?_; rw [sq]
  exact mul_le_mul_of_nonneg_right (le_fold_max_zero (f := fun i ↦ ∫ ω, X n i ω ^ 2 ∂P n) hj)
    (integral_nonneg fun _ ↦ sq_nonneg _)

end VarianceNegligibility

/-! ### The Lindeberg–Feller Central Limit Theorem -/

section LindebergFellerCLT

/-- **Single-summand characteristic-function comparison**: for a centered random variable
`Y ∈ L²(P₀)` on a probability space `(Ω₀, P₀)` with second moment `τ = ∫ ω, Y ω ^ 2 ∂P₀`, any
frequency `t : ℝ`, and any truncation level `ε > 0`, `‖charFun (P₀.map Y) t - exp (-t^2 * τ / 2)‖`
is bounded by `|t|^3 * ε * τ / 6 + t^2 * ∫_{ε < |Y|} Y^2 + t^4 * τ^2 / 8`. -/
theorem norm_charFun_map_sub_exp_le {Ω₀ : Type*} {mΩ₀ : MeasurableSpace Ω₀}
    {P₀ : Measure Ω₀} [IsProbabilityMeasure P₀] {Y : Ω₀ → ℝ} (hY : MemLp Y 2 P₀)
    (hmean : ∫ ω, Y ω ∂P₀ = 0) (t : ℝ) {ε : ℝ} (hε : 0 < ε) :
    ‖charFun (P₀.map Y) t - Complex.exp (-(t ^ 2 * (∫ ω, Y ω ^ 2 ∂P₀) / 2))‖ ≤
      |t| ^ 3 * ε * (∫ ω, Y ω ^ 2 ∂P₀) / 6 + t ^ 2 * (∫ ω in {ω | ε < |Y ω|}, Y ω ^ 2 ∂P₀) +
        t ^ 4 * (∫ ω, Y ω ^ 2 ∂P₀) ^ 2 / 8 := by
  set τ : ℝ := ∫ ω, Y ω ^ 2 ∂P₀
  have hτ_nonneg : 0 ≤ τ := integral_nonneg fun _ ↦ sq_nonneg _
  have hY1 : Integrable Y P₀ := hY.integrable one_le_two
  have hY2 : Integrable (fun ω ↦ Y ω ^ 2) P₀ := hY.integrable_sq
  have hs : NullMeasurableSet {ω | ε < |Y ω|} P₀ := nullMeasurableSet_abs_gt hY.aemeasurable ε
  let R : ℝ → ℂ := fun u ↦ Complex.exp (u * Complex.I) - (1 + u * Complex.I - u ^ 2 / 2)
  have hchar : charFun (P₀.map Y) t = ∫ ω, Complex.exp ((t * Y ω : ℝ) * Complex.I) ∂P₀ := by
    rw [charFun_apply_real, integral_map hY.aemeasurable (by fun_prop)]
    simp only [Complex.ofReal_mul]
  have hint_exp : Integrable (fun ω ↦ Complex.exp ((t * Y ω : ℝ) * Complex.I)) P₀ :=
    Integrable.mono' (integrable_const (1 : ℝ))
      ((Complex.continuous_exp.comp
        ((Complex.continuous_ofReal.comp (continuous_const.mul continuous_id)).mul
          continuous_const)).comp_aestronglyMeasurable hY.aestronglyMeasurable)
      (.of_forall fun _ ↦ (Complex.norm_exp_ofReal_mul_I _).le)
  have hlin : Integrable (fun ω ↦ ((t * Y ω : ℝ) : ℂ) * Complex.I) P₀ :=
    (Complex.ofRealCLM.integrable_comp (hY1.const_mul t)).mul_const Complex.I
  have h1lin : Integrable (fun ω ↦ (1 : ℂ) + (t * Y ω : ℝ) * Complex.I) P₀ :=
    (integrable_const (1 : ℂ)).add hlin
  have hreal : Integrable (fun ω ↦ (t * Y ω) ^ 2 / 2) P₀ :=
    ((hY2.const_mul (t ^ 2)).div_const 2).congr (.of_forall fun _ ↦ by ring)
  have hsq : Integrable (fun ω ↦ ((t * Y ω : ℝ) : ℂ) ^ 2 / 2) P₀ :=
    (Complex.ofRealCLM.integrable_comp hreal).congr (.of_forall fun _ ↦ by simp)
  have hint_quad :
      Integrable (fun ω ↦ (1 : ℂ) + (t * Y ω : ℝ) * Complex.I - (t * Y ω : ℝ) ^ 2 / 2) P₀ :=
    h1lin.sub hsq
  have hint_quad_eq :
      ∫ ω, ((1 : ℂ) + (t * Y ω : ℝ) * Complex.I - (t * Y ω : ℝ) ^ 2 / 2) ∂P₀ =
        1 - ((t ^ 2 * τ / 2 : ℝ) : ℂ) := by
    rw [integral_sub h1lin hsq, integral_add (integrable_const (1 : ℂ)) hlin]
    have h2 : ∫ ω, ((t * Y ω : ℝ) : ℂ) * Complex.I ∂P₀ = 0 := by
      have hpull : (fun ω ↦ ((t * Y ω : ℝ) : ℂ) * Complex.I) =
          fun ω ↦ (Y ω : ℂ) * (t * Complex.I) := by ext ω; push_cast; ring
      rw [hpull, integral_mul_const, integral_complex_ofReal, hmean, Complex.ofReal_zero, zero_mul]
    have h3 : ∫ ω, ((t * Y ω : ℝ) : ℂ) ^ 2 / 2 ∂P₀ = ((t ^ 2 * τ / 2 : ℝ) : ℂ) := by
      have hpull : (fun ω ↦ ((t * Y ω : ℝ) : ℂ) ^ 2 / 2) =
          fun ω ↦ (((t ^ 2 / 2) * Y ω ^ 2 : ℝ) : ℂ) := by ext ω; push_cast; ring
      rw [hpull, integral_complex_ofReal, integral_const_mul]; push_cast; ring
    rw [h2, h3]; simp
  have hfirst : ‖charFun (P₀.map Y) t - (1 - ((t ^ 2 * τ / 2 : ℝ) : ℂ))‖ ≤
      |t| ^ 3 * ε * τ / 6 + t ^ 2 * (∫ ω in {ω | ε < |Y ω|}, Y ω ^ 2 ∂P₀) := by
    rw [hchar, ← hint_quad_eq, ← integral_sub hint_exp hint_quad]
    refine (norm_integral_le_integral_norm _).trans ?_
    let dom : Ω₀ → ℝ := fun ω ↦
      (|t| ^ 3 * ε / 6) * Y ω ^ 2 + {ω | ε < |Y ω|}.indicator (fun ω' ↦ t ^ 2 * Y ω' ^ 2) ω
    have hdom_ind : Integrable (fun ω ↦ {ω | ε < |Y ω|}.indicator (fun ω' ↦ t ^ 2 * Y ω' ^ 2) ω)
        P₀ := (hY2.const_mul (t ^ 2)).integrableOn.integrable_indicator₀ hs
    have hmono : ∫ ω, ‖R (t * Y ω)‖ ∂P₀ ≤ ∫ ω, dom ω ∂P₀ := by
      refine integral_mono (hint_exp.sub hint_quad).norm
        ((hY2.const_mul (|t| ^ 3 * ε / 6)).add hdom_ind) fun ω ↦ ?_
      dsimp only [R, dom]
      by_cases hω : ε < |Y ω|
      · rw [Set.indicator_of_mem hω]
        have hnonneg : 0 ≤ (|t| ^ 3 * ε / 6) * Y ω ^ 2 := by positivity
        nlinarith [norm_exp_mul_I_sub_quadratic_le_sq (t * Y ω)]
      · rw [Set.indicator_of_notMem hω, add_zero]
        refine (norm_exp_mul_I_sub_quadratic_le_cube (t * Y ω)).trans ?_
        have hcube : |t * Y ω| ^ 3 / 6 = (|t| ^ 3 * |Y ω| / 6) * Y ω ^ 2 := by
          rw [abs_mul, mul_pow, show |Y ω| ^ 3 = |Y ω| * |Y ω| ^ 2 by ring, sq_abs]; ring
        rw [hcube]
        exact mul_le_mul_of_nonneg_right
          (div_le_div_of_nonneg_right
            (mul_le_mul_of_nonneg_left (not_lt.mp hω) (by positivity)) (by norm_num)) (sq_nonneg _)
    refine hmono.trans_eq ?_; dsimp only [dom]
    rw [integral_add (hY2.const_mul (|t| ^ 3 * ε / 6)) hdom_ind,
      integral_const_mul, integral_indicator₀ hs, integral_const_mul]; ring
  have hsecond : ‖(1 - ((t ^ 2 * τ / 2 : ℝ) : ℂ)) - Complex.exp (-(t ^ 2 * τ / 2))‖ ≤
      t ^ 4 * τ ^ 2 / 8 := by
    have hcast : (1 - ((t ^ 2 * τ / 2 : ℝ) : ℂ)) - Complex.exp (-(t ^ 2 * τ / 2)) =
        (((1 - t ^ 2 * τ / 2) - Real.exp (-(t ^ 2 * τ / 2)) : ℝ) : ℂ) := by
      rw [Complex.ofReal_sub, Complex.ofReal_sub, Complex.ofReal_one, Complex.ofReal_exp]
      push_cast; ring
    rw [hcast, Complex.norm_real, Real.norm_eq_abs]
    exact (abs_one_sub_sub_exp_neg_le (by positivity)).trans_eq (by ring)
  exact (norm_sub_le_norm_sub_add_norm_sub _ (1 - ((t ^ 2 * τ / 2 : ℝ) : ℂ)) _).trans
    (add_le_add hfirst hsecond)

section RowArray

variable {Ω : ℕ → Type*} {mΩ : ∀ n, MeasurableSpace (Ω n)}

/-- **Lindeberg–Feller central limit theorem (characteristic-function exponential form)**: for a
row-wise mutually independent centered triangular array `X` satisfying
`ProbabilityTheory.IsLindebergArray` whose row second-moment sums converge to `v : ℝ≥0`, the
characteristic functions of the row sums converge pointwise to `t ↦ exp (-v * t^2 / 2)`. -/
theorem IsLindebergArray.tendsto_charFun_sum_exp {X : (n : ℕ) → ℕ → Ω n → ℝ} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)] {v : ℝ≥0}
    (hX : IsLindebergArray X k P)
    (hindep : ∀ n, iIndepFun ((Finset.range (k n)).restrict (X n)) (P n))
    (hmean : ∀ n, ∀ j < k n, ∫ ω, X n j ω ∂P n = 0)
    (hvar : Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), ∫ ω, X n j ω ^ 2 ∂P n) atTop (𝓝 (v : ℝ)))
    (t : ℝ) : Tendsto (fun n ↦ charFun ((P n).map (fun ω ↦ ∑ j ∈ Finset.range (k n), X n j ω)) t)
      atTop (𝓝 (Complex.exp (-(v : ℝ) * t ^ 2 / 2))) := by
  let V : ℕ → ℝ := fun n ↦ ∑ j ∈ Finset.range (k n), ∫ ω, X n j ω ^ 2 ∂P n
  have hdiff_zero : Tendsto (fun n ↦
      charFun ((P n).map (fun ω ↦ ∑ j ∈ Finset.range (k n), X n j ω)) t -
        Complex.exp (-(t ^ 2 * V n / 2))) atTop (𝓝 0) := by
    rw [tendsto_zero_iff_norm_tendsto_zero, Metric.tendsto_nhds]; intro δ hδ
    let C : ℝ := |t| ^ 3 * ((v : ℝ) + 1) / 6
    have hC_nonneg : 0 ≤ C := by positivity
    let ε : ℝ := δ / (4 * (C + 1))
    have hε : 0 < ε := by positivity
    have ht_lind : Tendsto (fun n ↦
        t ^ 2 * ∑ j ∈ Finset.range (k n), ∫ ω in {ω | ε < |X n j ω|}, X n j ω ^ 2 ∂P n)
        atTop (𝓝 0) := by simpa using (hX.tendsto_sum_setIntegral hε).const_mul (t ^ 2)
    have ht_sq : Tendsto
        (fun n ↦ t ^ 4 * (∑ j ∈ Finset.range (k n), (∫ ω, X n j ω ^ 2 ∂P n) ^ 2) / 8)
        atTop (𝓝 0) := by
      simpa [div_eq_mul_inv] using
        ((hX.tendsto_sum_sq_integral_sq hvar).const_mul (t ^ 4)).mul_const (8 : ℝ)⁻¹
    filter_upwards [(tendsto_order.mp hvar).2 ((v : ℝ) + 1) (by linarith),
      (tendsto_order.mp ht_lind).2 (δ / 3) (by positivity),
      (tendsto_order.mp ht_sq).2 (δ / 3) (by positivity)] with n hnV hnL hnS
    rw [Real.dist_eq, sub_zero, abs_of_nonneg (norm_nonneg _)]
    have hprod_char : charFun ((P n).map (fun ω ↦ ∑ j ∈ Finset.range (k n), X n j ω)) t =
        ∏ j ∈ Finset.range (k n), charFun ((P n).map (X n j)) t := by
      simpa [Finset.prod_apply] using congr_fun ((hindep n).charFun_map_fun_finsetSum_eq_prod
        fun j hj ↦ (hX.memLp n (Finset.mem_range.mp hj)).aemeasurable) t
    have hprod_exp : Complex.exp (-(t ^ 2 * V n / 2)) =
        ∏ j ∈ Finset.range (k n), Complex.exp (-(t ^ 2 * (∫ ω, X n j ω ^ 2 ∂P n) / 2)) := by
      rw [← Complex.exp_sum]; congr 1; dsimp only [V]; push_cast
      rw [Finset.mul_sum, Finset.sum_div, ← Finset.sum_neg_distrib]
    have htele : ‖charFun ((P n).map (fun ω ↦ ∑ j ∈ Finset.range (k n), X n j ω)) t -
          Complex.exp (-(t ^ 2 * V n / 2))‖ ≤
        |t| ^ 3 * ε * V n / 6 +
          t ^ 2 * (∑ j ∈ Finset.range (k n), ∫ ω in {ω | ε < |X n j ω|}, X n j ω ^ 2 ∂P n) +
          t ^ 4 * (∑ j ∈ Finset.range (k n), (∫ ω, X n j ω ^ 2 ∂P n) ^ 2) / 8 := by
      rw [hprod_char, hprod_exp]
      refine (TauCeti.norm_prod_sub_prod_le_sum_norm_sub (Finset.range (k n))
        (fun _ _ ↦ norm_charFun_le_one t) (fun j _ ↦ ?_)).trans ?_
      · have hcast : Complex.exp (-(t ^ 2 * (∫ ω, X n j ω ^ 2 ∂P n) / 2)) =
            ((Real.exp (-(t ^ 2 * (∫ ω, X n j ω ^ 2 ∂P n) / 2)) : ℝ) : ℂ) := by
          rw [Complex.ofReal_exp]; push_cast; ring
        rw [hcast, Complex.norm_real, Real.norm_of_nonneg (Real.exp_pos _).le, Real.exp_le_one_iff]
        nlinarith [sq_nonneg t,
          show 0 ≤ ∫ ω, X n j ω ^ 2 ∂P n from integral_nonneg fun _ ↦ sq_nonneg _]
      · refine (Finset.sum_le_sum fun j hj ↦
          norm_charFun_map_sub_exp_le (hX.memLp n (Finset.mem_range.mp hj))
            (hmean n j (Finset.mem_range.mp hj)) t hε).trans_eq ?_
        dsimp only [V]
        rw [Finset.sum_add_distrib, Finset.sum_add_distrib, ← Finset.sum_div, ← Finset.mul_sum,
          ← Finset.mul_sum, ← Finset.sum_div, ← Finset.mul_sum]
    have hle1 : |t| ^ 3 * ε * V n / 6 ≤ ε * C := by
      have := mul_le_mul_of_nonneg_left hnV.le (show 0 ≤ |t| ^ 3 * ε by positivity)
      dsimp only [C]; linarith
    have hle2 : ε * C ≤ δ / 4 := by
      dsimp only [ε]; rw [div_mul_eq_mul_div, div_le_div_iff₀ (by positivity) (by norm_num)]
      linarith
    linarith
  have hexp_tendsto : Tendsto (fun n ↦ Complex.exp (-(t ^ 2 * V n / 2))) atTop
      (𝓝 (Complex.exp (-(v : ℝ) * t ^ 2 / 2))) := by
    have hcont : Continuous fun x : ℝ ↦ Complex.exp (-(t ^ 2 * (x : ℂ) / 2)) := by fun_prop
    have h1 : Tendsto (fun n ↦ Complex.exp (-(t ^ 2 * (V n : ℂ) / 2))) atTop
        (𝓝 (Complex.exp (-(t ^ 2 * ((v : ℝ) : ℂ) / 2)))) :=
      (hcont.tendsto (v : ℝ)).comp hvar
    rwa [show -(t ^ 2 * ((v : ℝ) : ℂ) / 2) = -((v : ℝ) : ℂ) * t ^ 2 / 2 by ring] at h1
  simpa using hdiff_zero.add hexp_tendsto

/-- **Lindeberg–Feller central limit theorem (`charFun (gaussianReal 0 v)` form)**: under the
hypotheses of `ProbabilityTheory.IsLindebergArray.tendsto_charFun_sum_exp`, the characteristic
functions of the row sums converge pointwise to `charFun (gaussianReal 0 v)`. -/
theorem IsLindebergArray.tendsto_charFun_sum {X : (n : ℕ) → ℕ → Ω n → ℝ} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)] {v : ℝ≥0}
    (hX : IsLindebergArray X k P)
    (hindep : ∀ n, iIndepFun ((Finset.range (k n)).restrict (X n)) (P n))
    (hmean : ∀ n, ∀ j < k n, ∫ ω, X n j ω ∂P n = 0)
    (hvar : Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), ∫ ω, X n j ω ^ 2 ∂P n) atTop (𝓝 (v : ℝ)))
    (t : ℝ) : Tendsto (fun n ↦ charFun ((P n).map (fun ω ↦ ∑ j ∈ Finset.range (k n), X n j ω)) t)
      atTop (𝓝 (charFun (gaussianReal 0 v) t)) := by
  have hgauss : charFun (gaussianReal 0 v) t = Complex.exp (-(v : ℝ) * t ^ 2 / 2) := by
    rw [charFun_gaussianReal]; simp [neg_div]
  rw [hgauss]; exact hX.tendsto_charFun_sum_exp hindep hmean hvar t

/-- **Lindeberg–Feller central limit theorem (`ProbabilityMeasure` weak-convergence form)**: under
row-wise mutual independence, zero means, the Lindeberg condition, and row second-moment convergence
to `v : ℝ≥0`, the pushforward laws of the row sums converge weakly in `ProbabilityMeasure ℝ` to
`gaussianReal 0 v`. -/
theorem IsLindebergArray.tendsto_probabilityMeasure_map_sum {X : (n : ℕ) → ℕ → Ω n → ℝ}
    {k : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)] {v : ℝ≥0}
    (hX : IsLindebergArray X k P)
    (hindep : ∀ n, iIndepFun ((Finset.range (k n)).restrict (X n)) (P n))
    (hmean : ∀ n, ∀ j < k n, ∫ ω, X n j ω ∂P n = 0)
    (hvar : Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), ∫ ω, X n j ω ^ 2 ∂P n) atTop (𝓝 (v : ℝ))) :
    Tendsto (β := ProbabilityMeasure ℝ)
      (fun n ↦ ⟨(P n).map (fun ω ↦ ∑ j ∈ Finset.range (k n), X n j ω), inferInstance⟩)
      atTop (𝓝 ⟨gaussianReal 0 v, inferInstance⟩) :=
  ProbabilityMeasure.tendsto_of_tendsto_charFun fun t ↦ hX.tendsto_charFun_sum hindep hmean hvar t

/-- **Lindeberg–Feller central limit theorem (`TendstoInDistribution` form)**: if a row-wise
mutually independent centered triangular array `X` satisfies `ProbabilityTheory.IsLindebergArray`
and its row second-moment sums converge to `v : ℝ≥0`, then its row sums converge in distribution to
any random variable `Z` with law `gaussianReal 0 v`. -/
theorem IsLindebergArray.tendstoInDistribution_sum {X : (n : ℕ) → ℕ → Ω n → ℝ} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)] {Ω' : Type*}
    {mΩ' : MeasurableSpace Ω'} {P' : Measure Ω'} [IsProbabilityMeasure P'] {Z : Ω' → ℝ} {v : ℝ≥0}
    (hX : IsLindebergArray X k P)
    (hindep : ∀ n, iIndepFun ((Finset.range (k n)).restrict (X n)) (P n))
    (hmean : ∀ n, ∀ j < k n, ∫ ω, X n j ω ∂P n = 0)
    (hvar : Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), ∫ ω, X n j ω ^ 2 ∂P n) atTop (𝓝 (v : ℝ)))
    (hZ : HasLaw Z (gaussianReal 0 v) P') :
    TendstoInDistribution (fun n ω ↦ ∑ j ∈ Finset.range (k n), X n j ω) atTop Z P P' := by
  refine TendstoInDistribution.of_tendsto_charFun
    (fun n ↦ Finset.aemeasurable_fun_sum _ fun j hj ↦
      (hX.memLp n (Finset.mem_range.mp hj)).aemeasurable) hZ.aemeasurable fun t ↦ ?_
  rw [hZ.map_eq]; exact hX.tendsto_charFun_sum hindep hmean hvar t

end RowArray

end LindebergFellerCLT

/-! ### Lyapunov's Moment Criterion and Standardized Row-Wise i.i.d. CLT -/

section LyapunovCLT

variable {Ω : ℕ → Type*} {mΩ : ∀ n, MeasurableSpace (Ω n)}

/-- **Lyapunov's criterion**: on finite measure spaces `(P n)`, if `δ > 0`, every active entry
`X n j` (`j < k n`) is almost everywhere strongly measurable with `|X n j| ^ (2 + δ)` integrable,
and `∑ j ∈ Finset.range (k n), ∫ ω, |X n j ω| ^ (2 + δ) ∂P n → 0`, then `X` satisfies
`ProbabilityTheory.IsLindebergArray`. -/
theorem isLindebergArray_of_lyapunov {X : (n : ℕ) → ℕ → Ω n → ℝ} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsFiniteMeasure (P n)] {δ : ℝ} (hδ : 0 < δ)
    (hmeas : ∀ n, ∀ j < k n, AEStronglyMeasurable (X n j) (P n))
    (hint : ∀ n, ∀ j < k n, Integrable (fun ω ↦ |X n j ω| ^ (2 + δ)) (P n))
    (hlyap :
      Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), ∫ ω, |X n j ω| ^ (2 + δ) ∂P n) atTop (𝓝 0)) :
    IsLindebergArray X k P := by
  have hmem : ∀ n, ∀ j < k n, MemLp (X n j) 2 (P n) := fun n j hj ↦
    memLp_two_of_integrable_rpow_two_add hδ (hmeas n j hj) (hint n j hj)
  refine ⟨hmem, fun ε hε ↦ ?_⟩
  have hε_pos : 0 < ε ^ δ := Real.rpow_pos_of_pos hε δ
  have hdom : Tendsto
      (fun n ↦ (ε ^ δ)⁻¹ * ∑ j ∈ Finset.range (k n), ∫ ω, |X n j ω| ^ (2 + δ) ∂P n)
      atTop (𝓝 0) := by simpa using hlyap.const_mul (ε ^ δ)⁻¹
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hdom
    (fun _ ↦ Finset.sum_nonneg fun _ _ ↦ integral_nonneg fun _ ↦ sq_nonneg _) fun n ↦ ?_
  rw [Finset.mul_sum]; refine Finset.sum_le_sum fun j hj ↦ ?_
  have hjk : j < k n := Finset.mem_range.mp hj
  have hs : NullMeasurableSet {ω | ε < |X n j ω|} (P n) :=
    nullMeasurableSet_abs_gt (hmem n j hjk).aemeasurable ε
  refine (integral_mono_ae (hmem n j hjk).integrable_sq.integrableOn
    ((hint n j hjk).const_mul (ε ^ δ)⁻¹).integrableOn ?_).trans ?_
  · filter_upwards [ae_restrict_mem₀ hs] with ω (hω : ε < |X n j ω|)
    refine (le_inv_mul_iff₀ hε_pos).mpr ?_
    calc ε ^ δ * X n j ω ^ 2
        ≤ |X n j ω| ^ δ * X n j ω ^ 2 :=
          mul_le_mul_of_nonneg_right (Real.rpow_lt_rpow hε.le hω hδ).le (sq_nonneg _)
      _ = |X n j ω| ^ (2 : ℝ) * |X n j ω| ^ δ := by rw [← sq_abs, Real.rpow_two, mul_comm]
      _ = |X n j ω| ^ (2 + δ) := (Real.rpow_add (hε.trans hω) 2 δ).symm
  · rw [← integral_const_mul]
    exact setIntegral_le_integral ((hint n j hjk).const_mul (ε ^ δ)⁻¹)
      (.of_forall fun _ ↦ mul_nonneg (inv_nonneg.mpr hε_pos.le)
        (Real.rpow_nonneg (abs_nonneg _) _))

/-- **Lyapunov central limit theorem**: if a row-wise mutually independent centered triangular array
on probability spaces `(P n)` satisfies Lyapunov's `2 + δ` moment condition (`δ > 0`) and its row
second-moment sums converge to `v : ℝ≥0`, then its row sums converge in distribution to
`gaussianReal 0 v`. -/
theorem tendstoInDistribution_sum_of_lyapunov {X : (n : ℕ) → ℕ → Ω n → ℝ} {k : ℕ → ℕ}
    {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)] {Ω' : Type*}
    {mΩ' : MeasurableSpace Ω'} {P' : Measure Ω'} [IsProbabilityMeasure P'] {Z : Ω' → ℝ} {v : ℝ≥0}
    {δ : ℝ} (hδ : 0 < δ) (hmeas : ∀ n, ∀ j < k n, AEStronglyMeasurable (X n j) (P n))
    (hint : ∀ n, ∀ j < k n, Integrable (fun ω ↦ |X n j ω| ^ (2 + δ)) (P n))
    (hlyap : Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), ∫ ω, |X n j ω| ^ (2 + δ) ∂P n) atTop (𝓝 0))
    (hindep : ∀ n, iIndepFun ((Finset.range (k n)).restrict (X n)) (P n))
    (hmean : ∀ n, ∀ j < k n, ∫ ω, X n j ω ∂P n = 0)
    (hvar : Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), ∫ ω, X n j ω ^ 2 ∂P n) atTop (𝓝 (v : ℝ)))
    (hZ : HasLaw Z (gaussianReal 0 v) P') :
    TendstoInDistribution (fun n ω ↦ ∑ j ∈ Finset.range (k n), X n j ω) atTop Z P P' :=
  (isLindebergArray_of_lyapunov hδ hmeas hint hlyap).tendstoInDistribution_sum hindep hmean hvar hZ

/-- **Row-wise i.i.d. standardized Lyapunov central limit theorem**: if for each `n`,
`Y n 0, …, Y n (m n - 1)` (`1 ≤ m n`) are mutually independent and identically distributed with
mean `μ n`, positive variance `v n > 0`, and finite `2 + δ` central moment (`δ > 0`) satisfying
`(m n) ^ (-δ / 2) * (v n) ^ (-(2 + δ) / 2) * ∫ |Y n 0 - μ n| ^ (2 + δ) → 0`, then
`(√((m n : ℝ) * v n))⁻¹ * ∑ j ∈ Finset.range (m n), (Y n j ω - μ n)` converges in distribution to
`gaussianReal 0 1`. -/
theorem tendstoInDistribution_inv_sqrt_mul_sum_sub_of_lyapunov {Y : (n : ℕ) → ℕ → Ω n → ℝ}
    {m : ℕ → ℕ} {P : (n : ℕ) → Measure (Ω n)} [∀ n, IsProbabilityMeasure (P n)] {Ω' : Type*}
    {mΩ' : MeasurableSpace Ω'} {P' : Measure Ω'} [IsProbabilityMeasure P'] {Z : Ω' → ℝ}
    {μ v : ℕ → ℝ} {δ : ℝ} (hm : ∀ n, 1 ≤ m n) (hδ : 0 < δ)
    (hindep : ∀ n, iIndepFun ((Finset.range (m n)).restrict (Y n)) (P n))
    (hident : ∀ n, ∀ j < m n, IdentDistrib (Y n j) (Y n 0) (P n) (P n))
    (hμ : ∀ n, ∫ ω, Y n 0 ω ∂P n = μ n)
    (hv : ∀ n, ∫ ω, (Y n 0 ω - μ n) ^ 2 ∂P n = v n) (hv_pos : ∀ n, 0 < v n)
    (hint : ∀ n, Integrable (fun ω ↦ |Y n 0 ω - μ n| ^ (2 + δ)) (P n))
    (hlyap : Tendsto (fun n ↦ (m n : ℝ) ^ (-δ / 2) * v n ^ (-(2 + δ) / 2) *
      ∫ ω, |Y n 0 ω - μ n| ^ (2 + δ) ∂P n) atTop (𝓝 0))
    (hZ : HasLaw Z (gaussianReal 0 1) P') :
    TendstoInDistribution
      (fun n ω ↦ (√((m n : ℝ) * v n))⁻¹ * ∑ j ∈ Finset.range (m n), (Y n j ω - μ n))
      atTop Z P P' := by
  let s : ℕ → ℝ := fun n ↦ (√((m n : ℝ) * v n))⁻¹
  let X : (n : ℕ) → ℕ → Ω n → ℝ := fun n j ω ↦ s n * (Y n j ω - μ n)
  have hm_pos : ∀ n, (0 : ℝ) < m n := fun n ↦ Nat.cast_pos.mpr (hm n)
  have hs_pos : ∀ n, 0 < s n := fun n ↦
    inv_pos.mpr (Real.sqrt_pos.mpr (mul_pos (hm_pos n) (hv_pos n)))
  have hY0_mem2 : ∀ n, MemLp (Y n 0) 2 (P n) := fun n ↦
    ((memLp_two_of_integrable_rpow_two_add hδ
      ((hident n 0 (hm n)).aemeasurable_fst.aestronglyMeasurable.sub aestronglyMeasurable_const)
      (hint n)).add (memLp_const (μ n))).ae_eq (.of_forall fun _ ↦ sub_add_cancel _ _)
  have hid_pow : ∀ n, ∀ j < m n, IdentDistrib (fun ω ↦ |Y n j ω - μ n| ^ (2 + δ))
      (fun ω ↦ |Y n 0 ω - μ n| ^ (2 + δ)) (P n) (P n) := fun n j hj ↦
    (hident n j hj).comp (u := fun y : ℝ ↦ |y - μ n| ^ (2 + δ))
      ((continuous_abs.comp (continuous_id.sub continuous_const)).rpow_const
        fun _ ↦ Or.inr (by linarith)).measurable
  have hX_pow_eq : ∀ n j,
      (fun ω ↦ |X n j ω| ^ (2 + δ)) = fun ω ↦ s n ^ (2 + δ) * |Y n j ω - μ n| ^ (2 + δ) :=
    fun n j ↦ funext fun _ ↦ by
      dsimp only [X]
      rw [abs_mul, abs_of_pos (hs_pos n), Real.mul_rpow (hs_pos n).le (abs_nonneg _)]
  have hX_meas : ∀ n, ∀ j < m n, AEStronglyMeasurable (X n j) (P n) := fun n j hj ↦
    (((hident n j hj).aemeasurable_fst.aestronglyMeasurable).sub
      aestronglyMeasurable_const).const_mul (s n)
  have hX_int : ∀ n, ∀ j < m n, Integrable (fun ω ↦ |X n j ω| ^ (2 + δ)) (P n) := fun n j hj ↦ by
    rw [hX_pow_eq n j]; exact ((hid_pow n j hj).integrable_iff.mpr (hint n)).const_mul _
  have hX_lyap :
      Tendsto (fun n ↦ ∑ j ∈ Finset.range (m n), ∫ ω, |X n j ω| ^ (2 + δ) ∂P n) atTop (𝓝 0) := by
    refine hlyap.congr fun n ↦ ?_; symm
    have hterm : ∀ j ∈ Finset.range (m n), ∫ ω, |X n j ω| ^ (2 + δ) ∂P n =
        s n ^ (2 + δ) * ∫ ω, |Y n 0 ω - μ n| ^ (2 + δ) ∂P n := fun j hj ↦ by
      rw [hX_pow_eq n j, integral_const_mul, (hid_pow n j (Finset.mem_range.mp hj)).integral_eq]
    rw [Finset.sum_congr rfl hterm, Finset.sum_const, Finset.card_range, nsmul_eq_mul, ← mul_assoc]
    congr 1
    have hprod_pos : 0 < (m n : ℝ) * v n := mul_pos (hm_pos n) (hv_pos n)
    have hs_rpow : s n ^ (2 + δ) = (m n : ℝ) ^ (-(2 + δ) / 2) * v n ^ (-(2 + δ) / 2) := by
      dsimp only [s]
      rw [Real.sqrt_eq_rpow, ← Real.rpow_neg hprod_pos.le, ← Real.rpow_mul hprod_pos.le,
        show (-(1 / 2 : ℝ)) * (2 + δ) = -(2 + δ) / 2 by ring,
        Real.mul_rpow (hm_pos n).le (hv_pos n).le]
    rw [hs_rpow, ← mul_assoc]; congr 1
    calc (m n : ℝ) * (m n : ℝ) ^ (-(2 + δ) / 2)
        = (m n : ℝ) ^ (1 : ℝ) * (m n : ℝ) ^ (-(2 + δ) / 2) := by rw [Real.rpow_one]
      _ = (m n : ℝ) ^ (-δ / 2) := by rw [← Real.rpow_add (hm_pos n)]; congr 1; ring
  have hX_mean : ∀ n, ∀ j < m n, ∫ ω, X n j ω ∂P n = 0 := fun n j hj ↦ by
    have hYj_int : Integrable (Y n j) (P n) :=
      (hident n j hj).integrable_iff.mpr ((hY0_mem2 n).integrable one_le_two)
    dsimp only [X]
    rw [integral_const_mul, integral_sub hYj_int (integrable_const _), integral_const,
      probReal_univ, smul_eq_mul, one_mul, (hident n j hj).integral_eq, hμ n, sub_self, mul_zero]
  have hX_var : Tendsto (fun n ↦ ∑ j ∈ Finset.range (m n), ∫ ω, X n j ω ^ 2 ∂P n)
      atTop (𝓝 ((1 : ℝ≥0) : ℝ)) := by
    refine tendsto_const_nhds.congr fun n ↦ ?_; symm
    have hterm : ∀ j ∈ Finset.range (m n), ∫ ω, X n j ω ^ 2 ∂P n = (m n : ℝ)⁻¹ := fun j hj ↦ by
      have hid_sq :
          IdentDistrib (fun ω ↦ (Y n j ω - μ n) ^ 2) (fun ω ↦ (Y n 0 ω - μ n) ^ 2) (P n) (P n) :=
        (hident n j (Finset.mem_range.mp hj)).comp (u := fun y : ℝ ↦ (y - μ n) ^ 2) (by fun_prop)
      have hrew : (fun ω ↦ X n j ω ^ 2) = fun ω ↦ s n ^ 2 * (Y n j ω - μ n) ^ 2 :=
        funext fun _ ↦ by dsimp only [X]; ring
      rw [hrew, integral_const_mul, hid_sq.integral_eq, hv n]
      dsimp only [s]; rw [inv_pow, Real.sq_sqrt (mul_pos (hm_pos n) (hv_pos n)).le]
      field_simp [(hm_pos n).ne', (hv_pos n).ne']
    rw [Finset.sum_congr rfl hterm, Finset.sum_const, Finset.card_range, nsmul_eq_mul,
      mul_inv_cancel₀ (hm_pos n).ne', NNReal.coe_one]
  have hsum_eq : (fun n ω ↦ (√((m n : ℝ) * v n))⁻¹ * ∑ j ∈ Finset.range (m n), (Y n j ω - μ n)) =
      fun n ω ↦ ∑ j ∈ Finset.range (m n), X n j ω := funext₂ fun _ _ ↦ Finset.mul_sum _ _ _
  rw [hsum_eq]
  exact tendstoInDistribution_sum_of_lyapunov hδ hX_meas hX_int hX_lyap
    (fun n ↦ (hindep n).comp (fun _ y ↦ s n * (y - μ n)) (fun _ ↦ by fun_prop)) hX_mean hX_var hZ

end LyapunovCLT

/-! ### Weighted i.i.d. Central Limit Theorem -/

section WeightedIIDCLT

/-- If `X : ℕ → Ω₀ → ℝ` is identically distributed in `L²(P₀)`, the row weight sums
`∑ j ∈ Finset.range (k n), c n j ^ 2` converge to `v : ℝ`, and the weights `c n j` (`j < k n`)
are asymptotically uniformly small, then `c n j * X j ω` satisfies
`ProbabilityTheory.IsLindebergArray`. -/
theorem isLindebergArray_mul_of_identDistrib {Ω₀ : Type*} {mΩ₀ : MeasurableSpace Ω₀}
    {P₀ : Measure Ω₀} {X : ℕ → Ω₀ → ℝ} {k : ℕ → ℕ} {c : ℕ → ℕ → ℝ} {v : ℝ}
    (hX0 : MemLp (X 0) 2 P₀) (hident : ∀ j, IdentDistrib (X j) (X 0) P₀ P₀)
    (hc_sq : Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), c n j ^ 2) atTop (𝓝 v))
    (hc_max : ∀ ε : ℝ, 0 < ε → ∀ᶠ n in atTop, ∀ j < k n, |c n j| ≤ ε) :
    IsLindebergArray (fun n j ω ↦ c n j * X j ω) k (fun _ ↦ P₀) := by
  have hXj_mem : ∀ j, MemLp (X j) 2 P₀ := fun j ↦ (hident j).memLp_iff.mpr hX0
  refine ⟨fun n j _ ↦ (hXj_mem j).const_mul (c n j), fun ε hε ↦ ?_⟩
  let μ₀ : Measure ℝ := P₀.map (X 0)
  have hsq_μ₀ : Integrable (fun x : ℝ ↦ x ^ 2) μ₀ :=
    (integrable_map_measure (by fun_prop) hX0.aemeasurable).mpr hX0.integrable_sq
  have hmeas_M : ∀ M : ℕ, MeasurableSet {x : ℝ | (M : ℝ) < |x|} := fun _ ↦
    (isOpen_lt continuous_const continuous_abs).measurableSet
  have htail_zero :
      Tendsto (fun M : ℕ ↦ ∫ x in {x : ℝ | (M : ℝ) < |x|}, x ^ 2 ∂μ₀) atTop (𝓝 0) := by
    have hrew : (fun M : ℕ ↦ ∫ x in {x : ℝ | (M : ℝ) < |x|}, x ^ 2 ∂μ₀) =
        fun M : ℕ ↦ ∫ x, {x : ℝ | (M : ℝ) < |x|}.indicator (fun y : ℝ ↦ y ^ 2) x ∂μ₀ :=
      funext fun M ↦ (integral_indicator (hmeas_M M)).symm
    rw [hrew]
    have ht := tendsto_integral_of_dominated_convergence (fun x : ℝ ↦ x ^ 2)
      (fun M ↦ (continuous_pow 2).aestronglyMeasurable.indicator (hmeas_M M)) hsq_μ₀
      (fun M ↦ .of_forall fun x ↦ by
        by_cases hx : (M : ℝ) < |x|
        · rw [Set.indicator_of_mem (s := {y : ℝ | (M : ℝ) < |y|}) hx,
            Real.norm_of_nonneg (sq_nonneg x)]
        · rw [Set.indicator_of_notMem (s := {y : ℝ | (M : ℝ) < |y|}) hx, norm_zero]
          exact sq_nonneg x)
      (.of_forall fun x ↦ (tendsto_const_nhds (x := (0 : ℝ))).congr' <| by
        filter_upwards [eventually_gt_atTop ⌊|x|⌋₊] with M hM
        have hnot : ¬ (M : ℝ) < |x| := not_lt.mpr <|
          (Nat.lt_floor_add_one |x|).le.trans (by exact_mod_cast Nat.succ_le_of_lt hM)
        exact (Set.indicator_of_notMem (s := {y : ℝ | (M : ℝ) < |y|})
          (f := fun y : ℝ ↦ y ^ 2) hnot).symm)
    rwa [integral_zero] at ht
  rw [Metric.tendsto_nhds]; intro η hη
  have hv_nonneg : 0 ≤ v :=
    ge_of_tendsto' hc_sq fun _ ↦ Finset.sum_nonneg fun _ _ ↦ sq_nonneg _
  obtain ⟨M, hM_lt, hM_pos⟩ :=
    (((tendsto_order.mp htail_zero).2 (η / (2 * (v + 1))) (by positivity)).and
      (eventually_gt_atTop 0)).exists
  have hM_real : (0 : ℝ) < M := Nat.cast_pos.mpr hM_pos
  filter_upwards [(tendsto_order.mp hc_sq).2 (v + 1) (by linarith),
    hc_max (ε / M) (div_pos hε hM_real)] with n hn_sq hn_c
  rw [Real.dist_eq, sub_zero,
    abs_of_nonneg (Finset.sum_nonneg fun _ _ ↦ integral_nonneg fun _ ↦ sq_nonneg _)]
  have hterm_le : ∀ j ∈ Finset.range (k n),
      ∫ ω in {ω | ε < |c n j * X j ω|}, (c n j * X j ω) ^ 2 ∂P₀ ≤
        c n j ^ 2 * ∫ x in {x : ℝ | (M : ℝ) < |x|}, x ^ 2 ∂μ₀ := fun j hj ↦ by
    have hB : MeasurableSet {x : ℝ | ε < |c n j * x|} :=
      (isOpen_lt continuous_const (continuous_abs.comp (continuous_const.mul continuous_id)))
        |>.measurableSet
    have hmap : ∫ ω in {ω | ε < |c n j * X j ω|}, (c n j * X j ω) ^ 2 ∂P₀ =
        ∫ x in {x : ℝ | ε < |c n j * x|}, (c n j * x) ^ 2 ∂μ₀ := by
      dsimp only [μ₀]; rw [← (hident j).map_eq]
      exact (setIntegral_map hB
        ((continuous_pow 2).comp (continuous_const.mul continuous_id)).aestronglyMeasurable
        (hXj_mem j).aemeasurable).symm
    rw [hmap]; simp_rw [mul_pow, integral_const_mul]
    refine mul_le_mul_of_nonneg_left
      (setIntegral_mono_set hsq_μ₀.integrableOn (.of_forall fun _ ↦ sq_nonneg _)
        (.of_forall fun x (hx : ε < |c n j * x|) ↦ ?_)) (sq_nonneg _)
    change (M : ℝ) < |x|; rw [abs_mul] at hx
    have hprod : ε < ε / M * |x| :=
      hx.trans_le (mul_le_mul_of_nonneg_right (hn_c j (Finset.mem_range.mp hj)) (abs_nonneg x))
    refine lt_of_mul_lt_mul_left ?_ hε.le
    calc ε * (M : ℝ) < ε / M * |x| * M := mul_lt_mul_of_pos_right hprod hM_real
      _ = ε * |x| := by rw [mul_right_comm, div_mul_cancel₀ ε hM_real.ne']
  have hsum_le := (Finset.sum_le_sum hterm_le).trans_eq (Finset.sum_mul _ _ _).symm
  have hprod_le := mul_le_mul hn_sq.le hM_lt.le (integral_nonneg fun _ ↦ sq_nonneg _) (by linarith)
  have hhalf : (v + 1) * (η / (2 * (v + 1))) = η / 2 := by field_simp [show v + 1 ≠ 0 by linarith]
  linarith

/-- **Weighted i.i.d. central limit theorem**: if `X : ℕ → Ω₀ → ℝ` are mutually independent,
identically distributed random variables with mean `0` and second moment `1`,
`∑ j ∈ Finset.range (k n), c n j ^ 2 → v`, and the weights `c n j` (`j < k n`) are asymptotically
uniformly small, then `∑ j ∈ Finset.range (k n), c n j * X j ω` converges in distribution to
`gaussianReal 0 v`. -/
theorem tendstoInDistribution_sum_mul_of_identDistrib {Ω₀ : Type*} {mΩ₀ : MeasurableSpace Ω₀}
    {P₀ : Measure Ω₀} [IsProbabilityMeasure P₀] {Ω' : Type*} {mΩ' : MeasurableSpace Ω'}
    {P' : Measure Ω'} [IsProbabilityMeasure P'] {X : ℕ → Ω₀ → ℝ} {Z : Ω' → ℝ} {k : ℕ → ℕ}
    {c : ℕ → ℕ → ℝ} {v : ℝ≥0} (h0 : ∫ ω, X 0 ω ∂P₀ = 0) (h1 : ∫ ω, X 0 ω ^ 2 ∂P₀ = 1)
    (hindep : iIndepFun X P₀) (hident : ∀ j, IdentDistrib (X j) (X 0) P₀ P₀)
    (hc_sq : Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), c n j ^ 2) atTop (𝓝 (v : ℝ)))
    (hc_max : ∀ ε : ℝ, 0 < ε → ∀ᶠ n in atTop, ∀ j < k n, |c n j| ≤ ε)
    (hZ : HasLaw Z (gaussianReal 0 v) P') :
    TendstoInDistribution (fun n ω ↦ ∑ j ∈ Finset.range (k n), c n j * X j ω)
      atTop Z (fun _ ↦ P₀) P' := by
  have hX0 : MemLp (X 0) 2 P₀ :=
    (memLp_two_iff_integrable_sq (hident 0).aemeasurable_fst.aestronglyMeasurable).mpr
      (.of_integral_ne_zero (by rw [h1]; exact one_ne_zero))
  refine (isLindebergArray_mul_of_identDistrib hX0 hident hc_sq hc_max).tendstoInDistribution_sum
    (fun n ↦ (hindep.restrict (Finset.range (k n))).comp
      (fun j x ↦ c n j.1 * x) (fun _ ↦ by fun_prop))
    (fun n j _ ↦ by rw [integral_const_mul, (hident j).integral_eq, h0, mul_zero])
    (hc_sq.congr fun n ↦ Finset.sum_congr rfl fun j _ ↦ ?_) hZ
  have hid_sq : IdentDistrib (fun ω ↦ X j ω ^ 2) (fun ω ↦ X 0 ω ^ 2) P₀ P₀ :=
    (hident j).comp (u := fun x : ℝ ↦ x ^ 2) (by fun_prop)
  simp_rw [mul_pow, integral_const_mul, hid_sq.integral_eq, h1, mul_one]

/-- Vanishing cubic weight sums `∑ j ∈ Finset.range (k n), |c n j| ^ 3 → 0` imply asymptotic
uniform negligibility of `|c n j|` (`j < k n`). -/
theorem eventually_abs_le_of_tendsto_sum_abs_pow_three {k : ℕ → ℕ} {c : ℕ → ℕ → ℝ}
    (hc_cube : Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), |c n j| ^ 3) atTop (𝓝 0))
    {ε : ℝ} (hε : 0 < ε) : ∀ᶠ n in atTop, ∀ j < k n, |c n j| ≤ ε := by
  filter_upwards [(tendsto_order.mp hc_cube).2 (ε ^ 3) (pow_pos hε 3)] with n hn j hj
  have hlt : |c n j| ^ 3 < ε ^ 3 :=
    (Finset.single_le_sum (f := fun i ↦ |c n i| ^ 3) (fun _ _ ↦ pow_nonneg (abs_nonneg _) 3)
      (Finset.mem_range.mpr hj)).trans_lt hn
  by_contra hnot
  exact hlt.not_ge (pow_le_pow_left₀ hε.le (lt_of_not_ge hnot).le 3)

/-- Under vanishing cubic weight sums and convergent quadratic weight sums, `c n j * X j ω`
satisfies `ProbabilityTheory.IsLindebergArray`. -/
theorem isLindebergArray_mul_of_tendsto_sum_abs_pow_three {Ω₀ : Type*} {mΩ₀ : MeasurableSpace Ω₀}
    {P₀ : Measure Ω₀} {X : ℕ → Ω₀ → ℝ} {k : ℕ → ℕ} {c : ℕ → ℕ → ℝ} {v : ℝ}
    (hX0 : MemLp (X 0) 2 P₀) (hident : ∀ j, IdentDistrib (X j) (X 0) P₀ P₀)
    (hc_sq : Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), c n j ^ 2) atTop (𝓝 v))
    (hc_cube : Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), |c n j| ^ 3) atTop (𝓝 0)) :
    IsLindebergArray (fun n j ω ↦ c n j * X j ω) k (fun _ ↦ P₀) :=
  isLindebergArray_mul_of_identDistrib hX0 hident hc_sq fun _ hε ↦
    eventually_abs_le_of_tendsto_sum_abs_pow_three hc_cube hε

/-- **Weighted i.i.d. central limit theorem under vanishing cubic weight sums**: if
`X : ℕ → Ω₀ → ℝ` are i.i.d. with mean `0` and second moment `1`,
`∑ j ∈ Finset.range (k n), c n j ^ 2 → v`, and `∑ j ∈ Finset.range (k n), |c n j| ^ 3 → 0`, then
`∑ j ∈ Finset.range (k n), c n j * X j ω` converges in distribution to `gaussianReal 0 v`. -/
theorem tendstoInDistribution_sum_mul_of_tendsto_sum_abs_pow_three {Ω₀ : Type*}
    {mΩ₀ : MeasurableSpace Ω₀} {P₀ : Measure Ω₀} [IsProbabilityMeasure P₀] {Ω' : Type*}
    {mΩ' : MeasurableSpace Ω'} {P' : Measure Ω'} [IsProbabilityMeasure P'] {X : ℕ → Ω₀ → ℝ}
    {Z : Ω' → ℝ} {k : ℕ → ℕ} {c : ℕ → ℕ → ℝ} {v : ℝ≥0}
    (h0 : ∫ ω, X 0 ω ∂P₀ = 0) (h1 : ∫ ω, X 0 ω ^ 2 ∂P₀ = 1)
    (hindep : iIndepFun X P₀) (hident : ∀ j, IdentDistrib (X j) (X 0) P₀ P₀)
    (hc_sq : Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), c n j ^ 2) atTop (𝓝 (v : ℝ)))
    (hc_cube : Tendsto (fun n ↦ ∑ j ∈ Finset.range (k n), |c n j| ^ 3) atTop (𝓝 0))
    (hZ : HasLaw Z (gaussianReal 0 v) P') :
    TendstoInDistribution (fun n ω ↦ ∑ j ∈ Finset.range (k n), c n j * X j ω)
      atTop Z (fun _ ↦ P₀) P' :=
  tendstoInDistribution_sum_mul_of_identDistrib h0 h1 hindep hident hc_sq
    (fun _ hε ↦ eventually_abs_le_of_tendsto_sum_abs_pow_three hc_cube hε) hZ

end WeightedIIDCLT

end ProbabilityTheory

