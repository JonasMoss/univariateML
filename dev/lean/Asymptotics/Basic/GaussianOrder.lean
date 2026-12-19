module

public import Asymptotics.Basic.NormalizedGaussian
public import Asymptotics.Basic.NormalizedLe
import Asymptotics.Basic.PairedSample
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity

set_option linter.style.header false

/-! # Ordered Gaussian expectations

Represent both Gaussian laws by arbitrarily long sums of independent
copies. Equal variances and ordered covariances give a one-sided
Lindeberg estimate. The normalized cubic error vanishes as the number
of rows tends to infinity, leaving exact comparison.

## Deviations

Tests must admit a quadratic expansion with nonnegative mixed
coefficients. The compared Gaussian vectors are centered and have
matching marginal variances. Singular laws are allowed.
-/

public section
open Real MeasureTheory ProbabilityTheory Filter Topology
namespace Asymptotics.LindebergReplace

variable {J : Type*} [Fintype J] {μ ν : Measure (J → ℝ)} [IsGaussian μ] [IsGaussian ν]
  {F : (J → ℝ) → ℝ} {M C : ℝ}

omit [Fintype J] [IsGaussian μ] in
private theorem integral_coord {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {X : Ω → J → ℝ} (h : HasLaw X μ P) (j : J) :
    (∫ ω, X ω j ∂P) = ∫ x, x j ∂μ :=
  h.integral_comp (f := fun x ↦ x j) (measurable_pi_apply j).aestronglyMeasurable

omit [Fintype J] [IsGaussian μ] in
private theorem integral_product {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {X : Ω → J → ℝ} (h : HasLaw X μ P) (i j : J) :
    (∫ ω, X ω i * X ω j ∂P) = ∫ x, x i * x j ∂μ :=
  h.integral_comp (f := fun x ↦ x i * x j)
    ((measurable_pi_apply i).mul (measurable_pi_apply j)).aestronglyMeasurable

omit [Fintype J] [IsGaussian μ] in
private theorem integral_cube {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {X : Ω → J → ℝ} (h : HasLaw X μ P) (i : J) :
    (∫ ω, |X ω i| ^ 3 ∂P) = ∫ x, |x i| ^ 3 ∂μ :=
  h.integral_comp (f := fun x ↦ |x i| ^ 3)
    (by simpa [Real.norm_eq_abs] using
      ((measurable_pi_apply (X := fun _ : J ↦ ℝ) i).norm.pow_const 3).aestronglyMeasurable)

omit [Fintype J] in
private theorem coord_memLp [Finite J] {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {X : Ω → J → ℝ} (h : HasLaw X μ P) (j : J) :
    MemLp (fun ω ↦ X ω j) 3 P := by
  let := Fintype.ofFinite J
  exact h.memLp_comp (IsGaussian.memLp_dual μ (.proj j) 3 (by norm_num))

theorem PositiveTest.gaussian_le (hF : PositiveTest F M C)
    (hx : ∀ j, (∫ x, x j ∂μ) = 0) (hy : ∀ j, (∫ x, x j ∂ν) = 0)
    (hd : ∀ j, (∫ x, x j * x j ∂μ) = ∫ x, x j * x j ∂ν)
    (hc : ∀ j k, (∫ x, x j * x k ∂μ) ≤ ∫ x, x j * x k ∂ν) :
    (∫ x, F x ∂μ) ≤ ∫ x, F x ∂ν := by
  let r (j : J) := (∫ x, |x j| ^ 3 ∂μ) + ∫ x, |x j| ^ 3 ∂ν
  obtain ⟨ρ, hρ⟩ := (Set.finite_range r).bddAbove
  have ht : Tendsto (fun n : ℕ ↦ C * (Fintype.card J : ℝ) ^ 3 * (ρ / sqrt n))
      atTop (𝓝 0) := by
    have h := tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
    simpa only [Function.comp_def, mul_zero] using
      ((tendsto_const_nhds (x := ρ)).div_atTop h).const_mul (C * (Fintype.card J : ℝ) ^ 3)
  apply sub_nonpos.mp
  apply ge_of_tendsto ht
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  let A (i : Fin n) := (leftSample μ ν).obs i
  let B (i : Fin n) := (rightSample μ ν).obs i
  have ha (i : Fin n) : HasLaw (A i) μ (pairs μ ν) := (leftSample μ ν).law i
  have hb (i : Fin n) : HasLaw (B i) ν (pairs μ ν) := (rightSample μ ν).law i
  have ha' := normalized_gaussian_pi hx hn
    ((leftSample μ ν).independent.precomp Fin.val_injective) ha
  have hb' := normalized_gaussian_pi hy hn
    ((rightSample μ ν).independent.precomp Fin.val_injective) hb
  rw [← ha'.integral_comp hF.measurable.aestronglyMeasurable,
      ← hb'.integral_comp hF.measurable.aestronglyMeasurable]
  refine hF.normalized_le hn (A := A) (B := B)
    (fun i ↦ measurable_fst.comp (measurable_pi_apply _))
    (fun i ↦ measurable_snd.comp (measurable_pi_apply _))
    (paired_independent n measurable_id)
    (fun i ↦ coord_memLp (ha i)) (fun i ↦ coord_memLp (hb i)) ?_ ?_ ?_ ?_
  · intro i j
    rw [integral_coord (ha i), integral_coord (hb i), hx, hy]
  · intro i j
    rw [integral_product (ha i), integral_product (hb i), hd]
  · intro i j k
    rw [integral_product (ha i), integral_product (hb i)]
    exact hc j k
  · intro i j
    rw [integral_cube (ha i), integral_cube (hb i)]
    exact hρ (Set.mem_range_self j)

end Asymptotics.LindebergReplace
end
