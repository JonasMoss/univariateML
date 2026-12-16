module

public import Asymptotics.Families.BroadInformation

set_option linter.style.header false

/-! # Scale and shape derivative bounds for the broad power kernel

Writing the kernel as an exponential separates the two powers of the
logarithm in the Hessian. A margin in the shape range absorbs both
powers at either end of the observation space.

## Deviations

The bound is local at each strictly positive shape. It covers the
unnormalized loss, including its locally constant value at zero.
-/

public section

open Filter Topology Real
namespace Asymptotics.ThinEdge

local notation "E" => JointParam
private noncomputable def coord (j : Fin 2) : E →L[ℝ] ℝ :=
  PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ) j

private theorem norm_coord (j : Fin 2) : ‖coord j‖ ≤ 1 := by
  apply ContinuousLinearMap.opNorm_le_bound _ zero_le_one
  intro x
  rw [one_mul]
  exact PiLp.norm_apply_le x j

private noncomputable def exponentSlope (y : ℝ) (q : E) : E →L[ℝ] ℝ :=
  (y - q 0) • coord 1 + q 1 • (-coord 0)

private theorem exp_bound (y : ℝ) (q : E) :
    let f := fun p : E ↦ exp ((y - p 0) * p 1)
    let d := ‖exponentSlope y q‖
    ‖fderiv ℝ f q‖ + ‖fderiv ℝ (fderiv ℝ f) q‖ ≤ f q * (d + d ^ 2 + 2) := by
  intro f d
  let H := (-coord 0).smulRight (coord 1) + (coord 1).smulRight (-coord 0)
  have hd (p : E) : HasFDerivAt f (f p • exponentSlope y p) p :=
    (((coord 0).hasFDerivAt.const_sub y).mul (coord 1).hasFDerivAt).exp
  have he : fderiv ℝ f = fun p ↦ f p • exponentSlope y p := funext fun p ↦ (hd p).fderiv
  have hg : HasFDerivAt (exponentSlope y) H q :=
    (((coord 0).hasFDerivAt.const_sub y).smul_const (coord 1)).add
      ((coord 1).hasFDerivAt.smul_const (-coord 0))
  have hH : ‖H‖ ≤ 2 := by
    refine (norm_add_le _ _).trans ?_
    rw [ContinuousLinearMap.norm_smulRight_apply, ContinuousLinearMap.norm_smulRight_apply,
      norm_neg]
    have hm := mul_le_mul (norm_coord 0) (norm_coord 1) (norm_nonneg _) zero_le_one
    rw [mul_comm ‖coord 1‖]
    linarith
  have hf : 0 < f q := exp_pos _
  have hh : fderiv ℝ (fderiv ℝ f) q =
      f q • H + (f q • exponentSlope y q).smulRight (exponentSlope y q) := by
    rw [he]
    exact ((hd q).smul hg).fderiv
  rw [hh, (hd q).fderiv]
  refine (add_le_add le_rfl (norm_add_le _ _)).trans ?_
  rw [ContinuousLinearMap.norm_smulRight_apply, norm_smul, norm_smul,
    Real.norm_eq_abs, abs_of_pos hf]
  unfold d
  linarith only [mul_le_mul_of_nonneg_left hH hf.le]

private theorem slope_bound {v : ℝ} {q : E} (h₀ : |q 0| ≤ 1)
    (h₁ : 0 ≤ q 1) (hu : q 1 ≤ 2 * v) (y : ℝ) :
    ‖exponentSlope y q‖ ≤ |y| + 1 + 2 * v := by
  refine (norm_add_le _ _).trans ?_
  rw [norm_smul, norm_smul, Real.norm_eq_abs, Real.norm_eq_abs, abs_of_nonneg h₁, norm_neg]
  exact add_le_add ((mul_le_of_le_one_right (abs_nonneg _) (norm_coord 1)).trans
    ((abs_sub _ _).trans (add_le_add le_rfl h₀)))
    ((mul_le_of_le_one_right h₁ (norm_coord 0)).trans hu)

private theorem absorb_square {v y d : ℝ} (hv : 0 < v) (hd : 0 ≤ d)
    (hb : d ≤ |y| + 1 + 2 * v) :
    let K := 4 / v + 1 + 2 * v
    d + d ^ 2 + 2 ≤ (K + K ^ 2 + 2) * exp (v / 2 * |y|) := by
  intro K
  let a := exp (v / 4 * |y|)
  have ha : 1 ≤ a := one_le_exp (by positivity)
  have hK : 0 ≤ K := by unfold K; positivity
  have hy : |y| ≤ 4 / v * a := by
    rw [div_mul_eq_mul_div, le_div_iff₀ hv]
    unfold a
    linarith only [add_one_le_exp (v / 4 * |y|)]
  have he : d ≤ K * a := by
    unfold K
    linarith only [hb, hy, ha, mul_le_mul_of_nonneg_left ha hv.le]
  have ha' : a ≤ a ^ 2 := by nlinarith
  rw [show v / 2 * |y| = v / 4 * |y| + v / 4 * |y| by ring, exp_add, ← sq]
  change d + d ^ 2 + 2 ≤ (K + K ^ 2 + 2) * a ^ 2
  linarith only [pow_le_pow_left₀ hd he 2, he.trans (mul_le_mul_of_nonneg_left ha' hK),
    ha.trans ha']

private theorem absorb_exp {v : ℝ} {q : E} (hv : 0 < v)
    (h₀ : |q 0| ≤ 1) (h₁ : v / 2 ≤ q 1) (hu : q 1 ≤ 2 * v)
    (y : ℝ) :
    exp ((y - q 0) * q 1) * exp (v / 2 * |y|) ≤ exp (2 * v) * (1 + exp (y * (3 * v))) := by
  have hq := mul_le_mul_of_nonneg_right (abs_le.mp h₀).1 ((half_pos hv).le.trans h₁)
  rw [← exp_add]
  rcases le_total 0 y with hy | hy
  · refine le_trans ?_ (mul_le_mul_of_nonneg_left
      (le_add_of_nonneg_left zero_le_one) (exp_pos _).le)
    rw [← exp_add, exp_le_exp, abs_of_nonneg hy]
    linarith only [hu, hq, mul_le_mul_of_nonneg_left hu hy, mul_nonneg hy hv.le]
  · refine le_trans ?_ (le_mul_of_one_le_right (exp_pos _).le
      (le_add_of_nonneg_right (exp_pos _).le))
    rw [exp_le_exp, abs_of_nonpos hy]
    linarith only [hu, hq, mul_le_mul_of_nonpos_left h₁ hy]

theorem power_kernel_bound {v : ℝ} (hv : 0 < v) :
    ∃ C > 0, ∀ᶠ q in 𝓝 (jointPoint v).truth, ∀ x : ℝ, 0 ≤ x →
      ‖fderiv ℝ (fun p : E ↦ powPhi (p 1) (x / exp (p 0))) q‖ +
      ‖fderiv ℝ (fderiv ℝ (fun p : E ↦ powPhi (p 1) (x / exp (p 0)))) q‖ ≤
        C * (1 + x ^ (3 * v)) := by
  let K := 4 / v + 1 + 2 * v
  have hK : 0 < K := by unfold K; positivity
  refine ⟨(K + K ^ 2 + 2) * exp (2 * v), by positivity, ?_⟩
  have h₀ : ∀ᶠ q in 𝓝 (jointPoint v).truth, |q 0| < 1 :=
    (coord 0).continuous.abs.continuousAt.eventually (gt_mem_nhds
      (show |(coord 0) (jointPoint v).truth| < 1 by change |(0 : ℝ)| < 1; norm_num))
  have h₁ : ∀ᶠ q in 𝓝 (jointPoint v).truth, v / 2 < q 1 :=
    (coord 1).continuous.continuousAt.eventually (lt_mem_nhds (half_lt_self hv))
  have hu : ∀ᶠ q in 𝓝 (jointPoint v).truth, q 1 < 2 * v :=
    (coord 1).continuous.continuousAt.eventually (gt_mem_nhds (show v < 2 * v by linarith))
  filter_upwards [h₀, h₁, hu] with q hq hl hr x hx
  have hp := (half_pos hv).trans hl
  rcases hx.eq_or_lt with rfl | hx
  · have he : (fun p : E ↦ powPhi (p 1) (0 / exp (p 0))) =ᶠ[𝓝 q] fun _ ↦ (0 : ℝ) := by
      have hh : ∀ᶠ p in 𝓝 q, 0 < p 1 :=
        (coord 1).continuous.continuousAt.eventually (lt_mem_nhds hp)
      filter_upwards [hh] with p hp'
      rw [powPhi, zero_div, zero_rpow hp'.ne']
    rw [he.fderiv_eq, he.fderiv.fderiv_eq]
    rw [show fderiv ℝ (fun _ : E ↦ (0 : ℝ)) = fun _ ↦ 0 from
      funext fun _ ↦ (hasFDerivAt_const (0 : ℝ) _).fderiv,
      (hasFDerivAt_const (0 : E →L[ℝ] ℝ) q).fderiv, norm_zero, norm_zero, add_zero]
    positivity
  have he : (fun p : E ↦ powPhi (p 1) (x / exp (p 0))) =
      (fun p : E ↦ exp ((log x - p 0) * p 1)) := by
    funext p
    rw [powPhi, rpow_def_of_pos (div_pos hx (exp_pos _)), log_div hx.ne' (exp_pos _).ne', log_exp]
  rw [he, rpow_def_of_pos hx]
  refine (exp_bound (log x) q).trans ?_
  have ha := absorb_square hv (norm_nonneg _) (slope_bound hq.le hp.le hr.le (log x))
  refine (mul_le_mul_of_nonneg_left ha (exp_pos _).le).trans ?_
  rw [← mul_assoc, mul_comm (exp _), mul_assoc, mul_assoc]
  exact mul_le_mul_of_nonneg_left (absorb_exp hv hq.le hl.le hr.le _) (by positivity)

end Asymptotics.ThinEdge
