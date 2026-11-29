module

public import UnivariateML.Generic.Endpoint3GammaRatio
public import Mathlib.Algebra.BigOperators.Group.Finset.Basic

open scoped BigOperators

/-! Rational enclosures for the squared half-step gamma ratio.
These bounds propagate backwards by the gamma recurrence. -/

@[expose] public section

namespace UnivariateML.CT1GammaHalf

open Real Filter
open scoped Topology

noncomputable section

/-- Squared half-step gamma ratio. -/
def ratio (x : ℝ) : ℝ := (Gamma (x + 1/2) / Gamma x)^2

private theorem ratio_pos {x : ℝ} (hx : 0 < x) : 0 < ratio x := by
  unfold ratio
  exact sq_pos_of_pos (div_pos (Gamma_pos_of_pos (by positivity)) (Gamma_pos_of_pos hx))

/-- The exact recurrence used to transport rational interval endpoints. -/
theorem ratio_step {x : ℝ} (hx : 0 < x) :
    ratio (x+1) = ((x+1/2)/x)^2 * ratio x := by
  unfold ratio
  rw [show x+1+1/2 = x+1/2+1 by ring, Gamma_add_one (by positivity : x+1/2 ≠ 0),
    Gamma_add_one hx.ne']
  rw [mul_div_mul_comm, mul_pow]

private theorem ratio_limit : Tendsto (fun x ↦ ratio x / x) atTop (𝓝 1) := by
  have h := (Endpoint3GammaRatio.log_gamma_ratio (1/2) (by norm_num)).const_mul 2
  have he := continuous_exp.continuousAt.tendsto.comp h
  simp only [mul_zero, exp_zero] at he
  apply he.congr'
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with x hx
  change exp (2 * (log (Gamma (x + 1/2)) - log (Gamma x) - 1/2 * log x)) = _
  rw [show 2 * (log (Gamma (x + 1/2)) - log (Gamma x) - 1/2 * log x) =
      log (ratio x / x) by
    unfold ratio
    rw [log_div (sq_pos_of_pos (div_pos (Gamma_pos_of_pos (by positivity))
      (Gamma_pos_of_pos hx))).ne' hx.ne', log_pow,
      log_div (Gamma_pos_of_pos (show 0 < x+1/2 by positivity)).ne'
        (Gamma_pos_of_pos hx).ne']
    push_cast
    ring]
  exact exp_log (div_pos (ratio_pos hx) hx)

private def lower (x : ℝ) : ℝ := x-1/4+1/(32*x)
private def upper (x : ℝ) : ℝ := lower x+1/(128*x^2)

private theorem lower_pos {x : ℝ} (hx : 1 ≤ x) : 0 < lower x := by
  unfold lower
  have : 0 < 1/(32*x) := by positivity
  linarith

private theorem upper_pos {x : ℝ} (hx : 1 ≤ x) : 0 < upper x := by
  have hx' : 0 < x := by linarith
  exact add_pos (lower_pos hx) (by positivity)

private theorem lower_step {x : ℝ} (hx : 1 ≤ x) :
    ((x+1/2)/x)^2 * lower x ≤ lower (x+1) := by
  have h : 0 < x := by linarith
  have h' : 0 < x+1 := by positivity
  have e : lower (x+1) - ((x+1/2)/x)^2 * lower x =
      (3*x-1)/(128*x^3*(x+1)) := by
    unfold lower
    field_simp [h.ne',h'.ne']
    <;> ring
  apply sub_nonneg.mp
  rw [e]
  exact div_nonneg (by linarith) (by positivity)

private theorem upper_step {x : ℝ} (hx : 1 ≤ x) :
    upper (x+1) ≤ ((x+1/2)/x)^2 * upper x := by
  have h : 0 < x := by linarith
  have h' : 0 < x+1 := by positivity
  have e : ((x+1/2)/x)^2 * upper x - upper (x+1) =
      (5*x^2+10*x+1)/(512*x^4*(x+1)^2) := by
    unfold upper lower
    field_simp [h.ne',h'.ne']
    <;> ring
  apply sub_nonneg.mp
  rw [e]
  positivity

private theorem lower_limit : Tendsto (fun x ↦ lower x / x) atTop (𝓝 1) := by
  have h := (tendsto_const_nhds (x := (1 : ℝ))).sub
    (tendsto_inv_atTop_zero.const_mul (1/4 : ℝ)) |>.add
    ((tendsto_inv_atTop_zero.pow 2).const_mul (1/32 : ℝ))
  simp only [mul_zero, sub_zero, zero_pow (by decide : 2 ≠ 0), add_zero] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with x hx
  unfold lower
  field_simp [hx.ne']
  <;> ring

private theorem upper_limit : Tendsto (fun x ↦ upper x / x) atTop (𝓝 1) := by
  have h := lower_limit.add ((tendsto_inv_atTop_zero.pow 3).const_mul (1/128 : ℝ))
  simp only [zero_pow (by decide : 3 ≠ 0), mul_zero, add_zero] at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with x hx
  unfold upper
  field_simp [hx.ne']
  <;> ring

/-- A two-sided envelope adequate for rational replay after shifting the
argument to the right. The bracket width is exactly `1/(128*x^2)`. -/
theorem ratio_bounds {x : ℝ} (hx : 1 ≤ x) :
    x-1/4+1/(32*x) ≤ ratio x ∧
      ratio x ≤ x-1/4+1/(32*x)+1/(128*x^2) := by
  change lower x ≤ ratio x ∧ ratio x ≤ upper x
  have hnat : Tendsto (fun n : ℕ ↦ x + (n : ℝ)) atTop atTop :=
    tendsto_atTop_add_const_left _ x tendsto_natCast_atTop_atTop
  have hlim (B : ℝ → ℝ) (hB : Tendsto (fun y ↦ B y / y) atTop (𝓝 1)) :
      Tendsto (fun n : ℕ ↦ B (x+n)/ratio (x+n)) atTop (𝓝 1) := by
    have h := ((hB.comp hnat).div (ratio_limit.comp hnat) one_ne_zero)
    simp only [div_self one_ne_zero] at h
    apply h.congr
    intro n
    have hx' : 0 < x + (n : ℝ) := by linarith [Nat.cast_nonneg (α := ℝ) n]
    dsimp
    field_simp [hx'.ne', (ratio_pos hx').ne']
    <;> ring
  have hlo_step (y : ℝ) (hy : 1 ≤ y) : lower y/ratio y ≤ lower (y+1)/ratio (y+1) := by
    have hy' : 0 < y := by linarith
    rw [ratio_step hy']
    apply (le_div_iff₀ (mul_pos (sq_pos_of_pos (by positivity)) (ratio_pos hy'))).mpr
    convert lower_step hy using 1
    field_simp [(ratio_pos hy').ne']
    <;> ring
  have hhi_step (y : ℝ) (hy : 1 ≤ y) : upper (y+1)/ratio (y+1) ≤ upper y/ratio y := by
    have hy' : 0 < y := by linarith
    rw [ratio_step hy']
    apply (div_le_iff₀ (mul_pos (sq_pos_of_pos (by positivity)) (ratio_pos hy'))).mpr
    convert upper_step hy using 1
    field_simp [(ratio_pos hy').ne']
    <;> ring
  have hlo (n : ℕ) : lower x/ratio x ≤ lower (x+n)/ratio (x+n) := by
    induction n with
    | zero => simp
    | succ n ih =>
      rw [Nat.cast_succ, ← add_assoc]
      exact ih.trans (hlo_step _ (by linarith [Nat.cast_nonneg (α := ℝ) n]))
  have hhi (n : ℕ) : upper (x+n)/ratio (x+n) ≤ upper x/ratio x := by
    induction n with
    | zero => simp
    | succ n ih =>
      rw [Nat.cast_succ, ← add_assoc]
      exact (hhi_step _ (by linarith [Nat.cast_nonneg (α := ℝ) n])).trans ih
  have hp := ratio_pos (by linarith : 0 < x)
  exact ⟨(div_le_iff₀ hp).mp (ge_of_tendsto (hlim lower lower_limit) (.of_forall hlo))
      |>.trans_eq (one_mul _),
    (le_div_iff₀ hp).mp (le_of_tendsto (hlim upper upper_limit) (.of_forall hhi))
      |> (one_mul _).symm.trans_le⟩

/-- Transport the ratio envelope through any finite number of exact recurrences. -/
theorem shifted_bounds {x : ℝ} (hx : 1 ≤ x) (n : ℕ) :
    let z := x+n
    let c := ∏ j ∈ Finset.range n, ((x+j)/(x+j+1/2))^2
    c * (z-1/4+1/(32*z)) ≤ ratio x ∧
      ratio x ≤ c * (z-1/4+1/(32*z)+1/(128*z^2)) := by
  have he (m : ℕ) :
      ratio x = (∏ j ∈ Finset.range m, ((x+j)/(x+j+1/2))^2) * ratio (x+m) := by
    induction m with
    | zero => simp
    | succ m ih =>
      have hm : 0 < x + (m : ℝ) := by linarith [Nat.cast_nonneg (α := ℝ) m]
      rw [Finset.prod_range_succ, Nat.cast_succ, ← add_assoc, ratio_step hm, ih]
      have hcancel : ((x+(m : ℝ))/(x+m+1/2))^2 *
          ((x+m+1/2)/(x+m))^2 = 1 := by
        rw [← mul_pow]
        field_simp [hm.ne', (by positivity : x+(m : ℝ)+1/2 ≠ 0)]
        <;> ring
      rw [mul_assoc, ← mul_assoc _ _ (ratio (x+m)), hcancel, one_mul]
  dsimp
  have h := ratio_bounds (show 1 ≤ x+(n : ℝ) by linarith [Nat.cast_nonneg (α := ℝ) n])
  have hc : 0 ≤ ∏ j ∈ Finset.range n, ((x+j)/(x+j+1/2))^2 :=
    Finset.prod_nonneg fun _ _ ↦ sq_nonneg _
  exact ⟨(mul_le_mul_of_nonneg_left h.1 hc).trans_eq (he n).symm,
    (he n).trans_le (mul_le_mul_of_nonneg_left h.2 hc)⟩

end
end UnivariateML.CT1GammaHalf

end
