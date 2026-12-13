module

public import UnivariateML.Family.Gamma
import all UnivariateML.Family.ShapeFacesFellerPareto
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fourth-order remainders at the normal end

The two small arguments have sizes a b and a² b respectively.
Both bounds survive division by a⁴ b² even if b tends to zero.
-/

@[expose] public section

namespace UnivariateML.ShapeFacesFellerPareto
open Filter Topology Real Set
noncomputable section

private def fourthTerm (z : ℝ) : ℝ := z⁻¹ ^ 4 / 120

private theorem fourthTerm_deriv {z : ℝ} (hz : 0 < z) :
    HasDerivAt fourthTerm (-(1 / (30 * z ^ 5))) z := by
  have h := (((hasDerivAt_id z).inv hz.ne').pow 4).div_const 120
  convert h using 1
  · rfl
  · simp only [Pi.inv_apply, id_eq, one_div, Nat.reduceSub]
    field_simp
    ring

private theorem fourthStep_anti :
    AntitoneOn (fun z ↦ fourthTerm z - fourthTerm (z + 1) -
      (correctionStep z - remainderStep z)) (Ioi 0) := by
  have hd (z : ℝ) (hz : 0 < z) :
      HasDerivAt (fun z ↦ fourthTerm z - fourthTerm (z + 1) -
        (correctionStep z - remainderStep z))
        (-((5 * z ^ 2 + 5 * z + 1) / (30 * z ^ 5 * (z + 1) ^ 5))) z := by
    have hz' : 0 < z + 1 := by positivity
    have h := (fourthTerm_deriv hz').comp z ((hasDerivAt_id z).add_const 1)
    convert ((fourthTerm_deriv hz).sub h).sub (correctionStep_sub_deriv hz) using 1
    · rfl
    · simp only [mul_one]
      field_simp
      ring
  apply StrictAntiOn.antitoneOn
  apply strictAntiOn_of_deriv_neg (convex_Ioi _)
    (fun z hz ↦ (hd z hz).continuousAt.continuousWithinAt)
  rw [interior_Ioi]
  intro z hz
  rw [(hd z hz).deriv]
  have hz' : 0 < z := hz
  exact neg_lt_zero.mpr (by positivity)

/-- Explicit fourth-order bound for the positive real digamma gap.
The same constant works when a shape fraction tends to zero. -/
theorem digamma_fourth_bound {z : ℝ} (hz : 0 < z) :
    |Gamma.scoreGap z - z⁻¹ / 2 - z⁻¹ ^ 2 / 12| ≤ z⁻¹ ^ 4 / 120 := by
  have h4 : Tendsto fourthTerm atTop (𝓝 0) := by
    unfold fourthTerm
    simpa using
      ((tendsto_inv_atTop_zero : Tendsto (fun z : ℝ ↦ z⁻¹) atTop (𝓝 0)).pow 4).div_const 120
  have hdiff : Tendsto (fun t ↦ correction t - remainder t) atTop (𝓝 0) := by
    simpa only [sub_zero] using correction_tendsto.sub remainder_tendsto
  have hlim : Tendsto (fun t ↦ fourthTerm t - (correction t - remainder t)) atTop (𝓝 0) := by
    simpa only [sub_zero] using h4.sub hdiff
  have hanti := antitone_of_step_and_limit fourthStep_anti
    (f := fun t ↦ fourthTerm t - (correction t - remainder t))
    (fun t ht ↦ by linarith only [correction_remainder_step t ht]) hlim
  have h₁ : 0 ≤ correction z - remainder z :=
    le_of_tendsto hdiff ((eventually_ge_atTop z).mono fun _ ht ↦
      correction_remainder_anti hz (hz.trans_le ht) ht)
  have h₂ : 0 ≤ fourthTerm z - (correction z - remainder z) :=
    le_of_tendsto hlim ((eventually_ge_atTop z).mono fun _ ht ↦
      hanti hz (hz.trans_le ht) ht)
  change |remainder z - correction z| ≤ fourthTerm z
  rw [abs_sub_comm,abs_of_nonneg h₁]
  exact sub_nonneg.mp h₂


end
end UnivariateML.ShapeFacesFellerPareto

namespace UnivariateML.FellerParetoExpansion

open Filter Topology Real ShapeFacesFellerPareto
noncomputable section

def logError (a b x : ℝ) : ℝ :=
  let u := a*b*x
  (-log (1+u) + u - u^2/2 + u^3/3 - u^4/4) / (a^4*b^2)

def gapError (a b x : ℝ) : ℝ :=
  let u := b*(a^2*x)
  (Gamma.scoreGap (1/u) - u/2 - u^2/12) / (a^4*b^2)

private theorem log_bound {a b x : ℝ} (ha : 0 < a) (hb : b ≠ 0)
    (h : |a * b * x| < 1 / 2) :
    |logError a b x| ≤ 2 * a * |b|^3 * |x|^5 := by
  let u := a*b*x
  have hu : |u| < 1/2 := h
  have ht := Real.abs_log_sub_add_sum_range_le (x := -u)
    (by rw [abs_neg]; linarith) 4
  simp only [Finset.sum_range_succ, Finset.sum_range_zero, abs_neg, sub_neg_eq_add] at ht
  have h₁ : |-log (1+u) + u - u^2/2 + u^3/3 - u^4/4| ≤ |u|^5 / (1-|u|) := by
    rw [← abs_neg]
    convert ht using 2
    norm_num
    ring
  have h₂ : |u|^5 / (1-|u|) ≤ 2 * |u|^5 := by
    rw [div_le_iff₀ (by linarith : 0 < 1-|u|)]
    nlinarith only [mul_le_mul_of_nonneg_left hu.le (pow_nonneg (abs_nonneg u) 5)]
  unfold logError
  dsimp only
  rw [abs_div, div_le_iff₀ (by positivity : 0 < |a^4*b^2|)]
  refine (h₁.trans h₂).trans_eq ?_
  simp only [u, abs_mul, abs_pow, abs_of_pos ha]
  ring

private theorem gap_bound {a b x : ℝ} (ha : 0 < a) (hb : 0 < b) (hx : 0 < x) :
    |gapError a b x| ≤ a^4 * b^2 * x^4 / 120 := by
  let u := b*(a^2*x)
  have hu : 0 < u := by unfold u; positivity
  have h := digamma_fourth_bound (one_div_pos.mpr hu)
  rw [one_div,inv_inv] at h
  unfold gapError
  dsimp only
  rw [abs_div,abs_of_pos (by positivity : 0 < a^4*b^2),div_le_iff₀ (by positivity),
    one_div]
  refine h.trans_eq ?_
  unfold u
  ring

variable {a b x : ℕ → ℝ} {B X : ℝ}

/-- The fourth-order truncated negative logarithm suffices on either side. -/
theorem logError_tendsto (ha : Tendsto a atTop (𝓝 0))
    (hb : Tendsto b atTop (𝓝 B)) (hx : Tendsto x atTop (𝓝 X))
    (hap : ∀ᶠ k in atTop, 0 < a k) (hbp : ∀ᶠ k in atTop, b k ≠ 0) :
    Tendsto (fun k ↦ logError (a k) (b k) (x k)) atTop (𝓝 0) := by
  have ht := ((ha.const_mul 2).mul (hb.abs.pow 3)).mul (hx.abs.pow 5)
  have hs := ((ha.mul hb).mul hx).abs
  simp only [zero_mul,mul_zero,abs_zero] at ht hs
  apply squeeze_zero_norm' _ ht
  filter_upwards [hap,hbp,hs.eventually (gt_mem_nhds (by norm_num : (0:ℝ) < 1/2))]
    with k h₁ h₂ h₃
  rw [Real.norm_eq_abs]
  exact log_bound h₁ h₂ h₃

/-- Uniform remainder for the digamma term at either shape and at total shape. -/
theorem gapError_tendsto (ha : Tendsto a atTop (𝓝 0))
    (hb : Tendsto b atTop (𝓝 B)) (hx : Tendsto x atTop (𝓝 X))
    (hap : ∀ᶠ k in atTop, 0 < a k) (hbp : ∀ᶠ k in atTop, 0 < b k)
    (hxp : ∀ᶠ k in atTop, 0 < x k) :
    Tendsto (fun k ↦ gapError (a k) (b k) (x k)) atTop (𝓝 0) := by
  have ht := (((ha.pow 4).mul (hb.pow 2)).mul (hx.pow 4)).div_const 120
  simp only [zero_pow (by decide : 4 ≠ 0),zero_mul,zero_div] at ht
  apply squeeze_zero_norm' _ ht
  filter_upwards [hap,hbp,hxp] with k h₁ h₂ h₃
  rw [Real.norm_eq_abs]
  exact gap_bound h₁ h₂ h₃

end
end UnivariateML.FellerParetoExpansion
