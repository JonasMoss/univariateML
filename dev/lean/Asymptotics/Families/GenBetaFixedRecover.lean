module

public import Asymptotics.Families.GenBetaFixedSlope
import all Asymptotics.Families.GenBetaJointIdentify

set_option linter.style.header false

/-!
# Generalized beta recovery at a fixed endpoint

As a function of the exponential of power times distance, the log
density derivative is a fractional linear function. A cross ratio of
four consecutive derivative values therefore determines the power.
Two derivatives then recover the two beta shapes by linear inversion.

## Deviations

The true moving-edge shape differs from one. Trial parameters can range
over the full positive orthant, including the singular shape one. The
four points have unit spacing in the log distance from the fixed scale.
-/

public section

open Filter Topology Real
namespace Asymptotics.GenBetaFixed
open GenBetaPowerLocal

noncomputable section

private theorem frac_diff (A B : ℝ) {u v : ℝ} (hu : 1 < u) (hv : 1 < v) :
    (A + B / (u - 1)) - (A + B / (v - 1)) = B * (v - u) / ((u - 1) * (v - 1)) := by
  have := (sub_pos.mpr hu).ne'
  have := (sub_pos.mpr hv).ne'
  field_simp
  ring

private theorem cross (A B : ℝ) {s z : ℝ} (hs : 1 < s) (hz : 1 < z) :
    let d := fun t ↦ A + B / (t - 1)
    (d z - d (z * s * s)) * (d (z * s) - d (z * s * s * s)) =
      (s + s⁻¹ + 2) * ((d z - d (z * s)) * (d (z * s * s) - d (z * s * s * s))) := by
  intro d
  have h1 := one_lt_mul_of_lt_of_le hz hs.le
  have h2 := one_lt_mul_of_lt_of_le h1 hs.le
  have h3 := one_lt_mul_of_lt_of_le h2 hs.le
  unfold d
  rw [frac_diff A B hz h2, frac_diff A B h1 h3, frac_diff A B hz h1, frac_diff A B h2 h3]
  have hs0 := (zero_lt_one.trans hs).ne'
  have h0' := (sub_pos.mpr hz).ne'
  have h1' := (sub_pos.mpr h1).ne'
  have h2' := (sub_pos.mpr h2).ne'
  have h3' := (sub_pos.mpr h3).ne'
  field_simp
  ring

variable {x : ℝ} {p : V} {v : ℕ → V}

private theorem slope_cross (hp : p ∈ positiveDomain) (hx : 0 < x) :
    (slopeValue p x - slopeValue p (x + 1 + 1)) *
      (slopeValue p (x + 1) - slopeValue p (x + 1 + 1 + 1)) =
    (exp (p 0) + (exp (p 0))⁻¹ + 2) *
      ((slopeValue p x - slopeValue p (x + 1)) *
      (slopeValue p (x + 1 + 1) - slopeValue p (x + 1 + 1 + 1))) := by
  simp only [slopeValue, mul_add, mul_one, exp_add]
  exact cross _ _ (one_lt_exp_iff.mpr hp.1) (one_lt_exp_iff.mpr (mul_pos hp.1 hx))

private def basis (a y : ℝ) := (exp (a * y) - 1)⁻¹

private theorem basis_ne {a : ℝ} (ha : 0 < a) (hx : 0 < x) :
    basis a x - basis a (x + 1) ≠ 0 :=
  (sub_pos.mpr (inv_strictAnti₀ (sub_pos.mpr (one_lt_exp_iff.mpr (mul_pos ha hx)))
    (sub_lt_sub_right (exp_lt_exp.mpr (mul_lt_mul_of_pos_left (lt_add_one _) ha)) 1))).ne'

private theorem slope_diff (p : V) (x : ℝ) :
    slopeValue p x - slopeValue p (x + 1) =
      ((p 2 - 1) * p 0) * (basis (p 0) x - basis (p 0) (x + 1)) := by
  simp only [slopeValue, basis, div_eq_mul_inv]
  ring

private theorem slope_ne (hp : p ∈ domain) (hx : 0 < x) :
    slopeValue p x - slopeValue p (x + 1) ≠ 0 := by
  rw [slope_diff]
  exact mul_ne_zero (mul_ne_zero (sub_ne_zero.mpr hp.2) hp.1.1.ne') (basis_ne hp.1.1 hx)

private theorem basis_tendsto {a : ℝ} {A : ℕ → ℝ} (ha : 0 < a) (hx : 0 < x)
    (hA : Tendsto A atTop (𝓝 a)) :
    Tendsto (fun n ↦ basis (A n) x) atTop (𝓝 (basis a x)) :=
  (((Real.continuous_exp.tendsto _).comp (hA.mul_const x)).sub_const 1).inv₀
    (sub_pos.mpr (one_lt_exp_iff.mpr (mul_pos ha hx))).ne'

private theorem shape2_eq (hp : p ∈ positiveDomain) (hx : 0 < x) :
    (slopeValue p x - slopeValue p (x + 1)) /
      (basis (p 0) x - basis (p 0) (x + 1)) / p 0 + 1 = p 2 := by
  rw [slope_diff, mul_div_cancel_right₀ _ (basis_ne hp.1 hx),
    mul_div_cancel_right₀ _ hp.1.ne', sub_add_cancel]

private theorem shape1_eq (hp : p ∈ positiveDomain) (x : ℝ) :
    ((p 2 - 1) * p 0 * basis (p 0) x - slopeValue p x) / p 0 = p 1 := by
  rw [div_eq_iff hp.1.ne']
  simp only [slopeValue, basis, div_eq_mul_inv]
  ring

/-- A regular fixed-scale truth can be recovered continuously from four
successive slopes. No restrictions on the sequence other than positivity
are needed. -/
theorem recover (hx : 0 < x) (hp : p ∈ GenBetaPowerLocal.domain)
    (hv : ∀ n, v n ∈ positiveDomain)
    (h : ∀ i : ℕ, i ≤ 3 → Tendsto (fun n ↦ slopeValue (v n) (x + i)) atTop
      (𝓝 (slopeValue p (x + i)))) :
    Tendsto v atTop (𝓝 p) := by
  have h0 := h 0 (by decide)
  have h1 := h (0 : ℕ).succ (by decide)
  have h2 := h (0 : ℕ).succ.succ (by decide)
  have h3 := h (0 : ℕ).succ.succ.succ (by decide)
  simp only [Nat.cast_succ, Nat.cast_zero, ← add_assoc, add_zero] at h0 h1 h2 h3
  have ha : Tendsto (fun n ↦ v n 0) atTop (𝓝 (p 0)) := by
    have hn := (h0.sub h2).mul (h1.sub h3)
    have hd := (h0.sub h1).mul (h2.sub h3)
    have hne := mul_ne_zero (slope_ne hp hx) (slope_ne hp (show 0 < x + 1 + 1 by positivity))
    have ht := (hn.div hd hne).sub_const 2
    rw [slope_cross hp.1 hx, mul_div_cancel_right₀ _ hne, add_sub_cancel_right] at ht
    have hs : Tendsto (fun n ↦ exp (v n 0)) atTop (𝓝 (exp (p 0))) := by
      apply GenBetaJointIdentify.recover_upper (one_lt_exp_iff.mpr hp.1.1)
        (Eventually.of_forall fun n ↦ one_lt_exp_iff.mpr (hv n).1)
      apply ht.congr'
      filter_upwards [hd.eventually_ne hne] with n hn'
      simp only [Pi.div_apply] at hn' ⊢
      rw [slope_cross (hv n) hx, mul_div_cancel_right₀ _ hn', add_sub_cancel_right]
    simpa only [log_exp] using hs.log (exp_pos _).ne'
  have hL := basis_tendsto hp.1.1 hx ha
  have hR := basis_tendsto hp.1.1 (show 0 < x + 1 by positivity) ha
  have hq : Tendsto (fun n ↦ v n 2) atTop (𝓝 (p 2)) := by
    have ht := (((h0.sub h1).div (hL.sub hR) (basis_ne hp.1.1 hx)).div ha hp.1.1.ne').add_const 1
    rw [shape2_eq hp.1 hx] at ht
    exact ht.congr' (Eventually.of_forall fun n ↦ shape2_eq (hv n) hx)
  have hb : Tendsto (fun n ↦ v n 1) atTop (𝓝 (p 1)) := by
    have ht := ((((hq.sub_const 1).mul ha).mul hL).sub h0).div ha hp.1.1.ne'
    rw [shape1_eq hp.1 x] at ht
    exact ht.congr' (Eventually.of_forall fun n ↦ shape1_eq (hv n) x)
  have hπ : Tendsto (fun n ↦ (v n).ofLp) atTop (𝓝 p.ofLp) := by
    apply tendsto_pi_nhds.mpr
    intro i
    fin_cases i
    · exact ha
    · exact hb
    · exact hq
  exact ((PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).tendsto _).comp hπ

end
end Asymptotics.GenBetaFixed
end
