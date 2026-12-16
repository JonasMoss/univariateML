module

public import Asymptotics.Families.GenBetaMovingConsistency

set_option linter.style.header false

/-!
# Recovering a moving beta endpoint from five log density values

With the moving-edge shape held, second differences remove the affine
part of the log kernel. Three consecutive differences determine the power
and the location. A first difference then determines the opposite shape.
All the inversions are continuous at every admissible set of observations.

## Deviations

The moving-edge shape is fixed above one. The five points must be
strictly inside the support eventually, with unit spacing in the
negative log observation coordinate.
-/

public section

open Filter Topology Real
namespace Asymptotics.GenBetaJointIdentify
open GenBetaPowerLocal GenBetaMoving

noncomputable section

/-- Invert the sum of a number and its reciprocal on the upper branch. -/
private def upper (w : ℝ) := (w + √(w ^ 2 - 4)) / 2

private theorem upper_eq {s : ℝ} (hs : 1 < s) : upper (s + s⁻¹) = s := by
  have hs0 : 0 < s := zero_lt_one.trans hs
  have h : (s + s⁻¹) ^ 2 - 4 = (s - s⁻¹) ^ 2 := by
    field_simp
    ring
  rw [upper, h, Real.sqrt_sq (sub_nonneg.mpr ((inv_lt_one_of_one_lt₀ hs).trans hs).le)]
  ring

private theorem recover_upper {s : ℝ} {S : ℕ → ℝ}
    (hs : 1 < s) (hS : ∀ᶠ n in atTop, 1 < S n)
    (h : Tendsto (fun n ↦ S n + (S n)⁻¹) atTop (𝓝 (s + s⁻¹))) :
    Tendsto S atTop (𝓝 s) := by
  have hc : Continuous upper := by unfold upper; fun_prop
  have ht := (hc.tendsto _).comp h
  rw [upper_eq hs] at ht
  apply ht.congr'
  filter_upwards [hS] with n hn
  exact upper_eq hn

/-- For power a, gap d, write s = exp a and z = exp (a d). -/
private def ratio (s z : ℝ) := (z * s - 1) ^ 2 / (z * (s - 1) ^ 2)

private theorem ratio_pos {s z : ℝ} (hs : 1 < s) (hz : 1 < z) : 0 < ratio s z := by
  have hz0 : 0 < z := zero_lt_one.trans hz
  have ht : 1 < z * s := one_lt_mul_of_lt_of_le hz hs.le
  exact div_pos (pow_pos (sub_pos.mpr ht) _) (mul_pos hz0 (pow_pos (sub_pos.mpr hs) _))

private theorem ratio_recur {s z : ℝ} (hs : 1 < s) (hz : 1 < z) :
    (ratio s z + ratio s (z * s * s) - 2) / ratio s (z * s) = s + s⁻¹ := by
  have hs0 : 0 < s := zero_lt_one.trans hs
  have hz0 : 0 < z := zero_lt_one.trans hz
  have hs1 : 0 < s - 1 := sub_pos.mpr hs
  rw [div_eq_iff (ratio_pos hs (one_lt_mul_of_lt_of_le hz hs.le)).ne']
  unfold ratio
  field_simp
  ring

private theorem ratio_start {s z : ℝ} (hs : 1 < s) (hz : 1 < z) :
    ratio s z * (s - 1) ^ 2 / s + 2 = z * s + (z * s)⁻¹ := by
  have hs0 : 0 < s := zero_lt_one.trans hs
  have hz0 : 0 < z := zero_lt_one.trans hz
  have hs1 : 0 < s - 1 := sub_pos.mpr hs
  unfold ratio
  field_simp
  ring

private theorem base_pos {a d : ℝ} (ha : 0 < a) (hd : 0 < d) :
    0 < 1 - exp (-(a * d)) := sub_pos.mpr (exp_lt_one_iff.mpr (by nlinarith))

private theorem diff_eq {p : V} (hp : p ∈ positiveDomain) (hq : 1 < p 2)
    {d : ℝ} (hd : 0 < d) :
    1 - exp ((logKernel p d + logKernel p (d + 1 + 1) - 2 * logKernel p (d + 1)) /
      (p 2 - 1)) = (ratio (exp (p 0)) (exp (p 0 * d)))⁻¹ := by
  have hd1 : 0 < d + 1 := by positivity
  have hd2 : 0 < d + 1 + 1 := by positivity
  have e : (logKernel p d + logKernel p (d + 1 + 1) - 2 * logKernel p (d + 1)) /
      (p 2 - 1) = log (1 - exp (-(p 0 * d))) + log (1 - exp (-(p 0 * (d + 1 + 1)))) -
        2 * log (1 - exp (-(p 0 * (d + 1)))) := by
    rw [div_eq_iff (sub_pos.mpr hq).ne']
    unfold logKernel
    ring
  rw [e, exp_sub, exp_add, two_mul, exp_add, exp_log (base_pos hp.1 hd),
    exp_log (base_pos hp.1 hd2), exp_log (base_pos hp.1 hd1)]
  have hs := one_lt_exp_iff.mpr hp.1
  have hz := one_lt_exp_iff.mpr (mul_pos hp.1 hd)
  have hs1 := sub_pos.mpr hs
  have hz1 := sub_pos.mpr (one_lt_mul_of_lt_of_le hz hs.le)
  simp only [exp_neg, mul_add, mul_one, exp_add, ratio, inv_div]
  rw [show 1 - (exp (p 0 * d) * exp (p 0))⁻¹ =
      (exp (p 0 * d) * exp (p 0) - 1) / (exp (p 0 * d) * exp (p 0)) by field_simp]
  field_simp
  ring

private theorem ratio_tendsto {d : ℝ} {p : V} {v : ℕ → V} {D : ℕ → ℝ}
    (hd : 0 < d) (hp : p ∈ positiveDomain) (hq : 1 < p 2)
    (hv : ∀ n, v n ∈ positiveDomain) (he : ∀ n, v n 2 = p 2)
    (hD : ∀ᶠ n in atTop, 0 < D n)
    (h0 : Tendsto (fun n ↦ logKernel (v n) (D n)) atTop (𝓝 (logKernel p d)))
    (h1 : Tendsto (fun n ↦ logKernel (v n) (D n + 1)) atTop (𝓝 (logKernel p (d + 1))))
    (h2 : Tendsto (fun n ↦ logKernel (v n) (D n + 1 + 1))
      atTop (𝓝 (logKernel p (d + 1 + 1)))) :
    Tendsto (fun n ↦ ratio (exp (v n 0)) (exp (v n 0 * D n))) atTop
      (𝓝 (ratio (exp (p 0)) (exp (p 0 * d)))) := by
  have h := tendsto_const_nhds (x := (1 : ℝ)) |>.sub
    (Real.continuous_exp.tendsto _ |>.comp
      (((h0.add h2).sub (h1.const_mul 2)).div_const (p 2 - 1)))
  rw [diff_eq hp hq hd] at h
  have hr := ratio_pos (one_lt_exp_iff.mpr hp.1) (one_lt_exp_iff.mpr (mul_pos hp.1 hd))
  have ht := h.inv₀ (inv_ne_zero hr.ne')
  rw [inv_inv] at ht
  apply ht.congr'
  filter_upwards [hD] with n hn
  simp only [Function.comp_apply]
  rw [← he n, diff_eq (hv n) (by rwa [he n]) hn, inv_inv]

private theorem ratio_invert {s z : ℝ} {S Z : ℕ → ℝ} (hs : 1 < s) (hz : 1 < z)
    (hS : ∀ n, 1 < S n) (hZ : ∀ᶠ n in atTop, 1 < Z n)
    (h0 : Tendsto (fun n ↦ ratio (S n) (Z n)) atTop (𝓝 (ratio s z)))
    (h1 : Tendsto (fun n ↦ ratio (S n) (Z n * S n)) atTop (𝓝 (ratio s (z * s))))
    (h2 : Tendsto (fun n ↦ ratio (S n) (Z n * S n * S n)) atTop (𝓝 (ratio s (z * s * s)))) :
    Tendsto S atTop (𝓝 s) ∧ Tendsto Z atTop (𝓝 z) := by
  have hs0 : 0 < s := zero_lt_one.trans hs
  have hzs := one_lt_mul_of_lt_of_le hz hs.le
  have ht : Tendsto S atTop (𝓝 s) := by
    apply recover_upper hs (Eventually.of_forall hS)
    have h := ((h0.add h2).sub_const 2).div h1 (ratio_pos hs hzs).ne'
    rw [ratio_recur hs hz] at h
    apply h.congr'
    filter_upwards [hZ] with n hn
    exact ratio_recur (hS n) hn
  refine ⟨ht, ?_⟩
  have ht' : Tendsto (fun n ↦ Z n * S n) atTop (𝓝 (z * s)) := by
    have hZS : ∀ᶠ n in atTop, 1 < Z n * S n := by
      filter_upwards [hZ] with n hn
      exact one_lt_mul_of_lt_of_le hn (hS n).le
    apply recover_upper hzs hZS
    have h := ((h0.mul ((ht.sub_const 1).pow 2)).div ht hs0.ne').add_const 2
    rw [ratio_start hs hz] at h
    apply h.congr'
    filter_upwards [hZ] with n hn
    exact ratio_start (hS n) hn
  have h := ht'.div ht hs0.ne'
  rw [mul_div_cancel_right₀ _ hs0.ne'] at h
  apply h.congr'
  exact Eventually.of_forall fun n ↦ mul_div_cancel_right₀ _ (zero_lt_one.trans (hS n)).ne'

private theorem shape_eq {p : V} (hp : p ∈ positiveDomain) (d : ℝ) :
    (logKernel p d - logKernel p (d + 1) +
      (p 2 - 1) * (log (1 - exp (-(p 0 * (d + 1)))) - log (1 - exp (-(p 0 * d))))) /
      p 0 = p 1 := by
  rw [div_eq_iff hp.1.ne']
  unfold logKernel
  ring

private theorem log_limit {a d : ℝ} {A D : ℕ → ℝ} (ha : 0 < a) (hd : 0 < d)
    (hA : Tendsto A atTop (𝓝 a)) (hD : Tendsto D atTop (𝓝 d)) :
    Tendsto (fun n ↦ log (1 - exp (-(A n * D n)))) atTop (𝓝 (log (1 - exp (-(a * d))))) :=
  (tendsto_const_nhds.sub ((Real.continuous_exp.tendsto _).comp (hA.mul hD).neg)).log
    (base_pos ha hd).ne'

/-- Five consecutive log densities identify the endpoint and both remaining
parameters continuously, with no compactness assumption on the sequence. -/
theorem recover {x : ℝ} {u : ℕ → ℝ} {p : V} {v : ℕ → V} (hx : 0 < x)
    (hp : p ∈ positiveDomain) (hq : 1 < p 2) (hv : ∀ n, v n ∈ positiveDomain)
    (he : ∀ n, v n 2 = p 2) (hu : ∀ᶠ n in atTop, u n < x)
    (h : ∀ i : ℕ, i ≤ 4 → Tendsto (fun n ↦ logKernel (v n) (x + i - u n)) atTop
      (𝓝 (logKernel p (x + i)))) :
    Tendsto u atTop (𝓝 0) ∧ Tendsto v atTop (𝓝 p) := by
  have h' (i : ℕ) (hi : i ≤ 4) :
      Tendsto (fun n ↦ logKernel (v n) (x - u n + i)) atTop (𝓝 (logKernel p (x + i))) := by
    simpa only [add_sub_right_comm] using h i hi
  have h0 := h' 0 (by decide)
  have h1 := h' (0 : ℕ).succ (by decide)
  have h2 := h' (0 : ℕ).succ.succ (by decide)
  have h3 := h' (0 : ℕ).succ.succ.succ (by decide)
  have h4 := h' (0 : ℕ).succ.succ.succ.succ (by decide)
  simp only [Nat.cast_succ, Nat.cast_zero, ← add_assoc, add_zero] at h0 h1 h2 h3 h4
  have hd : ∀ᶠ n in atTop, 0 < x - u n := hu.mono fun _ hn ↦ sub_pos.mpr hn
  have hd1 : ∀ᶠ n in atTop, 0 < x - u n + 1 := hd.mono fun _ hn ↦ by positivity
  have hd2 : ∀ᶠ n in atTop, 0 < x - u n + 1 + 1 := hd1.mono fun _ hn ↦ by positivity
  have hr0 := ratio_tendsto hx hp hq hv he hd h0 h1 h2
  have hr1 := ratio_tendsto (show 0 < x + 1 by positivity) hp hq hv he hd1 h1 h2 h3
  have hr2 := ratio_tendsto (show 0 < x + 1 + 1 by positivity) hp hq hv he hd2 h2 h3 h4
  simp only [mul_add, mul_one, exp_add] at hr1 hr2
  obtain ⟨hs, hz⟩ := ratio_invert (one_lt_exp_iff.mpr hp.1)
    (one_lt_exp_iff.mpr (mul_pos hp.1 hx)) (fun n ↦ one_lt_exp_iff.mpr (hv n).1)
    (hd.mono fun n hn ↦ one_lt_exp_iff.mpr (mul_pos (hv n).1 hn)) hr0 hr1 hr2
  have ha := hs.log (exp_pos _).ne'
  have hg := hz.log (exp_pos _).ne'
  simp only [log_exp] at ha hg
  have hd' : Tendsto (fun n ↦ x - u n) atTop (𝓝 x) := by
    have ht := hg.div ha hp.1.ne'
    rw [mul_div_cancel_left₀ _ hp.1.ne'] at ht
    exact ht.congr' (Eventually.of_forall fun n ↦ mul_div_cancel_left₀ _ (hv n).1.ne')
  have hu' := hd'.const_sub x
  rw [sub_self] at hu'
  have hb : Tendsto (fun n ↦ v n 1) atTop (𝓝 (p 1)) := by
    have hL := log_limit hp.1 hx ha hd'
    have hR := log_limit hp.1 (by positivity) ha (hd'.add_const 1)
    have ht := ((h0.sub h1).add ((hR.sub hL).const_mul (p 2 - 1))).div ha hp.1.ne'
    rw [shape_eq hp] at ht
    apply ht.congr'
    filter_upwards with n
    simp only [Pi.div_apply]
    rw [← shape_eq (hv n) (x - u n), he n]
  refine ⟨by simpa only [sub_sub_cancel] using hu', ?_⟩
  have hπ : Tendsto (fun n ↦ (v n).ofLp) atTop (𝓝 p.ofLp) := by
    apply tendsto_pi_nhds.mpr
    intro i
    fin_cases i
    · exact ha
    · exact hb
    · exact (tendsto_const_nhds (x := p 2)).congr' (Eventually.of_forall fun n ↦ (he n).symm)
  exact ((PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).tendsto _).comp hπ

end
end Asymptotics.GenBetaJointIdentify
end
