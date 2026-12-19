module

public import Asymptotics.Families.GB2NormalProfile
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-!
# Recovering the normal corner from the slopes of GB2 log densities

The negative log slope T on the observation scale satisfies a quadratic
differential equation. The mean value theorem on three separated intervals
gives three evaluations of this quadratic tending to one. Their arguments
stay bounded and separated, so divided differences recover all coefficients.
The mode follows from the unique zero of T.

## Deviations

This is a deterministic inverse continuity statement. Convergence of the
slopes is an input. No compactness of the fitted parameters is assumed.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.GB2Normal

private theorem cancel_large {f g : ℕ → ℝ}
    (h : Tendsto (fun n ↦ f n * g n) atTop (𝓝 0)) (hg : ∀ᶠ n in atTop, 1 ≤ g n) :
    Tendsto f atTop (𝓝 0) := by
  rw [tendsto_zero_iff_abs_tendsto_zero] at h ⊢
  refine squeeze_zero' (.of_forall fun _ ↦ abs_nonneg _) ?_ h
  filter_upwards [hg] with n hn
  simp only [Function.comp_apply, abs_mul]
  exact le_mul_of_one_le_right (abs_nonneg _) (hn.trans (le_abs_self _))

private theorem mul_bounded {f g : ℕ → ℝ} {C : ℝ}
    (h : Tendsto f atTop (𝓝 0)) (hg : ∀ᶠ n in atTop, |g n| ≤ C) :
    Tendsto (fun n ↦ f n * g n) atTop (𝓝 0) := by
  rw [tendsto_zero_iff_abs_tendsto_zero] at h ⊢
  have ht := h.mul_const C
  rw [zero_mul] at ht
  refine squeeze_zero' (.of_forall fun _ ↦ abs_nonneg _) ?_ ht
  filter_upwards [hg] with n hn
  simp only [Function.comp_apply, abs_mul]
  exact mul_le_mul_of_nonneg_left hn (abs_nonneg _)

private theorem sample_derivative {T : ℕ → ℝ → ℝ} {a b c : ℕ → ℝ}
    (hd : ∀ n y, HasDerivAt (T n) (a n + b n * T n y - c n * (T n y) ^ 2) y)
    (hm : ∀ n, StrictMono (T n)) (ht : ∀ y, Tendsto (fun n ↦ T n y) atTop (𝓝 y))
    {l r : ℝ} (hlr : l < r) :
    ∃ u : ℕ → ℝ, (∀ᶠ n in atTop, l - 1 < u n ∧ u n < r + 1) ∧
      Tendsto (fun n ↦ a n + b n * u n - c n * (u n)^2) atTop (𝓝 1) := by
  choose z hz he using fun n ↦ exists_hasDerivAt_eq_slope (T n)
    (fun y ↦ a n + b n * T n y - c n * (T n y)^2) hlr
    (fun y _ ↦ (hd n y).continuousAt.continuousWithinAt) (fun y _ ↦ hd n y)
  refine ⟨fun n ↦ T n (z n), ?_, ?_⟩
  · filter_upwards [(ht l).eventually_const_lt (by linarith : l-1 < l),
      (ht r).eventually_lt_const (by linarith : r < r+1)] with n hn hn'
    exact ⟨hn.trans (hm n (hz n).1), (hm n (hz n).2).trans hn'⟩
  · have ht' := ((ht r).sub (ht l)).div_const (r-l)
    rw [div_self (sub_pos.mpr hlr).ne'] at ht'
    exact ht'.congr (fun n ↦ (he n).symm)

private theorem divided_difference {u v a b c : ℕ → ℝ}
    (hu : Tendsto (fun n ↦ a n + b n * u n - c n * (u n) ^ 2) atTop (𝓝 1))
    (hv : Tendsto (fun n ↦ a n + b n * v n - c n * (v n) ^ 2) atTop (𝓝 1))
    (hd : ∀ᶠ n in atTop, 1 ≤ v n - u n) :
    Tendsto (fun n ↦ b n - c n * (v n + u n)) atTop (𝓝 0) := by
  refine cancel_large ?_ hd
  have H := hv.sub hu
  rw [sub_self] at H
  exact H.congr fun n ↦ by ring

private theorem coefficients {T : ℕ → ℝ → ℝ} {a b c : ℕ → ℝ}
    (hd : ∀ n y, HasDerivAt (T n) (a n + b n * T n y - c n * (T n y) ^ 2) y)
    (hm : ∀ n, StrictMono (T n)) (ht : ∀ y, Tendsto (fun n ↦ T n y) atTop (𝓝 y)) :
    Tendsto a atTop (𝓝 1) ∧ Tendsto b atTop (𝓝 0) ∧ Tendsto c atTop (𝓝 0) := by
  obtain ⟨u,hu,tu⟩ := sample_derivative hd hm ht (show (0:ℝ) < 1 by norm_num)
  obtain ⟨v,hv,tv⟩ := sample_derivative hd hm ht (show (4:ℝ) < 5 by norm_num)
  obtain ⟨w,hw,tw⟩ := sample_derivative hd hm ht (show (8:ℝ) < 9 by norm_num)
  have D := divided_difference tu tv (by
    filter_upwards [hu,hv] with n hn hn'
    linarith [hn.2,hn'.1])
  have E := divided_difference tu tw (by
    filter_upwards [hu,hw] with n hn hn'
    linarith [hn.2,hn'.1])
  have hc : Tendsto c atTop (𝓝 0) := by
    apply cancel_large (g := fun n ↦ w n - v n)
    · have H := D.sub E
      rw [sub_self] at H
      exact H.congr fun n ↦ by ring
    · filter_upwards [hv,hw] with n hn hn'
      linarith [hn.2,hn'.1]
  have hb : Tendsto b atTop (𝓝 0) := by
    have H := D.add (mul_bounded (g := fun n ↦ v n + u n) (C := 8) hc (by
      filter_upwards [hu,hv] with n hn hn'
      exact abs_le.mpr ⟨by linarith [hn.1,hn'.1],by linarith [hn.2,hn'.2]⟩))
    rw [add_zero] at H
    exact H.congr fun n ↦ by ring
  refine ⟨?_,hb,hc⟩
  have hub : ∀ᶠ n in atTop, |u n| ≤ 2 := by
    filter_upwards [hu] with n hn
    exact abs_le.mpr ⟨by linarith [hn.1],by linarith [hn.2]⟩
  have H := (tu.sub (mul_bounded hb hub)).add (mul_bounded (mul_bounded hc hub) hub)
  rw [sub_zero,add_zero] at H
  exact H.congr fun n ↦ by ring

/-- The physical negative log-density slopes determine the normal corner.
In particular nominally escaping sequences of GB2 or gamma parameters
cannot approximate these slopes unless their chart coordinates converge. -/
theorem recover {M S x h : ℕ → ℝ} {G : ℕ → ℝ → ℝ}
    (hS : ∀ n, 0 < S n) (_hh : ∀ n, 0 ≤ h n) (H : ∀ n, Profile (x n) (h n) (G n))
    (hlim : ∀ y : ℝ, Tendsto (fun n ↦ G n ((y - M n) / S n) / S n) atTop (𝓝 y)) :
    Tendsto M atTop (𝓝 0) ∧ Tendsto S atTop (𝓝 1) ∧
    Tendsto x atTop (𝓝 0) ∧ Tendsto h atTop (𝓝 0) := by
  let T := fun n y ↦ G n ((y - M n) / S n) / S n
  let a := fun n ↦ ((S n)^2)⁻¹
  let b := fun n ↦ -2 * x n / S n
  have hd (n : ℕ) (y : ℝ) :
      HasDerivAt (T n) (a n + b n * T n y - h n * (T n y)^2) y := by
    have he := (((H n).ode _).comp y
      (((hasDerivAt_id' y).sub_const (M n)).div_const (S n))).div_const (S n)
    convert he using 1
    · rfl
    unfold a b T curvature
    have hne := (hS n).ne'
    field_simp
    ring
  have hm (n : ℕ) : StrictMono (T n) := by
    have hG : StrictMono (G n) := strictMono_of_deriv_pos fun z ↦ by
      rw [((H n).ode z).deriv]
      exact (H n).positive z
    intro y z hyz
    exact div_lt_div_of_pos_right (hG (div_lt_div_of_pos_right
      (sub_lt_sub_right hyz _) (hS n))) (hS n)
  have hz (n : ℕ) : T n (M n) = 0 := by simp [T,(H n).zero]
  have tM : Tendsto M atTop (𝓝 0) := by
    refine tendsto_order.mpr ⟨fun l hl ↦ ?_,fun r hr ↦ ?_⟩
    · filter_upwards [(hlim l).eventually_lt_const hl] with n hn
      apply (hm n).lt_iff_lt.mp
      rw [hz]
      exact hn
    · filter_upwards [(hlim r).eventually_const_lt hr] with n hn
      apply (hm n).lt_iff_lt.mp
      rw [hz]
      exact hn
  obtain ⟨ta,tb,th⟩ := coefficients hd hm hlim
  have tS : Tendsto S atTop (𝓝 1) := by
    have t := (ta.inv₀ one_ne_zero).sqrt
    rw [inv_one,sqrt_one] at t
    exact t.congr fun n ↦ by simp [a, Real.sqrt_sq (hS n).le]
  refine ⟨tM,tS,?_,th⟩
  have t := (tb.mul tS).div_const (-2)
  rw [zero_mul,zero_div] at t
  exact t.congr fun n ↦ by
    unfold b
    have hne := (hS n).ne'
    field_simp

end Asymptotics.GB2Normal
end
