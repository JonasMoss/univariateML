module

public import Mathlib.Analysis.Convex.Slope

public import Mathlib.Topology.Order.Basic
public import Mathlib.Basic.Real.Basic
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity

set_option linter.style.header false

/-!
# Excluding vanishing positive smoothing widths

For a trial of width `t`, let `x` be its inward displacement relative to
the best hard fit, `H` the gain from the extended hard objective, `R`
the remainder, and `P` the total penalty. We use only the penalty from
one binding observation. The same comparison applies to several edges
by taking `x` to be the largest displacement relative to the hard optimum
and using an upper bound on the gain along the common displacement.

## Deviations

These finite inequalities use uniform bounds for the hard slope and first
penalty. For an exact antitone kernel we derive the penalty bounds directly.
The bounded-window result only requires divergence at negative infinity.
A linear lower bound there removes the need to bound the window at all.
The application supplies the profile bounds and identifies the binding edge.
-/

public section

open Filter

namespace Asymptotics.SmoothingGap

/-- An inward move smaller than `C * t` cannot pay the fixed cost `c`.
A larger move already costs more than any gain in the window. Moving
out by at least `t` loses more than the remainder can restore. -/
theorem uniform_gap {a b c C : ℝ} (ha : 0 < a) (hb : 0 < b) (hc : 0 < c) (hC : 0 < C)
    (M : ℝ) :
    ∃ ε : ℝ, 0 < ε ∧ ∀ {x t k H R P : ℝ}, 0 < t → t < ε → a ≤ k → k ≤ b →
      H ≤ k * x → H ≤ M → R ≤ a * t / 2 → 0 ≤ P → (-t ≤ x → c ≤ P) →
      (C * t ≤ x → M + c ≤ P) → H + R - P < 0 := by
  refine ⟨c / (b * C + a), by positivity, ?_⟩
  intro x t k H R P ht hε hak hkb hH hM hR hP hnear hfar
  have he := (lt_div_iff₀ (by positivity : 0 < b * C + a)).mp hε
  have hat := mul_pos ha ht
  by_cases h : x ≤ -t
  · have hx := mul_le_mul_of_nonneg_left h (ha.le.trans hak)
    have hk := mul_le_mul_of_nonneg_right hak ht.le
    linarith only [hat, hx, hk, hH, hR, hP]
  rcases le_total (C * t) x with hx | hx
  · have hbt := mul_pos (mul_pos hb hC) ht
    linarith only [hat, hbt, he, hfar hx, hM, hR]
  · have hk := mul_le_mul_of_nonneg_left hx (ha.le.trans hak)
    have hkt := mul_le_mul_of_nonneg_right hkb (mul_pos hC ht).le
    linarith only [hat, he, hk, hkt, hH, hR, hnear (le_of_not_ge h)]

/-- A first penalty bounded below by an exact kernel gives a uniform width
gap on any window with a fixed upper bound on the hard gain. -/
theorem kernel_gap {ψ : ℝ → ℝ} (hp : ∀ z, 0 < ψ z) (hm : Antitone ψ)
    (hd : Tendsto ψ atBot atTop) {a b : ℝ} (ha : 0 < a) (hb : 0 < b) (M : ℝ) :
    ∃ ε : ℝ, 0 < ε ∧ ∀ {x t k H R P : ℝ}, 0 < t → t < ε → a ≤ k → k ≤ b →
      H ≤ k * x → H ≤ M → R ≤ a * t / 2 → ψ (-x / t) ≤ P → H + R - P < 0 := by
  obtain ⟨z, hz, hz0⟩ := ((hd.eventually (eventually_ge_atTop (M + ψ 1))).and
    (eventually_lt_atBot 0)).exists
  obtain ⟨ε, hε, hgap⟩ := uniform_gap ha hb (hp 1) (neg_pos.mpr hz0) M
  refine ⟨ε, hε, ?_⟩
  intro x t k H R P ht htε hak hkb hH hM hR hP
  apply hgap ht htε hak hkb hH hM hR ((hp _).le.trans hP)
  · intro hx
    exact (hm ((div_le_iff₀ ht).mpr (by linarith only [hx]))).trans hP
  · intro hx
    exact hz.trans ((hm ((div_le_iff₀ ht).mpr (by linarith only [hx]))).trans hP)

/-- At least linear growth on the negative half-line rules out small widths
even with unbounded displacements. -/
theorem linear_gap {ψ : ℝ → ℝ} (hp : ∀ z, 0 < ψ z) (hm : Antitone ψ)
    (hd : ∃ c : ℝ, 0 < c ∧ ∀ z : ℝ, 0 ≤ z → c * z ≤ ψ (-z))
    {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    ∃ ε : ℝ, 0 < ε ∧ ∀ {x t k H R P : ℝ}, 0 < t → t < ε → a ≤ k → k ≤ b →
      H ≤ k * x → R ≤ a * t / 2 → ψ (-x / t) ≤ P → H + R - P < 0 := by
  obtain ⟨c, hc, hd⟩ := hd
  have hp1 := hp 1
  refine ⟨min (ψ 1 / a) (c / (2 * b)), by positivity, ?_⟩
  intro x t k H R P ht hε hak hkb hH hR hP
  have he := (lt_div_iff₀ ha).mp (lt_min_iff.mp hε).1
  have hat := mul_pos ha ht
  by_cases h : x ≤ -t
  · have hx := mul_le_mul_of_nonneg_left h (ha.le.trans hak)
    have hk := mul_le_mul_of_nonneg_right hak ht.le
    linarith only [hat, hx, hk, hH, hR, (hp _).trans_le hP]
  have hnear : ψ 1 ≤ P := (hm ((div_le_iff₀ ht).mpr (by linarith))).trans hP
  rcases le_total x 0 with hx | hx
  · linarith only [he, hnear, hH, hR, hp1, mul_nonpos_of_nonneg_of_nonpos (ha.le.trans hak) hx]
  have hfar : c * (x / t) ≤ P := by
    rw [neg_div] at hP
    exact (hd _ (div_nonneg hx ht.le)).trans hP
  have hc' := (lt_div_iff₀ (by positivity : 0 < 2 * b)).mp (lt_min_iff.mp hε).2
  have hmul := mul_le_mul_of_nonneg_right hc'.le (div_nonneg hx ht.le)
  rw [mul_comm t, mul_assoc, mul_div_cancel₀ _ ht.ne'] at hmul
  linarith only [he, hnear, hH, hR, hfar, hmul, mul_le_mul_of_nonneg_right hkb hx]

/-- The secant through zero and one gives a lower bound valid on the entire
negative half-line. In particular no Gaussian tail asymptotic is needed. -/
theorem linear_of_convex {ψ : ℝ → ℝ} (hp : 0 < ψ 0) (hm : ψ 1 < ψ 0)
    (hc : ConvexOn ℝ Set.univ ψ) :
    ∃ c : ℝ, 0 < c ∧ ∀ z : ℝ, 0 ≤ z → c * z ≤ ψ (-z) := by
  refine ⟨ψ 0 - ψ 1, sub_pos.mpr hm, ?_⟩
  intro z hz
  rcases hz.eq_or_lt with h | h
  · simpa [← h] using hp.le
  have hs := hc.slope_mono_adjacent (Set.mem_univ _) (Set.mem_univ _)
    (neg_neg_of_pos h) zero_lt_one
  rw [zero_sub, neg_neg, sub_zero, div_one, div_le_iff₀ h] at hs
  linarith only [hs, hp]

/-- A single lower bound on the positive widths of all competitive fits,
uniform over an arbitrary set of trials for each sample. -/
theorem eventually_width {ψ : ℝ → ℝ} (hp : ∀ z, 0 < ψ z) (hm : Antitone ψ)
    (hd : Tendsto ψ atBot atTop) {a b M : ℝ} (ha : 0 < a) (hb : 0 < b)
    {T : Type*} {S : ℕ → Set T} {t : ℕ → T → ℝ}
    (h : ∀ᶠ n in atTop, ∀ y ∈ S n, 0 < t n y → ∃ x k H R P : ℝ, a ≤ k ∧ k ≤ b ∧
      H ≤ k * x ∧ H ≤ M ∧ R ≤ a * t n y / 2 ∧ ψ (-x / t n y) ≤ P ∧ 0 ≤ H + R - P) :
    ∃ ε : ℝ, 0 < ε ∧ ∀ᶠ n in atTop, ∀ y ∈ S n, 0 < t n y → ε ≤ t n y := by
  obtain ⟨ε, hε, hgap⟩ := kernel_gap hp hm hd ha hb M
  refine ⟨ε, hε, ?_⟩
  filter_upwards [h] with n hn
  intro y hy ht
  obtain ⟨x, k, H, R, P, hak, hkb, hH, hM, hR, hP, hwin⟩ := hn y hy ht
  exact le_of_not_gt fun he ↦ (hgap ht he hak hkb hH hM hR hP).not_ge hwin

/-- For kernels with a linear minorant, the gain need not be bounded. -/
theorem eventually_width_of_linear {ψ : ℝ → ℝ} (hp : ∀ z, 0 < ψ z) (hm : Antitone ψ)
    (hd : ∃ c : ℝ, 0 < c ∧ ∀ z : ℝ, 0 ≤ z → c * z ≤ ψ (-z))
    {a b : ℝ} (ha : 0 < a) (hb : 0 < b) {T : Type*} {S : ℕ → Set T} {t : ℕ → T → ℝ}
    (h : ∀ᶠ n in atTop, ∀ y ∈ S n, 0 < t n y → ∃ x k H R P : ℝ, a ≤ k ∧ k ≤ b ∧
      H ≤ k * x ∧ R ≤ a * t n y / 2 ∧ ψ (-x / t n y) ≤ P ∧ 0 ≤ H + R - P) :
    ∃ ε : ℝ, 0 < ε ∧ ∀ᶠ n in atTop, ∀ y ∈ S n, 0 < t n y → ε ≤ t n y := by
  obtain ⟨ε, hε, hgap⟩ := linear_gap hp hm hd ha hb
  refine ⟨ε, hε, ?_⟩
  filter_upwards [h] with n hn
  intro y hy ht
  obtain ⟨x, k, H, R, P, hak, hkb, hH, hR, hP, hwin⟩ := hn y hy ht
  exact le_of_not_gt fun he ↦ (hgap ht he hak hkb hH hR hP).not_ge hwin

end Asymptotics.SmoothingGap

end
