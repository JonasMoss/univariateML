module

public import Asymptotics.Families.PowbendDrift
import Mathlib.Analysis.Convex.Deriv

set_option linter.style.header false

/-!
# A profile bound without a rank score

At fixed cutoff, two supporting lines in the exponent give a quadratic
upper bound for the likelihood. One line is at truth and the other is
halfway to the competitor. The negative derivative of the zero-cutoff
mean log rank supplies the curvature. A local score bound and a cutoff
threshold then control the gain from fitting the exponent.

## Deviations

Only a neighborhood of the true exponent is used. No smoothness in
the cutoff direction is required.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Singular

noncomputable section

variable {s t q β : ℝ} {n : ℕ}

theorem linearize (hs : 1 < s) {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ u in 𝓝 s, |M u 0 - M s 0 + I s * (u - s)| ≤ ε * |u - s| := by
  have h := hasDerivAt_iff_tendsto.mp (deriv_M hs)
  filter_upwards [h.eventually (Iio_mem_nhds hε)] with u hu
  by_cases he : u = s
  · simp [he]
  have hp := norm_pos_iff.mpr (sub_ne_zero.mpr he)
  have hh := ((inv_mul_lt_iff₀ hp).mp hu).le
  simpa only [smul_eq_mul, mul_neg, neg_mul, sub_neg_eq_add, Real.norm_eq_abs,
    mul_comm (u - s), mul_comm |u - s|] using hh

theorem tangent (x : Fin n → ℕ) (hn : 0 < n) (hs : 1 < s) (hq : 1 < q) (ht : 0 ≤ t) :
    logLik x (q, t) - logLik x (s, t) ≤ (n * M s t - total x) * (q-s) := by
  have hc : ConcaveOn ℝ (Ioi 1) (fun a ↦ logLik x (a, t)) := by
    refine ⟨convex_Ioi _, ?_⟩
    intro u hu v hv a b ha hb hab
    have h := (strict_logLik x hn).concaveOn.2
      (Boundary.valid hu ht) (Boundary.valid hv ht) ha hb hab
    have he : a • (u, t) + b • (v, t) = (a • u + b • v, t) := by
      ext <;> simp [← add_mul, hab]
    rw [he] at h
    exact h
  rcases lt_trichotomy s q with h|h|h
  · have hh := hc.slope_le_of_hasDerivAt hs hq h (deriv_ll hs ht x)
    rw [slope_def_field] at hh
    exact (div_le_iff₀ (sub_pos.mpr h)).mp hh
  · simp [h]
  · have hh := hc.le_slope_of_hasDerivAt hq hs h (deriv_ll hs ht x)
    rw [slope_def_field] at hh
    linarith [(le_div_iff₀ (sub_pos.mpr h)).mp hh]

theorem quadratic_drop {u : ℝ}
    (h : |M u 0 - M s 0 + I s * (u - s)| ≤ I s / 2 * |u - s|) :
    (M u 0 - M s 0) * (u - s) ≤ -(I s / 2) * (u - s)^2 := by
  have hh := mul_le_mul_of_nonneg_right h (abs_nonneg (u - s))
  rw [← abs_mul, mul_assoc, ← sq, sq_abs] at hh
  linarith [(le_abs_self _).trans hh]

namespace Control

variable (c : Control s)

theorem neighborhood :
    ∃ δ : ℝ, 0 < δ ∧ ∀ u : ℝ, |u - s| < δ → c.a ≤ u ∧
      (M u 0 - M s 0) * (u - s) ≤ -(I s / 2) * (u - s)^2 := by
  have h := linearize c.shape (half_pos (I_pos c.shape))
  obtain ⟨δ, hδ, hd⟩ := Metric.eventually_nhds_iff.mp
    ((eventually_gt_nhds c.upper).and h)
  refine ⟨δ, hδ, fun u hu ↦ ?_⟩
  obtain ⟨ha, hb⟩ := hd (show dist u s < δ by rwa [Real.dist_eq])
  exact ⟨le_of_lt ha, quadratic_drop hb⟩

theorem score_control {ε R : ℝ} (x : Fin n → ℕ) (hq : c.a ≤ q)
    (ht : 0 ≤ t) (ht' : t ≤ 1) (he : sqrt (n : ℝ) * t ^ c.β ≤ ε)
    (hx : |total x - n * M s 0| ≤ sqrt (n : ℝ) * R) :
    |n * M q t - total x - n * (M q 0 - M s 0)| ≤
      sqrt (n : ℝ) * (R + c.K * ε) := by
  rw [show (n : ℝ) * M q t - total x - n * (M q 0 - M s 0) =
      n * (M q t - M q 0) - (total x - n * M s 0) by ring]
  refine (abs_sub _ _).trans ?_
  rw [abs_mul, abs_of_nonneg (Nat.cast_nonneg n)]
  have h := mul_le_mul_of_nonneg_left (c.bound hq ht ht') (Nat.cast_nonneg (α := ℝ) n)
  have h' := mul_le_mul_of_nonneg_left he (mul_nonneg (sqrt_nonneg (n : ℝ)) c.K_nonneg)
  have hsq := congrArg (fun u ↦ u * c.K * t ^ c.β) (sq_sqrt (Nat.cast_nonneg n))
  linarith

def gain (ε R : ℝ) := 2 * (R + c.K * ε)^2 / I s

theorem profile {ε R : ℝ} (x : Fin n → ℕ) (hn : 0 < n) (hq : c.a ≤ q)
    (hd : (M ((s + q) / 2) 0 - M s 0) * ((s + q) / 2 - s) ≤
      -(I s / 2) * ((s + q) / 2 - s) ^ 2)
    (ht : 0 ≤ t) (ht' : t ≤ 1) (he : sqrt (n : ℝ) * t ^ c.β ≤ ε)
    (hx : |total x - n * M s 0| ≤ sqrt (n : ℝ) * R) :
    logLik x (q, t) - logLik x (s, t) ≤ c.gain ε R := by
  let u := (s + q) / 2
  let d := u - s
  have hu : c.a ≤ u := by unfold u; linarith [c.upper]
  have h1 := tangent x hn c.shape (c.base.trans_le hu) ht
  have h2 := tangent x hn (c.base.trans_le hu) (c.base.trans_le hq) ht
  rw [show q-u = d by unfold d u; ring] at h2
  have h3 (b : ℝ) (hb : c.a ≤ b) :
      (n * M b t - total x - n * (M b 0 - M s 0)) * d ≤
        sqrt (n : ℝ) * (R + c.K * ε) * |d| := by
    refine (le_abs_self _).trans ?_
    rw [abs_mul]
    exact mul_le_mul_of_nonneg_right (c.score_control x hb ht ht' he hx) (abs_nonneg _)
  change (M u 0 - M s 0) * d ≤ -(I s / 2) * d^2 at hd
  change _ ≤ _ * d at h1
  have h4 : logLik x (q, t) - logLik x (s, t) ≤
      2 * sqrt (n : ℝ) * (R + c.K * ε) * |d| - I s / 2 * (sqrt (n : ℝ) * |d|)^2 := by
    rw [mul_pow, sq_sqrt (Nat.cast_nonneg n), sq_abs]
    linarith only [h1, h2, h3 s c.upper.le, h3 u hu,
      mul_le_mul_of_nonneg_left hd (Nat.cast_nonneg (α := ℝ) n)]
  refine h4.trans ?_
  rw [gain, le_div_iff₀ (I_pos c.shape)]
  linarith [sq_nonneg (I s * (sqrt (n : ℝ) * |d|) - 2 * (R + c.K * ε))]

/-- A maximizing point beyond the cutoff threshold forces a likelihood
comparison at the true exponent, up to deterministic slack. -/
theorem comparison {ε R : ℝ} (x : Fin n → ℕ) (hn : 0 < n) {w δ : ℝ}
    (hd : ∀ u : ℝ, |u - s| < δ → c.a ≤ u ∧
      (M u 0 - M s 0) * (u - s) ≤ -(I s / 2) * (u - s)^2)
    (hq : |q-s| < δ) (hm : IsMaxOn (logLik x) domain (q, w))
    (ht : 0 < t) (ht' : t ≤ 1) (he : sqrt (n : ℝ) * t ^ c.β ≤ ε)
    (hx : |total x - n * M s 0| ≤ sqrt (n : ℝ) * R) (hw : t ≤ w) :
    logLik x (s, 0) - c.gain ε R ≤ logLik x (s, t) := by
  have hw' := ht.trans_le hw
  let a := t/w
  let u := a*q + (1-a)*s
  have ha : 0 ≤ a := (div_pos ht hw').le
  have ha' : a ≤ 1 := (div_le_iff₀ hw').mpr (by simpa using hw)
  have hu : |u - s| < δ := by
    rw [show u - s = a * (q-s) by unfold u; ring, abs_mul, abs_of_nonneg ha]
    exact lt_of_le_of_lt (mul_le_of_le_one_left (abs_nonneg _) ha') hq
  have hu' : |(s+u)/2-s| < δ := by
    rw [show (s+u)/2-s = (u - s)/2 by ring, abs_div, abs_of_pos (by norm_num : (0:ℝ)<2)]
    linarith [abs_nonneg (u - s)]
  have h := c.profile x hn (hd u hu).1 (hd _ hu').2 ht.le ht' he hx
  have hs0 := Boundary.valid c.shape le_rfl
  have hc := (strict_logLik x hn).concaveOn.2 (show (q, w) ∈ domain from Or.inl hw')
    hs0 ha (sub_nonneg.mpr ha') (add_sub_cancel _ _)
  have heq : a • (q, w) + (1-a) • (s, (0:ℝ)) = (u, t) := by
    ext
    · rfl
    · simp [a, div_mul_cancel₀ _ hw'.ne']
  rw [heq, smul_eq_mul, smul_eq_mul] at hc
  linarith [mul_le_mul_of_nonneg_left (hm hs0) ha]

end Control

end
end Asymptotics.Powbend.Singular

end
