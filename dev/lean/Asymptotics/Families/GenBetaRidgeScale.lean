module

public import Asymptotics.Families.GenBetaRidgeBasic

set_option linter.style.header false

/-! # Uniform error after rescaling the two ridge scores

The inverse score scales are bounded by δ. A separate parameter ρ
controls their ratio and the reciprocal power.
This separates the powers on which the profile is nearly diagonal from
the two ends of the scan. The error estimate is deterministic.

## Deviations

The power is at least one. The estimate applies on a scaled box and
uses a mixed Taylor bound on the gamma normalizer.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

open ProbabilityTheory
open scoped ENNReal

variable {n : ℕ} {a R δ C : ℝ}

structure Scales (n : ℕ) (a δ ρ : ℝ) : Prop where
  sample : 0 < n
  power : 1 ≤ a
  small : 0 < δ
  inv : 1 / a ≤ ρ
  bulk : 1 ≤ δ * sqrt n
  edge : 1 ≤ δ * sqrt (n * info / a)
  ratio : sqrt (n * info / a) ≤ ρ * sqrt n

abbrev Central (n : ℕ) (a δ : ℝ) := Scales n a δ δ

theorem scaled_small {v d : ℝ} (hd : 0 < d) (h : 1 ≤ δ * d) (hv : |v| ≤ R) :
    |v / d| ≤ R * δ := by
  rw [abs_div, abs_of_pos hd]
  exact (div_le_iff₀ hd).mpr (by
    rw [mul_assoc]
    exact hv.trans (le_mul_of_one_le_right ((abs_nonneg v).trans hv) h))

private theorem log_error {x : ℝ} (hx : |x| ≤ 1 / 2) :
    |log (1 + x) - x + x^2 / 2| ≤ 2 * |x|^3 := by
  have h := Real.abs_log_sub_add_sum_range_le (x := -x) (by rw [abs_neg]; linarith) 2
  norm_num [Finset.sum_range_succ] at h
  have hh : |log (1 + x) - x + x^2 / 2| ≤ |x|^3 / (1 - |x|) := by
    convert h using 1
    ring_nf
  exact hh.trans ((div_le_iff₀ (by linarith)).mpr (by
    nlinarith [mul_nonneg (show 0 ≤ |x|^3 by positivity) (show 0 ≤ 1 - 2*|x| by linarith)]))

theorem scaled_log {v ρ : ℝ} (h : Scales n a δ ρ) (hs : R * δ ≤ 1 / 2)
    (hv : |v| ≤ R) :
    |n * (log (1 + v / sqrt n) - v / sqrt n) + v ^ 2 / 2| ≤ 2 * R ^ 3 * δ := by
  have hp : 0 < (n : ℝ) := by exact_mod_cast h.sample
  have hd : 0 < sqrt n := by positivity
  have hu := scaled_small hd h.bulk hv
  have hq : (n : ℝ) * (v / sqrt n)^2 = v^2 := by
    rw [div_pow, sq_sqrt hp.le, mul_div_cancel₀ _ hp.ne']
  have hq' : (n : ℝ) * |v / sqrt n|^2 ≤ R ^ 2 := by
    rw [sq_abs, hq, ← sq_abs v]
    exact pow_le_pow_left₀ (abs_nonneg _) hv _
  rw [show (n : ℝ) * (log (1 + v / sqrt n) - v / sqrt n) + v ^ 2 / 2 =
    n * (log (1 + v / sqrt n) - v / sqrt n + (v / sqrt n)^2 / 2) by linarith,
    abs_mul, abs_of_pos hp]
  refine (mul_le_mul_of_nonneg_left (log_error (hu.trans hs)) hp.le).trans ?_
  linarith [mul_le_mul hq' hu (abs_nonneg _) (sq_nonneg R)]

private theorem mixed_scaled {u t d b : ℝ} (hb : 0 < b) (hR : 1 ≤ R) (hp : 0 < δ)
    (ha : 1 / a ≤ R * δ) (hr : b ≤ R * δ * d)
    (hu : |u| * d ≤ R) (ht : |t| * b ≤ R) (ht' : |t| ≤ R * δ) :
    b^2 * (|u| * |t| + (1 / a + |t|) * t^2) ≤ 3 * R^3 * δ := by
  have hR' : 0 < R := by linarith
  have h₁ : |u| * b ≤ R * (R * δ) := by
    linarith [mul_le_mul_of_nonneg_left hr (abs_nonneg u),
      mul_le_mul_of_nonneg_right hu (show 0 ≤ R * δ by positivity)]
  have h₂ : 1 / a + |t| ≤ 2 * (R * δ) := by
    linarith
  have h₃ := mul_le_mul h₁ ht (by positivity) (by positivity)
  have h₄ := mul_le_mul h₂ (pow_le_pow_left₀ (by positivity) ht 2) (by positivity) (by positivity)
  rw [mul_pow, sq_abs] at h₄
  linarith

def tolerance (C R δ : ℝ) := (2 + 3 * C / info) * R^3 * δ

def MixedBound (C : ℝ) : Prop :=
  ∀ p u v : ℝ, 0 < p → p ≤ 1 → |u| ≤ 1 / 2 → |v| ≤ 1 / 2 →
    |partition ((1 + u) * p) (1 + v) - v * center p + p * info * v^2 / 2| ≤
      C * p * (|u| * |v| + (p + |v|) * v^2)

theorem partition_on_box {v w ρ : ℝ} (hi : 0 < info) (hC : 0 < C) (hB : MixedBound C)
    (h : Scales n a δ ρ) (hR : 1 ≤ R) (hs : R * δ ≤ 1 / 2) (hr : ρ ≤ R * δ)
    (hv : |v| ≤ R) (hw : |w| ≤ R) :
    let u := v / sqrt n
    let t := w / sqrt (n * info / a)
    |n * (partition ((1 + u) * (1 / a)) (1 + t) - t * center (1 / a)) + w^2 / 2| ≤
      3 * C / info * R^3 * δ := by
  intro u t
  have hn : 0 < (n : ℝ) := by exact_mod_cast h.sample
  have ha := zero_lt_one.trans_le h.power
  have hd : 0 < sqrt n := by positivity
  have hb : 0 < sqrt (n * info / a) := by positivity
  have ht := scaled_small hb h.edge hw
  have h₁ := hB (1 / a) u t (by positivity) (one_div_le_one_div_of_le zero_lt_one h.power |>.trans
    (by norm_num)) ((scaled_small hd h.bulk hv).trans hs) (ht.trans hs)
  have h₂ := mixed_scaled (u := u) (t := t) hb hR h.small (h.inv.trans hr)
    (h.ratio.trans (mul_le_mul_of_nonneg_right hr hd.le))
    (by simpa only [u, abs_div, abs_of_pos hd, div_mul_cancel₀ _ hd.ne'] using hv)
    (by simpa only [t, abs_div, abs_of_pos hb, div_mul_cancel₀ _ hb.ne'] using hw) ht
  rw [sq_sqrt (by positivity)] at h₂
  have hw' : n * (1 / a * info * t^2) = w^2 := by
    unfold t
    rw [div_pow, sq_sqrt (by positivity)]
    field_simp
  rw [show (n : ℝ) * (partition ((1 + u) * (1 / a)) (1 + t) - t * center (1 / a)) + w^2 / 2 =
      n * (partition ((1 + u) * (1 / a)) (1 + t) - t * center (1 / a) +
        1 / a * info * t^2 / 2) by linarith only [hw'], abs_mul, abs_of_pos hn]
  refine (mul_le_mul_of_nonneg_left h₁ hn.le).trans ?_
  convert mul_le_mul_of_nonneg_left h₂ (show 0 ≤ C / info by positivity) using 1
  · field_simp
  · ring

theorem scaled_partition {v w : ℝ} (hi : 0 < info) (hC : 0 < C) (hB : MixedBound C)
    (h : Central n a δ) (hR : 1 ≤ R) (hs : R * δ ≤ 1 / 2)
    (hv : |v| ≤ R) (hw : |w| ≤ R) :
    let u := v / sqrt n
    let t := w / sqrt (n * info / a)
    |n * (partition ((1 + u) * (1 / a)) (1 + t) - t * center (1 / a)) + w^2 / 2| ≤
      3 * C / info * R^3 * δ :=
  partition_on_box hi hC hB h hR hs (le_mul_of_one_le_left h.small.le hR) hv hw

end
end Asymptotics.GenBetaRidge
end
