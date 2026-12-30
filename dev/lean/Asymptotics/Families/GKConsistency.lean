module

public import Asymptotics.Families.GQuantileTransport
public import UnivariateML.Family.GKFit
import all UnivariateML.Family.GKFit

/-!
# Global consistency for the g-and-k location-scale problem

For arbitrary fixed skew g and exponent k ≥ 0 the Jacobian has a uniform
positive lower bound. The observations grow at most exponentially in the
absolute normal coordinate. This gives a quadratic bound for the log density
in that coordinate, and in data units any fixed polynomial upper tail bound.

## Deviations

This result concerns exact global maximizers with probability tending to one.
It does not cover an algorithm that returns only a local maximum.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Real UnivariateML UnivariateML.GQuantile
open Asymptotics.GQuantileTransport Asymptotics.GQuantileWald

namespace Asymptotics.GKConsistency

noncomputable section

theorem transport (g : ℝ) {k : ℝ} (hk : 0 ≤ k) : Transport (GK.shape g) k :=
  ⟨GK.regular g, hk, GK.deriv_B g, GK.deriv_L g,
    fun x ↦ GKFit.inverse_exists x 0 g zero_lt_one hk⟩

private theorem slope_bound (g z : ℝ) :
    (GK.shape g).D z ≤ 2 + 2 * |g| * |z| := by
  let E := exp (g*z)
  have he : 0 < E := exp_pos _
  have ha : 0 ≤ |g| * |z| := by positivity
  have hu : g*z ≤ |g| * |z| := by rw [← abs_mul]; exact le_abs_self _
  dsimp [GK.shape]
  rw [div_le_iff₀ (by positivity)]
  have hp : 8*E ≤ 2 * (5 * (E+1)^2) := by nlinarith [sq_nonneg E]
  have hh := mul_le_mul_of_nonneg_left hp ha
  have hj := mul_le_mul_of_nonneg_right hu he.le
  have hx : 0 ≤ E^2 := sq_nonneg _
  unfold E at hh hj hx he
  linarith

private theorem skew_bound (g z : ℝ) :
    (GK.shape g).P z * (GK.shape g).B z ≤ 4 := by
  let u := (9 * exp (g*z) + 1) / (5 * (exp (g*z) + 1))
  have hu : u ≤ 2 := by
    unfold u
    rw [div_le_iff₀ (by positivity)]
    linarith [exp_pos (g*z)]
  have he : (GK.shape g).P z * (GK.shape g).B z = 2 * z^2 / (1 + z^2) * u := by
    dsimp [GK.shape, u]
    ring
  rw [he]
  have hr : 2 * z^2 / (1 + z^2) ≤ 2 := by rw [div_le_iff₀ (by positivity)]; linarith
  exact (mul_le_mul hr hu (by unfold u; positivity) (by norm_num)).trans (by norm_num)

private theorem upper (g z : ℝ) {k : ℝ} (hk : 0 ≤ k) :
    score (GK.shape g) 1 k z ≤ -log (1/500) - z ^ 2 / 2 := by
  simpa only [neg_zero, exp_zero, zero_sub] using GKFit.score_upper g 0 z hk

theorem entropy_bound (g z : ℝ) {k : ℝ} (hk : 0 ≤ k) :
    |score (GK.shape g) 1 k z| ≤
      |log (1/500)| + 1 + g ^ 2 + 4*k + (k + 2) * z ^ 2 := by
  refine abs_le.mpr ⟨?_, ?_⟩
  · let b := (GK.shape g).D z + k * ((GK.shape g).P z * (GK.shape g).B z)
    have hb : 0 < b := add_pos_of_pos_of_nonneg ((GK.regular g).monoD z)
      (mul_nonneg hk ((GK.regular g).monoP z))
    have hb' : log b ≤ 1 + g ^ 2 + z ^ 2 + 4*k := by
      have hd := log_le_sub_one_of_pos hb
      unfold b at hd
      have he := sq_nonneg (|g| - |z|)
      rw [sub_sq, sq_abs, sq_abs] at he
      linarith [slope_bound g z, mul_le_mul_of_nonneg_left (skew_bound g z) hk]
    have hl : (GK.shape g).L z ≤ z ^ 2 := by
      dsimp [GK.shape]
      linarith [log_le_sub_one_of_pos (show 0 < 1 + z ^ 2 by positivity)]
    change _ ≤ -(z ^ 2) / 2 - log (1 * exp (k * (GK.shape g).L z) * b)
    rw [one_mul, log_mul (exp_pos _).ne' hb.ne', log_exp]
    linarith [mul_le_mul_of_nonneg_left hl hk, sq_nonneg z, abs_nonneg (log (1/500))]
  · linarith [upper g z hk, neg_le_abs (log (1/500)), sq_nonneg z, sq_nonneg g,
      mul_nonneg hk (sq_nonneg z)]

/-- Polynomial tail control of any prescribed order greater than one. -/
theorem tail (g : ℝ) {k r : ℝ} (hk : 0 ≤ k) (hr : 1 < r) :
    ∃ C, Tail (base (GK.shape g) k) C r := by
  let a := r * (2 * k + 1)
  have h := transport g hk
  have hr0 : 0 < r := zero_lt_one.trans hr
  refine ⟨-log (1/500) + r * log 2 + a ^ 2 / 2, h.base_cont, hr, ?_, ?_⟩
  · intro y
    obtain ⟨z, rfl⟩ := h.onto y
    rw [h.base_eq]
    linarith [upper g z hk, sq_nonneg z, sq_nonneg a,
      mul_nonneg hr0.le (log_nonneg (by norm_num : (1 : ℝ) ≤ 2))]
  · intro y hy
    obtain ⟨z, rfl⟩ := h.onto y
    rw [h.base_eq]
    have hg := GKFit.growth g 0 z hk
    rw [neg_zero, exp_zero, zero_add] at hg
    have hl := log_le_log (abs_pos.mpr hy) hg
    rw [log_mul (by norm_num) (exp_pos _).ne', log_exp] at hl
    have hs := sq_nonneg (a - |z|)
    rw [sub_sq, sq_abs] at hs
    unfold a at hs ⊢
    linarith [upper g z hk, mul_le_mul_of_nonneg_left hl hr0.le]

/-- Pointwise consistency at every true median and positive scale, with
both shapes fixed. -/
theorem consistent {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (g : ℝ) {k : ℝ} (hk : 0 ≤ k) {p : V} (hp : p ∈ D)
    (sample : IIDSample P (law (GK.shape g) k p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (L (base (GK.shape g) k)) D m) :
    Consistent P m.estimate p := by
  obtain ⟨C,ht⟩ := tail g hk (by norm_num : (1 : ℝ) < 2)
  exact (transport g hk).consistent hp (fun z ↦ entropy_bound g z hk) ht sample m hm

end
end Asymptotics.GKConsistency
end
