module

public import Asymptotics.Families.PowbendJoint
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-!
# Quadratic power-bend likelihood expansion up to the boundary

Apply the mean value theorem to the partition remainder along each
admissible segment. The partition has gradient equal to the statistic
mean, whose relative first-order expansion is uniform near the truth.
The resulting likelihood bound holds simultaneously for every sample.

## Deviations

Both coefficients are free and the true exponent exceeds three.
All comparison parameters lie inside the model, including its face.
-/

@[expose] public section

open Set Filter Topology RealInnerProductSpace Real
open UnivariateML.Powbend

namespace Asymptotics.Powbend.Joint

noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (n := Fin 2) (𝕜 := ℝ)

variable {p : V}

theorem quadratic_partition (hp : regular p) (ε : ℝ) (hε : 0 < ε) :
    ∀ᶠ q in 𝓝[D] p, |partition q - partition p - ⟪m p, q-p⟫ -
      ⟪op (J p) (q-p), q-p⟫ / 2| ≤ ε * ‖q-p‖^2 := by
  obtain ⟨δ, hδ, hball⟩ := Metric.mem_nhdsWithin_iff.mp (relative_remainder hp ε hε)
  filter_upwards [regular_near hp,
    mem_nhdsWithin_of_mem_nhds (Metric.ball_mem_nhds p hδ)] with q hq hq'
  let d := q-p
  let r (t : ℝ) := p + t • d
  have hr (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) : regular (r t) := by
    simp only [regular, r, d, PiLp.add_apply, PiLp.smul_apply, PiLp.sub_apply, smul_eq_mul]
    constructor
    · by_cases h : p 0 ≤ q 0
      · exact hp.1.trans_le (le_add_of_nonneg_right (mul_nonneg ht.1 (sub_nonneg.mpr h)))
      linarith [hq.1, mul_nonneg (sub_nonneg.mpr ht.2)
        (sub_nonneg.mpr (le_of_not_ge h))]
    · linarith [mul_nonneg (sub_nonneg.mpr ht.2) hp.2, mul_nonneg ht.1 hq.2]
  have hm : MapsTo r (Icc (0:ℝ) 1) D := fun t ht ↦ valid (hr t ht)
  let F (t : ℝ) := partition (r t) - t * ⟪m p, d⟫ - t^2 * (⟪op (J p) d, d⟫ / 2)
  let G (t : ℝ) := ⟪m (r t) - m p - op (J p) (r t - p), d⟫
  have hd (t : ℝ) (ht : t ∈ Icc (0:ℝ) 1) :
      HasDerivWithinAt F (G t) (Icc (0:ℝ) 1) t := by
    have hpath : HasDerivAt r d t := by
      simpa only [r, one_smul] using ((hasDerivAt_id' t).smul_const d).const_add p
    have h := (partition_derivative (hr t ht)).comp_hasDerivWithinAt t
      hpath.hasDerivWithinAt hm
    have hf := (h.sub ((hasDerivAt_id' t).mul_const ⟪m p, d⟫).hasDerivWithinAt).sub
      ((hasDerivAt_pow 2 t).mul_const (⟪op (J p) d, d⟫ / 2)).hasDerivWithinAt
    convert hf using 1
    · rfl
    simp only [G, r, add_sub_cancel_left, map_smul, inner_sub_left, real_inner_smul_left,
      innerSL_apply_apply, Nat.cast_ofNat, Nat.reduceSub, pow_one]
    ring
  obtain ⟨t, ht, h⟩ := exists_hasDerivAt_eq_slope F G zero_lt_one
    (fun t ht ↦ (hd t ht).continuousWithinAt)
    (fun t ht ↦ (hd t (Ioo_subset_Icc_self ht)).hasDerivAt (Icc_mem_nhds ht.1 ht.2))
  have hle : ‖r t - p‖ ≤ ‖d‖ := by
    unfold r
    rw [add_sub_cancel_left, norm_smul, Real.norm_of_nonneg ht.1.le]
    exact mul_le_of_le_one_left (norm_nonneg _) ht.2.le
  have hb : r t ∈ Metric.ball p δ ∩ D := by
    refine ⟨?_, hm (Ioo_subset_Icc_self ht)⟩
    rw [Metric.mem_ball, dist_eq_norm] at hq' ⊢
    exact hle.trans_lt hq'
  have hrem := hball hb
  have hG : |G t| ≤ ε * ‖d‖^2 := by
    refine (abs_real_inner_le_norm _ _).trans ?_
    rw [pow_two, ← mul_assoc]
    exact mul_le_mul_of_nonneg_right
      (hrem.trans (mul_le_mul_of_nonneg_left hle hε.le)) (norm_nonneg _)
  have h1 : r 1 = q := by
    simp only [r, d, one_smul]
    abel
  have h0 : r 0 = p := by simp [r]
  rw [h] at hG
  simp only [F, h1, h0, one_mul, zero_mul, zero_pow (by norm_num : (2:ℕ) ≠ 0),
    one_pow, sub_zero, div_one] at hG
  unfold d at hG
  convert hG using 2
  ring

/-- Uniform quadratic expansion of the log likelihood. The information
is independent of the data and the remainder is bounded at all sample
sizes by n times the corresponding partition remainder. -/
theorem quadratic_likelihood (hp : regular p) (ε : ℝ) (hε : 0 < ε) :
    ∀ᶠ q in 𝓝[D] p, ∀ n, ∀ x : Fin n → ℕ,
      |logLik x (coord q) - logLik x (coord p) - ⟪∑ i, S p (x i), q-p⟫ +
        (n:ℝ) * (⟪op (J p) (q-p), q-p⟫ / 2)| ≤ (n:ℝ) * (ε * ‖q-p‖^2) := by
  filter_upwards [quadratic_partition hp ε hε] with q hq
  intro n x
  have he (i : Fin n) : logMass (x i) (coord q) - logMass (x i) (coord p) -
      ⟪S p (x i), q-p⟫ = -(partition q - partition p - ⟪m p, q-p⟫) := by
    rw [S, inner_sub_left, inner_sub_right (statistic (x i)), statistic_inner, statistic_inner]
    unfold logMass partition
    ring
  rw [logLik, logLik, sum_inner, ← Finset.sum_sub_distrib, ← Finset.sum_sub_distrib]
  simp_rw [he]
  rw [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  have hh : (n:ℝ) * -(partition q - partition p - ⟪m p, q-p⟫) +
      (n:ℝ) * (⟪op (J p) (q-p), q-p⟫ / 2) =
      -((n:ℝ) * (partition q - partition p - ⟪m p, q-p⟫ -
        ⟪op (J p) (q-p), q-p⟫ / 2)) := by ring
  rw [hh, abs_neg, abs_mul, abs_of_nonneg (Nat.cast_nonneg n)]
  exact mul_le_mul_of_nonneg_left hq (Nat.cast_nonneg n)

end
end Asymptotics.Powbend.Joint

end
