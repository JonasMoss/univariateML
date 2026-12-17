module

public import Mathlib.Analysis.MeanInequalities

set_option linter.style.header false

/-! # A gap for a positive side of a stationary SGED fit

Write the normalized distances on the two sides of the join as `l` and
`r`, zero on the opposite side. At an interior optimum their power sums
of order `ν` are the two temperatures. Equality of the normalized power
sums of order `ν - 1` expresses stationarity of the join. The resulting
lower bound on either temperature involves only the opposite side.

## Deviations

This is a deterministic implication of the score equations for shape
strictly greater than two. It applies in either orientation.
-/

@[expose] public section
open Finset
namespace Asymptotics.SgedFreeGap

variable {n : ℕ} {l r : Fin n → ℝ} {ν p q : ℝ}

private theorem lower (hν : 2 < ν) (hl : ∀ i, 0 ≤ l i) (hp : 0 < p)
    (hL : ∑ i, (l i) ^ ν = p) :
    1 ≤ ((∑ i, (l i) ^ (ν - 1)) / p) * p ^ ν⁻¹ := by
  rw [div_mul_eq_mul_div, le_div_iff₀ hp, one_mul, sum_mul]
  calc
    p = ∑ i, (l i) ^ ν := hL.symm
    _ ≤ _ := by
      refine sum_le_sum fun i hi => ?_
      have hi' : l i ≤ p ^ ν⁻¹ := by
        apply (Real.le_rpow_inv_iff_of_pos (hl i) hp.le (by linarith : 0 < ν)).mpr
        exact (single_le_sum (f := fun j => (l j) ^ ν)
          (fun j _ => Real.rpow_nonneg (hl j) _) hi).trans_eq hL
      calc
        l i ^ ν = l i ^ (ν - 1) * l i := by
          simpa using Real.rpow_add_of_nonneg (hl i) (by linarith : 0 ≤ ν - 1)
            (by norm_num : (0 : ℝ) ≤ 1)
        _ ≤ _ := mul_le_mul_of_nonneg_left hi' (Real.rpow_nonneg (hl i) _)

private theorem upper (hν : 2 < ν) (hr : ∀ i, 0 ≤ r i) (hq : 0 < q)
    (hR : ∑ i, (r i) ^ ν = q) :
    (∑ i, (r i) ^ (ν - 1)) / q ≤ ((∑ i, (r i) ^ (ν / 2)) / q) ^ (2 / ν) := by
  have hν' : 0 < ν := by linarith
  have hν₂ : 0 < ν - 2 := by linarith
  have hconj : Real.HolderConjugate (ν / 2) (ν / (ν - 2)) := by
    rw [Real.holderConjugate_iff]
    refine ⟨by linarith, ?_⟩
    rw [inv_div, inv_div, ← add_div]
    field_simp
    ring
  have h := Real.inner_le_Lp_mul_Lq_of_nonneg (f := r)
    (g := fun i => r i ^ (ν - 2)) univ hconj (fun i _ => hr i)
    (fun i _ => Real.rpow_nonneg (hr i) _)
  have heq : ∀ i, r i * r i ^ (ν - 2) = r i ^ (ν - 1) := by
    intro i
    have h := Real.rpow_add_of_nonneg (hr i) zero_le_one hν₂.le
    rw [Real.rpow_one, show 1 + (ν - 2) = ν - 1 by ring] at h
    exact h.symm
  have heq' : ∀ i, (r i ^ (ν - 2)) ^ (ν / (ν - 2)) = r i ^ ν := by
    intro i
    rw [← Real.rpow_mul (hr i), mul_div_cancel₀ _ hν₂.ne']
  simp only [heq, heq', hR] at h
  rw [div_le_iff₀ hq, Real.div_rpow
    (sum_nonneg fun i _ => Real.rpow_nonneg (hr i) _) hq.le]
  refine h.trans_eq ?_
  rw [show 1 / (ν / 2) = 2 / ν by ring,
    show 1 / (ν / (ν - 2)) = 1 - 2 / ν by field_simp, Real.rpow_sub hq, Real.rpow_one]
  ring

/-- The opposite half-power sum controls how close a positive side
temperature can come to zero. -/
theorem gap_mul (hν : 2 < ν) (hl : ∀ i, 0 ≤ l i) (hr : ∀ i, 0 ≤ r i)
    (hp : 0 < p) (hq : 0 < q) (hL : ∑ i, (l i) ^ ν = p)
    (hR : ∑ i, (r i) ^ ν = q)
    (hjoin : (∑ i, (l i) ^ (ν - 1)) / p = (∑ i, (r i) ^ (ν - 1)) / q) :
    q ^ 2 ≤ (∑ i, (r i) ^ (ν / 2)) ^ 2 * p := by
  have hν' : 0 < ν := by linarith
  let A := ∑ i, (r i) ^ (ν / 2)
  have hA : 0 ≤ A := sum_nonneg fun i _ => Real.rpow_nonneg (hr i) _
  have h := lower hν hl hp hL
  rw [hjoin] at h
  have h' : 1 ≤ (A / q) ^ (2 / ν) * p ^ ν⁻¹ :=
    h.trans (mul_le_mul_of_nonneg_right (upper hν hr hq hR) (Real.rpow_nonneg hp.le _))
  have H : 1 ≤ (A / q) ^ 2 * p := by
    apply (Real.rpow_le_rpow_iff zero_le_one (by positivity) (inv_pos.mpr hν')).mp
    rw [Real.one_rpow, Real.mul_rpow (sq_nonneg _) hp.le,
      ← Real.rpow_natCast_mul (div_nonneg hA hq.le)]
    simpa [div_eq_mul_inv] using h'
  rw [div_pow, div_mul_eq_mul_div, le_div_iff₀ (by positivity), one_mul] at H
  exact H

theorem gap (hν : 2 < ν) (hl : ∀ i, 0 ≤ l i) (hr : ∀ i, 0 ≤ r i)
    (hp : 0 < p) (hq : 0 < q) (hL : ∑ i, (l i) ^ ν = p)
    (hR : ∑ i, (r i) ^ ν = q)
    (hjoin : (∑ i, (l i) ^ (ν - 1)) / p = (∑ i, (r i) ^ (ν - 1)) / q) :
    (q / (∑ i, (r i) ^ (ν / 2))) ^ 2 ≤ p := by
  have h := gap_mul hν hl hr hp hq hL hR hjoin
  have hpos : 0 < (∑ i, (r i) ^ (ν / 2)) ^ 2 :=
    pos_of_mul_pos_left (lt_of_lt_of_le (sq_pos_of_pos hq) h) hp.le
  rw [div_pow, div_le_iff₀ hpos, mul_comm p]
  exact h

end Asymptotics.SgedFreeGap
