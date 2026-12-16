module

public import Mathlib.Analysis.SpecialFunctions.Gamma.Beta
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! # Comparing three equally spaced gamma arguments

In Euler's finite products each factor is increasing in the step
relative to the current base point. All factors are at least one, so
the difference of the two products cannot decrease. A strict gap at
the second factor survives passage to the limit.

## Deviations

The comparison requires positive bases and positive steps. It is a
sufficient criterion for strict inequality.
-/

@[expose] public section

open Real Filter Topology
namespace Asymptotics.ThinEdge

noncomputable def gammaSpread (x t : ℝ) := Gamma x * Gamma (x + t + t) / Gamma (x + t) ^ 2

private noncomputable def factor (x t : ℝ) (k : ℕ) :=
  1 + t ^ 2 / ((x + k) * (x + t + t + k))

private theorem product_limit {x t : ℝ} (hx : 0 < x) (ht : 0 < t) :
    Tendsto (fun n : ℕ ↦ ∏ k ∈ Finset.range (n + 1), factor x t k) atTop
      (𝓝 (gammaSpread x t)) := by
  have hp := Gamma_pos_of_pos (add_pos hx ht)
  unfold gammaSpread
  rw [sq]
  apply (((GammaSeq_tendsto_Gamma x).mul (GammaSeq_tendsto_Gamma (x + t + t))).div
    ((GammaSeq_tendsto_Gamma (x + t)).mul (GammaSeq_tendsto_Gamma (x + t)))
    (mul_pos hp hp).ne').congr'
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  have hn' : 0 < (n : ℝ) := by positivity
  have hprod (z : ℝ) (hz : 0 < z) : 0 < ∏ k ∈ Finset.range (n + 1), (z + (k : ℝ)) :=
    Finset.prod_pos fun _ _ ↦ by positivity
  have he (k : ℕ) :
      factor x t k = ((x + t + k) * (x + t + k)) / ((x + k) * (x + t + t + k)) := by
    unfold factor
    field_simp
    ring
  simp only [Pi.div_apply]
  simp_rw [he, Finset.prod_div_distrib, Finset.prod_mul_distrib, GammaSeq]
  have hr : (n : ℝ) ^ x * (n : ℝ) ^ (x + t + t) =
      (n : ℝ) ^ (x + t) * (n : ℝ) ^ (x + t) := by
    rw [← rpow_add hn', ← rpow_add hn']
    congr 1
    ring
  field_simp [(hprod x hx).ne', (hprod (x + t + t) (by positivity)).ne',
    (hprod (x + t) (by positivity)).ne']
  simpa only [pow_two] using hr

private theorem factor_lower {x t : ℝ} (hx : 0 < x) (ht : 0 < t) (k : ℕ) :
    1 ≤ factor x t k := le_add_of_nonneg_right (by positivity)

private theorem factor_strict {x t y u : ℝ} (hx : 0 < x) (ht : 0 < t) (hy : 0 < y)
    (hu : 0 < u) (k : ℕ) (h : t * (y + k) < u * (x + k)) :
    factor x t k < factor y u k := by
  unfold factor
  apply add_lt_add_right
  rw [div_lt_div_iff₀ (by positivity) (by positivity)]
  have hg := sub_pos.mpr h
  have hp := mul_pos hg (show 0 < u * (x + k) + t * (y + k) + 2 * t * u by positivity)
  linarith only [hp]

theorem gammaSpread_lt {x t y u : ℝ} (hx : 0 < x) (ht : 0 < t) (hy : 0 < y)
    (hu : 0 < u) (hle : ∀ k : ℕ, t * (y + k) ≤ u * (x + k))
    (hlt : t * (y + 1) < u * (x + 1)) : gammaSpread x t < gammaSpread y u := by
  have hfac (k : ℕ) : factor x t k ≤ factor y u k := by
    unfold factor
    apply add_le_add_right
    rw [div_le_div_iff₀ (by positivity) (by positivity)]
    have hp := mul_nonneg (sub_nonneg.mpr (hle k))
      (show 0 ≤ u * (x + k) + t * (y + k) + 2 * t * u by positivity)
    linarith only [hp]
  let P (x t : ℝ) (n : ℕ) := ∏ k ∈ Finset.range (n + 1), factor x t k
  have hpos (n : ℕ) : 0 < P x t n := Finset.prod_pos fun k _ ↦
    zero_lt_one.trans_le (factor_lower hx ht k)
  have hp (n : ℕ) : P x t n ≤ P y u n := Finset.prod_le_prod₀
    (fun k _ ↦ zero_le_one.trans (factor_lower hx ht k)) (fun k _ ↦ hfac k)
  have hgap : 0 < P y u 1 - P x t 1 := sub_pos.mpr (Finset.prod_lt_prod₀
    (fun k _ ↦ zero_lt_one.trans_le (factor_lower hx ht k)) (fun k _ ↦ hfac k)
    ⟨1, by simp, factor_strict hx ht hy hu 1 (by simpa using hlt)⟩)
  have hmono : Monotone (fun n ↦ P y u n - P x t n) := by
    apply monotone_nat_of_le_succ
    intro n
    have he (z v : ℝ) : P z v (n + 1) = P z v n * factor z v (n + 1) :=
      Finset.prod_range_succ _ _
    change P y u n - P x t n ≤ P y u (n + 1) - P x t (n + 1)
    rw [he, he]
    nlinarith only [mul_le_mul_of_nonneg_left (hfac (n + 1)) (hpos n).le,
      mul_le_mul_of_nonneg_left (factor_lower hy hu (n + 1)) (sub_nonneg.mpr (hp n))]
  exact sub_pos.mp (hgap.trans_le (ge_of_tendsto
    ((product_limit hy hu).sub (product_limit hx ht))
      ((eventually_ge_atTop 1).mono fun n hn ↦ hmono hn)))

end Asymptotics.ThinEdge
