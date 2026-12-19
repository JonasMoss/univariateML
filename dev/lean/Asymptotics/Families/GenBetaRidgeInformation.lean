module

public import Asymptotics.Families.GenBetaRidgeBasic
import all UnivariateML.Family.Gamma
import Mathlib.Analysis.Calculus.SmoothSeries
import Mathlib.Analysis.PSeries

set_option linter.style.header false

/-! # The information constant of the generalized beta ridge

Telescoping a difference of digamma values gives a convergent series.
Differentiating twice identifies the scan normalizer as twice the
reciprocal cube sum.

## Deviations

The identities for digamma derivatives use positive real arguments.
-/

public section
open Real Set Filter Topology
namespace Asymptotics.GenBetaRidge

private theorem shifted_pow {q : ℝ} (hq : 0 < q) {k : ℕ} (hk : 1 < k) :
    Summable (fun j : ℕ ↦ 1 / (q+j)^k) := by
  have hs : Summable (fun j : ℕ ↦ 1 / (j : ℝ)^k) :=
    Real.summable_one_div_nat_pow.mpr hk
  rw [← summable_nat_add_iff 1]
  apply Summable.of_nonneg_of_le (fun _ ↦ by positivity) _ ((summable_nat_add_iff 1).mpr hs)
  intro j
  exact div_le_div_of_nonneg_left zero_le_one (by positivity)
    (pow_le_pow_left₀ (Nat.cast_nonneg _) (by linarith) _)

private theorem psi_shift {x : ℝ} (hx : 0 < x) (n : ℕ) :
    psi (x+n) = psi x + ∑ j ∈ Finset.range n, (x+j)⁻¹ := by
  induction n with
  | zero => simp
  | succ n ih =>
    unfold psi at *
    rw [Nat.cast_succ, ← add_assoc, UnivariateML.Gamma.digamma_add_one (by positivity),
      Finset.sum_range_succ]
    rw [ih]
    ring

private theorem psi_difference {x y : ℝ} (hx : 0 < x) (hy : 0 < y) :
    Tendsto (fun n : ℕ ↦ psi (y+n) - psi (x+n)) atTop (𝓝 0) := by
  have ht (c : ℝ) : Tendsto (fun n : ℕ ↦ c + (n:ℝ)) atTop atTop :=
    tendsto_atTop_add_const_left atTop c tendsto_natCast_atTop_atTop
  have hg (c : ℝ) :
      Tendsto (fun n : ℕ ↦ UnivariateML.Gamma.scoreGap (c+n)) atTop (𝓝 0) :=
    UnivariateML.Gamma.scoreGap_tendsto_atTop.comp (ht c)
  have hl : Tendsto (fun n : ℕ ↦ log ((y+n)/(x+n))) atTop (𝓝 0) := by
    have h := ((tendsto_const_nhds (x := y-x)).div_atTop (ht x)).add_const 1
    rw [zero_add] at h
    have H := h.log one_ne_zero
    rw [log_one] at H
    apply H.congr
    intro n
    congr 1
    field_simp
    ring
  have h := (hl.sub (hg y)).add (hg x)
  rw [sub_zero, add_zero] at h
  apply h.congr
  intro n
  rw [log_div (by positivity) (by positivity), UnivariateML.Gamma.scoreGap,
    UnivariateML.Gamma.scoreGap]
  unfold psi
  ring

theorem psi_deriv_series {x : ℝ} (hx : 0 < x) :
    HasDerivAt psi (∑' j : ℕ, 1 / (x+j)^2) x := by
  let f (j : ℕ) (y : ℝ) := (x+j)⁻¹ - (y+j)⁻¹
  let S := Ioi (x/2)
  have hmem : x ∈ S := half_lt_self hx
  have hs := shifted_pow (half_pos hx) (k := 2) (by decide)
  have hd (j : ℕ) (y : ℝ) (hy : y ∈ S) : HasDerivAt (f j) (1/(y+j)^2) y := by
    have hy' : 0 < y := (half_pos hx).trans hy
    have h := ((hasDerivAt_id y).add_const (j : ℝ)).inv (by change y + (j : ℝ) ≠ 0; positivity)
    convert h.const_sub ((x+j)⁻¹) using 1
    · rfl
    · simp [id_eq, one_div, neg_div]
  have hb (j : ℕ) (y : ℝ) (hy : y ∈ S) :
      ‖1/(y+j)^2‖ ≤ 1/(x/2+j)^2 := by
    have hy' : 0 < y := (half_pos hx).trans hy
    rw [Real.norm_eq_abs, abs_of_nonneg (by positivity)]
    exact div_le_div_of_nonneg_left zero_le_one (by positivity)
      (pow_le_pow_left₀ (by positivity) (add_le_add_left (le_of_lt hy) (j : ℝ)) _)
  have h0 : Summable (fun j ↦ f j x) := by simp [f]
  have hu (y : ℝ) (hy : y ∈ S) : Summable (fun j ↦ f j y) :=
    summable_of_summable_hasDerivAt_of_isPreconnected hs isOpen_Ioi
      (convex_Ioi _).isPreconnected hd hb hmem h0 hy
  have he : psi =ᶠ[𝓝 x] (fun y ↦ (∑' j, f j y) + psi x) := by
    filter_upwards [Ioi_mem_nhds (half_lt_self hx)] with y hy
    have hy' : 0 < y := (half_pos hx).trans hy
    have ht : Tendsto (fun n : ℕ ↦ ∑ j ∈ Finset.range n, f j y) atTop (𝓝 (psi y-psi x)) := by
      have h := (psi_difference hx hy').const_sub (psi y - psi x)
      rw [sub_zero] at h
      apply h.congr
      intro n
      simp only [f, Finset.sum_sub_distrib, psi_shift hx, psi_shift hy']
      ring
    rw [tendsto_nhds_unique (hu y hy).hasSum.tendsto_sum_nat ht, sub_add_cancel]
  exact ((hasDerivAt_tsum_of_isPreconnected hs isOpen_Ioi (convex_Ioi _).isPreconnected
    hd hb hmem h0 hmem).add_const (psi x)).congr_of_eventuallyEq he

theorem psi_second_series {x : ℝ} (hx : 0 < x) :
    HasDerivAt (deriv psi) (-2 * ∑' j : ℕ, 1 / (x+j)^3) x := by
  have he : deriv psi =ᶠ[𝓝 x] fun y ↦ ∑' j : ℕ, 1/(y+j)^2 := by
    filter_upwards [Ioi_mem_nhds hx] with y hy
    exact (psi_deriv_series hy).deriv
  apply HasDerivAt.congr_of_eventuallyEq _ he
  rw [← tsum_mul_left]
  have hmem : x ∈ Ioi (x/2) := half_lt_self hx
  refine hasDerivAt_tsum_of_isPreconnected
    (g := fun (j : ℕ) (y : ℝ) ↦ 1/(y+j)^2)
    (g' := fun (j : ℕ) (y : ℝ) ↦ -2 * (1/(y+j)^3))
    ((shifted_pow (half_pos hx) (k := 3) (by decide)).mul_left 2) isOpen_Ioi
    (convex_Ioi _).isPreconnected ?_ ?_ hmem (shifted_pow hx (by decide)) hmem
  · intro j y hy
    have hy' : 0 < y := (half_pos hx).trans hy
    have h := (((hasDerivAt_id y).add_const (j : ℝ)).pow 2).inv
      (by change (y + (j : ℝ)) ^ 2 ≠ 0; positivity)
    convert h using 1
    · funext t
      simp [one_div]
    · simp only [id_eq, Nat.cast_ofNat, Pi.pow_apply]
      field_simp
      ring
  intro j y hy
  have hy' : 0 < y := (half_pos hx).trans hy
  rw [Real.norm_eq_abs, abs_mul, abs_neg, abs_of_nonneg (by norm_num : (0:ℝ) ≤ 2),
    abs_of_nonneg (by positivity)]
  exact mul_le_mul_of_nonneg_left
    (div_le_div_of_nonneg_left zero_le_one (by positivity)
      (pow_le_pow_left₀ (by positivity) (add_le_add_left (le_of_lt hy) (j : ℝ)) _))
    (by norm_num)

theorem info_eq : info = 2 * ∑' k : ℕ, 1 / ((k:ℝ)+1)^3 := by
  rw [info, (psi_second_series one_pos).deriv, neg_mul, neg_neg]
  congr 1
  exact tsum_congr fun k ↦ by rw [add_comm (1:ℝ)]

theorem info_pos : 0 < info := by
  rw [info_eq]
  apply mul_pos (by norm_num)
  have hs : Summable (fun k : ℕ ↦ 1/((k:ℝ)+1)^3) := by
    simpa only [add_comm (1:ℝ)] using shifted_pow one_pos (k := 3) (by decide)
  exact hs.tsum_pos (fun _ ↦ by positivity) 0 (by norm_num)

end Asymptotics.GenBetaRidge
end
