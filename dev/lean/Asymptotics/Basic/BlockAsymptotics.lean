module

public import Asymptotics.Basic.BlockPacking
public import Asymptotics.Basic.GaussianArcLimit
import Mathlib.Analysis.SpecialFunctions.Trigonometric.Deriv

set_option linter.style.header false

/-! # Leading terms of the Gaussian block bounds

For the upper bound an angular padding of order the inverse square
root of the level makes the outer radial tail negligible. For the
lower bound a mesh of order the inverse square of the level preserves
the excursion constant on the retained part of each block.

## Deviations

These limits handle the sums of individual arc bounds. Joint excursions
between separated blocks need a separate estimate.
-/

@[expose] public section
open Real Set Filter Topology Asymptotics.GaussianPolar
namespace Asymptotics.BlockPacking
noncomputable section

variable {u B : ℕ → ℝ} {d : ℝ}

theorem count_ratio (hb : Tendsto B atTop atTop) (hd : 0 < d) :
    Tendsto (fun n ↦ (count (B n) d : ℝ) / B n) atTop (𝓝 (1 / d)) := by
  refine ((tendsto_nat_floor_mul_div_atTop (show 0 ≤ 1 / d by positivity)).comp hb).congr ?_
  intro n
  simp only [Function.comp_apply, count, div_mul_eq_mul_div, one_mul]

private theorem padding_tail (hu : Tendsto u atTop atTop) :
    Tendsto (fun n ↦ exp (u n ^ 2 / 2) *
      exp (-((u n / cos (1 / sqrt (u n))) ^ 2) / 2)) atTop (𝓝 0) := by
  have h := tendsto_sqrt_atTop.comp hu
  have hm : Tendsto (fun n ↦ 1 / sqrt (u n)) atTop (𝓝[≠] 0) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨h.const_div_atTop 1, ?_⟩
    filter_upwards [hu.eventually (eventually_gt_atTop 0)] with n hn
    exact (show 0 < 1 / sqrt (u n) by positivity).ne'
  have hs : Tendsto (fun n ↦ u n * sin (1 / sqrt (u n))) atTop atTop := by
    refine (h.atTop_mul_pos one_pos (tendsto_sin_div_nhdsNE_zero.comp hm)).congr' ?_
    filter_upwards [hu.eventually (eventually_gt_atTop 0)] with n hn
    simp only [Function.comp_apply, div_one, div_div_eq_mul_div]
    ring_nf
    rw [sq_sqrt hn.le, mul_comm]
  have hc : Tendsto (fun n ↦ cos (1 / sqrt (u n))) atTop (𝓝 1) := by
    simpa [Function.comp_def] using
      (continuous_cos.tendsto 0).comp (tendsto_nhdsWithin_iff.mp hm).1
  have hf := ((hc.pow 2).const_mul 2).inv₀ (by norm_num)
  have ht := ((tendsto_pow_atTop (by decide : 2 ≠ 0)).comp hs).atTop_mul_pos
    (by norm_num : (0 : ℝ) < (2 * 1 ^ 2)⁻¹) hf
  refine (tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp ht)).congr' ?_
  filter_upwards [hc.eventually (lt_mem_nhds one_pos)] with n hn
  rw [tail_shift _ _ hn]
  simp only [Function.comp_apply, div_eq_mul_inv, neg_mul]

theorem block_upper (hu : Tendsto u atTop atTop) (hb : Tendsto B atTop atTop)
    (hd : 0 < d) (q : ℝ) :
    Tendsto (fun n ↦ exp (u n ^ 2 / 2) / B n * ((↑(count (B n) d + 1) : ℝ) *
      ((q * d + 2 / sqrt (u n)) / (2 * π) * exp (-(u n ^ 2) / 2) +
        exp (-((u n / cos (1 / sqrt (u n))) ^ 2) / 2)))) atTop (𝓝 (q / (2 * π))) := by
  have hn := (count_ratio hb hd).add (hb.const_div_atTop 1)
  have ha := (((tendsto_sqrt_atTop.comp hu).const_div_atTop 2).const_add
    (q * d)).div_const (2 * π)
  have ht := hn.mul (ha.add (padding_tail hu))
  rw [add_zero, add_zero, add_zero,
    show 1 / d * (q * d / (2 * π)) = q / (2 * π) by field_simp] at ht
  refine ht.congr fun n ↦ ?_
  simp only [Function.comp_apply, Nat.cast_add, Nat.cast_one, neg_div, exp_neg]
  field_simp

theorem block_main (hu : Tendsto u atTop atTop) (hb : Tendsto B atTop atTop)
    (hd : 0 < d) (p g : ℝ) :
    Tendsto (fun n ↦ exp (u n ^ 2 / 2) / B n * ((count (B n) d : ℝ) *
      (p * (d - g) / (2 * π) * exp (-((u n / cos (p * (4 * (1 / (u n) ^ 2)))) ^ 2) / 2))))
      atTop (𝓝 (p * (d - g) / (2 * π * d))) := by
  have hh : Tendsto (fun n ↦ p * (4 * (1 / (u n) ^ 2))) atTop (𝓝 0) := by
    simpa using ((((tendsto_pow_atTop (by decide : 2 ≠ 0)).comp hu).const_div_atTop
      1).const_mul 4).const_mul p
  have hm : Tendsto (fun n ↦ u n * (p * (4 * (1 / (u n) ^ 2)))) atTop (𝓝 0) := by
    refine (hu.const_div_atTop (p * 4)).congr' ?_
    filter_upwards [hu.eventually (eventually_gt_atTop 0)] with n hn
    field_simp
  have ht := (count_ratio hb hd).mul ((mesh_tail hh hm).const_mul (p * (d - g) / (2 * π)))
  rw [mul_one, show 1 / d * (p * (d - g) / (2 * π)) = p * (d - g) / (2 * π * d) by ring] at ht
  refine ht.congr fun n ↦ ?_
  ring

end
end Asymptotics.BlockPacking
end
