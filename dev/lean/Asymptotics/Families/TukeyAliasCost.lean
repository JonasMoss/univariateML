module

public import Asymptotics.Families.TukeyAliasHull
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Absorbing spatial gain into radius cost at the Tukey aliases

## Deviations

The upper comparison uses only a bound on displacement. A lower trial
adds a fixed small multiple of 1/n to the uniform radius. All constants
can depend on the prescribed comparison error and sample bounds.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

variable {N K a B t y s D M h r : ℝ}

abbrev power : ℝ := 3 / 4

def localShape (N s : ℝ) := √N * (1-s)

def cost (N h r : ℝ) := N * log (r/h)

theorem cost_bounds (hn : 0 < N) (hh : 1 / 2 ≤ h) (he : h ≤ r) (hr : r ≤ 2) :
    N*(r-h)/2 ≤ cost N h r ∧ cost N h r ≤ 2*N*(r-h) := by
  have hp : 0 < h := by linarith
  have hq := hp.trans_le he
  have hu := log_le_sub_one_of_pos (div_pos hq hp)
  have hl := log_le_sub_one_of_pos (div_pos hp hq)
  rw [← inv_div, log_inv, inv_div] at hl
  have hu' : log (r/h) ≤ 2*(r-h) := hu.trans (by
    rw [sub_le_iff_le_add, div_le_iff₀ hp]
    nlinarith [mul_nonneg (sub_nonneg.mpr he) (sub_nonneg.mpr hh)])
  have hl' : (r-h)/2 ≤ log (r/h) := by
    have hb : h/r - 1 ≤ -(r-h)/2 := by
      rw [sub_le_iff_le_add, div_le_iff₀ hq]
      nlinarith [mul_nonneg (sub_nonneg.mpr he) (sub_nonneg.mpr hr)]
    linarith
  unfold cost
  constructor <;>
    linarith [mul_le_mul_of_nonneg_left hu' hn.le, mul_le_mul_of_nonneg_left hl' hn.le]

def small (K B a y : ℝ) := 6 * K * B^power * y^((1:ℝ)/4) ≤ a / K

theorem small_near (hk : 1 ≤ K) (ha : 0 < a) (B : ℝ) :
    ∃ δ > 0, ∀ y ∈ Icc 0 δ, small K B a y := by
  have hc : ContinuousAt (fun y : ℝ ↦ 6 * K * B^power * y^((1:ℝ)/4)) 0 :=
    continuousAt_const.mul (continuousAt_id.rpow_const (Or.inr (by norm_num)))
  have h := hc.eventually (gt_mem_nhds (a := a/K) (by
    dsimp only
    rw [zero_rpow (by norm_num : (1:ℝ)/4 ≠ 0), mul_zero]
    exact div_pos ha (by linarith)))
  obtain ⟨d, hd, hh⟩ := Metric.eventually_nhds_iff.mp h
  refine ⟨d/2, by positivity, fun y hy ↦ (hh (y := y) ?_).le⟩
  rw [Real.dist_eq, sub_zero, abs_of_nonneg hy.1]
  linarith [hy.2]

private theorem root_control (hn : 0 < N) (hk : 1 ≤ K) (ht : 0 ≤ t)
    {v : ℝ} (hv : 0 ≤ v) :
    v * √(N*(t+K/N)) ≤ K*(v+v^2+N*t) := by
  have he : N*(t+K/N) = N*t+K := by field_simp
  have hp : 0 < K := by linarith
  have hr : √(N*(t+K/N)) ≤ √(N*t)+K := by
    rw [he, Real.sqrt_le_iff]
    refine ⟨by positivity, ?_⟩
    nlinarith [Real.sq_sqrt (mul_nonneg hn.le ht), mul_nonneg (sqrt_nonneg (N*t)) hp.le]
  have hh : v * √(N*t) ≤ v^2+N*t := by
    nlinarith [sq_nonneg (v-√(N*t)), Real.sq_sqrt (mul_nonneg hn.le ht), mul_nonneg hn.le ht]
  nlinarith only [mul_le_mul_of_nonneg_left hr hv, hh,
    mul_le_mul_of_nonneg_right hk (show 0 ≤ v^2+N*t by positivity)]

theorem spatial_cost (hn : 0 < N) (hk : 1 ≤ K) (ha : 0 < a) (hb : 0 ≤ B)
    (hs : s ∈ strip) (ht : 0 ≤ t) (hm : M ≤ N * K) (hd : 0 ≤ D)
    (hD : D ≤ B * (t + K / N)) (hc : small K B a (t + K / N)) :
    let v := localShape N s
    (2*(1-s)/s/power * D^power)*M ≤ a*(v+v^2+N*t) := by
  intro v
  have hp : 0 < K := by linarith
  have hτ := sub_nonneg.mpr hs.2
  have hv : 0 ≤ v := mul_nonneg (sqrt_nonneg _) hτ
  have hy : 0 < t+K/N := by positivity
  have hs' := strip_pos hs
  have hb' : 2*(1-s)/s/power ≤ 6*(1-s) := by
    rw [div_le_iff₀ (show 0 < power by norm_num [power]), div_le_iff₀ hs']
    unfold power
    nlinarith [hs.1, hs.2]
  have he : (B * (t + K / N))^power =
      B^power * (t+K/N)^((1:ℝ)/4) * √(t+K/N) := by
    rw [Real.mul_rpow hb hy.le, Real.sqrt_eq_rpow, mul_assoc, ← Real.rpow_add hy]
    norm_num [power]
  calc
    _ ≤ (2*(1-s)/s/power * D^power)*(N*K) := by
      apply mul_le_mul_of_nonneg_left hm
      unfold power
      positivity
    _ ≤ (6*(1-s) * (B * (t + K / N))^power)*(N*K) := by
      gcongr
    _ = (6*K*B^power*(t+K/N)^((1:ℝ)/4)) * (v * √(N*(t+K/N))) := by
      rw [he, Real.sqrt_mul hn.le]
      unfold v localShape
      linear_combination -6*K*B^power*(t+K/N)^((1:ℝ)/4)*(1-s)*√(t+K/N) * Real.sq_sqrt hn.le
    _ ≤ (a/K) * (K*(v+v^2+N*t)) :=
      mul_le_mul hc (root_control hn hk ht hv) (by positivity) (by positivity)
    _ = _ := by field_simp

end Asymptotics.TukeyLambdaRegular.Alias
end
end
