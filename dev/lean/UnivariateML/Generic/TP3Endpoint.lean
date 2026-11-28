module

public import Mathlib.Analysis.Convex.SpecificFunctions.Basic
public import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
public import Mathlib.Analysis.SpecialFunctions.Log.Deriv

/-! Convex two-endpoint optimization and its large-shape limit. -/

@[expose] public section

namespace UnivariateML.TP3Endpoint

open Set Filter Real
open scoped Topology

/-- Normalized distances to the two endpoint atoms that minimize their
weighted power loss. The second distance is obtained by swapping counts. -/
noncomputable def distance (k l t : ℝ) : ℝ :=
  2 / (1 + exp ((log k - log l) * (t / (1 - t))))

private theorem distance_pos (k l t : ℝ) : 0 < distance k l t := by
  unfold distance
  positivity

theorem distance_sum (k l t : ℝ) : distance k l t + distance l k t = 2 := by
  unfold distance
  rw [show (log l - log k) * (t / (1 - t)) = -((log k - log l) * (t / (1 - t))) by ring,
    exp_neg]
  generalize hq : exp ((log k - log l) * (t / (1 - t))) = q
  have hq₀ : 0 < q := hq ▸ exp_pos _
  field_simp
  ring

/-- The two extreme counts give a sharp lower bound on the loss.
The formula also applies when the input distances sum to more than two. -/
theorem loss_ge {k l t a b : ℝ} (hk : 0 < k) (hl : 0 < l) (ht : t ∈ Ioo (0 : ℝ) 1)
    (ha : 0 ≤ a) (hb : 0 ≤ b) (hs : 2 ≤ a + b) :
    k * (distance k l t) ^ (1 / t) + l * (distance l k t) ^ (1 / t) ≤
      k * a ^ (1 / t) + l * b ^ (1 / t) := by
  let u := distance k l t
  let v := distance l k t
  let p := 1 / t
  have hu : 0 < u := distance_pos _ _ _
  have hv : 0 < v := distance_pos _ _ _
  have huv : u + v = 2 := distance_sum _ _ _
  have hp : 1 ≤ p := (le_div_iff₀ ht.1).2 (by simpa using ht.2.le)
  have hratio : v / u = exp ((log k - log l) * (t / (1 - t))) := by
    dsimp [v, u, distance]
    rw [show (log l - log k) * (t / (1 - t)) =
      -((log k - log l) * (t / (1 - t))) by ring, exp_neg]
    generalize hq : exp ((log k - log l) * (t / (1 - t))) = q
    have hq₀ : 0 < q := hq ▸ exp_pos _
    field_simp
    ring
  have hweight : k * u ^ (p - 1) = l * v ^ (p - 1) := by
    have hlog : log v - log u = (log k - log l) * (t / (1 - t)) := by
      rw [← log_div hv.ne' hu.ne', hratio, log_exp]
    rw [← exp_log hk, ← exp_log hl, rpow_def_of_pos hu, rpow_def_of_pos hv,
      ← exp_add, ← exp_add]
    congr 1
    have he : (t / (1 - t)) * (p - 1) = 1 := by
      dsimp [p]
      field_simp [ht.1.ne', (sub_pos.mpr ht.2).ne']
    linear_combination -(p - 1) * hlog - (log k - log l) * he
  have hvex := (convexOn_rpow hp).2
  have hj := hvex
    (show a / u ∈ Ici (0 : ℝ) from div_nonneg ha hu.le)
    (show b / v ∈ Ici (0 : ℝ) from div_nonneg hb hv.le)
    (a := (u / 2)) (b := (v / 2)) (by positivity) (by positivity)
    (by linarith : u / 2 + v / 2 = 1)
  simp only [smul_eq_mul] at hj
  have hc : u / 2 * (a / u) + v / 2 * (b / v) = (a + b) / 2 := by
    field_simp [hu.ne', hv.ne']
  rw [hc] at hj
  have hj₀ : (1 : ℝ) ^ p ≤ ((a + b) / 2) ^ p :=
    rpow_le_rpow (by norm_num) (by linarith) (by linarith)
  have hj' : 1 ≤ u / 2 * (a / u) ^ p + v / 2 * (b / v) ^ p := by
    rw [one_rpow] at hj₀
    exact hj₀.trans hj
  let M := k * u ^ (p - 1)
  have hM : 0 < M := mul_pos hk (rpow_pos_of_pos hu _)
  have hku : M * u = k * u ^ p := by
    dsimp [M]
    rw [rpow_sub_one hu.ne']
    field_simp [hu.ne']
  have hlv : M * v = l * v ^ p := by
    dsimp [M]
    rw [hweight, rpow_sub_one hv.ne']
    field_simp [hv.ne']
  change k * u ^ p + l * v ^ p ≤ k * a ^ p + l * b ^ p
  calc
    _ = 2 * M := by rw [← hku, ← hlv, ← mul_add, huv, mul_comm]
    _ ≤ (2 * M) * (u / 2 * (a / u) ^ p + v / 2 * (b / v) ^ p) := by
      simpa only [mul_one] using mul_le_mul_of_nonneg_left hj' (by positivity)
    _ = _ := by
      rw [mul_add, div_rpow ha hu.le, div_rpow hb hv.le]
      calc
        _ = (M * u) * (a ^ p / u ^ p) + (M * v) * (b ^ p / v ^ p) := by ring
        _ = _ := by
          rw [hku, hlv]
          field_simp [(rpow_pos_of_pos hu p).ne', (rpow_pos_of_pos hv p).ne']

private theorem distance_deriv (k l : ℝ) :
    HasDerivAt (distance k l) ((log l - log k) / 2) 0 := by
  have ht : HasDerivAt (fun t : ℝ ↦ t / (1 - t)) 1 0 := by
    convert (hasDerivAt_id (0 : ℝ)).div
      ((hasDerivAt_const 0 (1 : ℝ)).sub (hasDerivAt_id 0)) (by norm_num) using 1
    · rfl
    · norm_num [id]
  have he := ((ht.const_mul (log k - log l)).exp.const_add 1)
  have hd := (hasDerivAt_const (0 : ℝ) (2 : ℝ)).div he (by norm_num)
  convert hd using 1
  · rfl
  · norm_num
    ring

/-- At large shape, the rescaled optimal endpoint powers converge to
the corresponding square roots of the ratio of endpoint counts. -/
theorem power_limit (k l : ℝ) :
    Tendsto (fun t ↦ (distance k l t) ^ (1 / t)) (𝓝[>] 0)
      (𝓝 (exp ((log l - log k) / 2))) := by
  have h₀ : distance k l 0 = 1 := by norm_num [distance]
  have hd := (distance_deriv k l).log (by rw [h₀]; norm_num)
  rw [h₀, div_one] at hd
  have hs := hd.tendsto_slope_zero_right
  simp only [zero_add, h₀, log_one, sub_zero, smul_eq_mul] at hs
  have he := continuous_exp.continuousAt.tendsto.comp hs
  apply he.congr'
  filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with t ht
  rw [Function.comp_def, rpow_def_of_pos (distance_pos k l t)]
  simp only [one_div]
  rw [mul_comm]

end UnivariateML.TP3Endpoint

end
