module

public import Asymptotics.Families.PowbendHeavy
public import Asymptotics.Basic.Limit

set_option linter.style.header false

/-!
# Power-law rate for a fitted cutoff

A block of ranks comparable to the reciprocal cutoff gives a quantitative
lower bound on the Hellinger distance. This yields tightness at the
power-law scale for a fixed exponent strictly between one and three.

## Deviations

The quantitative tail bound is one-sided. It does not establish a
nondegenerate limit law.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Heavy

noncomputable section

variable {s t : ℝ}

def cost (s : ℝ) := 4 * 3 ^ s * Z (s, 0) * (64 * ((p s 0)⁻¹ + 1))

theorem cost_pos (hs : 1 < s) : 0 < cost s := by
  have hp := p_pos s 0
  have hz := Z_pos (Boundary.valid hs le_rfl)
  unfold cost
  positivity

theorem pmass_formula (hs : 1 < s) (k : ℕ) :
    p s k = (rank k)⁻¹ ^ s / Z (s, 0) := by
  rw [p, logMass, exp_sub, exp_log (Z_pos (Boundary.valid hs le_rfl))]
  change weight (s, 0) k / _ = _
  simp [weight_formula, rpow_neg_eq_inv_rpow]

theorem polynomial (hs : 1 < s) (ht : 0 < t) (ht' : t ≤ 1 / 2) :
    t ^ (s-1) / cost s ≤ 1 - A s t := by
  let N := ⌊1/t⌋₊
  let K := (Finset.range (N+1)).image (N+·)
  have hN : (N:ℝ) ≤ 1/t := Nat.floor_le (by positivity)
  have hN' : 1/t ≤ (N:ℝ)+1 := (Nat.lt_floor_add_one _).le
  have hc : 1/t ≤ (K.card:ℝ) := by
    rw [show K.card = N + 1 by
      unfold K
      rw [Finset.card_image_of_injective _ (add_right_injective N), Finset.card_range]]
    simpa using hN'
  have hK (k : ℕ) (hk : k ∈ K) : 1/2 ≤ t * k ∧ t * k ≤ 2 := by
    obtain ⟨j, hj, rfl⟩ := Finset.mem_image.mp hk
    have hj' : (j:ℝ) ≤ N := by exact_mod_cast Nat.le_of_lt_succ (Finset.mem_range.mp hj)
    rw [Nat.cast_add, mul_add]
    have h1 := (le_div_iff₀ ht).mp hN
    have h2 := (div_le_iff₀ ht).mp hN'
    constructor <;> linarith [mul_le_mul_of_nonneg_left hj' ht.le,
      mul_nonneg ht.le (Nat.cast_nonneg (α := ℝ) j)]
  have hz := Z_pos (Boundary.valid hs le_rfl)
  let b := (t/3) ^ s / Z (s, 0) * (1/2:ℝ)^2
  have hb : 0 < b := by unfold b; positivity
  have hsum : 1/t * b ≤ t ^ 2 * ∑ k ∈ K, moment s k := by
    refine (mul_le_mul_of_nonneg_right hc hb.le).trans ?_
    rw [Finset.mul_sum, ← nsmul_eq_mul, ← Finset.sum_const]
    refine Finset.sum_le_sum fun k hk ↦ ?_
    have hk' := hK k hk
    have hk'' : t/3 ≤ (rank k)⁻¹ := by
      rw [← one_div (rank k), le_div_iff₀ (rank_pos k), rank, Nat.cast_add, Nat.cast_one]
      linarith [hk'.2]
    have hm : (t/3)^s / Z (s, 0) ≤ p s k := by
      rw [pmass_formula hs]
      exact div_le_div_of_nonneg_right (rpow_le_rpow (by positivity) hk'' (by linarith)) hz.le
    refine (mul_le_mul hm (pow_le_pow_left₀ (by norm_num) hk'.1 2) (sq_nonneg _)
      (p_pos _ _).le).trans_eq ?_
    rw [moment]
    ring
  have h := hsum.trans (truncated hs ht.le K (fun k hk ↦ (hK k hk).2))
  rw [div_le_iff₀ (cost_pos hs), cost]
  rw [mul_comm (1-A s t), mul_assoc (4 * 3 ^ s * Z (s, 0))]
  refine le_trans ?_ (mul_le_mul_of_nonneg_left h (by positivity))
  unfold b
  rw [rpow_sub_one ht.ne', div_rpow ht.le (by norm_num)]
  apply le_of_eq
  field_simp
  ring

open Boundary

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def scale (s : ℝ) (n : ℕ) := (n:ℝ)^((s-1)⁻¹)

theorem scale_limit (hs : 1 < s) : Tendsto (scale s) atTop atTop :=
  (tendsto_rpow_atTop (inv_pos.mpr (sub_pos.mpr hs))).comp tendsto_natCast_atTop_atTop

theorem scale_pow (hs : 1 < s) (n : ℕ) : (scale s n)^(s-1) = (n:ℝ) := by
  rw [scale, ← rpow_mul (Nat.cast_nonneg _), inv_mul_cancel₀ (sub_pos.mpr hs).ne', rpow_one]

theorem threshold_scaled (sample : IIDSample P (law (s, 0))) (hs : 1 < s)
    {R u : ℝ} (hR : 0 < R) (hsc : 0 < u) {n : ℕ} (hn : 0 < n) :
    P {ω | R < ‖u * estimate s (data sample n ω)‖} ≤
      ENNReal.ofReal (exp (-(n:ℝ) * (1 - A s (R / u)))) := by
  refine le_trans (measure_mono ?_) (tail_bound sample hs (div_pos hR hsc) hn)
  intro ω hω
  have h : 0 ≤ estimate s (data sample n ω) := by
    unfold estimate
    split
    · rename_i h
      exact h.choose_spec.1
    · exact le_rfl
  change R < ‖u * estimate s (data sample n ω)‖ at hω
  rw [Real.norm_of_nonneg (mul_nonneg hsc.le h)] at hω
  exact (div_le_iff₀ hsc).mpr (by rw [mul_comm]; exact hω.le)

theorem scaled_tail (sample : IIDSample P (law (s, 0))) (hs : 1 < s)
    {R : ℝ} (hR : 0 < R) :
    ∀ᶠ n in atTop, P {ω | R < ‖scale s n * estimate s (data sample n ω)‖} ≤
      ENNReal.ofReal (exp (-(R^(s-1) / cost s))) := by
  have hl : Tendsto (fun n ↦ R / scale s n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (scale_limit hs)
  filter_upwards [eventually_gt_atTop (0:ℕ), hl.eventually (Iic_mem_nhds (by norm_num :
    (0:ℝ) < 1/2))] with n hn hr
  have hsc : 0 < scale s n := by unfold scale; positivity
  have ht := div_pos hR hsc
  refine (threshold_scaled sample hs hR hsc hn).trans ?_
  refine ENNReal.ofReal_le_ofReal (exp_le_exp.mpr ?_)
  · rw [neg_mul, neg_le_neg_iff]
    have h := mul_le_mul_of_nonneg_left (polynomial hs ht hr) (Nat.cast_nonneg n)
    rw [div_rpow hR.le hsc.le, scale_pow hs] at h
    refine le_trans (le_of_eq ?_) h
    rw [← mul_div_assoc, mul_div_cancel₀ _ (by positivity : (n:ℝ) ≠ 0)]

/-- The held-exponent MLE is tight at the scale n^(1/(s−1)). The rate
improves on root n whenever the exponent is strictly below three. -/
theorem power_rate (sample : IIDSample P (law (s, 0))) (hs : 1 < s) :
    BoundedInProbability P
      (fun n ω ↦ scale s n * estimate s (data sample n ω)) := by
  intro η hη
  have ht : Tendsto (fun R : ℝ ↦ ENNReal.ofReal (exp (-(R^(s-1) / cost s)))) atTop
      (𝓝 0) := by
    have h := (tendsto_rpow_atTop (sub_pos.mpr hs)).atTop_div_const (cost_pos hs)
    simpa using ENNReal.tendsto_ofReal (tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp h))
  obtain ⟨R, hR, h⟩ := ((eventually_gt_atTop (0:ℝ)).and
    (ht.eventually (Iio_mem_nhds hη))).exists
  exact ⟨R, hR.le, (scaled_tail sample hs hR).mono fun _ hr ↦ lt_of_le_of_lt hr h⟩

end
end Asymptotics.Powbend.Heavy

end
