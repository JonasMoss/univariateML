module

public import Asymptotics.Families.TukeyRankFloor
import all Asymptotics.Families.TukeyBoundedCap

set_option linter.style.header false

/-!
# A polynomial lower bound on the true Tukey sample densities

Removing two tails of length `n⁻²` from the uniform quantile coordinate
bounds the physical Jacobian by a power of the sample size. A union bound
controls the probability that any observation violates the density bound.

## Deviations

The exponent depends on the fixed true shape. The result covers every
shape strictly below one and needs only the common marginal law.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.TukeyLambdaRegular

variable {p : V} {k : ℕ}

theorem density_floor_quantile (hs : 0 < p 1) (hl : p 2 < 1)
    (hk : 1 + 2 * (1 - p 2) ≤ (k : ℝ)) {N : ℝ} (hn : 1 ≤ N) (hσ : 2 * p 1 ≤ N)
    {u : ℝ} (hu : u ∈ Ioo (0 : ℝ) 1) (hu₀ : (N ^ 2)⁻¹ ≤ u) (hu₁ : (N ^ 2)⁻¹ ≤ 1 - u) :
    (N ^ k)⁻¹ ≤ density (physical p u) p := by
  have hN := zero_lt_one.trans_le hn
  have hp : p ∈ wideDomain := ⟨hs, hl.le⟩
  have hpow (x : ℝ) (hx : (N ^ 2)⁻¹ ≤ x) : x^(p 2 - 1) ≤ N^(2 * (1 - p 2)) := by
    refine (rpow_le_rpow_of_nonpos (by positivity) hx (sub_nonpos.mpr hl.le)).trans_eq ?_
    rw [inv_rpow (sq_nonneg N), ← rpow_neg (sq_nonneg N), neg_sub, ← rpow_natCast_mul hN.le]
    norm_num
  have hj : p 1 * (u^(p 2 - 1) + (1 - u)^(p 2 - 1)) ≤ N ^ k := by
    calc
      _ ≤ p 1 * (N^(2 * (1 - p 2)) + N^(2 * (1 - p 2))) :=
        mul_le_mul_of_nonneg_left (add_le_add (hpow u hu₀) (hpow (1 - u) hu₁)) hs.le
      _ = 2 * p 1 * N^(2 * (1 - p 2)) := by ring
      _ ≤ N * N^(2 * (1 - p 2)) := mul_le_mul_of_nonneg_right hσ (by positivity)
      _ = N^(1 + 2 * (1 - p 2)) := by rw [rpow_add hN, rpow_one]
      _ ≤ N ^ k := by simpa only [rpow_natCast] using rpow_le_rpow_of_exponent_le hn hk
  rw [inv_le_iff_one_le_mul₀ (pow_pos hN k), mul_comm]
  exact (density_mul_jac hp hu).symm.le.trans
    (mul_le_mul_of_nonneg_right hj (density_nonneg_wide hp _))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem sample_density_failure_le (hs : 0 < p 1) (hl : p 2 < 1) (s : IIDSample P (law p))
    (hk : 1 + 2 * (1 - p 2) ≤ (k : ℝ)) {n : ℕ} (hn : 1 ≤ (n : ℝ)) (hσ : 2 * p 1 ≤ (n : ℝ)) :
    P {w | ¬ ∀ i ∈ Finset.range n, ((n : ℝ) ^ k)⁻¹ ≤ density (s.obs i w) p} ≤
      ENNReal.ofReal (2 / (n : ℝ)) := by
  have hn' := zero_lt_one.trans_le hn
  have h := sample_rank_failure_le hs hl s n (d := ((n : ℝ)^2)⁻¹) (by positivity)
  rw [show (n : ℝ) * (2 * ((n : ℝ)^2)⁻¹) = 2 / n by field_simp] at h
  apply le_trans _ h
  apply measure_mono
  intro w hw hgood
  apply hw
  intro i hi
  obtain ⟨u, hu, he, hd⟩ := hgood i hi
  rw [← he]
  exact density_floor_quantile hs hl hk hn hσ hu (le_min_iff.mp hd).1 (le_min_iff.mp hd).2

theorem sample_density_floor (hs : 0 < p 1) (hl : p 2 < 1) (s : IIDSample P (law p)) :
    ∃ k : ℕ, Tendsto (fun n : ℕ ↦
      P {w | ¬ ∀ i ∈ Finset.range n, ((n : ℝ) ^ k)⁻¹ ≤ density (s.obs i w) p}) atTop (𝓝 0) := by
  obtain ⟨k, hk⟩ := exists_nat_ge (1 + 2 * (1 - p 2))
  have hlim := ENNReal.tendsto_ofReal (tendsto_natCast_atTop_atTop.const_div_atTop (2 : ℝ))
  rw [ENNReal.ofReal_zero] at hlim
  refine ⟨k, tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
    (Eventually.of_forall fun _ ↦ bot_le) ?_⟩
  filter_upwards [tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop (1 : ℝ)),
    tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop (2 * p 1))] with n hn hσ
  exact sample_density_failure_le hs hl s hk hn hσ

end Asymptotics.TukeyLambdaRegular
