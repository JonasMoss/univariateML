module

public import Asymptotics.Families.PowbendStableKernel
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Smallness of the location shift for stable rank sums

The compensated rank mean is of order smaller than one over
the square root of the sample size by a fractional moment bound.

## Deviations

The compensation is an ordinary mean only for a finite first moment.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Stable

noncomputable section

open Boundary Heavy

variable {n : ℕ}

variable {s p : ℝ}
abbrev μ (s : ℝ) := law (s, 0)
def scaled (s : ℝ) (n k : ℕ) := rank k / scale s n
def baseline (s : ℝ) (n : ℕ) := ∫ k, centre s (scaled s n k) ∂μ s

theorem moment (hs : 1 < s) (hp : p < s - 1) :
    Integrable (fun k ↦ rank k ^ p) (μ s) := by
  let _ := prob (valid hs le_rfl)
  rw [← Measure.sum_smul_dirac (μ s)]
  apply integrable_sum_dirac (fun k ↦ measure_ne_top _ _)
  have he (k : ℕ) : (μ s {k}).toReal * ‖rank k ^ p‖ = weight (s - p, 0) k / Z (s, 0) := by
    rw [Real.norm_of_nonneg (rpow_nonneg (rank_pos k).le _)]
    change (μ s).real {k} * _ = _
    rw [rank_mass hs,weight_formula,weight_formula]
    simp only [neg_zero,zero_mul,exp_zero,mul_one,div_mul_eq_mul_div]
    rw [← rpow_add (rank_pos _),show -s + p = -(s - p) by ring]
  simp_rw [he]
  exact (summable_weight (valid (show 1 < s - p by linarith) le_rfl)).div_const _

def beta (s : ℝ) := if 2 < s then (1 : ℝ) else 3 * (s - 1) / 4

theorem beta_spec (hs : 1 < s) (hu : s < 3) :
    power s ≤ beta s ∧ beta s ≤ 1 ∧ beta s < s - 1 ∧ s - 1 < 2 * beta s := by
  unfold beta power
  split <;> refine ⟨?_,?_,?_,?_⟩ <;> linarith

theorem centre_beta (hs : 1 < s) (hu : s < 3) {x : ℝ} (hx : 0 < x) :
    ‖centre s x‖ ≤ x ^ beta s := by
  rw [Real.norm_of_nonneg (centre_le s hx.le).1]
  rcases le_total x 1 with h|h
  · refine (centre_le s hx.le).2.1.trans ?_
    exact (rpow_one x).symm.trans_le (rpow_le_rpow_of_exponent_ge hx h (beta_spec hs hu).2.1)
  exact (centre_power s hx).trans (rpow_le_rpow_of_exponent_le h (beta_spec hs hu).1)

theorem scaled_moment (hs : 1 < s) (hu : s < 3) (hn : 0 < n) :
    Integrable (fun k ↦ scaled s n k ^ beta s) (μ s) ∧
      (∫ k, scaled s n k ^ beta s ∂μ s) =
        (∫ k, rank k ^ beta s ∂μ s) / scale s n ^ beta s := by
  have he (k : ℕ) : scaled s n k ^ beta s = rank k ^ beta s / scale s n ^ beta s :=
    div_rpow (rank_pos k).le (scale_pos s hn).le _
  simp_rw [he]
  exact ⟨(moment hs (beta_spec hs hu).2.2.1).div_const _,integral_div _ _⟩

theorem scaled_pos (s : ℝ) (hn : 0 < n) (k : ℕ) : 0 < scaled s n k :=
  div_pos (rank_pos k) (scale_pos _ hn)

theorem centre_int (hs : 1 < s) (hu : s < 3) (hn : 0 < n) :
    Integrable (fun k ↦ centre s (scaled s n k)) (μ s) :=
  (scaled_moment hs hu hn).1.mono' Measurable.of_discrete.aestronglyMeasurable
    (ae_of_all _ fun k ↦ centre_beta hs hu (scaled_pos s hn k))

theorem baseline_nonneg (s : ℝ) (hn : 0 < n) : 0 ≤ baseline s n :=
  integral_nonneg fun k ↦ (centre_le _ (scaled_pos _ hn k).le).1

theorem baseline_bound (hs : 1 < s) (hu : s < 3) (hn : 0 < n) :
    baseline s n ≤ (∫ k, rank k ^ beta s ∂μ s) / scale s n ^ beta s := by
  rw [← (scaled_moment hs hu hn).2]
  exact integral_mono (centre_int hs hu hn) (scaled_moment hs hu hn).1
    (fun k ↦ (le_abs_self _).trans (centre_beta hs hu (scaled_pos s hn k)))

theorem baseline_square (hs : 1 < s) (hu : s < 3) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * baseline s n ^ 2) atTop (𝓝 0) := by
  let C := ∫ k, rank k ^ beta s ∂μ s
  have hp : 0 < 2 * beta s - (s - 1) := sub_pos.mpr (beta_spec hs hu).2.2.2
  have ht := (tendsto_const_nhds (x := C ^ 2)).div_atTop
    ((tendsto_rpow_atTop hp).comp (scale_limit hs))
  refine squeeze_zero' (.of_forall fun n ↦ by positivity) ?_ ht
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  refine (mul_le_mul_of_nonneg_left
    (pow_le_pow_left₀ (baseline_nonneg s hn) (baseline_bound hs hu hn) 2)
    (Nat.cast_nonneg n)).trans ?_
  change (n : ℝ) * (C / scale s n ^ beta s) ^ 2 ≤ C ^ 2 / scale s n ^ (2 * beta s - (s - 1))
  rw [rpow_sub (scale_pos _ hn),scale_pow hs,mul_comm 2,
    rpow_mul (scale_pos _ hn).le,rpow_ofNat,div_pow]
  exact le_of_eq (by simp only [div_div_eq_mul_div]; ring)

theorem baseline_limit (hs : 1 < s) (hu : s < 3) :
    Tendsto (baseline s) atTop (𝓝 0) := by
  have h := (baseline_square hs hu).div_atTop tendsto_natCast_atTop_atTop
  apply (show Tendsto (fun n : ℕ ↦ sqrt ((n : ℝ) * baseline s n ^ 2 / n)) atTop (𝓝 0)
    from by simpa using h.sqrt).congr'
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  rw [mul_div_cancel_left₀ _ (by positivity),sqrt_sq (baseline_nonneg s hn)]

variable {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E] [CompleteSpace E]
  [MeasurableSpace E] [BorelSpace E] [SecondCountableTopology E]

theorem mean_sum {g : ℝ → E} (hs : 1 < s)
    (hi : Integrable (fun k ↦ g (scaled s n k)) (μ s)) :
    (n : ℝ) • (∫ k, g (scaled s n k) ∂μ s) = (Z (s, 0))⁻¹ • sum s g n := by
  rw [integral_countable hi,sum,← tsum_const_smul'',← tsum_const_smul'']
  apply tsum_congr
  intro k
  rw [smul_smul,smul_smul,rank_mass hs]
  congr 1
  ring

theorem Test.mean_limit {b C : ℝ} {g : ℝ → E} (h : Test s b C g) (hs : 1 < s)
    (hi : ∀ n > 0, Integrable (fun k ↦ g (scaled s n k)) (μ s)) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) • (∫ k, g (scaled s n k) ∂μ s)) atTop
      (𝓝 ((Z (s, 0))⁻¹ • (∫ x in Ioi 0, density s g x))) := by
  apply ((h.limit hs).const_smul _).congr'
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  exact (mean_sum hs (hi n hn)).symm

end
end Asymptotics.Powbend.Stable
end
