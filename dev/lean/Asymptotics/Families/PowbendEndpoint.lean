module

public import Asymptotics.Families.PowbendJointScale
import Mathlib.MeasureTheory.Integral.Bochner.SumMeasure

set_option linter.style.header false

/-!
# Rank totals at the endpoint exponent two

A telescoping inequality gives the lower bound 1/(q−2) for the numerator
of the rank mean at a fitted zeta exponent q above two. At truth two, the
three-quarter rank moment is finite. The strong law for this moment shows
the rank total divided by n times the square root of n vanishes.

## Deviations

The sample statement concerns true exponent two and true cutoff zero.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Singular

noncomputable section

variable {s t q β : ℝ} {n : ℕ}

open Boundary

theorem zeta_lower (hq : 2 < q) : 1 ≤ (q-2) * Z (q-1, 0) := by
  have hpos := sub_pos.mpr hq
  have hstep (k : ℕ) :
      weight (q-2, 0) k - weight (q-2, 0) (k+1) ≤ (q-2) * weight (q-1, 0) k := by
    have hw : weight (q-2, 0) (k+1) =
        weight (q-2, 0) k * exp (-(q-2) * UnivariateML.Powbend.slope k) := by
      rw [weight, weight, ← exp_add, step]
      congr 1
      dsimp
      ring
    have hr := rank_pos k
    have hb := mul_le_mul_of_nonneg_left (slope_le k) hpos.le
    have hd : 1 - exp (-(q-2) * UnivariateML.Powbend.slope k) ≤ (q-2) * (1 / rank k) := by
      linarith [add_one_le_exp (-(q-2) * UnivariateML.Powbend.slope k)]
    rw [hw, ← mul_one (weight (q-2, 0) k), mul_assoc, one_mul, ← mul_sub]
    refine (mul_le_mul_of_nonneg_left hd (weight_pos _ _).le).trans_eq ?_
    rw [show q-2 = q-1-1 by ring, lower_power]
    field_simp
  have hl (N : ℕ) : 1 - weight (q-2, 0) N ≤ (q-2) * Z (q-1, 0) := by
    have h := Finset.sum_le_sum (s := Finset.range N) (fun k _ ↦ hstep k)
    rw [Finset.sum_range_sub' (weight (q-2, 0)), ← Finset.mul_sum,
      show weight (q-2, 0) 0 = 1 by simp [weight, potential, rank]] at h
    exact h.trans (mul_le_mul_of_nonneg_left
      ((summable_weight (valid (show 1 < q-1 by linarith) le_rfl)).sum_le_tsum _
        (fun k _ ↦ (weight_pos _ k).le)) hpos.le)
  have hlim : Tendsto (weight (q-2, 0)) atTop (𝓝 0) := by
    have hr : Tendsto rank atTop atTop :=
      tendsto_natCast_atTop_atTop.comp (tendsto_add_atTop_nat 1)
    refine ((tendsto_rpow_neg_atTop hpos).comp hr).congr fun k ↦ ?_
    simp [weight_formula]
  simpa using le_of_tendsto (hlim.const_sub 1) (Eventually.of_forall hl)

theorem contact_lower (hq : 2 < q) (x : Fin n → ℕ)
    (hm : IsMaxOn (objective q x) (Ici 0) 0) :
    (n:ℝ) ≤ (q-2) * Boundary.total x * Z (2, 0) := by
  have hp := sub_pos.mpr hq
  have hz := Z_pos (valid (show 1 < q by linarith) le_rfl)
  have h := contact hq x hm
  rw [mean, ← mul_div_assoc, div_le_iff₀ hz] at h
  have hl : Z (q, 0) ≤ Z (2, 0) :=
    (summable_weight (valid (show 1 < q by linarith) le_rfl)).tsum_le_tsum
      (wt_le hq.le le_rfl) (summable_weight (valid (by norm_num) le_rfl))
  have ht : 0 ≤ Boundary.total x := Finset.sum_nonneg fun _ _ ↦ (rank_pos _).le
  linarith only [mul_le_mul_of_nonneg_left (zeta_lower hq) (Nat.cast_nonneg (α := ℝ) n),
    mul_le_mul_of_nonneg_left h hp.le,
    mul_le_mul_of_nonneg_left hl (mul_nonneg hp.le ht)]

def fractional (k : ℕ) := rank k ^ (3/4:ℝ)

theorem fractional_pos (k : ℕ) : 0 < fractional k := rpow_pos_of_pos (rank_pos k) _

theorem fractional_integrable : Integrable fractional (law (2, 0)) := by
  let _ := prob (valid (by norm_num : (1:ℝ)<2) le_rfl)
  rw [← Measure.sum_smul_dirac (law (2, 0))]
  apply integrable_sum_dirac (fun i ↦ measure_ne_top _ _)
  have he (k : ℕ) : ((law (2, 0)) {k}).toReal * ‖fractional k‖ =
      weight (2-3/4, 0) k / Z (2, 0) := by
    change (law (2, 0)).real {k} * _ = _
    rw [rank_mass (by norm_num), Real.norm_of_nonneg (fractional_pos _).le,
      div_mul_eq_mul_div, fractional, wt_rpow]
  simp_rw [he]
  exact (summable_weight (valid (by norm_num : (1:ℝ)<2-3/4) le_rfl)).div_const _

theorem fractional_bound (x : Fin n → ℕ) :
    Boundary.total x ≤ (∑ i, fractional (x i)) ^ (4/3:ℝ) := by
  let U := ∑ i, fractional (x i)
  have hu : 0 ≤ U := Finset.sum_nonneg fun _ _ ↦ (fractional_pos _).le
  have h (i : Fin n) : rank (x i) ≤ fractional (x i) * U ^ (1/3:ℝ) := by
    have he : fractional (x i) * fractional (x i) ^ (1/3:ℝ) = rank (x i) := by
      rw [fractional, ← rpow_mul (rank_pos _).le, ← rpow_add (rank_pos _)]
      norm_num
    have hl : fractional (x i) ≤ U := Finset.single_le_sum
      (f := fun j ↦ fractional (x j)) (fun _ _ ↦ (fractional_pos _).le) (Finset.mem_univ i)
    exact he.ge.trans (mul_le_mul_of_nonneg_left
      (rpow_le_rpow (fractional_pos _).le hl (by norm_num)) (fractional_pos _).le)
  refine (Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦ h i)).trans_eq ?_
  rw [← Finset.sum_mul]
  change U * U ^ (1/3:ℝ) = U ^ (4/3:ℝ)
  rw [show (4/3:ℝ) = 1 + 1/3 by norm_num, rpow_add_of_nonneg hu (by norm_num)
    (by norm_num), rpow_one]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem small_rank (sample : IIDSample P (law (2, 0))) :
    ∀ᵐ ω ∂P, Tendsto (fun n : ℕ ↦ Boundary.total (data sample n ω) /
      ((n:ℝ) * sqrt (n:ℝ))) atTop (𝓝 0) := by
  filter_upwards [sample.empiricalMean_tendsto_ae Measurable.of_discrete
    fractional_integrable] with ω hw
  have h := (hw.rpow_const (p := (4/3:ℝ)) (Or.inr (by norm_num))).mul
    ((tendsto_rpow_neg_atTop (by norm_num : (0:ℝ)<1/6)).comp tendsto_natCast_atTop_atTop)
  rw [mul_zero] at h
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (Eventually.of_forall fun _ ↦ div_nonneg
      (Finset.sum_nonneg fun _ _ ↦ (rank_pos _).le) (by positivity)) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  have hn' : 0 < (n:ℝ) := by positivity
  refine (div_le_div_of_nonneg_right (fractional_bound _) (by positivity)).trans_eq ?_
  simp only [empiricalMean, smul_eq_mul, Function.comp_apply, data]
  rw [← Fin.sum_univ_eq_sum_range]
  have hu : 0 ≤ ∑ i : Fin n, fractional (sample.obs i ω) :=
    Finset.sum_nonneg fun _ _ ↦ (fractional_pos _).le
  rw [mul_rpow (inv_nonneg.mpr hn'.le) hu, inv_rpow hn'.le, sqrt_eq_rpow]
  have he : (n:ℝ) ^ (4/3:ℝ) * (n:ℝ) ^ (1/6:ℝ) = (n:ℝ) * (n:ℝ) ^ (1/2:ℝ) := by
    rw [← rpow_add hn', show (4/3:ℝ) + 1/6 = 1 + 1/2 by norm_num,
      rpow_add hn', rpow_one]
  rw [← he, rpow_neg hn'.le]
  field_simp

end
end Asymptotics.Powbend.Singular

end
