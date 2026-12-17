module

public import Asymptotics.Families.SgedScalarLaw
public import Asymptotics.Families.SgedSlow

set_option linter.style.header false

/-! # Positive probability of a hard SGED edge

Control all partial sums of exponential spacings beyond the first
arrival. A geometric lower bound for the resulting shot sum applies
at every positive temperature. It makes zero the strict winner.

## Deviations

This is the probability in the limiting scalar experiment.
-/

@[expose] public section
open Real Set MeasureTheory ProbabilityTheory
namespace Asymptotics.SgedScalar
open Twopiece4UniformSoftmin Twopiece4GedGlobalPoisson
open Twopiece4GedPathLaw (headTail gap_eq tail_good raw_positive)

private theorem shot {x : ℕ → ℝ} (hx : ∀ j, 0 < x j) (hw : (headTail x).1 ∈ goodTail)
    (hs : ∀ n : ℕ, ∑ i ∈ Finset.range n, x (i+1) ≤ (4/3 : ℝ) * n)
    {t : ℝ} (ht : 0 < t) :
    3/4*t ≤ 1 + tail (fun i ↦ x 0 + x 1 + offset (headTail x).1 i) (x 0) t := by
  let q := exp (-(4/3 : ℝ)/t)
  have hq : 0 < q := exp_pos _
  have hq' : q < 1 := exp_lt_one_iff.mpr (div_neg_of_neg_of_pos (by norm_num) ht)
  have he : Summable (fun i ↦ exp ((x 0 - (x 0 + x 1 + offset (headTail x).1 i))/t)) := by
    convert (offset_summable hw ht).mul_left (exp (-x 1/t)) using 1
    ext i
    rw [← exp_add]
    congr 1
    ring
  have hgeom := (summable_geometric_of_lt_one hq.le hq').mul_left q
  have hb := hgeom.tsum_le_tsum (fun i ↦ by
    simp only [q, ← exp_nat_mul, ← exp_add]
    apply exp_le_exp.mpr
    have hi : Twopiece4GedRaceConvergence.gap x i ≤ (4/3 : ℝ) * (i+1 : ℕ) := hs (i+1)
    rw [gap_eq x hx, Nat.cast_add, Nat.cast_one] at hi
    field_simp
    linarith only [hi]) he
  rw [tsum_mul_left,tsum_geometric_of_lt_one hq.le hq', ← div_eq_mul_inv] at hb
  unfold tail
  simp only [ite_eq_right ht.ne']
  apply le_trans _ (add_le_add_right hb 1)
  have hd : 0 < 1-q := sub_pos.mpr hq'
  have hbound : 1-q ≤ (4/3 : ℝ)/t := by
    have h := add_one_le_exp (-(4/3 : ℝ)/t)
    unfold q
    rw [neg_div] at h ⊢
    linarith only [h]
  rw [show 1+q/(1-q) = 1/(1-q) by field_simp; ring, le_div_iff₀ hd]
  apply (mul_le_mul_of_nonneg_left hbound (by positivity : 0 ≤ 3/4*t)).trans_eq
  field_simp

theorem strict_hard {x : ℕ → ℝ} (hx : ∀ j, 0 < x j) (hw : (headTail x).1 ∈ goodTail)
    (hs : ∀ n : ℕ, ∑ i ∈ Finset.range n, x (i+1) ≤ (4/3 : ℝ) * n)
    {t : ℝ} (ht : 0 < t) :
    globalProfile (headTail x) t < globalProfile (headTail x) 0 := by
  have hgap : eulerMascheroniConstant-1 < log (3/4 : ℝ) := by
    have h := log_lt_sub_one_of_pos (by norm_num : 0 < (4/3 : ℝ))
      (by norm_num : (4/3 : ℝ) ≠ 1)
    rw [show (3/4 : ℝ) = (4/3)⁻¹ by norm_num, log_inv]
    linarith only [h, eulerMascheroniConstant_lt_two_thirds]
  have hl := log_le_log (by positivity) (shot hx hw hs ht)
  rw [log_mul (by norm_num : (3/4 : ℝ) ≠ 0) ht.ne'] at hl
  rw [globalProfile,globalProfile,edgeProfile_zero,edgeProfile]
  change x 0 + (eulerMascheroniConstant-1)*t + t*log t -
      t * log (1 + tail (fun i ↦ x 0 + x 1 + offset (headTail x).1 i) (x 0) t) < x 0
  linarith only [mul_lt_mul_of_pos_left ((add_lt_add_left hgap (log t)).trans_le hl) ht]

theorem positive_of_slow
    (hs : 0 < stdExpSpace {x | ∀ n : ℕ, ∑ i ∈ Finset.range n, x (i+1) ≤ (4/3 : ℝ) * n}) :
    0 < (stdExpSpace.map choose) {0} := by
  rw [Measure.map_apply choose_measurable (measurableSet_singleton _)]
  refine hs.trans_le (measure_mono_ae ?_)
  filter_upwards [raw_positive, tail_good, choose_spec] with x hx hw hc h
  change choose x = 0
  by_contra h'
  have hpos := hc.1.lt_of_ne (Ne.symm h')
  exact (strict_hard hx hw h hpos).not_ge (hc.2.1 (show (0 : ℝ) ∈ Ici 0 from le_rfl))

theorem hard_positive : 0 < (stdExpSpace.map choose) {0} :=
  positive_of_slow (SgedSlow.tail_positive (by norm_num))

theorem hard_pos (b : Bool) : 0 < BhattRace.law {w | winner w b = 0} := by
  have h := hard_positive
  rw [← winner_law b, Measure.map_apply (winner_measurable b) (measurableSet_singleton _)] at h
  exact h

end Asymptotics.SgedScalar
