module

public import Asymptotics.Families.EdgeFitFamilies

set_option linter.style.header false

/-! # Positive probability of a positive-width winner

A trial with join at the second arrival pays just the first penalty.
Taking its width equal to the interarrival gap divided by t gives an
explicit exponential lower bound for every t greater than one.

## Deviations

The comparison supplies a sufficient condition. It need not characterize
all positive-width wins. The probability bound uses outer measure and
requires only almost sure membership of the selected trial in the winners.
-/

public section

open MeasureTheory ProbabilityTheory Set Real
namespace Asymptotics.ThinEdge

variable {L : ℝ → ℝ → ℝ} {c v : ℝ} {a : (ℕ → ℝ) → Option (ℝ × ℝ)}

theorem Family.soft_of_gap (h : Family L c v) {w : ℕ → ℝ} (hm : Monotone (clock w))
    {t : ℝ} (ht : 1 < t) (hg : t * L v t / (t - 1) < w 1)
    {i : Option (ℝ × ℝ)} (hi : i ∈ winners (L v) (clock w)) : 0 < edgeWidth i := by
  cases i with
  | some p => exact hi.1 p rfl
  | none =>
    have ht' : 0 < t := one_pos.trans ht
    have hl := (h.zero v h.shape).ge.trans (h.mono v h.shape le_rfl ht'.le ht'.le)
    have hd := sub_pos.mpr ht
    have hw : 0 < w 1 := lt_of_le_of_lt (by positivity) hg
    have ha := div_pos hw ht'
    have he : clock w 1 = clock w 0 + w 1 := Finset.sum_range_succ w 1
    have hpen : (∑' j, L v (max ((clock w 1 - clock w j) / (w 1 / t)) 0)) = L v t := by
      rw [tsum_eq_single 0]
      · rw [he, add_sub_cancel_left, div_div_eq_mul_div, mul_div_cancel_left₀ _ hw.ne',
          max_eq_left ht'.le]
      intro j hj
      rw [max_eq_right (div_nonpos_of_nonpos_of_nonneg
        (sub_nonpos.mpr (hm (Nat.one_le_iff_ne_zero.mpr hj))) ha.le), h.zero v h.shape]
    have htrial : some (clock w 1, w 1 / t) ∈ feasible := by simp [feasible, ha]
    have hcmp := hi.2 htrial
    change criterion (L v) (clock w) (some (clock w 1, w 1 / t)) ≤
      criterion (L v) (clock w) none at hcmp
    rw [criterion, criterion, hpen, he] at hcmp
    have hx : w 1 / t < w 1 - L v t := (div_lt_iff₀ ht').mpr (by
      linarith only [(div_lt_iff₀ hd).mp hg])
    linarith

theorem Family.soft_probability_bound (h : Family L c v)
    (hw : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w)) {t : ℝ} (ht : 1 < t) :
    ENNReal.ofReal (exp (-(t * L v t / (t - 1)))) ≤ spacingLaw {w | 0 < edgeWidth (a w)} := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  let d := t * L v t / (t - 1)
  have ht' := (one_pos.trans ht).le
  have hl := (h.zero v h.shape).ge.trans (h.mono v h.shape le_rfl ht' ht')
  have hd : 0 ≤ d := div_nonneg (mul_nonneg ht' hl) (sub_nonneg.mpr ht.le)
  have he : spacingLaw {w | d < w 1} = ENNReal.ofReal (exp (-d)) := by
    change spacingLaw ((fun w ↦ w 1) ⁻¹' Ioi d) = _
    rw [(measurePreserving_eval_infinitePi (fun _ : ℕ ↦ expMeasure 1) 1).measure_preimage
      measurableSet_Ioi.nullMeasurableSet, TauCeti.Probability.measure_Ioi_expMeasure one_pos,
      ite_eq_left hd, one_mul]
  refine he.ge.trans (measure_mono_ae ?_)
  filter_upwards [hw, clock_arrivals.order] with w hw' hm hg
  exact h.soft_of_gap hm.1 ht hg hw'

theorem Family.soft_probability (h : Family L c v)
    (hw : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w)) :
    0 < spacingLaw {w | 0 < edgeWidth (a w)} :=
  (ENNReal.ofReal_pos.mpr (exp_pos _)).trans_le
    (h.soft_probability_bound hw (by norm_num : (1 : ℝ) < 2))

end Asymptotics.ThinEdge
