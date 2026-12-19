module

public import Asymptotics.Families.GB2EdgeGrid

set_option linter.style.header false

/-! # A finite GB2 trial beating all faces on the grid event

At equal widths the shifted penalty is the softplus. Split its cost at
the zero of the affine argument. Before the split a telescoping bound
retains the strict saving from starting the sum at zero. After the
split an exponential series suffices.

## Deviations

The constants exhibit strict victory for one trial. They are not
intended to give a useful numerical lower bound on its probability.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

private def softCost (t : ℝ) := log (1 + exp t)

private theorem cost_nonneg (t : ℝ) : 0 ≤ softCost t :=
  log_nonneg (le_add_of_nonneg_right (exp_pos _).le)

private theorem cost_upper (t : ℝ) : softCost t ≤ exp t := by
  unfold softCost
  linarith [log_le_sub_one_of_pos (show 0 < 1 + exp t by positivity)]

private theorem cost_linear (t : ℝ) : softCost t ≤ t + exp (-t) := by
  have he : softCost t = t + softCost (-t) := by
    unfold softCost
    conv_rhs => lhs; rw [← log_exp t]
    rw [← log_mul (exp_pos _).ne' (by positivity),mul_add,← exp_add,add_neg_cancel,
      exp_zero,mul_one,add_comm (exp t)]
  exact he.trans_le (add_le_add_right (cost_upper _) _)

private def lineCost (m : ℝ) (i : ℕ) := softCost (2 - (i:ℝ)/m)

private theorem line_sum {m : ℕ} (hm : (0 : ℝ) < m) :
    Summable (lineCost m) ∧ (∑' i, lineCost m i) ≤ 4*m + 2 - (m:ℝ)*exp (-2) := by
  have hs : Summable (lineCost m) :=
    Summable.of_nonneg_of_le (fun i ↦ cost_nonneg _) (fun i ↦ cost_upper _)
      (grid_series 2 hm).1
  refine ⟨hs,?_⟩
  let F (i : ℕ) := 2*(i:ℝ) - i*(i-1:ℝ)/(2*m) + m*exp ((i:ℝ)/m - 2)
  have hu (i : ℕ) : lineCost m i ≤ F (i+1) - F i := by
    apply (cost_linear _).trans
    have he := mul_le_mul_of_nonneg_left (add_one_le_exp (1/(m:ℝ)))
      (mul_pos hm (exp_pos ((i:ℝ)/m-2))).le
    have hh : exp (((i+1:ℕ):ℝ)/m-2) = exp ((i:ℝ)/m-2) * exp (1/(m:ℝ)) := by
      rw [← exp_add,Nat.cast_add,Nat.cast_one]
      ring_nf
    unfold F
    rw [hh,neg_sub]
    push_cast
    rw [mul_add, mul_one,mul_right_comm (m:ℝ) _ (1 / (m:ℝ)),
      mul_one_div,div_self hm.ne',one_mul] at he
    have hlin : 2 - (i:ℝ)/m = (2*((i:ℝ)+1) - (i+1:ℝ)*((i:ℝ)+1-1)/(2*m)) -
        (2*(i:ℝ) - (i:ℝ)*(i-1:ℝ)/(2*m)) := by field_simp; ring
    linarith only [he,hlin]
  have hpre := Finset.sum_le_sum (s := Finset.range (2*m)) (fun i _ ↦ hu i)
  rw [Finset.sum_range_sub] at hpre
  have hf : F (2*m) - F 0 = 3*(m:ℝ) + 1 - m*exp (-2) := by
    unfold F
    push_cast
    rw [mul_div_cancel_right₀ _ hm.ne',sub_self,exp_zero,zero_div,zero_sub]
    field_simp
    ring_nf
  rw [hf] at hpre
  have htail : (∑' i, lineCost m (i + 2*m)) ≤ (m:ℝ)+1 := by
    obtain ⟨hs',_,ht⟩ := grid_series 0 hm
    rw [exp_zero,mul_one] at ht
    apply le_trans _ ht
    refine ((summable_nat_add_iff (2*m)).mpr hs).tsum_le_tsum (fun i ↦ ?_) hs'
    apply (cost_upper _).trans
    unfold gridExp
    rw [Nat.cast_add,Nat.cast_mul,Nat.cast_ofNat,add_div,mul_div_cancel_right₀ _ hm.ne']
    apply le_of_eq
    congr 1
    ring
  rw [← hs.sum_add_tsum_nat_add (2*m)]
  linarith

private theorem exp_bounds : 1/9 ≤ exp (-2) ∧ exp (-10) ≤ 1/1024 := by
  have h2 := pow_le_pow_left₀ (exp_pos _).le exp_one_lt_three.le 2
  have h10 := pow_le_pow_left₀ (by norm_num : (0:ℝ) ≤ 2) exp_one_gt_two.le 10
  rw [← exp_nat_mul] at h2 h10
  norm_num at h2 h10
  rw [exp_neg,exp_neg,← one_div,← one_div]
  exact ⟨one_div_le_one_div_of_le (exp_pos _) h2,one_div_le_one_div_of_le (by norm_num) h10⟩

def logisticTrial : Trial :=
  ⟨2000000,1/2,1/2,(10002+log 2)/2,by norm_num,by norm_num,by norm_num,by norm_num⟩

private theorem logistic_cost (z : ℝ) :
    penalty logisticTrial.u logisticTrial.k (z / logisticTrial.w - logisticTrial.b) =
      softCost (10002 - z / 1000000) := by
  unfold logisticTrial softCost
  norm_num [penalty]
  rw [show ((10002 + log 2) / 2 - z / 2000000) / (1/2) =
    10002 - z / 1000000 + log 2 by ring,exp_add,exp_log (by norm_num : (0:ℝ) < 2)]
  ring_nf

theorem Grid.interior_bound {E : Path} (hg : Grid E) (h : Arrival E) :
    gapSize < limit E (some logisticTrial) := by
  let f (i : ℕ) := softCost (10002 - (E i - E 0) / 1000000)
  have hs : Summable f := by
    have ht := cost_summable h.strict h.growth logisticTrial.pos logisticTrial.left
      logisticTrial.right logisticTrial.unit logisticTrial.b
    simp_rw [logistic_cost] at ht
    exact ht
  have h0 : f 0 ≤ 10003 := by
    simp only [f,sub_self,zero_div,sub_zero]
    linarith [cost_linear 10002,exp_le_one_iff.mpr (show (-10002:ℝ) ≤ 0 by norm_num)]
  obtain ⟨hl,hl'⟩ := line_sum (m := 500000) (by norm_num)
  obtain ⟨ht,_,ht'⟩ := grid_series (-10) (v := 2000000) (by norm_num)
  have hu : (∑' i, f (i+1)) ≤ (∑' i, lineCost 500000 i) + ∑' i, gridExp (-10) 2000000 i := by
    norm_num at hl
    rw [← hl.tsum_add ht]
    refine ((summable_nat_add_iff 1).mpr hs).tsum_le_tsum (fun i ↦ ?_) (hl.add ht)
    rcases hg.low i with hi|hi
    · apply le_add_of_le_of_nonneg _ (exp_pos _).le
      unfold f lineCost softCost
      apply log_le_log (by positivity)
      apply add_le_add_right (exp_le_exp.mpr _) _
      unfold gapSize at hi
      linarith
    · apply le_add_of_nonneg_of_le (cost_nonneg _) ((cost_upper _).trans (exp_le_exp.mpr ?_))
      unfold gapSize at hi
      linarith
  have hx : limit E (some logisticTrial) = 10002000000 - ∑' i, f i := by
    rw [limit,score]
    simp_rw [logistic_cost]
    change 2000000 * ((10002+log 2)/2 + area (penalty (1/2) (1/2))) - _ = _
    rw [logistic_area]
    unfold f
    ring
  rw [hx,← hs.sum_add_tsum_nat_add 1,Finset.sum_range_one]
  norm_num at hl'
  unfold gapSize
  linarith only [h0,hu,hl',ht',exp_bounds.1,exp_bounds.2]

end
end Asymptotics.GB2Edge
end
