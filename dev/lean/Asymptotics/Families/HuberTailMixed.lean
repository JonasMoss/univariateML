module

public import Asymptotics.Families.HuberTailBase
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

set_option linter.style.header false

/-! # A common envelope for location and scale changes at large cutoffs

An active bump at either endpoint of the nuisance perturbation requires
a large observation. On that tail the exponential envelope dominates
the polynomial change of the bump times the square root of the weight.

## Deviations

The bound is pointwise in standardized coordinates on the fixed box
of radius 1/32 around location zero and scale one.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.HuberTail
open LeftHuberNormalMoments
noncomputable section

def env (x : ℝ) := exp (2/5*x^2)

private theorem envelope_tail {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ r : ℝ in atTop, 3*r^2 * sqrt (weight (6/5*r)) ≤ ε * env r := by
  let C := 9 * sqrt (2*π) * (6/5)^5
  have hC : 0 < C := by unfold C; positivity
  have h := ((tendsto_rpow_mul_exp_neg_mul_atTop_nhds_zero (5:ℕ) (2/25)
    (by norm_num)).comp (tendsto_pow_atTop (by norm_num : 2 ≠ 0))).const_mul C
  rw [mul_zero] at h
  filter_upwards [eventually_ge_atTop 1,h.eventually (gt_mem_nhds (sq_pos_of_pos hε))]
    with r hr ht
  have hp := zero_lt_one.trans_le hr
  simp only [Function.comp_apply,Real.rpow_natCast] at ht
  have hw : 0 ≤ weight (6/5*r) := by unfold weight; positivity
  have he : 0 < env r := exp_pos _
  apply le_of_sq_le_sq _ (by positivity)
  rw [mul_pow,sq_sqrt hw,mul_pow ε,← div_le_iff₀ (sq_pos_of_pos he)]
  have hpow : r^9 ≤ (r^2)^5 := by
    rw [← pow_mul]
    exact pow_le_pow_right₀ hr (by decide)
  refine le_trans ?_ ht.le
  calc
    _ = C * (r^9 * exp (-(2/25)*r^2)) := by
      rw [weight,env,sq (exp _),← exp_add,show -(2/25)*r^2 =
        (6/5*r)^2/2 - (2/5*r^2 + 2/5*r^2) by ring,exp_sub]
      unfold C
      ring
    _ ≤ _ := by gcongr

private theorem change_on_tail {a x m σ : ℝ} (ha : 0 ≤ a) (hx : 1 ≤ |x|)
    (hm : |m| ≤ 1 / 32) (hσ : |σ - 1| ≤ 1 / 32) :
    |bump a ((x-m)/σ) - bump a x| ≤ (|m| + |σ-1|) * (3*|x|^2) := by
  have hs : 31/32 ≤ σ := by linarith [(abs_le.mp hσ).1]
  have hp : 0 < σ := by linarith
  let y := (x-m)/σ
  have hy : |y| ≤ 2*|x| := by
    rw [show y = (x-m)/σ from rfl,abs_div,abs_of_pos hp,div_le_iff₀ hp]
    nlinarith [abs_sub x m,mul_le_mul_of_nonneg_left hs (abs_nonneg x)]
  have hd : |y-x| ≤ 2*(|m|+|σ-1|)*|x| := by
    rw [show y-x = -(m+(σ-1)*x)/σ by unfold y; field_simp; ring,
      abs_div,abs_neg,abs_of_pos hp,div_le_iff₀ hp]
    apply (abs_add_le _ _).trans
    rw [abs_mul]
    have h₁ := mul_le_mul_of_nonneg_left hx (abs_nonneg m)
    have h₂ := mul_le_mul_of_nonneg_left (show 1 ≤ 2*σ by linarith)
      (show 0 ≤ (|m|+|σ-1|)*|x| by positivity)
    linarith only [h₁,h₂]
  let u := max (|y|-a) 0
  let v := max (|x|-a) 0
  have hu : 0 ≤ u := le_max_right _ _
  have hv : 0 ≤ v := le_max_right _ _
  have hsum : |u+v| ≤ 3*|x| := by
    rw [abs_of_nonneg (by positivity)]
    have hu' : u ≤ |y| := max_le (sub_le_self _ ha) (abs_nonneg _)
    have hv' : v ≤ |x| := max_le (sub_le_self _ ha) (abs_nonneg _)
    linarith
  have hdiff : |u-v| ≤ 2*(|m|+|σ-1|)*|x| := by
    apply (abs_max_sub_max_le_abs _ _ _).trans
    rw [sub_sub_sub_cancel_right]
    exact (abs_abs_sub_abs_le_abs_sub y x).trans hd
  change |u^2/2 - v^2/2| ≤ _
  rw [← sub_div,sq_sub_sq,abs_div,abs_mul,abs_of_pos (by norm_num : (0:ℝ)<2)]
  calc
    _ ≤ (3*|x|)*(2*(|m|+|σ-1|)*|x|)/2 := by gcongr
    _ = _ := by ring

theorem mixed_bound :
    ∀ ε > (0:ℝ), ∀ᶠ a : ℝ in atTop, ∀ m σ : ℝ, |m| ≤ 1/32 → |σ-1| ≤ 1/32 →
      ∀ x : ℝ, |bump a ((x-m)/σ) - bump a x| ≤
        ε * (|m| + |σ-1|) * env x / sqrt (weight a) := by
  intro ε hε
  obtain ⟨r,hr⟩ := eventually_atTop.mp (envelope_tail hε)
  filter_upwards [eventually_ge_atTop 2,eventually_ge_atTop (6/5*r)]
    with a ha har m σ hm hσ x
  have hp : 0 < a := by linarith
  have he : 0 < env x := exp_pos _
  by_cases ht : 6/5*|x| < a
  · have hs : 31/32 ≤ σ := by linarith [(abs_le.mp hσ).1]
    have hs' : 0 < σ := by linarith
    have hy : |(x-m)/σ| ≤ a := by
      rw [abs_div,abs_of_pos hs',div_le_iff₀ hs']
      linarith [abs_sub x m,mul_le_mul_of_nonneg_left hs hp.le]
    rw [bump,bump,max_eq_right (sub_nonpos.mpr hy),max_eq_right
      (show |x|-a ≤ 0 by linarith),sub_self,abs_zero]
    positivity
  have hx : 1 ≤ |x| := by linarith
  have hw : 0 < weight a := by unfold weight; positivity
  have hw' := weight_strict.monotoneOn hp.le
    (show (0:ℝ) ≤ 6/5*|x| by positivity) (le_of_not_gt ht)
  have hu := hr |x| (by linarith)
  rw [show env |x| = env x by simp [env]] at hu
  apply (change_on_tail hp.le hx hm hσ).trans
  rw [le_div_iff₀ (sqrt_pos.mpr hw),mul_assoc,mul_comm ε,mul_assoc _ ε]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  exact (mul_le_mul_of_nonneg_left (sqrt_le_sqrt hw') (by positivity)).trans hu

end
end Asymptotics.HuberTail
end
