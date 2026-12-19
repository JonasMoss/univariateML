module

public import Asymptotics.Families.HuberTailCovariance

set_option linter.style.header false

/-! # Reference cutoffs and the stationary correlation at normal truth

The scalar normalization used in the Huber tail experiment is
attainable exactly at every positive sample size. Standardizing the
covariance yields the Matérn 5/2 correlation with length scale 2√5.

## Deviations

At sample size zero the reference cutoff is arbitrary. The Matérn
identity is at the level of covariance, with no state space claim.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HuberTail
open LeftHuberNormalMoments
noncomputable section

theorem weight_strict : StrictMonoOn weight (Ici 0) := by
  intro a ha b hb hab
  have ha' : 0 ≤ a := ha
  have hπ : 0 < sqrt (2*π) := by positivity
  unfold weight
  exact mul_lt_mul_of_lt_of_le_of_nonneg_of_pos
    (mul_lt_mul_of_pos_left (pow_lt_pow_left₀ hab ha' (by decide : 5 ≠ 0)) hπ)
    (exp_le_exp.mpr (by gcongr)) (by positivity) (by positivity)

theorem weight_limit : Tendsto weight atTop atTop := by
  have H : Tendsto (fun a : ℝ ↦ sqrt (2*π) * a^5) atTop atTop :=
    (tendsto_pow_atTop (by decide : 5 ≠ 0)).const_mul_atTop (by positivity)
  refine tendsto_atTop_mono' atTop ?_ H
  filter_upwards [eventually_ge_atTop (0:ℝ)] with a ha
  exact le_mul_of_one_le_right (by positivity) (one_le_exp_iff.mpr (by positivity))

theorem reference_unique {n : ℕ} (hn : 0 < n) :
    ∃! a : ℝ, 0 < a ∧ weight a = n := by
  obtain ⟨a,ha,h⟩ := ((eventually_gt_atTop (0:ℝ)).and
    (weight_limit.eventually (eventually_ge_atTop (n:ℝ)))).exists
  have hw : Continuous weight := by unfold weight; fun_prop
  have h0 : weight 0 = 0 := by simp [weight]
  obtain ⟨x,hx,he⟩ := intermediate_value_Icc ha.le hw.continuousOn
    (show (n:ℝ) ∈ Icc (weight 0) (weight a) from ⟨h0.trans_le (Nat.cast_nonneg n),h⟩)
  refine ⟨x,⟨hx.1.lt_of_ne ?_,he⟩,?_⟩
  · intro he'
    exact (Nat.cast_pos (α := ℝ) |>.mpr hn).ne' (he.symm.trans (he' ▸ h0))
  exact fun y hy ↦ weight_strict.injOn hy.1.le hx.1 (hy.2.trans he.symm)

theorem reference_exists :
    ∃ b : ℕ → ℝ, Base b ∧ ∀ n, 0 < n → 0 < b n ∧ weight (b n) = n := by
  have h (n : ℕ) : ∃ a, 0 < n → 0 < a ∧ weight a = n := by
    by_cases hn : 0 < n
    · obtain ⟨a,ha⟩ := (reference_unique hn).exists
      exact ⟨a, fun _ ↦ ha⟩
    exact ⟨1,fun h ↦ (hn h).elim⟩
  choose b hb using h
  refine ⟨b,⟨tendsto_atTop.mpr ?_,?_⟩,hb⟩
  · intro x
    filter_upwards [eventually_gt_atTop (0:ℕ),
      tendsto_natCast_atTop_atTop.eventually (eventually_ge_atTop (weight x))] with n hn hw
    obtain ⟨hp,he⟩ := hb n hn
    by_contra! hlt
    exact hw.not_gt ((weight_strict hp.le (hp.trans hlt).le hlt).trans_eq' he)
  refine tendsto_const_nhds.congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  rw [(hb n hn).2,div_self (Nat.cast_ne_zero.mpr hn.ne')]

theorem kernel_diag (t : ℝ) : kernel t t = 12 * exp (-t) := by
  simp [kernel,mul_comm]

theorem matern_correlation (s t : ℝ) :
    kernel s t / sqrt (kernel s s * kernel t t) =
      exp (-|s-t|/2) * (1 + |s-t|/2 + |s-t|^2/12) := by
  have hd : sqrt (kernel s s * kernel t t) = 12 * exp ((-s-t)/2) := by
    rw [kernel_diag,kernel_diag,← sqrt_sq (show 0 ≤ 12 * exp ((-s-t)/2) by positivity)]
    congr 1
    rw [mul_pow,sq (exp _),← exp_add,show (-s-t)/2 + (-s-t)/2 = -s + -t by ring,exp_add]
    ring
  have h : -max s t = -|s-t|/2 + (-s-t)/2 := by
    rcases le_total s t with h|h
    · rw [max_eq_right h,abs_of_nonpos (sub_nonpos.mpr h)]; ring
    rw [max_eq_left h,abs_of_nonneg (sub_nonneg.mpr h)]; ring
  rw [hd,kernel,h,exp_add]
  field_simp
  ring

end
end Asymptotics.HuberTail
end
