module

public import Asymptotics.Families.PowbendSeparation
import Asymptotics.Basic.AffinityTest

set_option linter.style.header false

/-!
# Root-n cutoff collapse at an infinite-variance zeta truth

Concavity reduces a tail event of the global maximizer to comparison
against a single deterministic cutoff. Independence and affinity give
an exponential upper bound for this event. The Hellinger separation
proved in `PowbendSeparation` then gives a degenerate root-n limit.

## Deviations

This is for held exponent in (1, 3] and true cutoff zero. It gives
a degenerate root-n law and does not identify the faster scaling with
nondegenerate fluctuations.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Heavy

noncomputable section

variable {s t : ℝ}

open Boundary

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem compared {n : ℕ} (x : Fin n → ℕ) (hn : 0 < n) (hs : 1 < s)
    (ht : 0 < t) (he : t ≤ estimate s x) : objective s x 0 ≤ objective s x t := by
  have hex : ∃ w, fits s x w := by
    by_contra h
    simp only [estimate, dite_eq_right h] at he
    exact ht.not_ge he
  let w := estimate s x
  have hw : 0 < w := ht.trans_le he
  have hm := (fit_estimate x hex).2
  let a := t/w
  have ha : 0 ≤ a := (div_pos ht hw).le
  have ha' : a ≤ 1 := (div_le_iff₀ hw).mpr (by simpa using he)
  have hc := (strict_objective hs x hn).concaveOn.2
    (show w ∈ Ici (0:ℝ) from hw.le) (show (0:ℝ) ∈ Ici 0 from le_rfl)
    ha (sub_nonneg.mpr ha') (add_sub_cancel _ _)
  rw [smul_zero, add_zero, smul_eq_mul, smul_eq_mul, smul_eq_mul,
    show a * w = t from div_mul_cancel₀ _ hw.ne'] at hc
  have h0 : objective s x 0 ≤ objective s x w := hm le_rfl
  linarith [mul_le_mul_of_nonneg_left h0 ha]

theorem tail_bound (sample : IIDSample P (law (s, 0))) (hs : 1 < s)
    (ht : 0 < t) {n : ℕ} (hn : 0 < n) :
    P {ω | t ≤ estimate s (data sample n ω)} ≤
      ENNReal.ofReal (exp (-(n:ℝ) * (1 - A s t))) := by
  have hi := affinity_integral hs ht.le
  have htest := affinity_test_slack sample Measurable.of_discrete hi.1
    (fun k ↦ (g_pos s t k).le) n 0
  rw [hi.2, neg_zero, zero_div, exp_zero, one_mul] at htest
  refine le_trans (measure_mono ?_) (htest.trans (ENNReal.ofReal_le_ofReal ?_))
  · intro ω hω
    have h := compared (data sample n ω) hn hs ht hω
    unfold objective logLik data at h
    change 1 ≤ ∏ i ∈ Finset.range n, g s t (sample.obs i ω)
    simp only [g, ← exp_sum, ← Finset.sum_div, Finset.sum_sub_distrib, one_le_exp_iff]
    rw [← Fin.sum_univ_eq_sum_range, ← Fin.sum_univ_eq_sum_range]
    exact div_nonneg (sub_nonneg.mpr h) (by norm_num)
  · have ha : 0 ≤ A s t :=
      tsum_nonneg fun k ↦ mul_nonneg (p_pos _ _).le (g_pos _ _ _).le
    rw [show -(n:ℝ) * (1 - A s t) = (n:ℝ) * (A s t - 1) by ring, exp_nat_mul]
    apply pow_le_pow_left₀ ha _ n
    simpa using add_one_le_exp (A s t - 1)

theorem threshold_limit (sample : IIDSample P (law (s, 0))) (hs : 1 < s)
    {r : ℕ → ℝ} (hr : ∀ᶠ n in atTop, 0 < r n)
    (hl : Tendsto (fun n : ℕ ↦ (n:ℝ) * (1 - A s (r n))) atTop atTop) :
    Tendsto (fun n ↦ P {ω | r n ≤ estimate s (data sample n ω)}) atTop (𝓝 0) := by
  have hub : Tendsto (fun n : ℕ ↦ ENNReal.ofReal
      (exp (-(n:ℝ) * (1 - A s (r n))))) atTop (𝓝 0) := by
    simp_rw [neg_mul]
    simpa using ENNReal.tendsto_ofReal (tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp hl))
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hub
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [hr, eventually_gt_atTop (0:ℕ)] with n hn hpos
  exact tail_bound sample hs hn hpos

theorem root_cutoff (sample : IIDSample P (law (s, 0))) (hs : 1 < s) (hu : s ≤ 3) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ sqrt (n:ℝ) * estimate s (data sample n ω))
      atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  let r (n : ℕ) := ε / sqrt (n:ℝ)
  have hr : ∀ᶠ n in atTop, 0 < r n := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    unfold r
    positivity
  have hr0 : Tendsto r atTop (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨tendsto_const_nhds.div_atTop
      (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop), hr⟩
  have hl : Tendsto (fun n : ℕ ↦ (n:ℝ) * (1 - A s (r n))) atTop atTop := by
    refine (((separation hs hu).comp hr0).const_mul_atTop
      (by positivity : 0 < ε^2)).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    simp only [Function.comp_apply, r, div_pow, sq_sqrt (Nat.cast_nonneg _)]
    field_simp
  refine (threshold_limit sample hs hr hl).congr' ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  congr 1
  ext ω
  have h : 0 ≤ estimate s (data sample n ω) := by
    unfold estimate
    split
    · rename_i h
      exact h.choose_spec.1
    · exact le_rfl
  change ε / sqrt (n:ℝ) ≤ _ ↔ ε ≤ dist _ (0:ℝ)
  rw [div_le_iff₀ (by positivity), Real.dist_eq, sub_zero,
    abs_of_nonneg (mul_nonneg (sqrt_nonneg _) h), mul_comm]

theorem root_cutoff_law (sample : IIDSample P (law (s, 0))) (hs : 1 < s) (hu : s ≤ 3) :
    TendstoInDistribution
      (fun (n : ℕ) ω ↦ sqrt (n:ℝ) * estimate s (data sample n ω)) atTop
      (fun _ : Ω ↦ 0) (fun _ ↦ P) P := by
  apply (root_cutoff sample hs hu).tendstoInDistribution
  intro n
  have hm : AEMeasurable (data sample n) P :=
    AEMeasurable.of_eval fun i ↦ (sample.law i).aemeasurable
  exact aemeasurable_const.mul
    ((measurable_of_countable (f := estimate s (n := n))).comp_aemeasurable hm)

end
end Asymptotics.Powbend.Heavy

end
