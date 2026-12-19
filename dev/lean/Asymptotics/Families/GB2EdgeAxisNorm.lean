module

public import Asymptotics.Families.GB2EdgeLaw

set_option linter.style.header false

/-! # Normalization near the double Pareto axis

The log gamma recurrence separates the kink normalizer. The remainder
is a difference of two increments of log gamma at points converging to
one. Strict differentiability there makes the difference negligible
relative to the common increment.

## Deviations

Only the interior approach is considered. The opposite width must
have a positive finite limit.
-/

@[expose] public section
open Real Filter Topology Set
namespace Asymptotics.GB2Edge

private theorem strict_logGamma :
    HasStrictDerivAt (log ∘ Gamma) (deriv (log ∘ Gamma) 1) 1 := by
  have h : AnalyticAt ℂ Complex.Gamma ((1 : ℝ) : ℂ) := by
    apply Complex.analyticAt_iff_eventually_differentiableAt.mpr
    filter_upwards [Complex.continuous_re.continuousAt (Ioi_mem_nhds
      (show 0 < ((1 : ℝ) : ℂ).re from one_pos))] with z hz
    apply Complex.differentiableAt_Gamma
    intro i hi
    have he := congrArg Complex.re hi
    simp only [Complex.neg_re, Complex.natCast_re] at he
    have hz' : 0 < z.re := hz
    linarith [Nat.cast_nonneg (α := ℝ) i]
  have hc : ContDiffAt ℝ 1 Complex.Gamma ((1 : ℝ) : ℂ) := h.contDiffAt.restrict_scalars ℝ
  have hg : ContDiffAt ℝ 1 Gamma 1 :=
    Complex.reCLM.contDiff.contDiffAt.comp 1
      (hc.comp 1 Complex.ofRealCLM.contDiff.contDiffAt)
  exact (hg.log (Gamma_pos_of_pos one_pos).ne').hasStrictDerivAt_deriv one_ne_zero

private theorem increment {x d : ℕ → ℝ} (tx : Tendsto x atTop (𝓝 1))
    (td : Tendsto d atTop (𝓝 0)) (hd : ∀ n, 0 < d n) :
    Tendsto (fun n ↦ (log (Gamma (x n + d n)) - log (Gamma (x n))) / d n)
      atTop (𝓝 (deriv (log ∘ Gamma) 1)) := by
  have ht := tx.add td
  rw [add_zero] at ht
  have hm := (hasDerivAtFilter_iff_tendsto.mp strict_logGamma).comp (ht.prodMk_nhds tx)
  rw [← tendsto_sub_nhds_zero_iff, tendsto_zero_iff_norm_tendsto_zero]
  apply hm.congr
  intro n
  simp only [Function.comp_apply, add_sub_cancel_left, smul_eq_mul]
  rw [div_sub' (hd n).ne', norm_div, div_eq_inv_mul]

private theorem logGamma_shift {x : ℝ} (hx : 0 < x) :
    log (Gamma (1+x)) = log x + log (Gamma x) := by
  rw [add_comm, Gamma_add_one hx.ne', log_mul hx.ne' (Gamma_pos_of_pos hx).ne']

private theorem kink_remainder {r u k : ℝ} (hr : 0 < r) (hu : 0 < u) (hk : 0 < k) :
    correction r u k - correction r 0 k =
      (log (Gamma (1 + u/k + r*u)) - log (Gamma (1 + u/k))) -
      (log (Gamma (1 + r*u)) - log (Gamma 1)) - r*u*log (1 + u/k) := by
  have hq := div_pos hu hk
  have hlin : log (r*u + u/k) = log (1+r*k) + log (u/k) := by
    rw [← log_mul (by positivity) hq.ne']
    congr 1
    field_simp
    ring
  rw [correction_finite hr hu hk, correction_kink hr hk,
    GB2LayerCommon.oneSidedCorrection, add_assoc 1 (u/k), add_comm (u/k) (r*u),
    logGamma_shift (add_pos (mul_pos hr hu) hq), logGamma_shift hq, hlin, Gamma_one, log_one]
  ring

/-- The normalizer gain relative to the kink trial with the same second
width is smaller than first order in the smoothing width. -/
theorem kink_correction {r u k : ℕ → ℝ} {K : ℝ}
    (hr : ∀ n, 0 < r n) (hu : ∀ n, 0 < u n) (hk : ∀ n, 0 < k n) (hK : 0 < K)
    (tr : Tendsto r atTop (𝓝 0)) (tu : Tendsto u atTop (𝓝 0)) (tk : Tendsto k atTop (𝓝 K)) :
    Tendsto (fun n ↦ (correction (r n) (u n) (k n) - correction (r n) 0 (k n)) / (r n*u n))
      atTop (𝓝 0) := by
  have tx := (tu.div tk hK.ne').const_add 1
  rw [zero_div, add_zero] at tx
  have td := tr.mul tu
  rw [mul_zero] at td
  have hd n := mul_pos (hr n) (hu n)
  have ht := ((increment tx td hd).sub (increment tendsto_const_nhds td hd)).sub
    (tx.log one_ne_zero)
  rw [sub_self, log_one, sub_zero] at ht
  apply ht.congr
  intro n
  symm
  rw [kink_remainder (hr n) (hu n) (hk n), sub_div, sub_div, mul_div_cancel_left₀ _ (hd n).ne']
  rfl

end Asymptotics.GB2Edge
end
