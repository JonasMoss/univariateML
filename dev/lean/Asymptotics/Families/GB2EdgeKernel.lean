module

public import Asymptotics.Families.GB2EdgePhysical
import all Asymptotics.Families.GB2EdgePenalty
import Mathlib.MeasureTheory.Integral.DominatedConvergence

set_option linter.style.header false

/-! # Continuous normalization through both one-sided GB2 axes

Adding a constant to the argument of Bernoulli's inequality gives a
left-tail bound with an arbitrarily small coefficient on the smoothing
width. This provides an exponential envelope locally at every finite
positive rate, even for large widths.

## Deviations

The sum of the two limiting widths must be positive. The hard fit is
profiled separately.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GB2Edge
noncomputable section

private theorem tilted_lower {u k d : ℝ} (hu : 0 ≤ u) (hk : 0 ≤ k)
    (hw : 0 < u + k) (hd : 0 < d) (hd' : d ≤ 1) (z : ℝ) :
    -z + u * log d ≤ (k + d*u) * penalty u k z := by
  rcases hu.eq_or_lt with he|hu
  · subst u
    simpa using penalty_lower (le_refl 0) hk hw z
  rcases hk.eq_or_lt with he|hk
  · subst k
    simp only [penalty,ite_eq_left hu,ite_eq_right (lt_irrefl (0:ℝ)),zero_add]
    have h := add_one_le_exp (-z/u + log d)
    rw [exp_add,exp_log hd] at h
    have ht := mul_le_mul_of_nonneg_left h hu.le
    rw [mul_add,mul_add,mul_div_cancel₀ _ hu.ne'] at ht
    linarith
  let p := 1 + d*u/k
  have hp : 1 ≤ p := le_add_of_nonneg_right (by positivity)
  have hp' : 0 < p := zero_lt_one.trans_le hp
  have hs : exp (-z/u + log d) / p ≤ exp (-z/u) / (1 + u/k) := by
    rw [exp_add,exp_log hd,div_le_div_iff₀ hp' (by positivity),mul_assoc]
    apply mul_le_mul_of_nonneg_left _ (exp_pos _).le
    unfold p
    rw [mul_add,mul_one,← mul_div_assoc]
    exact add_le_add_left hd' _
  have ht := (bernoulli hp (-z/u + log d)).trans (mul_le_mul_of_nonneg_left
    (log_le_log (by positivity) (add_le_add_right hs 1)) hp'.le)
  rw [penalty,ite_eq_left hu,ite_eq_left hk,← mul_assoc,
    show (k+d*u)*(u/k) = u*p by unfold p; field_simp, mul_assoc]
  convert mul_le_mul_of_nonneg_left ht hu.le using 1
  rw [mul_add,mul_div_cancel₀ _ hu.ne']

theorem correction_limit {r u k : ℕ → ℝ} {R U K : ℝ}
    (hr : ∀ n, 0 < r n) (hu : ∀ n, 0 ≤ u n) (hk : ∀ n, 0 ≤ k n)
    (hw : ∀ n, 0 < u n + k n) (hR : 0 < R) (hW : 0 < U + K)
    (tr : Tendsto r atTop (𝓝 R)) (tu : Tendsto u atTop (𝓝 U))
    (tk : Tendsto k atTop (𝓝 K)) :
    Tendsto (fun n ↦ correction (r n) (u n) (k n)) atTop (𝓝 (correction R U K)) := by
  have hU := ge_of_tendsto tu (Eventually.of_forall hu)
  have hK := ge_of_tendsto tk (Eventually.of_forall hk)
  have hd0 : Continuous (fun d : ℝ ↦ (R+d)*(K+d*U)) := by fun_prop
  have ht : ∀ᶠ d in 𝓝[>] (0:ℝ), (R+d)*(K+d*U) < 1+R*K :=
    (hd0.continuousWithinAt (s := Ioi 0) (x := 0)).eventually
      (gt_mem_nhds (by simp))
  obtain ⟨d,hd1,hd2,hd⟩ := (ht.and ((eventually_nhdsWithin_of_eventually_nhds
    (gt_mem_nhds (show (0:ℝ) < 1 by norm_num))).and self_mem_nhdsWithin)).exists
  change 0 < d at hd
  let C := -(R+d) * (U * log d) + 1
  let B := (Ioi (0:ℝ)).indicator (fun z ↦ exp (-(R/2)*z)) +
    (Iic (0:ℝ)).indicator (fun z ↦ exp C * exp (d*z))
  have hB : Integrable B volume :=
    ((integrableOn_exp_mul_Ioi (by linarith : -(R/2) < 0) 0).integrable_indicator
      measurableSet_Ioi).add (IntegrableOn.integrable_indicator
        ((integrableOn_exp_mul_Iic hd 0).const_mul (exp C))
        measurableSet_Iic)
  have he : Tendsto (fun n ↦ ∫ z, kernel (r n) (u n) (k n) z) atTop
      (𝓝 (∫ z, kernel R U K z)) := by
    apply tendsto_integral_filter_of_dominated_convergence B
    · exact Eventually.of_forall fun n ↦
        (kernel_integrable (hr n) (hu n) (hk n) (hw n)).aestronglyMeasurable
    · have ha := ((tr.add_const d).mul (tk.add (tu.const_mul d))).eventually_lt
        ((tr.mul tk).const_add 1) hd1
      have hb := ((tr.add_const d).neg.mul (tu.mul_const (log d))).eventually
        (gt_mem_nhds (show -(R+d) * (U * log d) < C from lt_add_one _))
      filter_upwards [ha,hb,tr.eventually (lt_mem_nhds (half_lt_self hR))] with n h1 h2 h3
      refine ae_of_all _ fun z ↦ ?_
      simp only [B, Pi.add_apply,kernel, Real.norm_eq_abs,abs_of_pos (exp_pos _)]
      have hp := penalty_nonneg (hu n) (hk n) z
      rcases lt_or_ge 0 z with hz|hz
      · rw [indicator_of_mem (mem_Ioi.mpr hz),indicator_of_notMem (mt mem_Iic.mp hz.not_ge),
          add_zero, exp_le_exp]
        exact (sub_le_self _ (mul_nonneg (by have := hr n; have := hk n; positivity) hp)).trans
          (mul_le_mul_of_nonneg_right (neg_le_neg h3.le) hz.le)
      rw [indicator_of_notMem (mt mem_Ioi.mp (not_lt.mpr hz)),indicator_of_mem (mem_Iic.mpr hz),
        zero_add, ← exp_add,exp_le_exp]
      have hl := mul_le_mul_of_nonneg_left (tilted_lower (hu n) (hk n) (hw n) hd hd2.le z)
        (add_pos (hr n) hd).le
      linarith only [hl,h2,mul_le_mul_of_nonneg_right h1.le hp]
    · exact hB
    · refine ae_of_all _ fun z ↦ ?_
      exact ((tr.neg.mul_const z).sub (((tr.mul tk).const_add 1).mul
        (penalty_limit hu hk hW tu tk tendsto_const_nhds))).rexp
  exact ((tr.mul he).log (mul_ne_zero hR.ne'
    ((kernel_mass hR hU hK hW).trans_ne (exp_ne_zero _)))).neg

end
end Asymptotics.GB2Edge
end
