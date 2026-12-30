module

public import Asymptotics.Families.PearsonIVGaussianBound
public import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Distance control at the lower Pearson IV power endpoint

Compare an observation with the outward tail on the more favorable
side of the location. Integrating a Pareto minorant yields an exact
uniform bound independent of both skew and scale.

## Deviations

The likelihood bound requires no data point at the fixed location.
An observation there instead permits collapse at power near one half.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Power

variable {n : ℕ} {x : Fin n → ℝ} {p : V} {y d t B : ℝ}

private theorem favorable (hp : p ∈ proper) (y : ℝ) :
    ∃ d : ℝ, |d| = |y - p 0| ∧ d * p 3 ≤ 0 ∧ L y p ≤ L (p 0 + d) p := by
  rcases le_total ((y - p 0)*p 3) 0 with h|h
  · exact ⟨y - p 0,rfl,h,by rw [add_sub_cancel]⟩
  refine ⟨-(y - p 0),abs_neg _,by rw [neg_mul]; exact neg_nonpos.mpr h,?_⟩
  have ha : 0 ≤ arctan ((y-p 0)/p 1) * p 3 := by
    rcases mul_nonneg_iff.mp h with ⟨h₁,h₂⟩|⟨h₁,h₂⟩
    · exact mul_nonneg (arctan_nonneg.mpr (div_nonneg h₁ hp.1.le)) h₂
    exact mul_nonneg_of_nonpos_of_nonpos
      ((arctan_strictMono.monotone
        (div_nonpos_of_nonpos_of_nonneg h₁ hp.1.le)).trans_eq arctan_zero) h₂
  unfold L logDensity tilt
  rw [add_sub_cancel_left,neg_div (p 1),neg_sq,arctan_neg]
  linarith

private theorem outward (hp : p ∈ proper) (hd : d * p 3 ≤ 0) (u : ℝ) (hu : 1 < u) :
    exp (L (p 0+d) p) * u^(-2 * p 2) ≤ exp (L (p 0+d*u) p) := by
  let z := d / p 1
  have hu' := zero_lt_one.trans hu
  have ht : arctan (z*u) * p 3 ≤ arctan z * p 3 := by
    rcases mul_nonpos_iff.mp hd with ⟨h₁,h₂⟩|⟨h₁,h₂⟩
    · have hz : 0 ≤ z := div_nonneg h₁ hp.1.le
      exact mul_le_mul_of_nonpos_right (arctan_strictMono.monotone
        (le_mul_of_one_le_right hz hu.le)) h₂
    have hz : z ≤ 0 := div_nonpos_of_nonpos_of_nonneg h₁ hp.1.le
    exact mul_le_mul_of_nonneg_right (arctan_strictMono.monotone (by nlinarith)) h₂
  have ha : 1 + (z*u)^2 ≤ (1 + z^2)*u^2 := by
    rw [mul_pow]
    nlinarith
  have hl := log_le_log (by positivity) ha
  rw [log_mul (by positivity) (by positivity),log_pow,Nat.cast_ofNat] at hl
  have hm : 0 < p 2 := by linarith [hp.2]
  rw [Real.rpow_def_of_pos hu', ← exp_add, exp_le_exp]
  unfold L logDensity tilt
  rw [add_sub_cancel_left,add_sub_cancel_left,mul_div_right_comm]
  change -log (1+z^2)*p 2 - arctan z*p 3 - _ + _ ≤
    -log (1+(z*u)^2)*p 2 - arctan (z*u)*p 3 - _
  linarith [mul_le_mul_of_nonneg_right hl hm.le]

theorem distance_power (hp : p ∈ proper) (y : ℝ) :
    |y-p 0| * exp (L y p) ≤ 2 * p 2 - 1 := by
  have hm : 0 < 2 * p 2 - 1 := by linarith [hp.2]
  obtain ⟨d,he,hd,hl⟩ := favorable hp y
  rw [← he]
  by_cases hz : d = 0
  · simpa [hz] using hm.le
  have h : (∫ u : ℝ, exp (L (p 0 + d*u) p)) = |d|⁻¹ := by
    rw [Measure.integral_comp_mul_left (fun z ↦ exp (L (p 0 + z) p)) d,
      integral_add_left_eq_self (fun z ↦ exp (L z p)), integral_exp hp, abs_inv,smul_eq_mul,mul_one]
  have hi : Integrable (fun u : ℝ ↦ exp (L (p 0 + d*u) p)) := by
    by_contra hn
    exact (inv_ne_zero (abs_ne_zero.mpr hz)) (h.symm.trans (integral_undef hn))
  have ha : -2 * p 2 < -1 := by linarith
  have hu := setIntegral_mono_on (μ := volume) (s := Ioi 1)
    ((integrableOn_Ioi_rpow_of_lt ha one_pos).const_mul (exp (L (p 0+d) p)))
    hi.integrableOn measurableSet_Ioi (fun u hu ↦ outward hp hd u hu)
  have hh := hu.trans (setIntegral_le_integral hi (ae_of_all _ fun _ ↦ (exp_pos _).le))
  rw [integral_const_mul,integral_Ioi_rpow_of_lt ha one_pos,Real.one_rpow,h,
    show -1 / (-2 * p 2 + 1) = (2 * p 2 - 1)⁻¹ by
      rw [show -2*p 2+1 = -(2*p 2-1) by ring, neg_div_neg_eq, one_div]] at hh
  rw [← div_eq_mul_inv,← one_div,div_le_div_iff₀ hm (abs_pos.mpr hz),one_mul,mul_comm] at hh
  exact (mul_le_mul_of_nonneg_left (exp_le_exp.mpr hl) (abs_nonneg _)).trans hh

theorem floor (hn : 0 < n) (hx : ∀ j, x j ≠ t) (B : ℝ) :
    ∃ A > 1 / 2, ∀ p ∈ proper, p 0 = t → B ≤ value x p → A ≤ p 2 := by
  have hne : Nonempty (Fin n) := ⟨⟨0,hn⟩⟩
  obtain ⟨i,_,hmin⟩ := Finset.exists_min_image Finset.univ (fun i ↦ |x i - t|)
    Finset.univ_nonempty
  have hd := abs_pos.mpr (sub_ne_zero.mpr (hx i))
  refine ⟨(1 + |x i - t| * exp (B/n))/2,by linarith [mul_pos hd (exp_pos (B/n))],?_⟩
  intro p hp ht hb
  obtain ⟨j,_,hmax⟩ := Finset.exists_max_image Finset.univ (fun j ↦ L (x j) p)
    Finset.univ_nonempty
  have hle : B / n ≤ L (x j) p := by
    rw [div_le_iff₀' (by positivity)]
    refine hb.trans ?_
    simpa only [value, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] using
      (Finset.sum_le_sum hmax)
  have hh := distance_power hp (x j)
  rw [ht] at hh
  have hu := mul_le_mul (hmin j (Finset.mem_univ _)) (exp_le_exp.mpr hle)
    (exp_pos _).le (abs_nonneg _)
  linarith

end Power

end
end Asymptotics.PearsonIV.Mixed
end
