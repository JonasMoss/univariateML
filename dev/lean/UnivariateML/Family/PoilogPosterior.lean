module

public import UnivariateML.Family.Poilog
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp

set_option linter.style.header false

/-! # An upper bound on the posterior mean intensity

Under the power tilt by intensity to the observed count, the factor
exp(-intensity) decreases the mean intensity. This avoids any need for
a lower bound on small cell probabilities.

## Deviations

The comparison gives an upper bound for each count. Its size depends
on both lognormal parameters and can grow exponentially with the count.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace UnivariateML.Poilog
open MixedPoisson

noncomputable section

private theorem rate_moment (p : Parameter) (j : ℕ) :
    (∫ z, rate p z ^ j ∂gaussianReal 0 1) = Real.exp (j*p.1 + (j*p.2)^2/2) := by
  have h (z : ℝ) : rate p z ^ j = Real.exp (j*p.1) * Real.exp ((j*p.2)*z) := by
    unfold rate
    rw [← Real.exp_nat_mul,← Real.exp_add]
    congr 1
    ring
  simp_rw [h]
  rw [integral_const_mul]
  have hm := congrFun (mgf_fun_id_gaussianReal (μ := 0) (v := 1)) (j*p.2)
  simp only [mgf, zero_mul, zero_add, NNReal.coe_one, one_mul] at hm
  rw [hm,← Real.exp_add]

theorem posterior_bound (p : Parameter) (k : ℕ) :
    ((k:ℝ)+1) * mass p (k+1) ≤
      Real.exp (p.1 + (2*k+1)*p.2^2/2) * mass p k := by
  let γ := gaussianReal 0 1
  let c := Real.exp (p.1 + (2*k+1)*p.2^2/2)
  have hc : 0 < c := Real.exp_pos _
  have hi (j : ℕ) : Integrable (fun z ↦ rate p z ^ j) γ := by
    by_contra hn
    have he := rate_moment p j
    rw [integral_undef hn] at he
    exact (Real.exp_pos _).ne he
  have hu (j : ℕ) := integrable_pmf (measurable_rate p) (rate_pos p) j
  have he : (∫ z, rate p z ^ (k+1) ∂γ) = c * ∫ z, rate p z ^ k ∂γ := by
    dsimp [γ,c]
    rw [rate_moment,rate_moment,← Real.exp_add,Nat.cast_succ]
    congr 1
    ring
  let b := Real.exp (-c)/(k.factorial:ℝ)
  have h : ∀ᵐ z ∂γ, ((k:ℝ)+1)*pmf (rate p z) (k+1) - c*pmf (rate p z) k ≤
      b * (rate p z ^ (k+1) - c * rate p z ^ k) := by
    filter_upwards [rate_pos p] with z hz
    have h1 : Real.exp (-rate p z) * (rate p z-c) ≤ Real.exp (-c)*(rate p z-c) := by
      rcases le_total (rate p z) c with hl|hl
      · exact mul_le_mul_of_nonpos_right (Real.exp_le_exp.mpr (neg_le_neg hl))
          (sub_nonpos.mpr hl)
      · exact mul_le_mul_of_nonneg_right (Real.exp_le_exp.mpr (neg_le_neg hl))
          (sub_nonneg.mpr hl)
    have h2 := mul_le_mul_of_nonneg_right h1 (pow_nonneg hz.le k)
    dsimp [b,pmf]
    rw [Nat.factorial_succ,Nat.cast_mul,Nat.cast_succ,pow_succ]
    field_simp
    linarith
  have ih := integral_mono_ae
    (((hu (k+1)).const_mul ((k:ℝ)+1)).sub ((hu k).const_mul c))
    (((hi (k+1)).sub ((hi k).const_mul c)).const_mul b) h
  simp only [Pi.sub_apply] at ih
  rw [integral_sub ((hu (k+1)).const_mul _) ((hu k).const_mul _),
    integral_const_mul,integral_const_mul,integral_const_mul,
    integral_sub (hi (k+1)) ((hi k).const_mul _),integral_const_mul,he,sub_self,mul_zero] at ih
  exact sub_nonpos.mp ih

end
end UnivariateML.Poilog
end
