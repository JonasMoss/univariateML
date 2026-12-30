module

public import Asymptotics.Families.CountTiltRegular
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-! # Natural linear tilts

A local exponential moment of the norm of the latent sufficient statistic
gives a common bound for differentiating count probabilities and controlling
their log Hessians.

## Deviations

The bound is local to a ball in natural parameters and requires a
positive exponential moment of the statistic norm.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory InnerProductSpace RealInnerProductSpace
open scoped ENNReal InnerProductSpace

namespace Asymptotics.CountTilt

noncomputable section

variable {d : ℕ} {p q T : V d} {r a : ℝ}

def weight (a : ℝ) (T q : V d) := Real.exp (a + ⟪T,q⟫_ℝ)

def majorant (p : V d) (r a : ℝ) (T : V d) :=
  (1 + 24/r^4) * (weight a T p * Real.exp (2*r*‖T‖))

def tilt (p : V d) (r a : ℝ) (T : V d) : Jet (V d) :=
  ⟨weight a T,fun q ↦ weight a T q • T,fun q ↦ weight a T q • outer T,
    fun q ↦ weight a T q * ‖T‖^2,majorant p r a T⟩

theorem weight_pos (a : ℝ) (T q : V d) : 0 < weight a T q := Real.exp_pos _

theorem weight_bound (a : ℝ) (T : V d) (hq : dist q p < r) :
    weight a T q ≤ weight a T p * Real.exp (r*‖T‖) := by
  rw [weight,weight,← Real.exp_add,Real.exp_le_exp]
  have h := real_inner_le_norm T (q-p)
  rw [inner_sub_right,← dist_eq_norm] at h
  linarith [mul_le_mul_of_nonneg_left hq.le (norm_nonneg T)]

private theorem fourth (hr : 0 < r) {x : ℝ} (hx : 0 ≤ x) :
    x^4 ≤ (1+24/r^4)*Real.exp (r*x) := by
  have h := Real.pow_div_factorial_le_exp (r*x) (mul_nonneg hr.le hx) 4
  norm_num [Nat.factorial,mul_pow] at h
  field_simp
  rw [mul_comm x r]
  nlinarith only [h,mul_nonneg (pow_nonneg hr.le 4) (Real.exp_pos (r*x)).le]

theorem tilt_bounds (hr : 0 < r) (hq : dist q p < r) (a : ℝ) (T : V d) :
    Bounds (weight a T p) (weight a T q) (weight a T q * ‖T‖^2)
      (majorant p r a T) (weight a T q • T) (weight a T q • outer T) := by
  let e := Real.exp (r*‖T‖)
  let c := 1+24/r^4
  have hc : 1 ≤ c := by unfold c; exact le_add_of_nonneg_right (by positivity)
  have he : 1 ≤ e := Real.one_le_exp (mul_nonneg hr.le (norm_nonneg T))
  have hw := weight_pos a T q
  have hp := weight_pos a T p
  have h₁ : weight a T q ≤ weight a T p * e := weight_bound a T hq
  have h₂ : weight a T p ≤ weight a T q * e := weight_bound a T ((dist_comm p q).trans_lt hq)
  have h₃ : weight a T p * e * e ≤ majorant p r a T := by
    rw [majorant,show 2*r*‖T‖ = r*‖T‖ + r*‖T‖ by ring,Real.exp_add,← mul_assoc (weight a T p)]
    exact le_mul_of_one_le_left (mul_nonneg (mul_nonneg hp.le
      (Real.exp_pos _).le) (Real.exp_pos _).le) hc
  refine ⟨hw.le, h₁.trans ((le_mul_of_one_le_right
    (mul_nonneg hp.le (zero_le_one.trans he)) he).trans h₃),?_,
    mul_nonneg hw.le (sq_nonneg _),?_,?_,?_⟩
  · calc
      _ ≤ (weight a T q * e) * weight a T p := by
        rw [sq]; exact mul_le_mul_of_nonneg_right h₂ hp.le
      _ = weight a T q * (weight a T p * e) := by ring
      _ ≤ _ := mul_le_mul_of_nonneg_left ((le_mul_of_one_le_right
          (mul_nonneg hp.le (zero_le_one.trans he)) he).trans h₃) hw.le
  · have h₄ := mul_le_mul h₁ (fourth hr (norm_nonneg T)) (by positivity)
      (mul_nonneg hp.le (zero_le_one.trans he))
    rw [majorant,show 2*r*‖T‖ = r*‖T‖ + r*‖T‖ by ring,Real.exp_add]
    dsimp [e] at h₄
    nlinarith only [mul_le_mul_of_nonneg_left h₄ hw.le]
  · rw [norm_smul,Real.norm_of_nonneg hw.le]
    exact le_of_eq (by ring)
  · rw [norm_smul,Real.norm_of_nonneg hw.le]
    exact mul_le_mul_of_nonneg_left (norm_outer T) hw.le

theorem tilt_valid (hr : 0 < r) (a : ℝ) (T : V d) :
    Valid p (Metric.ball p r) (tilt p r a T) := by
  have hd (q : V d) : HasFDerivAt (weight a T) (weight a T q • innerSL ℝ T) q :=
    (((innerSL ℝ T).hasFDerivAt (x := q)).const_add a).exp
  refine ⟨fun q hq ↦ tilt_bounds hr (Metric.mem_ball.mp hq) a T,?_,?_,?_⟩
  · intro q hq
    simpa [tilt] using hd q
  · intro q hq
    convert (hd q).smul_const T using 1
    · rfl
    ext v
    simp [tilt,outer,smul_smul]
  · exact fun q _ ↦ (hd q).continuousAt.smul (continuousAt_const (y := outer T))

variable {X : Type*} [MeasurableSpace X] {ν : Measure X} {b : X → ℝ} {S : X → V d}

theorem tilt_family (hr : 0 < r) (hb : Measurable b) (hS : Measurable S)
    (hi : Integrable (fun x ↦ weight (b x) (S x) p * Real.exp (2 * r * ‖S x‖)) ν) :
    Family ν p (Metric.ball p r) (fun x ↦ tilt p r (b x) (S x)) := by
  have h (q : V d) : Measurable (fun x ↦ weight (b x) (S x) q) := by
    unfold weight
    fun_prop
  have hh : Continuous (outer (E := V d)) := by
    change Continuous (fun v : V d ↦ ContinuousLinearMap.smulRightL ℝ (V d) (V d)
      (innerSL ℝ v) v)
    fun_prop
  exact ⟨ae_of_all _ fun _ ↦ tilt_valid hr _ _,hi.const_mul _,
    fun q _ ↦ (h q).aestronglyMeasurable,
    fun q _ ↦ ((h q).smul hS).aestronglyMeasurable,
    fun q _ ↦ ((h q).smul (hh.measurable.comp hS)).aestronglyMeasurable,
    fun q _ ↦ ((h q).mul (hS.norm.pow_const _)).aestronglyMeasurable⟩

end
end Asymptotics.CountTilt
end
