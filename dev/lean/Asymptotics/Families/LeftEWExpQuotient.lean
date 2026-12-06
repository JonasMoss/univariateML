module

public import Asymptotics.Families.ExpWeibullInverseSeam
import Mathlib.Analysis.Calculus.ParametricIntervalIntegral

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory
open scoped Interval
namespace Asymptotics.LeftEWExpQuotient
open ExpWeibullInverseFace

noncomputable def moment (j : ℕ) (x : ℝ) := ∫ s in (0:ℝ)..1, s^j*exp (x*s)

theorem moment_deriv (j : ℕ) (x : ℝ) :
    HasDerivAt (moment j) (moment (j+1) x) x := by
  let F (x s : ℝ) := s^j*exp (x*s)
  let F' (x s : ℝ) := s^(j+1)*exp (x*s)
  have hc (x : ℝ) : Continuous (F x) := by unfold F; fun_prop
  have hc' (x : ℝ) : Continuous (F' x) := by unfold F'; fun_prop
  have hD (x s : ℝ) : HasDerivAt (fun x ↦ F x s) (F' x s) x := by
    unfold F F'
    convert (((hasDerivAt_id x).mul_const s).exp.const_mul (s^j)) using 1
    · rfl
    · simp [pow_succ,id]; ring
  have hB : ∀ᵐ s ∂volume, s∈Ι (0:ℝ) 1 → ∀ z∈Metric.ball x 1, ‖F' z s‖≤ exp (|x|+1) := by
    apply ae_of_all
    intro s hs z hz
    rw [uIoc_of_le zero_le_one] at hs
    rw [Metric.mem_ball,Real.dist_eq] at hz
    have h0 : 0≤s := hs.1.le
    have h1 : s≤1 := hs.2
    have hz' : z≤|x|+1 := by linarith [(abs_lt.mp hz).2,le_abs_self x]
    have hzs : z*s≤|x|+1 := by
      calc
        _ ≤ (|x|+1)*s := mul_le_mul_of_nonneg_right hz' h0
        _ ≤ _ := mul_le_of_le_one_right (by positivity) h1
    unfold F'
    rw [Real.norm_of_nonneg (by positivity)]
    exact mul_le_mul (pow_le_one₀ h0 h1) (exp_le_exp.mpr hzs) (exp_pos _).le zero_le_one |>.trans_eq (one_mul _)
  exact (intervalIntegral.hasDerivAt_integral_of_dominated_loc_of_deriv_le
    (F:=F) (F':=F') (μ:=volume) (a:=0) (b:=1)
    (Metric.ball_mem_nhds x one_pos)
    (Eventually.of_forall fun z ↦ (hc z).aestronglyMeasurable)
    ((hc x).intervalIntegrable _ _) (hc' x).aestronglyMeasurable hB intervalIntegrable_const
    (ae_of_all _ fun s _ z _ ↦ hD z s)).2

theorem expQ_moment (x : ℝ) : expQ x=moment 0 x := by
  by_cases hx : x=0
  · simp [hx,expQ_zero,moment]
  rw [expQ_identity hx]
  unfold moment
  simp only [pow_zero,one_mul]
  have h (s : ℝ) : HasDerivAt (fun s ↦ exp (x*s)/x) (exp (x*s)) s := by
    convert (((hasDerivAt_id s).const_mul x).exp.div_const x) using 1
    · rfl
    · simp [hx,mul_comm,id]
  rw [intervalIntegral.integral_eq_sub_of_hasDerivAt (fun s _ ↦ h s)
    (by apply Continuous.intervalIntegrable; fun_prop)]
  simp
  ring

theorem expQ_first_moment (x : ℝ) : HasDerivAt expQ (moment 1 x) x := by
  have h := moment_deriv 0 x
  have he : moment 0=expQ := funext fun x ↦ (expQ_moment x).symm
  rw [he] at h
  exact h
theorem expQ_second_moment (x : ℝ) : HasDerivAt (deriv expQ) (moment 2 x) x := by
  have he : deriv expQ=moment 1 := funext fun x ↦ (expQ_first_moment x).deriv
  rw [he]
  exact moment_deriv 1 x

theorem moment_bounds (j : ℕ) (x : ℝ) :
    0≤moment j x ∧ moment j x≤exp (max x 0) := by
  have h (s : ℝ) (hs : s∈Icc (0:ℝ) 1) : 0≤s^j*exp (x*s) ∧ s^j*exp (x*s)≤exp (max x 0) := by
    have hx : x*s≤max x 0 := by
      by_cases h : 0≤x
      · rw [max_eq_left h]; exact mul_le_of_le_one_right h hs.2
      · rw [max_eq_right (le_of_not_ge h)]; exact mul_nonpos_of_nonpos_of_nonneg (le_of_not_ge h) hs.1
    exact ⟨mul_nonneg (pow_nonneg hs.1 _) (exp_pos _).le,mul_le_mul (pow_le_one₀ hs.1 hs.2) (exp_le_exp.mpr hx) (exp_pos _).le zero_le_one |>.trans_eq (one_mul _)⟩
  unfold moment
  have hi : IntervalIntegrable (fun s : ℝ ↦ s^j*exp (x*s)) volume 0 1 := by apply Continuous.intervalIntegrable; fun_prop
  constructor
  · exact intervalIntegral.integral_nonneg zero_le_one fun s hs ↦ (h s hs).1
  · have H := intervalIntegral.integral_mono_on zero_le_one hi intervalIntegrable_const (fun s hs ↦ (h s hs).2)
    simpa using H

theorem derivative_bounds (x : ℝ) :
    0≤deriv expQ x ∧ deriv expQ x≤exp (max x 0) ∧
      0≤deriv (deriv expQ) x ∧ deriv (deriv expQ) x≤exp (max x 0) := by
  rw [(expQ_first_moment x).deriv,(expQ_second_moment x).deriv]
  exact ⟨(moment_bounds 1 x).1,(moment_bounds 1 x).2,(moment_bounds 2 x).1,(moment_bounds 2 x).2⟩

theorem quotient_identity (x : ℝ) : expQ x+x*deriv expQ x=exp x := by
  by_cases hx : x=0
  · simp [hx,expQ_zero]
  have h := ((hasDerivAt_exp x).sub_const 1).div (hasDerivAt_id x) hx
  have h' : HasDerivAt expQ ((exp x*x-(exp x-1))/x^2) x := by
    apply (h.congr_of_eventuallyEq ?_).congr_deriv
    · simp
    · filter_upwards [eventually_ne_nhds hx] with y hy
      exact expQ_identity hy
  rw [expQ_identity hx,h'.deriv]
  field_simp
  ring

theorem quotient_identity_second (x : ℝ) :
    2*deriv expQ x+x*deriv (deriv expQ) x=exp x := by
  have h := (expQ_first_moment x).add ((hasDerivAt_id x).mul (expQ_second_moment x))
  have he : (fun x ↦ expQ x+x*deriv expQ x)=exp := funext quotient_identity
  have H : HasDerivAt (fun x ↦ expQ x+x*deriv expQ x)
      (2*deriv expQ x+x*deriv (deriv expQ) x) x := by
    apply h.congr_deriv
    rw [(expQ_first_moment x).deriv,(expQ_second_moment x).deriv]
    simp
    ring
  rw [he] at H
  exact H.deriv.symm.trans (hasDerivAt_exp x).deriv

#print axioms derivative_bounds
end Asymptotics.LeftEWExpQuotient
