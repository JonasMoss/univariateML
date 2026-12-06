module

public import Asymptotics.Families.GenBetaMixedContrast

set_option linter.style.header false

@[expose] public section
open Set Real Filter Topology MeasureTheory

namespace Asymptotics.GenBetaGapCurvature

open GenBetaPowerLocal

noncomputable def pole (c d : ℝ) := c*exp (-(c*d))/(1-exp (-(c*d)))

theorem base_pos {c d : ℝ} (hc : 0<c) (hd : 0<d) :
    0<1-exp (-(c*d)) := by
  rw [sub_pos,← exp_zero]
  exact exp_lt_exp.mpr (neg_neg_of_pos (mul_pos hc hd))

theorem pole_eq {c d : ℝ} (hc : 0<c) (hd : 0<d) :
    pole c d=c*Kumar.r c (log d)/d := by
  unfold pole Kumar.r Kumar.base
  rw [exp_log hd]
  field_simp [(base_pos hc hd).ne',hd.ne']

theorem pole_bounds {c d : ℝ} (hc : 0<c) (hd : 0<d) :
    0≤pole c d ∧ pole c d≤d⁻¹ ∧ d⁻¹-pole c d≤c := by
  have H := GenBetaMixedContrast.inverse_residual hc hd
  rw [← pole_eq hc hd] at H
  refine ⟨?_,by linarith [H.1],H.2⟩
  unfold pole
  exact div_nonneg (mul_nonneg hc.le (exp_pos _).le) (base_pos hc hd).le

/-- Exact derivative of the free-power singular factor. -/
theorem pole_deriv {c d : ℝ} (hc : 0<c) (hd : 0<d) :
    HasDerivAt (pole c) (-(pole c d)^2-c*pole c d) d := by
  have he := (((hasDerivAt_id d).const_mul c).neg.exp)
  have h := (he.const_mul c).div ((hasDerivAt_const d (1:ℝ)).sub he)
    (base_pos hc hd).ne'
  convert h using 1
  · rfl
  · unfold pole
    simp only [id_eq, mul_one, zero_sub, Pi.neg_apply, Pi.sub_apply]
    field_simp [(base_pos hc hd).ne']
    ring

/-- Removing the universal inverse-distance pole leaves a curvature
remainder of order inverse *first* moment, not inverse second moment.
This is the key distinction at critical and fractional truths. -/
theorem residual_deriv_bound {c d : ℝ} (hc : 0<c) (hd : 0<d) :
    |deriv (fun x ↦ pole c x-x⁻¹) d|≤3*c/d := by
  have H := ((pole_deriv hc hd).sub ((hasDerivAt_id d).inv hd.ne')).deriv
  change deriv (fun x ↦ pole c x-x⁻¹) d = _ at H
  rw [H]
  obtain ⟨h0,h1,h2⟩ := pole_bounds hc hd
  have h3 : 0≤d⁻¹-pole c d := sub_nonneg.mpr h1
  have he : -(pole c d)^2-c*pole c d-(-1/d^2) =
      (d⁻¹-pole c d)*(d⁻¹+pole c d)-c*pole c d := by
    field_simp [hd.ne']
    ring
  simp only [id_eq] 
  rw [he]
  apply (abs_sub _ _).trans
  rw [abs_of_nonneg (mul_nonneg h3 (add_nonneg (inv_nonneg.mpr hd.le) h0)),
    abs_of_nonneg (mul_nonneg hc.le h0)]
  have h4 := mul_le_mul h2 (show d⁻¹+pole c d≤2*d⁻¹ by linarith) (by positivity) hc.le
  have h5 := mul_le_mul_of_nonneg_left h1 hc.le
  calc
    _ ≤ c*(2*d⁻¹)+c*d⁻¹ := add_le_add h4 h5
    _ = _ := by ring


/-- Derivative of the power score factor with respect to the distance.
The singular inverse terms cancel exactly. -/
theorem power_factor_deriv_bound {c d : ℝ} (hc : 0<c) (hd : 0<d) :
    |deriv (fun x ↦ x*pole c x/c) d|≤1 := by
  have H := ((hasDerivAt_id d).mul (pole_deriv hc hd)).div_const c
  have H' := H.deriv
  change deriv (fun x ↦ x*pole c x/c) d = _ at H'
  rw [H']
  obtain ⟨h0,h1,h2⟩ := pole_bounds hc hd
  have hdP : 0≤d*pole c d := mul_nonneg hd.le h0
  have hdP' : d*pole c d≤1 := by
    have hh := mul_le_mul_of_nonneg_left h1 hd.le
    rwa [mul_inv_cancel₀ hd.ne'] at hh
  have hdR : 0≤d*(c+pole c d)-1 := by
    have hh := mul_le_mul_of_nonneg_left h2 hd.le
    rw [mul_sub,mul_inv_cancel₀ hd.ne'] at hh
    linarith
  have he : let P := pole c d; (1*P+d*(-P^2-c*P))/c=-(P/c)*(d*(c+P)-1) := by
    dsimp
    ring
  change |(1*pole c d+d*(-(pole c d)^2-c*pole c d))/c|≤1
  rw [he,abs_mul,abs_neg,abs_of_nonneg (div_nonneg h0 hc.le),abs_of_nonneg hdR]
  have hD : d*(c+pole c d)-1≤d*c := by nlinarith
  calc
    _ ≤ (pole c d/c)*(d*c) := mul_le_mul_of_nonneg_left hD (div_nonneg h0 hc.le)
    _ = d*pole c d := by field_simp [hc.ne']
    _ ≤ 1 := hdP'

theorem power_factor_lipschitz {c x y : ℝ} (hc : 0<c) (hx : 0<x) (hy : 0<y) :
    |Kumar.r c (log x)-Kumar.r c (log y)|≤|x-y| := by
  let f (d : ℝ) := d*pole c d/c
  have hD (d : ℝ) (hd : d∈Ioi (0:ℝ)) : DifferentiableAt ℝ f d :=
    (((hasDerivAt_id d).mul (pole_deriv hc hd)).div_const c).differentiableAt
  have hB (d : ℝ) (hd : d∈Ioi (0:ℝ)) : ‖deriv f d‖≤1 := by
    rw [Real.norm_eq_abs]
    exact power_factor_deriv_bound hc hd
  have H := Convex.norm_image_sub_le_of_norm_deriv_le hD hB (convex_Ioi _) hy hx
  have he (d : ℝ) (hd : 0<d) : f d=Kumar.r c (log d) := by
    unfold f
    rw [pole_eq hc hd]
    field_simp [hc.ne',hd.ne']
  rw [he x hx,he y hy,one_mul,Real.norm_eq_abs,Real.norm_eq_abs] at H
  exact H

/-- The log-gap correction to the universal logarithmic singularity is
Lipschitz, uniformly in distance with constant equal to the power. -/
theorem log_residual_lipschitz {c x y : ℝ} (hc : 0<c) (hx : 0<x) (hy : 0<y) :
    |(log (Kumar.base c (log x))-log x)-
      (log (Kumar.base c (log y))-log y)|≤c* |x-y| := by
  let f (d : ℝ) := log (1-exp (-(c*d)))-log d
  have hD (d : ℝ) (hd : d∈Ioi (0:ℝ)) : HasDerivAt f (pole c d-d⁻¹) d := by
    have h := ((((hasDerivAt_id d).const_mul c).neg.exp).const_sub 1).log
      (base_pos hc hd).ne'
    have hh := h.sub (hasDerivAt_log (ne_of_gt hd))
    convert hh using 1
    · rfl
    · unfold pole
      simp only [id_eq,mul_one,Pi.neg_apply]
      ring
  have hB (d : ℝ) (hd : d∈Ioi (0:ℝ)) : ‖deriv f d‖≤c := by
    rw [(hD d hd).deriv,Real.norm_eq_abs,abs_of_nonpos (sub_nonpos.mpr (pole_bounds hc hd).2.1)]
    linarith [(pole_bounds hc hd).2.2]
  have H := Convex.norm_image_sub_le_of_norm_deriv_le
    (fun d hd ↦ (hD d hd).differentiableAt) hB (convex_Ioi _) hy hx
  simpa [f,Kumar.base,exp_log hx,exp_log hy,Real.norm_eq_abs] using H


/-- Pointwise score bounds without a first inverse moment. Only the upper
shape carries a logarithmic gap term; the power and lower-shape scores
are Lipschitz in the original log-distance. -/
theorem score_shift_components {p : V} (hp : p∈positiveDomain) {x y : ℝ}
    (hx : 0<x) (hy : 0<y) :
    |score (log x) p 0-score (log y) p 0|≤(p 1+|p 2-1|)* |x-y| ∧
    |score (log x) p 1-score (log y) p 1|≤p 0* |x-y| ∧
    |score (log x) p 2-score (log y) p 2|≤|log x-log y|+p 0* |x-y| := by
  have hR := power_factor_lipschitz hp.1 hx hy
  have hL := log_residual_lipschitz hp.1 hx hy
  constructor
  · simp only [score,Matrix.cons_val_zero,WithLp.ofLp_toLp,exp_log hx,exp_log hy]
    rw [show (p 0)⁻¹-p 1*x+(p 2-1)*Kumar.r (p 0) (log x)-
      ((p 0)⁻¹-p 1*y+(p 2-1)*Kumar.r (p 0) (log y))=
      -p 1*(x-y)+(p 2-1)*(Kumar.r (p 0) (log x)-Kumar.r (p 0) (log y)) by ring]
    apply (abs_add_le _ _).trans
    rw [abs_mul,abs_mul,abs_neg,abs_of_pos hp.2.1]
    nlinarith [mul_le_mul_of_nonneg_left hR (abs_nonneg (p 2-1))]
  constructor
  · simp [score,exp_log hx,exp_log hy]
    rw [show p 0*y-p 0*x = -p 0*(x-y) by ring,
      abs_mul,abs_neg,abs_of_pos hp.1]
  · simp [score]
    rw [show log (Kumar.base (p 0) (log x))-log (Kumar.base (p 0) (log y)) =
      (log x-log y)+((log (Kumar.base (p 0) (log x))-log x)-
        (log (Kumar.base (p 0) (log y))-log y)) by ring]
    exact (abs_add_le _ _).trans (add_le_add_right hL _)


/-- Change of the upper log-gap contrast when the power itself changes.
The bound is linear in both the power difference and endpoint shift. -/
theorem power_log_gap_cross {c C x y : ℝ} (hc : 0<c) (hC : 0<C)
    (hx : 0<x) (hy : 0<y) :
    |(log (Kumar.base C (log x))-log (Kumar.base C (log y)))-
      (log (Kumar.base c (log x))-log (Kumar.base c (log y)))|≤|C-c| * |x-y| := by
  let f (a : ℝ) := log (Kumar.base a (log x))-log (Kumar.base a (log y))
  have hD (a : ℝ) (ha : a∈Ioi (0:ℝ)) :=
    (Kumar.hasDerivAt_log_base ha (log x)).sub (Kumar.hasDerivAt_log_base ha (log y))
  have hB (a : ℝ) (ha : a∈Ioi (0:ℝ)) : ‖deriv f a‖≤|x-y| := by
    have h := (hD a ha).deriv
    change deriv f a = _ at h
    rw [h,Real.norm_eq_abs]
    exact power_factor_lipschitz ha hx hy
  have H := Convex.norm_image_sub_le_of_norm_deriv_le
    (fun a ha ↦ (hD a ha).differentiableAt) hB (convex_Ioi _) hc hC
  simpa [f,Real.norm_eq_abs,mul_comm] using H

/-- Uniform deterministic mixed contrast bound for the physical GenBeta
log-density, allowing all three nuisance coordinates to vary. -/
theorem mixed_log_contrast {p q : V} (hp : p∈positiveDomain) (hq : q∈positiveDomain)
    {x y : ℝ} (hx : 0<x) (hy : 0<y) :
    |(logDensity (log x) q-logDensity (log y) q)-
      (logDensity (log x) p-logDensity (log y) p)|≤
      (|q 0-p 0| * q 1+p 0* |q 1-p 1|+
        |q 2-p 2| * q 0+|p 2-1| * |q 0-p 0|)* |x-y|+
        |q 2-p 2| * |log x-log y| := by
  let U (a : ℝ) := log (Kumar.base a (log x))-log (Kumar.base a (log y))
  have hx' : |U (q 0)|≤|log x-log y|+q 0* |x-y| := by
    have H := log_residual_lipschitz hq.1 hx hy
    have he : U (q 0)=(log x-log y)+(log (Kumar.base (q 0) (log x))-log x-
      (log (Kumar.base (q 0) (log y))-log y)) := by unfold U; ring
    rw [he]
    exact (abs_add_le _ _).trans (add_le_add_right H _)
  have hcross := power_log_gap_cross hp.1 hq.1 hx hy
  have hcross' : |U (q 0)-U (p 0)|≤|q 0-p 0| * |x-y| := hcross
  have he : (logDensity (log x) q-logDensity (log y) q)-
      (logDensity (log x) p-logDensity (log y) p)=
    -((q 0-p 0)*q 1+p 0*(q 1-p 1))*(x-y)+
      (q 2-p 2)*U (q 0)+(p 2-1)*(U (q 0)-U (p 0)) := by
    unfold logDensity U
    rw [exp_log hx,exp_log hy]
    ring
  rw [he]
  have hA : |(q 0-p 0)*q 1+p 0*(q 1-p 1)|≤|q 0-p 0| * q 1+p 0* |q 1-p 1| := by
    apply (abs_add_le _ _).trans_eq
    rw [abs_mul,abs_mul,abs_of_pos hq.2.1,abs_of_pos hp.1]
  -- Use separate triangle bounds to avoid unfolding the universal log term.
  calc
    _ ≤ |-((q 0-p 0)*q 1+p 0*(q 1-p 1))*(x-y)| +
        |(q 2-p 2)*U (q 0)|+|(p 2-1)*(U (q 0)-U (p 0))| := by
      exact (abs_add_le _ _).trans (add_le_add_left (abs_add_le _ _) _)
    _ ≤ (|q 0-p 0| * q 1+p 0* |q 1-p 1|)* |x-y|+
        |q 2-p 2| *(|log x-log y|+q 0* |x-y|)+
        |p 2-1| *(|q 0-p 0| * |x-y|) := by
      rw [abs_mul,abs_neg,abs_mul,abs_mul]
      exact add_le_add (add_le_add (mul_le_mul_of_nonneg_right hA (abs_nonneg _))
        (mul_le_mul_of_nonneg_left hx' (abs_nonneg _)))
        (mul_le_mul_of_nonneg_left hcross' (abs_nonneg _))
    _ = _ := by ring

end Asymptotics.GenBetaGapCurvature
