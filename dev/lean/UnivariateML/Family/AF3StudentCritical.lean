module

public import UnivariateML.Family.AF3StudentGamma
public import UnivariateML.Family.AF3StudentEndpoints

/-! At minority mass one third, the half profile strictly decreases
from the shape-two collapse height. -/

@[expose] public section

namespace UnivariateML.AF3StudentCritical

open Real Set Filter MeasureTheory
open scoped Topology

noncomputable section

/-- Optimized mean log half height with off-endpoint mass `h` at
distance `d`. At a zero width-score root the expression is its limit. -/
def profiledHalf (h d q : ℝ) : ℝ :=
  let r := h*(q+1)-1
  TwoPieceStudent.logPeak q-log d+(r*log r-(1+r)*log (1+r))/2

/-- The half-Student peak at shape two in denominator-width units is one. -/
theorem logPeak_two : TwoPieceStudent.logPeak 2 = 0 := by
  unfold TwoPieceStudent.logPeak TDist.logNormalizer
  have hG : Gamma (3/2) = sqrt π/2 := by
    rw [show (3/2 : ℝ) = 1/2+1 by norm_num, Gamma_add_one (by norm_num),Gamma_one_half_eq]
    ring
  rw [show ((2 : ℝ)+1)/2=3/2 by norm_num,show (2 : ℝ)/2=1 by norm_num,
    hG,Gamma_one,log_one,log_div (sqrt_pos.mpr pi_pos).ne' two_ne_zero,
    log_sqrt pi_pos.le,log_mul two_ne_zero pi_ne_zero]
  ring

private theorem kernel_le {q : ℝ} (hq : 1/2 < q) :
    (∫ u in Ioi (0 : ℝ), exp (-q*u)/(1+exp (-u))) ≤ 1/(2*q-1) := by
  let f (u : ℝ) := exp (-q*u)/(1+exp (-u))
  let g (u : ℝ) := (1/2)*exp (-(q-1/2)*u)
  have hgi : IntegrableOn g (Ioi 0) :=
    (integrableOn_exp_mul_Ioi (by linarith : -(q-1/2) < 0) 0).const_mul _
  have hfg (u : ℝ) : f u ≤ g u := by
    have he : exp (-u/2)^2=exp (-u) := by
      rw [← exp_nat_mul]
      congr 1
      ring
    have he' : exp (-(q-1/2)*u)*exp (-u/2)=exp (-q*u) := by
      rw [← exp_add]
      congr 1
      ring
    have h := sq_nonneg (exp (-u/2)-1)
    rw [sub_sq,he] at h
    have h' := mul_le_mul_of_nonneg_left (show exp (-u/2) ≤ (1+exp (-u))/2 by linarith)
      (exp_pos (-(q-1/2)*u)).le
    rw [he'] at h'
    apply (div_le_iff₀ (by positivity : 0 < 1+exp (-u))).mpr
    unfold g
    convert h' using 1 <;> ring
  have hfi : IntegrableOn f (Ioi 0) := by
    have hc : Continuous f := by
      unfold f
      apply Continuous.div (by fun_prop) (by fun_prop)
      intro u
      positivity
    exact hgi.mono' hc.aestronglyMeasurable (.of_forall fun u ↦ by
      rw [Real.norm_of_nonneg (show 0 ≤ f u by unfold f; positivity)]
      exact hfg u)
  calc
    _ ≤ ∫ u in Ioi (0 : ℝ), g u := integral_mono hfi hgi hfg
    _ = _ := by
      unfold g
      rw [integral_const_mul,integral_exp_mul_Ioi (by linarith : -(q-1/2) < 0)]
      simp only [mul_zero,exp_zero]
      field_simp [show q-1/2 ≠ 0 by linarith] <;> ring

/-- Shape derivative after optimizing the denominator width. -/
theorem profile_deriv {h d q : ℝ} (hq : 0 < q) (hr : 0 < h*(q+1)-1) :
    HasDerivAt (profiledHalf h d)
      ((∫ u in Ioi (0 : ℝ), exp (-q*u)/(1+exp (-u))) +
        h/2*(log (h*(q+1)-1)-log (h*(q+1)))) q := by
  let r (q : ℝ) := h*(q+1)-1
  have hR : 0 < 1+r q := by dsimp [r]; linarith
  have h' : HasDerivAt r h q := by
    convert (((hasDerivAt_id q).add_const 1).const_mul h).sub_const 1 using 1
    · funext u
      simp only [r,id_eq]
    · ring
  have h'' := h'.const_add 1
  have h₁ := h'.mul (h'.log hr.ne')
  have h₂ := h''.mul (h''.log hR.ne')
  have hz := ((AF3StudentGamma.denominator_peak_derivative hq).sub_const (log d)).add
    ((h₁.sub h₂).div_const 2)
  have he₁ : r q*(h/r q)=h := by
    rw [← mul_div_assoc,mul_div_cancel_left₀ _ (show r q ≠ 0 from hr.ne')]
  have he₂ : (1+r q)*(h/(1+r q))=h := by
    rw [← mul_div_assoc,mul_div_cancel_left₀ _ hR.ne']
  have he :
      (h*log (r q)+r q*(h/r q)-(h*log (1+r q)+(1+r q)*(h/(1+r q))))/2 =
        h/2*(log (h*(q+1)-1)-log (h*(q+1))) := by
    rw [he₁,he₂]
    simp only [r,show 1+(h*(q+1)-1)=h*(q+1) by ring]
    ring
  rwa [he] at hz

private theorem critical_derivative_neg {q d : ℝ} (hq : 2 < q) :
    deriv (profiledHalf (1/3) d) q < 0 := by
  have h := profile_deriv (d := d) (show 0 < q by linarith)
    (show 0 < (1/3 : ℝ)*(q+1)-1 by linarith)
  rw [h.deriv]
  let z : ℝ := 3/(2*q-1)
  have hden : 0 < 2*q-1 := by linarith
  have hz : 0 < z := div_pos (by norm_num) hden
  have hz' : z < 1 := (div_lt_one hden).mpr (by linarith)
  have he : (1+z)/(1-z) = ((1/3)*(q+1))/((1/3)*(q+1)-1) := by
    apply (div_eq_div_iff (sub_pos.mpr hz').ne'
      (show (1/3:ℝ)*(q+1)-1 ≠ 0 by intro hx; linarith)).mpr
    dsimp [z]
    field_simp [hden.ne'] <;> ring
  have hlog := sum_range_le_log_div hz.le hz' 2
  rw [he,log_div (by positivity : (1/3 : ℝ)*(q+1) ≠ 0)
    (show (1/3 : ℝ)*(q+1)-1 ≠ 0 by intro h0; linarith)] at hlog
  norm_num [Finset.sum_range_succ] at hlog
  have hz₃ : 0 < z^3 := by positivity
  have hz'' : z=3*(1/(2*q-1)) := by dsimp [z]; ring
  linarith only [hlog,hz₃,hz'',kernel_le (show 1/2 < q by linarith)]

/-- At minority mass one third the optimized finite shape profile is
strictly below the joint half-collapse height `-log d`. -/
theorem critical_profile {d q : ℝ} (hq : 2 < q) :
    profiledHalf (1/3) d q < -log d := by
  have hc : ContinuousOn (profiledHalf (1/3) d) (Ici 2) := by
    intro a ha
    let r (t : ℝ) := (1/3 : ℝ)*(t+1)-1
    have hr : Continuous r := by unfold r; fun_prop
    have ha' : 0 < a := (show (0 : ℝ) < 2 by norm_num).trans_le ha
    have hpeak := (AF3StudentGamma.denominator_peak_derivative ha').continuousAt
    have hneg : ContinuousAt (fun a ↦ r a*log (r a)) a :=
      continuous_mul_log.continuousAt.comp hr.continuousAt
    have hpos : ContinuousAt (fun a ↦ (1+r a)*log (1+r a)) a :=
      continuous_mul_log.continuousAt.comp (continuousAt_const.add hr.continuousAt)
    exact ((hpeak.sub continuousAt_const).add ((hneg.sub hpos).div_const 2)).continuousWithinAt
  have hm : StrictAntiOn (profiledHalf (1/3) d) (Ici 2) := by
    apply strictAntiOn_of_deriv_neg (convex_Ici _) hc
    rw [interior_Ici]
    exact fun _ h ↦ critical_derivative_neg h
  have he : profiledHalf (1/3) d 2 = -log d := by
    norm_num [profiledHalf,logPeak_two]
  rw [← he]
  exact hm le_rfl hq.le hq

/-- The normal half log height in ordinary-width units. -/
def normalHalf (h d s : ℝ) : ℝ :=
  log 2-log (2*π)/2-log s-(h*d^2)/(2*s^2)

/-- Both optimized endpoint widths and the exact comparison between
their log heights, including equality. -/
theorem optimized_endpoints {h d : ℝ} (hd : 0 < d) (hh : 1/3 < h) :
    let a := d*sqrt (3*h-1)
    let b := d*sqrt h
    IsMaxOn (AF3StudentEndpoints.half (TwoPieceStudent.logPeak 2) h d 2) (Ioi 0) a ∧
    IsMaxOn (normalHalf h d) (Ioi 0) b ∧
    2*(AF3StudentEndpoints.half (TwoPieceStudent.logPeak 2) h d 2 a-normalHalf h d b) =
      AF3StudentEndpoints.endpointDifference h := by
  intro a b
  have hh₀ : 0 < h := by linarith
  have ha : 0 < h*((2 : ℝ)+1)-1 := by linarith
  obtain ⟨_,haMax,haVal⟩ := AF3StudentEndpoints.student_width_profile
    (C := TwoPieceStudent.logPeak 2) (q := 2) hd ha
  have hA : a = d*sqrt (h*((2 : ℝ)+1)-1) := by
    dsimp [a]
    congr 2
    ring
  have hB : 0 < b := mul_pos hd (sqrt_pos.mpr hh₀)
  have hQ : 0 < h*d^2 := by positivity
  have hQ' : b^2=h*d^2 := by
    dsimp [b]
    rw [mul_pow,sq_sqrt hh₀.le]
    ring
  have hbVal : normalHalf h d b =
      log 2-log (2*π)/2-log (h*d^2)/2-1/2 := by
    unfold normalHalf
    rw [hQ',show (h*d^2)/(2*(h*d^2))=1/2 by field_simp [hQ.ne']]
    have hl : log (h*d^2) = 2*log b := by rw [← hQ',log_pow]; norm_num
    rw [hl]
    ring
  refine ⟨by rw [hA]; exact haMax, ?_,?_⟩
  · intro s hs
    change normalHalf h d s ≤ normalHalf h d b
    rw [hbVal]
    have h := AF3Bounds.normal_width hQ hs
    unfold normalHalf
    linarith only [h]
  · rw [hA,haVal,hbVal,logPeak_two,AF3StudentEndpoints.endpointDifference,
      log_mul hh₀.ne' (by positivity : d^2 ≠ 0),log_pow,
      log_mul two_ne_zero pi_ne_zero,
      log_div (mul_pos pi_pos hh₀).ne' two_ne_zero,log_mul pi_ne_zero hh₀.ne']
    rw [show h*((2 : ℝ)+1)-1=3*h-1 by ring]
    ring


end
end UnivariateML.AF3StudentCritical
end
