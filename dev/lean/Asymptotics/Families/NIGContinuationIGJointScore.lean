module

public import Asymptotics.Families.NIGContinuationIGInformation

set_option linter.style.header false

@[expose] public section
open Real Filter Topology Set
open Asymptotics.NIGBoundaryIGSeam Asymptotics.NIGContinuationIGInformation
namespace Asymptotics.NIGContinuationIGJointScore

/-- Joint derivative of the smooth IG seam in the shape, tempering,
physical threshold, and inward noise coordinates. -/
theorem smooth_joint_derivative {h t x : ℝ} (hh : 0<h) (ht : 0<t) (hx : 0<x)
    (a b c d : ℝ) :
    HasDerivAt (fun s : ℝ ↦ smoothNoise (h+a*s) (t+b*s) (d*s) (x-c*s))
      (a*shapeScore h t x+b*rateScore h t x+c*locationScore h t x+d*noiseScore h t x) 0 := by
  let H (s : ℝ) := h+a*s
  let T (s : ℝ) := t+b*s
  let R (s : ℝ) := d*s
  let Y (s : ℝ) := x-c*s
  have hH : HasDerivAt H a 0 := by unfold H; simpa using ((hasDerivAt_id (0:ℝ)).const_mul a).const_add h
  have hT : HasDerivAt T b 0 := by unfold T; simpa using ((hasDerivAt_id (0:ℝ)).const_mul b).const_add t
  have hR : HasDerivAt R d 0 := by unfold R; simpa using (hasDerivAt_id (0:ℝ)).const_mul d
  have hY : HasDerivAt Y (-c) 0 := by unfold Y; simpa using ((hasDerivAt_id (0:ℝ)).const_mul c).const_sub x
  have hH0 : H 0=h := by simp [H]
  have hT0 : T 0=t := by simp [T]
  have hR0 : R 0=0 := by simp [R]
  have hY0 : Y 0=x := by simp [Y]
  have hQ := ((hH.mul hR).add (hY.pow 2)).sqrt (by simp [hH0,hR0,hY0,hx.ne'])
  have hQ0 : sqrt (H 0*R 0+(Y 0)^2)=x := by simp [hH0,hR0,hY0,sqrt_sq hx.le]
  have hQ' : HasDerivAt (fun s ↦ Q (H s) (R s) (Y s)) ((h*d-2*x*c)/(2*x)) 0 := by
    convert hQ using 1
    · rfl
    · simp [hH0,hR0,hY0,sqrt_sq hx.le]
      ring
  have hQ0' : Q (H 0) (R 0) (Y 0)=x := hQ0
  have hlogH := (hH.div_const (2*π)).log (by rw [hH0]; positivity)
  have hlogQ := hQ'.log (by rw [hQ0']; exact hx.ne')
  have hD := hQ'.add hY
  have hF := hH.div hD (by change Q (H 0) (R 0) (Y 0)+Y 0≠0; rw [hQ0',hY0]; positivity)
  have hG := ((((hH.mul hT).const_mul 2).sub ((hH.mul (hT.pow 2)).mul hR))).sqrt
    (by change 2*(H 0*T 0)-H 0*(T 0)^2*R 0≠0; rw [hH0,hT0,hR0,mul_zero,sub_zero]; positivity)
  have hB := (hR.const_mul 3).div (hQ'.const_mul 8) (by simp [hQ0']; positivity)
  have hA := (((((hlogH.div_const 2).sub ((hlogQ.const_mul 3).div_const 2)).sub hF).sub
    (hT.mul hY)).add hG).add hB
  convert hA using 1
  · funext s
    simp [smoothNoise,H,T,R,Y,Pi.add_apply,Pi.sub_apply,Pi.mul_apply,Pi.div_apply,Pi.pow_apply]
    <;> ring
  · have hQ00 : Q h 0 x=x := by simp [Q,sqrt_sq hx.le]
    simp only [Pi.add_apply,Pi.sub_apply,Pi.mul_apply,Pi.pow_apply,hH0,hT0,hR0,hY0,hQ00,
      shapeScore,rateScore,locationScore,noiseScore,mul_zero,zero_mul,add_zero,sub_zero]
    rw [show 2*(h*t)=2*h*t by ring]
    norm_num only [Nat.cast_ofNat,Nat.reduceSub,pow_one]
    field_simp
    <;> ring

/-- The joint score is the actual one-sided NIG log-density derivative,
not merely the derivative of an auxiliary smooth expression. -/
theorem joint_score_limit {h t x : ℝ} (hh : 0<h) (ht : 0<t) (hx : 0<x)
    (a b c d : ℝ) (hd : 0<d) :
    Tendsto (fun s : ℝ ↦
      (log (UnivariateML.NIGCollapse.density (1/(d*s)) (1/(d*s)-(t+b*s))
        (sqrt ((h+a*s)*(d*s))) (x-c*s))-log (UnivariateML.NIGFaces.igDensity h t x))/s)
      (𝓝[>] 0) (𝓝 (a*shapeScore h t x+b*rateScore h t x+
        c*locationScore h t x+d*noiseScore h t x)) := by
  let F (s : ℝ) := smoothNoise (h+a*s) (t+b*s) (d*s) (x-c*s)
  have hF0 : F 0=log (UnivariateML.NIGFaces.igDensity h t x) := by
    dsimp [F]
    simp only [mul_zero,add_zero,sub_zero]
    exact (smooth_eq hh hx le_rfl).trans (smooth_zero hh ht hx)
  have hdF := (smooth_joint_derivative hh ht hx a b c d).hasDerivWithinAt (s:=Ioi (0:ℝ))
  have hslope := (hasDerivWithinAt_iff_tendsto_slope' (by simp : (0:ℝ)∉Ioi 0)).mp hdF
  have hup : Tendsto (fun s ↦ (F s-F 0)/s) (𝓝[>] 0)
      (𝓝 (a*shapeScore h t x+b*rateScore h t x+c*locationScore h t x+d*noiseScore h t x)) := by
    apply hslope.congr
    intro s
    rw [slope_def_field,sub_zero]
  have hs : Tendsto (fun s : ℝ ↦ s) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have hH : Tendsto (fun s : ℝ ↦ h+a*s) (𝓝[>] 0) (𝓝 h) := by simpa using (hs.const_mul a).const_add h
  have hT : Tendsto (fun s : ℝ ↦ t+b*s) (𝓝[>] 0) (𝓝 t) := by simpa using (hs.const_mul b).const_add t
  have hY : Tendsto (fun s : ℝ ↦ x-c*s) (𝓝[>] 0) (𝓝 x) := by simpa using (hs.const_mul c).const_sub x
  have hR : Tendsto (fun s : ℝ ↦ d*s) (𝓝[>] 0) (𝓝 0) := by simpa using hs.const_mul d
  have htr : ∀ᶠ s in 𝓝[>] 0,(t+b*s)*(d*s)<2 := by
    have H := hT.mul hR
    simp only [mul_zero] at H
    exact H.eventually (Iio_mem_nhds (by norm_num))
  have hQ : Tendsto (fun s : ℝ ↦ Q (h+a*s) (d*s) (x-c*s)) (𝓝[>] 0) (𝓝 x) := by
    have H := ((hH.mul hR).add (hY.pow 2)).sqrt
    simpa only [Q,mul_zero,zero_add,sqrt_sq hx.le] using H
  have hrem : Tendsto (fun s : ℝ ↦ 33*d^2*s/(128*(Q (h+a*s) (d*s) (x-c*s))^2))
      (𝓝[>] 0) (𝓝 0) := by
    have H := (hs.const_mul (33*d^2)).div ((hQ.pow 2).const_mul 128) (by positivity)
    simp only [mul_zero,zero_div] at H
    exact H.congr fun _ ↦ rfl
  have hlo := hup.sub hrem
  rw [sub_zero] at hlo
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hlo hup
  · filter_upwards [self_mem_nhdsWithin,hH.eventually (Ioi_mem_nhds hh),
      hT.eventually (Ioi_mem_nhds ht),hY.eventually (Ioi_mem_nhds hx),htr] with s hs hH hT hY htr
    have hs' : 0<s := hs
    have hr : 0<d*s := mul_pos hd hs'
    have H := (log_density_error hH hT hr hY htr).1
    rw [←hF0]
    apply (le_div_iff₀ hs').mpr
    have hcancel : ((F s-F 0)/s-33*d^2*s/(128*(Q (h+a*s) (d*s) (x-c*s))^2))*s =
        F s-F 0-33*(d*s)^2/(128*(Q (h+a*s) (d*s) (x-c*s))^2) := by
      have hQp : 0<Q (h+a*s) (d*s) (x-c*s) := by unfold Q; positivity
      field_simp [hs'.ne',hQp.ne']
    rw [hcancel]
    have hEq : F s=smoothLog (h+a*s) (t+b*s) (d*s) (x-c*s) := smooth_eq hH hY hr.le
    rw [hEq]
    linarith
  · filter_upwards [self_mem_nhdsWithin,hH.eventually (Ioi_mem_nhds hh),
      hT.eventually (Ioi_mem_nhds ht),hY.eventually (Ioi_mem_nhds hx),htr] with s hs hH hT hY htr
    have hs' : 0<s := hs
    have hr : 0<d*s := mul_pos hd hs'
    rw [←hF0]
    apply div_le_div_of_nonneg_right _ hs'.le
    have hEq : F s=smoothLog (h+a*s) (t+b*s) (d*s) (x-c*s) := smooth_eq hH hY hr.le
    rw [hEq]
    exact sub_le_sub_right (log_density_error hH hT hr hY htr).2 _

#print axioms joint_score_limit
#print axioms smooth_joint_derivative
end Asymptotics.NIGContinuationIGJointScore
end
