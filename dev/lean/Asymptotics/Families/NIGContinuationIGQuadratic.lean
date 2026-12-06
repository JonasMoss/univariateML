module

public import Asymptotics.Families.NIGContinuationJet
public import Asymptotics.Families.NIGContinuationIGJointScore
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Real Filter Topology Asymptotics
open Asymptotics.NIGContinuationJet Asymptotics.NIGBoundaryIGSeam
open Asymptotics.NIGContinuationIGInformation
open UnivariateML.NIGCollapse UnivariateML.NIGExponent UnivariateML.NIGBessel
namespace Asymptotics.NIGContinuationIGQuadratic

noncomputable def smoothJoint (h t a b c d s x : ℝ) :=
  smoothNoise (h+a*s) (t+b*s) (d*s) (x-c*s)-
  3*(d*s)^2/(16*(Q (h+a*s) (d*s) (x-c*s))^2)

noncomputable def second (h t a b c d x : ℝ) :=
  let q1 := (h*d-2*x*c)/(2*x)
  let q2 := (a*d+c^2)/x-(h*d-2*x*c)^2/(4*x^3)
  let u := q1-c
  let S := sqrt (2*h*t)
  let g1 := 2*(a*t+h*b)-h*t^2*d
  let g2 := 4*a*b-2*d*(a*t^2+2*h*t*b)
  (-a^2/(2*h^2)-3*(q2/x-q1^2/x^2)/2-
    (h*(u^2/(4*x^3)-q2/(4*x^2))-2*a*u/(4*x^2))+
    2*b*c+g2/(2*S)-g1^2/(4*S^3)-3*d*q1/(4*x^2)-3*d^2/(8*x^2))

/-- Full four-coordinate deterministic second-order jet on the positive
IG support, including the location/noise cross terms. -/
theorem smooth_joint_jet {h t x : ℝ} (hh : 0<h) (ht : 0<t) (hx : 0<x)
    (a b c d : ℝ) :
    Jet (fun s ↦ smoothJoint h t a b c d s x)
      (log (UnivariateML.NIGFaces.igDensity h t x))
      (a*shapeScore h t x+b*rateScore h t x+c*locationScore h t x+d*noiseScore h t x)
      (second h t a b c d x) := by
  let H (s : ℝ) := h+a*s
  let T (s : ℝ) := t+b*s
  let R (s : ℝ) := d*s
  let Y (s : ℝ) := x-c*s
  have jH : Jet H h a 0 := by
    convert add (const h) (mul (const a) identity) using 1 <;> norm_num [H]
  have jT : Jet T t b 0 := by
    convert add (const t) (mul (const b) identity) using 1 <;> norm_num [T]
  have jR : Jet R 0 d 0 := by
    convert mul (const d) identity using 1 <;> norm_num [R]
  have jY : Jet Y x (-c) 0 := by
    convert sub (const x) (mul (const c) identity) using 1 <;> norm_num [Y]
  let q1 := (h*d-2*x*c)/(2*x)
  let q2 := (a*d+c^2)/x-(h*d-2*x*c)^2/(4*x^3)
  have jQ : Jet (fun s ↦ Q (H s) (R s) (Y s)) x q1 q2 := by
    have j := sqrt (add (mul jH jR) (mul jY jY)) (by positivity)
    convert j using 1
    · funext s
      unfold Q
      ring
    all_goals simp only [mul_zero,zero_mul,zero_add,add_zero,←sq,sqrt_sq hx.le,q1,q2] <;> ring
  have jlogH := log (mul (const (1/(2*π))) jH) (by positivity)
  have jlogQ := log jQ hx.ne'
  have jDen := add jQ jY
  have jF := mul jH (inv jDen (by positivity))
  have jG := sqrt (sub (mul (const 2) (mul jH jT))
    (mul (mul jH (mul jT jT)) jR)) (by simp; positivity)
  have jB := mul (mul (const (3/8)) jR) (inv jQ hx.ne')
  have jB2 := mul (mul (const (3/16)) (mul jR jR))
    (inv (mul jQ jQ) (by positivity))
  have j := sub (add (add (sub (sub (sub (mul (const (1/2)) jlogH)
    (mul (const (3/2)) jlogQ)) jF) (mul jT jY)) jG) jB) jB2
  convert j using 1
  · funext s
    unfold smoothJoint smoothNoise
    simp only [H,T,R,Y]
    ring
  · rw [←smooth_zero hh ht hx,←smooth_eq hh hx le_rfl]
    unfold smoothNoise
    simp [Q,sqrt_sq hx.le]
    ring_nf
    rw [show h*t*2=2*(h*t) by ring,sqrt_mul (by norm_num : (0:ℝ)≤2)]
  · have hQ0 : Q h 0 x=x := by simp [Q,sqrt_sq hx.le]
    simp only [shapeScore,rateScore,locationScore,noiseScore,q1,q2,mul_zero,zero_mul,
      zero_add,add_zero,sub_zero,zero_sub]
    rw [show 2*(h*t)=2*h*t by ring]
    field_simp
    ring
  · unfold second
    simp only [q1,q2,mul_zero,zero_mul,zero_add,add_zero,sub_zero,zero_sub]
    rw [show 2*(h*t)=2*h*t by ring]
    field_simp
    ring

/-- Exact positive-support second-order approximation with an inverse
third-moment envelope. -/
theorem second_order_error {h t r y : ℝ} (hh : 0<h) (ht : 0<t) (hr : 0<r)
    (hy : 0<y) (htr : t*r<2) (hry : r≤y) :
    |log (density (1/r) (1/r-t) (sqrt (h*r)) y)-
      (smoothNoise h t r y-3*r^2/(16*(Q h r y)^2))|≤r^3/y^3 := by
  have hQ : 0<Q h r y := by unfold Q; positivity
  have hQ2 : (Q h r y)^2=h*r+y^2 := sq_sqrt (by positivity)
  have hq : q (sqrt (h*r)) y=Q h r y := by
    unfold q Q
    rw [sq_sqrt (by positivity)]
  have hscale : (1/r)*(sqrt (h*r))^2=h := by
    rw [sq_sqrt (by positivity)]
    field_simp
  have hnorm : sqrt (h*r)*sqrt ((1/r)^2-(1/r-t)^2)=sqrt (2*h*t-h*t^2*r) := by
    rw [← sqrt_mul (by positivity)]
    congr 1
    field_simp
    ring
  have hrat : (Q h r y-y)/r=h/(Q h r y+y) := by
    apply (div_eq_div_iff hr.ne' (add_pos hQ hy).ne').mpr
    nlinarith only [hQ2]
  have hexp : exponent (1/r) (1/r-t) (sqrt (h*r)) y =
      h/(Q h r y+y)+t*y-sqrt (2*h*t-h*t^2*r) := by
    unfold exponent
    rw [hq,hnorm,← hrat]
    ring
  have hz : 0<(1/r)*Q h r y := by positivity
  rw [density_eq_normalized (by positivity) (by positivity),hq,hscale,hexp,
    log_mul (by positivity) (zero_lt_one.trans_le (normalized_bounds hz).1).ne',
    log_mul (by positivity) (exp_pos _).ne',log_exp,log_sqrt (by positivity)]
  rw [smooth_eq hh hy hr.le]
  unfold smoothLog
  convert bessel_cubic hh hr hry using 1
  ring

theorem smooth_joint_expansion {h t x : ℝ} (hh : 0<h) (ht : 0<t) (hx : 0<x)
    (a b c d : ℝ) :
    (fun s ↦ smoothJoint h t a b c d s x-log (UnivariateML.NIGFaces.igDensity h t x)-
      (a*shapeScore h t x+b*rateScore h t x+c*locationScore h t x+d*noiseScore h t x)*s-
      second h t a b c d x/2*s^2) =o[𝓝 (0:ℝ)] (fun s ↦ s^2) :=
  expansion (smooth_joint_jet hh ht hx a b c d)

theorem actual_joint_expansion {h t x : ℝ} (hh : 0<h) (ht : 0<t) (hx : 0<x)
    (a b c d : ℝ) (hd : 0<d) :
    (fun s ↦ log (density (1/(d*s)) (1/(d*s)-(t+b*s))
        (sqrt ((h+a*s)*(d*s))) (x-c*s))-
      log (UnivariateML.NIGFaces.igDensity h t x)-
      (a*shapeScore h t x+b*rateScore h t x+c*locationScore h t x+d*noiseScore h t x)*s-
      second h t a b c d x/2*s^2) =o[𝓝[>] (0:ℝ)] (fun s ↦ s^2) := by
  let F (s : ℝ) := log (density (1/(d*s)) (1/(d*s)-(t+b*s))
    (sqrt ((h+a*s)*(d*s))) (x-c*s))
  have hS := (smooth_joint_expansion hh ht hx a b c d).mono
    (show 𝓝[>] (0:ℝ)≤𝓝 0 from nhdsWithin_le_nhds)
  have hs : Tendsto (fun s : ℝ ↦ s) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have hH : Tendsto (fun s : ℝ ↦ h+a*s) (𝓝[>] 0) (𝓝 h) := by simpa using (hs.const_mul a).const_add h
  have hT : Tendsto (fun s : ℝ ↦ t+b*s) (𝓝[>] 0) (𝓝 t) := by simpa using (hs.const_mul b).const_add t
  have hY : Tendsto (fun s : ℝ ↦ x-c*s) (𝓝[>] 0) (𝓝 x) := by simpa using (hs.const_mul c).const_sub x
  have hR : Tendsto (fun s : ℝ ↦ d*s) (𝓝[>] 0) (𝓝 0) := by simpa using hs.const_mul d
  have htr : ∀ᶠ s in 𝓝[>] 0,(t+b*s)*(d*s)<2 := by
    have H := hT.mul hR
    simp only [mul_zero] at H
    exact H.eventually (Iio_mem_nhds (by norm_num))
  have hry : ∀ᶠ s in 𝓝[>] 0,d*s≤x-c*s := by
    have H := hY.sub hR
    simp only [sub_zero] at H
    filter_upwards [H.eventually (Ioi_mem_nhds hx)] with s hs
    exact (sub_pos.mp hs).le
  have hdiff : (fun s ↦ F s-smoothJoint h t a b c d s x)=o[𝓝[>] (0:ℝ)] (fun s ↦ s^2) := by
    apply (isLittleO_iff_tendsto' (by
      filter_upwards [self_mem_nhdsWithin] with s hs he
      exact ((pow_ne_zero 2 (show 0<s from hs).ne') he).elim)).2
    have hrem : Tendsto (fun s : ℝ ↦ d^3*s/(x-c*s)^3) (𝓝[>] 0) (𝓝 0) := by
      have H := (hs.const_mul (d^3)).div (hY.pow 3) (pow_ne_zero _ hx.ne')
      simp only [mul_zero,zero_div] at H
      exact H.congr fun _ ↦ rfl
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (by simpa using hrem.neg) hrem
    · filter_upwards [self_mem_nhdsWithin,hH.eventually (Ioi_mem_nhds hh),
        hT.eventually (Ioi_mem_nhds ht),hY.eventually (Ioi_mem_nhds hx),htr,hry]
        with s hs hH hT hY htr hry
      have hsp : 0<s := hs
      have H := second_order_error hH hT (mul_pos hd hsp) hY htr hry
      change - (d^3*s/(x-c*s)^3)≤(F s-smoothJoint h t a b c d s x)/s^2
      apply (le_div_iff₀ (pow_pos hsp 2)).mpr
      change _≤F s-smoothJoint h t a b c d s x
      have he : -(d^3*s/(x-c*s)^3)*s^2= -((d*s)^3/(x-c*s)^3) := by ring
      rw [he]
      exact (abs_le.mp H).1
    · filter_upwards [self_mem_nhdsWithin,hH.eventually (Ioi_mem_nhds hh),
        hT.eventually (Ioi_mem_nhds ht),hY.eventually (Ioi_mem_nhds hx),htr,hry]
        with s hs hH hT hY htr hry
      have hsp : 0<s := hs
      have H := second_order_error hH hT (mul_pos hd hsp) hY htr hry
      change (F s-smoothJoint h t a b c d s x)/s^2≤d^3*s/(x-c*s)^3
      apply (div_le_iff₀ (pow_pos hsp 2)).mpr
      have he : d^3*s/(x-c*s)^3*s^2=(d*s)^3/(x-c*s)^3 := by ring
      rw [he]
      exact (abs_le.mp H).2
  have H := hdiff.add hS
  convert H using 1
  funext s
  unfold F
  ring

#print axioms actual_joint_expansion
#print axioms second_order_error
#print axioms smooth_joint_expansion
#print axioms smooth_joint_jet
end Asymptotics.NIGContinuationIGQuadratic
end
