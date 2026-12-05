module

public import Asymptotics.Families.NIGBoundaryBesselSecond
public import UnivariateML.Family.NIGFaces
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Real Filter Topology Set
namespace Asymptotics.NIGBoundaryIGSeam
open UnivariateML.NIGCollapse UnivariateML.NIGFaces UnivariateML.NIGExponent
open UnivariateML.NIGBessel

noncomputable def Q (h r y : ℝ) := sqrt (h*r+y^2)

/-- Smooth proxy to the IG face log-density, with noise coordinate r=1/alpha. -/
noncomputable def smoothLog (h t r y : ℝ) :=
  log (h/(2*π*(Q h r y)^3))/2 - h/(Q h r y+y)-t*y+
    sqrt (2*h*t-h*t^2*r)+3*r/(8*Q h r y)

/-- Exact log contrast in the IG chart, except for the bounded Bessel
seam remainder. Requires only a positive observed side distance. -/
theorem log_density_error {h t r y : ℝ} (hh : 0<h) (ht : 0<t) (hr : 0<r)
    (hy : 0<y) (htr : t*r<2) :
    smoothLog h t r y-33*r^2/(128*(Q h r y)^2) ≤
      log (density (1/r) (1/r-t) (sqrt (h*r)) y) ∧
      log (density (1/r) (1/r-t) (sqrt (h*r)) y) ≤ smoothLog h t r y := by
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
  have hb := NIGBoundaryBessel.log_normalized_first_order hz
  have hb1 : 3/(8*((1/r)*Q h r y))=3*r/(8*Q h r y) := by field_simp
  have hb2 : 33/(128*((1/r)*Q h r y)^2)=33*r^2/(128*(Q h r y)^2) := by field_simp
  rw [hb1,hb2] at hb
  rw [density_eq_normalized (by positivity) (by positivity),hq,hscale,hexp,
    log_mul (by positivity) (zero_lt_one.trans_le (normalized_bounds hz).1).ne',
    log_mul (by positivity) (exp_pos _).ne',log_exp,log_sqrt (by positivity)]
  unfold smoothLog
  exact ⟨by linarith [hb.1],by linarith [hb.2]⟩

/-- The right-side IG face log likelihood itself at zero noise. -/
theorem smooth_zero {h t y : ℝ} (hh : 0<h) (ht : 0<t) (hy : 0<y) :
    smoothLog h t 0 y=log (igDensity h t y) := by
  unfold smoothLog Q igDensity
  rw [ite_eq_left hy, log_mul (by positivity) (exp_pos _).ne',log_exp,
    log_sqrt (by positivity)]
  simp [sqrt_sq hy.le]
  ring

/-- An ambient smooth extension around zero; valid on the positive
support and equal to smoothLog for nonnegative r. -/
noncomputable def smoothNoise (h t r y : ℝ) :=
  log (h/(2*π))/2-3*log (Q h r y)/2-h/(Q h r y+y)-t*y+
    sqrt (2*h*t-h*t^2*r)+3*r/(8*Q h r y)

theorem smooth_eq {h t r y : ℝ} (hh : 0<h) (hy : 0<y) (hr : 0≤r) :
    smoothNoise h t r y=smoothLog h t r y := by
  have hQ : 0<Q h r y := by unfold Q; positivity
  unfold smoothNoise smoothLog
  rw [log_div (by positivity) (by positivity),log_div (by positivity) (by positivity),
    log_mul (show 2*π≠0 by positivity) (pow_ne_zero _ hQ.ne'),log_pow]
  ring

theorem smooth_noise_derivative {h t y : ℝ} (hh : 0<h) (ht : 0<t) (hy : 0<y) :
    HasDerivAt (fun r ↦ smoothNoise h t r y)
      (3/(8*y)-3*h/(4*y^2)+h^2/(8*y^3)-h*t^2/(2*sqrt (2*h*t))) 0 := by
  have hQ : HasDerivAt (fun r ↦ Q h r y) (h/(2*y)) 0 := by
    unfold Q
    convert (((hasDerivAt_id (0:ℝ)).const_mul h).add_const (y^2)).sqrt
      (by simp [hy.ne']) using 1
    all_goals simp [id_eq,sqrt_sq hy.le]
  have hQ0 : Q h 0 y=y := by simp [Q,sqrt_sq hy.le]
  have hlogQ := (hQ.log (by rw [hQ0]; exact hy.ne'))
  have hR := (hasDerivAt_const (0:ℝ) h).div (hQ.add_const y)
    (by simp [hQ0]; positivity)
  have hG := (((hasDerivAt_id (0:ℝ)).const_mul (h*t^2)).const_sub (2*h*t)).sqrt
    (by simp [id_eq,hh.ne',ht.ne'])
  have hB := ((hasDerivAt_id (0:ℝ)).const_mul 3).div (hQ.const_mul 8)
    (by simp [hQ0]; positivity)
  have h := (((((hasDerivAt_const (0:ℝ) (log (h/(2*π))/2)).sub
    ((hlogQ.const_mul 3).div_const 2)).sub hR).sub
    (hasDerivAt_const (0:ℝ) (t*y))).add hG).add hB
  convert h using 1
  · funext r
    simp [smoothNoise,Pi.add_apply,Pi.sub_apply]
  · simp [hQ0]
    field_simp
    <;> ring

/-- Actual inward noise score of the NIG density at a regular IG face. -/
theorem noise_score_limit {h t y : ℝ} (hh : 0<h) (ht : 0<t) (hy : 0<y) :
    Tendsto (fun r : ℝ ↦
      (log (density (1/r) (1/r-t) (sqrt (h*r)) y)-log (igDensity h t y))/r)
      (𝓝[>] 0) (𝓝 (3/(8*y)-3*h/(4*y^2)+h^2/(8*y^3)-h*t^2/(2*sqrt (2*h*t)))) := by
  let F (r : ℝ) := smoothNoise h t r y
  have hF0 : F 0=log (igDensity h t y) :=
    (smooth_eq hh hy le_rfl).trans (smooth_zero hh ht hy)
  have hdiff := (smooth_noise_derivative hh ht hy).hasDerivWithinAt (s:=Ioi (0:ℝ))
  have hlim := (hasDerivWithinAt_iff_tendsto_slope' (by simp : (0:ℝ)∉Ioi 0)).mp hdiff
  have hupper : Tendsto (fun r : ℝ ↦ (F r-F 0)/r) (𝓝[>] 0)
      (𝓝 (3/(8*y)-3*h/(4*y^2)+h^2/(8*y^3)-h*t^2/(2*sqrt (2*h*t)))) := by
    apply hlim.congr
    intro r
    rw [slope_def_field,sub_zero]
  have hQ : Tendsto (fun r : ℝ ↦ Q h r y) (𝓝[>] 0) (𝓝 y) := by
    have hc : Continuous (fun r : ℝ ↦ Q h r y) := by unfold Q; fun_prop
    have H := hc.continuousAt (x:=(0:ℝ)) |>.continuousWithinAt (s:=Ioi (0:ℝ))
    change Tendsto _ (𝓝[>] 0) (𝓝 (Q h 0 y)) at H
    simpa [Q,sqrt_sq hy.le] using H
  have hrem : Tendsto (fun r : ℝ ↦ 33*r/(128*(Q h r y)^2))
      (𝓝[>] 0) (𝓝 0) := by
    have hr : Tendsto (fun r : ℝ ↦ r) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
    have H := (hr.const_mul 33).div ((hQ.pow 2).const_mul 128) (by positivity)
    simp only [mul_zero,zero_div] at H
    apply H.congr
    intro r
    rfl
  have hlower := hupper.sub hrem
  rw [sub_zero] at hlower
  have hsmall : ∀ᶠ r : ℝ in 𝓝[>] 0,t*r<2 := by
    have h : Tendsto (fun r : ℝ ↦ t*r) (𝓝[>] 0) (𝓝 0) := by
      have hr : Tendsto (fun r : ℝ ↦ r) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
      simpa using hr.const_mul t
    exact h.eventually (Iio_mem_nhds (by norm_num))
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hlower hupper
  · filter_upwards [self_mem_nhdsWithin,hsmall] with r hr htr
    have hrp : 0<r := hr
    have he := (log_density_error hh ht hrp hy htr).1
    rw [← hF0]
    apply (le_div_iff₀ hrp).mpr
    have hcancel : ((F r-F 0)/r-33*r/(128*(Q h r y)^2))*r =
        F r-F 0-33*r^2/(128*(Q h r y)^2) := by
      have hQp : 0<Q h r y := by unfold Q; positivity
      field_simp [hrp.ne',hQp.ne']
    rw [hcancel]
    have hF : F r=smoothLog h t r y := smooth_eq hh hy hrp.le
    rw [hF]
    linarith
  · filter_upwards [self_mem_nhdsWithin,hsmall] with r hr htr
    have hrp : 0<r := hr
    rw [← hF0]
    apply div_le_div_of_nonneg_right _ hrp.le
    have hF : F r=smoothLog h t r y := smooth_eq hh hy hrp.le
    rw [hF]
    exact sub_le_sub_right (log_density_error hh ht hrp hy htr).2 _

/-- Second-order IG-side Bessel remainder: with r≤y, the error is
bounded by r³/y³, independently of the tempering coordinate. -/
theorem bessel_cubic {h r y : ℝ} (hh : 0<h) (hr : 0<r) (hy : r≤y) :
    |log (normalized ((1/r)*Q h r y))-
      (3*r/(8*Q h r y)-3*r^2/(16*(Q h r y)^2))|≤r^3/y^3 := by
  have hy0 := hr.trans_le hy
  have hQ : 0<Q h r y := by unfold Q; positivity
  have hq : y≤Q h r y := by
    unfold Q
    apply (sq_le_sq₀ hy0.le (sqrt_nonneg _)).mp
    rw [sq_sqrt (by positivity)]
    linarith [mul_pos hh hr]
  have hz : 1≤(1/r)*Q h r y := by
    rw [one_div,inv_mul_eq_div]
    exact (one_le_div₀ hr).mpr (hy.trans hq)
  have H := NIGBoundaryBesselSecond.log_normalized_second_order hz
  have e1 : 3/(8*((1/r)*Q h r y))=3*r/(8*Q h r y) := by field_simp
  have e2 : 3/(16*((1/r)*Q h r y)^2)=3*r^2/(16*(Q h r y)^2) := by field_simp
  rw [e1,e2] at H
  apply H.trans
  have he : 1/((1/r)*Q h r y)^3=r^3/(Q h r y)^3 := by field_simp
  rw [he]
  exact div_le_div_of_nonneg_left (pow_nonneg hr.le _) (pow_pos hy0 _) (pow_le_pow_left₀ hy0.le hq _)

#print axioms bessel_cubic
#print axioms noise_score_limit
#print axioms smooth_eq
#print axioms smooth_noise_derivative
#print axioms log_density_error
#print axioms smooth_zero
end Asymptotics.NIGBoundaryIGSeam
end
