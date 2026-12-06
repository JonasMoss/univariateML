module

public import Asymptotics.Families.PGWClosedChartLaw
public import Asymptotics.Special.Binet
public import Asymptotics.Families.PGW

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.PGWLayer

/-- The PGW threshold layer is a softplus hazard with a logistic
transition at the endpoint. -/
theorem threshold_split {b s k x : ℝ} (hb : 0 < b) (hs : 0 < s) (hk : 0 < k) (hx : 0 < x) :
    let z := b*log (x/s)
    let H := (k/b)*log (1+exp z)
    PGW.logDensity x (b,s,k/b) =
      log k-log x-log (1+exp (-z))+H+1-exp H := by
  intro z H
  rw [PGW.logDensity_eq ⟨hb,hs,div_pos hk hb⟩ hx,
    log_div hk.ne' hb.ne']
  have he : log (1+exp (-z)) = log (1+exp z)-z := by
    rw [← log_exp z, ← log_div (by positivity) (exp_pos z).ne']
    congr 1
    rw [log_exp,add_div,exp_neg,one_div,div_self (exp_pos z).ne',add_comm]
  rw [he,show log (x/s)*b=z by dsimp [z]; ring]
  dsimp [H]
  dsimp [z]; ring

/-- On the retained side the smoothed hazard is no smaller, so the
finite density is strictly below its own conditional-Weibull trace. -/
theorem threshold_bulk_bound {b s k x : ℝ} (hb : 0<b) (hs : 0<s) (hk : 0<k)
    (hx : s≤x) :
    PGW.logDensity x (b,s,k/b) <
      log k-log x+k*log (x/s)+1-exp (k*log (x/s)) := by
  have hxpos : 0<x := hs.trans_le hx
  let z := b*log (x/s)
  let u := k*log (x/s)
  let H := k/b*log (1+exp z)
  have hz : 0≤z := mul_nonneg hb.le (log_nonneg ((one_le_div hs).2 hx))
  have hu : 0≤u := mul_nonneg hk.le (log_nonneg ((one_le_div hs).2 hx))
  have hH : u≤H := by
    have h : z≤log (1+exp z) := by
      calc z = log (exp z) := (log_exp _).symm
        _ ≤ _ := log_le_log (exp_pos _) (by linarith)
    have hh := mul_le_mul_of_nonneg_left h (div_pos hk hb).le
    have hu' : k/b*z=u := by dsimp [u,z]; field_simp
    rw [hu'] at hh
    exact hh
  have hloss : H+1-exp H ≤ u+1-exp u := by
    have h1 := mul_le_mul_of_nonneg_right (add_one_le_exp (H-u)) (exp_pos u).le
    have h2 : exp u*exp (H-u)=exp H := by rw [← exp_add]; congr 1; ring
    rw [mul_comm (exp (H-u)),h2] at h1
    have h3 := mul_le_mul_of_nonneg_left (one_le_exp_iff.mpr hu) (sub_nonneg.mpr hH)
    nlinarith
  have hsp : 0<log (1+exp (-z)) := log_pos (by linarith [exp_pos (-z)])
  rw [threshold_split hb hs hk hxpos]
  change log k-log x-log (1+exp (-z))+H+1-exp H < log k-log x+u+1-exp u
  linarith

/-- The Gompertz face has an ordinary finite pointwise shape score
in inverse exponent, rather than an endpoint layer. -/
theorem gompertz_shape_deriv (b r y : ℝ) (hb : 0 < b) (hr : 0 < r) :
    let t := r*exp (b*y)
    HasDerivAt (fun h : ℝ ↦ PGW.closedLog y (b,r,h))
      (-t+(exp t-1)*t^2/2) 0 := by
  intro t
  have ht : 0 < t := mul_pos hr (exp_pos _)
  have he : UnivariateML.PGWEnvelope.logSlope =
      Asymptotics.Binet.logQuot := by
    funext z
    by_cases hz : z=0
    · subst z
      simp [UnivariateML.PGWEnvelope.logSlope,Asymptotics.Binet.logQuot_zero]
    · rw [UnivariateML.PGWEnvelope.logSlope,if_neg hz,
        Asymptotics.Binet.logQuot_formula hz]
  have hinner : HasDerivAt (fun h : ℝ ↦ t*UnivariateML.PGWEnvelope.logSlope (h*t))
      (-(t^2)/2) 0 := by
    rw [he]
    have hfirst : HasDerivAt Asymptotics.Binet.logQuot (-1/2) (0*t) := by simpa using Asymptotics.Binet.logQuot_first
    have h := (hfirst.comp 0
      (show HasDerivAt (fun h : ℝ ↦ h*t) t 0 from by simpa using (hasDerivAt_id (0:ℝ)).mul_const t)).const_mul t
    convert h using 1
    · rfl
    · ring
  have hden : HasDerivAt (fun h : ℝ ↦ 1+h*t) t 0 :=
    by simpa using ((hasDerivAt_id (0:ℝ)).mul_const t).const_add 1
  have hlog := ((hasDerivAt_const 0 (b*t)).div hden (by simp)).log (by simp [ht.ne',hb.ne'])
  have hL : HasDerivAt UnivariateML.PGWEnvelope.loss (1-exp t) t := by
    unfold UnivariateML.PGWEnvelope.loss
    exact ((hasDerivAt_id t).add_const 1).sub (hasDerivAt_exp t)
  have hi0 : t*UnivariateML.PGWEnvelope.logSlope (0*t)=t := by
    simp [UnivariateML.PGWEnvelope.logSlope]
  have hL' : HasDerivAt UnivariateML.PGWEnvelope.loss (1-exp t)
      ((fun h : ℝ ↦ t*UnivariateML.PGWEnvelope.logSlope (h*t)) 0) := by change HasDerivAt _ _ (t*UnivariateML.PGWEnvelope.logSlope (0*t)); rw [hi0]; exact hL
  have h := hlog.add (hL'.comp 0 hinner)
  convert h using 1
  · rfl
  · simp [ht.ne',hb.ne']; field_simp; ring

noncomputable def bulkScore (z : ℝ) : ℝ :=
    1+exp z*(1-exp (exp z))

noncomputable def shapeScore (z : ℝ) : ℝ :=
    -exp z+(exp (exp z)-1)*(exp z)^2/2

/-- Rank in the full-support Gompertz chart: after absorbing constants
and nonzero scaling, the three score coordinates are independent. -/
theorem gompertz_score_rank {u v w C : ℝ}
    (h : ∀ z : ℝ, u*z*bulkScore z+v*bulkScore z+w*shapeScore z=C) :
    u=0 ∧ v=0 ∧ w=0 := by
  have ht := tendsto_exp_atBot
  have he := continuous_exp.continuousAt.tendsto.comp ht
  have he' : Tendsto (fun z : ℝ ↦ exp (exp z)) atBot (𝓝 1) := by
    simpa [Function.comp_def] using he
  have hb : Tendsto bulkScore atBot (𝓝 1) := by
    unfold bulkScore
    simpa using (ht.mul (he'.const_sub 1)).const_add 1
  have hs : Tendsto shapeScore atBot (𝓝 0) := by
    unfold shapeScore
    simpa using (ht.neg.add (((he'.sub_const 1).mul (ht.pow 2)).div_const 2))
  have hi : Tendsto (fun z : ℝ ↦ z⁻¹) atBot (𝓝 0) := tendsto_inv_atBot_zero
  have hU := ((hb.const_mul u).add ((hb.const_mul v).mul hi)).add ((hs.const_mul w).mul hi)
  simp only [mul_one,mul_zero,add_zero] at hU
  have hK : Tendsto (fun z : ℝ ↦ C*z⁻¹) atBot (𝓝 u) := by
    apply hU.congr'
    filter_upwards [eventually_lt_atBot (0:ℝ)] with z hz
    have H := congrArg (fun a : ℝ ↦ a*z⁻¹) (h z)
    field_simp [hz.ne] at H ⊢
    linarith
  have hu : u=0 := by simpa using tendsto_nhds_unique hK (hi.const_mul C)
  have hvC : v=C := by
    apply tendsto_nhds_unique (f:=(fun _ : ℝ ↦ C)) (l:=atBot)
    · have H := (hb.const_mul v).add (hs.const_mul w)
      refine (show Tendsto _ _ (𝓝 v) from by simpa using H).congr (fun z ↦ ?_)
      simpa [hu] using h z
    · exact tendsto_const_nhds
  have hc : ∀ z : ℝ, v*(1-exp (exp z))+w*(-1+(exp (exp z)-1)*exp z/2)=0 := by
    intro z
    have H := h z
    rw [hu,zero_mul,zero_mul,zero_add,← hvC] at H
    unfold bulkScore shapeScore at H
    have he : exp z*(v*(1-exp (exp z))+w*(-1+(exp (exp z)-1)*exp z/2))=0 := by
      linear_combination H
    exact (mul_eq_zero.mp he).resolve_left (exp_ne_zero _)
  have hl := ((he'.const_sub 1).const_mul v).add
    (((((he'.sub_const 1).mul ht).div_const 2).const_add (-1)).const_mul w)
  have hzero : Tendsto (fun _ : ℝ ↦ (0:ℝ)) atBot (𝓝 (-w)) := by
    refine (show Tendsto _ _ (𝓝 (-w)) from by simpa using hl).congr (fun z ↦ hc z)
  have hw : w=0 := by linarith [tendsto_nhds_unique hzero tendsto_const_nhds]
  have H := hc 0
  simp [hw] at H
  have hv : v=0 := H.resolve_right (by
    have h := one_lt_exp_iff.mpr (show 0<(1:ℝ) by norm_num)
    linarith)
  exact ⟨hu,hv,hw⟩

end Asymptotics.PGWLayer
