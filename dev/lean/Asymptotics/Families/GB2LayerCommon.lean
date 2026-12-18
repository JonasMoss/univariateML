module

public import Asymptotics.Families.GB2DoubleParetoEnvelope
public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
public import UnivariateML.Family.ShapeFacesInverseBurr

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology

namespace Asymptotics.GB2LayerCommon

noncomputable def softplus (z : ℝ) : ℝ := log (1 + exp z)

/-- Exact smoothing residual, including observations on either side of the kink. -/
theorem softplus_split (z : ℝ) :
    softplus z = max z 0 + log (1 + exp (-|z|)) := by
  unfold softplus
  rcases le_total 0 z with hz | hz
  · rw [max_eq_left hz, abs_of_nonneg hz]
    rw [← log_exp z, ← log_mul (exp_pos z).ne' (by positivity)]
    congr 1
    rw [log_exp, mul_add, mul_one, ← exp_add, add_neg_cancel, exp_zero, add_comm]
  · rw [max_eq_right hz, abs_of_nonpos hz, neg_neg, zero_add]

theorem residual_bounds (z : ℝ) :
    0 ≤ log (1 + exp (-|z|)) ∧ log (1 + exp (-|z|)) ≤ exp (-|z|) :=
  ⟨log_nonneg (by linarith [exp_pos (-|z|)]),
    by linarith [log_le_sub_one_of_pos (show 0 < 1 + exp (-|z|) by positivity)]⟩

/-- Exact two-sided smoothing loss. The bulk comparison alone is not
an edge estimator theorem. -/
theorem doublePareto_split {a p q : ℝ} (ha : 0 < a) (hp : 0 < p) (hq : 0 < q)
    (v y : ℝ) :
    GB2LogLaw.logDensity v a p q y =
      GB2DoubleParetoEnvelope.limitLog (a*p) (a*q) v y +
      GB2DoubleParetoEnvelope.correction p q -
      (p+q)*log (1+exp (-|a*(y-v)|)) := by
  rw [GB2LogLaw.logDensity_eq, GB2DoubleParetoEnvelope.normalizer_identity ha hp hq]
  rw [show log (1+exp (a*(y-v))) = softplus (a*(y-v)) from rfl, softplus_split]
  unfold GB2DoubleParetoEnvelope.limitLog
  rcases le_total v y with h | h
  · rw [max_eq_right (sub_nonpos.mpr h), max_eq_left (sub_nonneg.mpr h),
      max_eq_left (mul_nonneg ha.le (sub_nonneg.mpr h))]
    ring
  · rw [max_eq_left (sub_nonneg.mpr h), max_eq_right (sub_nonpos.mpr h),
      max_eq_right (mul_nonpos_of_nonneg_of_nonpos ha.le (sub_nonpos.mpr h))]
    ring

/-- One-sided layer with fixed opposite beta shape: the transition profile
is not a hard endpoint likelihood. -/
theorem power_split (v a p q y : ℝ) :
    GB2LogLaw.logDensity v a p q y =
      log a - UnivariateML.Beta.logBeta (p,q) + (a*p)*(y-v) -
      (p+q)*softplus (a*(y-v)) := by
  rw [GB2LogLaw.logDensity_eq]
  unfold softplus
  ring

theorem invburr_split {k b s x : ℝ} (hk : 0 < k) (hb : 0 < b) (hs : 0 < s) (hx : 0 < x) :
    UnivariateML.ShapeFacesInverseBurr.logDensity k b s x =
      log (k*b)-log x+(k*b)*log (x/s) -
        (1+k)*softplus (b*log (x/s)) := by
  unfold UnivariateML.ShapeFacesInverseBurr.logDensity softplus
  rw [Real.log_mul hk.ne' hb.ne',Real.rpow_def_of_pos (div_pos hs hx),
    Real.log_div hs.ne' hx.ne',Real.log_div hx.ne' hs.ne']
  let z := b*(log x-log s)
  have he : log (1+exp (-z)) = log (1+exp z)-z := by
    have h : (1+exp z)*exp (-z)=1+exp (-z) := by
      rw [add_mul,one_mul,← exp_add,add_neg_cancel,exp_zero,add_comm]
    rw [← h,log_mul (by positivity) (exp_pos _).ne',log_exp]
    ring
  rw [show log (s)-log x = -(log x-log s) by ring,
    show -(log x-log s)*b = -z by dsimp [z]; ring,he]
  dsimp [z]
  ring

/-- The double-Pareto beta normalizer has no linear term in width.
The one-sided beta faces with one nonvanishing shape do not share this
cancellation. -/
theorem doublePareto_normalizer_deriv (P Q : ℝ) :
    HasDerivAt (fun w : ℝ ↦ GB2DoubleParetoEnvelope.correction (P*w) (Q*w)) 0 0 := by
  let g (w : ℝ) := log (Gamma (1+w))
  have hg : HasDerivAt g (deriv Gamma 1) 0 := by
    have h₁ : HasDerivAt (fun k : ℝ ↦ 1+k) 1 0 := by
      simpa using (hasDerivAt_id (0:ℝ)).const_add 1
    have h₂ : HasDerivAt Gamma (deriv Gamma 1) ((fun k : ℝ ↦ 1+k) 0) := by
      simpa using (hasDerivAt_Gamma_of_pos (s:=1) one_pos).differentiableAt.hasDerivAt
    simpa [g,Function.comp_def,Gamma_one] using ((h₂.comp 0 h₁).log (by simp [Gamma_one]))
  have hh (c : ℝ) : HasDerivAt (fun w : ℝ ↦ g (c*w)) (deriv Gamma 1*c) 0 := by
    have h₁ : HasDerivAt g (deriv Gamma 1) (c*0) := by simpa using hg
    exact h₁.comp 0 (show HasDerivAt (fun w : ℝ ↦ c*w) c 0 by simpa using (hasDerivAt_id (0:ℝ)).const_mul c)
  have h := ((hh (P+Q)).sub (hh P)).sub (hh Q)
  convert h using 1
  · funext w
    unfold GB2DoubleParetoEnvelope.correction g
    rw [show 1+P*w+Q*w=1+(P+Q)*w by ring]
    rfl
  · ring

theorem doublePareto_normalizer_ratio (P Q : ℝ) :
    Tendsto (fun w : ℝ ↦ GB2DoubleParetoEnvelope.correction (P*w) (Q*w)/w)
      (𝓝[>] 0) (𝓝 0) := by
  refine ((doublePareto_normalizer_deriv P Q).tendsto_slope.mono_left
    (nhdsWithin_mono _ (fun x hx ↦ ?_))).congr' ?_
  · exact ne_of_gt (show 0<x from hx)
  · filter_upwards [self_mem_nhdsWithin] with w (hw:0<w)
    simp [slope,GB2DoubleParetoEnvelope.correction_zero,div_eq_mul_inv,mul_comm]

theorem doublePareto_residual_ratio {v y : ℝ} (h : y≠v) :
    Tendsto (fun w : ℝ ↦ log (1+exp (-|(y-v)/w|))) (𝓝[>] 0) (𝓝 0) := by
  have hpos : 0 < |y-v| := abs_pos.mpr (sub_ne_zero.mpr h)
  have htop : Tendsto (fun w : ℝ ↦ |y-v| * w⁻¹) (𝓝[>] 0) atTop :=
    tendsto_inv_nhdsGT_zero.const_mul_atTop hpos
  have he := tendsto_exp_neg_atTop_nhds_zero.comp htop
  have hh := (he.const_add 1).log (by norm_num : 1+0≠(0:ℝ))
  refine (show Tendsto _ _ (𝓝 (0:ℝ)) from by simpa using hh).congr' ?_
  filter_upwards [self_mem_nhdsWithin] with w (hw:0<w)
  change log (1+exp (-(|y-v| * w⁻¹))) = _
  rw [abs_div,abs_of_pos hw,div_eq_mul_inv]

/-- Vanishing first-order score of the GB2 width at a double Pareto
truth, away from its measure-zero kink. -/
theorem doublePareto_width_score_zero {P Q v y : ℝ} (hP : 0<P) (hQ : 0<Q) (hy : y≠v) :
    Tendsto (fun w : ℝ ↦
      (GB2LogLaw.logDensity v w⁻¹ (P*w) (Q*w) y -
        GB2DoubleParetoEnvelope.limitLog P Q v y)/w) (𝓝[>] 0) (𝓝 0) := by
  have h := (doublePareto_normalizer_ratio P Q).sub
    ((doublePareto_residual_ratio hy).const_mul (P+Q))
  simp only [mul_zero,sub_zero] at h
  refine h.congr' ?_
  filter_upwards [self_mem_nhdsWithin] with w (hw:0<w)
  rw [doublePareto_split (inv_pos.mpr hw) (mul_pos hP hw) (mul_pos hQ hw),
    show w⁻¹*(P*w)=P by field_simp,
    show w⁻¹*(Q*w)=Q by field_simp,
    show w⁻¹*(y-v)=(y-v)/w by ring]
  field_simp
  ring

noncomputable def oneSidedCorrection (p q : ℝ) :=
    log (Gamma (p+q))-log (Gamma (1+p))-log (Gamma q)

theorem oneSided_correction_deriv {q : ℝ} (hq : 0<q) :
    HasDerivAt (fun p : ℝ ↦ oneSidedCorrection p q)
      (deriv Gamma q/Gamma q-deriv Gamma 1) 0 := by
  have hd (r : ℝ) (hr : 0<r) :
      HasDerivAt (fun t : ℝ ↦ log (Gamma (t+r))) (deriv Gamma r/Gamma r) 0 := by
    have h₁ : HasDerivAt (fun t : ℝ ↦ t+r) 1 0 := by
      simpa using (hasDerivAt_id (0:ℝ)).add_const r
    have h₂ : HasDerivAt Gamma (deriv Gamma r) ((fun t : ℝ ↦ t+r) 0) := by
      simpa using (hasDerivAt_Gamma_of_pos hr).differentiableAt.hasDerivAt
    have h := (h₂.comp 0 h₁).log (by simpa using (Gamma_pos_of_pos hr).ne')
    simpa [Function.comp_def] using h
  have h := ((hd q hq).sub (hd 1 one_pos)).sub_const (log (Gamma q))
  convert h using 1
  · funext p
    unfold oneSidedCorrection
    simp [add_comm p 1]
  · simp [Gamma_one]

theorem oneSided_normalizer {a p q : ℝ} (ha : 0<a) (hp : 0<p) (hq : 0<q) :
    log a-UnivariateML.Beta.logBeta (p,q) =
      log (a*p)+oneSidedCorrection p q := by
  unfold UnivariateML.Beta.logBeta UnivariateML.Beta.normalizer oneSidedCorrection
  rw [add_comm 1 p,Gamma_add_one hp.ne',
    log_div (mul_pos (Gamma_pos_of_pos hp) (Gamma_pos_of_pos hq)).ne'
      (Gamma_pos_of_pos (add_pos hp hq)).ne',
    log_mul (Gamma_pos_of_pos hp).ne' (Gamma_pos_of_pos hq).ne',
    log_mul ha.ne' hp.ne',log_mul hp.ne' (Gamma_pos_of_pos hp).ne']
  ring

theorem gb2_power_chart {a p q : ℝ} (ha : 0<a) (hp : 0<p) (hq : 0<q) (v y : ℝ) :
    GB2LogLaw.logDensity v a p q y =
      log (a*p)+(a*p)*(y-v)+oneSidedCorrection p q-(p+q)*softplus (a*(y-v)) := by
  rw [power_split,oneSided_normalizer ha hp hq]
  ring

theorem gb2_pareto_chart {a p q : ℝ} (ha : 0<a) (hp : 0<p) (hq : 0<q) (v y : ℝ) :
    GB2LogLaw.logDensity v a p q y =
      log (a*q)-(a*q)*(y-v)+oneSidedCorrection q p-(p+q)*softplus (a*(v-y)) := by
  have h : log a-UnivariateML.Beta.logBeta (p,q) =
      log (a*q)+oneSidedCorrection q p := by
    rw [← oneSided_normalizer ha hq hp]
    congr 1
    unfold UnivariateML.Beta.logBeta UnivariateML.Beta.normalizer
    rw [mul_comm,add_comm]
  rw [GB2LogLaw.logDensity_eq,h]
  have hs : softplus (a*(v-y)) = softplus (a*(y-v))-a*(y-v) := by
    unfold softplus
    rw [show a*(v-y)= -(a*(y-v)) by ring]
    have he : (1+exp (a*(y-v)))*exp (-(a*(y-v)))=1+exp (-(a*(y-v))) := by
      rw [add_mul,one_mul,← exp_add,add_neg_cancel,exp_zero,add_comm]
    rw [← he,log_mul (by positivity) (exp_pos _).ne',log_exp]
    ring
  rw [hs]
  unfold softplus
  ring

end Asymptotics.GB2LayerCommon
