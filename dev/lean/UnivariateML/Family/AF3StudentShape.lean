module

public import UnivariateML.Family.AF3StudentCritical
public import UnivariateML.Generic.AF3LaplaceOrder
public import Mathlib.Analysis.Calculus.Deriv.Slope
public import Mathlib.Analysis.Convex.Continuous
public import Mathlib.Analysis.SpecialFunctions.FrullaniIntegral

-- The repository license applies to this downstream module.
set_option linter.style.header false

/-! Shape optimization for the two-level Student half profile. -/

@[expose] public section

namespace UnivariateML.AF3StudentShape

open Real Set Filter MeasureTheory AF3StudentCritical
open scoped Topology

noncomputable section

private def edge (h : ℝ) : ℝ := 1-1/h

private def mix (h u : ℝ) : ℝ :=
  ∫ v in (0 : ℝ)..1, exp (-u*(edge h+v/h))

private def sigmoid (u : ℝ) : ℝ := (1+exp (-u))⁻¹

private def kernel (h u : ℝ) : ℝ := sigmoid u-mix h u/2

private theorem sigmoid_deriv (u : ℝ) :
    HasDerivAt sigmoid (exp (-u)/(1+exp (-u))^2) u := by
  have h := ((((hasDerivAt_id u).neg.exp).const_add 1).inv
    (show (1+exp (-u)) ≠ 0 by positivity))
  convert h using 1
  · funext x
    rfl
  · simp [id_eq]

private theorem sigmoid_concave : ConcaveOn ℝ (Ici (0 : ℝ)) sigmoid := by
  apply AntitoneOn.concaveOn_of_deriv (convex_Ici _)
  · exact fun u _ ↦ (sigmoid_deriv u).continuousAt.continuousWithinAt
  · intro u _v
    exact (sigmoid_deriv u).differentiableAt.differentiableWithinAt
  · rw [interior_Ici]
    intro u hu v _ huv
    rw [(sigmoid_deriv u).deriv,(sigmoid_deriv v).deriv]
    have h₁ : exp (-v) ≤ exp (-u) := exp_le_exp.mpr (neg_le_neg huv)
    have hu' : 0 < u := hu
    have h₂ : exp (-u) ≤ 1 := exp_le_one_iff.mpr (neg_nonpos.mpr hu'.le)
    have h₃ : exp (-v)*exp (-u) ≤ 1 := (mul_le_mul_of_nonneg_right h₁ (exp_pos _).le).trans
      (by nlinarith only [sq_nonneg (exp (-u)-1), mul_le_mul_of_nonneg_left h₂ (exp_pos (-u)).le,h₂])
    apply (div_le_div_iff₀ (by positivity : 0 < (1+exp (-v))^2)
      (by positivity : 0 < (1+exp (-u))^2)).mpr
    nlinarith only [mul_nonneg (sub_nonneg.mpr h₁) (sub_nonneg.mpr h₃)]

private theorem mix_integrable (h u : ℝ) :
    IntervalIntegrable (fun v ↦ exp (-u*(edge h+v/h))) volume 0 1 := by
  exact (show Continuous (fun v ↦ exp (-u*(edge h+v/h))) by fun_prop).intervalIntegrable 0 1

private theorem mix_convex (h : ℝ) : ConvexOn ℝ univ (mix h) := by
  refine ⟨convex_univ, ?_⟩
  intro x _ y _ a b ha hb hab
  simp only [smul_eq_mul]
  unfold mix
  rw [← intervalIntegral.integral_const_mul, ← intervalIntegral.integral_const_mul,
    ← intervalIntegral.integral_add ((mix_integrable h x).const_mul a)
      ((mix_integrable h y).const_mul b)]
  refine intervalIntegral.integral_mono_on (by norm_num) (mix_integrable h (a*x+b*y))
    (((mix_integrable h x).const_mul a).add ((mix_integrable h y).const_mul b)) ?_
  intro v _
  have hC := convexOn_exp.2 (mem_univ (-x*(edge h+v/h)))
    (mem_univ (-y*(edge h+v/h))) ha hb hab
  simpa only [smul_eq_mul, show -(a*x+b*y)*(edge h+v/h) =
    a*(-x*(edge h+v/h))+b*(-y*(edge h+v/h)) by ring] using hC

private theorem kernel_concave (h : ℝ) : ConcaveOn ℝ (Ici 0) (kernel h) := by
  have hm := ((mix_convex h).subset (subset_univ (Ici (0:ℝ))) (convex_Ici 0)).neg.smul
    (show 0 ≤ (1/2:ℝ) by norm_num)
  apply (sigmoid_concave.add hm).congr
  intro u _
  simp only [kernel, Pi.add_apply,Pi.smul_apply,Pi.neg_apply,smul_eq_mul]
  ring

private theorem kernel_zero (h : ℝ) : kernel h 0 = 0 := by
  norm_num [kernel,sigmoid,mix]

private theorem mix_trapezoid {h : ℝ} (hh : 0 < h) (u : ℝ) :
    mix h u ≤ (exp (-u*edge h)+exp (-u))/2 := by
  let A := exp (-u*edge h)
  let B := exp (-u)
  have hp (v : ℝ) (hv : v ∈ Icc (0 : ℝ) 1) :
      exp (-u*(edge h+v/h)) ≤ A+(B-A)*v := by
    have hC := convexOn_exp.2 (mem_univ (-u*edge h)) (mem_univ (-u))
      (sub_nonneg.mpr hv.2) hv.1 (show 1-v+v=1 by ring)
    simp only [smul_eq_mul] at hC
    have he : (1-v)*(-u*edge h)+v*(-u) = -u*(edge h+v/h) := by
      unfold edge
      ring
    rw [he] at hC
    dsimp [A,B]
    linarith only [hC]
  calc
    _ ≤ ∫ v in (0 : ℝ)..1, A+(B-A)*v := intervalIntegral.integral_mono_on
      (by norm_num) (mix_integrable h u)
      ((show Continuous (fun v : ℝ ↦ A+(B-A)*v) by fun_prop).intervalIntegrable 0 1) hp
    _ = _ := by
      change (∫ v in (0:ℝ)..1, A+(B-A)*id v) = _
      rw [intervalIntegral.integral_add (intervalIntegrable_const)
        ((continuous_id.intervalIntegrable 0 1).const_mul (B-A)),
        intervalIntegral.integral_const, intervalIntegral.integral_const_mul, show
          (∫ x in (0 : ℝ)..1, id x) = (1/2 : ℝ) by simp only [id_eq]; rw [integral_id]; norm_num]
      simp only [sub_zero,smul_eq_mul,one_mul,one_pow,zero_pow (by decide : 2 ≠ 0),sub_zero]
      dsimp [A,B]
      ring

private theorem kernel_positive {h : ℝ} (hh : 1/3 < h) :
    ∃ u > 0, 0 < kernel h u := by
  have hh₀ : 0 < h := by linarith
  let f (u : ℝ) := sigmoid u-(exp (-u*edge h)+exp (-u))/4
  have hf : HasDerivAt f ((3-1/h)/4) 0 := by
    have h₁ := (((hasDerivAt_id (0 : ℝ)).neg.mul_const (edge h)).exp)
    have h₂ := ((hasDerivAt_id (0 : ℝ)).neg.exp)
    convert (sigmoid_deriv 0).sub ((h₁.add h₂).div_const 4) using 1
    · rfl
    · norm_num [edge,id_eq]
      ring
  have hpos : 0 < (3-1/h)/4 := by
    have h : 1/h < 3 := (div_lt_iff₀ hh₀).mpr (by linarith)
    linarith
  have hF : f 0 = 0 := by norm_num [f,sigmoid]
  obtain ⟨u,hu,hU⟩ := ((hf.tendsto_slope_zero_right.eventually (lt_mem_nhds hpos)).and
    (self_mem_nhdsWithin (a := (0:ℝ)) (s := Ioi 0))).exists
  have hU' : 0 < u := hU
  have hfu : 0 < f u := by
    have hu' : 0 < u⁻¹*(f (0+u)-f 0) := hu
    rw [zero_add,hF,sub_zero] at hu'
    exact pos_of_mul_pos_right hu' (inv_pos.mpr hU').le
  refine ⟨u,hU',hfu.trans_le ?_⟩
  unfold f kernel
  linarith only [mix_trapezoid hh₀ u]

private theorem mix_formula {h u : ℝ} (hh : 0 < h) (hu : 0 < u) :
    mix h u = h*(exp (-u*edge h)-exp (-u))/u := by
  have hD (v : ℝ) : HasDerivAt (fun v ↦ (-h/u)*exp (-u*(edge h+v/h)))
      (exp (-u*(edge h+v/h))) v := by
    have h := ((((hasDerivAt_id v).div_const h).const_add (edge h)).const_mul (-u)).exp.const_mul (-h/u)
    convert h using 1
    · rfl
    · simp only [id_eq]
      field_simp [hh.ne',hu.ne'] <;> ring
  unfold mix
  rw [intervalIntegral.integral_eq_sub_of_hasDerivAt (fun v _ ↦ hD v) (mix_integrable h u)]
  have he : edge h+1/h=1 := by unfold edge; ring
  rw [zero_div,add_zero,he,mul_one]
  ring

private theorem exp_diff_integrable {a b : ℝ} (ha : 0 < a) (hab : a ≤ b) :
    IntegrableOn (fun u : ℝ ↦ u⁻¹*(exp (-a*u)-exp (-b*u))) (Ioi 0) := by
  have hf : Measurable (fun u : ℝ ↦ u⁻¹*(exp (-a*u)-exp (-b*u))) := by fun_prop
  refine ((integrableOn_exp_mul_Ioi (neg_lt_zero.mpr ha) 0).const_mul (b-a)).mono'
    hf.aestronglyMeasurable ((ae_restrict_iff' measurableSet_Ioi).mpr ?_)
  apply Eventually.of_forall
  intro u hu
  have hu' : 0 < u := hu
  have hdiff : exp (-b*u) ≤ exp (-a*u) :=
    exp_le_exp.mpr (by nlinarith only [mul_le_mul_of_nonneg_right hab hu'.le])
  rw [Real.norm_of_nonneg (mul_nonneg (inv_nonneg.mpr hu'.le) (sub_nonneg.mpr hdiff))]
  have hExp : exp (-b*u) = exp (-a*u)*exp (-(b-a)*u) := by rw [← exp_add]; congr 1; ring
  rw [hExp]
  have h := add_one_le_exp (-(b-a)*u)
  have h' := mul_le_mul_of_nonneg_left (show 1-exp (-(b-a)*u) ≤ (b-a)*u by linarith)
    (exp_pos (-a*u)).le
  have h'' := mul_le_mul_of_nonneg_left h' (inv_nonneg.mpr hu'.le)
  have he : u⁻¹*(exp (-a*u)*((b-a)*u)) = (b-a)*exp (-a*u) := by
    field_simp [hu'.ne'] <;> ring
  rw [he] at h''
  linarith only [h'',show u⁻¹*(exp (-a*u)-exp (-a*u)*exp (-(b-a)*u)) =
    u⁻¹*(exp (-a*u)*(1-exp (-(b-a)*u))) by ring]

private theorem frullani_exp {a b : ℝ} (ha : 0 < a) (hab : a ≤ b) :
    (∫ u in Ioi (0 : ℝ), u⁻¹*(exp (-a*u)-exp (-b*u))) = log (b/a) := by
  have hc : Continuous (fun u : ℝ ↦ exp (-u)) := by fun_prop
  have hL : Tendsto (fun u : ℝ ↦ exp (-u)) (𝓝[>] 0) (𝓝 1) := by
    have h := (hc.continuousAt (x := (0 : ℝ))).tendsto.mono_left
      (nhdsWithin_le_nhds : 𝓝[>] (0 : ℝ) ≤ 𝓝 0)
    simpa only [neg_zero,exp_zero] using h
  have hw (c u : ℝ) : -(c*u) = -c*u := by ring
  simpa only [smul_eq_mul,hw,sub_zero,mul_one] using
    Frullani.integral_Ioi_eq (hc.continuousOn.locallyIntegrableOn measurableSet_Ioi)
      ha (ha.trans_le hab) hL tendsto_exp_neg_atTop_nhds_zero
      (by simpa only [smul_eq_mul,hw] using exp_diff_integrable ha hab)

private theorem transformed_mix {h q : ℝ} (hh : 0 < h) (hq : 0 < q+edge h) :
    IntegrableOn (fun u ↦ exp (-q*u)*mix h u) (Ioi 0) ∧
      (∫ u in Ioi (0 : ℝ), exp (-q*u)*mix h u) = h*log ((q+1)/(q+edge h)) := by
  have hab : q+edge h ≤ q+1 := by unfold edge; linarith [one_div_pos.mpr hh]
  have he : EqOn (fun u ↦ exp (-q*u)*mix h u)
      (fun u ↦ h*(u⁻¹*(exp (-(q+edge h)*u)-exp (-(q+1)*u)))) (Ioi 0) := by
    intro u hu
    change exp (-q*u)*mix h u =
      h*(u⁻¹*(exp (-(q+edge h)*u)-exp (-(q+1)*u)))
    rw [mix_formula hh hu]
    have h₁ : exp (-(q+edge h)*u) = exp (-q*u)*exp (-u*edge h) := by rw [← exp_add]; congr 1; ring
    have h₂ : exp (-(q+1)*u) = exp (-q*u)*exp (-u) := by rw [← exp_add]; congr 1; ring
    rw [h₁,h₂]
    ring
  refine ⟨?_,?_⟩
  · apply ((exp_diff_integrable hq hab).const_mul h).congr
    exact (ae_restrict_iff' measurableSet_Ioi).mpr (.of_forall fun u hu ↦ (he hu).symm)
  · rw [setIntegral_congr_fun measurableSet_Ioi he,integral_const_mul,frullani_exp hq hab]

private theorem sig_integrable {q : ℝ} (hq : 0 < q) :
    IntegrableOn (fun u ↦ exp (-q*u)*sigmoid u) (Ioi 0) := by
  have hc : Continuous (fun u ↦ exp (-q*u)*sigmoid u) :=
    (show Continuous (fun u ↦ exp (-q*u)) by fun_prop).mul
      (continuous_iff_continuousAt.mpr fun u ↦ (sigmoid_deriv u).continuousAt)
  refine (integrableOn_exp_mul_Ioi (neg_lt_zero.mpr hq) 0).mono'
    hc.aestronglyMeasurable (.of_forall fun u ↦ ?_)
  rw [Real.norm_of_nonneg (by unfold sigmoid; positivity)]
  unfold sigmoid
  exact mul_le_of_le_one_right (exp_pos _).le
    (inv_le_one_of_one_le₀ (by linarith [exp_pos (-u)]))

private theorem derivative_kernel {h d q : ℝ} (hh : 1/3 < h) (hq : 2 < q) :
    IntegrableOn (fun u ↦ exp (-q*u)*kernel h u) (Ioi 0) ∧
      deriv (profiledHalf h d) q = ∫ u in Ioi (0 : ℝ), exp (-q*u)*kernel h u := by
  have hh₀ : 0 < h := by linarith
  have hEq : 1/h < 3 := (div_lt_iff₀ hh₀).mpr (by linarith)
  have hE : 0 < q+edge h := by unfold edge; linarith
  have hSig := sig_integrable (show 0 < q by linarith)
  obtain ⟨hMix,hVal⟩ := transformed_mix hh₀ hE
  have he (u : ℝ) : exp (-q*u)*kernel h u =
      exp (-q*u)*sigmoid u-(1/2)*(exp (-q*u)*mix h u) := by
    unfold kernel
    ring
  have hK := hSig.sub (hMix.const_mul (1/2))
  refine ⟨?_, ?_⟩
  · convert hK using 1
    funext u
    exact he u
  · simp_rw [he]
    rw [integral_sub hSig (hMix.const_mul (1/2)),integral_const_mul,hVal]
    have hr : h*(q+1)-1 = h*(q+edge h) := by
      unfold edge
      field_simp [hh₀.ne'] <;> ring
    have hD := profile_deriv (d := d) (show 0 < q by linarith)
      (show 0 < h*(q+1)-1 by rw [hr]; positivity)
    rw [hD.deriv,hr,
      log_mul hh₀.ne' hE.ne',log_mul hh₀.ne' (show q+1 ≠ 0 by linarith),
      log_div (show q+1 ≠ 0 by linarith) hE.ne']
    have hS : (∫ u in Ioi (0 : ℝ), exp (-q*u)*sigmoid u) =
        ∫ u in Ioi (0 : ℝ), exp (-q*u)/(1+exp (-u)) := by
      simp only [sigmoid,div_eq_mul_inv]
    rw [hS]
    ring

/-- The width-profiled height is continuous across the shape-two floor. -/
theorem profile_continuous {h d : ℝ} :
    ContinuousOn (profiledHalf h d) (Ici 2) := by
  intro a ha
  let r (t : ℝ) := h*(t+1)-1
  have hr : Continuous r := by unfold r; fun_prop
  have ha' : 0 < a := (show (0:ℝ) < 2 by norm_num).trans_le ha
  have hpeak := (AF3StudentGamma.denominator_peak_derivative ha').continuousAt
  have h₁ : ContinuousAt (fun a ↦ r a*log (r a)) a :=
    continuous_mul_log.continuousAt.comp hr.continuousAt
  have h₂ : ContinuousAt (fun a ↦ (1+r a)*log (1+r a)) a :=
    continuous_mul_log.continuousAt.comp (continuousAt_const.add hr.continuousAt)
  exact ((hpeak.sub continuousAt_const).add ((h₁.sub h₂).div_const 2)).continuousWithinAt

/-- The profile tends to the optimized half-normal height at infinite shape. -/
theorem profile_limit {h d : ℝ} (hh : 0 < h) :
    Tendsto (profiledHalf h d) atTop
      (𝓝 (log 2-log (2*π)/2-log d-(log h+1)/2)) := by
  let r (q : ℝ) := h*(q+1)-1
  have hR : Tendsto r atTop atTop := by
    have hq : Tendsto (fun q : ℝ ↦ q+1) atTop atTop :=
      tendsto_atTop_add_const_right _ 1 tendsto_id
    exact tendsto_atTop_add_const_right _ (-1) ((tendsto_const_mul_atTop_of_pos hh).mpr hq)
  have htr : Tendsto (fun q : ℝ ↦ (1+r q)/q) atTop (𝓝 h) := by
    have h := (tendsto_inv_atTop_zero.const_add (1 : ℝ)).const_mul h
    rw [add_zero,mul_one] at h
    apply h.congr'
    filter_upwards [eventually_gt_atTop (0 : ℝ)] with q hq
    dsimp [r]
    field_simp [hq.ne'] <;> ring
  have hlog := htr.log hh.ne'
  have hp := (tendsto_mul_log_one_add_div_atTop 1).comp hR
  have hT := ((SS3Normal.normalizer_limit.const_add (log 2)).sub_const (log d)).sub
    ((hlog.add hp).div_const 2)
  have hC : log 2 + -(log (2*π)/2) - log d - (log h+1)/2 =
      log 2-log (2*π)/2-log d-(log h+1)/2 := by ring
  rw [hC] at hT
  apply hT.congr'
  filter_upwards [eventually_gt_atTop (0 : ℝ),hR.eventually (eventually_gt_atTop (0 : ℝ))]
    with q hq hr
  simp only [Function.comp_apply]
  change log 2+TDist.logNormalizer q-log d-
      (log ((1+r q)/q)+r q*log (1+1/r q))/2 = profiledHalf h d q
  have h₁ : 0 < 1+r q := by linarith
  have he : 1+1/r q = (1+r q)/r q := by field_simp [hr.ne'] <;> ring
  rw [he,log_div h₁.ne' hr.ne',log_div h₁.ne' hq.ne']
  unfold profiledHalf TwoPieceStudent.logPeak
  change _ = log 2+TDist.logNormalizer q+log q/2-log d+
    (r q*log (r q)-(1+r q)*log (1+r q))/2
  ring

/-- With minority mass strictly above one third, every optimized finite
shape is strictly below one of the two closed half-profile endpoints. -/
theorem finite_profile_below_corners {h d q : ℝ} (hh : 1/3 < h) (hq : 2 < q) :
    profiledHalf h d q < max (profiledHalf h d 2)
      (log 2-log (2*π)/2-log d-(log h+1)/2) := by
  apply AF3LaplaceOrder.interior_lt_endpoints profile_continuous
    (profile_limit (by linarith : 0 < h)) _ hq
  intro x hx hdx y hxy
  obtain ⟨hIx,hx_eq⟩ := derivative_kernel (d := d) hh hx
  obtain ⟨hIy,hy_eq⟩ := derivative_kernel (d := d) hh (hx.trans hxy)
  rw [hx_eq] at hdx
  rw [hy_eq]
  exact AF3LaplaceOrder.positive_after_concave (kernel_concave h) (kernel_zero h)
    (kernel_positive hh) hxy hIx hIy hdx

end
end UnivariateML.AF3StudentShape
end
