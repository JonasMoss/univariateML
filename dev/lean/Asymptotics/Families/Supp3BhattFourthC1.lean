module
public import Asymptotics.Families.Supp3BhattVarianceChart
public import Mathlib.Analysis.Calculus.ContDiff.Operations
import all Asymptotics.Families.Supp3BhattVarianceChart
public import Asymptotics.Chaining.HalfspaceClamp

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology
open scoped ContDiff
namespace Asymptotics.Supp3BhattFourthC1
open Supp3BhattVarianceChart
open BhattNormalLogTaylor (B H)

noncomputable def correction (r : ℝ×ℝ) :=
  if 0<r.2 then matched r.1 (tOfU r.2) else r.2*score r.1

theorem matched_zero (x : ℝ) : matched x 0=0 := by
  have h := physical_contrast (t:=0) (by norm_num) x
  simpa [matched,width,scale] using h.symm

theorem root_continuous : Continuous tOfU := by
  unfold tOfU
  fun_prop

theorem root_derivative {u : ℝ} (hu : 0<u) :
    HasDerivAt tOfU (1/(4*(tOfU u)^3)) u := by
  have h := ((hasDerivAt_id u).sqrt hu.ne').sqrt (sqrt_pos.mpr hu).ne'
  apply h.congr_deriv
  unfold tOfU
  simp only [id_eq,one_mul,mul_one]
  have h1 := sq_sqrt (sqrt_nonneg u)
  have h2 := sqrt_pos.mpr (sqrt_pos.mpr hu)
  field_simp [h2.ne', (sqrt_pos.mpr hu).ne']
  nlinarith only [h1]

theorem matched_smooth (n : ℕ) : ContDiff ℝ n (fun r : ℝ×ℝ ↦ matched r.1 r.2) := by
  have hw : ContDiff ℝ n (fun r : ℝ×ℝ ↦ 1+r.2^2/3) := by fun_prop
  have hwpos (r : ℝ×ℝ) : 0<1+r.2^2/3 := by positivity
  have hz := contDiff_fst.mul (hw.sqrt (fun r ↦ (hwpos r).ne'))
  have hh := ((H_joint_smooth n).comp (hz.prodMk contDiff_snd))
  have hP : ContDiff ℝ n (fun r : ℝ×ℝ ↦ r.1^2*r.2^2/6) := by fun_prop
  exact ((hh.sub hP).add ((hw.log (fun r ↦ (hwpos r).ne')).div_const 2))

noncomputable def matchedX (x t : ℝ) :=
  fderiv ℝ (fun r : ℝ×ℝ ↦ matched r.1 r.2) (x,t) (1,0)

theorem matchedX_continuous : Continuous (fun r : ℝ×ℝ ↦ matchedX r.1 r.2) := by
  have h := (matched_smooth 1).continuous_fderiv (by norm_num)
  exact h.clm_apply continuous_const

theorem matchedX_zero (x : ℝ) : matchedX x 0=0 := by
  have hd := ((matched_smooth 1).differentiable (by norm_num) (x,0)).hasFDerivAt
  have h := hd.comp_hasDerivAt x (HasDerivAt.prodMk (hasDerivAt_id x) (hasDerivAt_const x (0:ℝ)))
  have he : (fun y : ℝ ↦ matched y 0)=fun _ ↦ (0:ℝ) := funext matched_zero
  change HasDerivAt (fun y : ℝ ↦ matched y 0) (matchedX x 0) x at h
  rw [he] at h
  exact h.unique (hasDerivAt_const x 0)

theorem matched_joint_derivative (x t : ℝ) :
    HasFDerivAt (fun r : ℝ×ℝ ↦ matched r.1 r.2)
      (matchedX x t • ContinuousLinearMap.fst ℝ ℝ ℝ+
        matchedD x t • ContinuousLinearMap.snd ℝ ℝ ℝ) (x,t) := by
  let D := fderiv ℝ (fun r : ℝ×ℝ ↦ matched r.1 r.2) (x,t)
  have hd : HasFDerivAt (fun r : ℝ×ℝ ↦ matched r.1 r.2) D (x,t) :=
    ((matched_smooth 1).differentiable (by norm_num) (x,t)).hasFDerivAt
  have hs : D (0,1)=matchedD x t := by
    have h := hd.comp_hasDerivAt t (HasDerivAt.prodMk (hasDerivAt_const t x) (hasDerivAt_id t))
    exact h.unique (matched_derivative x t)
  apply hd.congr_fderiv
  apply ContinuousLinearMap.ext
  intro v
  have hv : v=v.1 • ((1,0):ℝ×ℝ)+v.2 • ((0,1):ℝ×ℝ) := by ext <;> simp
  conv_lhs => rw [hv,map_add,map_smul,map_smul,hs]
  change v.1*matchedX x t+v.2*matchedD x t=_
  simp [smul_eq_mul]
  ring

noncomputable def shapeDerivative (r : ℝ×ℝ) :=
  if 0<r.2 then matchedD r.1 (tOfU r.2)/(4*(tOfU r.2)^3) else score r.1

noncomputable def obsDerivative (r : ℝ×ℝ) :=
  if 0<r.2 then matchedX r.1 (tOfU r.2) else r.2*deriv score r.1

theorem derivative_positive {r : ℝ×ℝ} (hr : 0<r.2) :
    HasFDerivAt correction
      (obsDerivative r • ContinuousLinearMap.fst ℝ ℝ ℝ+
        shapeDerivative r • ContinuousLinearMap.snd ℝ ℝ ℝ) r := by
  have hT := (root_derivative hr).comp_hasFDerivAt r (ContinuousLinearMap.snd ℝ ℝ ℝ).hasFDerivAt
  have hp := (ContinuousLinearMap.fst ℝ ℝ ℝ).hasFDerivAt (x:=r)
  have hd := (matched_joint_derivative r.1 (tOfU r.2)).comp r (hp.prodMk hT)
  apply (hd.congr_of_eventuallyEq ?_).congr_fderiv
  · apply ContinuousLinearMap.ext
    intro v
    simp [obsDerivative,shapeDerivative,hr,ContinuousLinearMap.comp_apply,
      ContinuousLinearMap.prod_apply,smul_eq_mul]
    ring
  · filter_upwards [(isOpen_lt continuous_const continuous_snd).mem_nhds hr] with q hq
    simp [correction,show 0<q.2 from hq]

noncomputable def derivativeEnvelope (x t : ℝ) :=
  500*(B (x*sqrt (1+t^2/3)))^5+8*|x| *(B (x*sqrt (1+t^2/3)))^2+
    (2*x^4+4*x^2)/135+x^4/405+1

theorem derivativeEnvelope_nonneg (x t : ℝ) : 0≤derivativeEnvelope x t := by
  unfold derivativeEnvelope B
  positivity

theorem shape_error {x u : ℝ} (hu : 0<u) (ht : tOfU u≤1) :
    |shapeDerivative (x,u)-score x|≤derivativeEnvelope x (tOfU u)*tOfU u/4 := by
  let t := tOfU u
  have ht0 : 0<t := tOfU_pos hu
  have h := matched_derivative_bound ⟨ht0.le,ht⟩ x
  rw [shapeDerivative,if_pos hu]
  change |matchedD x t/(4*t^3)-score x|≤_
  rw [show matchedD x t/(4*t^3)-score x=(matchedD x t-4*t^3*score x)/(4*t^3) by field_simp]
  rw [abs_div,abs_of_pos (by positivity : 0<4*t^3)]
  apply (div_le_iff₀ (by positivity : 0<4*t^3)).2
  exact h.trans_eq (by change derivativeEnvelope x t*t^4=_; ring)

theorem bound_root (x : ℝ) :
    Tendsto (fun r : ℝ×ℝ ↦ derivativeEnvelope r.1 (tOfU r.2)*tOfU r.2/4)
      (𝓝 (x,0)) (𝓝 0) := by
  have h : Continuous (fun r : ℝ×ℝ ↦ derivativeEnvelope r.1 (tOfU r.2)*tOfU r.2/4) := by
    unfold derivativeEnvelope B tOfU
    fun_prop
  simpa [tOfU] using h.continuousAt.tendsto (x:=(x,0))

theorem shape_continuousAt_zero (x : ℝ) : ContinuousAt shapeDerivative (x,0) := by
  have h : Tendsto (fun r : ℝ×ℝ ↦ |shapeDerivative r-score r.1|) (𝓝 (x,0)) (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (bound_root x)
    · exact Eventually.of_forall fun _ ↦ abs_nonneg _
    · have ht : ∀ᶠ r : ℝ×ℝ in 𝓝 (x,0), tOfU r.2<1 :=
        ((root_continuous.comp continuous_snd).continuousAt (x:=(x,0))).tendsto
          (by simpa [tOfU] using Iio_mem_nhds (by norm_num : (0:ℝ)<1) : Iio (1:ℝ)∈𝓝 (tOfU (0:ℝ)))
      filter_upwards [ht] with r hr
      by_cases hu : 0<r.2
      · exact shape_error hu hr.le
      · rw [shapeDerivative,if_neg hu,sub_self,abs_zero]
        have hE := derivativeEnvelope_nonneg r.1 (tOfU r.2)
        have ht0 : 0≤tOfU r.2 := sqrt_nonneg _
        positivity
  have hscore : Continuous (fun r : ℝ×ℝ ↦ score r.1) := by unfold score; fun_prop
  have h1 : Tendsto (fun r : ℝ×ℝ ↦ shapeDerivative r-score r.1) (𝓝 (x,0)) (𝓝 0) :=
    tendsto_zero_iff_norm_tendsto_zero.mpr (by simpa [Real.norm_eq_abs] using h)
  have h2 := h1.add hscore.continuousAt.tendsto
  have h3 : Tendsto shapeDerivative (𝓝 (x,0)) (𝓝 (score x)) := by
    convert h2 using 1
    · funext r; ring
    · simp
  simpa [ContinuousAt,shapeDerivative] using h3

noncomputable def factor (r : ℝ×ℝ) :=
  if 0<r.2 then matched r.1 (tOfU r.2)/r.2 else score r.1

theorem correction_factor (r : ℝ×ℝ) : correction r=r.2*factor r := by
  by_cases h : 0<r.2
  · simp [correction,factor,h]
    field_simp [h.ne']
  · simp [correction,factor,h]

theorem factor_error {x u : ℝ} (hu : 0<u) (ht : tOfU u≤1) :
    |factor (x,u)-score x|≤derivativeEnvelope x (tOfU u)*tOfU u := by
  let t := tOfU u
  have ht0 : 0<t := tOfU_pos hu
  have h := quartic_log_bound ⟨ht0.le,ht⟩ x
  rw [physical_contrast ht0.le] at h
  have he : t^4=u := tOfU_fourth hu.le
  rw [factor,if_pos hu]
  change |matched x t/u-score x|≤_
  rw [show matched x t/u-score x=(matched x t-u*score x)/u by field_simp [hu.ne'],
    abs_div,abs_of_pos hu]
  apply (div_le_iff₀ hu).2
  change |matched x t-u*score x|≤derivativeEnvelope x t*t*u
  rw [←he]
  refine h.trans ?_
  change (500*B (x*sqrt (1+t^2/3))^5+(x^4+2*x^2)/270+x^4/1620+1)*t^5≤
    derivativeEnvelope x t*t*t^4
  unfold derivativeEnvelope
  have hC : 0≤8*|x| *B (x*sqrt (1+t^2/3))^2+
      (2*x^4+4*x^2)/135+x^4/405-((x^4+2*x^2)/270+x^4/1620) := by
    nlinarith only [show 0≤8*|x| *B (x*sqrt (1+t^2/3))^2 by positivity,
      sq_nonneg x,show 0≤x^4 by positivity]
  nlinarith only [mul_nonneg hC (pow_nonneg ht0.le 5)]

theorem factor_continuousAt_zero (x : ℝ) : ContinuousAt factor (x,0) := by
  have h : Tendsto (fun r : ℝ×ℝ ↦ |factor r-score r.1|) (𝓝 (x,0)) (𝓝 0) := by
    have hb := (bound_root x).const_mul 4
    have he : Tendsto (fun r : ℝ×ℝ ↦ derivativeEnvelope r.1 (tOfU r.2)*tOfU r.2)
        (𝓝 (x,0)) (𝓝 0) := by
      rw [mul_zero] at hb
      convert hb using 1
      funext r; ring
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds he
    · exact Eventually.of_forall fun _ ↦ abs_nonneg _
    · have ht : ∀ᶠ r : ℝ×ℝ in 𝓝 (x,0), tOfU r.2<1 :=
        ((root_continuous.comp continuous_snd).continuousAt (x:=(x,0))).tendsto
          (by simpa [tOfU] using Iio_mem_nhds (by norm_num : (0:ℝ)<1) : Iio (1:ℝ)∈𝓝 (tOfU (0:ℝ)))
      filter_upwards [ht] with r hr
      by_cases hu : 0<r.2
      · exact factor_error hu hr.le
      · rw [factor,if_neg hu,sub_self,abs_zero]
        have hE := derivativeEnvelope_nonneg r.1 (tOfU r.2)
        have ht0 : 0≤tOfU r.2 := sqrt_nonneg _
        positivity
  have hscore : Continuous (fun r : ℝ×ℝ ↦ score r.1) := by unfold score; fun_prop
  have h1 : Tendsto (fun r : ℝ×ℝ ↦ factor r-score r.1) (𝓝 (x,0)) (𝓝 0) :=
    tendsto_zero_iff_norm_tendsto_zero.mpr (by simpa [Real.norm_eq_abs] using h)
  have h2 := h1.add hscore.continuousAt.tendsto
  have h3 : Tendsto factor (𝓝 (x,0)) (𝓝 (score x)) := by
    convert h2 using 1
    · funext r; ring
    · simp
  simpa [ContinuousAt,factor] using h3

theorem derivative_zero (x : ℝ) :
    HasFDerivAt correction (score x • ContinuousLinearMap.snd ℝ ℝ ℝ) (x,0) := by
  rw [hasFDerivAt_iff_isLittleO]
  apply Asymptotics.isLittleO_iff.mpr
  intro ε hε
  have hf := factor_continuousAt_zero x
  have ht : ∀ᶠ r : ℝ×ℝ in 𝓝 (x,0), |factor r-score x|≤ε := by
    have h : ∀ᶠ r : ℝ×ℝ in 𝓝 (x,0), dist (factor r) (factor (x,0))<ε :=
      hf.tendsto (Metric.ball_mem_nhds _ hε)
    filter_upwards [h] with r hr
    simpa [Real.dist_eq,factor] using hr.le
  filter_upwards [ht] with r hr
  rw [correction_factor,correction_factor]
  change ‖r.2*factor r-0*factor (x,0)-score x*(r.2-0)‖≤_
  rw [zero_mul,sub_zero,sub_zero,show r.2*factor r-score x*r.2=r.2*(factor r-score x) by ring,
    Real.norm_eq_abs,abs_mul]
  have h := norm_snd_le (r-(x,(0:ℝ)))
  change ‖r.2-0‖≤_ at h
  rw [sub_zero,Real.norm_eq_abs] at h
  exact (mul_le_mul h hr (abs_nonneg _) (norm_nonneg _)).trans_eq (by ring)

private theorem score_smooth : ContDiff ℝ 2 score := by
  unfold score
  fun_prop

private theorem scoreD_continuous : Continuous (deriv score) :=
  score_smooth.continuous_deriv (by norm_num)

theorem matchedD_continuous : Continuous (fun r : ℝ×ℝ ↦ matchedD r.1 r.2) := by
  have h := (matched_smooth 1).continuous_fderiv (by norm_num)
  have he : (fun r : ℝ×ℝ ↦ fderiv ℝ (fun q : ℝ×ℝ ↦ matched q.1 q.2) r (0,1)) =
      fun r : ℝ×ℝ ↦ matchedD r.1 r.2 := by
    funext r
    have hd := (matched_joint_derivative r.1 r.2).fderiv
    rw [hd]
    simp
  rw [←he]
  exact h.clm_apply continuous_const

theorem shape_continuous : Continuous shapeDerivative := by
  apply continuous_iff_continuousAt.mpr
  intro r
  rcases lt_trichotomy r.2 0 with hn|hz|hp
  · apply (show ContinuousAt (fun r : ℝ×ℝ ↦ score r.1) r from
      score_smooth.continuous.continuousAt.comp continuous_fst.continuousAt).congr
    filter_upwards [(isOpen_lt continuous_snd continuous_const).mem_nhds hn] with q hq
    simp [shapeDerivative, not_lt.mpr (show q.2<0 from hq).le]
  · obtain ⟨x,u⟩ := r
    change u=0 at hz
    subst u
    exact shape_continuousAt_zero x
  · have hT := root_continuous.comp (continuous_snd : Continuous (Prod.snd : ℝ×ℝ→ℝ))
    have hP := matchedD_continuous.comp (continuous_fst.prodMk hT)
    have hC := hP.continuousAt.div ((continuous_const.mul (hT.pow 3)).continuousAt)
      (show 4*(tOfU r.2)^3≠0 by positivity [tOfU_pos hp])
    apply hC.congr
    filter_upwards [(isOpen_lt continuous_const continuous_snd).mem_nhds hp] with q hq
    simp [shapeDerivative,show 0<q.2 from hq]

theorem obs_continuous : Continuous obsDerivative := by
  have hT := root_continuous.comp (continuous_snd : Continuous (Prod.snd : ℝ×ℝ→ℝ))
  have hP := matchedX_continuous.comp (continuous_fst.prodMk hT)
  have hN : Continuous (fun r : ℝ×ℝ ↦ r.2*deriv score r.1) :=
    continuous_snd.mul (scoreD_continuous.comp continuous_fst)
  apply continuous_iff_continuousAt.mpr
  intro r
  rcases lt_trichotomy r.2 0 with hn|hz|hp
  · apply hN.continuousAt.congr
    filter_upwards [(isOpen_lt continuous_snd continuous_const).mem_nhds hn] with q hq
    simp [obsDerivative,not_lt.mpr (show q.2<0 from hq).le]
  · have hp0 : matchedX r.1 (tOfU r.2)=0 := by rw [hz]; simpa [tOfU] using matchedX_zero r.1
    have hn0 : r.2*deriv score r.1=0 := by simp [hz]
    rw [ContinuousAt,show obsDerivative r=0 by simp [obsDerivative,hz]]
    have h1 := hP.continuousAt (x:=r).tendsto
    have h2 := hN.continuousAt (x:=r).tendsto
    change Tendsto (fun q : ℝ×ℝ ↦ matchedX q.1 (tOfU q.2)) (𝓝 r) (𝓝 (matchedX r.1 (tOfU r.2))) at h1
    rw [hp0] at h1
    rw [hn0] at h2
    intro U hU
    have hU1 : ∀ᶠ q : ℝ×ℝ in 𝓝 r, matchedX q.1 (tOfU q.2)∈U := h1 hU
    have hU2 : ∀ᶠ q : ℝ×ℝ in 𝓝 r, q.2*deriv score q.1∈U := h2 hU
    change ∀ᶠ q : ℝ×ℝ in 𝓝 r, obsDerivative q∈U
    filter_upwards [hU1,hU2] with q hq hq'
    change obsDerivative q∈U
    by_cases h : 0<q.2
    · rw [obsDerivative,if_pos h]
      exact hq
    · rw [obsDerivative,if_neg h]
      exact hq'
  · apply hP.continuousAt.congr
    filter_upwards [(isOpen_lt continuous_const continuous_snd).mem_nhds hp] with q hq
    simp [obsDerivative,show 0<q.2 from hq]

theorem correction_C1 : ContDiff ℝ 1 correction := by
  rw [contDiff_one_iff_hasFDerivAt]
  let D (r : ℝ×ℝ) := obsDerivative r • ContinuousLinearMap.fst ℝ ℝ ℝ+
      shapeDerivative r • ContinuousLinearMap.snd ℝ ℝ ℝ
  refine ⟨D,(obs_continuous.smul continuous_const).add (shape_continuous.smul continuous_const),?_⟩
  intro r
  rcases lt_trichotomy r.2 0 with hn|hz|hp
  · have h := ((score_smooth.differentiable (by norm_num) r.1).hasDerivAt).comp_hasFDerivAt r
        (ContinuousLinearMap.fst ℝ ℝ ℝ).hasFDerivAt
    have hh := (ContinuousLinearMap.snd ℝ ℝ ℝ).hasFDerivAt.mul h
    apply (hh.congr_of_eventuallyEq ?_).congr_fderiv
    · apply ContinuousLinearMap.ext
      intro v
      simp [D,obsDerivative,shapeDerivative,not_lt.mpr hn.le,smul_eq_mul]
      ring
    · filter_upwards [(isOpen_lt continuous_snd continuous_const).mem_nhds hn] with q hq
      simp [correction,not_lt.mpr (show q.2<0 from hq).le]
  · obtain ⟨x,u⟩ := r
    change u=0 at hz
    subst u
    simpa [D,obsDerivative,shapeDerivative] using derivative_zero x
  · exact derivative_positive hp

theorem correction_derivative (r : ℝ×ℝ) :
    HasFDerivAt correction (obsDerivative r • ContinuousLinearMap.fst ℝ ℝ ℝ+
      shapeDerivative r • ContinuousLinearMap.snd ℝ ℝ ℝ) r := by
  rcases lt_trichotomy r.2 0 with hn|hz|hp
  · have h := ((score_smooth.differentiable (by norm_num) r.1).hasDerivAt).comp_hasFDerivAt r
        (ContinuousLinearMap.fst ℝ ℝ ℝ).hasFDerivAt
    have hh := (ContinuousLinearMap.snd ℝ ℝ ℝ).hasFDerivAt.mul h
    apply (hh.congr_of_eventuallyEq ?_).congr_fderiv
    · apply ContinuousLinearMap.ext
      intro v
      simp [obsDerivative,shapeDerivative,not_lt.mpr hn.le,smul_eq_mul]
      ring
    · filter_upwards [(isOpen_lt continuous_snd continuous_const).mem_nhds hn] with q hq
      simp [correction,not_lt.mpr (show q.2<0 from hq).le]
  · obtain ⟨x,u⟩ := r
    change u=0 at hz
    subst u
    simpa [obsDerivative,shapeDerivative] using derivative_zero x
  · exact derivative_positive hp

theorem matchedX_formula (x t : ℝ) :
    matchedX x t= -t*moment1 (x*sqrt (1+t^2/3)) t*sqrt (1+t^2/3)-x*t^2/3 := by
  let s := sqrt (1+t^2/3)
  have hd := (observation_derivative (x*s) t).comp x ((hasDerivAt_id x).mul_const s)
  have hp := (((hasDerivAt_id x).pow 2).mul_const (t^2/6))
  have hf := (hd.sub hp).add_const (log (1+t^2/3)/2)
  have h := ((matched_smooth 1).differentiable (by norm_num) (x,t)).hasFDerivAt.comp_hasDerivAt x
      (HasDerivAt.prodMk (hasDerivAt_id x) (hasDerivAt_const x t))
  change HasDerivAt (fun y : ℝ ↦ matched y t) (matchedX x t) x at h
  have he : HasDerivAt (fun y : ℝ ↦ matched y t) (-t*moment1 (x*s) t*s-x*t^2/3) x := by
    convert hf using 1
    · funext y
      unfold matched
      dsimp [s]
      ring
    · simp
      ring
  exact h.unique he

theorem sqrt_box {t : ℝ} (ht : t∈Icc (0:ℝ) 1) :
    0≤sqrt (1+t^2/3) ∧ sqrt (1+t^2/3)≤2 := by
  refine ⟨sqrt_nonneg _,(Real.sqrt_le_left (by norm_num)).2 ?_⟩
  have h : t^2 ≤ 1^2 := pow_le_pow_left₀ ht.1 ht.2 2
  linarith

/-- A polynomial bound on both partial derivatives on the quartic
chart, uniform up to the seam. -/
theorem derivative_box {Z : ℝ} (hZ : 1≤Z) {x u : ℝ} (hx : |x|≤Z) (hu : u∈Icc (0:ℝ) 1) :
    |obsDerivative (x,u)|≤3*(1+Z)^5 ∧
    |shapeDerivative (x,u)|≤20000*(1+Z)^5 := by
  have hZ0 : 0≤Z := by linarith
  let t := tOfU u
  have ht0 : 0≤t := sqrt_nonneg _
  have he := tOfU_fourth hu.1
  have ht1 : t≤1 := by
    by_contra! h
    have hh := pow_lt_pow_left₀ h (by norm_num : (0:ℝ)≤1) (by decide : (4:ℕ)≠0)
    change 1^4<t^4 at hh
    rw [he] at hh
    norm_num at hh
    linarith [hu.2]
  have ht : t∈Icc (0:ℝ) 1 := ⟨ht0,ht1⟩
  let s := sqrt (1+t^2/3)
  have hs : 0≤s := (sqrt_box ht).1
  have hs2 : s≤2 := (sqrt_box ht).2
  have hz : |x*s|≤2*Z := by
    rw [abs_mul,abs_of_nonneg hs]
    nlinarith only [mul_le_mul hx hs2 hs hZ0]
  have hB : B (x*s)≤2*(1+Z) := by unfold B; linarith
  have hB0 : 0≤B (x*s) := (BhattNormalLogTaylor.B_pos _).le
  have hW : 1≤1+Z := by linarith
  have hW0 : 0≤1+Z := by linarith
  have hPow (k : ℕ) (hk : k≤5) : (1+Z)^k≤(1+Z)^5 := pow_le_pow_right₀ hW hk
  have hX2 : x^2≤Z^2 := by simpa [sq_abs] using pow_le_pow_left₀ (abs_nonneg x) hx 2
  have hX4 : x^4≤Z^4 := by
    have h := pow_le_pow_left₀ (abs_nonneg x) hx 4
    rwa [show |x|^4=x^4 by rw [show (4:ℕ)=2*2 by decide,pow_mul,sq_abs,←pow_mul]] at h
  have hScore : |score x|≤(1+Z)^5 := by
    unfold score
    rw [abs_div,abs_neg,abs_of_pos (by norm_num : (0:ℝ)<180)]
    refine (div_le_div_of_nonneg_right ((abs_add_le _ _).trans
      (add_le_add (abs_sub _ _) le_rfl)) (by norm_num)).trans ?_
    rw [abs_of_nonneg (by positivity : 0≤x^4),abs_of_nonneg (by positivity : 0≤6*x^2),
      abs_of_nonneg (by norm_num : (0:ℝ)≤3)]
    have h2 := (pow_le_pow_left₀ hZ0 (by linarith : Z≤1+Z) 2).trans (hPow 2 (by decide))
    have h4 := (pow_le_pow_left₀ hZ0 (by linarith : Z≤1+Z) 4).trans (hPow 4 (by decide))
    have h0 := hPow 0 (by decide)
    norm_num at h0
    nlinarith only [hX2,hX4,h2,h4,h0]
  by_cases hp : 0<u
  · have hM := (moment_bounds (z:=x*s) (t:=t) (by rwa [abs_of_nonneg ht0])).1
    have hObs : |matchedX x t|≤2+Z := by
      rw [matchedX_formula]
      change |-t*moment1 (x*s) t*s-x*t^2/3|≤_
      refine (abs_sub _ _).trans ?_
      rw [abs_mul,abs_mul,abs_neg,abs_of_nonneg ht0,abs_of_nonneg hs,
        abs_div,abs_mul,abs_of_nonneg (sq_nonneg t),abs_of_pos (by norm_num : (0:ℝ)<3)]
      have hm := mul_le_mul (mul_le_mul ht1 hM (abs_nonneg _) (by norm_num : (0:ℝ)≤1)) hs2 hs (by norm_num : (0:ℝ)≤1*1)
      have hT2 : t^2≤1 := by nlinarith only [mul_nonneg ht0 (sub_nonneg.mpr ht1),ht1]
      have hX := mul_le_mul hx hT2 (sq_nonneg t) hZ0
      nlinarith only [hm,hX,hZ0]
    have hE : derivativeEnvelope x t≤17000*(1+Z)^5 := by
      unfold derivativeEnvelope
      change 500*(B (x*s))^5+8*|x| *(B (x*s))^2+(2*x^4+4*x^2)/135+x^4/405+1≤_
      have hb5 := pow_le_pow_left₀ hB0 hB 5
      have hb2 := pow_le_pow_left₀ hB0 hB 2
      rw [mul_pow] at hb5 hb2
      norm_num at hb5 hb2
      have hK : |x| *(B (x*s))^2≤4*(1+Z)^3 := by
        have h := mul_le_mul (show |x|≤1+Z by linarith) hb2 (sq_nonneg _) hW0
        exact h.trans_eq (by ring)
      have h2 := (pow_le_pow_left₀ hZ0 (by linarith : Z≤1+Z) 2).trans (hPow 2 (by decide))
      have h4 := (pow_le_pow_left₀ hZ0 (by linarith : Z≤1+Z) 4).trans (hPow 4 (by decide))
      have h0 := hPow 0 (by decide)
      norm_num at h0
      nlinarith only [hb5,hK,hPow 3 (by decide),hX2,hX4,h2,h4,h0]
    constructor
    · rw [obsDerivative,if_pos hp]
      have h1 := hPow 1 (by decide)
      have h0 := hPow 0 (by decide)
      norm_num at h1 h0
      exact hObs.trans (by linarith)
    · have h := shape_error (x:=x) hp ht1
      change |shapeDerivative (x,u)-score x|≤derivativeEnvelope x t*t/4 at h
      have hE' := mul_le_mul hE ht1 ht0 (by positivity : 0≤17000*(1+Z)^5)
      have hAbs := abs_sub_le (shapeDerivative (x,u)) (score x) 0
      rw [sub_zero,sub_zero] at hAbs
      linarith only [hAbs,h,hE',hScore,pow_nonneg hW0 5]
  · have h0 : u=0 := le_antisymm (le_of_not_gt hp) hu.1
    simp only [obsDerivative,shapeDerivative,if_neg hp,h0,lt_self_iff_false,if_false,zero_mul,abs_zero]
    exact ⟨by have := pow_nonneg hW0 5; linarith,hScore.trans (by have := pow_nonneg hW0 5; linarith)⟩

/-- The extension is uniformly Lipschitz on each observation/shape box,
with polynomial growth in the observation bound. -/
theorem correction_box_lip {Z : ℝ} (hZ : 1≤Z) {r q : ℝ×ℝ}
    (hr : r∈Icc (-Z) Z ×ˢ Icc (0:ℝ) 1)
    (hq : q∈Icc (-Z) Z ×ˢ Icc (0:ℝ) 1) :
    ‖correction r-correction q‖≤20003*(1+Z)^5*‖r-q‖ := by
  have hc := (convex_Icc (𝕜:=ℝ) (-Z) Z).prod (convex_Icc (𝕜:=ℝ) (0:ℝ) 1)
  apply hc.norm_image_sub_le_of_norm_fderiv_le (𝕜:=ℝ)
    (fun v _ ↦ (correction_derivative v).differentiableAt) ?_ hq hr
  intro v hv
  rw [(correction_derivative v).fderiv]
  have hb := derivative_box hZ (abs_le.mpr hv.1) hv.2
  apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
  intro w
  simp only [ContinuousLinearMap.add_apply,ContinuousLinearMap.smul_apply,
    smul_eq_mul]
  rw [Real.norm_eq_abs]
  refine (abs_add_le _ _).trans ?_
  rw [abs_mul,abs_mul]
  have h1 : |w.1|≤‖w‖ := by rw [← Real.norm_eq_abs]; exact norm_fst_le w
  have h2 : |w.2|≤‖w‖ := by rw [← Real.norm_eq_abs]; exact norm_snd_le w
  have h3 := mul_le_mul hb.1 h1 (abs_nonneg _) (by positivity : 0≤3*(1+Z)^5)
  have h4 := mul_le_mul hb.2 h2 (abs_nonneg _) (by positivity : 0≤20000*(1+Z)^5)
  convert add_le_add h3 h4 using 1 <;> first | rfl | ring

#print axioms correction_box_lip
#print axioms derivative_box
#print axioms correction_C1
#print axioms derivative_zero
#print axioms shape_continuousAt_zero
#print axioms derivative_positive
#print axioms matched_joint_derivative
end Asymptotics.Supp3BhattFourthC1
