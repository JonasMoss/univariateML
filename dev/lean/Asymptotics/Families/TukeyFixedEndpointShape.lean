module
public import Asymptotics.Families.TukeyFractionalResidual
public import Asymptotics.Families.TukeyUniformShapeScore
import all Asymptotics.Families.TukeyFractionalResidual
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Families.TukeyHeldScaleSelection
import all UnivariateML.Family.AE10TukeyLambda
import all UnivariateML.Family.AE4TukeyLambda
import all UnivariateML.Family.LocScaleTukeyLambda

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.TukeyLambdaRegular
open UnivariateML.AE10TukeyLambda
open UnivariateML.AE4TukeyLambda (quantileExtended)

noncomputable def shapeVelocity (l u : ℝ) :=
  u^l*log u-(1-u)^l*log (1-u)

noncomputable def shapeLogWeight (l u : ℝ) :=
  u^(l-1)*log u+(1-u)^(l-1)*log (1-u)

noncomputable def fixedEndpointShapeScore (l u : ℝ) :=
  -1/l-shapeLogWeight l u/jumpWeightDenom l u+
    jumpWeightSlope l u*shapeVelocity l u/(l*(jumpWeightDenom l u)^2)

/-- Actual fixed-endpoint shape score for a vanishing-edge truth.
The inverse quantile moves in this derivative; the derivative is not
taken at a fixed quantile value. -/
theorem subuniformFixedEndpoint_score {l u : ℝ} (hl : 0<l) (h1 : l<1) (hu : u∈Ioo 0 1) :
    HasDerivAt (fun t ↦ log (density (physical (subuniformParam l) u) (subuniformParam t)))
      (fixedEndpointShapeScore l u) l := by
  let x := physical (subuniformParam l) u
  let A (t : ℝ) : ℝ×ℝ := (t,(x-1)/t)
  let C (t : ℝ) := interiorCDF (A t)
  let D := jumpWeightDenom l u
  let B := jumpWeightSlope l u
  let V := shapeVelocity l u
  have hx : quantileExtended l u=(x-1)/l := by
    change UnivariateML.TLHeldScale.Q l u=(1+l*UnivariateML.TLHeldScale.Q l u-1)/l
    rw [add_sub_cancel_left,mul_div_cancel_left₀ _ hl.ne']
  have hA : AnalyticAt ℝ A l := analyticAt_id.prod (analyticAt_const.div analyticAt_id hl.ne')
  have hCA : AnalyticAt ℝ interiorCDF (A l) := by
    have h := analytic_CDF (l:=l) hu
    rwa [hx] at h
  have hC : AnalyticAt ℝ C l := hCA.comp (x:=l) hA
  have hCu : C l=u := interiorCDF_eq hu hx
  have he : ∀ᶠ t in 𝓝 l,C t∈Ioo 0 1 ∧ quantileExtended t (C t)=(x-1)/t :=
    hA.continuousAt.tendsto.eventually (close_inversion hu hx)
  have hD : 0<D := jumpWeightDenom_pos hu
  have hder := hC.differentiableAt.hasDerivAt
  let d := deriv C l
  have hder' : HasDerivAt C d l := hder
  have hU := hder'.rpow (hasDerivAt_id l) (by rw [hCu]; exact hu.1)
  have hV := ((hasDerivAt_const l (1:ℝ)).sub hder').rpow (hasDerivAt_id l)
    (by change 0<1-C l; rw [hCu]; exact sub_pos.mpr hu.2)
  have heq : (fun t ↦ C t^t-(1-C t)^t)=ᶠ[𝓝 l] fun _ ↦ x-1 := by
    filter_upwards [he,Ioi_mem_nhds hl] with t ht ht0
    have hh := ht.2
    rw [quantileExtended] at hh
    simp only [if_neg (show t≠0 from ne_of_gt ht0)] at hh
    exact (div_left_inj₀ (show t≠0 from ne_of_gt ht0)).mp hh
  have htemp := (hU.sub hV)
  have hzero := (htemp.congr_of_eventuallyEq heq.symm).unique (hasDerivAt_const l (x-1))
  have hd : d= -V/(l*D) := by
    simp only [hCu,id_eq,Pi.sub_apply,Pi.neg_apply] at hzero
    apply (eq_div_iff (mul_pos hl hD).ne').mpr
    unfold V D shapeVelocity jumpWeightDenom
    linarith only [hzero]
  have hU' := hder'.rpow ((hasDerivAt_id l).sub_const 1) (by rw [hCu]; exact hu.1)
  have hV' := ((hasDerivAt_const l (1:ℝ)).sub hder').rpow ((hasDerivAt_id l).sub_const 1)
    (by change 0<1-C l; rw [hCu]; exact sub_pos.mpr hu.2)
  have hW' := (hasDerivAt_id l).mul (hU'.add hV')
  have hpos : 0<l*(C l^(l-1)+(1-C l)^(l-1)) := by rw [hCu]; exact mul_pos hl hD
  have hlog := (hW'.log hpos.ne').neg
  have hfinal : HasDerivAt (fun t ↦ -log (t*(C t^(t-1)+(1-C t)^(t-1))))
      (fixedEndpointShapeScore l u) l := by
    convert hlog using 1
    · funext t; rfl
    · unfold fixedEndpointShapeScore shapeLogWeight shapeVelocity jumpWeightSlope jumpWeightDenom
      simp only [hCu,id_eq,Pi.sub_apply,Pi.add_apply,Pi.mul_apply,Pi.pow_apply,Pi.neg_apply]
      rw [hd]
      dsimp [D,V,jumpWeightDenom,shapeVelocity]
      field_simp [hl.ne',show u^(l-1)+(1-u)^(l-1)≠0 from hD.ne']
      ring
  apply hfinal.congr_of_eventuallyEq
  filter_upwards [he,Ioo_mem_nhds hl h1] with t ht ht0
  have hQ : UnivariateML.TLHeldScale.Q t (C t)=(x-1)/t := ht.2
  have hh := boundedCap_density_graph_exp ht0.2 (subuniformParam_cap ht0.1 ht0.2) ht.1 hQ
  rw [hh,log_exp]
  change -log t-log ((C t)^(t-1)+(1-C t)^(t-1)) =
    -log (t*((C t)^(t-1)+(1-C t)^(t-1)))
  rw [log_mul ht0.1.ne' (show C t^(t-1)+(1-C t)^(t-1)≠0 from (jumpWeightDenom_pos ht.1).ne')]
  ring

theorem fixedEndpointShapeScore_reflect (l u : ℝ) :
    fixedEndpointShapeScore l (1-u)=fixedEndpointShapeScore l u := by
  unfold fixedEndpointShapeScore shapeLogWeight shapeVelocity jumpWeightSlope jumpWeightDenom
  rw [show 1-(1-u)=u by ring]
  ring

theorem fixedEndpointShapeScore_bound {l : ℝ} (hl : 0<l) (h1 : l<1) :
    ∃ C>0,∀ u∈Ioo (0:ℝ) 1,
      |fixedEndpointShapeScore l u|≤C*(1+|log u|+|log (1-u)|) := by
  let C := 3/l+2
  have hC : 0<C := by dsimp [C]; positivity
  refine ⟨C,hC,?_⟩
  have hbound (u : ℝ) (hu : u∈Ioo (0:ℝ) 1) (hh : u≤1/2) :
      |fixedEndpointShapeScore l u|≤C*(1+|log u|+|log (1-u)|) := by
    let v := 1-u
    let D := jumpWeightDenom l u
    have hv : 0<v := sub_pos.mpr hu.2
    have hv1 : v≤1 := by dsimp [v]; linarith [hu.1]
    have huv : u≤v := by dsimp [v]; linarith
    have hD : 0<D := jumpWeightDenom_pos hu
    have hDu : u^(l-1)≤D := le_add_of_nonneg_right (rpow_nonneg hv.le _)
    have hDv : v^(l-1)≤D := le_add_of_nonneg_left (rpow_nonneg hu.1.le _)
    have hL : |shapeLogWeight l u/D|≤ |log u|+|log v| := by
      rw [abs_div,abs_of_pos hD]
      apply (div_le_iff₀ hD).mpr
      unfold shapeLogWeight
      apply (abs_add_le _ _).trans
      rw [abs_mul,abs_mul,abs_of_nonneg (rpow_nonneg hu.1.le _),abs_of_nonneg (rpow_nonneg hv.le _)]
      calc
        _ ≤ D*|log u|+D*|log v| :=
          add_le_add (mul_le_mul_of_nonneg_right hDu (abs_nonneg _)) (mul_le_mul_of_nonneg_right hDv (abs_nonneg _))
        _ = _ := by ring
    have hB : |jumpWeightSlope l u|≤(1-l)*u^(l-2) := by
      have hpow := rpow_le_rpow_of_nonpos hu.1 huv (show l-2≤0 by linarith)
      unfold jumpWeightSlope
      rw [abs_mul,abs_of_neg (sub_neg.mpr h1),abs_of_nonneg (sub_nonneg.mpr hpow),neg_sub]
      exact mul_le_mul_of_nonneg_left (sub_le_self _ (rpow_nonneg hv.le _)) (sub_nonneg.mpr h1.le)
    have hlogv : |log v|≤2*u := by
      rw [abs_of_nonpos (log_nonpos hv.le hv1)]
      have h := log_le_sub_one_of_pos (inv_pos.mpr hv)
      rw [log_inv] at h
      have he : v⁻¹-1=u/v := by apply (eq_div_iff hv.ne').mpr; rw [sub_mul,inv_mul_cancel₀ hv.ne',one_mul]; dsimp [v]; ring
      rw [he] at h
      exact h.trans ((div_le_iff₀ hv).mpr (by dsimp [v]; nlinarith [mul_nonneg hu.1.le (show 0≤1-2*u by linarith)]))
    have hV : |shapeVelocity l u|≤u^l*(|log u|+2) := by
      unfold shapeVelocity
      apply (abs_sub _ _).trans
      rw [abs_mul,abs_mul,abs_of_nonneg (rpow_nonneg hu.1.le _),abs_of_nonneg (rpow_nonneg hv.le _)]
      have h₁ := mul_le_mul_of_nonneg_left hlogv (rpow_nonneg hv.le l)
      have h₂ : v^l≤1 := by simpa using rpow_le_rpow hv.le hv1 hl.le
      have h₃ : u≤u^l := by simpa using rpow_le_rpow_of_exponent_ge hu.1 hu.2.le h1.le
      nlinarith [mul_le_mul_of_nonneg_right h₂ (show 0≤2*u by linarith [hu.1])]
    have hpow : u^(l-2)*u^l=(u^(l-1))^2 := by
      rw [←rpow_add hu.1,←rpow_natCast,←rpow_mul hu.1.le]
      congr 1
      push_cast; ring
    have hT : |jumpWeightSlope l u*shapeVelocity l u/(l*D^2)|≤(1-l)/l*(|log u|+2) := by
      rw [abs_div,abs_mul,abs_of_pos (mul_pos hl (sq_pos_of_pos hD))]
      apply (div_le_iff₀ (mul_pos hl (sq_pos_of_pos hD))).2
      calc
        _ ≤ ((1-l)*u^(l-2))*(u^l*(|log u|+2)) :=
          mul_le_mul hB hV (abs_nonneg _) (mul_nonneg (sub_nonneg.mpr h1.le) (rpow_nonneg hu.1.le _))
        _ = (1-l)*(u^(l-1))^2*(|log u|+2) := by rw [←hpow]; ring
        _ ≤ (1-l)*D^2*(|log u|+2) :=
          mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left
            (pow_le_pow_left₀ (rpow_nonneg hu.1.le _) hDu 2) (sub_nonneg.mpr h1.le)) (by positivity)
        _ = _ := by field_simp [hl.ne']
    unfold fixedEndpointShapeScore
    try simp only [Pi.neg_apply]
    rw [neg_div]
    change |-(1/l)-shapeLogWeight l u/D+jumpWeightSlope l u*shapeVelocity l u/(l*D^2)|≤C*(1+|log u|+|log v|)
    have hA := (abs_add_le (-1/l-shapeLogWeight l u/D)
      (jumpWeightSlope l u*shapeVelocity l u/(l*D^2))).trans
        (add_le_add_left (abs_sub _ _) _)
    rw [neg_div,abs_neg,abs_of_pos (one_div_pos.mpr hl)] at hA
    have hcoef : 0≤(1-l)/l := div_nonneg (sub_nonneg.mpr h1.le) hl.le
    have hcoef' : (1-l)/l≤1/l := div_le_div_of_nonneg_right (by linarith) hl.le
    have h' := mul_le_mul_of_nonneg_right hcoef' (show 0≤|log u|+2 by positivity)
    have h'' : 1/l+ (|log u|+|log v|)+1/l*(|log u|+2)≤C*(1+|log u|+|log v|) := by
      dsimp [C]
      have hpos := one_div_pos.mpr hl
      rw [show 3/l=3*(1/l) by ring]
      nlinarith [mul_nonneg (one_div_pos.mpr hl).le (abs_nonneg (log u)),
        mul_nonneg (one_div_pos.mpr hl).le (abs_nonneg (log v))]
    linarith only [hA,hL,hT,h',h'']
  intro u hu
  by_cases hh : u≤1/2
  · exact hbound u hu hh
  · have hv : 1-u∈Ioo (0:ℝ) 1 := ⟨sub_pos.mpr hu.2,by linarith [hu.1]⟩
    have h := hbound (1-u) hv (by linarith)
    rw [fixedEndpointShapeScore_reflect,show 1-(1-u)=u by ring] at h
    linarith

theorem fixedEndpointShapeScore_measurable (l : ℝ) : Measurable (fixedEndpointShapeScore l) := by
  unfold fixedEndpointShapeScore shapeLogWeight shapeVelocity jumpWeightSlope jumpWeightDenom
  fun_prop

theorem fixedEndpointShapeScore_sq_integrable {l : ℝ} (hl : 0<l) (h1 : l<1) :
    IntervalIntegrable (fun u ↦ (fixedEndpointShapeScore l u)^2) volume 0 1 := by
  obtain ⟨C,hC,hb⟩ := fixedEndpointShapeScore_bound hl h1
  have h := TukeyUniformShapeScore.log_square_integrable
  have h' : IntervalIntegrable (fun u : ℝ ↦ (log (1-u))^2) volume 0 1 := by
    simpa using h.symm.comp_sub_left 1
  have H := (((intervalIntegrable_const : IntervalIntegrable (fun _ : ℝ ↦ (1:ℝ)) volume 0 1).add h).add h').const_mul (3*C^2)
  rw [intervalIntegrable_iff_integrableOn_Ioc_of_le (by norm_num : (0:ℝ)≤1),
    integrableOn_Ioc_iff_integrableOn_Ioo] at H ⊢
  apply H.mono'
  · exact ((fixedEndpointShapeScore_measurable l).pow_const _).aestronglyMeasurable
  · filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
    rw [Real.norm_of_nonneg (sq_nonneg _)]
    have he := pow_le_pow_left₀ (abs_nonneg _) (hb u hu) 2
    rw [sq_abs,mul_pow] at he
    apply he.trans
    have he' : (1+|log u|+|log (1-u)|)^2≤3*(1+(log u)^2+(log (1-u))^2) := by
      nlinarith [sq_abs (log u),sq_abs (log (1-u)),sq_nonneg (|log u|-|log (1-u)|),
        sq_nonneg (|log u|-1),sq_nonneg (|log (1-u)|-1)]
    exact (mul_le_mul_of_nonneg_left he' (sq_nonneg C)).trans_eq (by ring)

theorem rpow_log_continuous_nonneg {l : ℝ} (hl : 0<l) :
    ContinuousOn (fun u : ℝ ↦ u^l*log u) (Ici (0:ℝ)) := by
  intro u hu
  rcases hu.eq_or_lt with he|he
  · subst u
    have h : Tendsto (fun u : ℝ ↦ u^l*log u) (𝓝[>] 0) (𝓝 0) := by
      simpa only [mul_comm] using tendsto_log_mul_rpow_nhdsGT_zero hl
    change Tendsto (fun u : ℝ ↦ u^l*log u) (𝓝[Ici 0] 0) (𝓝 ((0:ℝ)^l*log 0))
    rw [log_zero,mul_zero,show Ici (0:ℝ)=Ioi 0∪{0} by ext x; simp,
      nhdsWithin_union,tendsto_sup]
    refine ⟨h,?_⟩
    rw [nhdsWithin_singleton]
    simpa only [log_zero,mul_zero] using tendsto_pure_nhds (fun u : ℝ ↦ u^l*log u) 0
  · exact ((continuousAt_rpow_const u l (Or.inl he.ne')).mul (continuousAt_log he.ne')).continuousWithinAt

noncomputable def fixedEndpointFlux (l u : ℝ) : ℝ :=
  -shapeVelocity l u*UnivariateML.LocScaleTukeyLambda.weight l u/l

theorem fixedEndpointFlux_continuous {l : ℝ} (hl : 0<l) :
    ContinuousOn (fixedEndpointFlux l) (Icc 0 1) := by
  have hA := (rpow_log_continuous_nonneg hl).mono (Icc_subset_Ici_self : Icc (0:ℝ) 1⊆Ici 0)
  have hB := (rpow_log_continuous_nonneg hl).comp (continuous_const.sub continuous_id).continuousOn
    (show MapsTo (fun u : ℝ ↦ 1-u) (Icc 0 1) (Ici 0) from fun u hu ↦ sub_nonneg.mpr hu.2)
  unfold fixedEndpointFlux shapeVelocity
  exact ((hA.sub hB).neg.mul (UnivariateML.LocScaleTukeyLambda.weight_continuousOn l)).div_const _

theorem shapeVelocity_deriv {l u : ℝ} (hu : u∈Ioo (0:ℝ) 1) :
    HasDerivAt (shapeVelocity l) (jumpWeightDenom l u+l*shapeLogWeight l u) u := by
  have hA := (Real.hasDerivAt_rpow_const (x:=u) (p:=l) (Or.inl hu.1.ne')).mul
    (hasDerivAt_log hu.1.ne')
  have hB := ((Real.hasDerivAt_rpow_const (x:=1-u) (p:=l) (Or.inl (sub_pos.mpr hu.2).ne')).mul
    (hasDerivAt_log (sub_pos.mpr hu.2).ne')).comp u ((hasDerivAt_id u).const_sub 1)
  convert hA.sub hB using 1
  · funext x; rfl
  · unfold jumpWeightDenom shapeLogWeight
    have h1 : u^l*u⁻¹=u^(l-1) := by rw [←rpow_neg_one,←rpow_add hu.1]; congr 1 <;> ring
    have h2 : (1-u)^l*(1-u)⁻¹=(1-u)^(l-1) := by
      rw [←rpow_neg_one,←rpow_add (sub_pos.mpr hu.2)]; congr 1 <;> ring
    rw [h1,h2]
    ring

theorem fixedEndpointFlux_deriv {l u : ℝ} (hl : 0<l) (h1 : l<1) (hu : u∈Ioo 0 1) :
    HasDerivAt (fixedEndpointFlux l) (fixedEndpointShapeScore l u) u := by
  have hD := jumpWeightDenom_pos (l:=l) hu
  have H := ((shapeVelocity_deriv (l:=l) hu).neg.div
    (jumpWeightDenom_deriv (l:=l) hu) hD.ne').div_const l
  have H' : HasDerivAt (fun u ↦ -shapeVelocity l u/jumpWeightDenom l u/l)
      (fixedEndpointShapeScore l u) u := by
    convert H using 1
    unfold fixedEndpointShapeScore
    try simp only [Pi.neg_apply]
    field_simp [hl.ne',hD.ne']
    ring
  apply H'.congr_of_eventuallyEq
  filter_upwards [Ioo_mem_nhds hu.1 hu.2] with x hx
  unfold fixedEndpointFlux
  have hw : UnivariateML.LocScaleTukeyLambda.weight l x=(jumpWeightDenom l x)⁻¹ := by
    unfold UnivariateML.LocScaleTukeyLambda.weight jumpWeightDenom
    rw [if_pos h1]
    have ha := rpow_pos_of_pos hx.1 (1-l)
    have hb := rpow_pos_of_pos (sub_pos.mpr hx.2) (1-l)
    rw [show l-1= -(1-l) by ring,rpow_neg hx.1.le,rpow_neg (sub_pos.mpr hx.2).le]
    field_simp [ha.ne',hb.ne',(add_pos ha hb).ne']
    ring
  rw [hw]
  ring

theorem fixedEndpointShapeScore_integrable {l : ℝ} (hl : 0<l) (h1 : l<1) :
    IntervalIntegrable (fixedEndpointShapeScore l) volume 0 1 := by
  obtain ⟨C,hC,hb⟩ := fixedEndpointShapeScore_bound hl h1
  have h := intervalIntegral.intervalIntegrable_log' (a:=0) (b:=1)
  have h' : IntervalIntegrable (fun u : ℝ ↦ log (1-u)) volume 0 1 := by
    simpa using (intervalIntegral.intervalIntegrable_log' (a:=1) (b:=0)).comp_sub_left 1
  have H := (((intervalIntegrable_const : IntervalIntegrable (fun _ : ℝ ↦ (1:ℝ)) volume 0 1).add h.abs).add h'.abs).const_mul C
  rw [intervalIntegrable_iff_integrableOn_Ioc_of_le (by norm_num : (0:ℝ)≤1),
    integrableOn_Ioc_iff_integrableOn_Ioo] at H ⊢
  apply H.mono'
  · exact (fixedEndpointShapeScore_measurable l).aestronglyMeasurable
  · filter_upwards [ae_restrict_mem measurableSet_Ioo] with u hu
    rw [Real.norm_eq_abs]
    exact hb u hu

theorem fixedEndpointShapeScore_center {l : ℝ} (hl : 0<l) (h1 : l<1) :
    (∫ u in (0:ℝ)..1,fixedEndpointShapeScore l u)=0 := by
  have h := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_le (by norm_num : (0:ℝ)≤1)
    (fixedEndpointFlux_continuous hl) (fun u hu ↦ fixedEndpointFlux_deriv hl h1 hu)
    (fixedEndpointShapeScore_integrable hl h1)
  rw [h]
  simp [fixedEndpointFlux,shapeVelocity,log_zero,log_one]

noncomputable def subuniformQuantileLevel (l : ℝ) (hl : 0<l) (x : ℝ) :=
  clampedCDF hl ((x-1)/l)

theorem subuniformQuantileLevel_measurable {l : ℝ} (hl : 0<l) :
    Measurable (subuniformQuantileLevel l hl) :=
  ((clampedCDF_continuous hl).comp (by fun_prop)).measurable

open Threshold in
theorem subuniformQuantileLevel_law {l : ℝ} (hl : 0<l) (h1 : l<1) :
    (law (subuniformParam l)).map (subuniformQuantileLevel l hl)=uniformLaw 0 1 := by
  let ν := law (subuniformParam l)
  let q := subuniformQuantileLevel l hl
  let := boundedCap_probability h1 (subuniformParam_cap hl h1)
  let := uniformLaw_probability (by norm_num : (0:ℝ)<1)
  have hq := subuniformQuantileLevel_measurable hl
  let : IsProbabilityMeasure (ν.map q) :=
    (Measure.isProbabilityMeasure_map_iff hq.aemeasurable).mpr inferInstance
  have hs : ∀ᵐ x ∂ν, q x∈Ioo (0:ℝ) 1 := (subuniform_support hl h1).mono fun x hx ↦
    (subuniform_quantile_inverse hl hx).1
  apply Measure.ext_of_Iic
  intro u
  rw [Measure.map_apply hq measurableSet_Iic]
  by_cases hu0 : u≤0
  · have hzero : ν (q ⁻¹' Iic u)=0 := by
      apply measure_mono_null_ae (t:=∅)
      · filter_upwards [hs] with x hx
        intro h
        exact False.elim (hx.1.not_ge (h.trans hu0))
      · simp
    rw [hzero,uniformLaw,smul_apply,Measure.restrict_apply measurableSet_Iic]
    have hset : Iic u∩Ioo (0:ℝ) 1=∅ := by
      ext x
      simp only [mem_inter_iff,mem_Iic,mem_Ioo,mem_empty_iff_false,iff_false]
      rintro ⟨hx,hx',_⟩
      linarith
    rw [hset,measure_empty,smul_zero]
  · by_cases hu1 : 1≤u
    · have hfull : ν (q ⁻¹' Iic u)=ν univ := by
        apply measure_congr
        filter_upwards [hs] with x hx
        simp only [mem_preimage,mem_Iic,mem_univ,iff_true]
        exact hx.2.le.trans hu1
      rw [hfull,measure_univ,uniformLaw,smul_apply,Measure.restrict_apply measurableSet_Iic]
      have hset : Iic u∩Ioo (0:ℝ) 1=Ioo 0 1 := inter_eq_right.mpr fun x hx ↦ hx.2.le.trans hu1
      rw [hset,Real.volume_Ioo]
      norm_num
    · have hu : u∈Ioo (0:ℝ) 1 := ⟨lt_of_not_ge hu0,lt_of_not_ge hu1⟩
      have he : ν (q ⁻¹' Iic u)=ν (Iic (physical (subuniformParam l) u)) := by
        apply measure_congr
        filter_upwards [subuniform_support hl h1] with x hx
        obtain ⟨hU,hX⟩ := subuniform_quantile_inverse hl hx
        change q x∈Ioo 0 1 at hU
        change physical (subuniformParam l) (q x)=x at hX
        change q x≤u ↔ x≤physical (subuniformParam l) u
        conv_rhs => rw [←hX]
        have hm : StrictMonoOn (physical (subuniformParam l)) (Ioo 0 1) := by
          intro a ha b hb hab
          exact physical_strictMono hl ha hb hab
        exact (hm.le_iff_le hU hu).symm
      rw [he]
      have hden := boundedCap_density_integrable h1 (subuniformParam_cap hl h1)
      have hi : (∫ x in Iic (physical (subuniformParam l) u),density x (subuniformParam l))=u := by
        rw [integral_Iic_eq_integral_Iio]
        exact boundedCap_quantile_integral h1 (subuniformParam_cap hl h1) hu
      change (volume.withDensity (fun x ↦ ENNReal.ofReal (density x (subuniformParam l)))) (Iic _)=_
      rw [withDensity_apply _ measurableSet_Iic,←ofReal_integral_eq_lintegral_ofReal hden.1.integrableOn
        (ae_of_all _ fun x ↦ density_nonneg_wide (subuniformParam_cap hl h1).1 x),hi,
        uniformLaw,smul_apply,Measure.restrict_apply measurableSet_Iic]
      have hset : Iic u∩Ioo (0:ℝ) 1=Ioc 0 u := by
        ext x
        simp only [mem_inter_iff,mem_Iic,mem_Ioo,mem_Ioc]
        constructor
        · rintro ⟨h,h',_⟩; exact ⟨h',h⟩
        · rintro ⟨h,h'⟩; exact ⟨h',h,h'.trans_lt hu.2⟩
      rw [hset,Real.volume_Ioc]
      norm_num

noncomputable def physicalFixedEndpointShapeScore (l : ℝ) (hl : 0<l) (x : ℝ) :=
  fixedEndpointShapeScore l (subuniformQuantileLevel l hl x)

theorem physicalFixedEndpointShapeScore_measurable {l : ℝ} (hl : 0<l) :
    Measurable (physicalFixedEndpointShapeScore l hl) :=
  (fixedEndpointShapeScore_measurable l).comp (subuniformQuantileLevel_measurable hl)

theorem physicalFixedEndpointShapeScore_moments {l : ℝ} (hl : 0<l) (h1 : l<1) :
    MemLp (physicalFixedEndpointShapeScore l hl) 2 (law (subuniformParam l)) ∧
      (∫ x,physicalFixedEndpointShapeScore l hl x ∂law (subuniformParam l))=0 := by
  let U := Threshold.uniformLaw 0 1
  have hU : U=volume.restrict (Ioo (0:ℝ) 1) := by simp [U,Threshold.uniformLaw]
  have hs : HasLaw (subuniformQuantileLevel l hl) U (law (subuniformParam l)) :=
    ⟨(subuniformQuantileLevel_measurable hl).aemeasurable,subuniformQuantileLevel_law hl h1⟩
  have h2 : MemLp (fixedEndpointShapeScore l) 2 U := by
    apply (memLp_two_iff_integrable_sq (fixedEndpointShapeScore_measurable l).aestronglyMeasurable).2
    rw [hU,←IntegrableOn,←integrableOn_Ioc_iff_integrableOn_Ioo,
      ←intervalIntegrable_iff_integrableOn_Ioc_of_le (by norm_num : (0:ℝ)≤1)]
    exact fixedEndpointShapeScore_sq_integrable hl h1
  refine ⟨hs.memLp_comp h2,?_⟩
  unfold physicalFixedEndpointShapeScore
  rw [show (fun x ↦ fixedEndpointShapeScore l (subuniformQuantileLevel l hl x))=
    fixedEndpointShapeScore l ∘ subuniformQuantileLevel l hl from rfl]
  rw [hs.integral_comp h2.aestronglyMeasurable,hU,←integral_Ioc_eq_integral_Ioo,
    ←intervalIntegral.integral_of_le (by norm_num : (0:ℝ)≤1)]
  exact fixedEndpointShapeScore_center hl h1

theorem fixedEndpointShapeScore_midpoint {l : ℝ} (hl : 0<l) (h1 : l<1) :
    fixedEndpointShapeScore l (1/2)<0 := by
  unfold fixedEndpointShapeScore shapeLogWeight shapeVelocity jumpWeightSlope jumpWeightDenom
  rw [show 1-(1/2:ℝ)=1/2 by norm_num,sub_self,mul_zero,zero_mul,zero_div,add_zero,←add_mul]
  have hD : 0<(1/2:ℝ)^(l-1)+(1/2:ℝ)^(l-1) := by positivity
  rw [mul_div_cancel_left₀ _ hD.ne']
  have h := log_lt_sub_one_of_pos (by norm_num : (0:ℝ)<2) (by norm_num : (2:ℝ)≠1)
  have h' : log (1/2:ℝ)= -log 2 := by rw [log_div (by norm_num) (by norm_num),log_one,zero_sub]
  rw [h']
  have h'' := (one_lt_div hl).mpr h1
  rw [neg_div]
  linarith

theorem physicalFixedEndpointShapeScore_variance_pos {l : ℝ} (hl : 0<l) (h1 : l<1) :
    0<Var[physicalFixedEndpointShapeScore l hl;law (subuniformParam l)] := by
  let ν := law (subuniformParam l)
  let := boundedCap_probability h1 (subuniformParam_cap hl h1)
  let f := physicalFixedEndpointShapeScore l hl
  obtain ⟨h2,hm⟩ := physicalFixedEndpointShapeScore_moments hl h1
  refine lt_of_le_of_ne (variance_nonneg _ _) ?_
  intro hzero
  have he := ae_eq_integral_of_variance_eq_zero h2 hzero.symm
  rw [hm] at he
  have hq : HasLaw (subuniformQuantileLevel l hl) (Threshold.uniformLaw 0 1) ν :=
    ⟨(subuniformQuantileLevel_measurable hl).aemeasurable,subuniformQuantileLevel_law hl h1⟩
  have hAE : ∀ᵐ u ∂Threshold.uniformLaw 0 1,fixedEndpointShapeScore l u=0 := by
    apply (hq.ae_iff (p:=fun u ↦ fixedEndpointShapeScore l u=0) (measurableSet_eq_fun (fixedEndpointShapeScore_measurable l) measurable_const).mem).mp
    exact he
  have hC : ContinuousAt (fixedEndpointShapeScore l) (1/2) := by
    let u : ℝ := 1/2
    have hu : u∈Ioo 0 1 := by norm_num [u]
    have hv := sub_pos.mpr hu.2
    have HA (a : ℝ) : ContinuousAt (fun x : ℝ ↦ x^a) u := continuousAt_rpow_const _ _ (Or.inl hu.1.ne')
    have HB (a : ℝ) : ContinuousAt (fun x : ℝ ↦ (1-x)^a) u :=
      (continuousAt_rpow_const _ _ (Or.inl hv.ne')).comp (continuous_const.sub continuous_id).continuousAt
    have HLog : ContinuousAt (fun x : ℝ ↦ log (1-x)) u :=
      (continuousAt_log hv.ne').comp (continuous_const.sub continuous_id).continuousAt
    have hD : ContinuousAt (jumpWeightDenom l) u := (jumpWeightDenom_deriv hu).continuousAt
    have hB : ContinuousAt (jumpWeightSlope l) u := (jumpWeightSlope_deriv hu).continuousAt
    have hV : ContinuousAt (shapeVelocity l) u := (shapeVelocity_deriv hu).continuousAt
    have hW : ContinuousAt (shapeLogWeight l) u :=
      ((HA _).mul (continuousAt_log hu.1.ne')).add ((HB _).mul HLog)
    have hp := jumpWeightDenom_pos (l:=l) hu
    unfold fixedEndpointShapeScore
    exact (continuousAt_const.sub (hW.div hD hp.ne')).add
      ((hB.mul hV).div ((hD.pow 2).const_mul l) (mul_ne_zero hl.ne' (pow_ne_zero 2 hp.ne')))
  have hn := hC.eventually_ne (fixedEndpointShapeScore_midpoint hl h1).ne
  have hI : Ioo (0:ℝ) 1∈𝓝 (1/2:ℝ) := Ioo_mem_nhds (by norm_num) (by norm_num)
  obtain ⟨δ,hδ,hsub⟩ := Metric.mem_nhds_iff.mp (inter_mem hn hI)
  have hnull : Threshold.uniformLaw 0 1 (Metric.ball (1/2:ℝ) δ)=0 := by
    apply measure_mono_null (t:={u | fixedEndpointShapeScore l u≠0})
    · intro u hu
      exact (hsub hu).1
    · exact ae_iff.mp hAE
  have hp : 0<Threshold.uniformLaw 0 1 (Metric.ball (1/2:ℝ) δ) := by
    have hB : Metric.ball (1/2:ℝ) δ⊆Ioo 0 1 := fun x hx ↦ (hsub hx).2
    rw [Threshold.uniformLaw,smul_apply,Measure.restrict_apply Metric.isOpen_ball.measurableSet,
      inter_eq_left.mpr hB]
    norm_num
    exact hδ
  exact hp.ne' hnull

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem physicalFixedEndpointShapeScore_clt {l : ℝ} (hl : 0<l) (h1 : l<1)
    (s : IIDSample P (law (subuniformParam l))) :
    let g := physicalFixedEndpointShapeScore l hl
    TendstoInDistribution (normalizedScore s g) atTop id (fun _ ↦ P)
      (gaussianReal 0 Var[g;law (subuniformParam l)].toNNReal) := by
  let g := physicalFixedEndpointShapeScore l hl
  let := boundedCap_probability h1 (subuniformParam_cap hl h1)
  have hg := physicalFixedEndpointShapeScore_measurable hl
  obtain ⟨h2,hm⟩ := physicalFixedEndpointShapeScore_moments hl h1
  let X : ℕ→Ω→ℝ := fun i ω ↦ g (s.obs i ω)
  have hmean : (∫ ω,X 0 ω ∂P)=0 := ((s.law 0).integral_comp h2.aestronglyMeasurable).trans hm
  have hv : Var[X 0;P]=Var[g;law (subuniformParam l)] := by
    change Var[g ∘ s.obs 0;P]=_
    rw [←variance_map hg.aemeasurable (s.law 0).aemeasurable,(s.law 0).map_eq]
  have hG : HasLaw (id : ℝ→ℝ) (gaussianReal 0 Var[X 0;P].toNNReal)
      (gaussianReal 0 Var[g;law (subuniformParam l)].toNNReal) := ⟨measurable_id.aemeasurable,by simp [hv]⟩
  have hc := tendstoInDistribution_inv_sqrt_mul_sum_sub hG ((s.law 0).memLp_comp h2)
    (s.independent.comp (fun _ ↦ g) (fun _ ↦ hg)) (fun i ↦ (s.identDistrib i 0).comp hg)
  change TendstoInDistribution (fun (n : ℕ) ω ↦ (Real.sqrt n)⁻¹*(∑ k∈Finset.range n,X k ω-
    (n:ℝ)*(∫ ω,X 0 ω ∂P))) atTop id (fun _ ↦ P) _ at hc
  rw [hmean] at hc
  refine hc.congr (fun n ↦ ae_of_all P fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp [normalizedScore,X,g,smul_eq_mul]

end Asymptotics.TukeyLambdaRegular
end
