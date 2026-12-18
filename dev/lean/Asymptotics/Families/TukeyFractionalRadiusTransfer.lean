module
public import Asymptotics.Families.TukeyFractionalRadius
public import Asymptotics.Families.TukeyFractionalShift
import all Asymptotics.Families.TukeyFractionalRadius
import all Asymptotics.Families.TukeyFractionalResidual
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyHeldScaleSelection
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.TukeyLambdaRegular
open Endpoint

noncomputable def radiusResidual (l : ℝ) (hl : 0<l) (d : ℝ) :=
  -1/l+(1-d)*(subuniformPhysicalScore l hl d-(1/l-1)/d)

theorem radiusResidual_eq {l : ℝ} (hl : 0<l) (h1 : l<1) {d : ℝ} (hd : d∈Ioo (0:ℝ) 2) :
    radiusResidual l hl d= -1/l+(1-d)*fractionalLeftResidual l d := by
  unfold radiusResidual fractionalLeftResidual
  rw [subuniformPhysicalScore_eq hl h1 hd]

theorem radiusResidual_measurable {l : ℝ} (hl : 0<l) : Measurable (radiusResidual l hl) := by
  have hc := (clampedCDF_continuous hl).measurable
  unfold radiusResidual subuniformPhysicalScore subuniformObsScore
  fun_prop

noncomputable def radiusResidualD (l : ℝ) (hl : 0<l) (d : ℝ) :=
  -fractionalLeftResidual l d+(1-d)*fractionalLeftResidualD l hl d

theorem radiusResidual_deriv {l : ℝ} (hl : 0<l) (h1 : l<1) {d : ℝ} (hd : d∈Ioo (0:ℝ) 2) :
    HasDerivAt (radiusResidual l hl) (radiusResidualD l hl d) d := by
  have h := ((hasDerivAt_id d).const_sub 1).mul (fractionalLeftResidual_deriv hl h1 hd)
  have hh := h.const_add (-1/l)
  have hD : HasDerivAt (fun d ↦ -1/l+(1-d)*fractionalLeftResidual l d)
      (radiusResidualD l hl d) d := by
    convert hh using 1
    · funext x; rfl
    · unfold radiusResidualD
      simp only [id_eq]
      ring
  apply hD.congr_of_eventuallyEq
  filter_upwards [Ioo_mem_nhds hd.1 hd.2] with x hx
  exact radiusResidual_eq hl h1 hx

theorem radiusResidualD_continuous {l : ℝ} (hl : 0<l) (h1 : l<1) :
    ContinuousOn (radiusResidualD l hl) (Ioo 0 2) := by
  have hR : ContinuousOn (fractionalLeftResidual l) (Ioo 0 2) :=
    continuousOn_of_forall_continuousAt fun x hx ↦ (fractionalLeftResidual_deriv hl h1 hx).continuousAt
  have hq : Continuous (fun d : ℝ ↦ clampedCDF hl ((d-1)/l)) :=
    (clampedCDF_continuous hl).comp (by fun_prop)
  have hu (d : ℝ) (hd : d∈Ioo (0:ℝ) 2) := (subuniform_quantile_inverse hl hd).1
  have hA : ContinuousOn (fun d : ℝ ↦ clampedCDF hl ((d-1)/l)^(l-1)) (Ioo 0 2) :=
    hq.continuousOn.rpow_const (fun d hd ↦ Or.inl (hu d hd).1.ne')
  have hC (a : ℝ) : ContinuousOn (fun d : ℝ ↦ clampedCDF hl ((d-1)/l)^a) (Ioo 0 2) :=
    hq.continuousOn.rpow_const (fun d hd ↦ Or.inl (hu d hd).1.ne')
  have hB (a : ℝ) : ContinuousOn (fun d : ℝ ↦ (1-clampedCDF hl ((d-1)/l))^a) (Ioo 0 2) :=
    (continuous_const.sub hq).continuousOn.rpow_const (fun d hd ↦ Or.inl (sub_pos.mpr (hu d hd).2).ne')
  have hD : ContinuousOn (fun d : ℝ ↦ jumpWeightDenom l (clampedCDF hl ((d-1)/l))) (Ioo 0 2) :=
    hA.add (hB _)
  have hs : ContinuousOn (fun d : ℝ ↦ jumpWeightSlope l (clampedCDF hl ((d-1)/l))) (Ioo 0 2) :=
    ((hC _).sub (hB _)).const_mul _
  have hE := ((hC (l-3)).add (hB (l-3))).const_mul ((l-1)*(l-2))
  have hN := (hE.neg.mul hD).add ((hs.pow 2).const_mul 2)
  have hS : ContinuousOn (fun d : ℝ ↦ subuniformScoreD l (clampedCDF hl ((d-1)/l))) (Ioo 0 2) := by
    exact hN.div ((hD.pow 4).const_mul (l^2)) (fun d hd ↦
      mul_ne_zero (pow_ne_zero 2 hl.ne') (pow_ne_zero 4 (jumpWeightDenom_pos (hu d hd)).ne'))
  have hRD : ContinuousOn (fractionalLeftResidualD l hl) (Ioo 0 2) := by
    unfold fractionalLeftResidualD
    exact hS.add (continuousOn_const.div (continuousOn_id.pow 2) (fun d hd ↦ pow_ne_zero _ hd.1.ne'))
  unfold radiusResidualD
  exact hR.neg.add ((continuousOn_const.sub continuousOn_id).mul hRD)

theorem radiusResidual_bounds {l : ℝ} (hl : 1/2<l) (h1 : l<1) :
    ∃ C≥0,∀ d∈Ioc (0:ℝ) 1,
      |radiusResidual l (by linarith) d|≤C*d^(1/l-2) ∧
      |radiusResidualD l (by linarith) d|≤C*d^(1/l-3) := by
  let hL : 0<l := by linarith
  have hα : 1<1/l := (one_lt_div hL).2 h1
  have hα2 : 1/l<2 := (div_lt_iff₀ hL).2 (by linarith)
  obtain ⟨C,hC,δ,hδ,h⟩ := fractionalLeftResidual_bound_near hL h1
  obtain ⟨D,hD,η,hη,h'⟩ := fractionalLeftResidualD_bound_near hL h1
  let e := min (1/2) (min δ η)
  have he : 0<e := lt_min (by norm_num) (lt_min hδ hη)
  have he' : e≤1/2 := min_le_left _ _
  have hsub : Icc e 1⊆Ioo (0:ℝ) 2 := fun d hd ↦ ⟨he.trans_le hd.1,hd.2.trans_lt (by norm_num)⟩
  obtain ⟨M,hM⟩ := isCompact_Icc.exists_bound_of_continuousOn
    ((continuousOn_of_forall_continuousAt fun d hd ↦ (radiusResidual_deriv hL h1 hd).continuousAt).mono hsub)
  obtain ⟨N,hN⟩ := isCompact_Icc.exists_bound_of_continuousOn ((radiusResidualD_continuous hL h1).mono hsub)
  let K := C+D+1/l+max 0 M+max 0 N
  have hK : 0≤K := by dsimp [K]; positivity
  refine ⟨K,hK,?_⟩
  intro d hd
  have hx : d∈Ioo (0:ℝ) 2 := ⟨hd.1,hd.2.trans_lt (by norm_num)⟩
  have hpow1 : 1≤d^(1/l-2) := by
    simpa using rpow_le_rpow_of_nonpos hd.1 hd.2 (show 1/l-2≤0 by linarith)
  have hpow2 : 1≤d^(1/l-3) := by
    simpa using rpow_le_rpow_of_nonpos hd.1 hd.2 (show 1/l-3≤0 by linarith)
  have hpow12 : d^(1/l-2)≤d^(1/l-3) := rpow_le_rpow_of_exponent_ge hd.1 hd.2 (by linarith)
  have hKC : C+1/l≤K := by dsimp [K]; linarith [le_max_left 0 M,le_max_left 0 N]
  have hKD : C+D≤K := by dsimp [K]; linarith [le_max_left 0 M,le_max_left 0 N,one_div_pos.mpr hL]
  by_cases hde : d<e
  · have hR := h d ⟨hd.1,hde.trans_le ((min_le_right _ _).trans (min_le_left _ _))⟩
    have hRD := h' d ⟨hd.1,hde.trans_le ((min_le_right _ _).trans (min_le_right _ _))⟩
    have hx1 : 0≤1-d := sub_nonneg.mpr hd.2
    have hx2 : 1-d≤1 := by linarith [hd.1]
    constructor
    · rw [radiusResidual_eq hL h1 hx]
      apply (abs_add_le _ _).trans
      rw [abs_mul,abs_of_nonneg hx1,neg_div,abs_neg,abs_of_pos (one_div_pos.mpr hL)]
      have ha := mul_le_mul_of_nonneg_right hx2 (abs_nonneg (fractionalLeftResidual l d))
      have hb := mul_le_mul_of_nonneg_left hpow1 (one_div_pos.mpr hL).le
      have hc := mul_le_mul_of_nonneg_right hKC (rpow_nonneg hd.1.le (1/l-2))
      nlinarith only [ha,hb,hc,hR]
    · unfold radiusResidualD
      apply (abs_add_le _ _).trans
      rw [abs_neg,abs_mul,abs_of_nonneg hx1]
      have ha := mul_le_mul_of_nonneg_right hx2 (abs_nonneg (fractionalLeftResidualD l hL d))
      have hb := mul_le_mul_of_nonneg_left hpow12 hC.le
      have hc := mul_le_mul_of_nonneg_right hKD (rpow_nonneg hd.1.le (1/l-3))
      nlinarith only [ha,hb,hc,hR,hRD]
  · have hmem : d∈Icc e 1 := ⟨le_of_not_gt hde,hd.2⟩
    have hKM : M≤K := by dsimp [K]; linarith [le_max_right 0 M,le_max_left 0 N,one_div_pos.mpr hL]
    have hKN : N≤K := by dsimp [K]; linarith [le_max_left 0 M,le_max_right 0 N,one_div_pos.mpr hL]
    exact ⟨(by simpa only [Real.norm_eq_abs] using (hM d hmem).trans (hKM.trans (le_mul_of_one_le_right hK hpow1))),
      (by simpa only [Real.norm_eq_abs] using (hN d hmem).trans (hKN.trans (le_mul_of_one_le_right hK hpow2)))⟩

noncomputable def fractionalFoldLaw (l : ℝ) := (law (subuniformParam l)).map nearestEdge

theorem fractionalFold_probability {l : ℝ} (hl : 0<l) (h1 : l<1) :
    IsProbabilityMeasure (fractionalFoldLaw l) := by
  let := boundedCap_probability h1 (subuniformParam_cap hl h1)
  unfold fractionalFoldLaw
  exact (Measure.isProbabilityMeasure_map_iff nearestEdge_measurable.aemeasurable).mpr inferInstance

theorem fractionalFold_support {l : ℝ} (hl : 0<l) (h1 : l<1) :
    ∀ᵐ d ∂fractionalFoldLaw l,d∈Ioc (0:ℝ) 1 := by
  unfold fractionalFoldLaw
  rw [ae_map_iff (p:=fun d : ℝ ↦ d∈Ioc (0:ℝ) 1) nearestEdge_measurable.aemeasurable measurableSet_Ioc]
  filter_upwards [subuniform_support hl h1] with x hx
  exact ⟨lt_min hx.1 (sub_pos.mpr hx.2),(nearestEdge_bounds hx).2⟩

theorem radiusResidual_integrable {l : ℝ} (hl : 1/2<l) (h1 : l<1) :
    Integrable (radiusResidual l (by linarith)) (fractionalFoldLaw l) := by
  let hL : 0<l := by linarith
  let ν := fractionalFoldLaw l
  let : IsProbabilityMeasure ((law (subuniformParam l)).map nearestEdge) := fractionalFold_probability hL h1
  let : IsProbabilityMeasure ν := fractionalFold_probability hL h1
  obtain ⟨he,hd⟩ := foldedEdge_law hL h1
  have hi : Integrable (fun d : ℝ ↦ d⁻¹) ν := by
    change Integrable (fun d : ℝ ↦ d⁻¹) ((law (subuniformParam l)).map nearestEdge)
    simpa only [pow_one] using Edge.inverse_moment_integrable he hd 1 (by simpa using (one_lt_div hL).mpr h1)
  obtain ⟨C,hC,hb⟩ := radiusResidual_bounds hl h1
  apply (hi.const_mul C).mono (radiusResidual_measurable hL).aestronglyMeasurable
  filter_upwards [fractionalFold_support hL h1] with d h
  rw [Real.norm_eq_abs,Real.norm_of_nonneg (mul_nonneg hC (inv_nonneg.mpr h.1.le))]
  apply (hb d h).1.trans
  apply mul_le_mul_of_nonneg_left _ hC
  rw [←rpow_neg_one]
  exact rpow_le_rpow_of_exponent_ge h.1 h.2 (by linarith [(one_lt_div hL).mpr h1])

theorem radiusResidual_center {l : ℝ} (hl : 1/2<l) (h1 : l<1) :
    (∫ d,radiusResidual l (by linarith) d ∂fractionalFoldLaw l)=
      -(1/l-1)*(∫ d,d⁻¹ ∂fractionalFoldLaw l) := by
  let hL : 0<l := by linarith
  let ν := fractionalFoldLaw l
  let : IsProbabilityMeasure ((law (subuniformParam l)).map nearestEdge) := fractionalFold_probability hL h1
  let : IsProbabilityMeasure ν := fractionalFold_probability hL h1
  let a := 1/l-1
  let f (d : ℝ) := density d (subuniformParam l)
  let g (d : ℝ) := a/d+radiusResidual l hL d
  let F (d : ℝ) := (1-d)*f d
  let D (d : ℝ) := f d*g d
  have hf : Continuous f := boundedCap_fixed_density_continuous h1 (subuniformParam_cap hL h1)
  have hfm := hf.measurable
  have hD : ∀ d∈Ioo (0:ℝ) 1,HasDerivAt F (D d) d := by
    intro d hd
    have hx : d∈Ioo (0:ℝ) 2 := ⟨hd.1,hd.2.trans (by norm_num)⟩
    obtain ⟨hu,he⟩ := subuniform_quantile_inverse hL hx
    have hlog := subuniformObsScore_deriv hL h1 hu
    rw [he] at hlog
    have hp (y : ℝ) (hy : y∈Ioo (0:ℝ) 2) : 0<f y := by
      obtain ⟨v,hv,hv'⟩ := (show y∈physical (subuniformParam l) '' Ioo 0 1 by rwa [subuniformParam_image hL])
      rw [←hv']
      exact density_graph_pos (show subuniformParam l∈fitDomain from ⟨hL,⟨show -1≤l by linarith,h1.le⟩⟩) hv
    have hdens := hlog.exp.congr_of_eventuallyEq (show f=ᶠ[𝓝 d] (fun x ↦ exp (log (density x (subuniformParam l)))) by
      filter_upwards [Ioo_mem_nhds hx.1 hx.2] with y hy
      exact (exp_log (hp y hy)).symm)
    have hdens' : HasDerivAt f (f d*subuniformPhysicalScore l hL d) d := by
      simpa only [f,exp_log (hp d hx),subuniformPhysicalScore] using hdens
    have h := ((hasDerivAt_id d).const_sub 1).mul hdens'
    convert h using 1
    · funext x; rfl
    · unfold D g radiusResidual a
      simp only [id_eq]
      field_simp [hL.ne',hd.1.ne']
      ring
  have hfc : Continuous F := (continuous_const.sub continuous_id).mul hf
  obtain ⟨he,hd⟩ := foldedEdge_law hL h1
  have hinv : Integrable (fun d : ℝ ↦ d⁻¹) ν := by
    change Integrable (fun d : ℝ ↦ d⁻¹) ((law (subuniformParam l)).map nearestEdge)
    simpa only [pow_one] using Edge.inverse_moment_integrable he hd 1 (by simpa using (one_lt_div hL).mpr h1)
  have hg : Integrable g ν := by
    have h := (hinv.const_mul a).add (radiusResidual_integrable hl h1)
    apply h.congr
    exact ae_of_all _ fun d ↦ by change a*d⁻¹+radiusResidual l hL d=a/d+radiusResidual l hL d; rw [div_eq_mul_inv]
  have hGm : Measurable g := by unfold g; have := radiusResidual_measurable hL; fun_prop
  have hν : ν=volume.withDensity (fun d ↦ ENNReal.ofReal (foldedEdgeDensity l d)) := foldedEdge_law_density hL h1
  have hDm : Measurable (foldedEdgeDensity l) := hd.measurable
  have heq : (fun d ↦ (ENNReal.ofReal (foldedEdgeDensity l d)).toReal • g d)=
      (Ioo (0:ℝ) 1).indicator (fun d ↦ 2*D d) := by
    funext d
    rw [ENNReal.toReal_ofReal (hd.nonnegative d),smul_eq_mul]
    by_cases hx : d∈Ioo (0:ℝ) 1
    · rw [indicator_of_mem hx,foldedEdgeDensity,indicator_of_mem hx.2]
      unfold D f
      ring
    · rw [indicator_of_notMem hx]
      have hzero : foldedEdgeDensity l d=0 := by
        by_cases h : d<1
        · rw [foldedEdgeDensity,indicator_of_mem h]
          have hh : d∉Ioo (0:ℝ) 2 := fun hy ↦ hx ⟨hy.1,h⟩
          rw [boundedCap_density_off_image h1 (subuniformParam_cap hL h1) (by rwa [subuniformParam_image hL])]
          ring
        · rw [foldedEdgeDensity,indicator_of_notMem h]
      rw [hzero,zero_mul]
  have hI : IntegrableOn D (Ioo (0:ℝ) 1) := by
    rw [hν,integrable_withDensity_iff_integrable_smul' hDm.ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),heq,
      integrable_indicator_iff measurableSet_Ioo] at hg
    have h := hg.const_mul (1/2:ℝ)
    apply h.congr
    exact ae_of_all _ fun x ↦ by ring
  have hFTC := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_le (by norm_num : (0:ℝ)≤1)
    hfc.continuousOn hD (by
      rw [intervalIntegrable_iff_integrableOn_Ioc_of_le (by norm_num : (0:ℝ)≤1),integrableOn_Ioc_iff_integrableOn_Ioo]
      exact hI)
  have hf0 : f 0=0 := boundedCap_density_off_image h1 (subuniformParam_cap hL h1) (by rw [subuniformParam_image hL]; simp)
  have hF : F 1-F 0=0 := by simp [F,hf0]
  rw [hF] at hFTC
  have hG : (∫ d,g d ∂ν)=0 := by
    rw [hν,integral_withDensity_eq_integral_toReal_smul hDm.ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top),
      heq,integral_indicator measurableSet_Ioo,←integral_Ioc_eq_integral_Ioo,←intervalIntegral.integral_of_le (by norm_num : (0:ℝ)≤1),
      intervalIntegral.integral_const_mul,hFTC,mul_zero]
  unfold g at hG
  simp only [div_eq_mul_inv] at hG
  rw [integral_add (hinv.const_mul a) (radiusResidual_integrable hl h1),integral_const_mul] at hG
  linarith

theorem fractionalRadius_score_decomp {l r x : ℝ} (hl : 0<l) (hr : 0<r) (hx : |x-1|<r) :
    fractionalRadiusScore l hl r x =
      (1/l-1)*r/(nearestEdge x+r-1)+radiusResidual l hl ((nearestEdge x+r-1)/r) := by
  have he : nearestEdge x=1-|x-1| := by
    unfold nearestEdge
    by_cases h : x≤1
    · rw [min_eq_left (by linarith),abs_of_nonpos (by linarith)]
      ring
    · rw [min_eq_right (by linarith),abs_of_nonneg (by linarith)]
      ring
  have hgap : 0<nearestEdge x+r-1 := by rw [he]; linarith
  have hE : 1-|x-1|/r=(nearestEdge x+r-1)/r := by rw [he]; field_simp [hr.ne']; ring
  unfold fractionalRadiusScore radiusResidual
  rw [hE]
  have hC : 1-(nearestEdge x+r-1)/r=|x-1|/r := by rw [he]; field_simp [hr.ne']; ring
  rw [hC]
  field_simp [hl.ne',hr.ne',hgap.ne']
  rw [he]
  ring

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

noncomputable def fractionalRadiusEdgeSample {l : ℝ} (s : IIDSample P (law (subuniformParam l))) :
    IIDSample P (fractionalFoldLaw l) := Threshold.mapSample s nearestEdge nearestEdge_measurable

noncomputable def fractionalRadiusRate (l : ℝ) := Edge.scale 2 (1/l)

noncomputable def fractionalRadiusLocalScore {l : ℝ} (hl : 0<l)
    (s : IIDSample P (law (subuniformParam l))) (n : ℕ) (v : ℝ) (ω : Ω) :=
  let r := fractionalRadiusRate l n
  let R := 1+v/r
  (∑ i∈Finset.range n,fractionalRadiusScore l hl R (s.obs i ω))/(R*r)

/-- The actual likelihood score differs from the canonical folded
singular score by a negligible amount on the exact feasible event. -/
theorem fractionalRadius_score_error {l : ℝ} (hl : 1/2<l) (h1 : l<1)
    (s : IIDSample P (law (subuniformParam l))) (v ε : ℝ) (hε : 0<ε) :
    Tendsto (fun n ↦ P.real {ω | Edge.feasible (fractionalRadiusRate l n) n
      (fun i ↦ nearestEdge (s.obs i ω)) v ∧
      ε≤|fractionalRadiusLocalScore (by linarith) s n v ω-
        Edge.score (fractionalFoldLaw l) (1/l) (fractionalRadiusRate l n) n
          (fun i ↦ nearestEdge (s.obs i ω)) v|}) atTop (𝓝 0) := by
  let hL : 0<l := by linarith
  let ν := fractionalFoldLaw l
  let r := fractionalRadiusRate l
  let a := 1/l-1
  let f := radiusResidual l hL
  let S := fractionalRadiusEdgeSample s
  let : IsProbabilityMeasure ν := fractionalFold_probability hL h1
  have he : Edge.EdgeLaw ν 2 (1/l) := (foldedEdge_law hL h1).1
  have hd : Edge.EdgeDensity ν 2 (1/l) (foldedEdgeDensity l) := (foldedEdge_law hL h1).2
  have ha : 1<1/l := (one_lt_div hL).mpr h1
  have ha2 : 1/l<2 := (div_lt_iff₀ hL).mpr (by linarith)
  obtain ⟨C,hC,hb⟩ := radiusResidual_bounds hl h1
  have hsupp := fractionalFold_support hL h1
  have hcent := TukeyFractionalCenter.centered_weaker_pole he hd ha ha2 (κ:=1/l-1)
    (by linarith) (by linarith) hC hsupp (radiusResidual_measurable hL)
    (hsupp.mono fun d hd ↦ by convert (hb d hd).1 using 2 <;> ring) S
  have hshift := TukeyFractionalCenter.weaker_pole_radius_shift he hd ha ha2 (κ:=1/l-1)
    (by linarith) (by linarith) hC hsupp
    (f:=f) (fun d hd ↦ (radiusResidual_deriv hL h1 ⟨hd.1,hd.2.trans_lt (by norm_num)⟩).differentiableAt)
    (fun d hd ↦ by rw [(radiusResidual_deriv hL h1 ⟨hd.1,hd.2.trans_lt (by norm_num)⟩).deriv]; convert (hb d hd).2 using 2 <;> ring)
    S v (ε/6) (by positivity)
  let M := ∫ d,f d ∂ν
  have hM : M= -a*(∫ d,d⁻¹ ∂ν) := radiusResidual_center hl h1
  have hr : ∀ᶠ n in atTop,0<r n := (Edge.scale_tendsto he).eventually (eventually_gt_atTop 0)
  have hR : Tendsto (fun n : ℕ ↦ 1+v/r n) atTop (𝓝 1) := by
    have h := (Edge.scale_tendsto he).inv_tendsto_atTop
    change Tendsto (fun n : ℕ ↦ (r n)⁻¹) atTop (𝓝 0) at h
    simpa [div_eq_mul_inv] using (h.const_mul v).const_add 1
  have hdet : Tendsto (fun n : ℕ ↦ v*M*((n:ℝ)/(r n)^2)) atTop (𝓝 0) := by
    have h := (NSBetaEdge.rate_negligible he ha2).const_mul (v*M)
    rw [mul_zero] at h
    exact h
  let E (n : ℕ) := {ω | ε/6≤‖(∑ i∈Finset.range n,(f (S.obs i ω)-M))/r n-0‖}
  let F (n : ℕ) := {ω | Edge.feasible (r n) n (fun i ↦ S.obs i ω) v ∧
    ε/6≤|(∑ i∈Finset.range n,(f ((S.obs i ω+v/r n)/(1+v/r n))-f (S.obs i ω)))/r n|}
  have hE : Tendsto (fun n ↦ P.real (E n)) atTop (𝓝 0) :=
    tendstoInMeasure_iff_measureReal_norm.mp hcent (ε/6) (by positivity)
  have hF : Tendsto (fun n ↦ P.real (F n)) atTop (𝓝 0) := hshift
  have hs : ∀ᵐ ω ∂P,∀ i,s.obs i ω∈Ioo (0:ℝ) 2 := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff measurableSet_Ioo.mem).mpr (subuniform_support hL h1)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (by simpa only [add_zero] using hE.add hF)
  · exact Eventually.of_forall fun _ ↦ measureReal_nonneg
  · filter_upwards [hr,hR.eventually (Ioi_mem_nhds (show (1/2:ℝ)<1 by norm_num)),
      hdet.abs.eventually (Iio_mem_nhds (show |(0:ℝ)|<ε/6 by rw [abs_zero]; positivity))] with n hn hR' hdet'
    let R := 1+v/r n
    have hRp : 0<R := by linarith
    have hsub : {ω | Edge.feasible (r n) n (fun i ↦ S.obs i ω) v ∧
      ε≤|fractionalRadiusLocalScore hL s n v ω-Edge.score ν (1/l) (r n) n (fun i ↦ S.obs i ω) v|} ≤ᵐ[P] E n∪F n := by
      filter_upwards [hs] with ω hw
      rintro ⟨hf,hh⟩
      by_contra hbad
      have he' : |(∑ i∈Finset.range n,(f (S.obs i ω)-M))/r n|<ε/6 := by
        by_contra! h
        exact hbad (Or.inl (by change ε/6≤‖(∑ i∈Finset.range n,(f (S.obs i ω)-M))/r n-0‖; simpa only [sub_zero,Real.norm_eq_abs] using h))
      have hs' : |(∑ i∈Finset.range n,(f ((S.obs i ω+v/r n)/R)-f (S.obs i ω)))/r n|<ε/6 := by
        by_contra! h
        exact hbad (Or.inr ⟨hf,h⟩)
      have hfeas (i : ℕ) (hi : i∈Finset.range n) : |s.obs i ω-1|<R := by
        have hh := hf i (Finset.mem_range.mp hi)
        have he : nearestEdge (s.obs i ω)=1-|s.obs i ω-1| := by
          unfold nearestEdge
          by_cases h : s.obs i ω≤1
          · rw [min_eq_left (by linarith),abs_of_nonpos (by linarith)]; ring
          · rw [min_eq_right (by linarith),abs_of_nonneg (by linarith)]; ring
        change 0<r n*nearestEdge (s.obs i ω)+v at hh
        rw [he] at hh
        change |s.obs i ω-1|<1+v/r n
        have hhh : |s.obs i ω-1|-1<v/r n := by
          apply (lt_div_iff₀ hn).2
          nlinarith only [hh]
        linarith
      have hrow (i : ℕ) (hi : i∈Finset.range n) :
          fractionalRadiusScore l hL R (s.obs i ω)/r n =
          R*(a*(r n*S.obs i ω+v)⁻¹)+f ((S.obs i ω+v/r n)/R)/r n := by
        rw [fractionalRadius_score_decomp hL hRp (hfeas i hi)]
        have heq : nearestEdge (s.obs i ω)+R-1=nearestEdge (s.obs i ω)+v/r n := by unfold R; ring
        rw [heq,add_div]
        change a*R/(S.obs i ω+v/r n)/r n+f ((S.obs i ω+v/r n)/R)/r n=_
        congr 1
        have hE : (S.obs i ω+v/r n)*r n=r n*S.obs i ω+v := by
          rw [add_mul,div_mul_cancel₀ _ hn.ne',mul_comm (S.obs i ω)]
        rw [div_div,hE,div_eq_mul_inv]
        ring
      have hEq : R*(fractionalRadiusLocalScore hL s n v ω-Edge.score ν (1/l) (r n) n (fun i ↦ S.obs i ω) v)=
          (∑ i∈Finset.range n,(f (S.obs i ω)-M))/r n+
          (∑ i∈Finset.range n,(f ((S.obs i ω+v/r n)/R)-f (S.obs i ω)))/r n-
          v*M*((n:ℝ)/(r n)^2) := by
        have hh' : (∑ i∈Finset.range n,fractionalRadiusScore l hL R (s.obs i ω))/r n=
            R*(a*(∑ i∈Finset.range n,(r n*S.obs i ω+v)⁻¹))+
              (∑ i∈Finset.range n,f ((S.obs i ω+v/r n)/R))/r n := by
          rw [Finset.sum_div,Finset.sum_div,Finset.mul_sum,Finset.mul_sum,←Finset.sum_add_distrib]
          exact Finset.sum_congr rfl hrow
        unfold fractionalRadiusLocalScore Edge.score
        change R*((∑ i∈Finset.range n,fractionalRadiusScore l hL R (s.obs i ω))/(R*r n)-
          (a*(∑ i∈Finset.range n,(r n*S.obs i ω+v)⁻¹)-a*(n:ℝ)/r n*(∫ d,d⁻¹ ∂ν)))=_
        rw [mul_sub,show R*((∑ i∈Finset.range n,fractionalRadiusScore l hL R (s.obs i ω))/(R*r n))=
          (∑ i∈Finset.range n,fractionalRadiusScore l hL R (s.obs i ω))/r n by field_simp [hRp.ne']]
        rw [hh']
        simp only [Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
        rw [show a*(n:ℝ)/r n*(∫ d,d⁻¹ ∂ν)=(n:ℝ)/r n*(a*(∫ d,d⁻¹ ∂ν)) by ring,
          show a*(∫ d,d⁻¹ ∂ν)= -M by linarith only [hM]]
        unfold R
        ring
      have hdet'' : |v*M*((n:ℝ)/(r n)^2)|<ε/6 := hdet'
      have hbig : ε/2≤|R*(fractionalRadiusLocalScore hL s n v ω-
          Edge.score ν (1/l) (r n) n (fun i ↦ S.obs i ω) v)| := by
        rw [abs_mul,abs_of_pos hRp]
        have h := mul_le_mul hR'.le hh hε.le hRp.le
        linarith
      rw [hEq] at hbig
      have htriangle := (abs_sub
        ((∑ i∈Finset.range n,(f (S.obs i ω)-M))/r n+
          (∑ i∈Finset.range n,(f ((S.obs i ω+v/r n)/R)-f (S.obs i ω)))/r n)
        (v*M*((n:ℝ)/(r n)^2))).trans (add_le_add_left (abs_add_le _ _) _)
      linarith only [hbig,htriangle,he',hs',hdet'']
    exact (ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae hsub)).trans (measureReal_union_le _ _)

theorem fractionalRadius_crossing_limit {l : ℝ} (hl : 1/2<l) (h1 : l<1)
    (s : IIDSample P (law (subuniformParam l))) (v : ℝ) :
    Tendsto (fun n ↦ P.real {ω | ¬Edge.feasible (fractionalRadiusRate l n) n
      (fun i ↦ nearestEdge (s.obs i ω)) v ∨ 0<fractionalRadiusLocalScore (by linarith) s n v ω})
      atTop (𝓝 ((poissonLaw (1/l)).real (poissonThresholdCrossing (1/l) v 0))) := by
  let hL : 0<l := by linarith
  let ν := fractionalFoldLaw l
  let a := 1/l
  let Q := poissonLaw a
  let r := fractionalRadiusRate l
  let S := fractionalRadiusEdgeSample s
  let : IsProbabilityMeasure ν := fractionalFold_probability hL h1
  have he : Edge.EdgeLaw ν 2 a := (foldedEdge_law hL h1).1
  have hd : Edge.EdgeDensity ν 2 a (foldedEdgeDensity l) := (foldedEdge_law hL h1).2
  have ha : 1<a := (one_lt_div hL).mpr h1
  have ha2 : a<2 := (div_lt_iff₀ hL).mpr (by linarith)
  let L := Q.real (poissonThresholdCrossing a v 0)
  let E (n : ℕ) (t : ℝ) := {w | ¬Edge.feasible (r n) n (fun i ↦ S.obs i w) v ∨
    t<Edge.score ν a (r n) n (fun i ↦ S.obs i w) v}
  let A (n : ℕ) := {w | ¬Edge.feasible (r n) n (fun i ↦ S.obs i w) v ∨
    0<fractionalRadiusLocalScore hL s n v w}
  let B (n : ℕ) (ε : ℝ) := {w | Edge.feasible (r n) n (fun i ↦ S.obs i w) v ∧
    ε≤|fractionalRadiusLocalScore hL s n v w-Edge.score ν a (r n) n (fun i ↦ S.obs i w) v|}
  change Tendsto (fun n ↦ P.real (A n)) atTop (𝓝 L)
  rw [Metric.tendsto_nhds]
  intro η hη
  let δ := η/4
  have hδ : 0<δ := by dsimp [δ]; positivity
  let e (k : ℕ) : ℝ := 1/((k+1:ℕ):ℝ)
  have hie : Tendsto (fun k : ℕ ↦ ((k+1:ℕ):ℝ)) atTop atTop :=
    tendsto_natCast_atTop_atTop.comp (tendsto_add_atTop_nat 1)
  have hE : Tendsto e atTop (𝓝 0) := by
    have h := hie.inv_tendsto_atTop
    change Tendsto (fun k : ℕ ↦ (((k+1:ℕ):ℝ))⁻¹) atTop (𝓝 0) at h
    simpa [e,one_div] using h
  have hp' := Endpoint.poissonThresholdCrossing_zero_continuous ha ha2 v hE
  have hm' := Endpoint.poissonThresholdCrossing_zero_continuous ha ha2 v
    (show Tendsto (fun k ↦ -e k) atTop (𝓝 0) from by simpa using hE.neg)
  obtain ⟨k,hk₁,hk₂⟩ := ((hp'.eventually (Ioi_mem_nhds (show L-δ<L by linarith))).and
    (hm'.eventually (Iio_mem_nhds (show L<L+δ by linarith)))).exists
  let ε := e k
  have hε : 0<ε := by dsimp [ε,e];positivity
  have hlo0 : L-δ<Q.real (Endpoint.poissonThresholdCrossing a v ε) := hk₁
  have hu : Q.real (Endpoint.poissonThresholdCrossing a v (-ε))<L+δ := hk₂
  have hLow := Edge.fractional_crossing he hd ha ha2 S v ε
  have hU := Edge.fractional_crossing he hd ha ha2 S v (-ε)
  have hB := fractionalRadius_score_error hl h1 s v ε hε
  filter_upwards [
    hLow.eventually (Ioi_mem_nhds (show L-2*δ<Q.real (Endpoint.poissonThresholdCrossing a v ε) by linarith)),
    hU.eventually (Iio_mem_nhds (show Q.real (Endpoint.poissonThresholdCrossing a v (-ε))<L+2*δ by linarith)),
    hB.eventually (Iio_mem_nhds hδ)] with n hlo hhi hb
  have hsub₁ : E n ε⊆A n∪B n ε := by
    intro w hw
    rcases hw with h | h
    · exact Or.inl (Or.inl h)
    · by_cases hfeas : Edge.feasible (r n) n (fun i ↦ S.obs i w) v
      · by_cases herr : ε≤|fractionalRadiusLocalScore hL s n v w-
          Edge.score ν a (r n) n (fun i ↦ S.obs i w) v|
        · exact Or.inr ⟨hfeas,herr⟩
        · exact Or.inl (Or.inr (by linarith [(abs_lt.mp (lt_of_not_ge herr)).1]))
      · exact Or.inl (Or.inl hfeas)
  have hsub₂ : A n⊆E n (-ε)∪B n ε := by
    intro w hw
    rcases hw with h | h
    · exact Or.inl (Or.inl h)
    · by_cases hfeas : Edge.feasible (r n) n (fun i ↦ S.obs i w) v
      · by_cases herr : ε≤|fractionalRadiusLocalScore hL s n v w-
          Edge.score ν a (r n) n (fun i ↦ S.obs i w) v|
        · exact Or.inr ⟨hfeas,herr⟩
        · exact Or.inl (Or.inr (by linarith [(abs_lt.mp (lt_of_not_ge herr)).2]))
      · exact Or.inl (Or.inl hfeas)
  have hlo' : L-2*δ<P.real (E n ε) := hlo
  have hhi' : P.real (E n (-ε))<L+2*δ := hhi
  have hb' : P.real (B n ε)<δ := hb
  have h1 := (measureReal_mono (μ:=P) hsub₁).trans (measureReal_union_le _ _)
  have h2 := (measureReal_mono (μ:=P) hsub₂).trans (measureReal_union_le _ _)
  rw [Real.dist_eq,abs_lt]
  constructor <;> dsimp [δ] at * <;> linarith


/-- Actual global held-location and held-shape fractional radius fit.
The coefficient two incorporates the two independent edge populations
via their folded superposition. -/
theorem fractionalRadius_fit_limit {l : ℝ} (hl : 1/2<l) (h1 : l<1)
    (s : IIDSample P (law (subuniformParam l)))
    (m : EstimatorSequence Ω ℝ) (hm : FractionalRadiusFits s m) :
    let := poissonLaw_probability (1/l)
    TendstoInDistribution (fun n ω ↦ fractionalRadiusRate l n*(m.estimate n ω-1))
      atTop (poissonRoot (1/l)) (fun _ ↦ P) (poissonLaw (1/l)) := by
  let hL : 0<l := by linarith
  let a := 1/l
  let Q := (poissonLaw a).map (poissonRoot a)
  let r := fractionalRadiusRate l
  let := poissonLaw_probability a
  let : IsProbabilityMeasure Q := (Measure.isProbabilityMeasure_map_iff
    (measurable_poissonRoot a).aemeasurable).mpr inferInstance
  have ha : 1<a := (one_lt_div hL).mpr h1
  have ha2 : a<2 := (div_lt_iff₀ hL).mpr (by linarith)
  let ν := fractionalFoldLaw l
  have he : Edge.EdgeLaw ν 2 a := (foldedEdge_law hL h1).1
  have hr : ∀ᶠ n in atTop,0<r n := (Edge.scale_tendsto he).eventually (eventually_gt_atTop 0)
  let E (n : ℕ) (v : ℝ) := {ω | ¬Edge.feasible (r n) n (fun i ↦ nearestEdge (s.obs i ω)) v ∨
    0<fractionalRadiusLocalScore hL s n v ω}
  have htail (v : ℝ) : ∀ᶠ n in atTop,∀ᵐ ω ∂P,ω∈E n v ↔ 1+v/r n<m.estimate n ω := by
    have hR : Tendsto (fun n : ℕ ↦ 1+v/r n) atTop (𝓝 1) := by
      have h := (Edge.scale_tendsto he).inv_tendsto_atTop
      change Tendsto (fun n : ℕ ↦ (r n)⁻¹) atTop (𝓝 0) at h
      simpa [div_eq_mul_inv] using (h.const_mul v).const_add 1
    filter_upwards [hr,eventually_gt_atTop (0:ℕ),hR.eventually (Ioi_mem_nhds (show (0:ℝ)<1 from one_pos))] with n hn hn0 hRp
    filter_upwards [fractionalRadius_root_crossing hL h1 s m hm hn0 (1+v/r n)] with ω hw
    have hfeas : Edge.feasible (r n) n (fun i ↦ nearestEdge (s.obs i ω)) v ↔
        ∀ i : Fin n, |s.obs i ω-1|<1+v/r n := by
      have hh (i : ℕ) : nearestEdge (s.obs i ω)=1-|s.obs i ω-1| := by
        unfold nearestEdge
        by_cases h : s.obs i ω≤1
        · rw [min_eq_left (by linarith),abs_of_nonpos (by linarith)]; ring
        · rw [min_eq_right (by linarith),abs_of_nonneg (by linarith)]; ring
      constructor
      · intro h i
        have h' := h i i.isLt
        change 0<r n*nearestEdge (s.obs i ω)+v at h'
        rw [hh] at h'
        have h'' : |s.obs i ω-1|-1<v/r n := by apply (lt_div_iff₀ hn).2; nlinarith only [h']
        linarith
      · intro h i hi
        have h' : |s.obs i ω-1|-1<v/r n := by linarith [h ⟨i,hi⟩]
        have h'' := (lt_div_iff₀ hn).1 h'
        change 0<r n*nearestEdge (s.obs i ω)+v
        rw [hh]
        nlinarith only [h'']
    change (_ ∨ _) ↔ _
    rw [hw,hfeas]
    unfold fractionalRadiusLocalScore
    rw [div_pos_iff_of_pos_right (mul_pos hRp hn),←Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ fractionalRadiusScore l hL (1+v/r n) (s.obs i ω)) n]
  have hc (v : ℝ) : Tendsto (fun n ↦ P.real (E n v)) atTop (𝓝 (Q.real (Ioi v))) := by
    have hQ : Q.real (Ioi v)=(poissonLaw a).real (poissonThresholdCrossing a v 0) := by
      unfold Q
      rw [measureReal_def,Measure.map_apply (measurable_poissonRoot a) measurableSet_Ioi,←measureReal_def]
      apply congrArg ENNReal.toReal
      apply measure_congr
      filter_upwards [poisson_path_limit ha ha2] with ω hw
      exact poisson_root_tail hw.2.2.1 hw.1 hw.2.1
    rw [hQ]
    exact fractionalRadius_crossing_limit hl h1 s v
  have hh := Monotone.limit_of_crossings (Q:=Q) m.estimate 1 r
    (fun n ↦ (m.measurable_estimate n).aemeasurable) hr E univ dense_univ
    (fun v _ ↦ htail v) (fun v _ ↦ hc v)
  refine ⟨?_,(measurable_poissonRoot a).aemeasurable,?_⟩
  · exact hh.forall_aemeasurable
  · simpa only [Q,Measure.map_id] using hh.tendsto

end Asymptotics.TukeyLambdaRegular
end
