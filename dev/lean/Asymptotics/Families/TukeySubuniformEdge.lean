module

public import Asymptotics.Edge.CriticalCurvature
public import Asymptotics.Families.TukeyBoundedCap
public import Asymptotics.Families.TukeyHeldScaleSelection
public import Asymptotics.Edge.SupportCommon
public import Asymptotics.ExpFamily.DataTransform
public import Asymptotics.Endpoint.TriangFit
public import Asymptotics.Monotone.Crossings
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Families.TukeyHeldJumpConfinement
import all Asymptotics.Families.TukeyHeldJumpEndpoints
import all UnivariateML.Family.LocScaleTukeyLambda
import Mathlib.Analysis.SpecialFunctions.Sqrt
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal
namespace Asymptotics.TukeyLambdaRegular
open UnivariateML.LocScaleTukeyLambda
open UnivariateML.TLHeldScale (Q)

/-- Normalize the two support endpoints to zero and two, retaining the
Tukey shape. The reported scale is then lambda. -/
noncomputable def subuniformParam (l : ℝ) : V := WithLp.toLp 2 ![1,l,l]

theorem subuniformParam_cap {l : ℝ} (hl : 0<l) (h1 : l<1) :
    subuniformParam l∈boundedCap l := by
  exact ⟨⟨hl,h1.le⟩,le_rfl⟩

theorem subuniformParam_image {l : ℝ} (hl : 0<l) :
    physical (subuniformParam l) '' Ioo 0 1 = Ioo 0 2 := by
  rw [physical_image_positive (p:=subuniformParam l) hl hl]
  change Ioo (1-l/l) (1+l/l)=Ioo 0 2
  rw [div_self hl.ne']
  norm_num

theorem subuniformWeight_ratio {l : ℝ} (h1 : l<1) :
    Tendsto (fun u : ℝ ↦ weight l u/u^(1-l)) (𝓝[>] 0) (𝓝 1) := by
  have hu : Tendsto (fun u : ℝ ↦ u) (𝓝[>] 0) (𝓝 0) := tendsto_id.mono_left nhdsWithin_le_nhds
  have hA := hu.rpow_const_nhds_zero (show 0<1-l by linarith)
  have hB : Tendsto (fun u : ℝ ↦ (1-u)^(1-l)) (𝓝[>] 0) (𝓝 1) := by
    simpa only [sub_zero,one_rpow] using
      ((tendsto_const_nhds (x:=(1:ℝ))).sub hu).rpow_const (Or.inl (by norm_num : (1:ℝ)-0≠0))
  have h := hB.div (hA.add hB) (by norm_num : (0:ℝ)+1≠0)
  simp only [zero_add,div_one] at h
  apply h.congr'
  filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ)),eventually_nhdsWithin_of_eventually_nhds
    (Iio_mem_nhds (show (0:ℝ)<1 by norm_num))] with u hu hu1
  rw [weight,if_pos h1]
  have ha := rpow_pos_of_pos hu (1-l)
  have hb := rpow_pos_of_pos (sub_pos.mpr hu1) (1-l)
  change (1-u)^(1-l)/(u^(1-l)+(1-u)^(1-l))=_
  field_simp [ha.ne', (add_pos ha hb).ne']

theorem subuniform_edge_density_ratio {l : ℝ} (hl : 0<l) (h1 : l<1) :
    Tendsto (fun d : ℝ ↦ density d (subuniformParam l)/((1/l)*d^(1/l-1)))
      (𝓝[>] 0) (𝓝 1) := by
  let p := subuniformParam l
  let q (d : ℝ) := clampedCDF hl ((d-1)/l)
  have hcont : Continuous q := (clampedCDF_continuous hl).comp (by fun_prop)
  have hzero : q 0=0 := by
    apply clampedCDF_graph hl (by norm_num : (0:ℝ)∈Icc 0 1)
    rw [quantile_zero hl]
    norm_num
  have hq : Tendsto q (𝓝[>] 0) (𝓝 0) := by
    have hq0 : Tendsto q (𝓝 (0:ℝ)) (𝓝 (q 0)) := hcont.continuousAt.tendsto
    rw [hzero] at hq0
    exact hq0.mono_left nhdsWithin_le_nhds
  have hsmall : ∀ᶠ d : ℝ in 𝓝[>] 0,d∈Ioo (0:ℝ) 2 := by
    filter_upwards [self_mem_nhdsWithin (s:=Ioi (0:ℝ)),eventually_nhdsWithin_of_eventually_nhds
      (Iio_mem_nhds (show (0:ℝ)<2 by norm_num))] with d hd hd'
    exact ⟨hd,hd'⟩
  have hqstrict (d : ℝ) (hd : d∈Ioo (0:ℝ) 2) : q d∈Ioo 0 1 := by
    apply clampedCDF_interior hl
    constructor
    · apply (lt_div_iff₀ hl).mpr
      rw [show (-1/l)*l= -1 by field_simp]
      linarith [hd.1]
    · apply (div_lt_iff₀ hl).mpr
      rw [show 1/l*l=1 by field_simp]
      linarith [hd.2]
  have hphys (d : ℝ) (hd : d∈Ioo (0:ℝ) 2) : physical p (q d)=d := by
    have he := clampedCDF_tight hl (z:=(d-1)/l) (by
      constructor
      · apply (le_div_iff₀ hl).mpr
        rw [show (-1/l)*l= -1 by field_simp]
        linarith [hd.1]
      · apply (div_le_iff₀ hl).mpr
        rw [show 1/l*l=1 by field_simp]
        linarith [hd.2])
    change quantile l (q d)=(d-1)/l at he
    have hQ : Q l (q d)=quantile l (q d) := by simp [Q,hl.ne']
    change 1+l*Q l (q d)=d
    rw [hQ,he]
    field_simp
    ring
  have hqw : Tendsto q (𝓝[>] 0) (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨hq,hsmall.mono fun d hd ↦ (hqstrict d hd).1⟩
  have hgap := (subuniform_edge (p:=p) hl h1).comp hqw
  have hgap' : Tendsto (fun d : ℝ ↦ d/(q d)^l) (𝓝[>] 0) (𝓝 1) := by
    have he : lowerEndpoint p=0 := by
      change 1-l/l=0
      rw [div_self hl.ne',sub_self]
    have hlim : p 1/p 2=1 := div_self hl.ne'
    rw [hlim] at hgap
    apply hgap.congr'
    filter_upwards [hsmall] with d hd
    change (physical p (q d)-lowerEndpoint p)/(q d)^l=_
    rw [hphys d hd,he,sub_zero]
  have hpow : Tendsto (fun d : ℝ ↦ (d/(q d)^l)^(1/l-1)) (𝓝[>] 0) (𝓝 1) := by
    simpa using hgap'.rpow_const (Or.inl one_ne_zero)
  have h := ((subuniformWeight_ratio h1).comp hqw).div hpow one_ne_zero
  simp only [div_one] at h
  apply h.congr'
  filter_upwards [hsmall] with d hd
  have hU := hqstrict d hd
  have hd0 := hd.1
  have hq0 := hU.1
  have he := density_on_graph_wide (p:=p) (subuniformParam_cap hl h1).1 hU
  rw [hphys d hd] at he
  change density d p=weight l (q d)/l at he
  rw [he]
  have hsplit : (d/(q d)^l)^(1/l-1)=d^(1/l-1)/(q d)^(1-l) := by
    rw [Real.div_rpow hd0.le (rpow_nonneg hq0.le _),←Real.rpow_mul hq0.le]
    congr 2
    field_simp [hl.ne']
  change (weight l (q d)/(q d)^(1-l))/((d/(q d)^l)^(1/l-1))=_
  rw [hsplit]
  field_simp [hl.ne', (rpow_pos_of_pos hq0 (1-l)).ne', (rpow_pos_of_pos hd0 (1/l-1)).ne']

/-- Both the exact law and its local density satisfy the reusable Smith
edge hypotheses. No tail approximation is assumed in this statement. -/
theorem subuniform_edge_law {l : ℝ} (hl : 0<l) (h1 : l<1) :
    Edge.EdgeLaw (law (subuniformParam l)) 1 (1/l) ∧
      Edge.EdgeDensity (law (subuniformParam l)) 1 (1/l) (fun d ↦ density d (subuniformParam l)) := by
  have hp := subuniformParam_cap hl h1
  let := boundedCap_probability h1 hp
  have h := subuniform_edge_density_ratio hl h1
  have hmeas := (boundedCap_fixed_density_continuous h1 hp).measurable
  have hn := density_nonneg_wide hp.1
  have hz (x : ℝ) (hx : x≤0) : density x (subuniformParam l)=0 :=
    boundedCap_density_off_image h1 hp (by rw [subuniformParam_image hl]; exact fun h ↦ hx.not_gt h.1)
  have hh := SupportEdge.edge_of_density (one_div_pos.mpr hl) (one_div_pos.mpr hl)
    hmeas hn hz (show IsProbabilityMeasure (law (subuniformParam l)) by infer_instance) h
  rw [div_self (one_div_ne_zero hl.ne')] at hh
  exact hh


theorem subuniform_density_reflect {l : ℝ} (hl : 0<l) (h1 : l<1) (x : ℝ) :
    density (2-x) (subuniformParam l)=density x (subuniformParam l) := by
  let p := subuniformParam l
  have hp := subuniformParam_cap hl h1
  have hsym (u : ℝ) : physical p (1-u)=2-physical p u := by
    have he (v : ℝ) : Q l v=quantile l v := by simp [Q,hl.ne']
    change 1+l*Q l (1-u)=2-(1+l*Q l u)
    rw [he,he,reflect_quantile']
    ring
  by_cases hx : x∈Ioo (0:ℝ) 2
  · have h := hx
    rw [←subuniformParam_image hl] at h
    obtain ⟨u,hu,rfl⟩ := h
    have hu' : 1-u∈Ioo (0:ℝ) 1 := ⟨by linarith [hu.2],by linarith [hu.1]⟩
    rw [←hsym,density_on_graph_wide hp.1 hu',density_on_graph_wide hp.1 hu]
    change weight l (1-u)/l=weight l u/l
    rw [reflect_weight']
  · have hx' : 2-x∉Ioo (0:ℝ) 2 := by
      intro hh
      exact hx ⟨by linarith [hh.2],by linarith [hh.1]⟩
    rw [boundedCap_density_off_image h1 hp (by rwa [subuniformParam_image hl]),
      boundedCap_density_off_image h1 hp (by rwa [subuniformParam_image hl])]

theorem subuniform_reflect_law {l : ℝ} (hl : 0<l) (h1 : l<1) :
    (law (subuniformParam l)).map (fun x : ℝ ↦ 2-x)=law (subuniformParam l) := by
  let e : ℝ ≃ᵐ ℝ := MeasurableEquiv.subLeft 2
  change (volume.withDensity (fun x ↦ ENNReal.ofReal (density x (subuniformParam l)))).map e=_
  rw [IIDSample.map_withDensity_equiv e ((boundedCap_fixed_density_continuous h1 (subuniformParam_cap hl h1)).measurable.ennreal_ofReal)]
  have he : volume.map e = (volume : Measure ℝ) := (volume.measurePreserving_sub_left (2:ℝ)).map_eq
  rw [he]
  apply withDensity_congr_ae
  refine ae_of_all _ fun x ↦ ?_
  have he : e.symm x=2-x := by
    apply e.injective
    rw [e.apply_symm_apply]
    change x=2-(2-x)
    ring
  simp only [Function.comp_apply,he,subuniform_density_reflect hl h1]

/-- The exact folded distance to the nearer endpoint in unit half-width
coordinates. -/
noncomputable def nearestEdge (x : ℝ) := min x (2-x)

noncomputable def foldedEdgeDensity (l d : ℝ) :=
  (Iio (1:ℝ)).indicator (fun d ↦ 2*density d (subuniformParam l)) d

theorem nearestEdge_measurable : Measurable nearestEdge :=
  (continuous_id.min (continuous_const.sub continuous_id)).measurable

theorem foldedEdge_law_density {l : ℝ} (hl : 0<l) (h1 : l<1) :
    (law (subuniformParam l)).map nearestEdge =
      volume.withDensity (fun d ↦ ENNReal.ofReal (foldedEdgeDensity l d)) := by
  let μ := law (subuniformParam l)
  let f := fun d ↦ density d (subuniformParam l)
  let hp := subuniformParam_cap hl h1
  have hf := (boundedCap_fixed_density_continuous h1 hp).measurable
  let := boundedCap_probability h1 hp
  have hs : μ {1}=0 := by
    unfold μ law
    rw [withDensity_apply _ (measurableSet_singleton _)]
    simp
  have hR := subuniform_reflect_law hl h1
  ext T hT
  rw [Measure.map_apply nearestEdge_measurable hT,withDensity_apply _ hT]
  let A := T∩Iio (1:ℝ)
  let B := (fun x : ℝ ↦ 2-x) ⁻¹' A
  have hA : MeasurableSet A := hT.inter measurableSet_Iio
  have hB : MeasurableSet B := (measurable_const.sub measurable_id) hA
  have hdis : Disjoint A B := by
    apply disjoint_left.mpr
    intro x hx hy
    have hxa : x<1 := hx.2
    have hxb : 2-x<1 := hy.2
    linarith
  have hEq : nearestEdge ⁻¹' T \ {1}=A∪B := by
    ext x
    simp only [Set.mem_sdiff,mem_preimage,mem_singleton_iff,mem_union,A,B,mem_inter_iff,mem_Iio]
    by_cases hx : x<1
    · have hm : nearestEdge x=x := min_eq_left (by linarith)
      rw [hm]
      constructor
      · intro h; exact Or.inl ⟨h.1,hx⟩
      · intro h
        rcases h with h|h
        · exact ⟨h.1,hx.ne⟩
        · linarith [h.2]
    · by_cases hx' : 1<x
      · have hm : nearestEdge x=2-x := min_eq_right (by linarith)
        rw [hm]
        constructor
        · intro h; exact Or.inr ⟨h.1,by linarith⟩
        · intro h
          rcases h with h|h
          · linarith [h.2]
          · exact ⟨h.1,hx'.ne'⟩
      · have he : x=1 := by linarith
        subst x
        norm_num
  change μ (nearestEdge ⁻¹' T)=_
  rw [←measure_sdiff_null hs,hEq,measure_union hdis hB]
  have hb : μ B=μ A := by
    change μ ((fun x : ℝ ↦ 2-x) ⁻¹' A)=_
    rw [←Measure.map_apply (show Measurable (fun x : ℝ ↦ 2-x) by fun_prop) hA]
    exact congrArg (fun m : Measure ℝ ↦ m A) hR
  rw [hb,←two_mul]
  change 2*(volume.withDensity (fun x ↦ ENNReal.ofReal (f x))) A=_
  rw [withDensity_apply _ hA,←lintegral_const_mul'' _ (by fun_prop)]
  rw [←lintegral_indicator hA,←lintegral_indicator hT]
  apply lintegral_congr
  intro d
  by_cases hd : d∈T <;> by_cases h1d : d<1 <;>
    simp [A,hd,h1d,foldedEdgeDensity,f,ENNReal.ofReal_mul (by norm_num : (0:ℝ)≤2)]

theorem foldedEdge_law {l : ℝ} (hl : 0<l) (h1 : l<1) :
    Edge.EdgeLaw ((law (subuniformParam l)).map nearestEdge) 2 (1/l) ∧
      Edge.EdgeDensity ((law (subuniformParam l)).map nearestEdge) 2 (1/l) (foldedEdgeDensity l) := by
  have hp := subuniformParam_cap hl h1
  let := boundedCap_probability h1 hp
  let : IsProbabilityMeasure ((law (subuniformParam l)).map nearestEdge) :=
    (Measure.isProbabilityMeasure_map_iff nearestEdge_measurable.aemeasurable).mpr inferInstance
  have he := foldedEdge_law_density hl h1
  have hm : Measurable (foldedEdgeDensity l) :=
    ((boundedCap_fixed_density_continuous h1 hp).measurable.const_mul _).indicator measurableSet_Iio
  have hn (d : ℝ) : 0≤foldedEdgeDensity l d :=
    indicator_nonneg (fun x _ ↦ mul_nonneg (by norm_num) (density_nonneg_wide hp.1 x)) d
  have hz (d : ℝ) (hd : d≤0) : foldedEdgeDensity l d=0 := by
    rw [foldedEdgeDensity,indicator_of_mem (show d∈Iio (1:ℝ) from by exact (show d<1 by linarith)),
      boundedCap_density_off_image h1 hp (by rw [subuniformParam_image hl]; exact fun h ↦ hd.not_gt h.1),mul_zero]
  have hratio : Tendsto (fun d : ℝ ↦ foldedEdgeDensity l d/(2*(1/l)*d^(1/l-1))) (𝓝[>] 0) (𝓝 1) := by
    apply (subuniform_edge_density_ratio hl h1).congr'
    filter_upwards [eventually_nhdsWithin_of_eventually_nhds (Iio_mem_nhds (show (0:ℝ)<1 by norm_num))] with d hd
    rw [foldedEdgeDensity,indicator_of_mem hd]
    ring
  rw [he]
  have hprob : IsProbabilityMeasure (volume.withDensity (fun d ↦ ENNReal.ofReal (foldedEdgeDensity l d))) := he ▸ inferInstance
  have h := SupportEdge.edge_of_density (one_div_pos.mpr hl) (show 0<2*(1/l) by positivity) hm hn hz hprob hratio
  rw [mul_div_cancel_right₀ _ (one_div_ne_zero hl.ne')] at h
  exact h


noncomputable def criticalRadiusParam (r : ℝ) : V := WithLp.toLp 2 ![1,r/2,1/2]

theorem criticalRadius_cap {r : ℝ} (hr : 0<r) :
    criticalRadiusParam r∈boundedCap (1/2) := by
  exact ⟨⟨by change 0<r/2; positivity,by norm_num [criticalRadiusParam]⟩,le_rfl⟩

theorem criticalRadius_image {r : ℝ} (hr : 0<r) :
    physical (criticalRadiusParam r) '' Ioo 0 1=Ioo (1-r) (1+r) := by
  rw [physical_image_positive (p:=criticalRadiusParam r) (by change 0<r/2; positivity) (by norm_num [criticalRadiusParam])]
  change Ioo (1-r/2/(1/2)) (1+r/2/(1/2))=_
  ring_nf

noncomputable def criticalCore (z : ℝ) := (1-z^2)/sqrt (2-z^2)

theorem criticalCore_pos {z : ℝ} (hz : |z|<1) : 0<criticalCore z := by
  have h := abs_lt.mp hz
  have hz2 : z^2<1 := by nlinarith [mul_pos (sub_pos.mpr h.2) (by linarith : 0<1+z)]
  exact div_pos (by linarith) (sqrt_pos.mpr (by linarith))

theorem criticalDensity_exact {r x : ℝ} (hr : 0<r) (hx : |x-1|<r) :
    density x (criticalRadiusParam r)=criticalCore ((x-1)/r)/r := by
  let p := criticalRadiusParam r
  have hmem : x∈physical p '' Ioo 0 1 := by
    rw [criticalRadius_image hr]
    exact ⟨by linarith only [(abs_lt.mp hx).1],by linarith only [(abs_lt.mp hx).2]⟩
  obtain ⟨u,hu,he⟩ := hmem
  have hA := sqrt_pos.mpr hu.1
  have hB := sqrt_pos.mpr (sub_pos.mpr hu.2)
  have hA2 := sq_sqrt hu.1.le
  have hB2 := sq_sqrt (sub_nonneg.mpr hu.2.le)
  have hQ : Q (1/2) u=(sqrt u-sqrt (1-u))/(1/2) := by
    simp [Q,quantile,Real.sqrt_eq_rpow]
  have hphe : physical p u=x := he
  change 1+(r/2)*Q (1/2) u=x at he
  rw [hQ] at he
  have hz : (x-1)/r=sqrt u-sqrt (1-u) := by
    apply (div_eq_iff hr.ne').mpr
    linarith only [he,show (r/2)*((sqrt u-sqrt (1-u))/(1/2))=r*(sqrt u-sqrt (1-u)) by ring]
  have hden : sqrt (2-(sqrt u-sqrt (1-u))^2)=sqrt u+sqrt (1-u) := by
    rw [show 2-(sqrt u-sqrt (1-u))^2=(sqrt u+sqrt (1-u))^2 by nlinarith only [hA2,hB2]]
    exact sqrt_sq (add_nonneg hA.le hB.le)
  have hnum : 1-(sqrt u-sqrt (1-u))^2=2*sqrt u*sqrt (1-u) := by nlinarith only [hA2,hB2]
  have h := density_on_graph_wide (p:=p) (criticalRadius_cap hr).1 hu
  rw [hphe] at h
  change density x p=weight (1/2) u/(r/2) at h
  rw [h,criticalCore,hz,hden,hnum]
  rw [weight,if_pos (by norm_num : (1/2:ℝ)<1),show (1:ℝ)-1/2=1/2 by norm_num,←sqrt_eq_rpow,←sqrt_eq_rpow]
  field_simp [hr.ne',(add_pos hA hB).ne']

/-- Log-radius score on the positive likelihood part of the support. -/
noncomputable def criticalRadiusLogScore (r x : ℝ) :=
    -1+2*(x-1)^2/(r^2-(x-1)^2)-(x-1)^2/(2*r^2-(x-1)^2)

theorem criticalRadiusLog_deriv {r x : ℝ} (hr : 0<r) (hx : |x-1|<r) :
    HasDerivAt (fun r ↦ log (density x (criticalRadiusParam r))) (criticalRadiusLogScore r x/r) r := by
  have hz : |(x-1)/r|<1 := by
    rw [abs_div,abs_of_pos hr]
    exact (div_lt_one hr).mpr hx
  have hr2 : (x-1)^2<r^2 := by
    have h := abs_lt.mp hx
    nlinarith [mul_pos (show 0<r-(x-1) by linarith [h.2]) (show 0<r+(x-1) by linarith [h.1])]
  have hpos1 : 0<r^2-(x-1)^2 := by linarith
  have hpos2 : 0<2*r^2-(x-1)^2 := by nlinarith
  let F (a : ℝ) := log (a^2-(x-1)^2) - 2*log a - (1/2)*log (2*a^2-(x-1)^2)
  have he : (fun a ↦ log (density x (criticalRadiusParam a))) =ᶠ[𝓝 r] F := by
    have h : ∀ᶠ a in 𝓝 r, |x-1|<a := Ioi_mem_nhds hx
    filter_upwards [h] with a ha
    have ha0 : 0<a := (abs_nonneg _).trans_lt ha
    have hh := abs_lt.mp ha
    have h1 : 0<a^2-(x-1)^2 := by
      have ht := mul_pos (show 0<a-(x-1) by linarith [hh.2])
              (show 0<a+(x-1) by linarith [hh.1])
      nlinarith [ht]
    have h2 : 0<2*a^2-(x-1)^2 := by nlinarith
    rw [criticalDensity_exact ha0 ha]
    unfold criticalCore F
    have he1 : 1-((x-1)/a)^2=(a^2-(x-1)^2)/a^2 := by field_simp <;> ring
    have he2 : 2-((x-1)/a)^2=(2*a^2-(x-1)^2)/a^2 := by field_simp <;> ring
    rw [he1,he2,sqrt_div h2.le,sqrt_sq ha0.le]
    have he : (a^2-(x-1)^2)/a^2/(sqrt (2*a^2-(x-1)^2)/a)/a =
        (a^2-(x-1)^2)/a^2/sqrt (2*a^2-(x-1)^2) := by
      field_simp [ha0.ne',(sqrt_pos.mpr h2).ne']
    rw [he,log_div (by positivity) (sqrt_pos.mpr h2).ne',log_div h1.ne' (pow_ne_zero _ ha0.ne'),
      log_pow,log_sqrt h2.le]
    ring
  have hA := (((hasDerivAt_id r).pow 2).sub_const ((x-1)^2)).log hpos1.ne'
  have hB := (hasDerivAt_id r).log hr.ne'
  have hC := ((((hasDerivAt_id r).pow 2).const_mul 2).sub_const ((x-1)^2)).log hpos2.ne'
  have hd := (hA.sub (hB.const_mul 2)).sub (hC.const_mul (1/2))
  apply HasDerivAt.congr_of_eventuallyEq _ he
  convert hd using 1
  · rfl
  · unfold criticalRadiusLogScore
    simp only [id_eq,Pi.pow_apply,Pi.mul_apply,Nat.reduceSub,pow_one,Nat.cast_ofNat]
    field_simp [hr.ne',hpos1.ne',hpos2.ne']
    ring


/-- Smooth part after removal of the singular nearest-edge reciprocal. -/
noncomputable def criticalRadiusRem (r d : ℝ) :=
    (r+1-d)⁻¹-3/r-(1-d)^2/(r*(2*r^2-(1-d)^2))

theorem criticalRadius_score_decomp {r x : ℝ} (hr : 0<r) (hx : |x-1|<r) :
    criticalRadiusLogScore r x/r=(nearestEdge x+r-1)⁻¹+criticalRadiusRem r (nearestEdge x) := by
  have hd : 1-nearestEdge x=|x-1| := by
    unfold nearestEdge
    by_cases h : x≤1
    · rw [min_eq_left (by linarith),abs_of_nonpos (by linarith)]
      ring
    · rw [min_eq_right (by linarith),abs_of_pos (by linarith)]
      ring
  have hA : 0<r-|x-1| := sub_pos.mpr hx
  have hB : 0<r+|x-1| := by positivity
  have hC : 0<r^2-(x-1)^2 := by
    have h := mul_pos hA hB
    rw [show (r-|x-1|)*(r+|x-1|)=r^2-(x-1)^2 by rw [←sq_abs (x-1)]; ring] at h
    exact h
  have hD : 0<2*r^2-(x-1)^2 := by nlinarith
  have hE : nearestEdge x+r-1=r-|x-1| := by linarith [hd]
  have hF : r+1-nearestEdge x=r+|x-1| := by linarith [hd]
  unfold criticalRadiusLogScore criticalRadiusRem
  rw [hE,hF,hd,sq_abs]
  field_simp [hr.ne',hA.ne',hB.ne',hC.ne',hD.ne']
  rw [←sq_abs (x-1)]
  ring

noncomputable def criticalFoldedCore (d : ℝ) := criticalCore (1-d)

theorem criticalFoldedDensity_exact {d : ℝ} (hd : d∈Ioo (0:ℝ) 1) :
    foldedEdgeDensity (1/2) d=2*criticalFoldedCore d := by
  rw [foldedEdgeDensity,indicator_of_mem hd.2]
  have he : subuniformParam (1/2)=criticalRadiusParam 1 := rfl
  rw [he,criticalDensity_exact one_pos (abs_lt.mpr ⟨by linarith [hd.1],by linarith [hd.2]⟩)]
  unfold criticalFoldedCore criticalCore
  rw [div_one,div_one,show (d-1)^2=(1-d)^2 by ring]

theorem criticalFoldedDensity_off {d : ℝ} (hd : d∉Ioo (0:ℝ) 1) :
    foldedEdgeDensity (1/2) d=0 := by
  by_cases h : d<1
  · have hd0 : d≤0 := by by_contra! hn; exact hd ⟨hn,h⟩
    rw [foldedEdgeDensity,indicator_of_mem h,
      boundedCap_density_off_image (by norm_num : (1/2:ℝ)<1)
        (subuniformParam_cap (by norm_num) (by norm_num)) (by
          rw [subuniformParam_image (by norm_num : (0:ℝ)<1/2)]
          exact fun hh ↦ hd0.not_gt hh.1),mul_zero]
  · exact indicator_of_notMem h _

theorem criticalFolded_mean :
    let μ := (law (subuniformParam (1/2))).map nearestEdge
    (∫ d,d⁻¹+criticalRadiusRem 1 d ∂μ)=0 := by
  let μ := (law (subuniformParam (1/2))).map nearestEdge
  let f := fun d : ℝ ↦ d⁻¹+criticalRadiusRem 1 d
  let F := fun d : ℝ ↦ (1-d)*criticalFoldedCore d
  let D := fun d : ℝ ↦ -criticalFoldedCore d+(1-d)*
    (2*(1-d)/sqrt (2-(1-d)^2)-(1-(1-d)^2)*(1-d)/(sqrt (2-(1-d)^2))^3)
  have hder (d : ℝ) (hd : d∈Ioo (0:ℝ) 1) : HasDerivAt F (D d) d := by
    have hz : 0<2-(1-d)^2 := by nlinarith [mul_pos hd.1 (show 0<2-d by linarith [hd.2])]
    have h := (hasDerivAt_id d).const_sub 1
    have hA := (h.pow 2).const_sub 1
    have hB := (Real.hasDerivAt_sqrt hz.ne').comp d ((h.pow 2).const_sub 2)
    have he := h.mul (hA.div hB (sqrt_pos.mpr hz).ne')
    convert he using 1
    · rfl
    · unfold D criticalFoldedCore criticalCore
      dsimp
      have hs : 0<sqrt (2-(1-d)^2) := sqrt_pos.mpr hz
      field_simp [hs.ne'] <;> ring
  have hcont : ContinuousOn F (Icc (0:ℝ) 1) := by
    unfold F criticalFoldedCore criticalCore
    apply ContinuousOn.mul (by fun_prop)
    apply ContinuousOn.div (by fun_prop) (by fun_prop)
    intro d hd
    exact (sqrt_pos.mpr (by nlinarith [mul_nonneg hd.1 (show 0≤2-d by linarith [hd.2])])).ne'
  have hDcont : ContinuousOn D (Icc (0:ℝ) 1) := by
    have hs (d : ℝ) (hd : d∈Icc (0:ℝ) 1) : sqrt (2-(1-d)^2)≠0 :=
      (sqrt_pos.mpr (by nlinarith [mul_nonneg hd.1 (show 0≤2-d by linarith [hd.2])])).ne'
    unfold D criticalFoldedCore criticalCore
    refine (ContinuousOn.div (by fun_prop) (by fun_prop) hs).neg.add
      ((by fun_prop : ContinuousOn (fun d : ℝ ↦ 1-d) (Icc 0 1)).mul
        ((ContinuousOn.div (by fun_prop) (by fun_prop) hs).sub
          (ContinuousOn.div (by fun_prop) (by fun_prop) (fun d hd ↦ pow_ne_zero _ (hs d hd)))))
  have hi : IntervalIntegrable D volume 0 1 := (show ContinuousOn D (uIcc (0:ℝ) 1) by rw [uIcc_of_le (by norm_num)]; exact hDcont).intervalIntegrable
  have hFTC := intervalIntegral.integral_eq_sub_of_hasDerivAt_of_le (by norm_num : (0:ℝ)≤1) hcont hder hi
  have hF : F 1-F 0=0 := by norm_num [F,criticalFoldedCore,criticalCore]
  rw [hF] at hFTC
  have hprod (d : ℝ) (hd : d∈Ioo (0:ℝ) 1) : foldedEdgeDensity (1/2) d*f d=2*D d := by
    rw [criticalFoldedDensity_exact hd]
    unfold f D criticalFoldedCore criticalCore criticalRadiusRem
    have hz : 0<2-(1-d)^2 := by nlinarith [mul_pos hd.1 (show 0<2-d by linarith [hd.2])]
    have hs : 0<sqrt (2-(1-d)^2) := sqrt_pos.mpr hz
    have hs2 := sq_sqrt hz.le
    have he : 0<2-d := by linarith [hd.2]
    have hnum : 0<1-(1-d)^2 := by nlinarith [mul_pos hd.1 he]
    norm_num
    have hinv : d⁻¹+(2-d)⁻¹=2/(1-(1-d)^2) := by
      field_simp [hd.1.ne',he.ne',hnum.ne']
      ring
    rw [show d⁻¹+((2-d)⁻¹-3-(1-d)^2/(2-(1-d)^2))=
      (d⁻¹+(2-d)⁻¹)-3-(1-d)^2/(2-(1-d)^2) by ring,hinv]
    have hsEq : 2-(1-d)^2=(sqrt (2-(1-d)^2))^2 := hs2.symm
    -- Cancel the common radicand, keeping the square root as an atom.
    generalize hZ : sqrt (2-(1-d)^2) = z at hs hsEq ⊢
    rw [hsEq]
    field_simp [hs.ne',hnum.ne']
    ring
  have hmeas : Measurable f := by unfold f criticalRadiusRem; fun_prop
  have hdmeas : Measurable (foldedEdgeDensity (1/2)) :=
    ((boundedCap_fixed_density_continuous (by norm_num : (1/2:ℝ)<1)
      (subuniformParam_cap (by norm_num) (by norm_num))).measurable.const_mul _).indicator measurableSet_Iio
  have hn (d : ℝ) : 0≤foldedEdgeDensity (1/2) d :=
    (foldedEdge_law (by norm_num : (0:ℝ)<1/2) (by norm_num)).2.nonnegative d
  change (∫ d,f d ∂μ)=0
  dsimp only [μ]
  rw [foldedEdge_law_density (by norm_num) (by norm_num),
    integral_withDensity_eq_integral_toReal_smul hdmeas.ennreal_ofReal (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  -- Retain the integral in toReal-smul form for the indicator rewrite.
  have he : (fun d ↦ (ENNReal.ofReal (foldedEdgeDensity (1/2) d)).toReal • f d) =
      (Ioo (0:ℝ) 1).indicator (fun d ↦ 2*D d) := by
    funext d
    rw [ENNReal.toReal_ofReal (hn d),smul_eq_mul]
    by_cases hd : d∈Ioo (0:ℝ) 1
    · rw [indicator_of_mem hd,hprod d hd]
    · rw [indicator_of_notMem hd,criticalFoldedDensity_off hd,zero_mul]
  -- The endpoint values are irrelevant under volume.
  change (∫ d,(ENNReal.ofReal (foldedEdgeDensity (1/2) d)).toReal • f d)=0
  rw [he,integral_indicator measurableSet_Ioo,←integral_Ioc_eq_integral_Ioo,←intervalIntegral.integral_of_le (by norm_num : (0:ℝ)≤1),
    intervalIntegral.integral_const_mul,hFTC,mul_zero]


theorem criticalRadiusRem_continuous :
    ContinuousOn (fun z : ℝ×ℝ ↦ criticalRadiusRem z.1 z.2) (Icc (3/4:ℝ) (5/4) ×ˢ Icc 0 1) := by
  have hpos (z : ℝ×ℝ) (hz : z∈Icc (3/4:ℝ) (5/4) ×ˢ Icc 0 1) :
      0<z.1+1-z.2 ∧ 0<z.1 ∧ 0<2*z.1^2-(1-z.2)^2 := by
    have h := hz.1
    have h' := hz.2
    refine ⟨by linarith [h.1,h'.2],by linarith [h.1],?_⟩
    have hsq : (1-z.2)^2≤1 := by nlinarith [mul_nonneg h'.1 (show 0≤2-z.2 by linarith [h'.2])]
    have hsq' : (3/4:ℝ)^2≤z.1^2 := sq_le_sq' (by linarith [h.1]) h.1
    nlinarith
  unfold criticalRadiusRem
  exact ((ContinuousOn.inv₀ (by fun_prop) (fun z hz ↦ (hpos z hz).1.ne')).sub
    (ContinuousOn.div (by fun_prop) (by fun_prop) (fun z hz ↦ (hpos z hz).2.1.ne'))).sub
    (ContinuousOn.div (by fun_prop) (by fun_prop) (fun z hz ↦ mul_ne_zero
      (hpos z hz).2.1.ne' (hpos z hz).2.2.ne'))

noncomputable def criticalRadiusRemD (r d : ℝ) :=
    -(r+1-d)⁻¹^2+3/r^2+(1-d)^2*(6*r^2-(1-d)^2)/(r*(2*r^2-(1-d)^2))^2

theorem criticalRadiusRem_deriv {r d : ℝ} (hr : r∈Icc (3/4:ℝ) (5/4)) (hd : d∈Icc (0:ℝ) 1) :
    HasDerivAt (fun r ↦ criticalRadiusRem r d) (criticalRadiusRemD r d) r := by
  have hA : 0<r+1-d := by linarith [hr.1,hd.2]
  have hB : 0<r := by linarith [hr.1]
  have hC : 0<2*r^2-(1-d)^2 := by
    have hsq : (1-d)^2≤1 := by nlinarith [mul_nonneg hd.1 (show 0≤2-d by linarith [hd.2])]
    have hsq' : (3/4:ℝ)^2≤r^2 := sq_le_sq' (by linarith [hr.1]) hr.1
    nlinarith
  have h1 := (((hasDerivAt_id r).add_const 1).sub_const d).inv hA.ne'
  have h2 := (hasDerivAt_const r (3:ℝ)).div (hasDerivAt_id r) hB.ne'
  have h3 := (hasDerivAt_const r ((1-d)^2)).div
    ((hasDerivAt_id r).mul ((((hasDerivAt_id r).pow 2).const_mul 2).sub_const ((1-d)^2)))
    (mul_ne_zero hB.ne' hC.ne')
  convert (h1.sub h2).sub h3 using 1
  · rfl
  · unfold criticalRadiusRemD
    simp only [id_eq,Pi.pow_apply,Pi.mul_apply,Nat.reduceSub,pow_one,Nat.cast_ofNat]
    field_simp [hA.ne',hB.ne',hC.ne']
    ring

theorem criticalRadiusRemD_continuous :
    ContinuousOn (fun z : ℝ×ℝ ↦ criticalRadiusRemD z.1 z.2) (Icc (3/4:ℝ) (5/4) ×ˢ Icc 0 1) := by
  have hpos (z : ℝ×ℝ) (hz : z∈Icc (3/4:ℝ) (5/4) ×ˢ Icc 0 1) :
      0<z.1+1-z.2 ∧ 0<z.1 ∧ 0<2*z.1^2-(1-z.2)^2 := by
    have h := hz.1
    have h' := hz.2
    refine ⟨by linarith [h.1,h'.2],by linarith [h.1],?_⟩
    have hsq : (1-z.2)^2≤1 := by nlinarith [mul_nonneg h'.1 (show 0≤2-z.2 by linarith [h'.2])]
    have hsq' : (3/4:ℝ)^2≤z.1^2 := sq_le_sq' (by linarith [h.1]) h.1
    nlinarith
  unfold criticalRadiusRemD
  exact (((ContinuousOn.inv₀ (by fun_prop) (fun z hz ↦ (hpos z hz).1.ne')).pow 2).neg.add
    (ContinuousOn.div (by fun_prop) (by fun_prop) (fun z hz ↦ pow_ne_zero _ (hpos z hz).2.1.ne'))).add
    (ContinuousOn.div (by fun_prop) (by fun_prop) (fun z hz ↦ pow_ne_zero _
      (mul_ne_zero (hpos z hz).2.1.ne' (hpos z hz).2.2.ne')))

theorem criticalRadiusRem_lipschitz :
    ∃ C≥0,∀ r∈Icc (3/4:ℝ) (5/4),∀ d∈Icc (0:ℝ) 1,
      |criticalRadiusRem r d-criticalRadiusRem 1 d|≤C*|r-1| := by
  obtain ⟨B,hB⟩ := (isCompact_Icc.prod isCompact_Icc).exists_bound_of_continuousOn criticalRadiusRemD_continuous
  let C := max B 0
  refine ⟨C,le_max_right _ _,?_⟩
  intro r hr d hd
  have hbound (a b : ℝ) (ha : a∈Icc (3/4:ℝ) (5/4)) (hb : b∈Icc (3/4:ℝ) (5/4)) (hab : a<b) :
      |criticalRadiusRem b d-criticalRadiusRem a d|≤C*|b-a| := by
    have hcont : ContinuousOn (fun r ↦ criticalRadiusRem r d) (Icc a b) :=
      criticalRadiusRem_continuous.comp (continuous_id.prodMk continuous_const).continuousOn
        (fun x hx ↦ ⟨Icc_subset_Icc ha.1 hb.2 hx,hd⟩)
    have hsub : Ioo a b⊆Icc (3/4:ℝ) (5/4) := Ioo_subset_Icc_self.trans (Icc_subset_Icc ha.1 hb.2)
    obtain ⟨t,ht,he⟩ := exists_deriv_eq_slope (fun r ↦ criticalRadiusRem r d) hab hcont
      (fun r hr ↦ (criticalRadiusRem_deriv (hsub hr) hd).differentiableAt.differentiableWithinAt)
    have hh := (hB (t,d) ⟨hsub ht,hd⟩).trans (le_max_left B (0:ℝ))
    change ‖criticalRadiusRemD t d‖≤C at hh
    rw [←(criticalRadiusRem_deriv (hsub ht) hd).deriv,he,Real.norm_eq_abs,abs_div,abs_of_pos (sub_pos.mpr hab)] at hh
    rw [abs_of_pos (sub_pos.mpr hab)]
    exact (div_le_iff₀ (sub_pos.mpr hab)).mp hh
  have h1 : (1:ℝ)∈Icc (3/4:ℝ) (5/4) := by norm_num
  rcases lt_trichotomy r 1 with h|rfl|h
  · rw [abs_sub_comm,abs_sub_comm r 1]
    exact hbound r 1 hr h1 h
  · simp
  · exact hbound 1 r h1 hr h

theorem criticalRadiusLogScore_deriv {r x : ℝ} (hr : 0<r) (hx : |x-1|<r) :
    HasDerivAt (fun r ↦ criticalRadiusLogScore r x)
      (-4*r*(x-1)^2/(r^2-(x-1)^2)^2+4*r*(x-1)^2/(2*r^2-(x-1)^2)^2) r := by
  have hA : 0<r^2-(x-1)^2 := by
    have h := abs_lt.mp hx
    nlinarith [mul_pos (show 0<r-(x-1) by linarith [h.2]) (show 0<r+(x-1) by linarith [h.1])]
  have hB : 0<2*r^2-(x-1)^2 := by nlinarith
  have h1 := (hasDerivAt_const r (2*(x-1)^2)).div (((hasDerivAt_id r).pow 2).sub_const ((x-1)^2)) hA.ne'
  have h2 := (hasDerivAt_const r ((x-1)^2)).div ((((hasDerivAt_id r).pow 2).const_mul 2).sub_const ((x-1)^2)) hB.ne'
  convert ((hasDerivAt_const r (-1:ℝ)).add h1).sub h2 using 1
  · rfl
  · simp only [id_eq,Pi.pow_apply,Pi.mul_apply,Nat.reduceSub,pow_one,Nat.cast_ofNat]
    ring

theorem criticalRadiusLogScore_strictAnti {x : ℝ} (hx : x≠1) :
    StrictAntiOn (fun r ↦ criticalRadiusLogScore r x) (Ioi |x-1|) := by
  apply strictAntiOn_of_deriv_neg (convex_Ioi _)
  · exact continuousOn_of_forall_continuousAt fun r hr ↦
      (criticalRadiusLogScore_deriv ((abs_nonneg _).trans_lt hr) hr).continuousAt
  · intro r hr
    rw [interior_Ioi] at hr
    have hR : 0<r := (abs_nonneg _).trans_lt hr
    rw [(criticalRadiusLogScore_deriv hR hr).deriv]
    have hA : 0<r^2-(x-1)^2 := by
      have h := abs_lt.mp hr
      nlinarith [mul_pos (show 0<r-(x-1) by linarith [h.2]) (show 0<r+(x-1) by linarith [h.1])]
    have hB : r^2-(x-1)^2<2*r^2-(x-1)^2 := by nlinarith
    have hC := pow_lt_pow_left₀ hB hA.le (by norm_num : (2:ℕ)≠0)
    have hpos : 0<4*r*(x-1)^2 := by positivity [sub_ne_zero.mpr hx]
    have h := div_lt_div_of_pos_left hpos (sq_pos_of_pos hA) hC
    rw [show -4*r*(x-1)^2= -(4*r*(x-1)^2) by ring,neg_div]
    linarith only [h]


open Asymptotics.Endpoint
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem subuniform_support {l : ℝ} (hl : 0<l) (h1 : l<1) :
    ∀ᵐ x ∂law (subuniformParam l), x∈Ioo (0:ℝ) 2 := by
  have h := boundedCap_density_positive_ae h1 (subuniformParam_cap hl h1)
  filter_upwards [h] with x hx
  by_contra hn
  have hzero := boundedCap_density_off_image h1 (subuniformParam_cap hl h1)
    (show x∉physical (subuniformParam l) '' Ioo 0 1 from by rwa [subuniformParam_image hl])
  linarith

theorem nearestEdge_bounds {x : ℝ} (hx : x∈Ioo (0:ℝ) 2) : nearestEdge x∈Icc (0:ℝ) 1 := by
  unfold nearestEdge
  refine ⟨le_min hx.1.le (by linarith [hx.2]),?_⟩
  rcases le_total x 1 with h|h
  · exact (min_le_left _ _).trans h
  · exact (min_le_right _ _).trans (by linarith)

theorem criticalRadius_rem_memLp :
    MemLp (criticalRadiusRem 1) 2 ((law (subuniformParam (1/2))).map nearestEdge) := by
  let := boundedCap_probability (by norm_num : (1/2:ℝ)<1) (subuniformParam_cap (by norm_num) (by norm_num))
  let : IsProbabilityMeasure ((law (subuniformParam (1/2))).map nearestEdge) :=
    (Measure.isProbabilityMeasure_map_iff nearestEdge_measurable.aemeasurable).mpr inferInstance
  have hc : ContinuousOn (criticalRadiusRem 1) (Icc (0:ℝ) 1) :=
    criticalRadiusRem_continuous.comp (continuous_const.prodMk continuous_id).continuousOn
      (fun d hd ↦ ⟨by norm_num,hd⟩)
  obtain ⟨C,hC⟩ := isCompact_Icc.exists_bound_of_continuousOn hc
  have hm : Measurable (criticalRadiusRem 1) := by unfold criticalRadiusRem; fun_prop
  have hs : ∀ᵐ d ∂(law (subuniformParam (1/2))).map nearestEdge,d∈Icc (0:ℝ) 1 := by
    rw [ae_map_iff (p:=fun d : ℝ ↦ d∈Icc (0:ℝ) 1) nearestEdge_measurable.aemeasurable measurableSet_Icc]
    exact (subuniform_support (by norm_num : (0:ℝ)<1/2) (by norm_num)).mono fun x hx ↦ nearestEdge_bounds hx
  exact MemLp.of_bound hm.aestronglyMeasurable C (hs.mono fun d hd ↦ hC d hd)

theorem criticalRadius_center :
    let ν := (law (subuniformParam (1/2))).map nearestEdge
    (∫ d,criticalRadiusRem 1 d ∂ν)= -(∫ d,d⁻¹ ∂ν) := by
  let ν := (law (subuniformParam (1/2))).map nearestEdge
  have he := foldedEdge_law (by norm_num : (0:ℝ)<1/2) (by norm_num)
  have he' : Edge.EdgeLaw ν 2 2 ∧ Edge.EdgeDensity ν 2 2 (foldedEdgeDensity (1/2)) := by
    norm_num at he
    exact he
  let := boundedCap_probability (by norm_num : (1/2:ℝ)<1) (subuniformParam_cap (by norm_num) (by norm_num))
  let : IsProbabilityMeasure ν := (Measure.isProbabilityMeasure_map_iff nearestEdge_measurable.aemeasurable).mpr inferInstance
  have hi := Edge.inverse_moment_integrable he'.1 he'.2 1 (by norm_num)
  simp only [pow_one] at hi
  have h := criticalFolded_mean
  dsimp only at h
  rw [integral_add hi (criticalRadius_rem_memLp.integrable one_le_two)] at h
  linarith

noncomputable def radiusEdgeSample
    (s : IIDSample P (law (subuniformParam (1/2)))) :
    IIDSample P ((law (subuniformParam (1/2))).map nearestEdge) :=
  Threshold.mapSample s nearestEdge nearestEdge_measurable

theorem criticalRadius_sample_support (s : IIDSample P (law (subuniformParam (1/2)))) :
    ∀ᵐ ω ∂P,∀ i,s.obs i ω∈Ioo (0:ℝ) 2 := by
  apply ae_all_iff.mpr
  intro i
  exact ((s.law i).ae_iff (p:=fun x ↦ x∈Ioo (0:ℝ) 2) measurableSet_Ioo.mem).mpr
    (subuniform_support (by norm_num) (by norm_num))

set_option maxHeartbeats 800000 in
theorem criticalRadius_score_limit
    (s : IIDSample P (law (subuniformParam (1/2)))) (v : ℝ) :
    TendstoInDistribution (fun n ω ↦
      (∑ i∈Finset.range n,criticalRadiusLogScore (1+v/criticalRate n) (s.obs i ω)/(1+v/criticalRate n))/
        criticalRate n)
      atTop id (fun _ ↦ P) (gaussianReal (-(2*v)) 2) := by
  let ν := (law (subuniformParam (1/2))).map nearestEdge
  let R := radiusEdgeSample s
  let r := criticalRate
  let a n := 1+v/r n
  let L n ω := (∑ i∈Finset.range n,criticalRadiusLogScore (a n) (s.obs i ω)/a n)/r n
  let Z n ω := Edge.score ν 2 (r n) n (fun i ↦ R.obs i ω) v
  have he := foldedEdge_law (by norm_num : (0:ℝ)<1/2) (by norm_num)
  have he' : Edge.EdgeLaw ν 2 2 ∧ Edge.EdgeDensity ν 2 2 (foldedEdgeDensity (1/2)) := by norm_num at he; exact he
  let := boundedCap_probability (by norm_num : (1/2:ℝ)<1) (subuniformParam_cap (by norm_num) (by norm_num))
  let : IsProbabilityMeasure ν := (Measure.isProbabilityMeasure_map_iff nearestEdge_measurable.aemeasurable).mpr inferInstance
  have hZ : TendstoInDistribution Z atTop id (fun _ ↦ P) (gaussianReal (-(2*v)) 2) := by
    have h := Edge.critical_score he'.1 he'.2 R v
    rw [show (2:ℝ).toNNReal=(2:NNReal) by norm_num] at h
    rw [neg_mul] at h
    exact h
  have hmeas : Measurable (criticalRadiusRem 1) := by unfold criticalRadiusRem; fun_prop
  have hRem := Edge.Gaussian.remainder_sum_negligible R hmeas criticalRadius_rem_memLp
  have hRem' : TendstoInMeasure P (fun n ω ↦
    ((∑ i∈Finset.range n,criticalRadiusRem 1 (R.obs i ω))-
      (n:ℝ)*(∫ d,criticalRadiusRem 1 d ∂ν))/r n) atTop (fun _ ↦ 0) := by
    exact hRem
  obtain ⟨C,hC,hLip⟩ := criticalRadiusRem_lipschitz
  have hra : Tendsto a atTop (𝓝 1) := by
    have h := (criticalRate_atTop.inv_tendsto_atTop.const_mul v).const_add 1
    simpa [a,r,div_eq_mul_inv,Function.comp_def] using h
  have hK : 0 < |v|+1 := by positivity
  have hclear := Edge.Gaussian.critical_clearance he'.1 R (|v|+1) hK
  have hsmall : Tendsto (fun n : ℕ ↦ C*|v| * ((n:ℝ)/(r n)^2)) atTop (𝓝 0) := by
    have h := (Real.tendsto_log_atTop.comp tendsto_natCast_atTop_atTop).inv_tendsto_atTop.const_mul (C*|v|)
    apply (show Tendsto (fun n : ℕ ↦ C*|v| * (Real.log n)⁻¹) atTop (𝓝 0) by
      simpa [Function.comp_def] using h).congr'
    filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    have hn' : (1:ℝ)<n := by exact_mod_cast hn
    have hln := Real.log_pos hn'
    have hn0 : 0<(n:ℝ) := by positivity
    unfold r criticalRate
    rw [Real.sq_sqrt (mul_nonneg hn0.le hln.le)]
    field_simp [hn0.ne',hln.ne']
  apply limit_of_sub_tendstoInMeasure hZ
  · intro n
    unfold criticalRadiusLogScore
    have h i := (s.law i).aemeasurable
    fun_prop
  · rw [tendstoInMeasure_iff_measureReal_norm]
    intro ε hε
    have hrem := (tendstoInMeasure_iff_measureReal_norm.mp hRem') (ε/2) (half_pos hε)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (by simpa using hrem.add hclear) (Eventually.of_forall fun _ ↦ measureReal_nonneg)
    filter_upwards [hsmall.eventually (Iio_mem_nhds (half_pos hε)),
      hra.eventually (Ioo_mem_nhds (show (3/4:ℝ)<1 by norm_num) (show (1:ℝ)<5/4 by norm_num)),
      criticalRate_atTop.eventually (eventually_gt_atTop 0)] with n hn ha hr
    change 0<r n at hr
    change P.real {ω | ε≤‖L n ω-Z n ω-0‖}≤_
    let E := {ω | ε/2≤‖((∑ i∈Finset.range n,criticalRadiusRem 1 (R.obs i ω))-
      (n:ℝ)*(∫ d,criticalRadiusRem 1 d ∂ν))/r n-0‖}
    let F := {ω | ∃ i : Fin n,R.obs i ω≤(|v|+1)/r n}
    have hs : ∀ᵐ ω ∂P,ω∈{ω | ε≤‖L n ω-Z n ω-0‖}→ω∈E∪F := by
      filter_upwards [criticalRadius_sample_support s] with ω hw
      intro heBad
      by_contra hnBad
      have hE : |((∑ i∈Finset.range n,criticalRadiusRem 1 (R.obs i ω))-
        (n:ℝ)*(∫ d,criticalRadiusRem 1 d ∂ν))/r n|<ε/2 := by
        apply lt_of_not_ge
        intro h
        apply hnBad
        left
        change ε/2≤‖_ - (0:ℝ)‖
        rw [sub_zero,Real.norm_eq_abs]
        exact h
      have hF (i : ℕ) (hi : i∈Finset.range n) : (|v|+1)/r n<R.obs i ω :=
        lt_of_not_ge fun hh ↦ hnBad (Or.inr ⟨⟨i,Finset.mem_range.mp hi⟩,hh⟩)
      have habs (i : ℕ) : 1-R.obs i ω=|s.obs i ω-1| := by
        change 1-nearestEdge (s.obs i ω)=_
        unfold nearestEdge
        by_cases h : s.obs i ω≤1
        · rw [min_eq_left (by linarith),abs_of_nonpos (by linarith)]; ring
        · rw [min_eq_right (by linarith),abs_of_pos (by linarith)]; ring
      have hfeas (i : ℕ) (hi : i∈Finset.range n) : |s.obs i ω-1|<a n := by
        have hh := hF i hi
        have hh' : -v/r n < R.obs i ω := by
          exact (div_lt_div_of_pos_right (show -v < |v|+1 by linarith [neg_le_abs v]) hr).trans hh
        rw [←habs]
        dsimp [a]
        rw [neg_div] at hh'
        linarith only [hh']
      have hdecomp : L n ω-Z n ω=
          ((∑ i∈Finset.range n,criticalRadiusRem (a n) (R.obs i ω))-
            (n:ℝ)*(∫ d,criticalRadiusRem 1 d ∂ν))/r n := by
        have h1 : (∑ i∈Finset.range n,criticalRadiusLogScore (a n) (s.obs i ω)/a n)=
            ∑ i∈Finset.range n,((R.obs i ω+a n-1)⁻¹+criticalRadiusRem (a n) (R.obs i ω)) := by
          apply Finset.sum_congr rfl
          intro i hi
          exact criticalRadius_score_decomp (by linarith [ha.1]) (hfeas i hi)
        unfold L Z Edge.score
        rw [h1,Finset.sum_add_distrib,show (2:ℝ)-1=1 by norm_num,one_mul]
        have h2 : (∑ i∈Finset.range n,(R.obs i ω+a n-1)⁻¹)/r n=
            ∑ i∈Finset.range n,(r n*R.obs i ω+v)⁻¹ := by
          rw [Finset.sum_div]
          apply Finset.sum_congr rfl
          intro i hi
          have he : r n*(R.obs i ω+a n-1)=r n*R.obs i ω+v := by
            change r n*(R.obs i ω+(1+v/r n)-1)=r n*R.obs i ω+v
            field_simp [hr.ne']
            ring
          rw [←he,mul_inv]
          ring
        rw [criticalRadius_center,add_div,h2]
        ring
      have hshift : |((∑ i∈Finset.range n,criticalRadiusRem (a n) (R.obs i ω))-
          ∑ i∈Finset.range n,criticalRadiusRem 1 (R.obs i ω))/r n|≤C*|v| * ((n:ℝ)/(r n)^2) := by
        rw [abs_div,abs_of_pos hr,←Finset.sum_sub_distrib]
        apply (div_le_div_of_nonneg_right (Finset.abs_sum_le_sum_abs _ _) hr.le).trans
        have hh : (∑ i∈Finset.range n,|criticalRadiusRem (a n) (R.obs i ω)-criticalRadiusRem 1 (R.obs i ω)|)≤
            ∑ i∈Finset.range n,C*|a n-1| := by
          apply Finset.sum_le_sum
          intro i hi
          exact hLip _ (Ioo_subset_Icc_self ha) _ (nearestEdge_bounds (hw i))
        apply (div_le_div_of_nonneg_right hh hr.le).trans_eq
        simp only [Finset.sum_const,Finset.card_range,nsmul_eq_mul]
        have he : |a n-1|=|v|/r n := by dsimp [a]; rw [add_sub_cancel_left,abs_div,abs_of_pos hr]
        rw [he]
        ring
      have hh := abs_add_le (((∑ i∈Finset.range n,criticalRadiusRem (a n) (R.obs i ω))-
          ∑ i∈Finset.range n,criticalRadiusRem 1 (R.obs i ω))/r n)
        (((∑ i∈Finset.range n,criticalRadiusRem 1 (R.obs i ω))-
          (n:ℝ)*(∫ d,criticalRadiusRem 1 d ∂ν))/r n)
      rw [←add_div,sub_add_sub_cancel] at hh
      rw [sub_zero,Real.norm_eq_abs,hdecomp] at heBad
      linarith
    have hbound := (ENNReal.toReal_mono (measure_ne_top P _) (measure_mono_ae hs)).trans (measureReal_union_le (μ:=P) E F)
    change P.real {ω | ε≤‖L n ω-Z n ω-0‖}≤P.real E+P.real F at hbound
    simpa [E,F,r,Real.norm_eq_abs] using hbound


/-- Actual global one-parameter fitting problem at fixed shape 1/2
and fixed location 1. The radius is twice the reported scale. -/
def CriticalRadiusFits (s : IIDSample P (law (subuniformParam (1/2))))
    (m : EstimatorSequence Ω ℝ) : Prop :=
    ∀ n>0,∀ᵐ ω ∂P,0<m.estimate n ω ∧ ∀ r>0,
      (∏ i : Fin n,density (s.obs i ω) (criticalRadiusParam r))≤
      ∏ i : Fin n,density (s.obs i ω) (criticalRadiusParam (m.estimate n ω))

theorem criticalRadius_fit_root (s : IIDSample P (law (subuniformParam (1/2))))
    (m : EstimatorSequence Ω ℝ) (hm : CriticalRadiusFits s m) {n : ℕ} (hn : 0<n) :
    ∀ᵐ ω ∂P, (∀ i : Fin n,|s.obs i ω-1|<m.estimate n ω) ∧
      (∑ i : Fin n,criticalRadiusLogScore (m.estimate n ω) (s.obs i ω))=0 := by
  filter_upwards [hm n hn,criticalRadius_sample_support s] with ω hfit hw
  let b := m.estimate n ω
  let x : Fin n→ℝ := fun i ↦ s.obs i ω
  have hb : 0<b := hfit.1
  have hpos (r : ℝ) (hr : 0<r) (i : Fin n) (hi : |x i-1|<r) : 0<density (x i) (criticalRadiusParam r) := by
    rw [criticalDensity_exact hr hi]
    apply div_pos _ hr
    apply criticalCore_pos
    rwa [abs_div,abs_of_pos hr,div_lt_one hr]
  have htruth : 0<∏ i : Fin n,density (x i) (criticalRadiusParam 1) :=
    Finset.prod_pos fun i _ ↦ hpos 1 one_pos i (abs_lt.mpr ⟨by linarith [(hw i).1],by linarith [(hw i).2]⟩)
  have hB : 0<∏ i : Fin n,density (x i) (criticalRadiusParam b) :=
    htruth.trans_le (hfit.2 1 one_pos)
  have hfeas (i : Fin n) : |x i-1|<b := by
    by_contra! hi
    have hzero : density (x i) (criticalRadiusParam b)=0 := by
      apply boundedCap_density_off_image (by norm_num : (1/2:ℝ)<1) (criticalRadius_cap hb)
      rw [criticalRadius_image hb]
      intro h
      have ht : |x i-1|<b := abs_lt.mpr ⟨by linarith [h.1],by linarith [h.2]⟩
      exact hi.not_gt ht
    exact hB.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hzero)
  let L (r : ℝ) := ∑ i : Fin n,log (density (x i) (criticalRadiusParam r))
  have hder : HasDerivAt L (∑ i : Fin n,criticalRadiusLogScore b (x i)/b) b :=
    HasDerivAt.fun_sum fun i _ ↦ criticalRadiusLog_deriv hb (hfeas i)
  have hmax : IsLocalMax L b := by
    have hball : ∀ᶠ r in 𝓝 b,∀ i : Fin n,|x i-1|<r := by
      exact eventually_all.mpr fun i ↦ Ioi_mem_nhds (hfeas i)
    filter_upwards [hball,Ioi_mem_nhds hb] with r hr hr0
    unfold L
    rw [←log_prod (fun i _ ↦ (hpos r hr0 i (hr i)).ne'),←log_prod (fun i _ ↦ (hpos b hb i (hfeas i)).ne')]
    exact Real.log_le_log (Finset.prod_pos fun i _ ↦ hpos r hr0 i (hr i)) (hfit.2 r hr0)
  have hz := hmax.hasDerivAt_eq_zero hder
  rw [←Finset.sum_div,div_eq_zero_iff] at hz
  exact ⟨hfeas,hz.resolve_right hb.ne'⟩

/-- Root crossings are exact globally on the positive-likelihood
interval: no a priori rate localization of the fit is required. -/
theorem criticalRadius_root_crossing (s : IIDSample P (law (subuniformParam (1/2))))
    (m : EstimatorSequence Ω ℝ) (hm : CriticalRadiusFits s m) {n : ℕ} (hn : 0<n) (a : ℝ) :
    ∀ᵐ ω ∂P, a<m.estimate n ω ↔
      (¬∀ i : Fin n,|s.obs i ω-1|<a) ∨ 0<∑ i : Fin n,criticalRadiusLogScore a (s.obs i ω) := by
  have hnull : (law (subuniformParam (1/2))) {1}=0 := by
    rw [law,withDensity_apply _ (measurableSet_singleton _)]
    simp
  have hnoc : ∀ᵐ ω ∂P,∀ i,s.obs i ω≠1 := by
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff (p:=fun x ↦ x≠(1:ℝ)) (measurableSet_singleton _).compl.mem).mpr
    exact ae_iff.mpr (by simpa using hnull)
  filter_upwards [criticalRadius_fit_root s m hm hn,hnoc] with ω hroot hw
  let F : Set ℝ := {r | ∀ i : Fin n,|s.obs i ω-1|<r}
  let S (r : ℝ) := ∑ i : Fin n,criticalRadiusLogScore r (s.obs i ω)
  have hanti : StrictAntiOn S F := by
    intro r hr t ht hrt
    unfold S
    apply Finset.sum_lt_sum
    · intro i _
      exact ((criticalRadiusLogScore_strictAnti (hw i)) (hr i) (ht i) hrt).le
    · exact ⟨⟨0,hn⟩,Finset.mem_univ _,criticalRadiusLogScore_strictAnti (hw 0) (hr ⟨0,hn⟩) (ht ⟨0,hn⟩) hrt⟩
  exact Monotone.root_tail (T:=univ) (F:=F) (score:=S)
    (fun r hr t _ hrt i ↦ (hr i).trans_le hrt) hanti hroot.1 hroot.2 (mem_univ a)

/-- Actual held-location, held-shape critical scale estimator.
In normalized half-width coordinates the information is two. -/
theorem criticalRadius_fit_limit (s : IIDSample P (law (subuniformParam (1/2))))
    (m : EstimatorSequence Ω ℝ) (hm : CriticalRadiusFits s m) :
    TendstoInDistribution (fun n ω ↦ criticalRate n*(m.estimate n ω-1))
      atTop id (fun _ ↦ P) (gaussianReal 0 (1/2)) := by
  let r := criticalRate
  let L (v : ℝ) n ω :=
    (∑ i∈Finset.range n,criticalRadiusLogScore (1+v/r n) (s.obs i ω)/(1+v/r n))/r n
  let F (n : ℕ) (v : ℝ) := {ω | ¬∀ i : Fin n,|s.obs i ω-1|<1+v/r n}
  let E (n : ℕ) (v : ℝ) := {ω | 0<L v n ω}
  have hr : ∀ᶠ n in atTop,0<r n := criticalRate_atTop.eventually (eventually_gt_atTop 0)
  apply Monotone.limit_of_crossings m.estimate 1 r (fun n ↦ (m.measurable_estimate n).aemeasurable) hr
    (fun n v ↦ F n v∪E n v) univ dense_univ
  · intro v _
    have ha : Tendsto (fun n ↦ 1+v/r n) atTop (𝓝 1) := by
      simpa [r,div_eq_mul_inv,Function.comp_def] using
        ((criticalRate_atTop.inv_tendsto_atTop.const_mul v).const_add 1)
    filter_upwards [hr,ha.eventually (Ioi_mem_nhds (show (0:ℝ)<1 by norm_num)),
      eventually_gt_atTop (0:ℕ)] with n hn hpos hn0
    filter_upwards [criticalRadius_root_crossing s m hm hn0 (1+v/r n)] with ω hw
    have hp : 0<1+v/r n := hpos
    rw [hw]
    change (_ ∨ 0<L v n ω) ↔ _ ∨ 0<∑ i : Fin n,criticalRadiusLogScore (1+v/r n) (s.obs i ω)
    unfold L
    rw [div_pos_iff_of_pos_right hn,←Finset.sum_div,div_pos_iff_of_pos_right hp,
      Fin.sum_univ_eq_sum_range (fun i : ℕ ↦ criticalRadiusLogScore (1+v/r n) (s.obs i ω)) n]
    rfl
  · intro v _
    have h := criticalRadius_score_limit s v
    let g (x : ℝ) := v+x/2
    have hg : Continuous g := by unfold g; fun_prop
    have hmap : (gaussianReal (-(2*v)) 2).map g=gaussianReal 0 (1/2) := by
      have he : g=(fun x : ℝ ↦ x+v) ∘ (fun x : ℝ ↦ x/2) := by funext x; simp [g]; ring
      rw [he,←Measure.map_map (by fun_prop) (by fun_prop),gaussianReal_map_div_const,gaussianReal_map_add_const]
      congr 1
      · ring
      · apply NNReal.eq
        norm_num
    have H := h.continuous_comp hg
    have H' : TendstoInDistribution (fun n ω ↦ g (L v n ω)) atTop id (fun _ ↦ P)
        (gaussianReal 0 (1/2)) := by
      refine ⟨H.forall_aemeasurable,aemeasurable_id,?_⟩
      simpa only [Measure.map_id,Function.comp_id,hmap,Function.comp_def,id_eq] using H.tendsto
    let := nullSingletonClass_gaussianReal (μ:=0) (show (1/2:NNReal)≠0 by norm_num)
    have hnull : (gaussianReal 0 (1/2)).map id (frontier (Ioi v))=0 := by
      rw [Measure.map_id,frontier_Ioi,measure_singleton]
    have ht := ProbabilityMeasure.tendsto_measure_of_null_frontier_of_tendsto' H'.tendsto hnull
    have ht' := (ENNReal.continuousAt_toReal (measure_ne_top ((gaussianReal 0 (1/2)).map id) (Ioi v))).tendsto.comp ht
    have hE : Tendsto (fun n ↦ P.real (E n v)) atTop (𝓝 ((gaussianReal 0 (1/2)).real (Ioi v))) := by
      have hlim : Tendsto (fun n ↦ ((P.map (fun ω ↦ g (L v n ω))) (Ioi v)).toReal) atTop
        (𝓝 (((gaussianReal 0 (1/2)).map id) (Ioi v)).toReal) := ht'
      rw [Measure.map_id] at hlim
      apply hlim.congr
      intro n
      rw [Measure.map_apply_of_aemeasurable (H'.forall_aemeasurable n) measurableSet_Ioi,measureReal_def]
      congr 2
      ext ω
      change v<v+L v n ω/2 ↔ 0<L v n ω
      rw [lt_add_iff_pos_right,div_pos_iff_of_pos_right (by norm_num)]
    have hF : Tendsto (fun n ↦ P.real (F n v)) atTop (𝓝 0) := by
      let R := radiusEdgeSample s
      let := boundedCap_probability (by norm_num : (1/2:ℝ)<1) (subuniformParam_cap (by norm_num) (by norm_num))
      let : IsProbabilityMeasure ((law (subuniformParam (1/2))).map nearestEdge) :=
        (Measure.isProbabilityMeasure_map_iff nearestEdge_measurable.aemeasurable).mpr inferInstance
      have he := foldedEdge_law (by norm_num : (0:ℝ)<1/2) (by norm_num)
      norm_num at he
      have hc := Edge.Gaussian.critical_clearance he.1 R (|v|+1) (by positivity)
      apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hc
        (Eventually.of_forall fun _ ↦ measureReal_nonneg)
      filter_upwards [hr] with n hn
      apply measureReal_mono
      swap
      · exact measure_ne_top _ _
      intro ω hw
      obtain ⟨i,hi⟩ := not_forall.mp hw
      refine ⟨i,?_⟩
      have heq : R.obs i ω=1-|s.obs i ω-1| := by
        change nearestEdge (s.obs i ω)=_
        unfold nearestEdge
        by_cases h : s.obs i ω≤1
        · rw [min_eq_left (by linarith),abs_of_nonpos (by linarith)]; ring
        · rw [min_eq_right (by linarith),abs_of_pos (by linarith)]; ring
      rw [heq]
      have hi' : 1+v/r n≤|s.obs i ω-1| := le_of_not_gt hi
      have h1 : 1-|s.obs i ω-1|≤ -(v/r n) := by linarith only [hi']
      exact h1.trans (by rw [←neg_div]; exact div_le_div_of_nonneg_right (by linarith [neg_le_abs v]) hn.le)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le hE (by simpa using hF.add hE)
    · intro n; exact measureReal_mono subset_union_right
    · intro n; exact measureReal_union_le _ _


/-- Signed nearest-edge inverse. The sign is positive in the right half. -/
noncomputable def criticalSide (x : ℝ) : ℝ := if x<1 then -1 else if 1<x then 1 else 0

theorem criticalSide_measurable : Measurable criticalSide :=
  Measurable.ite measurableSet_Iio measurable_const (Measurable.ite measurableSet_Ioi measurable_const measurable_const)

theorem criticalSide_reflect (x : ℝ) : criticalSide (2-x)= -criticalSide x := by
  rcases lt_trichotomy x 1 with h|rfl|h
  · unfold criticalSide
    rw [if_neg (by linarith : ¬2-x<1),if_pos (by linarith : 1<2-x),if_pos h]
    ring
  · norm_num [criticalSide]
  · unfold criticalSide
    rw [if_pos (by linarith : 2-x<1),if_neg h.not_gt,if_pos h]

theorem criticalSide_abs_le (x : ℝ) : |criticalSide x|≤1 := by
  unfold criticalSide
  split_ifs <;> norm_num

theorem criticalSide_sq {x : ℝ} (hx : x≠1) : (criticalSide x)^2=1 := by
  rcases lt_or_gt_of_ne hx with h|h
  · simp [criticalSide,h]
  · simp [criticalSide,h,h.not_gt]

theorem nearestEdge_reflect (x : ℝ) : nearestEdge (2-x)=nearestEdge x := by
  unfold nearestEdge
  rw [show 2-(2-x)=x by ring,min_comm]

/-- Centered signed truncated row, with the same asymptotic variance
as the folded inverse sum. -/
noncomputable def criticalSignedRow (n : ℕ) (x : ℝ) :=
    criticalSide x * tailInverse (criticalCutoff n) (nearestEdge x)/(sqrt (log n)*sqrt 2)

theorem criticalSignedRow_measurable (n : ℕ) : Measurable (criticalSignedRow n) := by
  unfold criticalSignedRow
  exact (criticalSide_measurable.mul ((measurable_tailInverse _).comp nearestEdge_measurable)).div_const _

theorem criticalSignedRow_bound (n : ℕ) (x : ℝ) :
    |criticalSignedRow n x|≤(criticalCutoff n)⁻¹/(sqrt (log n)*sqrt 2) := by
  unfold criticalSignedRow
  rw [abs_div,abs_mul,abs_of_nonneg (by positivity : 0≤sqrt (log n)*sqrt 2),
    abs_of_nonneg (tailInverse_bounds (criticalCutoff_pos n) _).1]
  apply div_le_div_of_nonneg_right _ (by positivity)
  exact (mul_le_mul_of_nonneg_right (criticalSide_abs_le x) (tailInverse_bounds (criticalCutoff_pos n) _).1).trans
    (by simpa using (tailInverse_bounds (criticalCutoff_pos n) (nearestEdge x)).2)

theorem criticalSignedRow_mean (n : ℕ) :
    (∫ x,criticalSignedRow n x ∂law (subuniformParam (1/2)))=0 := by
  let μ := law (subuniformParam (1/2))
  have he := integral_map (μ:=μ) (show Measurable (fun x : ℝ ↦ 2-x) by fun_prop).aemeasurable
    (criticalSignedRow_measurable n).aestronglyMeasurable
  rw [subuniform_reflect_law (by norm_num) (by norm_num)] at he
  have h : (fun x ↦ criticalSignedRow n (2-x))=(fun x ↦ -criticalSignedRow n x) := by
    funext x
    simp [criticalSignedRow,criticalSide_reflect,nearestEdge_reflect,neg_mul,neg_div]
  rw [h,integral_neg] at he
  linarith

theorem criticalSignedRow_second :
    Tendsto (fun n ↦ ∫ x,(criticalSignedRow n x)^2 ∂law (subuniformParam (1/2))) atTop (𝓝 1) := by
  let μ := law (subuniformParam (1/2))
  let ν := μ.map nearestEdge
  let := boundedCap_probability (by norm_num : (1/2:ℝ)<1) (subuniformParam_cap (by norm_num) (by norm_num))
  let : IsProbabilityMeasure ν := (Measure.isProbabilityMeasure_map_iff nearestEdge_measurable.aemeasurable).mpr inferInstance
  have he := foldedEdge_law (by norm_num : (0:ℝ)<1/2) (by norm_num)
  have he' : Edge.EdgeLaw ν 2 2 ∧ Edge.EdgeDensity ν 2 2 (foldedEdgeDensity (1/2)) := by norm_num at he; exact he
  have h := (Edge.Gaussian.critical_second_limit he'.1 he'.2).div_const 2
  norm_num at h
  apply h.congr'
  filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
  have hn' : (1:ℝ)<n := by exact_mod_cast hn
  have hlog := (log_pos hn').le
  have hnull : μ {1}=0 := by
    unfold μ law
    rw [withDensity_apply _ (measurableSet_singleton _)]
    simp
  have hne : ∀ᵐ x ∂μ,x≠1 := ae_iff.mpr (by simpa using hnull)
  have hm : Measurable (fun x : ℝ ↦ (tailInverse (criticalCutoff n) x)^2) :=
    (measurable_tailInverse _).pow_const _
  have hm' := integral_map (μ:=μ) nearestEdge_measurable.aemeasurable hm.aestronglyMeasurable
  change (∫ x,(tailInverse (criticalCutoff n) x)^2 ∂ν)=_ at hm'
  rw [hm']
  change (∫ x,(tailInverse (criticalCutoff n) (nearestEdge x))^2 ∂μ)/log n/2=_
  rw [←integral_div,←integral_div]
  apply integral_congr_ae
  filter_upwards [hne] with x hx
  unfold criticalSignedRow
  rw [div_pow,mul_pow,mul_pow,criticalSide_sq hx,one_mul,sq_sqrt hlog,sq_sqrt (by norm_num : (0:ℝ)≤2)]
  ring

/-- The signed singular score at truth, without truncation. -/
theorem criticalSigned_inverse_clt (s : IIDSample P (law (subuniformParam (1/2)))) :
    TendstoInDistribution (fun n ω ↦ (∑ i∈Finset.range n,criticalSide (s.obs i ω) *
        (nearestEdge (s.obs i ω))⁻¹)/criticalRate n)
      atTop id (fun _ ↦ P) (gaussianReal 0 2) := by
  let μ := law (subuniformParam (1/2))
  let ν := μ.map nearestEdge
  let := boundedCap_probability (by norm_num : (1/2:ℝ)<1) (subuniformParam_cap (by norm_num) (by norm_num))
  let : IsProbabilityMeasure ν := (Measure.isProbabilityMeasure_map_iff nearestEdge_measurable.aemeasurable).mpr inferInstance
  let Y n i ω := criticalSignedRow n (s.obs i ω)
  have hLp (n : ℕ) : MemLp (criticalSignedRow n) 2 μ :=
    MemLp.of_bound (criticalSignedRow_measurable n).aestronglyMeasurable _
      (ae_of_all _ fun x ↦ by rw [Real.norm_eq_abs]; exact criticalSignedRow_bound n x)
  have h0 (n : ℕ) : (∫ ω,Y n 0 ω ∂P)=0 :=
    ((s.law 0).integral_comp (criticalSignedRow_measurable n).aestronglyMeasurable).trans (criticalSignedRow_mean n)
  have hv : Tendsto (fun n ↦ ∫ ω,(Y n 0 ω)^2 ∂P) atTop (𝓝 1) :=
    criticalSignedRow_second.congr fun n ↦ ((s.law 0).integral_comp
      ((criticalSignedRow_measurable n).pow_const 2).aestronglyMeasurable).symm
  let K (n : ℕ) := (criticalCutoff n)⁻¹/criticalRate n/sqrt 2
  have hK : Tendsto K atTop (𝓝 0) := by
    simpa [K] using criticalCutoff_normalized_bound.div_const (sqrt 2)
  have hb : ∀ᶠ n in atTop,∀ ω,|Uniform.scale n*Y n 0 ω|≤K n := by
    filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn ω
    have hn' : (1:ℝ)<n := by exact_mod_cast hn
    have hnp : 0<(n:ℝ) := by positivity
    have hlog := log_pos hn'
    have h := criticalSignedRow_bound n (s.obs 0 ω)
    rw [abs_mul,abs_of_nonneg (by unfold Uniform.scale; positivity)]
    apply (mul_le_mul_of_nonneg_left h (by unfold Uniform.scale; positivity)).trans_eq
    unfold Uniform.scale K criticalRate
    rw [sqrt_mul hnp.le]
    ring
  have H := bounded_row_scalar_clt Y
    (fun n ↦ s.independent.comp (fun _ ↦ criticalSignedRow n) (fun _ ↦ criticalSignedRow_measurable n))
    (fun n i ↦ (s.identDistrib i 0).comp (criticalSignedRow_measurable n))
    (fun n ↦ (s.law 0).memLp_comp (hLp n)) h0 hv K hK hb
  let g : ℝ→ℝ := fun x ↦ sqrt 2*x
  have hg : Continuous g := by unfold g; fun_prop
  have hmap : (gaussianReal 0 1).map g=gaussianReal 0 2 := by
    unfold g
    rw [gaussianReal_map_const_mul,mul_zero]
    congr 1
    apply NNReal.eq
    norm_num [sq_sqrt (by norm_num : (0:ℝ)≤2)]
  have H' := H.continuous_comp hg
  have hclt : TendstoInDistribution (fun n ω ↦ g (Uniform.scale n*∑ i∈Finset.range n,Y n i ω))
      atTop id (fun _ ↦ P) (gaussianReal 0 2) := by
    refine ⟨H'.forall_aemeasurable,aemeasurable_id,?_⟩
    simpa only [Measure.map_id,hmap,Function.comp_id,Function.comp_def,id_eq] using H'.tendsto
  apply limit_of_sub_tendstoInMeasure hclt
  · intro n
    exact ((Finset.aemeasurable_fun_sum _ fun i _ ↦ (criticalSide_measurable.comp_aemeasurable (s.law i).aemeasurable).mul
      (nearestEdge_measurable.comp_aemeasurable (s.law i).aemeasurable).inv).div_const _)
  · rw [tendstoInMeasure_iff_measureReal_norm]
    intro ε hε
    have he := foldedEdge_law (by norm_num : (0:ℝ)<1/2) (by norm_num)
    have he' : Edge.EdgeLaw ν 2 2 := by norm_num at he; exact he.1
    let R := radiusEdgeSample s
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (Edge.Gaussian.critical_cutoff_failure he' R)
      (Eventually.of_forall fun _ ↦ measureReal_nonneg)
    filter_upwards [eventually_gt_atTop (1:ℕ)] with n hn
    have hn' : (1:ℝ)<n := by exact_mod_cast hn
    have hnp : 0<(n:ℝ) := by positivity
    have hln := log_pos hn'
    apply measureReal_mono
    swap
    · exact measure_ne_top _ _
    intro ω hw
    by_contra! hh
    have heq (i : ℕ) (hi : i∈Finset.range n) :
        tailInverse (criticalCutoff n) (nearestEdge (s.obs i ω))=(nearestEdge (s.obs i ω))⁻¹ :=
      indicator_of_mem (show nearestEdge (s.obs i ω)∈Ioi (criticalCutoff n) from lt_of_not_ge (fun h ↦ hh ⟨⟨i,Finset.mem_range.mp hi⟩,h⟩)) _
    have H : g (Uniform.scale n*∑ i∈Finset.range n,Y n i ω)=
      (∑ i∈Finset.range n,criticalSide (s.obs i ω)*(nearestEdge (s.obs i ω))⁻¹)/criticalRate n := by
      unfold g Y criticalSignedRow Uniform.scale criticalRate
      rw [←Finset.sum_div,show (∑ i∈Finset.range n,criticalSide (s.obs i ω)*tailInverse (criticalCutoff n) (nearestEdge (s.obs i ω)))=
        ∑ i∈Finset.range n,criticalSide (s.obs i ω)*(nearestEdge (s.obs i ω))⁻¹ from
        Finset.sum_congr rfl fun i hi ↦ by rw [heq i hi],sqrt_mul hnp.le]
      field_simp [(sqrt_pos.mpr hnp).ne',(sqrt_pos.mpr hln).ne',(sqrt_pos.mpr (by norm_num : (0:ℝ)<2)).ne']
    change ε≤‖_ - g (Uniform.scale n*∑ i∈Finset.range n,Y n i ω)-0‖ at hw
    rw [H,sub_self,sub_zero,norm_zero] at hw
    exact hε.not_ge hw

end Asymptotics.TukeyLambdaRegular
end
