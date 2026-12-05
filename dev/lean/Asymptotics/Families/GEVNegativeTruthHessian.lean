module

public import Asymptotics.Families.GEVNegativeHessian
public import Asymptotics.Families.GEVNegativeScore
import all Asymptotics.Families.FrechetScore

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.GEVRegular.Negative
open Frechet
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

/-- The upper extension agrees with the original strict-support log gap
to second order at the truth. -/
theorem truth_majorant_gap_derivatives {p : Param} (hp : p∈domain) {x : ℝ} (hx : p.2.1<x) (h : Param) :
    majorantGap p x p=x-p.2.1 ∧ majorantGapD p x p h= -h.2.1 ∧
      majorantGapDD p x p h=0 := by
  let y := x-p.2.1
  let c := cutoff p x
  have hy : 0<y := sub_pos.mpr hx
  have hc : 0<c := cutoff_pos hp hx
  have hcy : c<y := by
    have H := min_le_left ((x-p.2.1)/2) (p.2.2/4)
    dsimp [c,cutoff,Frechet.cutoff,y]
    linarith
  have hpos : 1<y/c := (lt_div_iff₀ hc).mpr (by simpa using hcy)
  refine ⟨boundedGap_eq hc hcy.le,?_,?_⟩
  · unfold majorantGapD boundedGapD unitFloorD
    rw [ite_eq_right (not_le.mpr (zero_lt_one.trans hpos)),ite_eq_right (not_le.mpr hpos)]
    ring
  · unfold majorantGapDD boundedGapDD unitFloorDD
    rw [ite_eq_right (not_le.mpr (zero_lt_one.trans hpos)),ite_eq_right (not_le.mpr hpos)]
    ring

/-- The integration-by-parts algebra for the actual truth Hessian. -/
theorem truth_hessian_transport {p : Param} (hp : p∈domain) {x : ℝ} (hx : p.2.1<x) (h : Param) :
    let z := standardize p.1 p.2.1 p.2.2 x
    majorantHessianD p x p h =
      velocityPZ p.1 p.2.2 h z+(Real.exp (-z)-1)*velocityP p.1 p.2.2 h z+
        projectedSZ p.1 p.2.2 h z*velocity p.1 p.2.2 h z := by
  dsimp only
  let y := x-p.2.1
  let k := p.1
  let s := p.2.2
  let z := standardize k p.2.1 s x
  have hk : k<0 := by linarith [hp.1]
  have hs : 0<s := hp.2
  have hy : 0<y := sub_pos.mpr hx
  obtain ⟨hg,hD,hDD⟩ := truth_majorant_gap_derivatives hp hx h
  have hl : majorantLogGap p x p=z/k := by
    unfold majorantLogGap
    rw [hg]
    change Real.log y-Real.log s=z/k
    unfold z standardize
    rw [Real.log_div hy.ne' hs.ne']
    field_simp [hk.ne]
  have hlD : majorantLogGapD p x p h= -h.2.1/y-h.2.2/s := by
    unfold majorantLogGapD
    rw [hD,hg]
  have hlDD : majorantLogGapDD p x p h= -(h.2.1/y)^2+(h.2.2/s)^2 := by
    unfold majorantLogGapDD
    rw [hDD,hD,hg]
    ring
  have hq : Real.exp (-(k⁻¹*z))=s/y := by
    unfold z standardize
    rw [show -(k⁻¹*(k*Real.log ((x-p.2.1)/s))) = -Real.log (y/s) by
      dsimp [y]; field_simp [hk.ne]]
    rw [Real.exp_neg,Real.exp_log (div_pos hy hs),inv_div]
  have he : majorantExponent p x p= -z := by
    unfold majorantExponent
    rw [hl]
    change -k*(z/k)=_
    field_simp [hk.ne]
  change majorantHessianD p x p h = velocityPZ k s h z+(Real.exp (-z)-1)*velocityP k s h z+
    projectedSZ k s h z*velocity k s h z
  unfold majorantHessianD majorantExponentD majorantExponentDD
  rw [hl,hlD,hlDD,he]
  unfold velocityPZ velocityP projectedSZ velocityZZ velocityZ velocity
  rw [hq]
  change -(h.1/k)^2+(h.2.2/s)^2-2*h.1*(-h.2.1/y-h.2.2/s)-
    (1+k)*(-(h.2.1/y)^2+(h.2.2/s)^2)-
    Real.exp (-z)*(-2*h.1*(-h.2.1/y-h.2.2/s)-k*(-(h.2.1/y)^2+(h.2.2/s)^2)+
      (-h.1*(z/k)-k*(-h.2.1/y-h.2.2/s))^2)=_
  field_simp [hk.ne,hs.ne',hy.ne']
  ring

theorem truth_majorant_score {p : Param} (hp : p∈domain) {x : ℝ} (hx : p.2.1<x) (h : Param) :
    majorantScoreD p x p h=projectedS p.1 p.2.2 h (standardize p.1 p.2.1 p.2.2 x) := by
  let y := x-p.2.1
  let k := p.1
  let s := p.2.2
  let z := standardize k p.2.1 s x
  have hk : k<0 := by linarith [hp.1]
  have hs : 0<s := hp.2
  have hy : 0<y := sub_pos.mpr hx
  obtain ⟨hg,hD,hDD⟩ := truth_majorant_gap_derivatives hp hx h
  have hl : majorantLogGap p x p=z/k := by
    unfold majorantLogGap
    rw [hg]
    change Real.log y-Real.log s=z/k
    unfold z standardize
    rw [Real.log_div hy.ne' hs.ne']
    field_simp [hk.ne]
  have hlD : majorantLogGapD p x p h= -h.2.1/y-h.2.2/s := by
    unfold majorantLogGapD
    rw [hD,hg]
  have hq : Real.exp (-(k⁻¹*z))=s/y := by
    unfold z standardize
    rw [show -(k⁻¹*(k*Real.log ((x-p.2.1)/s))) = -Real.log (y/s) by
      dsimp [y]; field_simp [hk.ne]]
    rw [Real.exp_neg,Real.exp_log (div_pos hy hs),inv_div]
  have he : majorantExponent p x p= -z := by
    unfold majorantExponent
    rw [hl]
    change -k*(z/k)=_
    field_simp [hk.ne]
  change majorantScoreD p x p h=projectedS k s h z
  unfold majorantScoreD majorantExponentD
  rw [hl,hlD,he]
  unfold projectedS velocityZ velocity
  rw [hq]
  change h.1/k-h.2.2/s-h.1*(z/k)-(1+k)*(-h.2.1/y-h.2.2/s)-
    Real.exp (-z)*(-h.1*(z/k)-k*(-h.2.1/y-h.2.2/s))=_
  field_simp [hk.ne,hs.ne',hy.ne']
  ring


/-- The negative shape standardized observation is again maximum Gumbel. -/
theorem standardize_distance_law {a k : ℝ} (ha : 0<a) (hk : k< -2) :
    (Endpoint.GEV.distanceLaw a (-k)).map (standardize k 0 a)=standardLaw := by
  have hα : 1< -k := by linarith
  rw [← Endpoint.GEV.latent_map_eq ha hα,
    Measure.map_map (measurable_standardize _ _ _) (show Measurable (fun x : ℝ ↦ Real.exp (-x)) from by fun_prop)]
  have he : standardize k 0 a ∘ (fun x : ℝ ↦ Real.exp (-x)) =
      fun z ↦ (z-(Endpoint.GEV.latentTruth a (-k)) 0)/(Endpoint.GEV.latentTruth a (-k)) 1 := by
    funext z
    rw [Endpoint.GEV.latentTruth_eq ha hα]
    simp only [Function.comp_apply,standardize,sub_zero,Matrix.cons_val_zero,Matrix.cons_val_one,
      Matrix.head_cons,Matrix.tail_cons,div_inv_eq_mul]
    rw [Real.log_div (Real.exp_pos _).ne' ha.ne',Real.log_exp]
    ring
  rw [he]
  exact locScale_standardized_law (Endpoint.GEV.latentTruth_mem ha hα)

@[expose] noncomputable def distanceScore (k a x : ℝ) : V :=
  standardScore k a (standardize k 0 a x)

theorem distance_scoreMoments {k a : ℝ} (hk : k< -2) (ha : 0<a) :
    ScoreMoments (Endpoint.GEV.distanceLaw a (-k)) (distanceScore k a) (information k a) := by
  have H := negative_scoreMoments hk ha
  have hL : HasLaw (standardize k 0 a) standardLaw (Endpoint.GEV.distanceLaw a (-k)) :=
    ⟨(measurable_standardize _ _ _).aemeasurable,standardize_distance_law ha hk⟩
  refine ⟨H.posDef,H.measurable_score.comp (measurable_standardize _ _ _),
    fun t ↦ hL.memLp_comp (H.square_integrable t),?_,?_⟩
  · intro t
    exact (hL.integral_comp (H.square_integrable t).aestronglyMeasurable).trans (H.centered t)
  · intro t
    let F (z : ℝ) := ⟪standardScore k a z,t⟫_ℝ
    have hF : Measurable F := ((continuous_standardScore k a).inner continuous_const).measurable
    have hFm : AEMeasurable (F ∘ standardize k 0 a) (Endpoint.GEV.distanceLaw a (-k)) :=
      hF.comp_aemeasurable hL.aemeasurable
    change Var[fun x ↦ F (standardize k 0 a x);Endpoint.GEV.distanceLaw a (-k)]=_
    have hFm' : AEMeasurable (fun x ↦ F (standardize k 0 a x)) (Endpoint.GEV.distanceLaw a (-k)) := hFm
    rw [← covariance_self hFm',hL.covariance_fun_comp hF.aemeasurable hF.aemeasurable,
      covariance_self hF.aemeasurable]
    exact H.variance t

theorem majorant_mean_hessian {k a : ℝ} (hk : k< -2) (ha : 0<a) (h : Param) :
    (∫ x,majorantHessianD (k,0,a) x (k,0,a) h ∂Endpoint.GEV.distanceLaw a (-k)) =
      -⟪op (information k a) (!₂[h.1,h.2.1,h.2.2] : V),
        (!₂[h.1,h.2.1,h.2.2] : V)⟫_ℝ := by
  let p : Param := (k,0,a)
  have hp : p∈domain := ⟨hk,ha⟩
  let v : V := !₂[h.1,h.2.1,h.2.2]
  let z := standardize k 0 a
  have hL : HasLaw z standardLaw (Endpoint.GEV.distanceLaw a (-k)) :=
    ⟨(measurable_standardize _ _ _).aemeasurable,standardize_distance_law ha hk⟩
  have he : (∫ x,majorantHessianD p x p h ∂Endpoint.GEV.distanceLaw a (-k))=
      ∫ x,transportedH k a h (z x) ∂Endpoint.GEV.distanceLaw a (-k) := by
    apply integral_congr_ae
    filter_upwards [(Endpoint.GEV.edgeLaw ha (show 0< -k by linarith)).distance_pos] with x hx
    exact truth_hessian_transport hp hx h
  change (∫ x,majorantHessianD p x p h ∂Endpoint.GEV.distanceLaw a (-k))=_
  rw [he]
  change (∫ x,(transportedH k a h ∘ z) x ∂Endpoint.GEV.distanceLaw a (-k))=_
  rw [hL.integral_comp (expPoly_continuous (neg_transportedH_poly (s:=a) (show k<0 by linarith) h)).aestronglyMeasurable,
    negative_transported_information_identity hk]
  simp_rw [score_projection_eq]
  have hv := score_variance (s:=a) hk v
  rw [variance_eq_integral (score_projection_memLp hk v).aemeasurable,score_projection_mean hk v] at hv
  simp only [sub_zero] at hv
  change -(∫ z,⟪standardScore k a z,v⟫_ℝ^2 ∂standardLaw)=_
  rw [hv]

end Asymptotics.GEVRegular.Negative
end
