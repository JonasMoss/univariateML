module

public import Asymptotics.Families.TukeyLambdaInformation
public import Asymptotics.Families.RelativeScoreHeld
public import Asymptotics.Families.FrechetMajorantComparison
import all Asymptotics.Families.FiniteNear

set_option linter.style.header false

/-! # Whole-domain Tukey-lambda exact and near-MLE limits -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.TukeyLambdaRegular

open Frechet (ExtendedMaximizes ExtendedNearMaximizes coe_sum_ereal)

def parameter (p : V) (hp : p∈domain) : InteriorPoint V := ⟨domain,domain_open,p,hp⟩

noncomputable def relativeLikelihood {p : V} (hp : p∈domain) :
    RelativeScoreLLN.LocalData (law p) (parameter p hp) logDensity gradient (fun x ↦ hessian x p) := by
  classical
  apply Classical.choice
  obtain ⟨r,hr,hball,C,B,hC,hB,hD,hE,hL⟩ := joint_envelopes hp
  refine ⟨{
    radius := r
    radius_pos := hr
    ball_subset := hball
    deriv_log := fun x q hq ↦ log_deriv (hball hq) x
    continuous_score := fun x q hq ↦ (gradient_analytic (hball hq) x).continuousAt.continuousWithinAt
    measurable_score := fun q hq ↦ gradient_measurable (hball hq)
    measurable_hessian := hessian_measurable hp
    integrable_hessian := hessian_integrable hp
    deriv_score_ae := ae_of_all _ fun x ↦ gradient_deriv hp x
    envelope := fun x ↦ B*StudentSmallDf.weight (1/8:ℝ) x
    integrable_envelope := (weight_integrable hp (b:=1/8) (by norm_num)).const_mul B
    bound := ?_ }⟩
  filter_upwards [] with x
  intro q hq
  exact Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le
    (fun u hu ↦ (gradient_deriv (hball hu) x).hasFDerivWithinAt)
    (fun u hu ↦ hL x u hu) (convex_closedBall p r)
    (Metric.mem_closedBall_self hr.le) hq

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

theorem slice_consistent_near {p : V} (hp : p∈domain) (s : IIDSample P (law p))
    (A : F →L[ℝ] V) (ha : Isometry A)
    (t : F) (m : EstimatorSequence Ω F)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : ExtendedNearMaximizes s (fun x z ↦ logE x (Held.chart A p t z))
      (Held.chart A p t ⁻¹' fitDomain) m slack) :
    Consistent P m.estimate t := by
  let f := Held.chart A p t
  let D := f ⁻¹' fitDomain
  let C := extendedMeanGap s (fun x ↦ logDensity x p) (fun x z ↦ logE x (f z))
  have hf : Isometry f := Held.chart_isometry A ha p t
  have hft : f t=p := by simp [f,Held.chart]
  apply consistent_of_positive_excludes m (K:=D) (C:=C) (domain:=D)
    (slack:=slack) ?_ ?_ hs ?_
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    obtain ⟨δ,hδ,G,hG,h⟩ := excludes_outside_ball hp s hε
    refine ⟨δ,hδ,G,hG,?_⟩
    intro n w hw z hz
    exact h n w hw (f z) ⟨hz.1,by
      rw [Metric.mem_ball,← hft,hf.dist_eq]
      exact not_lt_of_ge hz.2⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    apply measure_mono
    intro w hw hfit
    apply hw
    have ht : t∈D := by change f t∈fitDomain; rw [hft]; exact truth_fit hp
    have hcomp := hfit.2 t ht
    change (∑ i∈Finset.range n,logE (s.obs i w) (f t))≤_ at hcomp
    rw [hft] at hcomp
    have he : (∑ i∈Finset.range n,logE (s.obs i w) p)=
        ((∑ i∈Finset.range n,logDensity (s.obs i w) p):ℝ) := by
      rw [coe_sum_ereal]
      apply Finset.sum_congr rfl
      intro i hi
      exact logE_eq hp _
    rw [he] at hcomp
    refine ⟨hfit.1,?_⟩
    apply extendedMeanGap_le_of_competitive s hn (hs0 n w)
    apply hcomp.trans
    apply add_le_add_right
    apply EReal.coe_le_coe_iff.mpr
    have hnR : (1:ℝ)≤n := by exact_mod_cast hn
    nlinarith [mul_nonneg (sub_nonneg.mpr hnR) (hs0 n w)]

theorem slice_finite_near {p : V} (hp : p∈domain) (s : IIDSample P (law p))
    (A : F →L[ℝ] V) (ha : Isometry A) (t : F) (m : EstimatorSequence Ω F)
    (slack : ℕ → Ω → ℝ) (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : ExtendedNearMaximizes s (fun x z ↦ logE x (Held.chart A p t z))
      (Held.chart A p t ⁻¹' fitDomain) m slack)
    (hcons : Consistent P m.estimate t) :
    FiniteNear.NearMaximizes s (fun x z ↦ logDensity x (Held.chart A p t z))
      (Held.chart A p t ⁻¹' domain) m := by
  let f := Held.chart A p t
  have hf : Isometry f := Held.chart_isometry A ha p t
  have hft : f t=p := by simp [f,Held.chart]
  have ht : t∈f ⁻¹' domain := by change f t∈domain; rwa [hft]
  have hopen : IsOpen (f ⁻¹' domain) := domain_open.preimage hf.continuous
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (hopen.mem_nhds ht)
  intro ε hε
  have hc := (tendstoInMeasure_iff_dist.mp hcons) r hr
  have hsl := (tendstoInMeasure_iff_norm.mp hs) ε hε
  have hsum := (hm.add hc).add hsl
  have hz : Tendsto
      (fun n ↦ P {w | ¬(m.estimate n w∈f ⁻¹' fitDomain ∧ ∀ q∈f ⁻¹' fitDomain,
        (∑ i∈Finset.range n,logE (s.obs i w) (f q))≤
          (∑ i∈Finset.range n,logE (s.obs i w) (f (m.estimate n w)))+(slack n w:EReal))}+
        P {w | r≤dist (m.estimate n w) t}+P {w | ε≤‖slack n w-0‖}) atTop (𝓝 0) := by
    simpa only [zero_add,Pi.zero_apply] using hsum
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hz
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  let B : Set Ω := {w | ¬(m.estimate n w∈f ⁻¹' fitDomain ∧ ∀ q∈f ⁻¹' fitDomain,
    (∑ i∈Finset.range n,logE (s.obs i w) (f q))≤
      (∑ i∈Finset.range n,logE (s.obs i w) (f (m.estimate n w)))+(slack n w:EReal))}
  let C : Set Ω := {w | r≤dist (m.estimate n w) t}
  let D : Set Ω := {w | ε≤‖slack n w-0‖}
  have hsub : {w | ¬ (m.estimate n w∈f ⁻¹' domain ∧
    ∀ q∈f ⁻¹' domain,sampleLogLikelihood s (fun x z ↦ logDensity x (f z)) n w q≤
      sampleLogLikelihood s (fun x z ↦ logDensity x (f z)) n w (m.estimate n w)+ε)}⊆(B∪C)∪D := by
    intro w hw
    by_contra hbad
    have hfit : m.estimate n w∈f ⁻¹' fitDomain ∧ ∀ q∈f ⁻¹' fitDomain,
      (∑ i∈Finset.range n,logE (s.obs i w) (f q))≤
        (∑ i∈Finset.range n,logE (s.obs i w) (f (m.estimate n w)))+(slack n w:EReal) :=
      not_not.mp fun h ↦ hbad (Or.inl (Or.inl h))
    have hnear : dist (m.estimate n w) t<r := lt_of_not_ge fun h ↦ hbad (Or.inl (Or.inr h))
    have hsmall : ‖slack n w-0‖<ε := lt_of_not_ge fun h ↦ hbad (Or.inr h)
    have hmd : f (m.estimate n w)∈domain := hball (Metric.mem_ball.mpr hnear)
    apply hw
    refine ⟨hmd,fun q hq ↦ ?_⟩
    have hh := hfit.2 q (truth_fit hq)
    simp_rw [logE_eq hq,logE_eq hmd,← coe_sum_ereal,← EReal.coe_add,EReal.coe_le_coe_iff] at hh
    have hs' : slack n w≤ε := by
      rw [sub_zero,Real.norm_eq_abs] at hsmall
      exact (le_abs_self _).trans hsmall.le
    unfold sampleLogLikelihood
    linarith only [hh,hs']
  calc
    _ ≤ P ((B∪C)∪D) := measure_mono hsub
    _ ≤ P (B∪C)+P D := measure_union_le _ _
    _ ≤ P B+P C+P D := add_le_add (measure_union_le _ _) le_rfl

theorem slice_near_mle_limit {p : V} (hp : p∈domain) (s : IIDSample P (law p))
    (A : F →L[ℝ] V) (ha : Isometry A) (t : F) (m : EstimatorSequence Ω F)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : ExtendedNearMaximizes s (fun x z ↦ logE x (Held.chart A p t z))
      (Held.chart A p t ⁻¹' fitDomain) m slack) :
    Consistent P m.estimate t ∧ Efficient P m.estimate t (Held.information A (information p)) := by
  letI := probability hp
  have hcons := slice_consistent_near hp s A ha t m slack hs0 hs hm
  have hfit := slice_finite_near hp s A ha t m slack hs hm hcons
  let H := relativeLikelihood hp
  let H' := Held.relative_restrict H A ha t
  have hS := Held.scoreMoments_restrict (scoreMoments hp) A ha.injective
  let J := Held.matrixEquiv hS.posDef
  have hJ := Held.matrixEquiv_operator hS.posDef
  have hmean : (∫ x,Held.compress A (hessian x p) ∂law p)=-(J : F →L[ℝ] F) := by
    rw [hJ]
    exact Held.relative_mean_hessian_restrict H A (mean_hessian hp)
  have hinner (v w : F) : ⟪J v,w⟫_ℝ=⟪op (information p) (A v),A w⟫_ℝ := by
    change ⟪(J : F →L[ℝ] F) v,w⟫_ℝ=_
    rw [hJ,Held.information_operator,ContinuousLinearMap.comp_apply,ContinuousLinearMap.adjoint_inner_left]
    rfl
  exact (H'.efficient_near_mle_limit J hmean
    (by intro v w; rw [hinner,hinner]; exact information_symmetric hp _ _)
    (by intro v hv; rw [hinner]; exact information_positive hp _ (fun h ↦ hv (ha.injective (h.trans (map_zero A).symm))))
    s m (Held.information A (information p)) hS hJ hcons hfit).2

end Asymptotics.TukeyLambdaRegular
