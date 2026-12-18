module
public import Asymptotics.Families.GedFixedShapeTail
public import Asymptotics.Families.SgedFixedShapeConsistency
public import Asymptotics.Reparam.Delta
import all Asymptotics.Chaining.Shell
import all Asymptotics.Families.GedSubunitMoments
import all Asymptotics.Families.GedCuspL2

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real Asymptotics.Chaining
open scoped ENNReal NNReal Matrix
namespace Asymptotics.GedSubunit
local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

noncomputable def jointWidth (p : Parameter) (u : V) := p.2.1*(u 1)^(-1/p.2.2)
noncomputable def jointChart (p : Parameter) (u : V) : SgedKernel.Parameter :=
  (p.2.2,u 0,jointWidth p u,jointWidth p u)
noncomputable def jointReport (p : Parameter) (q : SgedKernel.Parameter) : V :=
  WithLp.toLp 2 ![q.2.1,(p.2.1/q.2.2.1)^p.2.2]

theorem jointTruth_mem (p : Parameter) : jointTruth p∈jointDomain := by
  change (0:ℝ)<1
  norm_num

theorem jointWidth_pos {p : Parameter} (hp : p∈domain) {u : V} (hu : u∈jointDomain) :
    0<jointWidth p u := mul_pos hp.1 (rpow_pos_of_pos hu _)

theorem jointChart_mem {p : Parameter} (hp : p∈domain) {u : V} (hu : u∈jointDomain) :
    jointChart p u∈SgedSubunit.domain := ⟨hp.2,jointWidth_pos hp hu,jointWidth_pos hp hu⟩

theorem jointChart_truth (p : Parameter) :
    jointChart p (jointTruth p)=(p.2.2,p.1,p.2.1,p.2.1) := by
  simp [jointChart,jointWidth,jointTruth]

theorem jointReport_chart {p : Parameter} (hp : p∈domain) {u : V} (hu : u∈jointDomain) :
    jointReport p (jointChart p u)=u := by
  have ha : 0<u 1 := hu
  ext i
  fin_cases i
  · rfl
  · change (p.2.1/(p.2.1*(u 1)^(-1/p.2.2)))^p.2.2=u 1
    rw [show p.2.1/(p.2.1*(u 1)^(-1/p.2.2))=((u 1)^(-1/p.2.2))⁻¹ by
      field_simp [hp.1.ne', (rpow_pos_of_pos ha _).ne']]
    rw [← rpow_neg ha.le,← rpow_mul ha.le]
    have he : -(-1/p.2.2)*p.2.2=1 := by field_simp [hp.2.ne']
    rw [he,rpow_one]

theorem jointCriterion_eq {p : Parameter} (hp : p∈domain) {u : V} (hu : u∈jointDomain) (x : ℝ) :
    jointCriterion p x u=SgedKernel.logDensity x (jointChart p u) := by
  have ha : 0<u 1 := hu
  have hw := hp.1
  have hv := hp.2
  have hg := Gamma_pos_of_pos (show 0<1+1/p.2.2 by positivity)
  have hs := jointWidth_pos hp hu
  have hpow : (|x-u 0|/jointWidth p u)^p.2.2=u 1*powerLoss (u 0,p.2.1,p.2.2) x := by
    unfold powerLoss jointWidth
    change (|x-u 0|/(p.2.1*(u 1)^(-1/p.2.2)))^p.2.2=_
    rw [show |x-u 0|/(p.2.1*(u 1)^(-1/p.2.2))=
      (|x-u 0|/p.2.1)*((u 1)^(-1/p.2.2))⁻¹ by ring,
      mul_rpow (div_nonneg (abs_nonneg _) hw.le) (inv_nonneg.mpr (rpow_nonneg ha.le _)),
      ← rpow_neg ha.le,← rpow_mul ha.le]
    rw [show -(-1/p.2.2)*p.2.2=1 by field_simp [hv.ne'],rpow_one]
    ring
  have hloss : SgedKernel.loss x (jointChart p u)=(|x-u 0|/jointWidth p u)^p.2.2 := by
    rcases le_total x (u 0) with h|h
    · rw [SgedSubunit.loss_left (jointChart_mem hp hu) h]
      simp [jointChart,abs_of_nonpos (sub_nonpos.mpr h),neg_sub]
    · rw [SgedSubunit.loss_right (jointChart_mem hp hu) h]
      simp [jointChart,abs_of_nonneg (sub_nonneg.mpr h)]
  unfold jointCriterion SgedKernel.logDensity
  rw [hloss,hpow]
  change -log (2*p.2.1*Gamma (1+1/p.2.2))+log (u 1)/p.2.2-u 1*powerLoss (u 0,p.2.1,p.2.2) x =
    -log (jointWidth p u+jointWidth p u)-log (Gamma (1+1/p.2.2))-u 1*powerLoss (u 0,p.2.1,p.2.2) x
  rw [← two_mul,log_mul (by norm_num) hs.ne',log_mul (mul_pos (by norm_num) hw).ne' hg.ne',
    log_mul (by norm_num) hw.ne']
  unfold jointWidth
  rw [log_mul hw.ne' (rpow_pos_of_pos ha _).ne',log_rpow ha]
  ring

theorem joint_truth_criterion (p : Parameter) (x : ℝ) :
    jointCriterion p x (jointTruth p)=logDensity x p := by
  unfold jointCriterion jointTruth powerLoss GedSubunit.logDensity Ged.logDensity
  simp

theorem joint_law_eq {p : Parameter} (hp : p∈domain) :
    law p=SgedKernel.law (jointChart p (jointTruth p)) := by
  unfold law Ged.law SgedKernel.law Ged.density SgedKernel.density
  congr 1
  funext x
  rw [← jointCriterion_eq hp (jointTruth_mem p),
    joint_truth_criterion]

theorem jointChart_measurable (p : Parameter) : Measurable (jointChart p) := by
  unfold jointChart jointWidth
  fun_prop

theorem jointReport_continuousAt {p : Parameter} (hp : p∈domain) :
    ContinuousAt (jointReport p) (jointChart p (jointTruth p)) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).continuousAt.comp
  apply continuousAt_pi.mpr
  intro i
  fin_cases i
  · exact (continuous_fst.comp continuous_snd).continuousAt
  · have hc : ContinuousAt (fun q : SgedKernel.Parameter ↦ q.2.2.1) (jointChart p (jointTruth p)) :=
      (continuous_fst.comp (continuous_snd.comp continuous_snd)).continuousAt
    exact (continuousAt_const.div hc (jointWidth_pos hp (jointTruth_mem p)).ne').rpow_const (Or.inr hp.2.le)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem joint_consistent {p : Parameter} (hp : p∈domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (jointCriterion p) jointDomain m) :
    Consistent P m.estimate (jointTruth p) := by
  let s : IIDSample P (SgedKernel.law (jointChart p (jointTruth p))) :=
    ⟨sample.obs,sample.independent,fun i ↦ joint_law_eq hp ▸ sample.law i⟩
  let mq : EstimatorSequence Ω SgedKernel.Parameter :=
    ⟨fun n ↦ jointChart p ∘ m.estimate n,fun n ↦ (jointChart_measurable p).comp (m.measurable_estimate n)⟩
  let D := jointChart p '' jointDomain
  have hD : D⊆SgedSubunit.fixedDomain (jointChart p (jointTruth p)).1 := by
    rintro q ⟨u,hu,rfl⟩
    exact ⟨jointChart_mem hp hu,rfl⟩
  have hpD : jointChart p (jointTruth p)∈D := ⟨_,jointTruth_mem p,rfl⟩
  have hmax : MaximizesInProbability s SgedKernel.logDensity D mq := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro w hbad hgood
    apply hbad
    refine ⟨⟨_,hgood.1,rfl⟩,?_⟩
    rintro q ⟨u,hu,rfl⟩
    have h := hgood.2 hu
    change sampleLogLikelihood sample (jointCriterion p) n w u≤
      sampleLogLikelihood sample (jointCriterion p) n w (m.estimate n w) at h
    have he (v : V) (hv : v∈jointDomain) :
        sampleLogLikelihood sample (jointCriterion p) n w v =
        sampleLogLikelihood s SgedKernel.logDensity n w (jointChart p v) :=
      Finset.sum_congr rfl fun i _ ↦ jointCriterion_eq hp hv _
    rw [he _ hu,he _ hgood.1] at h
    exact h
  have hc := SgedSubunit.fixed_consistent (jointChart_mem hp (jointTruth_mem p)) s hD hpD mq hmax
  have hr := consistent_map hc (jointReport_continuousAt hp)
  have htruth := jointReport_chart hp (jointTruth_mem p)
  -- The inverse is valid on the fitted event. Values outside the domain have vanishing probability.
  have hbad : Tendsto (fun n ↦ P {w | m.estimate n w∉jointDomain}) atTop (𝓝 0) :=
    tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun n ↦ measure_mono (by intro w hw hfit;exact hw hfit.1))
  rw [tendstoInMeasure_iff_dist] at hr
  rw [Consistent,tendstoInMeasure_iff_dist]
  intro ε hε
  have h := (hr ε hε).add hbad
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (by simpa using h)
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply (measure_mono (s := {w | ε≤dist (m.estimate n w) (jointTruth p)})
    (t := {w | ε≤dist (jointReport p (mq.estimate n w)) (jointReport p (jointChart p (jointTruth p)))}∪
      {w | m.estimate n w∉jointDomain}) ?_).trans (measure_union_le _ _)
  intro w hw
  by_cases hfit : m.estimate n w∈jointDomain
  · left
    change ε≤dist (jointReport p (jointChart p (m.estimate n w))) (jointReport p (jointChart p (jointTruth p)))
    rwa [jointReport_chart hp hfit,htruth]
  · exact Or.inr hfit

theorem joint_rate_mle_limit {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) (hv1 : p.2.2≤1)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (jointCriterion p) jointDomain m) :
    Consistent P m.estimate (jointTruth p) ∧ Efficient P m.estimate (jointTruth p) (jointInfo p) := by
  let := law_isProbabilityMeasure hp
  let θ : InteriorPoint V := ⟨jointDomain,isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1),
    jointTruth p,jointTruth_mem p⟩
  have hball : Metric.closedBall θ.truth (1/2:ℝ)⊆θ.domain := by
    intro q hq
    have h := (PiLp.norm_apply_le (q-jointTruth p) 1).trans (by simpa [Metric.mem_closedBall,dist_eq_norm,θ] using hq)
    change 0<q 1
    rw [Real.norm_eq_abs,PiLp.sub_apply] at h
    rw [show jointTruth p 1=(1:ℝ) from rfl] at h
    have hh := (abs_le.mp h).1
    norm_num at hh
    linarith
  let moments := jointScore_moments hp hv
  let I := jointInfo p
  have hunit := (Matrix.isUnit_iff_isUnit_det I).mp moments.posDef.isUnit
  have hmid (x : V) : op I (op I⁻¹ x)=x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv _ hunit,map_one]
    rfl
  have hleft (x : V) : op I⁻¹ (op I x)=x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.nonsing_inv_mul _ hunit,map_one]
    rfl
  let J : V ≃L[ℝ] V := ContinuousLinearEquiv.equivOfInverse (op I) (op I⁻¹) hleft hmid
  have hsym (x y : V) : ⟪J x,y⟫=⟪J y,x⟫ :=
    (information_inner_comm moments.posDef.isHermitian x y).trans (real_inner_comm _ _)
  have hpos (x : V) (hx : x≠0) : 0<⟪J x,x⟫ := by
    have hne : x.ofLp≠0 := fun h ↦ hx (by simpa using congrArg (WithLp.toLp 2) h)
    have hh := moments.posDef.dotProduct_mulVec_pos hne
    change 0<⟪op I x,x⟫
    rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
    exact hh
  have hLp : MemLp (jointScore p) 2 (law p) := by
    apply memLp_piLp_iff.mpr
    intro i
    fin_cases i
    · exact location_score_memLp hp hv
    · exact rateScore_memLp hp
  let H : PeelingLocalLikelihood (law p) θ (jointCriterion p) (jointScore p) J :=
    ⟨1/2,by norm_num,hball,moments.measurable_score,hLp,moments.centered,
      joint_mean_expansion hp hv hv1,hsym,hpos⟩
  have htail : PeelingBound sample H := H.peelingBound_of_tail (k := 2) (L := localMod p)
    (joint_shell_tail hp hv hv1 sample) two_ne_zero (localMod_vanish hp hv hv1)
  exact (H.efficient_mle_limit sample htail m I moments rfl (joint_consistent hp sample m hm) hm).2
end Asymptotics.GedSubunit
end
