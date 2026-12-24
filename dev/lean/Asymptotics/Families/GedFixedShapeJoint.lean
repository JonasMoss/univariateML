module
public import Asymptotics.Families.GedFixedShapeMoments
public import Asymptotics.Families.SgedFixedPullback
public import Asymptotics.Reparam.Delta
import all Asymptotics.Families.GedSubunitMoments
import all Asymptotics.Families.GedCuspL2
import Asymptotics.Held.ProjectionCLT

set_option linter.style.header false

/-! # Symmetric GED as a restriction of two-piece GED

Tie the two relative rates. Projecting the three scores along this map
gives the location score and the sum of the two side-rate scores.

## Deviations

Shape is held fixed. Consistency allows any positive shape, while the
efficiency result here is for shape in (1/2, 1]. Maximization in probability
is assumed. The theorem does not assert existence of a maximizer.
-/
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real Asymptotics.Chaining
open scoped ENNReal NNReal Matrix
namespace Asymptotics.GedSubunit
local notation "V" => EuclideanSpace ℝ (Fin 2)
def jointTruth (p : Parameter) : V := WithLp.toLp 2 ![p.1,1]
def jointDomain : Set V := {u | 0<u 1}

noncomputable def jointCriterion (p : Parameter) (x : ℝ) (u : V) :=
  -log (2*p.2.1*Gamma (1+1/p.2.2))+log (u 1)/p.2.2-u 1*powerLoss (u 0,p.2.1,p.2.2) x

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

local notation "W" => EuclideanSpace ℝ (Fin 3)
open SgedSubunit (joinScore halfRateScore halfLoss halfPower leftFraction rightFraction)

noncomputable def symmetricKernel (p : Parameter) : SgedKernel.Parameter :=
  (p.2.2,p.1,p.2.1,p.2.1)

/-- Duplicate the rate, leaving the location unchanged. -/
noncomputable def tieRate : V →L[ℝ] W :=
  (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 3 ↦ ℝ)).symm.toContinuousLinearMap.comp
    (ContinuousLinearMap.pi ![EuclideanSpace.proj 0,EuclideanSpace.proj 1,EuclideanSpace.proj 1])

noncomputable def readRate : W →L[ℝ] V :=
  (PiLp.continuousLinearEquiv 2 ℝ (fun _ : Fin 2 ↦ ℝ)).symm.toContinuousLinearMap.comp
    (ContinuousLinearMap.pi ![EuclideanSpace.proj 0,EuclideanSpace.proj 1])

theorem read_tie (u : V) : readRate (tieRate u) = u := by
  ext i
  fin_cases i <;> rfl

theorem tied_scores {p : Parameter} (hp : p ∈ domain) (x : ℝ) :
    joinScore (symmetricKernel p) x = locationScore p x ∧
    halfRateScore (symmetricKernel p) true x + halfRateScore (symmetricKernel p) false x =
      rateScore p x := by
  have hw := hp.1
  have hsum : p.2.1/(p.2.1+p.2.1) + p.2.1/(p.2.1+p.2.1) = 1 := by
    rw [← add_div,div_self (by positivity)]
  constructor
  · rcases lt_trichotomy x p.1 with h|h|h
    · simp [joinScore,symmetricKernel,locationScore,NonSmooth.absSlope,h,
        sub_neg.mpr h,not_lt.mpr h.le,abs_of_neg (sub_neg.mpr h),neg_sub]
    · simp [joinScore,symmetricKernel,locationScore,NonSmooth.absSlope,h]
    · simp [joinScore,symmetricKernel,locationScore,NonSmooth.absSlope,h,
        sub_pos.mpr h,not_lt.mpr h.le,abs_of_pos (sub_pos.mpr h)]
  have he : halfLoss (symmetricKernel p) true x + halfLoss (symmetricKernel p) false x =
      powerLoss p x := by
    rcases lt_trichotomy x p.1 with h|h|h
    · simp [halfLoss,halfPower,symmetricKernel,powerLoss,Set.indicator,h,not_lt.mpr h.le,
        abs_of_neg (sub_neg.mpr h),neg_sub]
    · simp [halfLoss,halfPower,symmetricKernel,powerLoss,Set.indicator,h,Real.zero_rpow hp.2.ne']
    · simp [halfLoss,halfPower,symmetricKernel,powerLoss,Set.indicator,h,not_lt.mpr h.le,
        abs_of_pos (sub_pos.mpr h)]
  unfold halfRateScore rateScore
  rw [sub_add_sub_comm,he,← add_div]
  change (p.2.1/(p.2.1+p.2.1) + p.2.1/(p.2.1+p.2.1))/p.2.2 - _ = _
  rw [hsum]

variable {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

/-- Identify a symmetric information matrix by its quadratic form. -/
private theorem eq_information {I J : Matrix (Fin k) (Fin k) ℝ}
    (hi : I.PosDef) (hj : J.PosDef)
    (h : ∀ v : F, ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) I v,v⟫ = ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) J v,v⟫) : I = J := by
  apply (toEuclideanCLM (𝕜 := ℝ) (n := Fin k)).injective
  apply ContinuousLinearMap.ext
  intro u
  apply ext_inner_right ℝ
  intro v
  change ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) I u,v⟫ = ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) J u,v⟫
  have hh := h (u+v)
  simp only [map_add,inner_add_left,inner_add_right] at hh
  have sym {M : Matrix (Fin k) (Fin k) ℝ} (hm : M.PosDef) :
      ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) M v,u⟫ = ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) M u,v⟫ :=
    (information_inner_comm hm.isHermitian v u).trans (real_inner_comm _ _)
  rw [sym hi,sym hj,h u,h v] at hh
  linarith

open SgedSubunit (fixedScore fixedCriterion fixedRateDomain fixedTruth fixedInformation)

theorem tied_projection {p : Parameter} (hp : p ∈ domain) (u : V) (x : ℝ) :
    ⟪fixedScore (symmetricKernel p) x,tieRate u⟫ = ⟪jointScore p x,u⟫ := by
  obtain ⟨hl,hr⟩ := tied_scores hp x
  rw [jointScore_inner,← hl,← hr]
  change ⟪fixedScore (symmetricKernel p) x,(WithLp.toLp 2 ![u 0,u 1,u 1] : W)⟫ = _
  simp [fixedScore,PiLp.inner_apply,Fin.sum_univ_succ]
  ring

theorem tie_truth (p : Parameter) : tieRate (jointTruth p) = fixedTruth (symmetricKernel p) := by
  ext i
  fin_cases i <;> rfl

theorem symmetric_mem {p : Parameter} (hp : p ∈ domain) :
    symmetricKernel p ∈ SgedSubunit.domain := ⟨hp.2,hp.1,hp.1⟩

theorem symmetric_law {p : Parameter} (hp : p ∈ domain) :
    law p = SgedKernel.law (symmetricKernel p) := by
  rw [joint_law_eq hp,jointChart_truth]
  rfl

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private def asSymmetric {p : Parameter} (hp : p ∈ domain) (S : IIDSample P (law p)) :
    IIDSample P (SgedKernel.law (symmetricKernel p)) :=
  ⟨S.obs,S.independent,fun i ↦ symmetric_law hp ▸ S.law i⟩

private theorem tied_max {p : Parameter} (hp : p ∈ domain) (S : IIDSample P (law p))
    (t : InteriorPoint F) (f : F → V) (hdom : MapsTo f t.domain jointDomain)
    {ℓ : ℝ → F → ℝ} (he : ∀ u ∈ t.domain, ∀ x, jointCriterion p x (f u) = ℓ x u)
    (m : EstimatorSequence Ω F) (hm : MaximizesInProbability S ℓ t.domain m) :
    MaximizesInProbability (asSymmetric hp S)
      (fun x u ↦ fixedCriterion (symmetricKernel p) x (tieRate (f u))) t.domain m := by
  have eq (n : ℕ) (w : Ω) (u : F) (hu : u ∈ t.domain) :
      sampleLogLikelihood (asSymmetric hp S)
        (fun x v ↦ fixedCriterion (symmetricKernel p) x (tieRate (f v))) n w u =
      sampleLogLikelihood S ℓ n w u := by
    apply Finset.sum_congr rfl
    intro i _
    have hd : tieRate (f u) ∈ fixedRateDomain := ⟨hdom hu,hdom hu⟩
    change fixedCriterion (symmetricKernel p) (S.obs i w) (tieRate (f u)) = ℓ (S.obs i w) u
    rw [SgedSubunit.fixedCriterion_eq (symmetric_mem hp) hd,← he u hu,jointCriterion_eq hp (hdom hu)]
    rfl
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro w hbad hfit
  apply hbad
  refine ⟨hfit.1,fun u hu ↦ ?_⟩
  exact (eq n w u hu).trans_le ((hfit.2 hu).trans_eq (eq n w _ hfit.1).symm)

variable [IsProbabilityMeasure P]

/-- Restrict the symmetric GED rate chart to a differentiable submodel.
Its information is the pullback of the diagonal joint information. -/
theorem tied_mle_limit {p : Parameter} (hp : p ∈ domain) (hv : 1/2 < p.2.2) (hv1 : p.2.2 ≤ 1)
    (S : IIDSample P (law p)) (t : InteriorPoint F)
    (f : F → V) (g : V → F) (A : F →L[ℝ] V)
    (hf : Measurable f) (hdom : MapsTo f t.domain jointDomain)
    (ht : f t.truth = jointTruth p) (hg : ∀ u ∈ t.domain, g (f u) = u)
    (hc : ContinuousAt g (jointTruth p)) (hd : HasFDerivAt f A t.truth) (hi : Function.Injective A)
    {ℓ : ℝ → F → ℝ} (he : ∀ u ∈ t.domain, ∀ x, jointCriterion p x (f u) = ℓ x u)
    (m : EstimatorSequence Ω F) (hm : MaximizesInProbability S ℓ t.domain m) :
    Consistent P m.estimate t.truth ∧ Efficient P m.estimate t.truth
      (Held.information A (jointInfo p)) := by
  let B := tieRate.comp A
  have hB : Function.Injective B := (show Function.LeftInverse readRate tieRate from read_tie).injective.comp hi
  have hq := symmetric_mem hp
  have hgc : ContinuousAt (g ∘ readRate) (fixedTruth (symmetricKernel p)) := by
    apply ContinuousAt.comp _ readRate.continuous.continuousAt
    rwa [← tie_truth,read_tie]
  have h := SgedSubunit.fixed_pullback_mle_limit hq hv hv1 (asSymmetric hp S) t
    (tieRate ∘ f) (g ∘ readRate) B (tieRate.continuous.measurable.comp hf)
    (fun _ hu ↦ ⟨hdom hu,hdom hu⟩) (by rw [Function.comp_apply,ht,tie_truth])
    (fun u hu ↦ by simp only [Function.comp_apply,read_tie,hg u hu])
    hgc (tieRate.hasFDerivAt.comp _ hd) hB m
    (tied_max hp S t f hdom he m hm)
  have hmom := SgedSubunit.fixedScore_moments hq hv
  have hs := jointScore_moments hp hv
  have hI : Held.information B (fixedInformation (symmetricKernel p)) =
      Held.information A (jointInfo p) := by
    apply eq_information (Held.information_posDef hB hmom.posDef) (Held.information_posDef hi hs.posDef)
    intro v
    rw [Held.information_quadratic,Held.information_quadratic,← hmom.variance,← hs.variance,symmetric_law hp]
    simp only [B,ContinuousLinearMap.comp_apply,tied_projection hp]
  rwa [hI] at h

private def jointPoint (p : Parameter) : InteriorPoint V :=
  ⟨jointDomain,isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1),
    jointTruth p,jointTruth_mem p⟩

theorem joint_consistent {p : Parameter} (hp : p∈domain) (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (jointCriterion p) jointDomain m) :
    Consistent P m.estimate (jointTruth p) := by
  exact SgedSubunit.fixed_pullback_consistent (symmetric_mem hp) (asSymmetric hp sample)
    (jointPoint p) tieRate readRate tieRate.continuous.measurable
    (fun _ hu ↦ ⟨hu,hu⟩) (tie_truth p) (fun u _ ↦ read_tie u) readRate.continuous.continuousAt m
    (tied_max hp sample (jointPoint p) id (fun _ hu ↦ hu) (fun _ _ _ ↦ rfl) m hm)

theorem joint_rate_mle_limit {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) (hv1 : p.2.2≤1)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample (jointCriterion p) jointDomain m) :
    Consistent P m.estimate (jointTruth p) ∧ Efficient P m.estimate (jointTruth p) (jointInfo p) := by
  have h := tied_mle_limit hp hv hv1 sample (jointPoint p) id id (ContinuousLinearMap.id ℝ V)
    measurable_id (fun _ hu ↦ hu) rfl (fun _ _ ↦ rfl) continuousAt_id (hasFDerivAt_id _)
    Function.injective_id (fun _ _ _ ↦ rfl) m hm
  have hJ := (jointScore_moments hp hv).posDef
  have he : Held.information (ContinuousLinearMap.id ℝ V) (jointInfo p) = jointInfo p := by
    apply eq_information (Held.information_posDef Function.injective_id hJ) hJ
    exact Held.information_quadratic _ _
  rwa [he] at h

end Asymptotics.GedSubunit
end
