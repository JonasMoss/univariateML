module

public import Asymptotics.Threshold.ParetoPower
public import UnivariateML.Family.ShapeFacesInverseBurr
import all Asymptotics.Threshold.ParetoPower
import Asymptotics.Reparam.Delta
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false
public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Reciprocal sample mean for an exponential with the endpoint held. -/
theorem fixed_exponential_rate_limit {a : ℝ} (ha : 0<a)
    (sample : IIDSample P (expMeasure a)) :
    TendstoInDistribution (rootNError (fun n ω ↦ (empiricalMean sample id n ω)⁻¹) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal) := by
  let μ := gaussianReal 0 ((a ^ 2)⁻¹ : ℝ).toNNReal
  let Q := gaussianReal 0 (a ^ 2).toNNReal
  have h := exponential_mean_limit ha sample
  have hg (n : ℕ) : AEMeasurable (empiricalMean sample id n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ (sample.law i).aemeasurable).const_mul _
  let m : EstimatorSequence Ω ℝ :=
    ⟨fun n ↦ (hg n).mk _, fun n ↦ (hg n).measurable_mk⟩
  have hm : TendstoInDistribution (rootNError m.estimate a⁻¹) atTop id (fun _ ↦ P) μ := by
    refine h.congr (fun n ↦ ?_) (ae_of_all μ fun _ ↦ rfl)
    filter_upwards [(hg n).ae_eq_mk] with ω hw
    simp only [rootNError, m, hw]
  have hderiv := (hasDerivAt_id a⁻¹).inv (inv_ne_zero ha.ne')
  have hd := Reparam.delta_method hderiv.hasFDerivAt measurable_inv hm
  have he (x : ℝ) : (ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ)
      (-(1 : ℝ) / (a⁻¹) ^ 2)) x = -(a ^ 2) * x := by
    simp [ContinuousLinearMap.smulRight_apply, inv_pow, div_eq_mul_inv, mul_comm]
  have hz : HasLaw (fun x : ℝ ↦ -(a ^ 2) * x) Q μ := by
    refine ⟨by fun_prop, ?_⟩
    dsimp [μ, Q]
    rw [gaussianReal_map_const_mul, mul_zero]
    congr 1
    apply NNReal.eq
    have hpos : 0 ≤ (a ^ 2)⁻¹ := by positivity
    simp [Real.toNNReal_of_nonneg, hpos, sq_nonneg]
    field_simp
  refine ⟨fun n ↦ ((hg n).inv.sub_const a).const_mul _, measurable_id.aemeasurable, ?_⟩
  have htarget : μ.map (fun x ↦ (ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ)
      (-(1 : ℝ) / (a⁻¹) ^ 2)) (id x)) = Q := by
    simp only [id_eq, he]
    exact hz.map_eq
  have htgt : (⟨μ.map (fun x ↦ (ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ)
      (-(1 : ℝ) / (a⁻¹) ^ 2)) (id x)), inferInstance⟩ : ProbabilityMeasure ℝ) =
      ⟨Q.map id, inferInstance⟩ := Subtype.ext (htarget.trans Measure.map_id.symm)
  have hd' := hd.tendsto
  change Tendsto (fun n : ℕ ↦ (⟨P.map (rootNError (fun n ↦ Inv.inv ∘ m.estimate n)
    (a⁻¹)⁻¹ n), inferInstance⟩ : ProbabilityMeasure ℝ)) atTop
    (@nhds (ProbabilityMeasure ℝ) _ (⟨μ.map (fun x ↦
    (ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ) (-(1 : ℝ) / (a⁻¹) ^ 2)) (id x)),
    inferInstance⟩ : ProbabilityMeasure ℝ)) at hd'
  have hd'' : Tendsto (fun n : ℕ ↦ (⟨P.map (rootNError (fun n ↦ Inv.inv ∘ m.estimate n)
    (a⁻¹)⁻¹ n), inferInstance⟩ : ProbabilityMeasure ℝ)) atTop
      (@nhds (ProbabilityMeasure ℝ) _ ⟨Q.map id, inferInstance⟩) :=
    htgt ▸ hd'
  refine hd''.congr fun n ↦ Subtype.ext (Measure.map_congr ?_)
  filter_upwards [(hg n).ae_eq_mk] with ω hw
  simp [rootNError, m, hw]

end Asymptotics.Threshold

namespace Asymptotics.InverseBurrPowerSupport
open UnivariateML
open UnivariateML.Endpoint.ParetoPower
open Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
/-- Under a power truth with endpoint at the held inverse-Burr scale,
the strict finite-family supremum is its power-face maximum at every
positive sample size. The surviving exponent is the reciprocal mean log ratio. -/
theorem power_face_exact {s a : ℝ} (hs : 0<s) (ha : 0<a)
    (sample : IIDSample P (powerLaw s a)) :
    ∀ᵐ ω ∂P, ∀ (n : ℕ), ∀ _hn : 0<n,
      let x : Fin n → ℝ := fun i ↦ sample.obs i ω
      let z := BurrHeld.logRatios (Transfer.reciprocal x) s⁻¹
      let value := BurrHeld.paretoValue z +
        (Transfer.reciprocalJac x / n - BurrHeld.avg (fun i ↦ Real.log (Transfer.reciprocal x i)))
      IsLUB ((fun q : ℝ × ℝ ↦ ShapeFacesInverseBurr.logLik x q.2 q.1 s / n) '' BurrHeld.shapeDomain) value ∧
      (∀ q ∈ BurrHeld.shapeDomain, ShapeFacesInverseBurr.logLik x q.2 q.1 s / n < value) ∧
      BurrHeld.avg z = empiricalMean (powerLogs hs sample) id n ω := by
  let := isProbabilityMeasure_expMeasure ha
  have hzero : (expMeasure a) (Iic (0:ℝ))=0 := by
    have h := cdf_expMeasure_eq ha 0
    rw [← ofReal_cdf] 
    simp [h]
  have hy : ∀ᵐ y ∂expMeasure a, 0<y := by
    rw [ae_iff]
    simpa only [not_lt, ← Set.Iic_def] using hzero
  have hsupport : ∀ᵐ ω ∂P, ∀ i, 0<sample.obs i ω ∧ sample.obs i ω<s := by
    rw [ae_all_iff]
    intro i
    apply ((sample.law i).ae_iff (p:=fun x ↦ 0<x ∧ x<s) (by fun_prop)).mpr
    unfold powerLaw
    rw [ae_map_iff (by fun_prop) (show MeasurableSet (Ioo (0:ℝ) s) from measurableSet_Ioo)]
    filter_upwards [hy] with y hy
    exact ⟨mul_pos hs (Real.exp_pos _),by
      have h := mul_lt_mul_of_pos_left (Real.exp_lt_one_iff.mpr (neg_neg_of_pos hy)) hs
      simpa using h⟩
  filter_upwards [hsupport] with ω hw
  intro n hn
  let x : Fin n → ℝ := fun i ↦ sample.obs i ω
  have hface := ShapeFacesInverseBurr.held_scale_face hn (x:=x)
    (fun i ↦ (hw i).1) hs (fun i ↦ (hw i).2.le) ⟨⟨0,hn⟩,(hw 0).2⟩
  refine ⟨hface.1,hface.2,?_⟩
  unfold BurrHeld.avg empiricalMean
  rw [← Fin.sum_univ_eq_sum_range]
  rw [div_eq_mul_inv,mul_comm]
  congr 1
  apply Finset.sum_congr rfl
  intro i _
  change Real.log ((x i)⁻¹/s⁻¹) = -Real.log (x i/s)
  rw [inv_div_inv,Real.log_div hs.ne' (hw i).1.ne',Real.log_div (hw i).1.ne' hs.ne']
  ring

theorem power_face_exponent_limit {s a : ℝ} (hs : 0<s) (ha : 0<a)
    (sample : IIDSample P (powerLaw s a)) :
    TendstoInDistribution
      (rootNError (fun n ω ↦ (empiricalMean (powerLogs hs sample) id n ω)⁻¹) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal) :=
  fixed_exponential_rate_limit ha (powerLogs hs sample)

/-- The face exponent is the unique maximizing power-law parameter,
and the univariateML profile value is the power log likelihood per
observation, not just an unspecified upper bound. -/
theorem face_profile_fit {n : ℕ} (hn : 0<n) {s : ℝ} (hs : 0<s)
    (x : Fin n → ℝ) (hx : ∀ i,0<x i ∧ x i<s) :
    let z := BurrHeld.logRatios (Transfer.reciprocal x) s⁻¹
    let p := UnivariateML.Endpoint.ParetoPower.fit .power hn x (some s) none
    let value := BurrHeld.paretoValue z +
      (Transfer.reciprocalJac x / n - BurrHeld.avg (fun i ↦ Real.log (Transfer.reciprocal x i)))
    p.2=(BurrHeld.avg z)⁻¹ ∧
    (p ∈ UnivariateML.Endpoint.ParetoPower.domain (some s) none ∧
      IsMaxOn (UnivariateML.Endpoint.ParetoPower.likelihood .power x)
        (UnivariateML.Endpoint.ParetoPower.domain (some s) none) p) ∧
    (∀ q ∈ UnivariateML.Endpoint.ParetoPower.domain (some s) none,
      IsMaxOn (UnivariateML.Endpoint.ParetoPower.likelihood .power x)
        (UnivariateML.Endpoint.ParetoPower.domain (some s) none) q → q=p) ∧
    UnivariateML.Endpoint.ParetoPower.logLik .power x p / n = value := by
  intro z p value
  have hgap : gap .power x s = ∑ i,z i := by
    rw [power_gap (fun i ↦ (hx i).1) hs]
    apply Finset.sum_congr rfl
    intro i _
    change Real.log (s/x i)=Real.log ((x i)⁻¹/s⁻¹)
    rw [inv_div_inv]
  have hz (i : Fin n) : 0<z i := by
    change 0<Real.log ((x i)⁻¹/s⁻¹)
    rw [inv_div_inv]
    exact Real.log_pos ((one_lt_div (hx i).1).2 (hx i).2)
  have hsum : 0<∑ i,z i := Finset.sum_pos (fun i _ ↦ hz i) ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  have hnR : 0<(n:ℝ) := by exact_mod_cast hn
  have hmean : 0<BurrHeld.avg z := div_pos hsum hnR
  have hzero : BurrHeld.zeroCount z=0 := by
    unfold BurrHeld.zeroCount
    rw [Finset.card_eq_zero,Finset.filter_eq_empty_iff]
    exact fun i _ ↦ (hz i).ne'
  have h1 : p.1=s := rfl
  have h2 : p.2=(BurrHeld.avg z)⁻¹ := by
    change (n:ℝ)/gap .power x s=((∑ i,z i)/(n:ℝ))⁻¹
    rw [hgap]
    field_simp
  have hfit := mle .power hn (x:=x) (endpoint:=some s) (shape:=none)
    (show 0<p.1 by rw [h1]; exact hs)
    (show p∈support .power x from fun i ↦ ⟨(hx i).1,by
      change -p.1≤ -x i
      rw [h1]; linarith [(hx i).2]⟩)
    (show 0<gap .power x p.1 by rw [h1,hgap]; exact hsum)
  refine ⟨h2,hfit.1,fun q hq hm ↦ hfit.2.unique ⟨hq,hm⟩ hfit.1,?_⟩
  unfold UnivariateML.Endpoint.ParetoPower.logLik
  rw [h1,h2,hgap]
  have hcross : (BurrHeld.avg z)⁻¹*(∑ i,z i)=n := by
    unfold BurrHeld.avg
    field_simp
  rw [hcross,Real.log_inv]
  dsimp [value]
  rw [BurrHeld.paretoValue,hzero]
  have he : Transfer.reciprocalJac x / n -
      BurrHeld.avg (fun i ↦ Real.log (Transfer.reciprocal x i)) =
      -(∑ i,Real.log (x i))/n := by
    unfold Transfer.reciprocalJac Transfer.reciprocal BurrHeld.avg
    simp_rw [Real.log_inv,Finset.sum_neg_distrib,← Finset.mul_sum]
    ring
  rw [he]
  push_cast
  field_simp
  ring

end Asymptotics.InverseBurrPowerSupport

namespace Asymptotics.BurrParetoSupport
open UnivariateML Threshold

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
/-- Under Pareto truth at the held Burr scale, no finite Burr fit can
beat the sharp Pareto supremum. Its effective exponent is the reciprocal
sample average log excess. -/
theorem pareto_face_exact {s a : ℝ} (hs : 0<s) (ha : 0<a)
    (sample : IIDSample P (paretoLaw a s)) :
    ∀ᵐ ω ∂P, ∀ (n : ℕ), ∀ _hn : 0<n,
      let x : Fin n → ℝ := fun i ↦ sample.obs i ω
      let z := BurrHeld.logRatios x s
      let value := BurrHeld.paretoValue z - BurrHeld.avg (fun i ↦ Real.log (x i))
      IsLUB ((fun q : ℝ × ℝ ↦ BurrHeld.logLik x q.2 q.1 s) '' BurrHeld.shapeDomain) value ∧
      (∀ q∈BurrHeld.shapeDomain,BurrHeld.logLik x q.2 q.1 s<value) ∧
      BurrHeld.avg z=empiricalMean (paretoLogs hs sample) id n ω := by
  let := isProbabilityMeasure_expMeasure ha
  have hzero : (expMeasure a) (Iic (0:ℝ))=0 := by
    have h := cdf_expMeasure_eq ha 0
    rw [← ofReal_cdf]
    simp [h]
  have hy : ∀ᵐ y ∂expMeasure a, 0<y := by
    rw [ae_iff]
    simpa only [not_lt, ← Set.Iic_def] using hzero
  have hsupp : ∀ᵐ ω ∂P, ∀ i,s<sample.obs i ω := by
    rw [ae_all_iff]
    intro i
    apply ((sample.law i).ae_iff (by fun_prop)).mpr
    unfold paretoLaw
    rw [ae_map_iff (by fun_prop) measurableSet_Ioi]
    filter_upwards [hy] with y hy
    have h := mul_lt_mul_of_pos_left (Real.one_lt_exp_iff.mpr hy) hs
    simpa using h
  filter_upwards [hsupp] with ω hw
  intro n hn
  let x : Fin n → ℝ := fun i ↦ sample.obs i ω
  let z := BurrHeld.logRatios x s
  have hz (i : Fin n) : 0<z i := Real.log_pos ((one_lt_div hs).2 (hw i))
  have hface := BurrHeld.scale_pareto_supremum hn (fun i ↦ (hz i).le) ⟨⟨0,hn⟩,hz _⟩
  have he (q : ℝ × ℝ) (_ : q∈BurrHeld.shapeDomain) :
      BurrHeld.logLik x q.2 q.1 s =
        BurrHeld.scaleLik z q + (-BurrHeld.avg (fun i ↦ Real.log (x i))) := by
    rw [BurrHeld.logLik_eq_scale hn]
    rfl
  refine ⟨(Transfer.isLUB_iff (bijOn_id BurrHeld.shapeDomain) he _).2 hface.1,
    fun q hq ↦ by rw [he q hq]; exact add_lt_add_left (hface.2 q hq) _,?_⟩
  unfold BurrHeld.avg empiricalMean
  rw [← Fin.sum_univ_eq_sum_range,div_eq_mul_inv,mul_comm]
  rfl

theorem pareto_face_exponent_limit {s a : ℝ} (hs : 0<s) (ha : 0<a)
    (sample : IIDSample P (paretoLaw a s)) :
    TendstoInDistribution
      (rootNError (fun n ω ↦ (empiricalMean (paretoLogs hs sample) id n ω)⁻¹) a)
      atTop id (fun _ ↦ P) (gaussianReal 0 (a^2).toNNReal) :=
  fixed_exponential_rate_limit ha (paretoLogs hs sample)

end Asymptotics.BurrParetoSupport
end
