module

public import Asymptotics.Threshold.ParetoPower
public import Asymptotics.Reparam.Delta
public import UnivariateML.Family.Endpoint2GeneralizedBeta
import all Asymptotics.Threshold.ParetoPower
import all UnivariateML.Family.Endpoint
import all UnivariateML.Family.Endpoint2GeneralizedBeta

set_option linter.style.header false
set_option linter.unusedSectionVars false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real

namespace Asymptotics.GenBetaSingularRidge

open UnivariateML.Endpoint2GeneralizedBeta Asymptotics.Threshold
open UnivariateML.Endpoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- With upper shape held at one, the complete maximizing set on the free
endpoint slice is the inverse image of the closed-form power fit. -/
theorem free_endpoint_argmax {b r : ℝ} (hb : 0 < b)
    (s : IIDSample P (powerLaw b r)) {n : ℕ} (hn : 2 ≤ n)
    (hr : 0 < r) :
    ∀ᵐ ω ∂P, ∀ u : ℝ × ℝ × ℝ,
      u ∈ Ici (sampleMax s n ω) ×ˢ UnivariateML.Beta.domain →
      (IsMaxOn (fun v : ℝ × ℝ × ℝ ↦ logLik (fun i : Fin n ↦ s.obs i ω)
          v.1 v.2.1 1 v.2.2)
          (Ici (sampleMax s n ω) ×ˢ UnivariateML.Beta.domain) u ↔
        (u.1,u.2.1*u.2.2) = powerFit s n ω) := by
  let : IsProbabilityMeasure (expMeasure r) := isProbabilityMeasure_expMeasure hr
  let : NullSingletonClass (expMeasure r) := exp_nullSingleton
  let : NullSingletonClass (powerLaw b r) := by
    unfold powerLaw
    constructor
    intro x
    rw [Measure.map_apply (by fun_prop) (measurableSet_singleton x)]
    have hinj : Function.Injective (fun y : ℝ ↦ b*exp (-y)) := by
      intro y z h
      have h' := (mul_left_cancel₀ hb.ne' h)
      exact neg_inj.mp (exp_injective h')
    by_cases hx : ∃ y, b*exp (-y) = x
    · obtain ⟨y,hy⟩ := hx
      rw [← hy, show (fun y : ℝ ↦ b*exp (-y)) ⁻¹' {b*exp (-y)} = {y} by
        ext z; simp only [Set.mem_preimage,Set.mem_singleton_iff]; exact hinj.eq_iff]
      exact measure_singleton _
    · rw [show (fun y : ℝ ↦ b*exp (-y)) ⁻¹' {x} = ∅ by
        ext y; simp only [Set.mem_preimage,Set.mem_singleton_iff,Set.mem_empty_iff_false,iff_false]; exact fun h ↦ hx ⟨y,h⟩]
      exact measure_empty
  have hpos := sample_positive (g := fun y ↦ b*exp (-y)) (by fun_prop)
    (fun _ ↦ mul_pos hb (exp_pos _)) s
  filter_upwards [hpos,ae_nonconstant s hn] with ω hp hne
  intro u hu
  have hn' : 0 < n := by omega
  let x : Fin n → ℝ := fun i ↦ s.obs i ω
  let M := UnivariateML.Endpoint.sampleMax hn' x
  have hle : ∀ i, x i ≤ M := (max_spec hn' x).1
  have hM : 0 < M := (hp 0).trans_le (hle ⟨0,hn'⟩)
  have hlt : ∃ i, x i < M := by
    by_contra! h
    obtain ⟨i,j,hij⟩ := hne
    apply hij
    exact (le_antisymm (hle i) (h i)).trans (le_antisymm (hle j) (h j)).symm
  rw [sampleMax_eq_fin s hn' ω] at hu ⊢
  rw [free_endpoint_ridge hn' (fun i ↦ hp i) hle hlt u hu]
  unfold powerFit
  rw [dite_eq_left hn']
  change (u.1 = M ∧ u.2.1*u.2.2 = (n:ℝ)/logDistanceSum x M) ↔
    (u.1,u.2.1*u.2.2) = (M,(n:ℝ)/ParetoPower.gap .power x M)
  rw [ParetoPower.power_gap (fun i ↦ hp i) hM]
  simp [logDistanceSum,x]

/-- The canonical product estimate on the fixed-endpoint ridge. -/
@[expose] noncomputable def heldRate {b r : ℝ} (hb : 0 < b)
    (s : IIDSample P (powerLaw b r)) (n : ℕ) (ω : Ω) : ℝ :=
  (empiricalMean (powerLogs hb s) id n ω)⁻¹

theorem held_rate_argmax {b r : ℝ} (hb : 0 < b) (hr : 0 < r)
    (s : IIDSample P (powerLaw b r)) :
    ∀ᵐ ω ∂P, ∀ n : ℕ, 0 < n → ∀ u : ℝ × ℝ, u ∈ UnivariateML.Beta.domain →
      (IsMaxOn (fun v : ℝ × ℝ ↦ logLik (fun i : Fin n ↦ s.obs i ω)
          b v.1 1 v.2) UnivariateML.Beta.domain u ↔
        u.1*u.2 = heldRate hb s n ω) := by
  let : IsProbabilityMeasure (expMeasure r) := isProbabilityMeasure_expMeasure hr
  have hpos := sample_positive (g := fun y ↦ b*exp (-y)) (by fun_prop)
    (fun _ ↦ mul_pos hb (exp_pos _)) s
  have hsupp : ∀ᵐ ω ∂P, ∀ i, s.obs i ω < b := by
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ x < b) by fun_prop)).mpr
    unfold powerLaw
    rw [ae_map_iff (by fun_prop : Measurable (fun y : ℝ ↦ b*exp (-y))).aemeasurable measurableSet_Iio]
    have he : ∀ᵐ y ∂expMeasure r, 0 < y := by
      have h : expMeasure r (Iic 0) = 0 := by
        rw [← ofReal_cdf, cdf_expMeasure_eq hr]
        norm_num
      rw [ae_iff]
      rw [show {a : ℝ | ¬ 0 < a} = Iic 0 by ext a; simp [not_lt]]
      exact h
    filter_upwards [he] with y hy
    exact mul_lt_of_lt_one_right hb (exp_lt_one_iff.mpr (neg_neg_of_pos hy))
  filter_upwards [hpos,hsupp] with ω hp hs
  intro n hn u hu
  let x : Fin n → ℝ := fun i ↦ s.obs i ω
  rw [held_scale_ridge hn (fun i ↦ ⟨hp i,hs i⟩) u hu]
  suffices he : (n:ℝ)/logDistanceSum x b = heldRate hb s n ω by rw [← he]
  unfold heldRate empiricalMean
  change (n:ℝ)/logDistanceSum x b =
    ((n:ℝ)⁻¹ * ∑ i ∈ Finset.range n, -log (s.obs i ω/b))⁻¹
  unfold logDistanceSum
  change (n:ℝ)/(∑ i : Fin n, log (b/s.obs i ω)) = _
  rw [← Finset.sum_range (fun i : ℕ ↦ log (b/s.obs i ω))]
  have h (i : ℕ) : -log (s.obs i ω/b) = log (b/s.obs i ω) := by
    rw [Real.log_div (hp i).ne' hb.ne',Real.log_div hb.ne' (hp i).ne']
    ring
  simp_rw [h]
  simp [div_eq_mul_inv,mul_comm]

/-- The identifiable product has a regular root-n Gaussian limit on the
fixed endpoint, unit-upper-shape slice. -/
theorem held_rate_limit {b r : ℝ} (hb : 0 < b) (hr : 0 < r)
    (s : IIDSample P (powerLaw b r)) :
    TendstoInDistribution (rootNError (heldRate hb s) r)
      atTop id (fun _ ↦ P) (gaussianReal 0 (r^2).toNNReal) := by
  let sample := powerLogs hb s
  let μ := gaussianReal 0 ((r ^ 2)⁻¹ : ℝ).toNNReal
  let Q := gaussianReal 0 (r ^ 2).toNNReal
  have h := exponential_mean_limit hr sample
  have hg (n : ℕ) : AEMeasurable (empiricalMean sample id n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ (sample.law i).aemeasurable).const_mul _
  let m : EstimatorSequence Ω ℝ :=
    ⟨fun n ↦ (hg n).mk _, fun n ↦ (hg n).measurable_mk⟩
  have hm : TendstoInDistribution (rootNError m.estimate r⁻¹) atTop id (fun _ ↦ P) μ := by
    refine h.congr (fun n ↦ ?_) (ae_of_all μ fun _ ↦ rfl)
    filter_upwards [(hg n).ae_eq_mk] with ω hw
    simp only [rootNError, m, hw]
  have hderiv := (hasDerivAt_id r⁻¹).inv (inv_ne_zero hr.ne')
  have hd := Reparam.delta_method hderiv.hasFDerivAt measurable_inv hm
  have he (x : ℝ) : (ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ)
      (-(1 : ℝ) / (r⁻¹) ^ 2)) x = -(r ^ 2) * x := by
    simp [ContinuousLinearMap.smulRight_apply, inv_pow, div_eq_mul_inv, mul_comm]
  have hz : HasLaw (fun x : ℝ ↦ -(r ^ 2) * x) Q μ := by
    refine ⟨by fun_prop, ?_⟩
    dsimp [μ, Q]
    rw [gaussianReal_map_const_mul, mul_zero]
    congr 1
    apply NNReal.eq
    have hpos : 0 ≤ (r ^ 2)⁻¹ := by positivity
    simp [Real.toNNReal_of_nonneg, hpos, sq_nonneg]
    field_simp
  refine ⟨fun n ↦ ((hg n).inv.sub_const r).const_mul _, measurable_id.aemeasurable, ?_⟩
  have htarget : μ.map (fun x ↦ (ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ)
      (-(1 : ℝ) / (r⁻¹) ^ 2)) (id x)) = Q := by
    simp only [id_eq, he]
    exact hz.map_eq
  have htgt : (⟨μ.map (fun x ↦ (ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ)
      (-(1 : ℝ) / (r⁻¹) ^ 2)) (id x)), inferInstance⟩ : ProbabilityMeasure ℝ) =
      ⟨Q.map id, inferInstance⟩ := Subtype.ext (htarget.trans Measure.map_id.symm)
  have hd' := hd.tendsto
  change Tendsto (fun n : ℕ ↦ (⟨P.map (rootNError (fun n ↦ Inv.inv ∘ m.estimate n)
    (r⁻¹)⁻¹ n), inferInstance⟩ : ProbabilityMeasure ℝ)) atTop
    (@nhds (ProbabilityMeasure ℝ) _ (⟨μ.map (fun x ↦
    (ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ) (-(1 : ℝ) / (r⁻¹) ^ 2)) (id x)),
    inferInstance⟩ : ProbabilityMeasure ℝ)) at hd'
  have hd'' : Tendsto (fun n : ℕ ↦ (⟨P.map (rootNError (fun n ↦ Inv.inv ∘ m.estimate n)
    (r⁻¹)⁻¹ n), inferInstance⟩ : ProbabilityMeasure ℝ)) atTop
      (@nhds (ProbabilityMeasure ℝ) _ ⟨Q.map id, inferInstance⟩) :=
    htgt ▸ hd'
  refine hd''.congr fun n ↦ Subtype.ext (Measure.map_congr ?_)
  filter_upwards [(hg n).ae_eq_mk] with ω hw
  simp [rootNError, heldRate, sample, m, hw]

/-- Joint limit of the canonical free-endpoint product quotient, whose
exact argmax inverse image is given by `free_endpoint_argmax`. -/
theorem free_endpoint_limit {b r : ℝ} (hb : 0 < b) (hr : 0 < r)
    (s : IIDSample P (powerLaw b r)) :
    let := isProbabilityMeasure_expMeasure (div_pos hr hb)
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ)*(b-(powerFit s n ω).1),
      sqrt n*((powerFit s n ω).2-r))) atTop id (fun _ ↦ P)
      ((expMeasure (r/b)).prod (gaussianReal 0 (r^2).toNNReal)) :=
  power_joint_limit hb hr s

end Asymptotics.GenBetaSingularRidge
end
