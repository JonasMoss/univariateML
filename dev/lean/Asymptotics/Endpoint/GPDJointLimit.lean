module

public import Asymptotics.Endpoint.GPDJoint
import all Asymptotics.Endpoint.GPDJoint
public import Asymptotics.Edge.WindowMixed
import all Asymptotics.Endpoint.PowerBeta
import Asymptotics.Reparam.Delta

set_option linter.style.header false

/-! # Independence of the fractional endpoint and the ordinary shape score -/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal BigOperators

namespace Asymptotics.Endpoint.GPDJoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {α : ℝ}

/-- Centered log distance, with the sign of the exponential mean. -/
@[expose] noncomputable def distanceScore (α d : ℝ) := -Real.log d-α⁻¹

theorem distanceScore_measurable (α : ℝ) : Measurable (distanceScore α) := by
  unfold distanceScore; fun_prop

theorem distance_log_law (α : ℝ) :
    (distanceLaw α).map (fun d ↦ -Real.log d) = expMeasure α := by
  unfold distanceLaw
  rw [Measure.map_map (by fun_prop) (by fun_prop)]
  have he : (fun d : ℝ ↦ -Real.log d) ∘ (fun t : ℝ ↦ Real.exp (-t)) = id := by
    funext t
    simp [Function.comp_def,Real.log_exp]
  rw [he,Measure.map_id]

theorem distanceScore_memLp (hα : 0 < α) : MemLp (distanceScore α) 2 (distanceLaw α) := by
  let := distanceLaw_probability hα
  have h : HasLaw (fun d ↦ -Real.log d) (expMeasure α) (distanceLaw α) :=
    ⟨by fun_prop,distance_log_law α⟩
  exact (h.memLp (Threshold.exponential_moments hα).1).sub (memLp_const _)

theorem distanceScore_eq_mean (s : IIDSample P (powerBetaLaw α)) :
    normalizedScore (distanceSample s) (distanceScore α) =
      rootNError (empiricalMean (logSample s) id) α⁻¹ := by
  funext n ω
  by_cases hn : n=0
  · simp [hn,normalizedScore,rootNError]
  have hp : 0 < (n:ℝ) := Nat.cast_pos.mpr (Nat.pos_of_ne_zero hn)
  have hs := Real.sqrt_pos.mpr hp
  unfold normalizedScore rootNError empiricalMean distanceScore distanceSample logSample
  simp only [smul_eq_mul,id_eq,Function.comp_apply,Finset.sum_sub_distrib,Finset.sum_const,
    Finset.card_range,nsmul_eq_mul]
  field_simp [hs.ne',hp.ne']
  rw [Real.sq_sqrt hp.le]

theorem distanceScore_limit (hα : 0 < α) (s : IIDSample P (powerBetaLaw α)) :
    TendstoInDistribution (normalizedScore (distanceSample s) (distanceScore α))
      atTop id (fun _ ↦ P) (gaussianReal 0 ((α^2)⁻¹ : ℝ).toNNReal) := by
  rw [distanceScore_eq_mean]
  exact Threshold.exponential_mean_limit hα (logSample s)

/-- Linearization of the shape oracle around the known-endpoint log mean. -/
theorem shapeOracle_linearization (hα : 0 < α) (s : IIDSample P (powerBetaLaw α)) :
    TendstoInMeasure P (fun n ω ↦ rootNError (shapeOracle s) α n ω -
      (-(α^2)) * normalizedScore (distanceSample s) (distanceScore α) n ω)
      atTop (fun _ ↦ 0) := by
  rw [distanceScore_eq_mean]
  let A := empiricalMean (logSample s) id
  have hm (n : ℕ) : AEMeasurable (A n) P :=
    (Finset.aemeasurable_fun_sum _ fun i _ ↦ ((logSample s).law i).aemeasurable).const_mul _
  let m : EstimatorSequence Ω ℝ :=
    ⟨fun n ↦ (hm n).mk _,fun n ↦ (hm n).measurable_mk⟩
  have hM : TendstoInDistribution (rootNError m.estimate α⁻¹) atTop id (fun _ ↦ P)
      (gaussianReal 0 ((α^2)⁻¹ : ℝ).toNNReal) := by
    refine (Threshold.exponential_mean_limit hα (logSample s)).congr (fun n ↦ ?_)
      (ae_of_all _ fun _ ↦ rfl)
    filter_upwards [(hm n).ae_eq_mk] with ω hw
    change Real.sqrt (n:ℝ) • (A n ω-α⁻¹) =
      Real.sqrt (n:ℝ) • ((hm n).mk (A n) ω-α⁻¹)
    rw [← hw]
  have hd := (hasDerivAt_id α⁻¹).inv (inv_ne_zero hα.ne')
  have hder : HasDerivAt (fun t : ℝ ↦ t⁻¹) (-(α^2)) α⁻¹ := by
    convert hd using 1 <;> simp [Pi.inv_def,div_eq_mul_inv,inv_pow]
  let D : ℝ →L[ℝ] ℝ := ContinuousLinearMap.smulRight (1 : ℝ →L[ℝ] ℝ) (-(α^2))
  have hD (x : ℝ) : D x = -(α^2)*x := by
    simp [D,ContinuousLinearMap.smulRight_apply,mul_comm]
  have hh := Reparam.delta_remainder hder.hasFDerivAt hM
  rw [inv_inv] at hh
  refine TendstoInMeasure.congr' ?_ (ae_of_all _ fun _ ↦ rfl) hh
  apply Eventually.of_forall
  intro n
  filter_upwards [(hm n).ae_eq_mk] with ω hw
  change rootNError (fun k u ↦ (m.estimate k u)⁻¹) α n ω - D (rootNError m.estimate α⁻¹ n ω) =
    rootNError (shapeOracle s) α n ω - (-(α^2))*rootNError A α⁻¹ n ω
  rw [hD]
  change Real.sqrt (n:ℝ) • (((hm n).mk (A n) ω)⁻¹-α) - (-(α^2))*(Real.sqrt (n:ℝ) • ((hm n).mk (A n) ω-α⁻¹)) =
    Real.sqrt (n:ℝ) • ((A n ω)⁻¹-α) - (-(α^2))*(Real.sqrt (n:ℝ) • (A n ω-α⁻¹))
  rw [← hw]

/-- The measurable oracle's upper-tail event is a.e. the score crossing. -/
theorem oracle_crossing_ae (hα : 1 < α) (s : IIDSample P (powerBetaLaw α))
    {n : ℕ} (hn : 0 < n) (v : ℝ) :
    (fun ω ↦ endpointScale α n*((endpointOracle s).estimate n ω-1)) ⁻¹' Ioi v
      =ᵐ[P] crossingEvent s n v := by
  have hp : ∀ᵐ ω ∂P, ∀ i : Fin n, 0 < s.obs i ω := by
    apply ae_all_iff.mpr
    intro i
    apply ((s.law i).ae_iff (p:=fun x : ℝ ↦ 0 < x) (by fun_prop)).mpr
    filter_upwards [powerBetaLaw_support (show 0 < α by linarith)] with x hx
    exact hx.1
  filter_upwards [hp,endpointOracle_root hα s hn] with ω hw hr
  have hscale : 0 < endpointScale α n := Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn) _
  change v < endpointScale α n*((endpointOracle s).estimate n ω-1) ↔
    ((¬ ∀ i : Fin n, s.obs i ω < 1+v/endpointScale α n) ∨
      0 < endpointScore α (fun i : Fin n ↦ s.obs i ω) (1+v/endpointScale α n))
  rw [← endpoint_root_tail hn hα _ hw hr.1 hr.2, ← div_lt_iff₀' hscale]
  constructor <;> intro h <;> linarith

/-- The oracle crossing and the ordinary score have the product limit: an
instance of `Edge.Window.fractional_mixed_crossing` for the reflected
distances. The oracle crossing is the local-score crossing, which differs
from the raw compensated score by a deterministic vanishing drift. -/
theorem oracle_mixed_char_limit (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (v u : ℝ) :
    let Q := gaussianReal 0 ((α^2)⁻¹ : ℝ).toNNReal
    Tendsto (fun n ↦ ∫ ω in ((fun ω ↦ endpointScale α n*((endpointOracle s).estimate n ω-1)) ⁻¹' Ioi v),
      Complex.exp ((↑⟪normalizedScore (distanceSample s) (distanceScore α) n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 (((poissonLaw α).real (poissonCrossing α (poissonScoreLimit α) v):ℂ)*charFun Q u)) := by
  intro Q
  haveI := distanceLaw_probability (α := α) (by linarith)
  have hclt := distanceScore_limit (show 0 < α by linarith) s
  let F (n : ℕ) := (fun ω ↦ endpointScale α n*((endpointOracle s).estimate n ω-1)) ⁻¹' Ioi v
  let A (n : ℕ) := {ω | ¬ Edge.feasible (Edge.scale 1 α n) n (fun i ↦ (distanceSample s).obs i ω) v ∨
    0 < sampleLocalScore s n v ω}
  let C (n : ℕ) := {ω | ¬ Edge.feasible (Edge.scale 1 α n) n (fun i ↦ (distanceSample s).obs i ω) v ∨
    0 < Edge.score (distanceLaw α) α (Edge.scale 1 α n) n (fun i ↦ (distanceSample s).obs i ω) v}
  let g (n : ℕ) (ω : Ω) :=
    Complex.exp ((↑⟪normalizedScore (distanceSample s) (distanceScore α) n ω,u⟫ : ℂ)*Complex.I)
  have hg (n : ℕ) : AEMeasurable (g n) P :=
    (show Measurable (fun x : ℝ ↦ Complex.exp ((↑⟪x,u⟫:ℂ)*Complex.I)) by fun_prop).comp_aemeasurable
      (hclt.forall_aemeasurable n)
  have hg1 (n : ℕ) (ω : Ω) : ‖g n ω‖ ≤ 1 := by simp [g,Complex.norm_exp]
  have hF (n : ℕ) : NullMeasurableSet (F n) P :=
    (((((endpointOracle s).measurable_estimate n).sub_const 1).const_mul _)
      measurableSet_Ioi).nullMeasurableSet
  have hA (n : ℕ) : NullMeasurableSet (A n) P := by
    refine Edge.Window.crossing_nullMeasurable (distanceSample s) _ n v ?_ 0
    unfold sampleLocalScore sampleDistance
    exact ((Finset.aemeasurable_fun_sum _ fun i _ ↦
      ((((s.law i).aemeasurable.const_sub 1).const_mul _).add_const v).inv).const_mul _).sub_const _
  have hC (n : ℕ) : NullMeasurableSet (C n) P :=
    Edge.Window.crossing_nullMeasurable (distanceSample s) _ n v (Edge.Window.raw_score_aemeasurable (distanceSample s) _ _ n v) 0
  have hAeq : ∀ᶠ n in atTop, A n = crossingEvent s n v := by
    filter_upwards [(endpointScale_tendsto_atTop (show 0 < α by linarith)).eventually
      (eventually_gt_atTop |v|)] with n hn
    rw [sampleLocal_crossing_eq s v (by linarith [abs_nonneg v]) (by linarith [neg_abs_le v])]
    ext ω
    simp only [A, mem_setOf_eq, Edge.powerBeta_feasible_iff, not_forall, exists_prop, not_lt]
  have hFA : Tendsto (fun n ↦ P.real ((F n \ A n) ∪ (A n \ F n))) atTop (𝓝 0) := by
    refine tendsto_const_nhds.congr' ?_
    filter_upwards [hAeq, eventually_gt_atTop 0] with n hn hn0
    have he := oracle_crossing_ae hα s hn0 v
    rw [← hn] at he
    have hz : P ((F n \ A n) ∪ (A n \ F n)) = 0 :=
      measure_union_null (ae_eq_set.mp he).1 (ae_eq_set.mp he).2
    simp [measureReal_def, hz]
  have hdrift := sampleLocalRaw_drift_limit hα hα2 v
  have hAC := Edge.Window.crossing_disagreement (Edge.powerBeta_edge hα) (Edge.powerBeta_density hα)
    hα hα2 (distanceSample s) v (fun n ω ↦ sampleLocalScore s n v ω) fun ε hε ↦ by
      refine tendsto_const_nhds.congr' ?_
      filter_upwards [hdrift.eventually (Ioo_mem_nhds (show -ε < 0 by linarith) hε)] with n hn
      symm
      convert measureReal_empty (μ := P) using 2
      ext ω
      simp only [mem_setOf_eq, mem_empty_iff_false, iff_false, not_and, not_le,
        Edge.powerBeta_score_eq hα]
      intro _
      unfold sampleLocalScore sampleRawScore
      rw [abs_lt]
      constructor <;> linarith [hn.1, hn.2]
  exact Edge.Window.mixed_tail_transfer hF hA g hg hg1 hFA
    (Edge.Window.mixed_tail_transfer hA hC g hg hg1 hAC
      (Edge.Window.fractional_mixed_crossing (Edge.powerBeta_edge hα) (Edge.powerBeta_density hα)
        hα hα2 (distanceSample s) (distanceScore α) (distanceScore_measurable α)
        (distanceScore_memLp (show 0 < α by linarith)) hclt v u))


/-- Endpoint root and centered log-distance score have a product limit. -/
theorem oracle_score_joint (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) :
    let := poissonLaw_probability α
    let F := (poissonLaw α).map (poissonRoot α)
    let Q := gaussianReal 0 ((α^2)⁻¹ : ℝ).toNNReal
    let := (Measure.isProbabilityMeasure_map_iff (measurable_poissonRoot α).aemeasurable).mpr
      (poissonLaw_probability α)
    TendstoInDistribution (fun n ω ↦
      (endpointScale α n*((endpointOracle s).estimate n ω-1),
        normalizedScore (distanceSample s) (distanceScore α) n ω))
      atTop id (fun _ ↦ P) (F.prod Q) := by
  let := poissonLaw_probability α
  let F := (poissonLaw α).map (poissonRoot α)
  let Q := gaussianReal 0 ((α^2)⁻¹ : ℝ).toNNReal
  let : IsProbabilityMeasure F :=
    (Measure.isProbabilityMeasure_map_iff (measurable_poissonRoot α).aemeasurable).mpr inferInstance
  apply Threshold.joint_of_mixed_char
    (fun n ↦ (((endpointOracle s).measurable_estimate n).sub_const 1).aemeasurable.const_mul _)
    (distanceScore_limit (show 0 < α by linarith) s).forall_aemeasurable
  intro v u
  have he : F.real (Ioi v) = (poissonLaw α).real (poissonCrossing α (poissonScoreLimit α) v) := by
    rw [measureReal_def,Measure.map_apply (measurable_poissonRoot α) measurableSet_Ioi,measureReal_def]
    apply congrArg ENNReal.toReal
    apply measure_congr
    filter_upwards [poisson_path_limit hα hα2] with ω hw
    exact poisson_root_tail hw.2.2.1 hw.1 hw.2.1
  rw [he]
  exact oracle_mixed_char_limit hα hα2 s v u


/-- Coordinatewise vanishing errors imply a vanishing pair error. -/
theorem pair_error_negligible {a b : ℕ → Ω → ℝ}
    (ha : TendstoInMeasure P a atTop (fun _ ↦ 0))
    (hb : TendstoInMeasure P b atTop (fun _ ↦ 0)) :
    TendstoInMeasure P (fun n ω ↦ (a n ω,b n ω)) atTop (fun _ ↦ (0,0)) := by
  rw [tendstoInMeasure_iff_norm] at ha hb ⊢
  intro ε hε
  have ht := (ha ε hε).add (hb ε hε)
  simp only [sub_zero,add_zero] at ht
  have hz : ((0,0):ℝ × ℝ) = 0 := rfl
  simp only [hz,sub_zero,Prod.norm_def]
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  have he : {ω | ε ≤ max ‖a n ω‖ ‖b n ω‖} =
      {ω | ε ≤ ‖a n ω‖} ∪ {ω | ε ≤ ‖b n ω‖} := by
    ext ω
    simp [le_max_iff]
  rw [he]
  exact measure_union_le _ _

/-- The two oracle estimators have the product limit, with the
shape variance transformed to inverse information α². -/
theorem oracle_joint_limit (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦
      (endpointScale α n*((endpointOracle s).estimate n ω-1),
        rootNError (shapeOracle s) α n ω))
      atTop (fun z : PoissonSpace × ℝ ↦ (poissonRoot α z.1,z.2)) (fun _ ↦ P)
      ((poissonLaw α).prod (gaussianReal 0 (α^2).toNNReal)) := by
  let := poissonLaw_probability α
  let F := (poissonLaw α).map (poissonRoot α)
  let R := gaussianReal 0 ((α^2)⁻¹ : ℝ).toNNReal
  let Q := gaussianReal 0 (α^2).toNNReal
  let : IsProbabilityMeasure F :=
    (Measure.isProbabilityMeasure_map_iff (measurable_poissonRoot α).aemeasurable).mpr inferInstance
  let X (n : ℕ) (ω : Ω) := endpointScale α n*((endpointOracle s).estimate n ω-1)
  let Y := normalizedScore (distanceSample s) (distanceScore α)
  let Z := rootNError (shapeOracle s) α
  have hJ := oracle_score_joint hα hα2 s
  let D : ℝ → ℝ := fun x ↦ -(α^2)*x
  have hDc : Continuous D := continuous_const.mul continuous_id
  have hmap : R.map D = Q := by
    change R.map (fun x ↦ -(α^2)*x) = Q
    dsimp [R,Q]
    rw [gaussianReal_map_const_mul,mul_zero]
    congr 1
    apply NNReal.eq
    simp [Real.toNNReal_of_nonneg (show 0 ≤ (α^2)⁻¹ by positivity),sq_nonneg]
    field_simp [show α ≠ 0 by linarith]
  have hj := hJ.continuous_comp (g:=fun p : ℝ × ℝ ↦ (p.1,D p.2))
    (continuous_fst.prodMk (hDc.comp continuous_snd))
  have hj' : TendstoInDistribution (fun n ω ↦ (X n ω,D (Y n ω)))
      atTop id (fun _ ↦ P) (F.prod Q) := by
    refine ⟨hj.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
    have he : (F.prod R).map (Prod.map id D) = F.prod Q := by
      rw [← Measure.map_prod_map F R measurable_id hDc.measurable,Measure.map_id,hmap]
    have he' : (⟨(F.prod R).map (Prod.map id D),inferInstance⟩ : ProbabilityMeasure (ℝ × ℝ)) =
        ⟨(F.prod Q).map id,inferInstance⟩ := Subtype.ext (by
          change (F.prod R).map (Prod.map id D) = (F.prod Q).map id
          rw [he,Measure.map_id])
    exact he' ▸ hj.tendsto
  have hrem := shapeOracle_linearization (show 0 < α by linarith) s
  have hpair : TendstoInMeasure P (fun n ω ↦ (X n ω,Z n ω)-(X n ω,D (Y n ω)))
      atTop (fun _ ↦ (0,0)) := by
    have h0 : TendstoInMeasure P (fun (_ : ℕ) (_ : Ω) ↦ (0:ℝ)) atTop (fun _ ↦ 0) :=
      tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const)
        (ae_of_all _ fun _ ↦ tendsto_const_nhds)
    have hh := pair_error_negligible h0 hrem
    convert hh using 1
    funext n ω
    ext <;> simp [X,Y,Z,D]
  have hX (n : ℕ) : AEMeasurable (X n) P :=
    (((endpointOracle s).measurable_estimate n).sub_const 1).aemeasurable.const_mul _
  have hZ (n : ℕ) : AEMeasurable (Z n) P :=
    (shapeOracle_limit (show 0 < α by linarith) s).forall_aemeasurable n
  have hk := limit_of_sub_tendstoInMeasure hj' (fun n ↦ (hX n).prodMk (hZ n)) hpair
  refine ⟨hk.forall_aemeasurable,((measurable_poissonRoot α).comp measurable_fst).prodMk
    measurable_snd |>.aemeasurable,?_⟩
  have he : ((poissonLaw α).prod Q).map (Prod.map (poissonRoot α) id) = F.prod Q := by
    rw [← Measure.map_prod_map (poissonLaw α) Q (measurable_poissonRoot α) measurable_id,
      Measure.map_id]
  have he' : (⟨(F.prod Q).map id,inferInstance⟩ : ProbabilityMeasure (ℝ × ℝ)) =
      ⟨((poissonLaw α).prod Q).map (Prod.map (poissonRoot α) id),inferInstance⟩ :=
    Subtype.ext (by
      change (F.prod Q).map id = ((poissonLaw α).prod Q).map (Prod.map (poissonRoot α) id)
      rw [Measure.map_id,he])
  exact he' ▸ hk.tendsto

/-- Mixed fractional and ordinary limit for every measurable sequence
of global maximizers on the library's entire fitted GPD domain. -/
theorem global_joint_limit (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : GlobalFits s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦
      (endpointScale α n*(endpointEstimate m n ω-1),
        rootNError (shapeEstimate m) α n ω))
      atTop (fun z : PoissonSpace × ℝ ↦ (poissonRoot α z.1,z.2)) (fun _ ↦ P)
      ((poissonLaw α).prod (gaussianReal 0 (α^2).toNNReal)) := by
  let := poissonLaw_probability α
  have he := endpoint_oracle_error_pending hα hα2 s m hm
  have hs := shape_oracle_error_pending hα hα2 s m hm
  have hh := pair_error_negligible he hs
  apply limit_of_sub_tendstoInMeasure (oracle_joint_limit hα hα2 s)
    (fun n ↦ (((endpointEstimate_measurable m n).sub_const 1).aemeasurable.const_mul _).prodMk
      (((shapeEstimate_measurable m n).sub_const α).aemeasurable.const_mul _))
  convert hh using 1
  funext n ω
  ext <;> simp [rootNError,smul_eq_mul] <;> ring

/-- Exact scale equivariance, including support contact and the
exponential member. -/
theorem density_scale_equiv {c x σ ξ : ℝ} (hc : 0 < c) :
    density (c*x) (c*σ) ξ = density x σ ξ/c := by
  have hs : 0 < c*σ ↔ 0 < σ := mul_pos_iff_of_pos_left hc
  have hx : 0 ≤ c*x ↔ 0 ≤ x := mul_nonneg_iff_of_pos_left hc
  have he : ξ*(c*x)/(c*σ) = ξ*x/σ := by
    by_cases h : σ=0
    · simp [h]
    · field_simp [hc.ne',h]
  have hξ : c*x=c*σ ↔ x=σ := mul_right_inj' hc.ne'
  unfold density
  by_cases hdom : 0<σ ∧ 0≤x ∧ -1≤ξ
  · have hdomC : 0<c*σ ∧ 0≤c*x ∧ -1≤ξ := ⟨hs.mpr hdom.1,hx.mpr hdom.2.1,hdom.2.2⟩
    rw [ite_eq_left hdomC,ite_eq_left hdom]
    by_cases hz : ξ=0
    · rw [ite_eq_left hz,ite_eq_left hz]
      have h : -(c*x)/(c*σ) = -x/σ := by field_simp [hc.ne',hdom.1.ne']
      rw [h]
      field_simp [hc.ne',hdom.1.ne']
    · rw [ite_eq_right hz,ite_eq_right hz]
      by_cases hbase : 0 < 1+ξ*x/σ
      · have hbaseC : 0 < 1+ξ*(c*x)/(c*σ) := by rw [he];exact hbase
        rw [ite_eq_left hbaseC,ite_eq_left hbase,he]
        field_simp [hc.ne',hdom.1.ne']
      · have hbaseC : ¬0 < 1+ξ*(c*x)/(c*σ) := by rw [he];exact hbase
        rw [ite_eq_right hbaseC,ite_eq_right hbase]
        by_cases hcontact : ξ=-1 ∧ x=σ
        · have hcontactC : ξ=-1 ∧ c*x=c*σ := ⟨hcontact.1,hξ.mpr hcontact.2⟩
          rw [ite_eq_left hcontactC,ite_eq_left hcontact]
          field_simp [hc.ne',hdom.1.ne']
        · have hcontactC : ¬(ξ=-1 ∧ c*x=c*σ) := fun h ↦ hcontact ⟨h.1,hξ.mp h.2⟩
          rw [ite_eq_right hcontactC,ite_eq_right hcontact,zero_div]
  · have hcnot : ¬(0<c*σ ∧ 0≤c*x ∧ -1≤ξ) :=
      fun h ↦ hdom ⟨hs.mp h.1,hx.mp h.2.1,h.2.2⟩
    simp [hdom,hcnot]

theorem likelihood_scale_equiv {n : ℕ} (x : Fin n → ℝ)
    {c : ℝ} (hc : 0 < c) (p : ℝ × ℝ) :
    fitLikelihood (fun i ↦ c*x i) (c*p.1,p.2) = fitLikelihood x p/c^n := by
  unfold fitLikelihood
  simp_rw [density_scale_equiv hc,div_eq_mul_inv,Finset.prod_mul_distrib,
    Finset.prod_const,Finset.card_univ,Fintype.card_fin,inv_pow]

/-- The full excess law at true endpoint distance c. -/
@[expose] noncomputable def scaledTruthLaw (c α : ℝ) : Measure ℝ :=
  (powerBetaLaw α).map (fun x ↦ c*x)

noncomputable def normalizeSample {c : ℝ} (hc : 0 < c)
    (s : IIDSample P (scaledTruthLaw c α)) : IIDSample P (powerBetaLaw α) where
  obs i := (fun y ↦ y/c) ∘ s.obs i
  independent := s.independent.comp (fun _ y ↦ y/c) (fun _ ↦ by fun_prop)
  law i := (show HasLaw (fun y ↦ y/c) (powerBetaLaw α) (scaledTruthLaw c α) from
    ⟨by fun_prop,by
      unfold scaledTruthLaw
      rw [Measure.map_map (by fun_prop) (by fun_prop)]
      have he : (fun y : ℝ ↦ y/c) ∘ (fun x : ℝ ↦ c*x) = id := by
        funext x
        simp only [Function.comp_apply,id_eq]
        field_simp
      rw [he,Measure.map_id]⟩).comp (s.law i)

noncomputable def normalizeEstimator (c : ℝ) (m : EstimatorSequence Ω (ℝ × ℝ)) :
    EstimatorSequence Ω (ℝ × ℝ) where
  estimate n ω := ((m.estimate n ω).1/c,(m.estimate n ω).2)
  measurable_estimate n := ((m.measurable_estimate n).fst.div_const c).prodMk
    (m.measurable_estimate n).snd

/-- Full-domain global maximization in the original excess units. -/
@[expose] def ScaledGlobalFits {c : ℝ} (s : IIDSample P (scaledTruthLaw c α))
    (m : EstimatorSequence Ω (ℝ × ℝ)) : Prop :=
  ∀ n > 0, ∀ᵐ ω ∂P, m.estimate n ω ∈ fitDomain ∧
    IsMaxOn (fitLikelihood (fun i : Fin n ↦ s.obs i ω)) fitDomain (m.estimate n ω)

theorem normalized_global_fits {c : ℝ} (hc : 0 < c)
    (s : IIDSample P (scaledTruthLaw c α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ScaledGlobalFits s m) :
    GlobalFits (normalizeSample hc s) (normalizeEstimator c m) := by
  intro n hn
  filter_upwards [hm n hn] with ω hw
  let p := m.estimate n ω
  let p' := (p.1/c,p.2)
  let x (i : Fin n) := s.obs i ω / c
  have hp : p' ∈ fitDomain := ⟨div_pos hw.1.1 hc,hw.1.2⟩
  change p' ∈ fitDomain ∧ IsMaxOn (fitLikelihood x) fitDomain p'
  refine ⟨hp,?_⟩
  intro q hq
  have hq' : (c*q.1,q.2) ∈ fitDomain := ⟨mul_pos hc hq.1,hq.2⟩
  have h := hw.2 hq'
  have hy : (fun i : Fin n ↦ c*x i) = fun i : Fin n ↦ s.obs i ω := by
    funext i
    dsimp [x]
    field_simp
  have hpp : (c*p'.1,p'.2)=p := by
    apply Prod.ext
    · dsimp [p']; field_simp
    · rfl
  change fitLikelihood (fun i : Fin n ↦ s.obs i ω) (c*q.1,q.2) ≤
    fitLikelihood (fun i : Fin n ↦ s.obs i ω) p at h
  rw [← hy,← hpp,likelihood_scale_equiv x hc q,likelihood_scale_equiv x hc p'] at h
  exact (div_le_div_iff_of_pos_right (pow_pos hc _)).mp h

/-- Mixed-rate limit at arbitrary positive true endpoint distance.
The scaled Poisson root corresponds to intensity α c^(-α) y^(α-1). -/
theorem global_joint_limit_scaled {c : ℝ} (hc : 0 < c)
    (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (scaledTruthLaw c α)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : ScaledGlobalFits s m) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n ω ↦
      (endpointScale α n*(endpointEstimate m n ω-c),
        rootNError (shapeEstimate m) α n ω))
      atTop (fun z : PoissonSpace × ℝ ↦ (c*poissonRoot α z.1,z.2)) (fun _ ↦ P)
      ((poissonLaw α).prod (gaussianReal 0 (α^2).toNNReal)) := by
  let := poissonLaw_probability α
  have h := global_joint_limit hα hα2 (normalizeSample hc s) (normalizeEstimator c m)
    (normalized_global_fits hc s m hm)
  have hmap := h.continuous_comp (g:=fun p : ℝ × ℝ ↦ (c*p.1,p.2))
    ((continuous_const.mul continuous_fst).prodMk continuous_snd)
  refine hmap.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  apply Prod.ext
  · change c*(endpointScale α n*(endpointEstimate (normalizeEstimator c m) n ω-1)) =
      endpointScale α n*(endpointEstimate m n ω-c)
    have he : endpointEstimate (normalizeEstimator c m) n ω = endpointEstimate m n ω/c := by
      unfold endpointEstimate normalizeEstimator chart
      by_cases h : (m.estimate n ω).2=0
      · simp [h]
      · field_simp [hc.ne',h]
    rw [he]
    field_simp [hc.ne']
  · rfl


end Asymptotics.Endpoint.GPDJoint

end
