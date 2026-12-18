module

public import Asymptotics.Endpoint.GPDJoint
import all Asymptotics.Endpoint.GPDJoint
public import Asymptotics.Endpoint.RareWindowMixed
import all Asymptotics.Threshold.JumpJoint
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

/-- Fixed-window crossing is a strict threshold of a bounded marked sum.
The cap converts support violations into positive marks larger than
the threshold, rather than taking a real log at contact. -/
theorem cut_crossing_as_mark_sum (hα : 1 < α) (s : IIDSample P (powerBetaLaw α))
    (n M : ℕ) (v t : ℝ) {C : ℕ}
    (hH : 0 < (α*(M:ℝ)^(α-1)+t)/(α-1))
    (hC : (α*(M:ℝ)^(α-1)+t)/(α-1) < C) :
    sampleCutCrossing s n M v t =
      {ω | (α*(M:ℝ)^(α-1)+t)/(α-1) <
        ∑ i ∈ Finset.range n, (Ioc (0:ℝ) (M:ℝ)).indicator (cappedInverse C v)
          (endpointScale α n * (distanceSample s).obs i ω)} := by
  classical
  let H := (α*(M:ℝ)^(α-1)+t)/(α-1)
  ext ω
  let A := (Finset.range n).filter (fun i ↦ sampleDistance s n i ω ∈ Ioc (0:ℝ) (M:ℝ))
  let y := fun i ↦ sampleDistance s n i ω
  have he (f : ℝ → ℝ) : ∑ i ∈ A, f (y i) = sampleWindowSum s n M f ω := by
    unfold A
    rw [Finset.sum_filter]
    unfold sampleWindowSum
    apply Finset.sum_congr rfl
    intro i _
    by_cases hi : y i ∈ Ioc (0:ℝ) (M:ℝ)
    · rw [ite_eq_left hi,indicator_of_mem hi]
    · rw [ite_eq_right hi,indicator_of_notMem hi]
  have hbad : (∃ i < n, y i ∈ Ioc (0:ℝ) (M:ℝ) ∧ y i+v ≤ 0) ↔
      (∃ i ∈ A, y i+v ≤ 0) := by simp [A,y,and_assoc]
  change ((∃ i < n, y i ∈ Ioc (0:ℝ) (M:ℝ) ∧ y i+v ≤ 0) ∨
    t < (α-1)*sampleWindowSum s n M (fun y ↦ (y+v)⁻¹) ω - α*(M:ℝ)^(α-1)) ↔
    H < sampleWindowSum s n M (cappedInverse C v) ω
  rw [hbad,← he,← he]
  have hh : t < (α-1)*(∑ i ∈ A, (y i+v)⁻¹) - α*(M:ℝ)^(α-1) ↔
      H < ∑ i ∈ A, (y i+v)⁻¹ := by
    unfold H
    rw [div_lt_iff₀ (sub_pos.mpr hα)]
    constructor <;> intro h <;> linarith
  rw [hh]
  exact cappedInverse_crossing A y hH hC


/-- The finite-window mixed characteristic limit. The finite-sample
factorization error is controlled by rare score mass, not by treating
the threshold event as an extreme-rank event. -/
theorem fixed_window_mixed_limit (hα : 1 < α) (s : IIDSample P (powerBetaLaw α))
    (M : ℕ) (hM : 0 < M) (v t u : ℝ)
    (ht : 0 < α*(M:ℝ)^(α-1)+t) :
    let Q := gaussianReal 0 ((α^2)⁻¹ : ℝ).toNNReal
    Tendsto (fun n ↦ ∫ ω in sampleCutCrossing s n M v t,
      Complex.exp ((↑⟪normalizedScore (distanceSample s) (distanceScore α) n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 (((poissonLaw α).real (poissonCutCrossing α M v t):ℂ)*charFun Q u)) := by
  let := distanceLaw_probability (show 0 < α by linarith)
  let H := (α*(M:ℝ)^(α-1)+t)/(α-1)
  have hH : 0 < H := div_pos ht (sub_pos.mpr hα)
  obtain ⟨C,hC⟩ := exists_nat_gt H
  let w (n : ℕ) (d : ℝ) := (Ioc (0:ℝ) (M:ℝ)).indicator (cappedInverse C v)
    (endpointScale α n*d)
  have hw (n : ℕ) : Measurable (w n) :=
    ((measurable_cappedInverse C v).indicator measurableSet_Ioc).comp (by fun_prop)
  let r := endpointScale α
  let b (n : ℕ) := (M:ℝ)/r n
  have hmass : Tendsto (fun (n : ℕ) ↦ (n:ℝ)*(distanceLaw α).real (Iic (b n)))
      atTop (𝓝 ((M:ℝ)^α)) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [(endpointScale_tendsto_atTop (show 0 < α by linarith)).eventually
      (eventually_gt_atTop (M:ℝ)),eventually_gt_atTop (0:ℕ)] with n hn hn0
    have hr : 0 < r n := Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn0) _
    have hb : 0 < b n := div_pos (Nat.cast_pos.mpr hM) hr
    have hb1 : b n ≤ 1 := (div_le_one₀ hr).mpr hn.le
    change (M:ℝ)^α = (n:ℝ)*(distanceLaw α).real (Iic (b n))
    rw [← cdf_eq_real,distance_cdf hα hb hb1]
    unfold b
    rw [Real.div_rpow (Nat.cast_nonneg _) hr.le]
    unfold r endpointScale
    rw [← Real.rpow_mul (Nat.cast_nonneg _),
      inv_mul_cancel₀ (show α ≠ 0 by linarith),Real.rpow_one]
    field_simp [Nat.cast_ne_zero.mpr hn0.ne']
  have hzero : ∀ᶠ n in atTop, ∀ d ∉ Iic (b n), w n d = 0 := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn d hd
    have hr : 0 < r n := Real.rpow_pos_of_pos (Nat.cast_pos.mpr hn) _
    refine indicator_of_notMem (fun h ↦ hd ((le_div_iff₀ hr).mpr ?_)) _
    have hh : r n*d ≤ M := h.2
    linarith
  have hE (n : ℕ) := cut_crossing_as_mark_sum hα s n M v t hH hC
  have hev := fixed_window_crossing_limit hα s M v t ht
  simp_rw [hE] at hev ⊢
  exact score_window_mixed (distanceSample s) (distanceScore_measurable α)
    (distanceScore_memLp (show 0 < α by linarith)) (distanceScore_limit (show 0 < α by linarith) s)
    (fun _ ↦ measurableSet_Iic) hmass hw hzero (fun _ ↦ H) hev u


/-- The finite-window positive-threshold event implies the full
crossing, except on the existing compensated-tail error event. -/
theorem cut_crossing_ae_subset (hα : 1 < α) (s : IIDSample P (powerBetaLaw α))
    (M : ℕ) (v ε : ℝ) (hM : |v| ≤ (M:ℝ)) :
    ∀ᶠ n : ℕ in atTop, sampleCutCrossing s n M v ε ≤ᵐ[P]
      crossingEvent s n v ∪ sampleCutError s n M v ε := by
  filter_upwards [(endpointScale_tendsto_atTop (show 0 < α by linarith)).eventually
    (eventually_gt_atTop (|v|+1)),eventually_gt_atTop (0:ℕ)] with n hn hn0
  have hr : 0 < endpointScale α n := by linarith [abs_nonneg v]
  have hr' : 0 < endpointScale α n+v := by linarith [neg_abs_le v]
  have he := sampleLocal_crossing_eq s v hr hr'
  filter_upwards [sampleDistance_ae_pos (show 0 < α by linarith) s hn0] with ω hw
  intro h
  by_cases herr : ω ∈ sampleCutError s n M v ε
  · exact Or.inr herr
  · left
    rw [he]
    change ((∃ i < n, sampleDistance s n i ω+v ≤ 0) ∨ 0 < sampleLocalScore s n v ω)
    change ((∃ i < n, sampleDistance s n i ω ∈ Ioc (0:ℝ) (M:ℝ) ∧
      sampleDistance s n i ω+v ≤ 0) ∨ ε < sampleCutScore s n M v ω) at h
    rw [sampleCut_bad_eq s n M v hM ω hw] at h
    rcases h with hbad | hscore
    · exact Or.inl hbad
    · right
      have herr' : |sampleLocalScore s n v ω-sampleCutScore s n M v ω| < ε :=
        lt_of_not_ge herr
      linarith [(abs_lt.mp herr').1]

/-- Measurability of cut crossing follows from its bounded mark representation. -/
theorem cut_crossing_nullMeasurable (hα : 1 < α) (s : IIDSample P (powerBetaLaw α))
    (n M : ℕ) (v t : ℝ) (ht : 0 < α*(M:ℝ)^(α-1)+t) :
    NullMeasurableSet (sampleCutCrossing s n M v t) P := by
  let H := (α*(M:ℝ)^(α-1)+t)/(α-1)
  have hH : 0 < H := div_pos ht (sub_pos.mpr hα)
  obtain ⟨C,hC⟩ := exists_nat_gt H
  rw [cut_crossing_as_mark_sum hα s n M v t hH hC]
  apply nullMeasurableSet_lt aemeasurable_const
  apply Finset.aemeasurable_fun_sum
  intro i _
  exact ((measurable_cappedInverse C v).indicator measurableSet_Ioc).comp_aemeasurable
    (((distanceSample s).law i).aemeasurable.const_mul _)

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

/-- Difference of two restricted bounded integrals: one-sided inclusion
up to a rare error and the difference of event probabilities suffice. -/
theorem mixed_integral_diff_bound {E F H : Set Ω} (hE : NullMeasurableSet E P)
    (hF : NullMeasurableSet F P) {g : Ω → ℂ} (hg : AEMeasurable g P)
    (hg1 : ∀ ω, ‖g ω‖ ≤ 1) (hsub : E ≤ᵐ[P] F ∪ H) :
    ‖(∫ ω in F,g ω ∂P)-(∫ ω in E,g ω ∂P)‖ ≤ P.real F-P.real E+2*P.real H := by
  have hgi : Integrable g P :=
    ⟨hg.aestronglyMeasurable,HasFiniteIntegral.of_bounded (ae_of_all _ hg1)⟩
  have he : E \ F ≤ᵐ[P] H := by
    filter_upwards [hsub] with ω hω hw
    rcases hω hw.1 with h | h
    · exact (hw.2 h).elim
    · exact h
  have hErr : P.real (E \ F) ≤ P.real H := ENNReal.toReal_mono (measure_ne_top _ _) (measure_mono_ae he)
  have hEF := measureReal_inter_add_sdiff₀ (μ:=P) (s:=E) hF
  have hFE := measureReal_inter_add_sdiff₀ (μ:=P) (s:=F) hE
  rw [inter_comm F E] at hFE
  have hpoint (ω : Ω) : ‖F.indicator g ω-E.indicator g ω‖ ≤
      (F \ E).indicator (fun _ ↦ (1:ℝ)) ω+(E \ F).indicator (fun _ ↦ (1:ℝ)) ω := by
    by_cases h₁ : ω ∈ F <;> by_cases h₂ : ω ∈ E <;>
      simp [h₁,h₂,hg1 ω]
  have hi : Integrable (fun ω ↦ ‖F.indicator g ω-E.indicator g ω‖) P :=
    ((hgi.indicator₀ hF).sub (hgi.indicator₀ hE)).norm
  have hI : Integrable (fun ω ↦ (F \ E).indicator (fun _ ↦ (1:ℝ)) ω+
      (E \ F).indicator (fun _ ↦ (1:ℝ)) ω) P :=
    ((integrable_const _).indicator₀ (hF.diff hE)).add
      ((integrable_const _).indicator₀ (hE.diff hF))
  rw [← integral_indicator₀ hF,← integral_indicator₀ hE,
    ← integral_sub (hgi.indicator₀ hF) (hgi.indicator₀ hE)]
  calc
    _ ≤ ∫ ω, ‖F.indicator g ω-E.indicator g ω‖ ∂P := norm_integral_le_integral_norm _
    _ ≤ ∫ ω, ((F \ E).indicator (fun _ ↦ (1:ℝ)) ω+(E \ F).indicator (fun _ ↦ (1:ℝ)) ω) ∂P :=
      integral_mono hi hI hpoint
    _ = P.real (F \ E)+P.real (E \ F) := by
      rw [integral_add ((integrable_const _).indicator₀ (hF.diff hE))
        ((integrable_const _).indicator₀ (hE.diff hF)),
        integral_indicator₀ (hF.diff hE),integral_indicator₀ (hE.diff hF)]
      simp [measureReal_def]
    _ ≤ _ := by linarith


/-- Passing from the bounded window to the full monotone crossing
preserves the mixed characteristic limit. -/
theorem oracle_mixed_char_limit (hα : 1 < α) (hα2 : α < 2)
    (s : IIDSample P (powerBetaLaw α)) (v u : ℝ) :
    let Q := gaussianReal 0 ((α^2)⁻¹ : ℝ).toNNReal
    Tendsto (fun n ↦ ∫ ω in ((fun ω ↦ endpointScale α n*((endpointOracle s).estimate n ω-1)) ⁻¹' Ioi v),
      Complex.exp ((↑⟪normalizedScore (distanceSample s) (distanceScore α) n ω,u⟫ : ℂ)*Complex.I) ∂P)
      atTop (𝓝 (((poissonLaw α).real (poissonCrossing α (poissonScoreLimit α) v):ℂ)*charFun Q u)) := by
  let Q := gaussianReal 0 ((α^2)⁻¹ : ℝ).toNNReal
  let L := (poissonLaw α).real (poissonThresholdCrossing α v 0)
  let F (n : ℕ) := (fun ω ↦ endpointScale α n*((endpointOracle s).estimate n ω-1)) ⁻¹' Ioi v
  let g (n : ℕ) (ω : Ω) :=
    Complex.exp ((↑⟪normalizedScore (distanceSample s) (distanceScore α) n ω,u⟫ : ℂ)*Complex.I)
  let z := (L:ℂ)*charFun Q u
  have hF : Tendsto (fun n ↦ P.real (F n)) atTop (𝓝 L) := by
    have ht := powerBeta_crossing_prob_limit hα hα2 s v
    refine ht.congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (measureReal_congr (oracle_crossing_ae hα s hn v)).symm
  have hg (n : ℕ) : AEMeasurable (g n) P :=
    (show Measurable (fun x : ℝ ↦ Complex.exp ((↑⟪x,u⟫:ℂ)*Complex.I)) by fun_prop).comp_aemeasurable
      ((distanceScore_limit (show 0 < α by linarith) s).forall_aemeasurable n)
  have hg1 (n : ℕ) (ω : Ω) : ‖g n ω‖ ≤ 1 := by simp [g,Complex.norm_exp]
  change Tendsto (fun n ↦ ∫ ω in F n,g n ω ∂P) atTop (𝓝 z)
  rw [Metric.tendsto_nhds]
  intro η hη
  let δ := η/10
  have hδ : 0 < δ := by dsimp [δ]; positivity
  let e (k : ℕ) : ℝ := 1/((k+1:ℕ):ℝ)
  have he : Tendsto e atTop (𝓝 0) := by
    have hh : Tendsto (fun k : ℕ ↦ ((k+1:ℕ):ℝ)) atTop atTop :=
      tendsto_natCast_atTop_atTop.comp (tendsto_add_atTop_nat 1)
    have hh' := hh.inv_tendsto_atTop
    change Tendsto (fun k : ℕ ↦ (((k+1:ℕ):ℝ))⁻¹) atTop (𝓝 0) at hh'
    simpa [e,one_div] using hh'
  have hthr := poissonThresholdCrossing_zero_continuous hα hα2 v he
  obtain ⟨k,hk⟩ := ((Metric.tendsto_nhds.mp hthr) δ hδ).exists
  let ε := e k
  have hε : 0 < ε := by dsimp [ε,e]; positivity
  have hθ : |(poissonLaw α).real (poissonThresholdCrossing α v ε)-L| < δ := by
    simpa only [Real.dist_eq,L,ε] using hk
  have hcut := poissonCutCrossing_limit hα hα2 v ε
  have herror := cutErrorBound_dyadic_limit hα hα2 v ε
  have hp : Tendsto (fun q : ℕ ↦ ((2^q:ℕ):ℝ)) atTop atTop :=
    tendsto_natCast_atTop_atTop.comp (tendsto_pow_atTop_atTop_of_one_lt (by norm_num))
  obtain ⟨q,hq₁,hq₂,hq₃⟩ := (((Metric.tendsto_nhds.mp hcut) δ hδ).and
    ((herror.eventually (Iio_mem_nhds hδ)).and
      (hp.eventually (eventually_gt_atTop (2*|v|+1))))).exists
  let M : ℕ := 2^q
  have hM : 0 < M := by dsimp [M]; positivity
  have hMv : 2*|v| ≤ (M:ℝ) := by
    change 2*|v|+1 < (M:ℝ) at hq₃
    linarith
  have hMsmall : |v| ≤ (M:ℝ) := by linarith [abs_nonneg v]
  have hMp : 0 < α*(M:ℝ)^(α-1)+ε := by positivity
  let Lc := (poissonLaw α).real (poissonCutCrossing α M v ε)
  have hLc : |Lc-L| < 2*δ := by
    have hh : |Lc-(poissonLaw α).real (poissonThresholdCrossing α v ε)| < δ := by
      simpa only [Real.dist_eq,Lc,M] using hq₁
    rw [show Lc-L = (Lc-(poissonLaw α).real (poissonThresholdCrossing α v ε))+
      ((poissonLaw α).real (poissonThresholdCrossing α v ε)-L) by ring]
    exact (abs_add_le _ _).trans_lt (by linarith)
  have hErr : cutErrorBound α M v ε < δ := hq₂
  let E (n : ℕ) := sampleCutCrossing s n M v ε
  let H (n : ℕ) := sampleCutError s n M v ε
  let zc := (Lc:ℂ)*charFun Q u
  have hE := fixed_window_crossing_limit hα s M v ε hMp
  have hEmix := fixed_window_mixed_limit hα s M hM v ε u hMp
  have hzc : ‖zc-z‖ < 2*δ := by
    change ‖(Lc:ℂ)*charFun Q u-(L:ℂ)*charFun Q u‖ < _
    rw [← sub_mul,← Complex.ofReal_sub,norm_mul,Complex.norm_real,Real.norm_eq_abs]
    exact (mul_le_mul_of_nonneg_left (norm_charFun_le_one u) (abs_nonneg (Lc-L))).trans_lt
      (by simpa using hLc)
  filter_upwards [(Metric.tendsto_nhds.mp hF) δ hδ,
    (Metric.tendsto_nhds.mp hE) δ hδ,(Metric.tendsto_nhds.mp hEmix) δ hδ,
    sampleCutError_prob_bound hα hα2 s hM hMv hε,
    cut_crossing_ae_subset hα s M v ε hMsmall,eventually_gt_atTop (0:ℕ)] with n hnF hnE hnMix hnErr hnsub hn
  have hfsub : E n ≤ᵐ[P] (F n) ∪ H n := by
    filter_upwards [hnsub,oracle_crossing_ae hα s hn v] with ω hw heq
    intro hω
    rcases hw hω with h | h
    · exact Or.inl (heq.mpr h)
    · exact Or.inr h
  have hFmeas : NullMeasurableSet (F n) P :=
    (((((endpointOracle s).measurable_estimate n).sub_const 1).const_mul _)
      measurableSet_Ioi).nullMeasurableSet
  have hdiff := mixed_integral_diff_bound
    (cut_crossing_nullMeasurable hα s n M v ε hMp) hFmeas (hg n) (hg1 n) hfsub
  have hnF' : |P.real (F n)-L| < δ := by simpa only [Real.dist_eq] using hnF
  have hnE' : |P.real (E n)-Lc| < δ := by simpa only [Real.dist_eq,E,Lc] using hnE
  have hnMix' : ‖(∫ ω in E n,g n ω ∂P)-zc‖ < δ := by
    simpa only [dist_eq_norm,E,g,zc,Lc] using hnMix
  have herr : P.real (H n) < δ := hnErr.trans_lt hErr
  have hdiff' : ‖(∫ ω in F n,g n ω ∂P)-(∫ ω in E n,g n ω ∂P)‖ < 6*δ := by
    linarith [(abs_lt.mp hnF').2,(abs_lt.mp hnE').1,(abs_lt.mp hLc).1]
  rw [dist_eq_norm]
  calc
    _ ≤ ‖(∫ ω in F n,g n ω ∂P)-(∫ ω in E n,g n ω ∂P)‖+
        ‖(∫ ω in E n,g n ω ∂P)-zc‖+‖zc-z‖ := by
      rw [show (∫ ω in F n,g n ω ∂P)-z =
        ((∫ ω in F n,g n ω ∂P)-(∫ ω in E n,g n ω ∂P))+((∫ ω in E n,g n ω ∂P)-zc)+(zc-z) by ring]
      exact (norm_add_le _ _).trans (add_le_add (norm_add_le _ _) le_rfl)
    _ < η := by dsimp [δ] at *; linarith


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
