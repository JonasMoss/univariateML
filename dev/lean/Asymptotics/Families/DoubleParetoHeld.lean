module

public import Asymptotics.ExpFamily.Families.Held
public import Asymptotics.ExpFamily.DataTransform
public import Asymptotics.Held.CoordinateGeneral
public import UnivariateML.Family.DoublePareto
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.MeasureTheory.Measure.OpenPos
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix InnerProductSpace
open scoped ENNReal NNReal InnerProductSpace

namespace Asymptotics.DoubleParetoHeld

abbrev Parameter := EuclideanSpace ℝ (Fin 2)
def domain : Set Parameter := {p | 0 < p 0 ∧ 0 < p 1}

noncomputable def statistic (y : ℝ) : Parameter := WithLp.toLp 2 ![-max (-y) 0,-max y 0]

theorem statistic_continuous : Continuous statistic := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i <;> simp [statistic] <;> fun_prop

theorem stat_inner (y : ℝ) (p : Parameter) :
    ⟪statistic y,p⟫_ℝ = -p 0*max (-y) 0-p 1*max y 0 := by
  simp [statistic,PiLp.inner_apply,Fin.sum_univ_two]; ring

noncomputable def partition (p : Parameter) : ℝ := -Real.log (p 0*p 1/(p 0+p 1))

noncomputable def logDensity (y : ℝ) (p : Parameter) : ℝ :=
  UnivariateML.DoublePareto.objective (max (-y) 0) (max y 0) (p 0) (p 1)

theorem logDensity_eq (y : ℝ) (p : Parameter) :
    logDensity y p = ⟪statistic y,p⟫_ℝ-partition p := by
  rw [stat_inner]
  unfold logDensity partition UnivariateML.DoublePareto.objective
  ring

theorem exp_left {p : Parameter} (hp : p ∈ domain) {y : ℝ} (hy : y ≤ 0) :
    Real.exp (logDensity y p) = (p 0*p 1/(p 0+p 1))*Real.exp (p 0*y) := by
  have h0 := hp.1
  have h1 := hp.2
  unfold logDensity UnivariateML.DoublePareto.objective
  rw [max_eq_left (neg_nonneg.mpr hy),max_eq_right hy,mul_zero,sub_zero]
  rw [show Real.log (p 0*p 1/(p 0+p 1))-p 0*(-y) =
    Real.log (p 0*p 1/(p 0+p 1))+p 0*y by ring,Real.exp_add,Real.exp_log (by positivity)]

theorem exp_right {p : Parameter} (hp : p ∈ domain) {y : ℝ} (hy : 0 ≤ y) :
    Real.exp (logDensity y p) = (p 0*p 1/(p 0+p 1))*Real.exp (-p 1*y) := by
  have h0 := hp.1
  have h1 := hp.2
  unfold logDensity UnivariateML.DoublePareto.objective
  rw [max_eq_right (neg_nonpos.mpr hy),max_eq_left hy,mul_zero,sub_zero,sub_eq_add_neg,
    Real.exp_add,Real.exp_log (by positivity),neg_mul]

theorem normalized {p : Parameter} (hp : p ∈ domain) :
    (∫⁻ y, ENNReal.ofReal (Real.exp (logDensity y p))) = 1 := by
  have ha : 0 < p 0 := hp.1
  have hb : 0 < p 1 := hp.2
  let C := p 0*p 1/(p 0+p 1)
  have hC : 0 < C := by dsimp [C]; positivity
  have hl : (∫⁻ y in Iic (0:ℝ), ENNReal.ofReal (Real.exp (logDensity y p))) =
      ENNReal.ofReal (C/p 0) := by
    rw [lintegral_congr_ae (f := fun y ↦ ENNReal.ofReal (Real.exp (logDensity y p)))
      (g := fun y ↦ ENNReal.ofReal (C*Real.exp (p 0*y))) (by
        filter_upwards [ae_restrict_mem measurableSet_Iic] with y hy
        rw [exp_left hp hy])]
    rw [← ofReal_integral_eq_lintegral_ofReal]
    · rw [integral_const_mul,integral_exp_mul_Iic ha, mul_zero,Real.exp_zero]
      congr 1
      ring
    · exact (integrableOn_exp_mul_Iic ha 0).const_mul C
    · exact ae_of_all _ fun _ ↦ by positivity
  have hr : (∫⁻ y in Ioi (0:ℝ), ENNReal.ofReal (Real.exp (logDensity y p))) =
      ENNReal.ofReal (C/p 1) := by
    rw [lintegral_congr_ae (f := fun y ↦ ENNReal.ofReal (Real.exp (logDensity y p)))
      (g := fun y ↦ ENNReal.ofReal (C*Real.exp (-p 1*y))) (by
        filter_upwards [ae_restrict_mem measurableSet_Ioi] with y hy
        rw [exp_right hp hy.le])]
    rw [← ofReal_integral_eq_lintegral_ofReal]
    · rw [integral_const_mul,integral_exp_mul_Ioi (neg_neg_of_pos hb),mul_zero,Real.exp_zero]
      congr 1
      ring
    · exact (integrableOn_exp_mul_Ioi (neg_neg_of_pos hb) 0).const_mul C
    · exact ae_of_all _ fun _ ↦ by positivity
  rw [← lintegral_add_compl _ measurableSet_Iic,compl_Iic,hl,hr,
    ← ENNReal.ofReal_add (by positivity) (by positivity)]
  have he : C/p 0+C/p 1=1 := by dsimp [C]; field_simp; ring
  rw [he,ENNReal.ofReal_one]

noncomputable def model : ExpFamily.Model ℝ 2 where
  base := volume
  statistic := statistic
  measurable_statistic := statistic_continuous.measurable
  domain := domain
  isOpen_domain := (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 0)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1))
  convex_domain := by
    intro p hp q hq a b ha hb hab
    have H (i : Fin 2) (hp : 0 < p i) (hq : 0 < q i) : 0 < a*p i+b*q i := by
      rcases eq_or_lt_of_le ha with rfl | h
      · have : b=1 := by linarith
        simpa [this] using hq
      · exact add_pos_of_pos_of_nonneg (mul_pos h hp) (mul_nonneg hb hq.le)
    exact ⟨H 0 hp.1 hq.1,H 1 hp.2 hq.2⟩
  partition := partition
  normalized p hp := by simp_rw [← logDensity_eq]; exact normalized hp

theorem model_logDensity (x : ℝ) (p : Parameter) : model.logDensity x p = logDensity x p :=
  (logDensity_eq x p).symm

theorem minimal {p : Parameter} (hp : p ∈ domain) : model.MinimalAt p := by
  letI := model.isProbabilityMeasure_law hp
  apply Matrix.posDef_iff_dotProduct_mulVec.mpr
  constructor
  · change (model.information p).IsHermitian
    rw [Matrix.isHermitian_iff_isSelfAdjoint]
    unfold IsSelfAdjoint ExpFamily.Model.information
    apply (Matrix.toEuclideanCLM (n := Fin 2) (𝕜 := ℝ)).injective
    change Matrix.toEuclideanCLM (𝕜 := ℝ) (star (model.information p)) =
      Matrix.toEuclideanCLM (𝕜 := ℝ) (model.information p)
    rw [map_star]
    unfold ExpFamily.Model.information
    rw [StarAlgEquiv.apply_symm_apply,ContinuousLinearMap.star_eq_adjoint]
    ext x : 1
    apply ext_inner_right ℝ
    intro y
    simp only [ContinuousLinearMap.adjoint_inner_left,continuousLinearMapOfBilin_apply]
    rw [real_inner_comm]
    simp only [continuousLinearMapOfBilin_apply]
    exact covarianceBilin_comm _ _
  · intro x hx
    let v : Parameter := WithLp.toLp 2 x
    rw [← Matrix.inner_toEuclideanCLM,real_inner_comm]
    change 0 < ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (model.information p) v,v⟫_ℝ
    rw [model.information_form hp]
    apply lt_of_le_of_ne' (variance_nonneg _ _)
    intro hz
    have hm := (model.directional_partition_moments hp v).1
    have hae := ae_eq_integral_of_variance_eq_zero hm hz
    have hac : (volume : Measure ℝ) ≪ model.law p := by
      apply withDensity_absolutelyContinuous'
      · exact ((statistic_continuous.inner (continuous_const (y := p))).sub (continuous_const (y := partition p))).measurable.exp.ennreal_ofReal.aemeasurable
      · exact Eventually.of_forall fun _ ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
    have hc : Continuous (model.projection v) := statistic_continuous.inner continuous_const
    have he := Measure.eq_of_ae_eq (hac.ae_eq hae) hc continuous_const
    have h0 := congrFun he 0
    have h1 := congrFun he 1
    have h2 := congrFun he (-1)
    change ⟪statistic 0,v⟫_ℝ = _ at h0
    change ⟪statistic 1,v⟫_ℝ = _ at h1
    change ⟪statistic (-1),v⟫_ℝ = _ at h2
    rw [stat_inner] at h0 h1 h2
    norm_num at h0 h1 h2
    apply hx
    funext i
    fin_cases i
    · change v 0=0; linarith
    · change v 1=0; linarith

theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (model.law p))
    (m : EstimatorSequence Ω Parameter) (hm : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (model.information p) :=
  by
    apply model.mle_limit hp (minimal hp) sample m
    have h : model.logDensity = logDensity := funext fun x ↦ funext (model_logDensity x)
    rw [h]
    exact hm


/-- Physical positive observations with a fixed scale c, as the pushforward
of the two-piece exponential law by y ↦ c exp y. -/
noncomputable def physicalLaw (c : ℝ) (p : Parameter) : Measure ℝ :=
  (model.law p).map (fun y ↦ c*Real.exp y)

noncomputable def physicalLogDensity (c x : ℝ) (p : Parameter) : ℝ :=
  logDensity (Real.log (x/c)) p-Real.log x

noncomputable def encodeSample {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {c : ℝ} (hc : 0 < c) {p : Parameter} (sample : IIDSample P (physicalLaw c p)) :
    IIDSample P (model.law p) := by
  have he : (physicalLaw c p).map (fun x ↦ Real.log (x/c)) = model.law p := by
    unfold physicalLaw
    rw [Measure.map_map (by fun_prop) (by fun_prop)]
    rw [show (fun x : ℝ ↦ Real.log (x/c)) ∘ (fun y : ℝ ↦ c*Real.exp y) = id by
      funext x
      change Real.log (c*Real.exp x/c) = x
      rw [show c*Real.exp x/c=Real.exp x by field_simp,Real.log_exp],Measure.map_id]
  let s := sample.mapObservations (e := fun x ↦ Real.log (x/c)) (by fun_prop)
  exact ⟨s.obs,s.independent,fun i ↦ he ▸ s.law i⟩

theorem physical_affine_mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {c : ℝ} (hc : 0 < c)
    (b : Parameter) (A : EuclideanSpace ℝ (Fin k) →L[ℝ] Parameter) (hA : Function.Injective A)
    {q : EuclideanSpace ℝ (Fin k)} (hp : b+A q ∈ domain)
    (sample : IIDSample P (physicalLaw c (b+A q)))
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun x z ↦ physicalLogDensity c x (b+A z)) (model.affineSlice b A).domain m) :
    Consistent P m.estimate q ∧ Efficient P m.estimate q ((model.affineSlice b A).information q) := by
  let s := encodeSample hc sample
  let t : IIDSample P ((model.affineSlice b A).law q) :=
    ⟨s.obs,s.independent,fun i ↦ by rw [model.affineSlice_law]; exact s.law i⟩
  apply model.affineSlice_mle_limit_original b A hp (minimal hp) hA t m
  have h := (ExpFamily.maximizesInProbability_iff_add sample
    (L := fun x z ↦ logDensity (Real.log (x/c)) (b+A z))
    (c := fun x ↦ -Real.log x) (fun x z hz ↦ by simp [physicalLogDensity,sub_eq_add_neg]) m).mp hm
  unfold MaximizesInProbability sampleLogLikelihood at *
  have ho (i : ℕ) (ω : Ω) : t.obs i ω = Real.log (sample.obs i ω/c) := by
    change (encodeSample hc sample).obs i ω = _
    unfold encodeSample
    rfl
  simp only [ho,model_logDensity]
  exact h

theorem physical_mle_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P] {c : ℝ} (hc : 0 < c)
    {p : Parameter} (hp : p ∈ domain) (sample : IIDSample P (physicalLaw c p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample (physicalLogDensity c) domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (model.information p) := by
  apply mle_limit hp (encodeSample hc sample) m
  have h := (ExpFamily.maximizesInProbability_iff_add sample
    (L := fun x z ↦ logDensity (Real.log (x/c)) z)
    (c := fun x ↦ -Real.log x) (fun x z hz ↦ by simp [physicalLogDensity,sub_eq_add_neg]) m).mp hm
  unfold MaximizesInProbability sampleLogLikelihood at *
  have ho (i : ℕ) (ω : Ω) : (encodeSample hc sample).obs i ω = Real.log (sample.obs i ω/c) := by
    unfold encodeSample
    rfl
  simpa only [ho] using h

end Asymptotics.DoubleParetoHeld
