module

public import Asymptotics.Families.LocalRootConcave
public import Asymptotics.ExpFamily.Families.Held
public import UnivariateML.Family.Fatigue

import all Asymptotics.ExpFamily.Normal
import all Asymptotics.ExpFamily.Held.Basic
import all Asymptotics.ExpFamily.Families.Held
import Mathlib.MeasureTheory.Function.JacobianOneDim

set_option linter.style.header false
set_option linter.unusedSectionVars false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real Matrix
open Asymptotics.ExpFamily Asymptotics.ExpFamily.Held

namespace Asymptotics.FatigueHeldAlphaLocal

local notation "V" => EuclideanSpace ℝ (Fin 1)
local notation "W" => EuclideanSpace ℝ (Fin 2)

noncomputable section

/-- Standardized residual for the Birnbaum–Saunders law with scale held. -/
def residual (b t : ℝ) : ℝ := (t-b)/sqrt (t*b)

theorem residual_sq {b t : ℝ} (hb : 0 < b) (ht : 0 < t) :
    residual b t ^ 2 = t/b+b/t-2 := by
  rw [residual,div_pow,sq_sqrt (mul_nonneg ht.le hb.le)]
  field_simp
  ring

/-- Positive-excess parameterization of the normal residual law. -/
def excess (b z : ℝ) : ℝ := b*((z+sqrt (z^2+4))/2)^2

theorem excess_pos {b : ℝ} (hb : 0 < b) (z : ℝ) : 0 < excess b z := by
  have h : |z| < sqrt (z^2+4) := by
    rw [← Real.sqrt_sq_eq_abs]
    exact Real.sqrt_lt_sqrt (sq_nonneg _) (by linarith)
  have h' : 0 < (z+sqrt (z^2+4))/2 := by
    linarith [neg_abs_le z]
  exact mul_pos hb (sq_pos_of_pos h')

theorem residual_excess {b : ℝ} (hb : 0 < b) (z : ℝ) :
    residual b (excess b z) = z := by
  let u := (z+sqrt (z^2+4))/2
  have hu : 0 < u := by
    have h : |z| < sqrt (z^2+4) := by
      rw [← Real.sqrt_sq_eq_abs]
      exact Real.sqrt_lt_sqrt (sq_nonneg _) (by linarith)
    dsimp [u]
    linarith [neg_abs_le z]
  have hquad : u^2 - z*u - 1 = 0 := by
    dsimp [u]
    nlinarith [Real.sq_sqrt (show 0≤z^2+4 by positivity)]
  have hroot : sqrt (b*u^2*b) = b*u := by
    rw [show b*u^2*b=(b*u)^2 by ring,Real.sqrt_sq (mul_nonneg hb.le hu.le)]
  change (b*u^2-b)/sqrt (b*u^2*b)=z
  rw [hroot]
  apply (div_eq_iff (mul_pos hb hu).ne').2
  nlinarith [congrArg (fun x : ℝ ↦ b*x) hquad]

/-- Fixed-parameter Jacobian remainder, irrelevant to maximization in
alpha. The normal variance is alpha squared. -/
def jac (b t : ℝ) := log (t+b)-3*log t/2-log b/2-log 2

theorem derivative_residual {b t : ℝ} (hb : 0 < b) (ht : 0 < t) :
    HasDerivAt (residual b) ((t+b)/(2*t*sqrt (t*b))) t := by
  have htb : 0 < t*b := mul_pos ht hb
  have hs := ((hasDerivAt_id t).mul_const b).sqrt htb.ne'
  have hd := ((hasDerivAt_id t).sub_const b).div hs (sqrt_pos.mpr htb).ne'
  convert hd using 1
  · rfl
  · simp [id]
    field_simp [(sqrt_pos.mpr htb).ne',ht.ne',hb.ne']
    nlinarith [sq_sqrt htb.le]

theorem exp_jac {b t : ℝ} (hb : 0 < b) (ht : 0 < t) :
    exp (jac b t) = (t+b)/(2*t*sqrt (t*b)) := by
  have htb : 0 < t*b := mul_pos ht hb
  have hden : 0 < 2*t*sqrt (t*b) := by positivity
  apply Real.log_injOn_pos (exp_pos _) (div_pos (add_pos ht hb) hden)
  rw [log_exp,log_div (add_pos ht hb).ne' hden.ne',
    log_mul (mul_pos (by norm_num) ht).ne' (sqrt_pos.mpr htb).ne',
    log_mul (by norm_num : (2:ℝ) ≠ 0) ht.ne',log_sqrt htb.le,
    log_mul ht.ne' hb.ne']
  unfold jac
  ring

theorem density_eq {a b t : ℝ} (ha : 0 < a) (hb : 0 < b) (ht : 0 < t) :
    UnivariateML.Fatigue.logDensity a b t =
      Normal.logDensity (residual b t) (WithLp.toLp 2 ![0,a^2]) + jac b t := by
  rw [UnivariateML.Fatigue.logDensity, Normal.logDensity]
  change _ = -(residual b t-0)^2/(2*a^2)-log (2*π*a^2)/2+jac b t
  rw [sub_zero,residual_sq hb ht,log_mul (by norm_num : (2:ℝ) ≠ 0) ha.ne',
    log_mul (mul_pos (by norm_num) Real.pi_pos).ne' (pow_ne_zero _ ha.ne'),Real.log_pow]
  unfold jac
  ring

/-- Precision model of the centered Gaussian residual. -/
def model := secondSlice (Normal.model 0) 0

theorem domain_eq : model.domain = {q : V | 0 < q 0} := by
  ext q
  change (!₂[0,0] : W)+direction (!₂[0,1]) q ∈ (Normal.model 0).domain ↔ _
  rw [secondSlice_chart]
  rfl

theorem minimal {q : V} (hq : 0 < q 0) : model.MinimalAt q := by
  unfold model secondSlice
  apply Model.affineSlice_minimal
  · rw [secondSlice_chart]
    exact hq
  · rw [secondSlice_chart]
    have h := normal_centered_minimal 0 (1/(2*q 0)) (by positivity)
    have he : (1:ℝ)/(2*(1/(2*q 0))) = q 0 := by field_simp
    simpa only [he] using h
  · apply direction_injective
    intro he
    have hz := congrArg (fun v : W ↦ v 1) he
    norm_num at hz

def report : V → V := scalarMap normalSd

def jacobian (q : V) : Matrix (Fin 1) (Fin 1) ℝ :=
  Matrix.diagonal (fun _ ↦ 1/(2*sqrt (1/(2*q 0)))*(-((2*q 0)^2)⁻¹*2))

/-- Log-density identity directly in the precision chart of the
normal residual family. -/
theorem model_density_eq {q : V} (hq : 0 < q 0) {b t : ℝ}
    (hb : 0 < b) (ht : 0 < t) :
    UnivariateML.Fatigue.logDensity ((report q) 0) b t =
      model.logDensity (residual b t) q + jac b t := by
  have hs : 0 < (report q) 0 := by
    change 0 < sqrt (1/(2*q 0))
    positivity
  rw [density_eq hs hb ht]
  have hv : ((report q) 0)^2 = 1/(2*q 0) := by
    change (sqrt (1/(2*q 0)))^2 = _
    exact sq_sqrt (by positivity)
  have hq' : (!₂[0,q 0] : W) ∈ (Normal.model 0).domain := hq
  have he := (Normal.model 0).affineSlice_logDensity (!₂[0,0] : W)
    (direction (!₂[0,1])) (residual b t) q
  rw [secondSlice_chart] at he
  have hz : (!₂[0,0] : W) = 0 := by ext i; fin_cases i <;> rfl
  rw [hz,inner_zero_right,add_zero] at he
  change (Normal.model 0).logDensity (residual b t) !₂[0,q 0] = model.logDensity (residual b t) q at he
  have hN := Normal.density_eq 0 (residual b t) hq'
  change (Normal.model 0).logDensity (residual b t) !₂[0,q 0] = _ at hN
  rw [← he,hN]
  congr 1
  congr 1
  ext i
  fin_cases i
  · change (0 : ℝ) = 0+0/(2*q 0)
    simp
  · exact hv

/-- The observation law on positive excesses is the pushforward of the
normal residual under its positive inverse. -/
def law (b : ℝ) (q : V) : Measure ℝ :=
    (model.law q).map (excess b)

theorem measurable_excess (b : ℝ) : Measurable (excess b) := by
  unfold excess
  fun_prop

theorem measurable_residual (b : ℝ) : Measurable (residual b) := by
  unfold residual
  fun_prop

theorem map_residual {b : ℝ} (hb : 0 < b) (q : V) :
    (law b q).map (residual b) = model.law q := by
  rw [law,Measure.map_map (measurable_residual b) (measurable_excess b)]
  have he : residual b ∘ excess b = id := funext (residual_excess hb)
  rw [he,Measure.map_id]

theorem law_positive {b : ℝ} (hb : 0 < b) (q : V) :
    ∀ᵐ t ∂law b q, 0 < t := by
  unfold law
  apply (ae_map_iff (measurable_excess b).aemeasurable (measurableSet_Ioi : MeasurableSet (Ioi (0:ℝ)))).mpr
  exact ae_of_all _ (excess_pos hb)

theorem residual_injective {b : ℝ} (hb : 0 < b) :
    InjOn (residual b) (Ioi 0) := by
  apply StrictMonoOn.injOn
  apply strictMonoOn_of_deriv_pos (convex_Ioi 0)
  · exact fun t ht ↦ (derivative_residual hb ht).continuousAt.continuousWithinAt
  · intro t ht
    have ht' : 0 < t := interior_subset ht
    rw [(derivative_residual hb ht').deriv]
    positivity

theorem excess_residual {b t : ℝ} (hb : 0 < b) (ht : 0 < t) :
    excess b (residual b t) = t :=
  residual_injective hb (excess_pos hb _) ht (residual_excess hb _)

theorem model_law_eq (q : V) :
    model.law q = volume.withDensity (fun z ↦ ENNReal.ofReal (exp (model.logDensity z q))) := by
  have he := (Normal.model 0).affineSlice_law (!₂[0,0] : W) (direction (!₂[0,1])) q
  rw [secondSlice_chart] at he
  change model.law q = (Normal.model 0).law !₂[0,q 0] at he
  rw [he]
  change volume.withDensity (fun z ↦ ENNReal.ofReal (exp ((Normal.model 0).logDensity z !₂[0,q 0]))) = _
  congr 1
  funext z
  have h := (Normal.model 0).affineSlice_logDensity (!₂[0,0] : W)
    (direction (!₂[0,1])) z q
  rw [secondSlice_chart] at h
  have hz : (!₂[0,0] : W) = 0 := by ext i; fin_cases i <;> rfl
  rw [hz,inner_zero_right,add_zero] at h
  change (Normal.model 0).logDensity z !₂[0,q 0] = model.logDensity z q at h
  rw [h]

/-- The pushforward law is precisely the dossier's normalized density on
positive excesses; no implicit likelihood-law identification is used. -/
theorem law_eq_density {b : ℝ} (hb : 0 < b) {q : V} (hq : 0 < q 0) :
    law b q = (volume.restrict (Ioi 0)).withDensity
      (fun t ↦ ENNReal.ofReal (exp (UnivariateML.Fatigue.logDensity ((report q) 0) b t))) := by
  ext S hS
  rw [law,Measure.map_apply (measurable_excess b) hS,model_law_eq,
    withDensity_apply _ ((measurable_excess b) hS),withDensity_apply _ hS,
    Measure.restrict_restrict hS]
  let T := S ∩ Ioi (0:ℝ)
  have hT : MeasurableSet T := hS.inter measurableSet_Ioi
  have he : (residual b) '' T = (excess b) ⁻¹' S := by
    ext z
    constructor
    · rintro ⟨t,ht,rfl⟩
      change excess b (residual b t) ∈ S
      rw [excess_residual hb ht.2]
      exact ht.1
    · intro hz
      exact ⟨excess b z,⟨hz,excess_pos hb z⟩,residual_excess hb z⟩
  rw [← he,lintegral_image_eq_lintegral_abs_deriv_mul hT
    (fun t ht ↦ (derivative_residual hb ht.2).hasDerivWithinAt)
    ((residual_injective hb).mono inter_subset_right)]
  apply lintegral_congr_ae
  filter_upwards [ae_restrict_mem hT] with t ht
  have hp : 0 < (t+b)/(2*t*sqrt (t*b)) := by have h : 0 < t := ht.2; positivity
  rw [abs_of_pos hp,← exp_jac hb ht.2,← ENNReal.ofReal_mul (exp_pos _).le,← exp_add,
    model_density_eq hq hb ht.2]
  ring_nf

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Hold threshold and beta; use the normal residual and a convex compact
precision neighbourhood, reporting alpha, not precision. -/
theorem compact_limit {q : V} (hq : 0 < q 0)
    (s : IIDSample P (model.law q)) {K : Set V}
    (hK : Convex ℝ K) (hKD : K ⊆ model.domain) (ht : q ∈ interior K)
    (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s model.logDensity K m) :
    Consistent P (fun n ↦ report ∘ m.estimate n) (report q) ∧
      Efficient P (fun n ↦ report ∘ m.estimate n) (report q)
        (Reparam.targetInformation (jacobian q) (model.information q)) := by
  have hqd : q ∈ model.domain := by rw [domain_eq]; exact hq
  have hreg := model.regular hqd (minimal hq) s
  have he := (LocalRootConcave.efficient_compact_limit hreg hK hKD ht m hm).2.2
  have hnon : 1/(2*sqrt (1/(2*q 0)))*(-((2*q 0)^2)⁻¹*2) ≠ 0 := by
    apply mul_ne_zero
    · positivity
    · apply mul_ne_zero
      · exact neg_ne_zero.mpr (inv_ne_zero (pow_ne_zero 2 (by positivity)))
      · norm_num
  have hmeas : Measurable report :=
    scalarMap_measurable (by unfold normalSd; fun_prop)
  have hreport := Reparam.efficient_map (scalarMap_derivative (normalSd_derivative hq))
    hmeas (scalarJacobian_isUnit hnon) he
  let mr : EstimatorSequence Ω V :=
    ⟨fun n ↦ report ∘ m.estimate n,fun n ↦ hmeas.comp (m.measurable_estimate n)⟩
  exact ⟨consistent_of_rootN_limit (m := mr) hreport.2,hreport⟩

theorem model_logDensity_formula (z : ℝ) (u : V) :
    model.logDensity z u = log (u 0)/2-log π/2-(u 0)*z^2 := by
  have he := (Normal.model 0).affineSlice_logDensity (!₂[0,0] : W)
    (direction (!₂[0,1])) z u
  rw [secondSlice_chart] at he
  have hz : (!₂[0,0] : W) = 0 := by ext i; fin_cases i <;> rfl
  rw [hz,inner_zero_right,add_zero] at he
  change (Normal.model 0).logDensity z !₂[0,u 0] = model.logDensity z u at he
  rw [← he]
  change inner ℝ (Normal.statistic 0 z) (!₂[0,u 0] : W) - Normal.partition !₂[0,u 0] = _
  rw [Normal.statistic_inner,Normal.partition]
  change 0*(z-0) - u 0*(z-0)^2 -
    (0^2/(4*u 0)+(log π-log (u 0))/2) = _
  ring

theorem law_no_zero_atom (q : V) : model.law q {0} = 0 := by
  unfold model secondSlice
  rw [Model.affineSlice_law,secondSlice_chart]
  unfold Model.law Normal.model
  rw [withDensity_apply _ (measurableSet_singleton 0)]
  simp

/-- RMS residual pilot, represented as the corresponding normal precision.
The zero-denominator convention is immaterial under the continuous law. -/
def precisionPilot {q : V} (s : IIDSample P (model.law q))
    (hm : ∀ i, Measurable (s.obs i)) : EstimatorSequence Ω V where
  estimate n w := !₂[(n:ℝ)/(2*∑ i ∈ Finset.range n,(s.obs i w)^2)]
  measurable_estimate n := by
    apply (WithLp.measurable_toLp 2 (Fin 1 → ℝ)).comp
    apply Measurable.of_eval
    intro i
    fin_cases i
    exact measurable_const.div ((Finset.measurable_fun_sum _ (fun j _ ↦ (hm j).pow_const 2)).const_mul 2)

theorem precisionPilot_max {q : V} (s : IIDSample P (model.law q))
    (hm : ∀ i, Measurable (s.obs i)) :
    MaximizesInProbability s model.logDensity model.domain (precisionPilot s hm) := by
  have hnull : P {w | s.obs 0 w = 0} = 0 := by
    have h := law_no_zero_atom q
    rw [← (s.law 0).map_eq,Measure.map_apply (hm 0) (measurableSet_singleton 0)] at h
    exact h
  have hbound : ∀ᶠ n : ℕ in atTop,
      P {w | ¬ ((precisionPilot s hm).estimate n w ∈ model.domain ∧
        IsMaxOn (sampleLogLikelihood s model.logDensity n w) model.domain
          ((precisionPilot s hm).estimate n w))} = 0 := by
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    apply measure_mono_null (t := {w | s.obs 0 w = 0}) _ hnull
    intro w hw
    by_contra hz
    have hz' : s.obs 0 w ≠ 0 := hz
    let S := ∑ i ∈ Finset.range n, (s.obs i w)^2
    have hS : 0 < S := Finset.sum_pos' (fun i _ ↦ sq_nonneg _) ⟨0,Finset.mem_range.mpr hn,sq_pos_of_ne_zero hz'⟩
    let v := (n:ℝ)/(2*S)
    have hv : 0 < v := by dsimp [v]; positivity
    let m := precisionPilot s hm
    have hmv : m.estimate n w 0 = v := rfl
    have hdom : m.estimate n w ∈ model.domain := by rw [domain_eq]; exact hv
    have hL (u : V) : sampleLogLikelihood s model.logDensity n w u =
        (n:ℝ)*(log (u 0)/2-log π/2)-(u 0)*S := by
      simp_rw [sampleLogLikelihood,model_logDensity_formula]
      rw [Finset.sum_sub_distrib,← Finset.mul_sum,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
    apply hw
    refine ⟨hdom,?_⟩
    intro u hu
    have hup : 0 < u 0 := by rwa [domain_eq] at hu
    change sampleLogLikelihood s model.logDensity n w u ≤ sampleLogLikelihood s model.logDensity n w (m.estimate n w)
    rw [hL,hL,hmv]
    have hlog := Real.log_le_sub_one_of_pos (div_pos hup hv)
    rw [Real.log_div hup.ne' hv.ne'] at hlog
    have hn' : 0 < (n:ℝ) := by positivity
    have he : (n:ℝ)/2*(u 0/v-1) = S*(u 0-v) := by
      dsimp [v]; field_simp
    have hh := mul_le_mul_of_nonneg_left hlog (show 0≤(n:ℝ)/2 by positivity)
    rw [he] at hh
    linarith
  exact tendsto_const_nhds.congr' (Filter.EventuallyEq.symm hbound)

/-- A genuine root-n moment pilot for the held-scale and held-threshold
fatigue shape, in reported alpha coordinates. -/
theorem moment_pilot_limit {q : V} (hq : 0 < q 0)
    (s : IIDSample P (model.law q)) (hm : ∀ i, Measurable (s.obs i)) :
    Efficient P (fun n ↦ report ∘ (precisionPilot s hm).estimate n) (report q)
      (Reparam.targetInformation (jacobian q) (model.information q)) := by
  have hqd : q ∈ model.domain := by rwa [domain_eq]
  have he := (model.mle_limit hqd (minimal hq) s (precisionPilot s hm) (precisionPilot_max s hm)).2
  have hnon : 1/(2*sqrt (1/(2*q 0)))*(-((2*q 0)^2)⁻¹*2) ≠ 0 := by
    apply mul_ne_zero
    · positivity
    · apply mul_ne_zero
      · exact neg_ne_zero.mpr (inv_ne_zero (pow_ne_zero 2 (by positivity)))
      · norm_num
  have hmeas : Measurable report := scalarMap_measurable (by unfold normalSd; fun_prop)
  exact Reparam.efficient_map (scalarMap_derivative (normalSd_derivative hq))
    hmeas (scalarJacobian_isUnit hnon) he

/-- The actual positive-excess observations can be mapped back to
the residual sample without changing the probability space. -/
def residualSample {q : V} {b : ℝ} (hb : 0 < b) (s : IIDSample P (law b q)) :
    IIDSample P (model.law q) where
  obs i := residual b ∘ s.obs i
  independent := (s.mapObservations (measurable_residual b)).independent
  law i := by
    have hh := (s.mapObservations (measurable_residual b)).law i
    change HasLaw (residual b ∘ s.obs i) ((law b q).map (residual b)) P at hh
    rwa [map_residual hb] at hh

/-- Restricted exact fits of the fatigue log-density itself, with beta
and the threshold held. The compact set is specified in a precision
coordinate, which is a diffeomorphism of positive alpha. -/
theorem excess_compact_limit {q : V} (hq : 0 < q 0) {b : ℝ} (hb : 0 < b)
    (s : IIDSample P (law b q)) {K : Set V}
    (hK : Convex ℝ K) (hKD : K ⊆ model.domain) (ht : q ∈ interior K)
    (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s
      (fun t u ↦ UnivariateML.Fatigue.logDensity ((report u) 0) b t) K m) :
    Consistent P (fun n ↦ report ∘ m.estimate n) (report q) ∧
      Efficient P (fun n ↦ report ∘ m.estimate n) (report q)
        (Reparam.targetInformation (jacobian q) (model.information q)) := by
  let s' := residualSample hb s
  let L := fun t u ↦ UnivariateML.Fatigue.logDensity ((report u) 0) b t
  have hpos : ∀ᵐ w ∂P, ∀ i, 0 < s.obs i w := by
    apply ae_all_iff.mpr
    intro i
    have hh := law_positive hb q
    rw [← (s.law i).map_eq] at hh
    exact ae_of_ae_map (s.law i).aemeasurable hh
  have hnull : P {w | ¬ ∀ i, 0 < s.obs i w} = 0 := mem_ae_iff.mp hpos
  have hfit : MaximizesInProbability s' model.logDensity K m := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) ?_
    refine Eventually.of_forall fun n ↦ (measure_mono (t :=
      {w | ¬ (m.estimate n w ∈ K ∧ IsMaxOn (sampleLogLikelihood s L n w) K (m.estimate n w))} ∪
      {w | ¬ ∀ i, 0 < s.obs i w}) ?_).trans ((measure_union_le _ _).trans_eq (by rw [hnull,add_zero]))
    intro w hw
    by_contra hh
    simp only [mem_union,mem_ofPred_eq,not_or,not_not] at hh
    have he (u : V) (hu : u ∈ K) :
        sampleLogLikelihood s L n w u = sampleLogLikelihood s' model.logDensity n w u +
          ∑ i ∈ Finset.range n, jac b (s.obs i w) := by
      unfold sampleLogLikelihood L
      rw [← Finset.sum_add_distrib]
      apply Finset.sum_congr rfl
      intro i _
      have hup : 0 < u 0 := by
        have hu' := hKD hu
        rwa [domain_eq] at hu'
      exact model_density_eq hup hb (hh.2 i)
    apply hw
    refine ⟨hh.1.1,fun u hu ↦ ?_⟩
    have h := hh.1.2 hu
    change sampleLogLikelihood s L n w u ≤ sampleLogLikelihood s L n w (m.estimate n w) at h
    rw [he u hu,he _ hh.1.1] at h
    change sampleLogLikelihood s' model.logDensity n w u ≤ sampleLogLikelihood s' model.logDensity n w (m.estimate n w)
    exact le_of_add_le_add_right h
  exact compact_limit hq s' hK hKD ht m hfit

end
end Asymptotics.FatigueHeldAlphaLocal
end
