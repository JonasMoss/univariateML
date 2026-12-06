module

public import Asymptotics.Families.GompertzConfine
public import Asymptotics.Families.GompertzMoments
public import Asymptotics.Reparam.Delta
public import Asymptotics.Held.Limit
public import Asymptotics.Held.Coordinates
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Tactic.FinCases

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal Matrix

namespace Asymptotics.Gompertz

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "coord" => PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem consistent_mle_logChart {p : V} (hp : p ∈ domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s clippedLog domain m) :
    Consistent P m.estimate p := by
  apply consistent_of_gap hp s m (slack:=fun _ _ ↦ 0)
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hmax
    apply hw
    refine ⟨hmax.1,?_⟩
    have h := hmax.2 hp
    change sampleLogLikelihood s clippedLog n w p ≤
      sampleLogLikelihood s clippedLog n w (m.estimate n w) at h
    unfold meanGap empiricalMean
    simp only [smul_eq_mul]
    rw [← mul_sub]
    exact mul_nonpos_of_nonneg_of_nonpos (inv_nonneg.mpr (Nat.cast_nonneg _)) (sub_nonpos.mpr h)

theorem mle_limit_logChart {p : V} (hp : p ∈ domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s clippedLog domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have H := clippedScoreMoments hp
  have hc := consistent_mle_logChart hp s m hm
  have h := (localLikelihood hp).efficient (sample:=s) m H.posDef
    (clipped_mean_hessian hp) H.measurable_score H.square_integrable H.centered H.variance
    hc hm.tendsto_failure_isMaxOn
  exact ⟨hc,h.2⟩

/-- Physical initial hazard and growth coefficient. -/
@[expose] def reportedDomain : Set V := {r | 0 < r 0 ∧ 0 < r 1}

@[expose] noncomputable def toReported (q : V) : V := !₂[Real.exp (q 0),q 1]

/-- Outside the reported domain the extension puts invalid hazards
outside the source fit domain, so failure events are preserved. -/
@[expose] noncomputable def toChart (r : V) : V :=
  !₂[Real.log (r 0),if 0<r 0 then r 1 else -|r 1|]

theorem toChart_mem (r : V) : toChart r ∈ domain ↔ r ∈ reportedDomain := by
  by_cases h : 0 < r 0 <;> simp [toChart,domain,reportedDomain,h]

theorem toChart_toReported (q : V) : toChart (toReported q) = q := by
  ext i
  fin_cases i <;> simp [toChart,toReported,Real.exp_pos,Real.log_exp]

theorem toReported_toChart {r : V} (hr : r ∈ reportedDomain) : toReported (toChart r) = r := by
  ext i
  fin_cases i <;> simp [toChart,toReported,hr.1,Real.exp_log hr.1]

theorem measurable_toReported : Measurable toReported := by
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · exact Real.measurable_exp.comp (coord 0).measurable
  · exact (coord 1).measurable

theorem measurable_toChart : Measurable toChart := by
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · exact Real.measurable_log.comp (coord 0).measurable
  · exact (coord 1).measurable.ite (measurableSet_lt measurable_const (coord 0).measurable)
      ((continuous_abs.comp (coord 1)).neg.measurable)

@[expose] noncomputable def jacobian (p : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![Real.exp (p 0),0;0,1]

theorem jacobian_isUnit (p : V) : IsUnit (jacobian p) := by
  rw [Matrix.isUnit_iff_isUnit_det,jacobian,Matrix.det_fin_two_of,isUnit_iff_ne_zero]
  simp

theorem toReported_derivative (p : V) :
    HasFDerivAt toReported (op (jacobian p)) p := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := ((pr 0).hasFDerivAt (x:=p)).exp
    convert h using 1
    · rfl
    · ext v
      change (op (jacobian p) v) 0 = _
      rw [show (op (jacobian p) v) 0 = (jacobian p *ᵥ v.ofLp) 0 from
        congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
      simp [jacobian,Matrix.mulVec,dotProduct,Fin.sum_univ_two]
  · apply HasFDerivAt.hasFDerivWithinAt
    convert (pr 1).hasFDerivAt (x:=p) using 1
    · rfl
    · ext v
      change (op (jacobian p) v) 1 = _
      rw [show (op (jacobian p) v) 1 = (jacobian p *ᵥ v.ofLp) 1 from
        congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
      simp [jacobian,Matrix.mulVec,dotProduct,Fin.sum_univ_two]

@[expose] noncomputable def reportedLaw (r : V) : Measure ℝ := law (toChart r)
@[expose] noncomputable def reportedLog (x : ℝ) (r : V) : ℝ := clippedLog x (toChart r)
@[expose] noncomputable def reportedInformation (r : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  Reparam.targetInformation (jacobian (toChart r)) (information (toChart r))

theorem reportedLog_eq {r : V} (hr : r ∈ reportedDomain) {x : ℝ} (hx : 0 ≤ x) :
    reportedLog x r = Real.log (r 0)+r 1*x-r 0*(Real.exp (r 1*x)-1)/r 1 := by
  rw [reportedLog,clippedLog,max_eq_left hx,logDensity_eq ((toChart_mem r).mpr hr)]
  simp [toChart,hr.1,Real.exp_log hr.1]

set_option maxHeartbeats 400000 in
/-- Complete all-free regular MLE theorem in the library's physical
initial-hazard and growth coordinates. -/
theorem mle_limit {r : V} (hr : r ∈ reportedDomain)
    (s : IIDSample P (reportedLaw r)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s reportedLog reportedDomain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (reportedInformation r) := by
  let p := toChart r
  have hp : p ∈ domain := (toChart_mem r).mpr hr
  let mc : EstimatorSequence Ω V :=
    ⟨fun n ↦ toChart ∘ m.estimate n,fun n ↦ measurable_toChart.comp (m.measurable_estimate n)⟩
  have hmc : MaximizesInProbability s clippedLog domain mc := by
    apply hm.congr
    intro n
    congr 1
    ext w
    change (¬ (m.estimate n w ∈ reportedDomain ∧ IsMaxOn _ _ _)) ↔
      (¬ (toChart (m.estimate n w) ∈ domain ∧ IsMaxOn _ _ _))
    rw [toChart_mem]
    apply not_congr
    apply and_congr_right
    intro hfit
    rw [isMaxOn_iff,isMaxOn_iff]
    constructor
    · intro h q hq
      have hq' : toReported q ∈ reportedDomain := (toChart_mem _).mp
        (by rwa [toChart_toReported])
      have hh := h (toReported q) hq'
      change sampleLogLikelihood s clippedLog n w (toChart (toReported q)) ≤ _ at hh
      rwa [toChart_toReported] at hh
    · intro h q hq
      exact h (toChart q) ((toChart_mem q).mpr hq)
  have hc := mle_limit_logChart hp s mc hmc
  have he := Reparam.efficient_map (m:=mc) (toReported_derivative p) measurable_toReported
    (jacobian_isUnit p) hc.2
  have htruth : toReported p = r := toReported_toChart hr
  rw [htruth] at he
  have he' : Efficient P (fun n ↦ toReported ∘ mc.estimate n) r (reportedInformation r) := he
  have hdiff : TendstoInMeasure P
      (fun n w ↦ rootNError m.estimate r n w -
        rootNError (fun n ↦ toReported ∘ mc.estimate n) r n w)
      atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hfit
    have heq : (toReported ∘ mc.estimate n) w = m.estimate n w :=
      toReported_toChart hfit.1
    have hbad := hw
    change ε ≤ ‖rootNError m.estimate r n w - rootNError (fun n ↦ toReported ∘ mc.estimate n) r n w - 0‖ at hbad
    simp only [rootNError, heq, sub_self, norm_zero] at hbad
    exact hε.not_ge hbad
  have hlimit := limit_of_sub_tendstoInMeasure (a := rootNError m.estimate r) he'.2
    (fun n ↦ (((m.measurable_estimate n).sub_const r).const_smul (Real.sqrt (n : ℝ))).aemeasurable) hdiff
  exact ⟨consistent_of_rootN_limit (m := m) hlimit,he'.1,hlimit⟩

end Asymptotics.Gompertz

end
