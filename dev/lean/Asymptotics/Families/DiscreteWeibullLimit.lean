module

public import Asymptotics.Families.DiscreteWeibullMoments
public import Asymptotics.Held.Limit
public import Asymptotics.Held.Coordinates
public import Asymptotics.Reparam.Delta
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Tactic.FinCases

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal Matrix

namespace Asymptotics.DiscreteWeibull

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "U" => EuclideanSpace ℝ (Fin 1)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "coord" => PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem physical_dist_bound (p q : V) : dist p q ≤ 2*dist (physical p) (physical q) := by
  have h0 : |p 0-q 0| ≤ dist (physical p) (physical q) := by
    rw [Prod.dist_eq,Real.dist_eq,Real.dist_eq]
    exact le_max_left _ _
  have h1 : |p 1-q 1| ≤ dist (physical p) (physical q) := by
    rw [Prod.dist_eq,Real.dist_eq,Real.dist_eq]
    exact le_max_right _ _
  rw [dist_eq_norm]
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.real_norm_sq_eq,Fin.sum_univ_two]
  change (p 0-q 0)^2+(p 1-q 1)^2 ≤ _
  have h0' := pow_le_pow_left₀ (abs_nonneg _) h0 2
  have h1' := pow_le_pow_left₀ (abs_nonneg _) h1 2
  rw [sq_abs] at h0' h1'
  nlinarith

theorem full_domain_excludes_vector {p : V} (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (physical p))) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap s L p) (vectorDomain ∩ {q | ε ≤ dist q p}) δ := by
  obtain ⟨δ,hδ,G,hG,h⟩ := full_domain_excludes (mem_physical hp) s (show 0<ε/2 by positivity)
  refine ⟨δ,hδ,G,hG,?_⟩
  intro n w hw q hq
  exact h n w hw (physical q) ⟨mem_physical hq.1,by
    have hh := physical_dist_bound q p
    have he : ε ≤ dist q p := hq.2
    change ε/2 ≤ dist (physical q) (physical p)
    linarith⟩

theorem consistent_of_vector_gap {p : V} (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (physical p))) (m : EstimatorSequence Ω V) {slack : ℕ → Ω → ℝ}
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hfit : Tendsto (fun n ↦ P {w | ¬ (m.estimate n w ∈ vectorDomain ∧
      meanGap s L p n w (m.estimate n w) ≤ slack n w)}) atTop (𝓝 0)) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (K:=vectorDomain) _ _ hs hfit
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    exact full_domain_excludes_vector hp s hε

theorem consistent_mle {p : V} (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (physical p))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s L vectorDomain m) : Consistent P m.estimate p := by
  apply consistent_of_vector_gap hp s m (slack:=fun _ _ ↦ 0)
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hf
    apply hw
    exact ⟨hf.1,sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hf.2 hp) (by positivity))⟩

theorem mle_limit_chart {p : V} (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (physical p))) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s L vectorDomain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  have hc := consistent_mle hp s m hm
  have S := scoreMoments hp
  have h := (localLikelihood hp).efficient (sample:=s) m S.posDef (mean_hessian hp)
    S.measurable_score S.square_integrable S.centered S.variance hc hm.tendsto_failure_isMaxOn
  exact ⟨hc,h.2⟩

theorem held_chart_limit {p : V} (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (physical p))) (i : Fin 2) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s
      (fun k z ↦ L k (Held.chart (Held.coordinate i) p (Held.scalar (p i)) z))
      (Held.point (Held.coordinate i) (point p hp) (Held.scalar (p i))).domain m) :
    Consistent P m.estimate (Held.scalar (p i)) ∧ Efficient P m.estimate (Held.scalar (p i))
      ((information p).submatrix (fun _ : Fin 1 ↦ i) (fun _ : Fin 1 ↦ i)) := by
  rw [← Held.coordinate_information]
  apply Held.mle_limit_confined (sample:=s) (localLikelihood hp) (mean_hessian hp)
    (scoreMoments hp) (K:=vectorDomain) ?_ ?_ (Held.coordinate i) (Held.coordinate_isometry i) _ m hm
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · exact fun ε hε ↦ full_domain_excludes_vector hp s hε

/-- Physical probability and shape coefficient. -/
@[expose] def reportedDomain : Set V := {r | 0 < r 0 ∧ r 0 < 1 ∧ 0 < r 1}

@[expose] noncomputable def toReported (q : V) : V := !₂[Real.exp (-Real.exp (q 0)),q 1]

/-- Outside the reported vectorDomain the extension puts invalid hazards
outside the source fit vectorDomain, so failure events are preserved. -/
@[expose] noncomputable def toChart (r : V) : V :=
  !₂[Real.log (-Real.log (r 0)),if 0<r 0 ∧ r 0<1 then r 1 else -|r 1|]

theorem toChart_mem (r : V) : toChart r ∈ vectorDomain ↔ r ∈ reportedDomain := by
  by_cases h : 0 < r 0 ∧ r 0<1
  · simp [toChart,vectorDomain,reportedDomain,h,h.1,h.2]
  · have hn : ¬ (0<r 0 ∧ r 0<1 ∧ 0<r 1) := fun H ↦ h ⟨H.1,H.2.1⟩
    simp [toChart,vectorDomain,reportedDomain,h,hn]

theorem toChart_toReported (q : V) : toChart (toReported q) = q := by
  ext i
  fin_cases i <;> simp [toChart,toReported,Real.exp_pos,Real.log_exp,Real.exp_lt_one_iff]

theorem toReported_toChart {r : V} (hr : r ∈ reportedDomain) : toReported (toChart r) = r := by
  ext i
  fin_cases i
  · change Real.exp (-Real.exp (Real.log (-Real.log (r 0))))=r 0
    rw [Real.exp_log (neg_pos.mpr (Real.log_neg hr.1 hr.2.1)),neg_neg,Real.exp_log hr.1]
  · simp [toChart,toReported,hr.1,hr.2.1]

theorem measurable_toReported : Measurable toReported := by
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · exact Real.measurable_exp.comp ((Real.measurable_exp.comp (coord 0).measurable).neg)
  · exact (coord 1).measurable

theorem measurable_toChart : Measurable toChart := by
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · exact Real.measurable_log.comp ((Real.measurable_log.comp (coord 0).measurable).neg)
  · exact (coord 1).measurable.ite ((measurableSet_lt measurable_const (coord 0).measurable).inter (measurableSet_lt (coord 0).measurable measurable_const))
      ((continuous_abs.comp (coord 1)).neg.measurable)

@[expose] noncomputable def jacobian (p : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![-Real.exp (p 0)*Real.exp (-Real.exp (p 0)),0;0,1]

theorem jacobian_isUnit (p : V) : IsUnit (jacobian p) := by
  rw [Matrix.isUnit_iff_isUnit_det,jacobian,Matrix.det_fin_two_of,isUnit_iff_ne_zero]
  simp

theorem toReported_derivative (p : V) :
    HasFDerivAt toReported (op (jacobian p)) p := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := (((pr 0).hasFDerivAt (x:=p)).exp.neg).exp
    convert h using 1
    · rfl
    · ext v
      change (op (jacobian p) v) 0 = _
      rw [show (op (jacobian p) v) 0 = (jacobian p *ᵥ v.ofLp) 0 from
        congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
      simp [jacobian,Matrix.mulVec,dotProduct,Fin.sum_univ_two] <;> ring
  · apply HasFDerivAt.hasFDerivWithinAt
    convert (pr 1).hasFDerivAt (x:=p) using 1
    · rfl
    · ext v
      change (op (jacobian p) v) 1 = _
      rw [show (op (jacobian p) v) 1 = (jacobian p *ᵥ v.ofLp) 1 from
        congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
      simp [jacobian,Matrix.mulVec,dotProduct,Fin.sum_univ_two] <;> ring

@[expose] noncomputable def reportedLaw (r : V) : Measure ℕ := law (physical (toChart r))
@[expose] noncomputable def reportedLog (x : ℕ) (r : V) : ℝ := L x (toChart r)
@[expose] noncomputable def reportedInformation (r : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  Reparam.targetInformation (jacobian (toChart r)) (information (toChart r))

theorem reportedLog_eq {r : V} (hr : r ∈ reportedDomain) (k : ℕ) :
    reportedLog k r = Real.log ((r 0)^((k:ℝ)^(r 1))-(r 0)^(((k+1:ℕ):ℝ)^(r 1))) := by
  unfold reportedLog L
  have h : physical (toChart r) = (Real.log (-Real.log (r 0)),r 1) := by
    simp [physical,toChart,hr.1,hr.2.1]
  rw [h,UnivariateML.DiscreteWeibull.mass_eq_rpow hr.1 hr.2.1 hr.2.2]

set_option maxHeartbeats 400000 in
/-- Complete all-free regular MLE theorem in the library's physical
probability and shape coordinates. -/
theorem mle_limit {r : V} (hr : r ∈ reportedDomain)
    (s : IIDSample P (reportedLaw r)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s reportedLog reportedDomain m) :
    Consistent P m.estimate r ∧ Efficient P m.estimate r (reportedInformation r) := by
  let p := toChart r
  have hp : p ∈ vectorDomain := (toChart_mem r).mpr hr
  let mc : EstimatorSequence Ω V :=
    ⟨fun n ↦ toChart ∘ m.estimate n,fun n ↦ measurable_toChart.comp (m.measurable_estimate n)⟩
  have hmc : MaximizesInProbability s L vectorDomain mc := by
    apply hm.congr
    intro n
    congr 1
    ext w
    change (¬ (m.estimate n w ∈ reportedDomain ∧ IsMaxOn _ _ _)) ↔
      (¬ (toChart (m.estimate n w) ∈ vectorDomain ∧ IsMaxOn _ _ _))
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
      change sampleLogLikelihood s L n w (toChart (toReported q)) ≤ _ at hh
      rwa [toChart_toReported] at hh
    · intro h q hq
      exact h (toChart q) ((toChart_mem q).mpr hq)
  have hc := mle_limit_chart hp s mc hmc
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

end Asymptotics.DiscreteWeibull

end
