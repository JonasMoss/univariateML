module

public import Asymptotics.Families.GompertzLimit

import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Tactic.FinCases

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal Matrix

namespace Asymptotics.Gompertz

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "U" => EuclideanSpace ℝ (Fin 1)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Either chart-coordinate held, with no new confinement assumptions. -/
theorem held_logChart_limit {p : V} (hp : p ∈ domain)
    (s : IIDSample P (law p)) (i : Fin 2) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s
      (fun x z ↦ clippedLog x (Held.chart (Held.coordinate i) p (Held.scalar (p i)) z))
      (Held.point (Held.coordinate i) (point p hp) (Held.scalar (p i))).domain m) :
    Consistent P m.estimate (Held.scalar (p i)) ∧
    Efficient P m.estimate (Held.scalar (p i))
      ((information p).submatrix (fun _ : Fin 1 ↦ i) (fun _ : Fin 1 ↦ i)) := by
  rw [← Held.coordinate_information]
  apply Held.mle_limit_confined (sample := s) (localLikelihood hp)
    (clipped_mean_hessian hp) (clippedScoreMoments hp) (K := domain)
    ?_ ?_ (Held.coordinate i) (Held.coordinate_isometry i) _ m hm
  · refine ⟨1, one_pos, fun _ ↦ univ, by simp, ?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε he
    exact full_domain_excludes hp s he

theorem chart_zero (p : V) (z : U) :
    Held.chart (Held.coordinate 0) p (Held.scalar (p 0)) z = !₂[z 0,p 1] := by
  ext i
  fin_cases i <;> simp [Held.chart,Held.coordinate,Held.line_apply,Held.scalar,
    EuclideanSpace.single]

theorem chart_one (p : V) (z : U) :
    Held.chart (Held.coordinate 1) p (Held.scalar (p 1)) z = !₂[p 0,z 0] := by
  ext i
  fin_cases i <;> simp [Held.chart,Held.coordinate,Held.line_apply,Held.scalar,
    EuclideanSpace.single]

/-- Initial hazard held; growth remains in its reported coordinate. -/
theorem held_hazard_limit {p : V} (hp : p ∈ domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (fun x z ↦ clippedLog x !₂[p 0,z 0])
      {z | 0 < z 0} m) :
    Consistent P m.estimate (Held.scalar (p 1)) ∧
    Efficient P m.estimate (Held.scalar (p 1))
      ((information p).submatrix (fun _ : Fin 1 ↦ 1) (fun _ : Fin 1 ↦ 1)) := by
  apply held_logChart_limit hp s 1 m
  unfold Held.point point
  simp only [chart_one]
  have he : Held.chart (Held.coordinate 1) p (Held.scalar (p 1)) ⁻¹' domain = {z : U | 0 < z 0} := by
    ext z
    simp [chart_one,domain]
  rwa [he]

@[expose] noncomputable def scalarExp (z : U) : U := Held.scalar (Real.exp (z 0))
@[expose] noncomputable def scalarLog (z : U) : U := Held.scalar (Real.log (z 0))

theorem measurable_scalarExp : Measurable scalarExp :=
  Held.measurable_scalar.comp (Real.measurable_exp.comp
    (PiLp.continuous_apply 2 (fun _ : Fin 1 ↦ ℝ) 0).measurable)

theorem measurable_scalarLog : Measurable scalarLog :=
  Held.measurable_scalar.comp (Real.measurable_log.comp
    (PiLp.continuous_apply 2 (fun _ : Fin 1 ↦ ℝ) 0).measurable)

@[expose] noncomputable def scalarJacobian (z : U) : Matrix (Fin 1) (Fin 1) ℝ :=
  fun _ _ ↦ Real.exp (z 0)

theorem scalarJacobian_isUnit (z : U) : IsUnit (scalarJacobian z) := by
  rw [Matrix.isUnit_iff_isUnit_det, Matrix.det_fin_one,isUnit_iff_ne_zero]
  exact (Real.exp_pos _).ne'

theorem scalarExp_derivative (z : U) : HasFDerivAt scalarExp
    (Matrix.toEuclideanCLM (𝕜:=ℝ) (scalarJacobian z)) z := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  apply HasFDerivAt.hasFDerivWithinAt
  convert ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 1 ↦ ℝ) 0).hasFDerivAt (x:=z)).exp using 1
  · rfl
  · ext v
    change (Matrix.toEuclideanCLM (𝕜:=ℝ) (scalarJacobian z) v) 0 = _
    rw [show (Matrix.toEuclideanCLM (𝕜:=ℝ) (scalarJacobian z) v) 0 =
      (scalarJacobian z *ᵥ v.ofLp) 0 from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [scalarJacobian,Matrix.mulVec,dotProduct]

/-- Growth held, initial hazard in its positive reported coordinate. -/
theorem held_growth_limit {p : V} (hp : p ∈ domain)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s
      (fun x z ↦ clippedLog x !₂[Real.log (z 0),p 1]) {z | 0 < z 0} m) :
    Consistent P m.estimate (Held.scalar (Real.exp (p 0))) ∧
    Efficient P m.estimate (Held.scalar (Real.exp (p 0)))
      (Reparam.targetInformation (scalarJacobian (Held.scalar (p 0)))
        ((information p).submatrix (fun _ : Fin 1 ↦ 0) (fun _ : Fin 1 ↦ 0))) := by
  let mc : EstimatorSequence Ω U :=
    ⟨fun n ↦ scalarLog ∘ m.estimate n,
      fun n ↦ measurable_scalarLog.comp (m.measurable_estimate n)⟩
  have hmc : MaximizesInProbability s
      (fun x z ↦ clippedLog x !₂[z 0,p 1]) univ mc := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hf
    apply hw
    refine ⟨mem_univ _,?_⟩
    rw [isMaxOn_iff]
    intro z hz
    have hh := hf.2 (show scalarExp z ∈ {z : U | 0 < z 0} from Real.exp_pos _)
    change sampleLogLikelihood s (fun x z ↦ clippedLog x !₂[Real.log (z 0),p 1])
      n w (scalarExp z) ≤ _ at hh
    simpa [sampleLogLikelihood,scalarExp,scalarLog,mc,Held.scalar,Real.log_exp] using hh
  have hc := held_logChart_limit hp s 0 mc (by
    unfold Held.point point
    have he : Held.chart (Held.coordinate 0) p (Held.scalar (p 0)) ⁻¹' domain = univ := by
      ext z
      simp [chart_zero,domain,show 0 < p 1 from hp]
    simpa only [chart_zero,he] using hmc)
  have he := Reparam.efficient_map (m:=mc) (scalarExp_derivative (Held.scalar (p 0)))
    measurable_scalarExp (scalarJacobian_isUnit _) hc.2
  let t := Held.scalar (Real.exp (p 0))
  have he' : Efficient P (fun n ↦ scalarExp ∘ mc.estimate n) t
      (Reparam.targetInformation (scalarJacobian (Held.scalar (p 0)))
        ((information p).submatrix (fun _ : Fin 1 ↦ 0) (fun _ : Fin 1 ↦ 0))) := he
  have hdiff : TendstoInMeasure P
      (fun n w ↦ rootNError m.estimate t n w -
        rootNError (fun n ↦ scalarExp ∘ mc.estimate n) t n w)
      atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hfit
    have heq : (scalarExp ∘ mc.estimate n) w = m.estimate n w := by
      change Held.scalar (Real.exp (Real.log (m.estimate n w 0))) = _
      rw [Real.exp_log hfit.1,Held.scalar_coord]
    change ε ≤ ‖rootNError m.estimate t n w -
      rootNError (fun n ↦ scalarExp ∘ mc.estimate n) t n w - 0‖ at hw
    simp only [rootNError,heq,sub_self,norm_zero] at hw
    exact hε.not_ge hw
  have hlimit := limit_of_sub_tendstoInMeasure (a := rootNError m.estimate t) he'.2
    (fun n ↦ (((m.measurable_estimate n).sub_const t).const_smul
      (Real.sqrt (n : ℝ))).aemeasurable) hdiff
  exact ⟨consistent_of_rootN_limit (m:=m) hlimit,he'.1,hlimit⟩

end Asymptotics.Gompertz

end
