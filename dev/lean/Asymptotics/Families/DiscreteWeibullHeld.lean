module

public import Asymptotics.Families.DiscreteWeibullLimit

import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Tactic.FinCases

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal Matrix

namespace Asymptotics.DiscreteWeibull

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "U" => EuclideanSpace ℝ (Fin 1)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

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

/-- Probability held; shape remains in its reported coordinate. -/
theorem held_probability_limit {p : V} (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (physical p))) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (fun x z ↦ L x !₂[p 0,z 0])
      {z | 0 < z 0} m) :
    Consistent P m.estimate (Held.scalar (p 1)) ∧
    Efficient P m.estimate (Held.scalar (p 1))
      ((information p).submatrix (fun _ : Fin 1 ↦ 1) (fun _ : Fin 1 ↦ 1)) := by
  apply held_chart_limit hp s 1 m
  unfold Held.point point
  simp only [chart_one]
  have he : Held.chart (Held.coordinate 1) p (Held.scalar (p 1)) ⁻¹' vectorDomain = {z : U | 0 < z 0} := by
    ext z
    simp [chart_one,vectorDomain]
  rwa [he]

@[expose] noncomputable def scalarProb (z : U) : U := Held.scalar (Real.exp (-Real.exp (z 0)))
@[expose] noncomputable def scalarChart (z : U) : U := Held.scalar (Real.log (-Real.log (z 0)))

theorem measurable_scalarProb : Measurable scalarProb :=
  Held.measurable_scalar.comp (Real.measurable_exp.comp (measurable_neg.comp (Real.measurable_exp.comp
    (PiLp.continuous_apply 2 (fun _ : Fin 1 ↦ ℝ) 0).measurable)))

theorem measurable_scalarChart : Measurable scalarChart :=
  Held.measurable_scalar.comp (Real.measurable_log.comp (measurable_neg.comp (Real.measurable_log.comp
    (PiLp.continuous_apply 2 (fun _ : Fin 1 ↦ ℝ) 0).measurable)))

@[expose] noncomputable def scalarJacobian (z : U) : Matrix (Fin 1) (Fin 1) ℝ :=
  fun _ _ ↦ -(Real.exp (z 0)) * Real.exp (-Real.exp (z 0))

theorem scalarJacobian_isUnit (z : U) : IsUnit (scalarJacobian z) := by
  rw [Matrix.isUnit_iff_isUnit_det, Matrix.det_fin_one,isUnit_iff_ne_zero]
  exact mul_ne_zero (neg_ne_zero.mpr (Real.exp_pos _).ne') (Real.exp_pos _).ne'

theorem scalarProb_derivative (z : U) : HasFDerivAt scalarProb
    (Matrix.toEuclideanCLM (𝕜:=ℝ) (scalarJacobian z)) z := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  apply HasFDerivAt.hasFDerivWithinAt
  convert ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 1 ↦ ℝ) 0).hasFDerivAt (x:=z)).exp.neg.exp using 1
  · rfl
  · ext v
    change (Matrix.toEuclideanCLM (𝕜:=ℝ) (scalarJacobian z) v) 0 = _
    rw [show (Matrix.toEuclideanCLM (𝕜:=ℝ) (scalarJacobian z) v) 0 =
      (scalarJacobian z *ᵥ v.ofLp) 0 from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [scalarJacobian,Matrix.mulVec,dotProduct]; ring

/-- Shape held, probability in its reported coordinate. -/
theorem held_shape_limit {p : V} (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (physical p))) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s
      (fun x z ↦ L x !₂[Real.log (-Real.log (z 0)),p 1]) {z | 0 < z 0 ∧ z 0 < 1} m) :
    Consistent P m.estimate (Held.scalar (Real.exp (-Real.exp (p 0)))) ∧
    Efficient P m.estimate (Held.scalar (Real.exp (-Real.exp (p 0))))
      (Reparam.targetInformation (scalarJacobian (Held.scalar (p 0)))
        ((information p).submatrix (fun _ : Fin 1 ↦ 0) (fun _ : Fin 1 ↦ 0))) := by
  let mc : EstimatorSequence Ω U :=
    ⟨fun n ↦ scalarChart ∘ m.estimate n,
      fun n ↦ measurable_scalarChart.comp (m.measurable_estimate n)⟩
  have hmc : MaximizesInProbability s
      (fun x z ↦ L x !₂[z 0,p 1]) univ mc := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hf
    apply hw
    refine ⟨mem_univ _,?_⟩
    rw [isMaxOn_iff]
    intro z hz
    have hh := hf.2 (show scalarProb z ∈ {z : U | 0 < z 0 ∧ z 0 < 1} from ⟨Real.exp_pos _, Real.exp_lt_one_iff.mpr (neg_lt_zero.mpr (Real.exp_pos _))⟩)
    change sampleLogLikelihood s (fun x z ↦ L x !₂[Real.log (-Real.log (z 0)),p 1])
      n w (scalarProb z) ≤ _ at hh
    simpa [sampleLogLikelihood,scalarProb,scalarChart,mc,Held.scalar,Real.log_exp,neg_neg] using hh
  have hc := held_chart_limit hp s 0 mc (by
    unfold Held.point point
    have he : Held.chart (Held.coordinate 0) p (Held.scalar (p 0)) ⁻¹' vectorDomain = univ := by
      ext z
      simp [chart_zero,vectorDomain,show 0 < p 1 from hp]
    simpa only [chart_zero,he] using hmc)
  have he := Reparam.efficient_map (m:=mc) (scalarProb_derivative (Held.scalar (p 0)))
    measurable_scalarProb (scalarJacobian_isUnit _) hc.2
  let t := Held.scalar (Real.exp (-Real.exp (p 0)))
  have he' : Efficient P (fun n ↦ scalarProb ∘ mc.estimate n) t
      (Reparam.targetInformation (scalarJacobian (Held.scalar (p 0)))
        ((information p).submatrix (fun _ : Fin 1 ↦ 0) (fun _ : Fin 1 ↦ 0))) := he
  have hdiff : TendstoInMeasure P
      (fun n w ↦ rootNError m.estimate t n w -
        rootNError (fun n ↦ scalarProb ∘ mc.estimate n) t n w)
      atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hfit
    have heq : (scalarProb ∘ mc.estimate n) w = m.estimate n w := by
      change Held.scalar (Real.exp (-Real.exp (Real.log (-Real.log (m.estimate n w 0))))) = _
      rw [Real.exp_log (neg_pos.mpr (Real.log_neg hfit.1.1 hfit.1.2)),neg_neg,Real.exp_log hfit.1.1,Held.scalar_coord]
    change ε ≤ ‖rootNError m.estimate t n w -
      rootNError (fun n ↦ scalarProb ∘ mc.estimate n) t n w - 0‖ at hw
    simp only [rootNError,heq,sub_self,norm_zero] at hw
    exact hε.not_ge hw
  have hlimit := limit_of_sub_tendstoInMeasure (a := rootNError m.estimate t) he'.2
    (fun n ↦ (((m.measurable_estimate n).sub_const t).const_smul
      (Real.sqrt (n : ℝ))).aemeasurable) hdiff
  exact ⟨consistent_of_rootN_limit (m:=m) hlimit,he'.1,hlimit⟩

end Asymptotics.DiscreteWeibull

end
