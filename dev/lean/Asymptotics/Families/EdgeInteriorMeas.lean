module

public import Asymptotics.Families.EdgeInteriorFit

set_option linter.style.header false

/-! # Measurability of the complete free-shape sample report

The finite sample gain is measurable at random trial coordinates, even
when a fit fails to maximize. The real powers and gamma factors are
taken with their total real-valued conventions.

## Deviations

The sample selection itself is assumed measurable up to null sets.
No admissibility condition is needed for this measurability statement.
-/

public section

open Real Set MeasureTheory

namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
  {s : IIDSample P ν} {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c m : ℝ}
  {D A : ℕ → Ω → ℝ} {r : ℕ → Ω → JointParam}

theorem FreeFit.sample_meas (fit : FreeFit s L N φ v c m D A r)
    (hL : Measurable (Function.uncurry L)) (hN : Measurable N)
    (hφ : Measurable (Function.uncurry φ)) (n : ℕ) :
    AEMeasurable (freeSample s L N φ v c D A r n) P := by
  have hm : Measurable (fun p : ℝ × ℝ × JointParam ↦
      (p.1, p.2.1, p.2.2, if p.2.1 = 0 then (1 : ℝ) else 0)) :=
    measurable_fst.prodMk (measurable_snd.fst.prodMk (measurable_snd.snd.prodMk
      (Measurable.ite (measurableSet_eq_fun measurable_snd.fst measurable_const)
        measurable_const measurable_const)))
  have hx (i : Fin n) := (s.law i).aemeasurable
  have hD := (fit.meas n).fst
  have hA := (fit.meas n).snd.fst
  have hr := (fit.meas n).snd.snd
  refine (hm.comp_aemeasurable (fit.meas n)).prodMk (AEMeasurable.prodMk ?_ ?_)
  · exact AEMeasurable.iInf (fun i : Fin n ↦ aemeasurable_const.mul (hx i))
  have he (u x : ℝ) : L u x = Function.uncurry L (u, x) := rfl
  have hf (u x : ℝ) : φ u x = Function.uncurry φ (u, x) := rfl
  simp only [freeGain, sampleGain, jointGain, he, hf, jointTrial_one, jointTrial_zero]
  fun_prop

private theorem gamma_meas : Measurable Real.Gamma := by
  let poles : Set ℝ := range (fun n : ℕ ↦ -(n : ℝ))
  have hc : ContinuousOn Real.Gamma polesᶜ := by
    intro x hx
    exact (Real.differentiableAt_Gamma fun n hn ↦ hx ⟨n, hn.symm⟩).continuousAt.continuousWithinAt
  exact hc.measurable_of_countable_compl (by
    rw [compl_compl]
    exact Set.countable_range (fun n : ℕ ↦ -(n : ℝ)))

theorem power_gain_meas (c : ℝ) :
    Measurable (Function.uncurry (power c)) ∧ Measurable (fun u ↦ log (powerScale u)) ∧
      Measurable (Function.uncurry powPhi) := by
  have hg := gamma_meas
  unfold Function.uncurry power powerScale powPhi
  exact ⟨by fun_prop, by fun_prop, by fun_prop⟩

theorem student_gain_meas (c : ℝ) :
    Measurable (Function.uncurry (student c)) ∧ Measurable (fun u ↦ log (studentScale u)) ∧
      Measurable (Function.uncurry stuPhi) := by
  have hg := gamma_meas
  unfold Function.uncurry student studentScale stuPhi
  exact ⟨by fun_prop, by fun_prop, by fun_prop⟩

end Asymptotics.ThinEdge
