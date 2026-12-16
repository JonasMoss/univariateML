module

public import Asymptotics.Families.EdgeShapeWald
public import Asymptotics.Families.EdgeShapePower
public import Asymptotics.Families.EdgeShapeStudent
public import Asymptotics.Families.EdgeShapeIdent

set_option linter.style.header false

/-! # Global mixed rates for free-shape half GED and Student fits

Physical localization covers the entire allowed shape range, including
its closure at infinity. The joint expansion then bounds the join and
thin width on the n scale and log broad width and shape on the square
root n scale.

## Deviations

The true shape is finite. The rates concern measurable feasible fits
competitive with truth with probability tending to one. Attainment,
selection among ties and the limiting argmax law are separate questions.
-/

public section

open Real MeasureTheory Filter Topology
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {v : ℝ}

theorem power_shape_localized (hv : 1 ≤ v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) :
    ShapeLocalized s powerK v 1 :=
  power_shape_kernel.localize (power_radial (zero_lt_one.trans_le hv)) s
    (power_shape_ident hv)

theorem power_free_consistent (hv : 1 ≤ v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) :
    FreeConsistent s (power (powerScale v)) (fun u ↦ log (powerScale u))
      powPhi v (powerScale v) 1 := by
  have hv' := zero_lt_one.trans_le hv
  have hc := powerScale_pos hv'
  refine (power_shape_localized hv s).free_consistent zero_lt_one hv' hc rfl
    (fun _ hu ↦ powerScale_pos hu) (fun _ hu ↦ power_shape_peak hu) ?_ ?_ ?_
  · intro u hu x
    simp [powerK, hu.ne']
  · exact fun _ hu ↦ zero_rpow hu.ne'
  · intro u _ x
    rw [power, powPhi, mul_div_cancel_left₀ _ hc.ne']

/-- Every measurable competitive GED fit is tight at the mixed rates. -/
theorem power_free_rate (hv : 1 ≤ v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v)))
    {D A : ℕ → Ω → ℝ} {r : ℕ → Ω → JointParam}
    (hmeas : ∀ n, AEMeasurable (fun ω ↦ (D n ω, A n ω, r n ω)) P)
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (Admissible (depths s (powerScale v) n ω) (D n ω) (A n ω) ∧
      1 ≤ jointTrial v n (r n ω) 1 ∧
      0 ≤ freeGain (power (powerScale v)) (fun u ↦ log (powerScale u)) powPhi v
        (powerScale v) (fun i : Fin n ↦ s.obs i ω) (D n ω) (A n ω) (r n ω))})
      atTop (𝓝 0)) :
    ∀ ε > (0 : ℝ), ∃ B > 0, ∀ᶠ n in atTop,
      P {ω | ¬ (|D n ω| ≤ B ∧ A n ω ≤ B ∧ ‖r n ω‖ ≤ B)} ≤ ENNReal.ofReal ε := by
  have hv' := zero_lt_one.trans_le hv
  exact (power_family hv').free_rate s (power_free_consistent hv s)
    (power_joint_expansion hv' s) (power_joint_moments hv') hmeas hfit

theorem student_shape_localized (hv : 2 ≤ v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v))) :
    ShapeLocalized s studentK v 2 :=
  student_shape_kernel.localize (student_radial (two_pos.trans_le hv)) s
    (student_shape_ident hv)

theorem student_free_consistent (hv : 2 ≤ v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v))) :
    FreeConsistent s (student (studentScale v)) (fun u ↦ log (studentScale u))
      stuPhi v (studentScale v) 2 := by
  have hv' := two_pos.trans_le hv
  have hc := studentScale_pos hv'
  refine (student_shape_localized hv s).free_consistent two_pos hv' hc rfl
    (fun _ hu ↦ studentScale_pos hu) (fun _ hu ↦ student_shape_peak hu) ?_ ?_ ?_
  · intro u hu x
    simp [studentK, hu.ne']
  · simp [stuPhi]
  · intro u _ x
    rw [student, stuPhi, mul_div_cancel_left₀ _ hc.ne']

/-- Every measurable competitive Student fit is tight at the mixed rates. -/
theorem student_free_rate (hv : 2 ≤ v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v)))
    {D A : ℕ → Ω → ℝ} {r : ℕ → Ω → JointParam}
    (hmeas : ∀ n, AEMeasurable (fun ω ↦ (D n ω, A n ω, r n ω)) P)
    (hfit : Tendsto (fun n ↦ P {ω | ¬ (Admissible (depths s (studentScale v) n ω) (D n ω) (A n ω) ∧
      2 ≤ jointTrial v n (r n ω) 1 ∧
      0 ≤ freeGain (student (studentScale v)) (fun u ↦ log (studentScale u)) stuPhi v
        (studentScale v) (fun i : Fin n ↦ s.obs i ω) (D n ω) (A n ω) (r n ω))})
      atTop (𝓝 0)) :
    ∀ ε > (0 : ℝ), ∃ B > 0, ∀ᶠ n in atTop,
      P {ω | ¬ (|D n ω| ≤ B ∧ A n ω ≤ B ∧ ‖r n ω‖ ≤ B)} ≤ ENNReal.ofReal ε := by
  have hv' := two_pos.trans_le hv
  exact (student_family hv').free_rate s (student_free_consistent hv s)
    (student_joint_expansion hv' s) (student_joint_moments hv') hmeas hfit

end Asymptotics.ThinEdge
