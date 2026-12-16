module

public import Asymptotics.Families.EdgeInteriorLimit
public import Asymptotics.Families.EdgeInteriorExist

set_option linter.style.header false

/-! # Global maximizers at half GED and Student laws with interior shape

A measurable global fit exists with probability tending to one.
All such fits have the same limiting report, including the exact
hard decision, first depth and maximized gain. The regular
pair is independent of the edge winner and has inverse information covariance.

## Deviations

The result uses oriented and standardized observations. Both moments
are free. Width zero is included, and the shape lies strictly above the
lower fitting bound at truth. The score coordinates are log broad width
and shape. They can be correlated with each other.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Filter Set Real

namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L φ : ℝ → ℝ → ℝ} {N : ℝ → ℝ} {v c m : ℝ}
    {f : ℝ → JointParam} {J : Matrix (Fin 2) (Fin 2) ℝ}

def FreeFitLaw {ν : Measure ℝ} (s : IIDSample P ν)
    (L : ℝ → ℝ → ℝ) (N : ℝ → ℝ) (φ : ℝ → ℝ → ℝ)
    (v c m : ℝ) (J : Matrix (Fin 2) (Fin 2) ℝ) : Prop :=
  (∃ D A r, FreeFit s L N φ v c m D A r) ∧
  ∃ a : (ℕ → ℝ) → Option (ℝ × ℝ), Measurable a ∧
    (∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w) ∧
    ∀ D A r, FreeFit s L N φ v c m D A r →
      TendstoInDistribution (freeSample s L N φ v c D A r) atTop
        (freeResult (L v) a J) (fun _ ↦ P) (freeLaw J) ∧
      TendstoInDistribution r atTop id (fun _ ↦ P) (multivariateGaussian 0 J⁻¹)

theorem Family.free_fit_law (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    (hv : m < v) (hc : FreeConsistent s L N φ v c m)
    (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
    (hmeas : Measurable (Function.uncurry L) ∧ Measurable N ∧ Measurable (Function.uncurry φ))
    (hb : JointExpansion s N φ v c f (Matrix.toEuclideanCLM (𝕜 := ℝ) J))
    (hs : ScoreMoments (halfLaw (L v) c) f J) (hsel : FreeSelection s L φ v c)
    (hw : ∀ᵐ w ∂spacingLaw, ∃! i, i ∈ winners (L v) (clock w))
    (hex : ∃ D A r, FreeFit s L N φ v c m D A r) :
    FreeFitLaw s L N φ v c m J := by
  obtain ⟨a, ha, hwin⟩ := h.choice hw
  have hu : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w := by
    filter_upwards [hw, hwin] with w hn hi
    exact ⟨hi, fun _ hj ↦ hn.unique hj hi⟩
  refine ⟨hex, a, ha, hu, ?_⟩
  intro D A r fit
  have ht := fit.full_limit h hv hc hN hφ hmeas hb hs hsel ha hu
  exact ⟨ht, regular_limit_of_free_report hs ht⟩

theorem power_free_fit_limit (hv : 1 < v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) :
    let μ := halfLaw (power (powerScale v) v) (powerScale v)
    let g := jointScore μ (fun x ↦ powScore v x 0) (powShape v)
    FreeFitLaw s (power (powerScale v)) (fun u ↦ log (powerScale u)) powPhi v
      (powerScale v) 1 (scoreCovariance μ g) := by
  have hp := zero_lt_one.trans hv
  exact (power_family hp).free_fit_law s hv (power_free_consistent hv.le s)
    power_log_cont power_smooth.cont (power_gain_meas _) (power_joint_expansion hp s)
    (power_joint_moments hp) (power_free_selection hp s) (power_winner hp)
    (power_free_exists hv.le s)

theorem student_free_fit_limit (hv : 2 < v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v))) :
    let μ := halfLaw (student (studentScale v) v) (studentScale v)
    let g := jointScore μ (fun x ↦ stuScore v x 0) (stuShape v)
    FreeFitLaw s (student (studentScale v)) (fun u ↦ log (studentScale u)) stuPhi v
      (studentScale v) 2 (scoreCovariance μ g) := by
  have hp := two_pos.trans hv
  exact (student_family hp).free_fit_law s hv (student_free_consistent hv.le s)
    student_log_cont student_smooth.cont (student_gain_meas _) (student_joint_expansion hp s)
    (student_joint_moments hp) (student_free_selection hp s) (student_winner hp)
    (student_free_exists hv.le s)

end Asymptotics.ThinEdge
