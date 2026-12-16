module

public import Asymptotics.Families.EdgeBoundLimit
public import Asymptotics.Families.EdgeBoundLoss
public import Asymptotics.Families.EdgeInteriorFamilies

set_option linter.style.header false

/-! # Global fit at half GED shape one and half Student shape two

The same Poisson optimization as at interior shape determines the
edge. The two regular coordinates have a projected Gaussian law. The
shape contact indicator converges jointly with the full report and has
limiting probability one half.

## Deviations

The theorem uses oriented samples and the inclusive maximum with
both moments free. Student shape two is a limit in the model requiring
finite variance. Selecting it records a closure fit.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Filter Set Real Topology
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L φ : ℝ → ℝ → ℝ} {N W : ℝ → ℝ} {v c : ℝ}
    {f : ℝ → JointParam} {J : Matrix (Fin 2) (Fin 2) ℝ}

def BoundFitLaw {ν : Measure ℝ} (s : IIDSample P ν) (L : ℝ → ℝ → ℝ)
    (N : ℝ → ℝ) (φ : ℝ → ℝ → ℝ) (v c : ℝ) (J : Matrix (Fin 2) (Fin 2) ℝ) : Prop :=
  (∃ D A r, FreeFit s L N φ v c v D A r) ∧
  freeLaw J {p | freeOpt J p.2 1 ≤ 0} = 1 / 2 ∧
  ∃ a : (ℕ → ℝ) → Option (ℝ × ℝ), Measurable a ∧
    (∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w) ∧
    ∀ D A r, FreeFit s L N φ v c v D A r →
      TendstoInDistribution (boundSample s L N φ v c D A r) atTop
        (boundResult (L v) a J) (fun _ ↦ P) (freeLaw J) ∧
      Tendsto (fun n ↦ P {ω | jointTrial v n (r n ω) 1 = v}) atTop (𝓝 (1 / 2))

theorem Family.bound_fit_law (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    (hc : FreeConsistent s L N φ v c v)
    (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
    (hmeas : Measurable (Function.uncurry L) ∧ Measurable N ∧ Measurable (Function.uncurry φ))
    (hb : JointExpansion s N φ v c f (Matrix.toEuclideanCLM (𝕜 := ℝ) J))
    (hs : ScoreMoments (halfLaw (L v) c) f J) (hsel : FreeSelection s L φ v c)
    (hw : ∀ᵐ w ∂spacingLaw, ∃! i, i ∈ winners (L v) (clock w))
    (hr : KernelRegular v N φ W) (ht : WeightTight s W)
    (hL : ∀ u, 0 < u → ∀ y, L u (c * y) = φ u y)
    (hex : ∃ D A r, FreeFit s L N φ v c v D A r) :
    BoundFitLaw s L N φ v c J := by
  obtain ⟨a, ha, hwin⟩ := h.choice hw
  have hu : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w := by
    filter_upwards [hw, hwin] with w hn hi
    exact ⟨hi, fun _ hj ↦ hn.unique hj hi⟩
  refine ⟨hex, (bound_sign_law hs s).2, a, ha, hu, ?_⟩
  intro D A r fit
  have hq := hr.winner_curve h.peak hL s ht
  have hlim := fit.bound_limit h hc hN hφ hmeas hb hs hsel hq ha hu
  exact ⟨hlim, bound_frequency (r := r) hs s (hlim.continuous_comp continuous_snd) v⟩

theorem power_bound_fit_limit
    (s : IIDSample P (halfLaw (power (powerScale 1) 1) (powerScale 1))) :
    let μ := halfLaw (power (powerScale 1) 1) (powerScale 1)
    let g := jointScore μ (fun x ↦ powScore 1 x 0) (powShape 1)
    BoundFitLaw s (power (powerScale 1)) (fun u ↦ log (powerScale u)) powPhi 1
      (powerScale 1) (scoreCovariance μ g) := by
  have hp : (0 : ℝ) < 1 := one_pos
  refine (power_family hp).bound_fit_law s (power_free_consistent le_rfl s)
    power_log_cont power_smooth.cont (power_gain_meas _) (power_joint_expansion hp s)
    (power_joint_moments hp) (power_free_selection hp s) (power_winner hp)
    (power_regular hp) (power_weight_tight le_rfl s) ?_ (power_free_exists le_rfl s)
  intro u _ y
  rw [power, powPhi, mul_div_cancel_left₀ _ (powerScale_pos hp).ne']

theorem student_bound_fit_limit
    (s : IIDSample P (halfLaw (student (studentScale 2) 2) (studentScale 2))) :
    let μ := halfLaw (student (studentScale 2) 2) (studentScale 2)
    let g := jointScore μ (fun x ↦ stuScore 2 x 0) (stuShape 2)
    BoundFitLaw s (student (studentScale 2)) (fun u ↦ log (studentScale u)) stuPhi 2
      (studentScale 2) (scoreCovariance μ g) := by
  have hp : (0 : ℝ) < 2 := two_pos
  refine (student_family hp).bound_fit_law s (student_free_consistent le_rfl s)
    student_log_cont student_smooth.cont (student_gain_meas _) (student_joint_expansion hp s)
    (student_joint_moments hp) (student_free_selection hp s) (student_winner hp)
    (student_regular hp) (student_weight_tight le_rfl s) ?_ (student_free_exists le_rfl s)
  intro u _ y
  rw [student, stuPhi, mul_div_cancel_left₀ _ (studentScale_pos hp).ne']

end Asymptotics.ThinEdge
