module

public import Asymptotics.Families.GenBetaGammaGain
public import Asymptotics.Families.GenBetaGammaSteps
public import Asymptotics.Families.GenBetaGammaChord

public import Asymptotics.Face.JointDecision

set_option linter.style.header false

/-! # Exact gamma selection jointly with both estimates

The pure squared-power curvature bound turns the sign of the efficient
score into an exact decision. Its joint law retains both likelihood gains
and both scales of the physical fit.

## Deviations

The theorem applies to every measurable maximizing rule. Upper shape
one is excluded. No uniqueness inside either branch is required.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaGamma
noncomputable section

open ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
open GenBetaGammaScore (V raw score information)
open GenBetaGammaFaceChart (correction)
variable {q r : ℝ} {h : V}
local notation "μ" => gammaMeasure q r

open GenBetaGammaScore (scoreMoments)
local notation "J" => Matrix.toEuclideanCLM (𝕜 := ℝ) (information q r)

open Face
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "L" => ell q r
local notation "S" => score q r

local notation "Q" => multivariateGaussian 0 (information q r)
variable {s : IIDSample P (gammaMeasure q r)} {m a : EstimatorSequence Ω V} {held restricted : Bool}

local notation "F" => trialLog q r

open Face.ExactSelection
variable {w : V}

theorem decision (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1)
    (hw : w 2 = 1) (hh : held = true → w 1 = 0) (hj : 0 < ⟪J w, w⟫)
    (ho : ∀ x : V, (held = true → x 1 = 0) → ⟪J w, x⟫ = ⟪J w, w⟫ * x 2)
    (hm : MaximizesInProbability s F (domain q r held false) m) :
    ∀ᶠ i in highProbability P, m.estimate i.1 i.2 2 = 0 ↔
      ⟪normalizedScore s S i.1 i.2, w⟫ ≤ 0 := by
  obtain ⟨ρ, hp, B, hmB, hiB, hc⟩ := axis_chord hq hr
  obtain ⟨v, hv, hs⟩ := axis_law hq hr h₁ hj s
  exact selection_of_chord hq hr h₁ hw hh hj ho hp hmB hiB hc hv hs hm

theorem half_law (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1)
    (hm : MaximizesInProbability s F (domain q r held false) m) :
    Tendsto (fun n ↦ P {ω | m.estimate n ω 2 = 0}) atTop (𝓝 (1/2)) := by
  obtain ⟨w, hw, hh, hj, ho⟩ := efficient_axis held
    (Chaining.faceInformation (scoreMoments hq hr h₁).posDef)
  obtain ⟨v, hv, hs⟩ := axis_law hq hr h₁ hj s
  exact gaussian_probability hv hs (B := fun n ↦ {ω | m.estimate n ω 2 = 0})
    (highProbability_iff.mp (decision hq hr h₁ hw hh hj ho hm))

def selected (s : IIDSample P μ) (m a : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :=
  (report s m a n ω, if m.estimate n ω 2 ≤ 0 then (1 : ℝ) else 0)

def selectedLimit (held : Bool) (H : Information J) (z : V) :=
  (reportedLimit held H z, if projection held false H z 2 ≤ 0 then (1 : ℝ) else 0)

theorem selected_law (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1)
    (hm : MaximizesInProbability s F (domain q r held false) m)
    (ha : MaximizesInProbability s F (domain q r held true) a) :
    TendstoInDistribution (selected s m a) atTop
      (selectedLimit held (Chaining.faceInformation (scoreMoments hq hr h₁).posDef))
        (fun _ ↦ P) Q := by
  let H := Chaining.faceInformation (scoreMoments hq hr h₁).posDef
  obtain ⟨w, hw, hh, hj, ho⟩ := efficient_axis held H
  have hd := decision hq hr h₁ hw hh hj ho hm
  have h := joint_of_sign (global_law hq hr h₁ hm ha) (f := fun x ↦ ⟪x.1.1, w⟫)
    (by fun_prop) (axis_nonzero hq hr h₁ hj)
    (A := fun n ω ↦ m.estimate n ω 2 ≤ 0)
    (fun n ↦ measurableSet_le
      ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).measurable.comp
        (m.measurable_estimate n)) measurable_const)
    (by
      filter_upwards [wins_iff.mp hm, hd] with i hi he
      have hp : 0 ≤ m.estimate i.1 i.2 2 := hi.1.1.1
      change m.estimate i.1 i.2 2 ≤ 0 ↔ ⟪normalizedScore s S i.1 i.2, w⟫ ≤ 0
      rw [← he]
      exact ⟨fun hl ↦ le_antisymm hl hp, fun h ↦ h.le⟩)
  have he (z : V) : projection held false H z 2 ≤ 0 ↔ ⟪z, w⟫ ≤ 0 := by
    simpa only [not_lt] using not_congr (depth_positive H hw hh hj ho z)
  have hu : selectedLimit held H = fun z ↦ (reportedLimit held H z,
      if ⟪z, w⟫ ≤ 0 then (1 : ℝ) else 0) := by
    funext z
    simp only [selectedLimit, he]
  change TendstoInDistribution _ _ (selectedLimit held H) _ _
  rw [hu]
  exact h

end
end Asymptotics.GenBetaGamma
end
