module

public import Asymptotics.Families.GenBetaGammaSelected

set_option linter.style.header false

/-! # The lower shape conditional on positive fitted power

The ordinary branch has limiting mass one half. On that branch the
lower shape divided by the fourth root of n tends to the gamma rate
divided by the square root of the positive fitted depth.

## Deviations

The statement uses bounded continuous tests conditional on a finite fit.
The true upper shape differs from one. It can be held or estimated.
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

theorem finite_mass (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1)
    (held : Bool) (H : Information J) :
    Q {z | 0 < projection held false H z 2} = 1/2 := by
  obtain ⟨w, hw, hh, hj, ho⟩ := efficient_axis held H
  have ht := axis_coordinate hq hr h₁ w
  have he := gaussian_half_nonpositive _ (Real.toNNReal_pos.mpr hj).ne'
  rw [← ht.map_eq, Measure.map_apply_of_aemeasurable ht.aemeasurable measurableSet_Iic] at he
  have eq : {z | 0 < projection held false H z 2} =
      ((fun z : V ↦ ⟪z, w⟫) ⁻¹' Iic 0)ᶜ := by
    ext z
    simp [depth_positive H hw hh hj ho]
  rw [eq, measure_compl ((show Measurable (fun z : V ↦ ⟪z, w⟫) by fun_prop)
    measurableSet_Iic) (measure_ne_top _ _), he, measure_univ]
  apply (ENNReal.add_left_inj (show (1 / 2 : ℝ≥0∞) ≠ ⊤ by finiteness)).mp
  rw [tsub_add_cancel_of_le ENNReal.half_le_self, ENNReal.add_halves]

private theorem flag {X : Type*} (z : X → ℝ) (x : X) :
    1 - (if z x ≤ 0 then (1 : ℝ) else 0) = {a | 0 < z a}.indicator (fun _ ↦ 1) x := by
  by_cases hp : 0 < z x
  · simp [hp, not_le.mpr hp]
  · simp [hp, le_of_not_gt hp]

theorem conditional_law (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1)
    (hm : MaximizesInProbability s F (domain q r held false) m)
    (test : BoundedContinuousFunction ℝ ℝ) :
    let H := Chaining.faceInformation (scoreMoments hq hr h₁).posDef
    let U := fun z ↦ projection held false H z 2
    Tendsto (fun n ↦ (∫ ω in finiteSelection m n, test (scaledLower q r m n ω) ∂P) /
      P.real (finiteSelection m n)) atTop
      (𝓝 ((∫ z in {w | 0 < U w}, test (r / sqrt (U z)) ∂Q) / Measure.real Q {w | 0 < U w})) := by
  intro H U
  obtain ⟨a, ha, _⟩ := exists_global hq hr h₁ s held true
  have hl := selected_law hq hr h₁ hm ha
  refine conditional_lower (m := m) q r hl (f := fun y ↦ y.1.1.2.1.1) (by fun_prop)
    (fun _ _ ↦ rfl) (g := fun y ↦ 1 - y.2) (by fun_prop) ?_ ?_ ?_ test
  · exact fun n ω ↦ flag (fun x ↦ m.estimate n x 2) ω
  · exact flag U
  · change 0 < Q {z | 0 < projection held false H z 2}
    rw [finite_mass hq hr h₁]
    norm_num


end
end Asymptotics.GenBetaGamma
end
