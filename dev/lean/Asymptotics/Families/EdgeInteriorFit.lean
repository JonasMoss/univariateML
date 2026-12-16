module

public import Asymptotics.Families.EdgeShapeFamilies
public import Asymptotics.Families.EdgeFitFamilies
public import Asymptotics.Families.EdgeFreeSelection

set_option linter.style.header false

/-! # Global fits with free log scale and shape at a half law

The exact comparison includes every finite regular trial satisfying
the lower shape bound and every admissible join and thin width.

## Deviations

A fit may fail to maximize on events of vanishing probability.
The positive broad width is encoded by its logarithm.
-/

@[expose] public section

open MeasureTheory Filter Topology
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

def FreeExact (L : ℝ → ℝ → ℝ) (N : ℝ → ℝ) (φ : ℝ → ℝ → ℝ) (v c m : ℝ)
    {n : ℕ} (x : Fin n → ℝ) (D A : ℝ) (r : JointParam) : Prop :=
  Admissible (fun i ↦ c * n * x i) D A ∧ m ≤ jointTrial v n r 1 ∧
    ∀ d a t, Admissible (fun i ↦ c * n * x i) d a → m ≤ jointTrial v n t 1 →
      freeGain L N φ v c x d a t ≤ freeGain L N φ v c x D A r

structure FreeFit (s : IIDSample P ν) (L : ℝ → ℝ → ℝ) (N : ℝ → ℝ) (φ : ℝ → ℝ → ℝ)
    (v c m : ℝ) (D A : ℕ → Ω → ℝ) (r : ℕ → Ω → JointParam) : Prop where
  meas : ∀ n, AEMeasurable (fun ω ↦ (D n ω, A n ω, r n ω)) P
  exact : Tendsto (fun n : ℕ ↦ P {ω | ¬ FreeExact L N φ v c m (fun i : Fin n ↦ s.obs i ω)
    (D n ω) (A n ω) (r n ω)}) atTop (𝓝 0)

def FreeTight (P : Measure Ω) (D A : ℕ → Ω → ℝ) (r : ℕ → Ω → JointParam) : Prop :=
  ∀ ε > (0 : ℝ), ∃ B > 0, ∀ᶠ n in atTop,
    P {ω | ¬ (|D n ω| ≤ B ∧ A n ω ≤ B ∧ ‖r n ω‖ ≤ B)} ≤ ENNReal.ofReal ε

abbrev FreeReport := (ℝ × ℝ × JointParam × ℝ) × ℝ × ℝ

noncomputable def freeSample (s : IIDSample P ν) (L : ℝ → ℝ → ℝ) (N : ℝ → ℝ)
    (φ : ℝ → ℝ → ℝ) (v c : ℝ) (D A : ℕ → Ω → ℝ) (r : ℕ → Ω → JointParam)
    (n : ℕ) (ω : Ω) : FreeReport :=
  ((D n ω, A n ω, r n ω, if A n ω = 0 then 1 else 0), ⨅ i, depths s c n ω i,
    freeGain L N φ v c (fun i : Fin n ↦ s.obs i ω) (D n ω) (A n ω) (r n ω))

end Asymptotics.ThinEdge
