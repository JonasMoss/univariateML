module

public import Asymptotics.Families.EdgeFitFamilies

set_option linter.style.header false

/-! # Held-shape fits with a scale equation

In oriented units the mean equation is d + H (b - a) = H.
A function of scaled join and narrow width specifies broad scale.
We retain the log scale as a separate variable to keep the feasible
graph closed even when the prescribed scale approaches zero.

## Deviations

The chart has positive broad width and admits zero narrow width.
The constant H represents the unit half-law mean in the application.
The restriction itself makes sense for any positive H.
-/

@[expose] public section

open MeasureTheory Filter Topology Set Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

noncomputable def meanScale (c H : ℝ) (n : ℕ) (D A : ℝ) :=
  1 + (A - D / (c * H)) / n

def MomentExact (l φ : ℝ → ℝ) (c : ℝ) (b : ℕ → ℝ → ℝ → ℝ)
    {n : ℕ} (x : Fin n → ℝ) (D A r : ℝ) : Prop :=
  Admissible (fun i ↦ c * n * x i) D A ∧ exp (r / sqrt n) = b n D A ∧
  ∀ d a t, Admissible (fun i ↦ c * n * x i) d a → exp (t / sqrt n) = b n d a →
    heldGain l φ c x d a t ≤ heldGain l φ c x D A r

structure MomentFit (s : IIDSample P ν) (l φ : ℝ → ℝ) (c : ℝ)
    (b : ℕ → ℝ → ℝ → ℝ) (D A r : ℕ → Ω → ℝ) : Prop where
  meas : ∀ n, AEMeasurable (fun ω ↦ (D n ω, A n ω, r n ω)) P
  exact : Tendsto (fun n : ℕ ↦ P {ω | ¬ MomentExact l φ c b (fun i : Fin n ↦ s.obs i ω)
    (D n ω) (A n ω) (r n ω)}) atTop (𝓝 0)

def MomentSelection (s : IIDSample P ν) (l φ : ℝ → ℝ) (c : ℝ)
    (b : ℕ → ℝ → ℝ → ℝ) : Prop :=
  ∀ B : ℝ, 0 < B → ∀ ε > (0 : ℝ), ∃ δ > 0, ∀ᶠ n : ℕ in atTop,
    P {ω | ¬ ∀ D A r Y : ℝ, MomentExact l φ c b (fun i : Fin n ↦ s.obs i ω) D A r →
      IsLeast (range fun i : Fin n ↦ c * n * s.obs i ω) Y → |D| ≤ B → |r| ≤ B →
      |Y| ≤ B → A ≤ δ → A = 0 ∧ D = Y} ≤ ENNReal.ofReal ε

end Asymptotics.ThinEdge
