module

public import Asymptotics.Families.EdgeLineGraph

set_option linter.style.header false

/-! # Global likelihood with a held moment and free shape

The restriction uses physical join, narrow width, log broad width and shape.
Only the comparison window and its first-order approximation use mixed rates.

## Deviations

The sample indicator records contact only when the truth is on the shape bound.
The local chart, small-width selection and curvature conditions are separate inputs.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}

def LineExact (L : ℝ → ℝ → ℝ) (N : ℝ → ℝ) (φ : ℝ → ℝ → ℝ) (v c m : ℝ)
    (S : ℝ → ℝ → JointParam → Prop) {n : ℕ} (x : Fin n → ℝ) (D A : ℝ) (r : JointParam) : Prop :=
  Admissible (fun i ↦ c * n * x i) D A ∧ m ≤ jointTrial v n r 1 ∧
    S (D / (n * c)) (A / n) (jointTrial v n r) ∧
    ∀ d a t, Admissible (fun i ↦ c * n * x i) d a → m ≤ jointTrial v n t 1 →
      S (d / (n * c)) (a / n) (jointTrial v n t) →
      freeGain L N φ v c x d a t ≤ freeGain L N φ v c x D A r

structure LineFit (s : IIDSample P ν) (L : ℝ → ℝ → ℝ) (N : ℝ → ℝ) (φ : ℝ → ℝ → ℝ)
    (v c m : ℝ) (S : ℝ → ℝ → JointParam → Prop)
    (D A : ℕ → Ω → ℝ) (r : ℕ → Ω → JointParam) : Prop where
  meas : ∀ n, AEMeasurable (fun ω ↦ (D n ω, A n ω, r n ω)) P
  exact : Tendsto (fun n : ℕ ↦ P {ω | ¬ LineExact L N φ v c m S (fun i : Fin n ↦ s.obs i ω)
    (D n ω) (A n ω) (r n ω)}) atTop (𝓝 0)

noncomputable def lineSample (s : IIDSample P ν) (L : ℝ → ℝ → ℝ) (N : ℝ → ℝ)
    (φ : ℝ → ℝ → ℝ) (v c m : ℝ) (D A : ℕ → Ω → ℝ) (r : ℕ → Ω → JointParam)
    (n : ℕ) (ω : Ω) : FreeReport × ℝ :=
  (freeSample s L N φ v c D A r n ω, if v = m ∧ r n ω 1 = 0 then 1 else 0)

def LineSelection (s : IIDSample P ν) (L : ℝ → ℝ → ℝ) (N : ℝ → ℝ) (φ : ℝ → ℝ → ℝ)
    (v c m : ℝ) (S : ℝ → ℝ → JointParam → Prop) : Prop :=
  ∀ B : ℝ, 0 < B → ∀ ε > (0 : ℝ), ∃ δ > 0, ∀ᶠ n : ℕ in atTop,
    P {ω | ¬ ∀ D A r Y, LineExact L N φ v c m S (fun i : Fin n ↦ s.obs i ω) D A r →
      IsLeast (range fun i : Fin n ↦ c * n * s.obs i ω) Y → |D| ≤ B → ‖r‖ ≤ B →
      |Y| ≤ B → A ≤ δ → A = 0 ∧ D = Y} ≤ ENNReal.ofReal ε

def LineCurve (s : IIDSample P ν) (L : ℝ → ℝ → ℝ) (N : ℝ → ℝ) (φ : ℝ → ℝ → ℝ)
    (v c m : ℝ) (S : ℝ → ℝ → JointParam → Prop) : Prop :=
  v = m → ∀ B > (0 : ℝ), ∀ δ > (0 : ℝ), ∃ C > (0 : ℝ),
    Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ D A r,
      LineExact L N φ v c m S (fun i : Fin n ↦ s.obs i ω) D A r →
      |D| ≤ B → (A = 0 ∨ δ ≤ A) → A ≤ B → ‖r‖ ≤ B → 0 < r 1 →
      ∀ u ∈ Icc (0 : ℝ) 1, ∀ t : JointParam, ‖t‖ ≤ B → t 1 = r 1 + u →
        S (D / (n * c)) (A / n) (jointTrial v n t) →
        let F := freeGain L N φ v c (fun i : Fin n ↦ s.obs i ω) D A
        F r - C * u^2 ≤ F t}) atTop (𝓝 0)

def LineLifts (v c : ℝ) (S : ℝ → ℝ → JointParam → Prop) (q : JointParam) (e : ℕ → ℝ) : Prop :=
  ∀ B > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ D A : ℝ, |D| ≤ B → 0 ≤ A → A ≤ B →
    ∀ u : ℝ, |u| ≤ B →
      (∃ w : JointParam, S (D / (n * c)) (A / n) (jointTrial v n w) ∧ w 1 = u ∧
        dist w (u • q) ≤ e n) ∧
      ∀ w : JointParam, ‖w‖ ≤ B → S (D / (n * c)) (A / n) (jointTrial v n w) →
        w 1 = u → dist w (u • q) ≤ e n

abbrev LinePoint := (ℝ × ℝ) × ℝ

def LineChart (v : ℝ) (S : ℝ → ℝ → JointParam → Prop) (G : LinePoint → ℝ) : Prop :=
  G ((0,0),v) = 0 ∧ ContDiffAt ℝ 2 G ((0,0),v) ∧
  ∀ᶠ p : (ℝ × ℝ) × JointParam in 𝓝 ((0,0), (jointPoint v).truth),
    0 ≤ p.1.2 → (S p.1.1 p.1.2 p.2 ↔ p.2 0 = G (p.1, p.2 1))
end Asymptotics.ThinEdge
