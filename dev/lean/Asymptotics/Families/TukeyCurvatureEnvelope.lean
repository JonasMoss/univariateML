module

public import Asymptotics.Families.TukeyTailTransfer
public import Asymptotics.Families.TukeyCurvature
public import Asymptotics.Families.TukeySeamBounds

set_option linter.style.header false

/-! # Consequences of local Tukey curvature bounds

The same squared envelope controls the mixed log likelihood derivative
and the boundary term after division by the nearer endpoint distance.
Its exponent gives both an integrable bound at nearby ranks and the
vanishing endpoint terms needed for integration by parts.

## Deviations

Both conclusions assume the local bounds in `CurvatureControl`.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory

namespace Asymptotics.TukeyLambdaRegular.Seam

def CurvatureControl (p v w : V) : Prop :=
  ∃ b : ℝ, 0 ≤ b ∧ b < 1 / 2 ∧ ∃ C : ℝ, ∀ᶠ q in 𝓝 p, ∀ u ∈ Ioo (0 : ℝ) 1,
    let m := min u (1-u)
    let E := m^(-b) * (1 + (|log u| + |log (1-u)|)^2)
    |curvature q v w u| ≤ C * E^2 ∧ |boundary q v w u| ≤ C * m * E^2

variable {p v w : V}

theorem CurvatureControl.limits (hc : CurvatureControl p v w) :
    Tendsto (boundary p v w) (𝓝[>] 0) (𝓝 0) ∧ Tendsto (boundary p v w) (𝓝[<] 1) (𝓝 0) := by
  obtain ⟨b, _, hb, C, hC⟩ := hc
  obtain ⟨h₀, h₁⟩ := tail_boundary_zero hb C
  have hp := hC.self_of_nhds
  constructor
  · apply squeeze_zero_norm' _ h₀
    filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with u hu
    exact (hp u hu).2
  · apply squeeze_zero_norm' _ h₁
    filter_upwards [Ioo_mem_nhdsLT zero_lt_one] with u hu
    exact (hp u hu).2

theorem CurvatureControl.envelope (hc : CurvatureControl p v w) :
    ∃ h : ℝ → ℝ, Measurable h ∧ IntegrableOn h (Ioo 0 1) ∧
      ∀ᶠ q in 𝓝 p, ∀ u ∈ Ioo (0 : ℝ) 1, ∀ t ∈ Ioo (0 : ℝ) 1,
        |t-u| < min u (1-u) / 2 → |curvature q v w t| ≤ h u := by
  obtain ⟨b, hb, hb', C, hC⟩ := hc
  obtain ⟨h, hm, hi, hh⟩ := tail_transfer hb hb' C
  refine ⟨h, hm, hi, ?_⟩
  filter_upwards [hC] with q hq
  exact fun u hu t ht hut ↦ (hq t ht).1.trans (hh u hu t ht hut)

end Asymptotics.TukeyLambdaRegular.Seam
