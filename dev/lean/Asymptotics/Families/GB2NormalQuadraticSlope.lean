module

public import Asymptotics.Families.GB2NormalQuadraticFit
public import Mathlib.Analysis.Calculus.MeanValue

set_option linter.style.header false

/-! # Gradient comparison for the gamma boundary

An upper bound on the directional derivative error along the segment
between the fitted trial and the gamma face controls the finite
difference error, even at arbitrarily small positive height.

## Deviations

The objective and gradient errors are hypotheses in the scaled chart.
Continuity suffices at the two ends of the segment.
-/

@[expose] public section

namespace Asymptotics.GB2NormalQuadratic
open EMGNormalMoments Set

/-- Vary height while preserving the orthogonal log scale. -/
noncomputable def segment (L : Chart → ℝ) (u v x h t : ℝ) :=
  L (u, v + (h - t)/2, x, t)

variable {z : V} {L : Chart → ℝ} {u v x h ε δ : ℝ}

/-- Use the one-sided gradient error in the adjusted fourth coordinate
to supply the comparison at the face. -/
theorem Comparison.of_gradient {g : ℝ → ℝ}
    (hh : 0 ≤ h) (hfit : L (fit z) ≤ L (u, v, x, h))
    (hface : L (u, v + h / 2, x, 0) ≤ L (u, v, x, h))
    (hf : |L (fit z) - objective z (fit z)| ≤ ε)
    (he : |L (u, v, x, h) - objective z (u, v, x, h)| ≤ ε)
    (hc : ContinuousOn (segment L u v x h) (Icc 0 h))
    (hd : ∀ t ∈ Ioo 0 h, HasDerivAt (segment L u v x h) (g t) t)
    (hb : ∀ t ∈ Ioo 0 h, g t + t / 3 + 30 * z 3 ≤ δ) :
    Comparison z L u v x h ε δ := by
  refine ⟨hh, hfit, hface, hf, he, ?_⟩
  rw [retract]
  rcases hh.eq_or_lt with hzero | hp
  · simp [← hzero]
  let E (t : ℝ) := segment L u v x h t + t^2/6 + 30 * z 3 * t
  have hec : ContinuousOn E (Icc 0 h) := by
    unfold E
    exact (hc.add (by fun_prop)).add (by fun_prop)
  have hed (t : ℝ) (ht : t ∈ Ioo 0 h) :
      HasDerivAt E (g t + t / 3 + 30 * z 3) t := by
    convert ((hd t ht).add (((hasDerivAt_id' t).pow 2).div_const 6)).add
      ((hasDerivAt_id' t).const_mul (30 * z 3)) using 1
    ring
  obtain ⟨t, ht, hs⟩ := exists_hasDerivAt_eq_slope E _ hp hec hed
  have hbound := hb t ht
  rw [hs] at hbound
  have hdiff := (div_le_iff₀ (sub_pos.mpr hp)).mp hbound
  simp only [E, segment, sub_self, zero_div, add_zero, sub_zero] at hdiff
  linarith only [hdiff]

end Asymptotics.GB2NormalQuadratic
