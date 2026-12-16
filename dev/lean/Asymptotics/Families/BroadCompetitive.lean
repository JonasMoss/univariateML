module

public import Asymptotics.Families.BroadExpansion
public import Asymptotics.Families.EdgeSample

set_option linter.style.header false

/-! # Confinement of competitive trials with held shape

Insert the actual broad log likelihood in the finite-sample margin.
The normalized score pays for the linear scale term and leaves a quarter
of the information times the squared root-n displacement on the left.

## Deviations

This is an eventual implication for trials in a local chart on the
sample margin event. The radius may depend on the sample path. The
margin event has a separate finite-sample probability bound.
-/

public section

open MeasureTheory Filter Real
namespace Asymptotics.ThinEdge

private theorem absorb_score {N I : ℝ} (hN : 0 < N) (hI : 0 < I) (r S : ℝ) :
    r * S ≤ N * I / 8 * r ^ 2 + 2 * (S / sqrt N) ^ 2 / I := by
  rw [div_pow, sq_sqrt hN.le]
  field_simp
  nlinarith only [sq_nonneg (N * I * r - 4 * S)]

theorem BroadExpansion.competitive {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {ν : Measure ℝ} {s : IIDSample P ν} {φ f : ℝ → ℝ} {c I : ℝ}
    (h : BroadExpansion s φ f c I) (hc : 0 < c) (hI : 0 < I) :
    ∀ᵐ ω ∂P, ∀ ε > (0 : ℝ), ∃ ρ > 0, ∀ᶠ n : ℕ in atTop,
      ∀ (L : ℝ → ℝ → ℝ) (v δ K d r A V : ℝ),
      let x := depths s c n ω
      let D := n * d * c
      let H := ∑ i : Fin n, broadGain φ (s.obs i ω) d r
      let Z := (∑ i : Fin n, f (s.obs i ω)) / sqrt n
      Margin L v x δ ε K → 0 < δ → |d| < ρ → |r| < ρ →
      D < δ * n → A ≤ δ * n → exp r ≤ 1 + δ → Admissible x D A →
      -V ≤ sampleGain (L v) x D A (exp r) H →
      ε * (|D| + A) + n * I / 4 * r ^ 2 ≤ K + 2 * Z ^ 2 / I + V := by
  filter_upwards [h] with ω hw
  intro ε hε
  let e := min (ε * c) (I / 8)
  obtain ⟨ρ, hρ, hh⟩ := hw e (by unfold e; positivity)
  refine ⟨ρ, hρ, ?_⟩
  filter_upwards [hh, eventually_gt_atTop 0] with n hn hn' L v δ K d r A V
  intro x D H Z hm hδ hd hr hD hA hscale hf hfit
  have hn0 : 0 < (n : ℝ) := by exact_mod_cast hn'
  apply hm.competitive (u := v) (by simpa using hδ) hD hA (exp_pos _) hscale hf _ hfit
  have h1 : e * n * |d| ≤ ε * |D| := by
    unfold D
    rw [abs_mul, abs_mul, abs_of_pos hn0, abs_of_pos hc]
    exact (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right
      (min_le_left _ _) hn0.le) (abs_nonneg d)).trans_eq (by ring)
  have h2 : e * n * r ^ 2 ≤ I / 8 * n * r ^ 2 :=
    mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right (min_le_right _ _) hn0.le)
      (sq_nonneg _)
  have h3 := absorb_score hn0 hI r (∑ i : Fin n, f (s.obs i ω))
  have h4 := (abs_le.mp (hn d r hd hr)).2
  unfold H D Z
  unfold D at h1
  linarith only [h1, h2, h3, h4]

end Asymptotics.ThinEdge
