module

public import Asymptotics.Families.EdgeLineFit

set_option linter.style.header false

/-! # The likelihood along a held moment chart

The join and the narrow width fix two clipped residuals. Only the
broad residual sees the moving log scale. The two log kernels share
a shape normalizer, so one copy is subtracted.

## Deviations

The equality uses total division. At zero narrow width the statistical
interpretation of the gain requires admissibility.
-/

@[expose] public section

open Real
namespace Asymptotics.ThinEdge

noncomputable def lineParam (G : LinePoint → ℝ) (p : LinePoint) : JointParam :=
  WithLp.toLp 2 ![G p, p.2]

noncomputable def lineOffset (N : ℝ → ℝ) (G : LinePoint → ℝ) (p : LinePoint) :=
  N p.2 + log (1 + p.1.2 / exp (G p))

noncomputable def lineTerm (N : ℝ → ℝ) (φ : ℝ → ℝ → ℝ) (G : LinePoint → ℝ)
    (y w : ℝ) (p : LinePoint) :=
  jointLog N φ y (lineParam G p) + jointLog N φ w (lineParam (fun _ ↦ 0) p) -
    lineOffset N G p

noncomputable def lineObjective (N : ℝ → ℝ) (φ : ℝ → ℝ → ℝ) (G : LinePoint → ℝ)
    (c : ℝ) {n : ℕ} (x : Fin n → ℝ) (D A : ℝ) (u : ℝ) :=
  ∑ i, lineTerm N φ G (max (x i - D / (n * c)) 0) (max ((D - c * n * x i) / A) 0 / c)
    ((D / (n * c), A / n), u)

theorem freeGain_line {N : ℝ → ℝ} {L φ : ℝ → ℝ → ℝ} {G : LinePoint → ℝ}
    {v c : ℝ} (hc : 0 < c) (hL : ∀ u, 0 < u → ∀ y, L u (c * y) = φ u y)
    {n : ℕ} {x : Fin n → ℝ} {D A : ℝ} {r : JointParam}
    (hr : jointTrial v n r 0 = G ((D / (n * c), A / n), jointTrial v n r 1))
    (hu : 0 < jointTrial v n r 1) :
    freeGain L N φ v c x D A r = lineObjective N φ G c x D A (jointTrial v n r 1) -
      ∑ i, (N v - φ v (x i)) := by
  have he (i : Fin n) :
      lineTerm N φ G (max (x i - D / (n * c)) 0) (max ((D - c * n * x i) / A) 0 / c)
        ((D / (n * c), A / n), jointTrial v n r 1) =
      jointGain N φ v (x i) (D / (n * c)) (jointTrial v n r) +
        (N v - φ v (x i)) - L (jointTrial v n r 1) (max ((D - c * n * x i) / A) 0) -
        log (1 + A / (n * exp (jointTrial v n r 0))) := by
    have hw := div_nonneg (le_max_right ((D - c * n * x i) / A) 0) hc.le
    simp only [lineTerm, jointLog, lineParam, lineOffset, WithLp.ofLp_toLp,
      Matrix.cons_val_zero, Matrix.cons_val_one, exp_zero, div_one,
      max_eq_left hw, max_eq_left (le_max_right (x i - D / (n * c)) 0)]
    rw [← hr, ← hL _ hu (max ((D - c * n * x i) / A) 0 / c),
      mul_div_cancel₀ _ hc.ne', show A / (n : ℝ) / exp (jointTrial v n r 0) =
        A / (n * exp (jointTrial v n r 0)) by simp [div_eq_mul_inv, mul_assoc, mul_comm]]
    unfold jointGain
    ring
  unfold freeGain sampleGain lineObjective
  simp_rw [he]
  rw [Finset.sum_sub_distrib, Finset.sum_sub_distrib, Finset.sum_add_distrib,
    Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  ring

end Asymptotics.ThinEdge
