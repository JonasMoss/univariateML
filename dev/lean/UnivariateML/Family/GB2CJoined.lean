module

public import UnivariateML.Family.GB2CHeld
public import UnivariateML.Family.GB2CModal

import Mathlib.Tactic

set_option linter.style.header false

/-! # Joined failure classifications for the two held GB2 shape masks

## Deviations

The units are log-observation densities and the boundary traces are
pointwise on the observed sample. The upper-shape statement uses
reciprocal data and the negative log scale.
-/

@[expose] public section

open Real Filter Set MeasureTheory
open scoped Topology

namespace UnivariateML.GB2CJoined

noncomputable section

/-- Positive subsequence limits in the oriented chart. The held shape is
on the rising side. In the reflected chart gamma becomes inverse
transformed gamma and the right exponential becomes the power face. -/
def HeldLimits {n : ℕ} (y : Fin n → ℝ) (p : ℝ) (a q v : ℕ → ℝ) : Prop :=
  ∃ φ : ℕ → ℕ, StrictMono φ ∧
    ((∃ a₀ > 0, ∃ q₀ > 0, ∃ v₀ : ℝ, Tendsto (a ∘ φ) atTop (𝓝 a₀) ∧
      Tendsto (q ∘ φ) atTop (𝓝 q₀) ∧ Tendsto (v ∘ φ) atTop (𝓝 v₀)) ∨
    (∃ a₀ > 0, ∃ m₀ : ℝ, Tendsto (a ∘ φ) atTop (𝓝 a₀) ∧
      Tendsto (q ∘ φ) atTop atTop ∧
      Tendsto (fun j ↦ ∑ i, GBTGB2.logDensity (v (φ j)) (a (φ j)) p (q (φ j)) (y i))
        atTop (𝓝 (∑ i, (log a₀ + p * log p - log (Real.Gamma p) +
          p * a₀ * (y i - m₀) - p * exp (a₀ * (y i - m₀)))))) ∨
    (∃ D > 0, ∃ μ u : ℝ, Tendsto (a ∘ φ) atTop atTop ∧ u ∈ Icc 0 1 ∧
      (∀ i, μ ≤ y i) ∧ (∀ i, y i = μ → 0 < u) ∧
      ∀ i, Tendsto
        (fun j ↦ exp (GBTGB2.logDensity (v (φ j)) (a (φ j)) p (q (φ j)) (y i))) atTop
        (𝓝 (exp (log D - D * (y i - μ)) * (if y i = μ then u ^ p else 1)))))

/-- The constant branch gives divergence and necessary concentration.
The nonconstant branch classifies positive superlevels and realizes
both boundary families, including full contacts at a supported cutoff. -/
def HeldFailure {n : ℕ} (y : Fin n → ℝ) (p : ℝ) : Prop :=
  ((∀ i j, y i = y j) → ∀ t : Fin n,
    Tendsto (fun a : ℝ ↦ GB2CHeld.heldObjective y p (y t, a, p)) atTop atTop ∧
    ∀ (a q v : ℕ → ℝ), (∀ j, 0 < a j) → (∀ j, 0 < q j) →
      Tendsto (fun j ↦ GB2CHeld.heldObjective y p (v j, a j, q j)) atTop atTop →
      ∀ ε > 0,
        Tendsto (fun j ↦ ∫ x in Iic (y t - ε),
          exp (GBTGB2.logDensity (v j) (a j) p (q j) x)) atTop (𝓝 0) ∧
        Tendsto (fun j ↦ ∫ x in Ioi (y t + ε),
          exp (GBTGB2.logDensity (v j) (a j) p (q j) x)) atTop (𝓝 0)) ∧
  ((∃ i j, y i ≠ y j) →
    (∀ (c : ℝ) (a q v : ℕ → ℝ), (∀ j, 0 < a j) → (∀ j, 0 < q j) →
      (∀ j, c ≤ GB2CHeld.heldObjective y p (v j, a j, q j)) → HeldLimits y p a q v) ∧
    (∀ a > 0, ∀ m : ℝ,
      Tendsto (fun q : ℝ ↦ GB2CHeld.heldObjective y p (m - log (p / q) / a, a, q)) atTop
        (𝓝 (GB2CHeld.gammaFace y p a m))) ∧
    (∀ D > 0, ∀ μ : ℝ, (∀ i, μ ≤ y i) →
      Tendsto (fun a : ℝ ↦ ∑ i, GBTGB2.logDensity (μ - log a / a) a p (D / a) (y i))
        atTop (𝓝 (∑ i, (log D - D * (y i - μ))))))

/-- For held shape3, the two positive escaping families are transformed
gamma and Pareto. Constants can diverge and every diverging constant
path concentrates at its common observation. -/
theorem shape3_failure {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) {p : ℝ} (hp : 0 < p) :
    HeldFailure y p := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  constructor
  · intro hc t
    have he (v a q : ℝ) :
        GB2CHeld.heldObjective y p (v, a, q) = GBTGB2.logDensity v a p q (y t) := by
      unfold GB2CHeld.heldObjective
      simp only [show ∀ i, y i = y t from fun i ↦ hc i t, Finset.sum_const,
        Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, mul_div_cancel_left₀ _ hn'.ne']
    constructor
    · have ht := (GB2CModal.constant_sample_unbounded hn (y t) p p).atTop_mul_const
        (inv_pos.mpr hn')
      apply ht.congr
      intro a
      change (∑ _i : Fin n, GBTGB2.logDensity (y t) a p p (y t)) * (n : ℝ)⁻¹ =
        GB2CHeld.heldObjective y p (y t, a, p)
      rw [he]
      simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
      rw [mul_comm (n : ℝ), mul_assoc, mul_inv_cancel₀ hn'.ne', mul_one]
    · intro a q v ha hq ht ε hε
      simp only [he] at ht
      exact GB2CModal.constant_path_concentration hε (.of_forall ha)
        (.of_forall fun _ ↦ hp) (.of_forall hq) ht
  · intro hne
    refine ⟨fun c a q v ha hq hc ↦ GB2CHeld.held_lower_joint_exhaustion hn y hne hp c ha hq hc,
      ?_, fun D hD μ hμ ↦ GBTGB2.pareto_cutoff_path y hp hD hμ⟩
    intro a ha m
    exact (GBTGB2.held_lower_gamma_trace y hp ha (a := fun _ : ℝ ↦ a)
      (m := fun _ ↦ m) (q := id) tendsto_const_nhds tendsto_id tendsto_const_nhds).div_const n

/-- With shape1 held, reflection gives the inverse transformed-gamma and
power faces with the full upper-cutoff trace, together with constant
divergence and concentration. -/
theorem shape1_failure {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) {q : ℝ} (hq : 0 < q) :
    HeldFailure (fun i ↦ -y i) q :=
  shape3_failure hn (fun i ↦ -y i) hq

end
end UnivariateML.GB2CJoined
end
