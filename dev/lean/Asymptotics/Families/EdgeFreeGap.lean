module

public import Asymptotics.Families.EdgeJointApprox
public import Asymptotics.Families.EdgeExact

set_option linter.style.header false

/-! # A uniform gap for nearby shapes

The same comparison radius works for every nearby shape for which the
join envelope is available. At common log scale and shape, comparing
two free gains cancels the change of the reference density, so the
same gap carries over to the joint fit.

## Deviations

The envelope and its empirical bound are hypotheses at the trial shape.
The comparison does not control changes in fitted shape between trials.
-/

public section

open Real Set
namespace Asymptotics.ThinEdge

theorem Family.free_gap {L : ℝ → ℝ → ℝ} {c v K : ℝ} (h : Family L c v)
    (hpos : ∀ t > 0, 0 < L v t) (hK : 0 < K) (M : ℝ) :
    ∃ δ > 0, ∀ {n : ℕ} {x : Fin n → ℝ} {Y D A r u ρ : ℝ}
      {φ : ℝ → ℝ → ℝ} {H : ℝ → ℝ},
      |u - v| < δ → JoinEnvelope (φ u) ρ H →
      (∀ i, 0 < x i) → IsLeast (range fun i ↦ c * n * x i) Y →
      (∀ i, x i ≤ Y / (n * c) ∨ ρ * x i ≤ x i - Y / (n * c)) →
      (∑ i, H (x i)) ≤ n * c * K →
      1 / 2 ≤ exp (r / sqrt n) → exp (r / sqrt n) ≤ 1 + δ →
      (D - Y ≤ δ ∨ (D - Y ≤ M ∧ A ≤ δ)) → 0 < A → A ≤ δ * n →
      Admissible (fun i ↦ c * n * x i) (min D Y) 0 ∧
        heldGain (L u) (φ u) c x D A r + A / 4 ≤ heldGain (L u) (φ u) c x (min D Y) 0 r := by
  obtain ⟨δ, hδ, hbound⟩ := h.first_gap hpos hK M
  refine ⟨δ, hδ, ?_⟩
  intro n x Y D A r u ρ φ H hu he hx hy hgap havg hr hr' hD hA hA'
  obtain ⟨i, hi⟩ := hy.1
  have hn : 0 < n := (Nat.zero_le _).trans_lt i.isLt
  have hY : 0 ≤ Y := by
    rw [← hi]
    exact mul_nonneg (mul_nonneg h.peak.le (Nat.cast_nonneg n)) (hx i).le
  exact hbound hy hu hD (exp_pos _) hr' hA hA' (he.bound hn h.peak hx hY hr hgap havg D)

variable (L : ℝ → ℝ → ℝ) (N : ℝ → ℝ) (φ : ℝ → ℝ → ℝ)
    (v c : ℝ) {n : ℕ} (x : Fin n → ℝ)

theorem freeGain_eq (D A : ℝ) (η : JointParam) :
    let u := jointTrial v n η 1
    freeGain L N φ v c x D A η = heldGain (L u) (φ u) c x D A (η 0) +
      ∑ i, (N u - N v + φ v (x i) - φ u (x i)) := by
  intro u
  have he (i : Fin n) :
      jointGain N φ v (x i) (D / (n * c)) (jointTrial v n η) =
        broadGain (φ u) (x i) (D / (n * c)) (η 0 / sqrt n) +
        (N u - N v + φ v (x i) - φ u (x i)) := by
    unfold jointGain broadGain u
    rw [jointTrial_zero]
    ring
  unfold freeGain heldGain sampleGain
  simp_rw [he]
  rw [Finset.sum_add_distrib, jointTrial_zero]
  unfold u
  ring

theorem freeGain_le_iff (D A D' A' : ℝ) (η : JointParam) (t : ℝ) :
    let u := jointTrial v n η 1
    freeGain L N φ v c x D A η + t ≤ freeGain L N φ v c x D' A' η ↔
      heldGain (L u) (φ u) c x D A (η 0) + t ≤ heldGain (L u) (φ u) c x D' A' (η 0) := by
  intro u
  rw [freeGain_eq, freeGain_eq, add_right_comm, add_le_add_iff_right]

end Asymptotics.ThinEdge

end
