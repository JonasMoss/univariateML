module

public import Asymptotics.Families.EdgeInteriorFit

set_option linter.style.header false

/-! # Shape variation at fixed join and widths

At most one side of the kernel contributes a nonzero residual. The
shape-dependent part of the gain is therefore an ordinary sum of
log kernels at a transformed sample. On a bounded window away from
arbitrarily small positive widths, the residual grows at most linearly
in the observation.

## Deviations

Zero thin width uses total division in the gain. Its likelihood
interpretation requires the usual admissibility condition.
-/

@[expose] public section

open Real
namespace Asymptotics.ThinEdge

noncomputable def shapeResidual (c : ℝ) (n : ℕ) (D A : ℝ) (r : JointParam) (x : ℝ) :=
  max (x - D / (n * c)) 0 / exp (r 0 / sqrt n) + max ((D - c * n * x) / A) 0 / c

noncomputable def shapeSum (N : ℝ → ℝ) (φ : ℝ → ℝ → ℝ) (v : ℝ) (n : ℕ)
    (y : Fin n → ℝ) (t : ℝ) :=
  ∑ i, jointLog N φ (y i) (jointTrial v n (t • EuclideanSpace.single 1 (1 : ℝ)))

variable {L φ : ℝ → ℝ → ℝ} {v c : ℝ} {n : ℕ} {D A : ℝ} {r r' : JointParam}

private theorem shapeResidual_nonneg (hc : 0 < c) (x : ℝ) :
    0 ≤ shapeResidual c n D A r x :=
  add_nonneg (div_nonneg (le_max_right _ _) (exp_pos _).le)
    (div_nonneg (le_max_right _ _) hc.le)

private theorem shapeResidual_loss (hc : 0 < c)
    (hL : ∀ u, 0 < u → ∀ y, L u (c * y) = φ u y)
    (hz : ∀ u, 0 < u → φ u 0 = 0) (hn : 0 < n) (ha : 0 ≤ A)
    {u : ℝ} (hu : 0 < u) (x : ℝ) :
    φ u (shapeResidual c n D A r x) =
      φ u (max (x - D / (n * c)) 0 / exp (r 0 / sqrt n)) +
        L u (max ((D - c * n * x) / A) 0) := by
  have hl (z : ℝ) : L u z = φ u (z / c) := by
    rw [← hL _ hu, mul_div_cancel₀ _ hc.ne']
  rw [hl, shapeResidual]
  rcases le_total x (D / (n * c)) with hx | hx
  · rw [max_eq_right (sub_nonpos.mpr hx), zero_div, zero_add, hz u hu, zero_add]
  have hD : D - c * n * x ≤ 0 :=
    sub_nonpos.mpr (((div_le_iff₀ (by positivity : 0 < (n : ℝ) * c)).mp hx).trans_eq
      (by ring))
  rw [max_eq_right (div_nonpos_of_nonpos_of_nonneg hD ha), zero_div, add_zero, hz u hu, add_zero]

private theorem freeGain_shape (N : ℝ → ℝ) (x : Fin n → ℝ) (hc : 0 < c)
    (hL : ∀ u, 0 < u → ∀ y, L u (c * y) = φ u y)
    (hz : ∀ u, 0 < u → φ u 0 = 0) (hn : 0 < n) (ha : 0 ≤ A)
    (hu : 0 < jointTrial v n r 1) :
    freeGain L N φ v c x D A r =
      shapeSum N φ v n (fun i ↦ shapeResidual c n D A r (x i)) (r 1) -
        ∑ i, (r 0 / sqrt n + (N v - φ v (x i))) -
        n * log (1 + A / (n * exp (r 0 / sqrt n))) := by
  have he (i : Fin n) :
      jointGain N φ v (x i) (D / (n * c)) (jointTrial v n r) -
        L (jointTrial v n r 1) (max ((D - c * n * x i) / A) 0) =
      jointLog N φ (shapeResidual c n D A r (x i))
        (jointTrial v n (r 1 • EuclideanSpace.single 1 (1 : ℝ))) -
        (r 0 / sqrt n + (N v - φ v (x i))) := by
    have h0 : jointTrial v n (r 1 • EuclideanSpace.single 1 (1 : ℝ)) 0 = 0 := by
      simp [jointTrial_zero]
    have h1 : jointTrial v n (r 1 • EuclideanSpace.single 1 (1 : ℝ)) 1 =
        jointTrial v n r 1 := by simp [jointTrial_one]
    rw [jointGain, jointLog, h0, h1, exp_zero, div_one, max_eq_left (shapeResidual_nonneg hc _),
      shapeResidual_loss hc hL hz hn ha hu, jointTrial_zero]
    ring
  unfold freeGain sampleGain shapeSum
  rw [jointTrial_zero, sub_right_comm, ← Finset.sum_sub_distrib, ← Finset.sum_sub_distrib]
  simp_rw [he]

theorem freeGain_diff_shape (N : ℝ → ℝ) (x : Fin n → ℝ) (hc : 0 < c)
    (hL : ∀ u, 0 < u → ∀ y, L u (c * y) = φ u y)
    (hz : ∀ u, 0 < u → φ u 0 = 0) (hn : 0 < n) (ha : 0 ≤ A)
    (hr : r 0 = r' 0) (hu : 0 < jointTrial v n r 1) (hu' : 0 < jointTrial v n r' 1) :
    freeGain L N φ v c x D A r' - freeGain L N φ v c x D A r =
      shapeSum N φ v n (fun i ↦ shapeResidual c n D A r (x i)) (r' 1) -
        shapeSum N φ v n (fun i ↦ shapeResidual c n D A r (x i)) (r 1) := by
  rw [freeGain_shape N x hc hL hz hn ha hu', freeGain_shape N x hc hL hz hn ha hu]
  simp only [shapeResidual, hr, sub_sub_sub_cancel_right]

theorem shapeResidual_bound {B δ : ℝ} (hc : 0 < c) (hB : 0 < B) (hd : 0 < δ) :
    ∃ K > 0, ∀ {n : ℕ} {D A : ℝ} {r : JointParam} {x : ℝ}, 0 < n → |D| ≤ B →
      (A = 0 ∨ δ ≤ A) → 1 / 2 ≤ exp (r 0 / sqrt n) → 0 < x →
      0 ≤ shapeResidual c n D A r x ∧ shapeResidual c n D A r x ≤ K * (1 + x) := by
  refine ⟨2 * (1 + B / c) + B / δ / c, by positivity, ?_⟩
  intro n D A r x hn hD hA hr hx
  refine ⟨shapeResidual_nonneg hc x, ?_⟩
  have hw : c ≤ (n : ℝ) * c := le_mul_of_one_le_left hc.le (by exact_mod_cast hn)
  have hs : |D / (n * c)| ≤ B / c := by
    rw [abs_div, abs_of_pos (hc.trans_le hw)]
    exact div_le_div₀ hB.le hD hc hw
  have hb : max (x - D / (n * c)) 0 / exp (r 0 / sqrt n) ≤ (x + B / c) / (1 / 2) :=
    div_le_div₀ (by positivity) (max_le (by linarith only [(abs_le.mp hs).1]) (by positivity))
      (by norm_num) hr
  have ht : max ((D - c * n * x) / A) 0 ≤ B / δ := by
    refine max_le ?_ (by positivity)
    rcases hA with h | h
    · rw [h, div_zero]
      positivity
    exact div_le_div₀ hB.le ((sub_le_self _ (by positivity)).trans (abs_le.mp hD).2) hd h
  refine (add_le_add hb (div_le_div_of_nonneg_right ht hc.le)).trans ?_
  linarith only [show 0 ≤ B / c * x by positivity, show 0 ≤ B / δ / c * x by positivity]

end Asymptotics.ThinEdge
