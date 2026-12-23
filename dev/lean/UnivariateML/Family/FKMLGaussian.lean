module

public import Std

/-!
# Gaussian terms in the pointwise FKML limit experiment

See `dev/research/fkml/asymptotics.md`, “Result”. The pointwise objectives
are **twice** the log likelihood gain. The weighted scalar transition
criterion uses the unscaled gain. The regular coordinates live on a
cone, allowing the lower shape constraints, and each freely varying critical
endpoint contributes its own one-dimensional quadratic. The scalar type
is any linearly ordered field.

## Deviations
These are deterministic results conditional on the form of the limit
experiment. The regular block takes a feasible maximizer as input, or
equivalently a solution of the projection inequalities. Existence of that
projection, positive definiteness for FKML, stochastic convergence,
Gaussian laws and independence are outside the proofs. The joint formula
uses two freely varying critical endpoints, without dependent endpoint rows.
-/

@[expose] public section

namespace UnivariateML.FKML.Gaussian

open Lean.Grind Std

variable {R : Type} [Field R] [LE R] [LT R] [LawfulOrderLT R] [IsLinearOrder R] [OrderedRing R]
variable {n : Nat}

/-- Twice the critical endpoint criterion. -/
def critical (g z : R) : R := 2*g*z - z*z

omit [LE R] [LT R] [LawfulOrderLT R] [IsLinearOrder R] [OrderedRing R] in
theorem critical_gap (g z : R) :
    critical g g = g*g ∧ critical g g - critical g z = (z-g)*(z-g) := by
  unfold critical
  grind

theorem critical_unique {g z : R} (h : z ≠ g) : critical g z < critical g g := by
  have he := (critical_gap g z).2
  by_cases h' : z < g
  · have := OrderedRing.mul_pos (show 0 < g-z by grind) (show 0 < g-z by grind)
    grind
  · have := OrderedRing.mul_pos (show 0 < z-g by grind) (show 0 < z-g by grind)
    grind

/-- Scalar log likelihood gain in a transition experiment with information K. -/
def weighted (score K z : R) : R := z*score - K*z*z/2

theorem weighted_gap (score z : R) {K : R} (hK : 0 < K) :
    2 * (weighted score K (score/K) - weighted score K z) =
      K * ((z-score/K)*(z-score/K)) := by
  have h : (2 : R) ≠ 0 := by grind
  have h₁ := Field.div_mul_cancel (x := score) (Preorder.ne_of_gt hK)
  have h₂ := Field.div_mul_cancel (x := K*(score/K)*(score/K)) h
  have h₃ := Field.div_mul_cancel (x := K*z*z) h
  unfold weighted
  grind

theorem weighted_gain (score : R) {K : R} (hK : 0 < K) :
    weighted score K (score/K) = score*score / (2*K) := by
  have h : (2 : R) ≠ 0 := by grind
  have h₁ := Field.div_mul_cancel (x := score) (Preorder.ne_of_gt hK)
  have h₂ := Field.div_mul_cancel (x := K*(score/K)*(score/K)) h
  have h₃ := Field.div_mul_cancel (x := score*score) (show 2*K ≠ 0 by grind)
  unfold weighted
  grind

theorem weighted_unique (score : R) {K z : R} (hK : 0 < K) (hz : z ≠ score/K) :
    weighted score K z < weighted score K (score/K) := by
  have gap := weighted_gap score z hK
  have hs : 0 < (z-score/K)*(z-score/K) := by
    by_cases h : z < score/K
    · have := OrderedRing.mul_pos (show 0 < score/K-z by grind) (show 0 < score/K-z by grind)
      grind
    exact OrderedRing.mul_pos (by grind) (by grind)
  have := OrderedRing.mul_pos hK hs
  grind

/-- Linear combination of two regular-coordinate vectors. -/
def mix (a : R) (v : Fin n → R) (b : R) (w : Fin n → R) : Fin n → R :=
  fun i => a*v i + b*w i

/-- A realized linear score and positive definite information form on a cone. -/
structure Block (R : Type) [Field R] [LE R] [LT R] (n : Nat) where
  feasible : (Fin n → R) → Prop
  score : (Fin n → R) → R
  info : (Fin n → R) → (Fin n → R) → R
  cone : ∀ a v b w, 0 ≤ a → feasible v → 0 ≤ b → feasible w → feasible (mix a v b w)
  linear : ∀ a v b w, score (mix a v b w) = a*score v + b*score w
  bilinear : ∀ a v b w x, info (mix a v b w) x = a*info v x + b*info w x
  symmetric : ∀ v w, info v w = info w v
  positive : ∀ x, x ≠ (fun _ => 0) → 0 < info x x

namespace Block

variable (B : Block R n)

/-- Twice the regular gain. -/
def gain (v : Fin n → R) : R := 2*B.score v - B.info v v

/-- First-order projection conditions on a cone. -/
def projected (v : Fin n → R) : Prop :=
  B.feasible v ∧ B.score v = B.info v v ∧
    ∀ w, B.feasible w → B.score w ≤ B.info v w

def maximizes (v : Fin n → R) : Prop :=
  B.feasible v ∧ ∀ w, B.feasible w → B.gain w ≤ B.gain v

omit [LawfulOrderLT R] [IsLinearOrder R] [OrderedRing R] in
private theorem quad (a : R) (v : Fin n → R) (b : R) (w : Fin n → R) :
    B.info (mix a v b w) (mix a v b w) =
    a*a*B.info v v + 2*a*b*B.info v w + b*b*B.info w w := by
  rw [B.bilinear, B.symmetric v, B.symmetric w, B.bilinear, B.bilinear, B.symmetric w v]
  grind

private theorem distance_pos {v w : Fin n → R} (hne : v ≠ w) :
    0 < B.info v v - 2*B.info v w + B.info w w := by
  have h : mix 1 v (-1) w ≠ (fun _ => 0) := by
    intro hz
    apply hne
    funext i
    have he := congrFun hz i
    simp only [mix] at he
    grind
  have hp := B.positive _ h
  rw [B.quad] at hp
  grind

private theorem small_step {r d : R} (hr : 0 < r) (hd : 0 < d) :
    ∃ t : R, 0 ≤ t ∧ t ≤ 1 ∧ 0 < 2*t*r - t*t*d := by
  let t := r * (r+d)⁻¹
  have hp : 0 < r+d := by grind
  have ht : 0 < t := OrderedRing.mul_pos hr (Field.IsOrdered.inv_pos_iff.mpr hp)
  have hu : t ≤ 1 := by
    have := Field.mul_inv_cancel (Preorder.ne_of_gt hp)
    have := OrderedRing.mul_le_mul_of_nonneg_right (show r ≤ r+d by grind)
      (Preorder.le_of_lt (Field.IsOrdered.inv_pos_iff.mpr hp))
    unfold t
    grind
  refine ⟨t, by grind, hu, ?_⟩
  have htd : t * (r+d) = r := by
    unfold t
    have := Field.inv_mul_cancel (Preorder.ne_of_gt hp)
    grind
  have htr := OrderedRing.mul_pos ht hr
  have := OrderedRing.mul_pos ht (show 0 < 2*r-t*d by grind)
  grind

/-- If the directional derivative towards a feasible point were positive,
a sufficiently short step along the segment would improve the gain. -/
private theorem directional {v w : Fin n → R} (hv : B.maximizes v) (hw : B.feasible w) :
    B.score w - B.info v w ≤ B.score v - B.info v v := by
  by_cases hne : v = w
  · subst w
    exact le_refl _
  apply Classical.byContradiction
  intro h
  obtain ⟨t, ht, hu, hs⟩ := small_step
    (show 0 < B.score w - B.info v w - (B.score v - B.info v v) by grind)
    (B.distance_pos hne)
  have hmax := hv.2 _ (B.cone (1-t) v t w (by grind) hv.1 ht hw)
  unfold gain at hmax
  rw [B.linear, B.quad] at hmax
  grind

theorem projected_of_maximizes {v : Fin n → R} (hv : B.maximizes v) : B.projected v := by
  have ray (t : R) (ht : 0 ≤ t) : t*(B.score v - B.info v v) ≤ B.score v - B.info v v := by
    have h := B.directional hv (B.cone t v 0 v ht hv.1 (le_refl _) hv.1)
    rw [B.linear, B.symmetric v (mix t v 0 v), B.bilinear] at h
    grind
  have h₀ := ray 0 (le_refl _)
  have h₂ := ray 2 (by grind)
  have he : B.score v = B.info v v := by grind
  refine ⟨hv.1, he, ?_⟩
  intro w hw
  have := B.directional hv hw
  grind

theorem strict_of_projected {v w : Fin n → R} (hv : B.projected v)
    (hw : B.feasible w) (hne : v ≠ w) : B.gain w < B.gain v := by
  have h := B.distance_pos hne
  have he := hv.2.1
  have hw' := hv.2.2 w hw
  unfold gain
  grind

theorem maximizes_iff_projected (v : Fin n → R) : B.maximizes v ↔ B.projected v := by
  refine ⟨B.projected_of_maximizes, fun hv => ⟨hv.1, ?_⟩⟩
  intro w hw
  by_cases h : v = w
  · subst w
    exact le_refl _
  exact Preorder.le_of_lt (B.strict_of_projected hv hw h)

/-- Cone constraints preserve the information-norm formula for the gain. -/
theorem maximum_gain {v : Fin n → R} (hv : B.maximizes v) : B.gain v = B.info v v := by
  have := (B.projected_of_maximizes hv).2.1
  unfold gain
  grind

/-- Quantitative separation in the regular information norm. -/
theorem loss_bound {v w : Fin n → R} (hv : B.maximizes v) (hw : B.feasible w) :
    B.info v v - 2*B.info v w + B.info w w ≤ B.gain v - B.gain w := by
  have hp := B.projected_of_maximizes hv
  have h1 := hp.2.1
  have h2 := hp.2.2 w hw
  unfold gain
  grind

/-- Joint criterion at true shapes (1/2, 1/2) with both endpoints free. -/
def joint (gL gR : R) (w : Fin n → R) (x y : R) : R :=
  B.gain w + critical gL x + critical gR y

/-- The double-critical contribution adds the two squared endpoint scores. -/
theorem joint_gain {v : Fin n → R} (hv : B.maximizes v) (gL gR : R) :
    B.joint gL gR v gL gR = B.info v v + gL*gL + gR*gR := by
  unfold joint
  rw [B.maximum_gain hv, (critical_gap gL gL).1, (critical_gap gR gR).1]

private theorem critical_le (g z : R) : critical g z ≤ critical g g := by
  by_cases h : z = g
  · subst z
    exact le_refl _
  exact Preorder.le_of_lt (critical_unique h)

/-- The regular projection and both endpoint scores jointly give the
unique maximizer whenever the regular maximizer exists. -/
theorem joint_unique {v w : Fin n → R} (hv : B.maximizes v) (hw : B.feasible w)
    (gL gR x y : R) (hne : ¬ (w = v ∧ x = gL ∧ y = gR)) :
    B.joint gL gR w x y < B.joint gL gR v gL gR := by
  have h0 := hv.2 w hw
  have h1 := critical_le gL x
  have h2 := critical_le gR y
  unfold joint
  by_cases e : v = w
  · by_cases eL : x = gL
    · have := critical_unique (show y ≠ gR by grind)
      grind
    · have := critical_unique eL
      grind
  · have := B.strict_of_projected (B.projected_of_maximizes hv) hw e
    grind

/-- Deterministic transfer from a nearby objective. Only the errors at
the two competing points are needed. The premise allows optimization
within δ of the value at the ideal maximizer. -/
theorem joint_stability {v w : Fin n → R} (hv : B.maximizes v) (hw : B.feasible w)
    (gL gR x y ε δ : R) (L : (Fin n → R) → R → R → R)
    (atIdeal : B.joint gL gR v gL gR - ε ≤ L v gL gR)
    (atFit : L w x y ≤ B.joint gL gR w x y + ε)
    (opt : L v gL gR ≤ L w x y + δ) :
    B.info v v - 2*B.info v w + B.info w w + (x-gL)*(x-gL) + (y-gR)*(y-gR)
      ≤ 2*ε + δ := by
  have h0 := B.loss_bound hv hw
  have h1 := (critical_gap gL x).2
  have h2 := (critical_gap gR y).2
  unfold joint at atIdeal atFit
  grind

end Block
end UnivariateML.FKML.Gaussian
