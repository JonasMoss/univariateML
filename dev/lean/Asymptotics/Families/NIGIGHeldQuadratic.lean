module

public import Asymptotics.Families.NIGIGHeldGeometry
import Mathlib.Tactic

/-!
# Joint control of the optimizer and likelihood value at fixed location

The same error tolerance applies to the noise half-space and its boundary.
The curvature of the held information matrix supplies the quadratic
separation, independently of the observed score.

## Deviations

This comparison is deterministic. The likelihood expansion and trial
comparison enter as separate numerical hypotheses.
-/

set_option linter.style.header false

@[expose] public section
open Set
namespace Asymptotics.NIGIGHeld
open NIGContinuationIGScoreMoments NIGNoiseDecision

noncomputable def opt (h t : ℝ) (face : Bool) (z : E) : E :=
  if face then restricted (heldInformation h t) 2 z else fit (heldInformation h t) 2 z

noncomputable def loss3 (h t : ℝ) (z u : E) :=
  Face.criterion (Matrix.toEuclideanCLM (𝕜 := ℝ) (heldInformation h t)) z u

def allowed (face : Bool) (u : E) := 0 ≤ u 2 ∧ (face = true → u 2 = 0)

variable {h t : ℝ}

theorem opt_allowed (hh : 0 < h) (ht : 0 < t) (face : Bool) (z : E) :
    allowed face (opt h t face z) := by
  have hs := solution (held_scoreMoments hh ht).posDef 2 z
  cases face
  · exact ⟨hs.1, by simp⟩
  · exact ⟨hs.2.2.1.ge, fun _ ↦ hs.2.2.1⟩

theorem opt_continuous (h t : ℝ) (face : Bool) : Continuous (opt h t face) := by
  cases face
  · exact continuous_fit (heldInformation h t) 2
  · change Continuous (restricted (heldInformation h t) 2)
    unfold restricted inward
    fun_prop

theorem opt_min (hh : 0 < h) (ht : 0 < t) (face : Bool) (z : E) :
    IsMinOn (loss3 h t z) {u | allowed face u} (opt h t face z) := by
  have hs := solution (held_scoreMoments hh ht).posDef 2 z
  intro u hu
  cases face
  · exact hs.2.1 hu.1
  · exact hs.2.2.2.1 (hu.2 rfl)

theorem allowed_convex (face : Bool) : Convex ℝ {u | allowed face u} := by
  intro u hu v hv a b ha hb _
  change 0 ≤ a*u 2 + b*v 2 ∧ (face = true → a*u 2 + b*v 2 = 0)
  refine ⟨add_nonneg (mul_nonneg ha hu.1) (mul_nonneg hb hv.1), fun hf ↦ ?_⟩
  rw [hu.2 hf, hv.2 hf, mul_zero, mul_zero, add_zero]

/-- One tolerance controls both the coordinates and the optimized value. -/
theorem tolerance (hh : 0 < h) (ht : 0 < t) {ε : ℝ} (he : 0 < ε) :
    ∃ b > 0, ∀ (face : Bool) (z u : E) (L : ℝ), allowed face u →
      |L + loss3 h t z u| ≤ b → -loss3 h t z (opt h t face z) - b ≤ L →
      ‖u - opt h t face z‖ < ε ∧ |L + loss3 h t z (opt h t face z)| < ε := by
  let H := Face.matrixInformation (held_scoreMoments hh ht).posDef
  have hc := H.positive
  let b := min (ε / 2) (H.curvature / 8 * ε^2)
  have hb : 0 < b := by unfold b; positivity
  have hb₁ : b < ε := (min_le_left _ _).trans_lt (half_lt_self he)
  have hb₂ : 2*b < H.curvature / 2 * ε^2 := by
    have hmin : b ≤ H.curvature / 8 * ε^2 := min_le_right _ _
    linarith only [hmin, mul_pos hc (sq_pos_of_pos he)]
  refine ⟨b, hb, fun face z u L hu ha hl ↦ ?_⟩
  have hm := opt_min hh ht face z
  have hgap : H.curvature / 2 * ‖u - opt h t face z‖^2 ≤
      loss3 h t z u - loss3 h t z (opt h t face z) :=
    Face.growth (allowed_convex face) H (opt_allowed hh ht face z) hu hm
  have hup := (abs_le.mp ha).2
  constructor
  · by_contra! h
    have hsq := pow_le_pow_left₀ he.le h 2
    linarith only [hgap, hup, hl, hb₂, mul_le_mul_of_nonneg_left hsq (half_pos hc).le]
  · have hmin : loss3 h t z (opt h t face z) ≤ loss3 h t z u := hm hu
    rw [abs_lt]
    constructor <;> linarith only [hl, hup, hmin, hb₁]

end Asymptotics.NIGIGHeld
