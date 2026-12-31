module

public import UnivariateML.Family.BetaTransferLogs
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Shape certificates for fixed beta transformations

Disjoint log intervals establish nonconstancy for a joint fit.

## Deviations

The likelihood omits the Jacobian term constant in the two shapes.
Coordinates are in beta order, shape3 then shape1 for GB2 and F-Pareto.
-/

@[expose] public section
namespace UnivariateML.Beta.Transfer
open Set Real Generic.Binary64

structure Witness (n : ℕ) where
  logs : Fin n → LogWitness
  lo : Check.Corner
  hi : Check.Corner

variable {n m d k i j : ℕ} {s : Spec} {xs : Fin n → ℕ} {w : Witness n}
  {f g : Bool}

def Witness.beta (w : Witness n) : Check.Witness n :=
  ⟨fun r ↦ (w.logs r).u, fun r ↦ (w.logs r).v, w.lo, w.hi⟩

def Accept (s : Spec) (f g : Bool) (m d k : ℕ) (xs : Fin n → ℕ)
    (w : Witness n) (i j : ℕ) :=
  ((f || g) = true ∨ ∃ r t, (w.logs r).u.hi < (w.logs t).u.lo ∨
    (w.logs r).v.hi < (w.logs t).v.lo) ∧
  (∀ r, Good s m d (xs r) (w.logs r)) ∧ Check.Checked f g m d k w.beta i j

instance (s : Spec) (f g : Bool) (m d k : ℕ) (xs : Fin n → ℕ)
    (w : Witness n) (i j : ℕ) : Decidable (Accept s f g m d k xs w i j) := by
  unfold Accept
  infer_instance

private theorem Accept.evidence (h : Accept s f g m d k xs w i j) :
    Check.Evidence (obs s ∘ xs) w.beta :=
  ⟨fun r ↦ (h.2.1 r).correct.1, fun r ↦ (h.2.1 r).correct.2.1,
    fun r ↦ (h.2.1 r).correct.2.2⟩

theorem Accept.joint (h : Accept s false false m d k xs w i j) :
    ∃ p : ℝ × ℝ, rounds p.1 i ∧ rounds p.2 j ∧ ∀ q,
      q ∈ domain ∧ IsMaxOn (logLik (obs s ∘ xs)) domain q ↔ q = p := by
  apply h.2.2.joint h.evidence
  obtain ⟨r, t, sep⟩ := h.1.resolve_left (by decide)
  refine ⟨r, t, ?_⟩
  change obs s (xs r) ≠ obs s (xs t)
  intro he
  obtain ⟨a, b⟩ := (h.2.1 r).correct.2
  obtain ⟨c, e⟩ := (h.2.1 t).correct.2
  rw [he] at a b
  rcases sep with u | v
  · exact (Rat.cast_lt.mpr u).not_ge (c.1.trans a.2)
  · exact (Rat.cast_lt.mpr v).not_ge (e.1.trans b.2)

theorem Accept.heldFirst (h : Accept s true false m d k xs w i j) :
    0 < decode i ∧ ∃ b, rounds b j ∧ ∀ z, z ∈ Ioi 0 ∧
      IsMaxOn (fun t ↦ logLik (obs s ∘ xs) (decode i, t)) (Ioi 0) z ↔ z = b := by
  exact h.2.2.heldFirst h.evidence

theorem Accept.heldSecond (h : Accept s false true m d k xs w i j) :
    0 < decode j ∧ ∃ a, rounds a i ∧ ∀ z, z ∈ Ioi 0 ∧
      IsMaxOn (fun t ↦ logLik (obs s ∘ xs) (t, decode j)) (Ioi 0) z ↔ z = a := by
  exact h.2.2.heldSecond h.evidence

def Constant (s : Spec) (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → LogWitness) :=
  0 < n ∧ ∀ r, Good s m d (xs r) (z r) ∧ ∀ t, xs t = xs r

instance (s : Spec) (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → LogWitness) :
    Decidable (Constant s m d xs z) := by
  unfold Constant
  infer_instance

theorem Constant.unbounded {z : Fin n → LogWitness} (h : Constant s m d xs z) :
    ∃ c ∈ Ioo (0 : ℝ) 1, Filter.Tendsto
      (fun t ↦ logLik (obs s ∘ xs) (t * c, t * (1 - c))) Filter.atTop Filter.atTop := by
  let r : Fin n := ⟨0, h.1⟩
  obtain ⟨hr, eq⟩ := h.2 r
  refine ⟨_, hr.correct.1, ?_⟩
  rw [show obs s ∘ xs = fun _ ↦ obs s (xs r) by funext t; exact congrArg (obs s) (eq t)]
  exact constant_unbounded h.1 hr.correct.1

end UnivariateML.Beta.Transfer
