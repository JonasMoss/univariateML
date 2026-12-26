module

public import UnivariateML.Family.Endpoint
public import UnivariateML.Family.LogisticCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Binary64 Pareto and power certificates

Check the endpoint by exact comparisons. For a free shape, enclose the
sum of oriented log ratios and check the reciprocal mean in its cell.

## Deviations

Only positive finite words and closed moving endpoints are considered.
Constant samples coinciding with the endpoint have a separate unbounded
likelihood check when the shape is free.
-/

@[expose] public section
namespace UnivariateML.Endpoint.ParetoPower.Check
open Set Real Generic.Binary64 Generic.RationalExp Logistic.Bounds
open Logistic.Check (pointBox Fits fits_correct)
open Weibull.Check (rational cast_rational)

inductive Mode
  | joint
  | heldEndpoint
  | heldShape
  deriving DecidableEq

def orient (f : Family) (q : ℚ) := if f = .pareto then q else -q

def ratio (f : Family) (x e : ℚ) := if f = .pareto then x / e else e / x

variable {n m d e a : ℕ} {xs : Fin n → ℕ} {f : Family} {mode : Mode} {z : Fin n → Box}

def Accept (f : Family) (mode : Mode) (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box)
    (e a : ℕ) :=
  0 < n ∧ finite e ∧ 0 < rational e ∧ Fits (pointBox (rational e)) e ∧
  (∀ i, finite (xs i) ∧ 0 < rational (xs i) ∧
    orient f (rational e) ≤ orient f (rational (xs i))) ∧
  (mode = .heldEndpoint ∨ ∃ i, xs i = e) ∧ finite a ∧
  (if mode = .heldShape then 0 < rational a ∧ Fits (pointBox (rational a)) a
   else (∀ i, LogCheck m d (ratio f (rational (xs i)) (rational e)) (z i)) ∧
     0 < (total z).lo ∧ Fits (product (pointBox n) (inverse (total z))) a)

instance (f : Family) (mode : Mode) (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box)
    (e a : ℕ) : Decidable (Accept f mode m d xs z e a) := by
  unfold Accept finite
  infer_instance

private theorem gap_has (hx : ∀ i, 0 < rational (xs i)) (he : 0 < rational e)
    (logs : ∀ i, LogCheck m d (ratio f (rational (xs i)) (rational e)) (z i)) :
    (total z).Has (gap f (decode ∘ xs) (decode e)) := by
  have hz (i : Fin n) := log_correct (x := ratio f (rational (xs i)) (rational e))
    (by
      unfold ratio
      split
      · exact div_pos (hx i) he
      · exact div_pos he (hx i)) (logs i)
  have xp (i : Fin n) : 0 < (decode ∘ xs) i := by
    rw [Function.comp_apply, ← cast_rational]
    exact Rat.cast_pos.mpr (hx i)
  have ep : 0 < decode e := by rw [← cast_rational]; exact Rat.cast_pos.mpr he
  cases f
  · rw [pareto_gap xp ep]
    simpa [ratio, cast_rational] using total_has hz
  · rw [power_gap xp ep]
    simpa [ratio, cast_rational] using total_has hz

noncomputable def endpoint (mode : Mode) (e : ℕ) : Option ℝ :=
  if mode = .heldEndpoint then some (decode e) else none

noncomputable def shape (mode : Mode) (a : ℕ) : Option ℝ :=
  if mode = .heldShape then some (decode a) else none

private theorem endpoint_eq (hn : 0 < n)
    (ok : ∀ i, f.orient (decode e) ≤ f.orient ((decode ∘ xs) i))
    (hit : mode = .heldEndpoint ∨ ∃ i, xs i = e) :
    (endpoint mode e).getD (f.extreme hn (decode ∘ xs)) = decode e := by
  unfold endpoint
  split
  · rfl
  · rename_i free
    obtain ⟨i, hi⟩ := hit.resolve_left free
    obtain ⟨bound, j, hj⟩ := extreme_spec f hn (decode ∘ xs)
    have h₁ := bound i
    have h₂ := ok j
    rw [Function.comp_apply, hi] at h₁
    rw [hj] at h₂
    have eq := le_antisymm h₁ h₂
    cases f <;> simpa [Family.orient] using eq

private theorem point_rounds {w : ℕ} (hw : finite w) (h : Fits (pointBox (rational w)) w) :
    rounds (decode w) w := by
  apply fits_correct hw h
  rw [← cast_rational]
  exact ⟨le_rfl, le_rfl⟩

theorem Accept.certified (h : Accept f mode m d xs z e a) :
    (∀ i, finite (xs i)) ∧ finite e ∧ finite a ∧
    ∃ p, (p ∈ domain (endpoint mode e) (shape mode a) ∧
      IsMaxOn (likelihood f (decode ∘ xs)) (domain (endpoint mode e) (shape mode a)) p) ∧
      rounds p.1 e ∧ rounds p.2 a ∧
      ∀ q, q ∈ domain (endpoint mode e) (shape mode a) →
        IsMaxOn (likelihood f (decode ∘ xs)) (domain (endpoint mode e) (shape mode a)) q →
        q = p := by
  obtain ⟨hn, fe, ep, cell, data, hit, fa, check⟩ := h
  have he : 0 < decode e := by rw [← cast_rational]; exact Rat.cast_pos.mpr ep
  have hx (i : Fin n) : 0 < (decode ∘ xs) i := by
    rw [Function.comp_apply, ← cast_rational]
    exact Rat.cast_pos.mpr (data i).2.1
  have ok (i : Fin n) : f.orient (decode e) ≤ f.orient ((decode ∘ xs) i) := by
    have H := Rat.cast_le (K := ℝ) |>.mpr (data i).2.2
    cases f <;> simpa [orient, Family.orient, cast_rational] using H
  let p := fit f hn (decode ∘ xs) (endpoint mode e) (shape mode a)
  have fst : p.1 = decode e := endpoint_eq hn ok hit
  have hs : p ∈ support f (decode ∘ xs) :=
    fun i ↦ ⟨hx i, by rw [fst]; exact ok i⟩
  have snd : p.2 = (shape mode a).getD (n / gap f (decode ∘ xs) (decode e)) := by
    change (shape mode a).getD (n / gap f (decode ∘ xs) p.1) = _
    rw [fst]
  have ha : (match shape mode a with
      | some t => 0 < t
      | none => 0 < gap f (decode ∘ xs) p.1) ∧ rounds p.2 a := by
    rw [snd, fst]
    split at check
    · rename_i held
      simp only [shape, ite_eq_left held, Option.getD_some]
      refine ⟨?_, point_rounds fa check.2⟩
      rw [← cast_rational]
      exact Rat.cast_pos.mpr check.1
    · rename_i free
      obtain ⟨logs, pos, fits⟩ := check
      have hz := gap_has (fun i ↦ (data i).2.1) ep logs
      simp only [shape, ite_eq_right free, Option.getD_none]
      refine ⟨(Rat.cast_pos.mpr pos).trans_le hz.1, ?_⟩
      rw [div_eq_mul_inv]
      apply fits_correct fa fits
      have count : (pointBox n).Has (n : ℝ) := by
        simpa using (show (pointBox n).Has ((n : ℚ) : ℝ) from ⟨le_rfl, le_rfl⟩)
      exact product_has count (inverse_has pos hz)
  obtain ⟨best, uniq⟩ := mle f hn (x := decode ∘ xs) (endpoint := endpoint mode e)
    (shape := shape mode a) (show 0 < p.1 by rw [fst]; exact he) hs (by
      have H := ha.1
      cases mode <;> exact H)
  exact ⟨fun i ↦ (data i).1, fe, fa, p, best, by rw [fst]; exact point_rounds fe cell, ha.2,
    fun _ hq hm ↦ uniq.unique ⟨hq, hm⟩ best⟩

def Unbounded (xs : Fin n → ℕ) (e : ℕ) :=
  0 < n ∧ finite e ∧ 0 < rational e ∧ ∀ i, xs i = e

instance (xs : Fin n → ℕ) (e : ℕ) : Decidable (Unbounded xs e) := by
  unfold Unbounded finite
  infer_instance

theorem Unbounded.certified (h : Unbounded xs e) (f : Family) (mode : Mode) :
    ¬ BddAbove (likelihood f (decode ∘ xs) '' domain (endpoint mode e) none) := by
  have he : 0 < decode e := by rw [← cast_rational]; exact Rat.cast_pos.mpr h.2.2.1
  apply constant_unbounded f h.1 he
  · unfold endpoint
    split <;> rfl
  · intro i
    rw [Function.comp_apply, h.2.2.2 i]

end UnivariateML.Endpoint.ParetoPower.Check
