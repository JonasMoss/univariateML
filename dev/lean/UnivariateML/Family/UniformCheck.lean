module

public import UnivariateML.Family.Endpoint
public import UnivariateML.Family.HalfNormalFit
public import UnivariateML.Family.Hypergeometric
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact uniform endpoint certificates

Every free endpoint is attained and every held endpoint is preserved as a value.

## Deviations
These are sufficient checks on proposed pairs. The discrete check takes exact
integers. Continuous outputs canonicalize either sign of zero to positive zero.
-/

@[expose] public section

namespace UnivariateML.UniformCheck

open Generic.Binary64 Set
open HalfNormal.WordFit (canonical canonical_spec)

variable {n : ℕ}

def Chosen {α : Type} (x : Fin n → α) (hold : Option α) (a : α) :=
  hold = some a ∨ (hold = none ∧ ∃ i, x i = a)

instance {α : Type} [DecidableEq α] (x : Fin n → α) (hold : Option α) (a : α) :
    Decidable (Chosen x hold a) := by
  unfold Chosen
  infer_instance

def Bounds (x : Fin n → ℤ) (l u : Option ℤ) (a b : ℤ) :=
  0 < n ∧ (∀ i, a ≤ x i ∧ x i ≤ b) ∧ Chosen x l a ∧ Chosen x u b

instance (x : Fin n → ℤ) (l u : Option ℤ) (a b : ℤ) :
    Decidable (Bounds x l u a b) := by
  unfold Bounds
  infer_instance

open DiscreteUniform in
theorem Bounds.discrete {x : Fin n → ℤ} {l u : Option ℤ} {a b : ℤ}
    (h : Bounds x l u a b) :
    compatible x a b ∧
    match l, u with
    | none, none => ∀ p : ℤ × ℤ,
      IsMaxOn (fun q : ℤ × ℤ ↦ likelihood x q.1 q.2) univ p ↔ p = (a,b)
    | some c, none => a = c ∧ ∀ d, IsMaxOn (likelihood x c) univ d ↔ d = b
    | none, some d => b = d ∧ ∀ c, IsMaxOn (fun t ↦ likelihood x t d) univ c ↔ c = a
    | some c, some d => a = c ∧ b = d := by
  obtain ⟨hn, hc, hl, hu⟩ := h
  obtain ⟨ha, hb⟩ := (compatible_iff x hn a b).mp hc
  have hc' := (compatible_iff x hn _ _).mpr
    (show sampleMin x hn ≤ sampleMin x hn ∧ sampleMax x hn ≤ sampleMax x hn from
      ⟨le_rfl, le_rfl⟩)
  have low (hit : ∃ i, x i = a) : sampleMin x hn = a := by
    obtain ⟨i, hi⟩ := hit
    exact le_antisymm ((hc' i).1.trans_eq hi) ha
  have high (hit : ∃ i, x i = b) : sampleMax x hn = b := by
    obtain ⟨i, hi⟩ := hit
    exact le_antisymm hb (hi.symm.trans_le (hc' i).2)
  refine ⟨hc, ?_⟩
  rcases hl with rfl | ⟨rfl, h₁⟩ <;> rcases hu with rfl | ⟨rfl, h₂⟩
  · exact ⟨rfl, rfl⟩
  · exact ⟨rfl, fun d ↦ (held_lower_maximizer x hn ha d).trans (by rw [high h₂])⟩
  · exact ⟨rfl, fun c ↦ (held_upper_maximizer x hn hb c).trans (by rw [low h₁])⟩
  · exact fun p ↦ (joint_maximizer x hn p).trans (by rw [low h₁, high h₂])

open Endpoint Endpoint.Uniform

def Candidates (w : Fin n → ℕ) (l u : Option ℕ) (a b : ℕ) :=
  (∀ i, finite (w i)) ∧ (∀ c ∈ l, finite c) ∧ (∀ c ∈ u, finite c) ∧
    finite a ∧ finite b ∧ canonical a = a ∧ canonical b = b ∧
    Bounds (coord ∘ w) (l.map coord) (u.map coord) (coord a) (coord b)

instance (w : Fin n → ℕ) (l u : Option ℕ) (a b : ℕ) :
    Decidable (Candidates w l u a b) := by
  unfold Candidates finite
  infer_instance

variable {w : Fin n → ℕ} {l u : Option ℕ} {a b : ℕ}

private theorem ordered {v z : ℕ} (h : coord v ≤ coord z) : decode v ≤ decode z :=
  mul_le_mul_of_nonneg_right (Int.cast_le.mpr h) (by have := unit_pos; positivity)

private theorem Candidates.extremes (h : Candidates w l u a b) :
    ∃ hn : 0 < n, fit hn (decode ∘ w) (l.map decode) (u.map decode) = (decode a, decode b) ∧
    (decode a, decode b) ∈ support (decode ∘ w) := by
  obtain ⟨_, _, _, _, _, _, _, hn, bounds, ha, hb⟩ := h
  have hs : (decode a, decode b) ∈ support (decode ∘ w) :=
    fun i ↦ ⟨ordered (bounds i).1, ordered (bounds i).2⟩
  refine ⟨hn, Prod.ext ?_ ?_, hs⟩
  · cases l with
    | some c =>
      have eq : coord c = coord a := by simpa [Chosen] using ha
      change decode c = decode a
      rw [decode, decode, eq]
    | none =>
      obtain ⟨i, hi⟩ : ∃ i, coord (w i) = coord a := by simpa [Chosen] using ha
      change sampleMin hn (decode ∘ w) = decode a
      unfold sampleMin
      apply le_antisymm
      · apply Finset.min'_le
        exact Finset.mem_image.mpr ⟨i, Finset.mem_univ _, by simp only
          [Function.comp_apply, decode, hi]⟩
      · obtain ⟨j, _, hj⟩ := Finset.mem_image.mp
          (Finset.min'_mem (Finset.univ.image (decode ∘ w))
            ⟨_, Finset.mem_image.mpr ⟨i, Finset.mem_univ _, rfl⟩⟩)
        rw [← hj]
        exact (hs j).1
  · cases u with
    | some c =>
      have eq : coord c = coord b := by simpa [Chosen] using hb
      change decode c = decode b
      rw [decode, decode, eq]
    | none =>
      obtain ⟨i, hi⟩ : ∃ i, coord (w i) = coord b := by simpa [Chosen] using hb
      change sampleMax hn (decode ∘ w) = decode b
      unfold sampleMax
      apply le_antisymm
      · obtain ⟨j, _, hj⟩ := Finset.mem_image.mp
          (Finset.max'_mem (Finset.univ.image (decode ∘ w))
            ⟨_, Finset.mem_image.mpr ⟨i, Finset.mem_univ _, rfl⟩⟩)
        rw [← hj]
        exact (hs j).2
      · apply Finset.le_max'
        exact Finset.mem_image.mpr ⟨i, Finset.mem_univ _, by simp only
          [Function.comp_apply, decode, hi]⟩

theorem Candidates.continuous (h : Candidates w l u a b) (lt : coord a < coord b) :
    let D := domain (l.map decode) (u.map decode)
    let L := likelihood (decode ∘ w)
    rounds (decode a) a ∧ rounds (decode b) b ∧
    ((decode a,decode b) ∈ D ∧ IsMaxOn L D (decode a,decode b)) ∧
    ∃! p, p ∈ D ∧ IsMaxOn L D p := by
  obtain ⟨hn, eq, hs⟩ := h.extremes
  obtain ⟨_, _, _, fa, fb, ca, cb, _⟩ := h
  have ra := (canonical_spec fa).2
  have rb := (canonical_spec fb).2
  rw [ca] at ra
  rw [cb] at rb
  have hw : decode a < decode b :=
    mul_lt_mul_of_pos_right (Int.cast_lt.mpr lt) (by have := unit_pos; positivity)
  rw [← eq] at hs
  have H := mle hn (by rw [eq]; exact hw) hs
  rw [eq] at H
  exact ⟨ra, rb, H⟩

theorem Candidates.collapse (h : Candidates w l u a b) (he : coord a = coord b)
    (hf : l = none ∨ u = none) :
    ¬ BddAbove (likelihood (decode ∘ w) '' domain (l.map decode) (u.map decode)) := by
  obtain ⟨hn, eq, hs⟩ := h.extremes
  rw [← eq] at hs
  refine collapse_unbounded hn ?_ ?_ hs
  · rcases hf with rfl | rfl <;> simp
  · rw [eq]
    simp only [decode, he]

/-- A held endpoint excludes an observation, independently of the other endpoint. -/
def Excludes (x : Fin n → ℤ) (lower : Bool) (fixed : ℤ) :=
  ∃ i, if lower then x i < fixed else fixed < x i

instance (x : Fin n → ℤ) (lower : Bool) (fixed : ℤ) : Decidable (Excludes x lower fixed) := by
  unfold Excludes
  infer_instance

theorem Excludes.discrete {x : Fin n → ℤ} {lower : Bool} {fixed : ℤ}
    (h : Excludes x lower fixed) (other : ℤ) :
    (if lower then DiscreteUniform.likelihood x fixed other
     else DiscreteUniform.likelihood x other fixed) = 0 := by
  obtain ⟨i, hi⟩ := h
  cases lower <;> simp only [Bool.false_eq_true, ↓reduceIte] at hi ⊢
  · apply ite_eq_right
    exact fun hc ↦ hi.not_ge (hc i).2
  · apply ite_eq_right
    exact fun hc ↦ hi.not_ge (hc i).1

private theorem lt_decode {v z : ℕ} (h : coord v < coord z) : decode v < decode z :=
  mul_lt_mul_of_pos_right (Int.cast_lt.mpr h) (by have := unit_pos; positivity)

theorem Excludes.continuous {lower : Bool} {fixed : ℕ}
    (h : Excludes (coord ∘ w) lower (coord fixed))
    (p : ℝ × ℝ) (hp : p ∈ if lower then domain (some (decode fixed)) none
                            else domain none (some (decode fixed))) :
    likelihood (decode ∘ w) p = 0 := by
  obtain ⟨i, hi⟩ := h
  cases lower <;> simp only [Bool.false_eq_true, ↓reduceIte] at hi hp
  · exact incompatible_zero (Or.inr ⟨_, i, rfl, lt_decode hi⟩) hp
  · exact incompatible_zero (Or.inl ⟨_, i, rfl, lt_decode hi⟩) hp

end UnivariateML.UniformCheck
