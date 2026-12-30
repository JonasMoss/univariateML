module

public import Std

/-!
# Exact FKML support and scale-collapse comparisons

The arithmetic layer of the FKML core header `holds.hpp` and `dev/research/fkml/subsets.md`.
All binary64 inputs are rational. The tests below eliminate divisions from
support and collapse comparisons, including equality at a finite boundary.

## Deviations
These results concern exact operands after decoding. They do not verify the
C++ decoder, limb operations, probability density, or analytic escape theorem.
Locations in the feasibility witness are rational. Strict overlap supplies
a rational midpoint and feasible equality supplies a rational endpoint.
-/

@[expose] public section

namespace UnivariateML.FKML

private theorem signs {x y c : Rat} (hc : 0 < c) (h : x * c = y) :
    (0 < y ↔ 0 < x) ∧ (y = 0 ↔ x = 0) ∧ (y < 0 ↔ x < 0) := by
  have h₁ := Rat.mul_lt_mul_right (a := 0) (b := x) hc
  have h₂ := Rat.mul_lt_mul_right (a := x) (b := 0) hc
  rw [Rat.zero_mul] at h₁ h₂
  grind

/-- The leftmost observation is inside the left support or contacts
a positive-density endpoint. Reflect both x and μ for the right side. -/
def within (x μ σ a : Rat) : Prop :=
  a ≤ 0 ∨ μ < x + σ / a ∨ (μ = x + σ / a ∧ a = 1)

/-- Held center comparison. No endpoint subtraction or rounded quotient. -/
theorem within_iff (x μ σ a : Rat) :
    within x μ σ a ↔
      a ≤ 0 ∨ 0 < σ + x*a - μ*a ∨ (σ + x*a - μ*a = 0 ∧ a = 1) := by
  unfold within
  by_cases ha : a ≤ 0
  · simp [ha]
  have he : (x + σ / a - μ) * a = σ + x*a - μ*a := by
    have := Rat.div_mul_cancel (a := σ) (b := a) (by grind)
    grind
  have := signs (by grind) he
  grind

private theorem overlap {l r a b : Rat} :
    (∃ μ : Rat, (μ < l ∨ (μ = l ∧ a = 1)) ∧
       (-μ < r ∨ (-μ = r ∧ b = 1))) ↔
      0 < l + r ∨ (l + r = 0 ∧ a = 1 ∧ b = 1) := by
  constructor
  · rintro ⟨μ, h₁, h₂⟩
    grind
  · intro h
    exact ⟨(l-r)/2, by grind⟩

/-- Free location comparison. Both endpoint densities must be positive
if the allowed centers intersect at just one point. -/
theorem feasible_iff (x y σ a b : Rat) :
    (∃ μ, within x μ σ a ∧ within (-y) (-μ) σ b) ↔
      a ≤ 0 ∨ b ≤ 0 ∨ 0 < σ*a + σ*b + x*a*b - y*a*b ∨
      (σ*a + σ*b + x*a*b - y*a*b = 0 ∧ a = 1 ∧ b = 1) := by
  unfold within
  by_cases ha : a ≤ 0
  · exact ⟨fun _ => Or.inl ha, fun _ => ⟨y - σ / b + 1, by grind⟩⟩
  by_cases hb : b ≤ 0
  · exact ⟨fun _ => Or.inr (Or.inl hb), fun _ => ⟨x + σ / a - 1, by grind⟩⟩
  simp only [ha, hb, false_or, overlap]
  have he : (x + σ/a + (-y + σ/b)) * (a*b) = σ*a + σ*b + x*a*b - y*a*b := by
    have h₁ := Rat.div_mul_cancel (a := σ) (b := a) (by grind)
    have h₂ := Rat.div_mul_cancel (a := σ) (b := b) (by grind)
    grind
  have := signs (Rat.mul_pos (by grind) (by grind)) he
  grind


/-- Counts to the left, tied, and to the right of a proposed collapse.
Use A = 1 or B = 1 on an empty side. Occupied sides must have negative
shape, written −A and −B respectively. -/
def exponent (l k r : Nat) (A B : Rat) : Rat :=
  (l : Rat) / A + (r : Rat) / B - (k : Rat)

/-- Numerator used by the exact sign test. -/
def numerator (l k r : Nat) (A B : Rat) : Rat :=
  (l : Rat) * B + (r : Rat) * A - (k : Rat) * A * B

theorem collapse_signs (l k r : Nat) {A B : Rat} (ha : 0 < A) (hb : 0 < B) :
    (0 < numerator l k r A B ↔ 0 < exponent l k r A B) ∧
    (numerator l k r A B = 0 ↔ exponent l k r A B = 0) ∧
    (numerator l k r A B < 0 ↔ exponent l k r A B < 0) := by
  apply signs (Rat.mul_pos ha hb)
  unfold exponent numerator
  have h₁ := Rat.div_mul_cancel (a := (l : Rat)) (b := A) (by grind)
  have h₂ := Rat.div_mul_cancel (a := (r : Rat)) (b := B) (by grind)
  grind

private theorem side_cost (n : Nat) {A : Rat} (ha : 0 < A) (hu : A ≤ 1) :
    (n : Rat) ≤ (n : Rat) / A ∧ ((n : Rat) / A = (n : Rat) ↔ n = 0 ∨ A = 1) := by
  have he := Rat.div_mul_cancel (a := (n : Rat)) (b := A) (by grind)
  by_cases hn : n = 0
  · subst n
    grind
  by_cases h : A = 1
  · grind
  have hn' : (0 : Rat) < (n : Rat) := by
    have := Rat.natCast_lt_natCast.mpr (show 0 < n by omega)
    simpa using this
  have hx := Rat.mul_lt_mul_of_pos_left (show A < 1 by grind) hn'
  have hy := (Rat.mul_lt_mul_right (a := (n : Rat)) (b := (n : Rat) / A) ha)
  grind

/-- The classifier can skip all strict sub-half levels without evaluating
any products. No shape choice on the fitted square reverses this sign. -/
theorem subhalf (l k r : Nat) {A B : Rat} (ha : 0 < A) (hb : 0 < B)
    (hu : A ≤ 1) (hv : B ≤ 1) (hk : k < l + r) : 0 < numerator l k r A B := by
  apply (collapse_signs l k r ha hb).1.mpr
  unfold exponent
  have hx := Rat.natCast_lt_natCast.mpr hk
  rw [Rat.natCast_add] at hx
  have hl := (side_cost l ha hu).1
  have hr := (side_cost r hb hv).1
  grind

/-- A half tie is critical exactly when each occupied side reaches −1. -/
theorem critical_half (l k r : Nat) {A B : Rat} (ha : 0 < A) (hb : 0 < B)
    (hu : A ≤ 1) (hv : B ≤ 1) (hk : k = l + r) :
    numerator l k r A B = 0 ↔ (l = 0 ∨ A = 1) ∧ (r = 0 ∨ B = 1) := by
  rw [(collapse_signs l k r ha hb).2.1, exponent, hk, Rat.natCast_add]
  have hl := side_cost l ha hu
  have hr := side_cost r hb hv
  grind

/-- When two distinct occupied levels both need testing, each has
half the observations and there are no other occupied levels. -/
theorem two_candidates {n k₁ k₂ : Nat}
    (hd : k₁ + k₂ ≤ n) (h₁ : n ≤ 2*k₁) (h₂ : n ≤ 2*k₂) :
    k₁ = k₂ ∧ k₁ + k₂ = n := by omega

/-- Exact uniform location plateau for fixed scale, in unreduced input
coordinates. Its endpoints can require more precision than the data. -/
theorem uniform_interval (x y μ σ : Rat) :
    (within x μ σ 1 ∧ within (-y) (-μ) σ 1) ↔ y - σ ≤ μ ∧ μ ≤ x + σ := by
  rw [within_iff, within_iff]
  grind

/-- With free center the sample-span uniform is the unique narrowest
uniform if the extreme levels are distinct. -/
theorem uniform_tight {x y : Rat} (h : x < y) :
    0 < (y-x)/2 ∧
    (within x ((x+y)/2) ((y-x)/2) 1 ∧ within (-y) (-((x+y)/2)) ((y-x)/2) 1) ∧
    ∀ μ σ, (within x μ σ 1 ∧ within (-y) (-μ) σ 1) →
      (y-x)/2 ≤ σ ∧ (σ = (y-x)/2 → μ = (x+y)/2) := by
  simp only [uniform_interval]
  grind

/-- If every operand (including unit padding) is represented at a common
positive scale, then comparing signed triple products in grid units gives
the same trichotomy as the original exact comparison. -/
theorem scale_comparison (x a b : Fin 4 → Rat) {D : Rat} (hd : 0 < D) :
    let c := fun i => x i * a i * b i
    let n := fun i => (D * x i) * (D * a i) * (D * b i)
    let s := c 0 + c 1 + c 2 + c 3
    let t := n 0 + n 1 + n 2 + n 3
    (0 < t ↔ 0 < s) ∧ (t = 0 ↔ s = 0) ∧ (t < 0 ↔ s < 0) := by
  apply signs (Rat.mul_pos (Rat.mul_pos hd hd) hd)
  grind

set_option exponentiation.threshold 5000 in
private theorem term_bound {x a b : Nat}
    (hx : x ≤ 2^2098) (ha : a ≤ 2^1074) (hb : b ≤ 2^1074) :
    x*a*b ≤ 2^4246 := by
  have h := Nat.mul_le_mul (Nat.mul_le_mul hx ha) hb
  rw [← Nat.pow_add, ← Nat.pow_add] at h
  exact h

set_option exponentiation.threshold 5000 in
/-- Capacity of a signed subtotal. In units of 2⁻¹⁰⁷⁴, observations,
scales and 64-bit counts are bounded by 2²⁰⁹⁸ and shape magnitudes by
2¹⁰⁷⁴. Each side sums up to four triple products, padding with zeros. -/
theorem capacity (x a b : Fin 4 → Nat)
    (hx : ∀ i, x i ≤ 2^2098) (ha : ∀ i, a i ≤ 2^1074) (hb : ∀ i, b i ≤ 2^1074) :
    x 0 * a 0 * b 0 + x 1 * a 1 * b 1 + x 2 * a 2 * b 2 + x 3 * a 3 * b 3 <
      (2^64)^67 := by
  have h (i : Fin 4) := term_bound (hx i) (ha i) (hb i)
  have hs := Nat.add_le_add (Nat.add_le_add (Nat.add_le_add (h 0) (h 1)) (h 2)) (h 3)
  exact Nat.lt_of_le_of_lt hs (by decide)

end UnivariateML.FKML
