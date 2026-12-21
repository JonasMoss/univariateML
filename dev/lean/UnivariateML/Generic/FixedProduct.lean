module

public import UnivariateML.Generic.FixedMagnitude
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Portable two-word products and schoolbook multiplication

## Deviations
Words are natural numbers bounded by the radix. Splitting and shifting
use quotients, powers and remainders. The schoolbook loop uses the
indexed addition in FixedMagnitude under its capacity contract. These lemmas
concern the arithmetic model and make no claim about compiled code.
-/

@[expose] public section

namespace UnivariateML.Generic.FixedProduct

open UnivariateML.Generic.ExactAccumulator

abbrev half : ℕ := 2 ^ 32
open UnivariateML.Generic.FixedMagnitude

def pairValue (p : ℕ × ℕ) : ℕ := p.1 + base * p.2

/-- Add one cross term at bit 32. The wrapped low word detects the carry. -/
def cross (p : ℕ × ℕ) (c : ℕ) : ℕ × ℕ :=
  let lo := (p.1 + c * half % base) % base
  let carry := if lo < p.1 then 1 else 0
  (lo, (p.2 + (c / half + carry)) % base)

theorem cross_exact (p : ℕ × ℕ) (c : ℕ) (hl : p.1 < base)
    (h : pairValue p + c * half < base * base) :
    (cross p c).1 < base ∧ (cross p c).2 < base ∧
    pairValue (cross p c) = pairValue p + c * half := by
  let lo := (p.1 + c * half % base) % base
  let carry := if lo < p.1 then 1 else 0
  have shift : c * half % base + base * (c / half) = c * half := by
    have d : c * half / base = c / half := by
      rw [show base = half * half by decide, ← Nat.div_div_eq_div_mul,
        Nat.mul_div_cancel _ (show 0 < half by decide)]
    rw [← d, Nat.mod_add_div]
  have hlo : lo + base * carry = p.1 + c * half % base := by
    have e : carry = (p.1 + c * half % base) / base :=
      carry_eq hl (Nat.mod_lt _ (by decide))
    rw [e]
    exact Nat.mod_add_div _ _
  have hs : lo + base * (p.2 + (c / half + carry)) = pairValue p + c * half := by
    unfold pairValue
    rw [mul_add, mul_add, ← shift]
    calc
      _ = (lo + base * carry) + base * p.2 + base * (c / half) := by ac_rfl
      _ = _ := by rw [hlo]; ac_rfl
  have fit : p.2 + (c / half + carry) < base := by
    rw [← hs] at h
    exact lt_of_mul_lt_mul_left ((Nat.le_add_left _ _).trans_lt h) (Nat.zero_le base)
  refine ⟨Nat.mod_lt _ (by decide), Nat.mod_lt _ (by decide), ?_⟩
  change lo + base * ((p.2 + (c / half + carry)) % base) = _
  rw [Nat.mod_eq_of_lt fit, hs]

def product (a b : ℕ) : ℕ × ℕ :=
  let al := a % half
  let ah := a / half
  let bl := b % half
  let bh := b / half
  cross (cross (al * bl, ah * bh) (al * bh)) (ah * bl)

theorem half_product {x y : ℕ} (hx : x < half) (hy : y < half) : x * y < base :=
  show x * y < half * half from Nat.mul_lt_mul_of_lt_of_lt hx hy

theorem product_exact {a b : ℕ} (ha : a < base) (hb : b < base) :
    (product a b).1 < base ∧ (product a b).2 < base ∧
    pairValue (product a b) = a * b := by
  let al := a % half
  let ah := a / half
  let bl := b % half
  let bh := b / half
  let p := (al * bl, ah * bh)
  have he : pairValue p + al * bh * half + ah * bl * half = a * b := by
    calc
      _ = (al + half * ah) * (bl + half * bh) := by
        unfold pairValue p
        dsimp only
        rw [show base = half * half by decide]
        ring
      _ = _ := congrArg₂ (· * ·) (Nat.mod_add_div a half) (Nat.mod_add_div b half)
  have bound : a * b < base * base := Nat.mul_lt_mul_of_lt_of_lt ha hb
  have low : p.1 < base :=
    half_product (Nat.mod_lt _ (by decide)) (Nat.mod_lt _ (by decide))
  rw [← he] at bound
  obtain ⟨lower, _, step⟩ := cross_exact p (al * bh) low ((Nat.le_add_right _ _).trans_lt bound)
  obtain ⟨l, u, e⟩ :=
    cross_exact (cross p (al * bh)) (ah * bl) lower (by rw [step]; exact bound)
  exact ⟨l, u, by rw [step, he] at e; exact e⟩

/-- The four initial products individually fit one word. -/
theorem partial_bounds {a b : ℕ} (ha : a < base) (hb : b < base) :
    a % half * (b % half) < base ∧ a % half * (b / half) < base ∧
    a / half * (b % half) < base ∧ a / half * (b / half) < base := by
  have al := Nat.mod_lt a (show 0 < half by decide)
  have bl := Nat.mod_lt b (show 0 < half by decide)
  have ah : a / half < half := (Nat.div_lt_iff_lt_mul (by decide : 0 < half)).mpr ha
  have bh : b / half < half := (Nat.div_lt_iff_lt_mul (by decide : 0 < half)).mpr hb
  exact ⟨half_product al bl, half_product al bh, half_product ah bl, half_product ah bh⟩

/-- Entries are pairs of word offset and unsigned digit, in loop order. -/
def row (a : ℕ) : ℕ → List ℕ → List (ℕ × ℕ)
  | _, [] => []
  | k, b :: bs =>
    let p := product a b
    (k, p.1) :: (k + 1, p.2) :: row a (k + 1) bs

def terms (bs : List ℕ) : ℕ → List ℕ → List (ℕ × ℕ)
  | _, [] => []
  | i, a :: as => row a i bs ++ terms bs (i + 1) as

def weight (t : ℕ × ℕ) := t.2 * base ^ t.1

private theorem row_step (l h a b r v t : ℕ) (e : l + r * h = a * b) :
    l * t + (h * (t * r) + a * v * (t * r)) = a * (b + r * v) * t := by
  rw [mul_add a b, ← e]
  ring

private theorem row_exact {a : ℕ} (ha : a < base) (k : ℕ) {bs : List ℕ} (hb : Valid bs) :
    (∀ t ∈ row a k bs, t.2 < base) ∧
    ((row a k bs).map weight).sum = a * value base bs * base ^ k := by
  induction bs generalizing k with
  | nil => simp [row, value]
  | cons b bs ih =>
    obtain ⟨lo, hi, eq⟩ := product_exact ha (hb b (by simp))
    obtain ⟨valid, sum⟩ := ih (k + 1) (fun x hx ↦ hb x (by simp [hx]))
    constructor
    · simpa only [row, List.forall_mem_cons] using And.intro lo (And.intro hi valid)
    rw [row, List.map_cons, List.map_cons, List.sum_cons, List.sum_cons, sum, value]
    simp only [weight, pow_succ base k]
    exact row_step _ _ _ _ _ _ _ eq

theorem terms_exact {as bs : List ℕ} (ha : Valid as) (hb : Valid bs) (i : ℕ) :
    (∀ t ∈ terms bs i as, t.2 < base) ∧
    ((terms bs i as).map weight).sum = value base as * value base bs * base ^ i := by
  induction as generalizing i with
  | nil => simp [terms, value]
  | cons a as ih =>
    obtain ⟨valid, sum⟩ := row_exact (ha a (by simp)) i hb
    obtain ⟨valid', sum'⟩ := ih (fun x hx ↦ ha x (by simp [hx])) (i + 1)
    rw [terms, List.map_append, List.sum_append, sum, sum', value, pow_succ base i]
    refine ⟨?_, by ring⟩
    intro t ht
    exact (List.mem_append.mp ht).elim (valid t) (valid' t)

def applyTerms (ts : List (ℕ × ℕ)) (xs : List ℕ) :=
  ts.foldl (fun acc t ↦ addAt t.1 t.2 acc) xs

private theorem apply_exact (ts : List (ℕ × ℕ)) (hs : ∀ t ∈ ts, t.2 < base)
    {xs : List ℕ} (hx : Valid xs)
    (fits : value base xs + (ts.map weight).sum < base ^ xs.length) :
    Valid (applyTerms ts xs) ∧ (applyTerms ts xs).length = xs.length ∧
    value base (applyTerms ts xs) = value base xs + (ts.map weight).sum := by
  induction ts generalizing xs with
  | nil => exact ⟨hx, rfl, by simp [applyTerms]⟩
  | cons t ts ih =>
    simp only [List.map_cons, List.sum_cons, ← add_assoc] at fits ⊢
    have eq := addAt_exact hx t.1 (hs t (by simp))
      ((Nat.le_add_right _ _).trans_lt fits)
    obtain ⟨valid, len, val⟩ := ih (fun t ht ↦ hs t (by simp [ht]))
      (addAt_valid hx t.1 t.2) (by rw [addAt_length, eq]; exact fits)
    rw [addAt_length] at len
    rw [eq] at val
    exact ⟨valid, len, val⟩

def multiply (width : ℕ) (as bs : List ℕ) :=
  applyTerms (terms bs 0 as) (List.replicate width 0)

/-- Every partial deposit fits if the complete product fits. The loop
includes zero terms, which the native code skips. -/
theorem multiply_exact {as bs : List ℕ} (ha : Valid as) (hb : Valid bs) (width : ℕ)
    (fits : value base as * value base bs < base ^ width) :
    Valid (multiply width as bs) ∧ (multiply width as bs).length = width ∧
    value base (multiply width as bs) = value base as * value base bs := by
  obtain ⟨valid, eq⟩ := terms_exact ha hb 0
  rw [pow_zero, mul_one] at eq
  have hz : value base (List.replicate width 0) = 0 := by
    clear fits
    induction width with
    | zero => rfl
    | succ i ih => rw [List.replicate_succ, value, ih, mul_zero, add_zero]
  have hv : Valid (List.replicate width 0) := by
    intro x hx
    rw [(List.mem_replicate.mp hx).2]
    decide
  have h := apply_exact _ valid hv (by rw [hz, eq, List.length_replicate, zero_add]; exact fits)
  rwa [hz, eq, List.length_replicate, zero_add] at h

end UnivariateML.Generic.FixedProduct
