module

public import UnivariateML.Family.NormalCapacity
public import UnivariateML.Generic.FixedProduct
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Fixed-width comparison of the joint normal MLE with dyadic cuts

## Deviations
The mathematical moments and cut are encoded in 72 words before the
comparisons. This models scaling by two and four as word multiplication.
It does not model the native shortcuts for shifts, object layout or
compiler execution.
-/

@[expose] public section

namespace UnivariateML.Normal.WordFit

open UnivariateML.Generic.Binary64 UnivariateML.Generic.ExactAccumulator
open UnivariateML.Generic.FixedMagnitude UnivariateML.Generic.FixedProduct
open UnivariateML.Normal.Capacity (Fits)

/-- Natural input encoded least significant word first. -/
def encode (x : ℕ) : List ℕ := accumulate base 72 [x]

def Represents (xs : List ℕ) (x : ℕ) : Prop :=
  Valid xs ∧ xs.length = 72 ∧ value base xs = x

private theorem add_valid (xs : List ℕ) (x : ℕ) : Valid (add base x xs) := by
  induction xs generalizing x with
  | nil => simp [add, Valid]
  | cons d ds ih =>
    rw [add]
    intro v hv
    rcases List.mem_cons.mp hv with eq | mem
    · rw [eq]
      exact Nat.mod_lt _ (by decide)
    exact ih _ v mem

theorem encode_exact {x : ℕ} (h : Fits x) : Represents (encode x) x := by
  have he := accumulate_exact (by decide : 0 < base) 72 [x] (by rw [List.sum_singleton]; exact h)
  rw [List.sum_singleton] at he
  exact ⟨add_valid _ _, he⟩

/-- Skip the entire row for a zero digit of the first factor and skip
individual zero digits of the second factor, preserving all offsets. -/
def sparseRow (a : ℕ) : ℕ → List ℕ → List (ℕ × ℕ)
  | _, [] => []
  | k, b :: bs =>
    if a = 0 then []
    else if b = 0 then sparseRow a (k + 1) bs
    else
      let p := product a b
      (k, p.1) :: (k + 1, p.2) :: sparseRow a (k + 1) bs

def sparseTerms (bs : List ℕ) : ℕ → List ℕ → List (ℕ × ℕ)
  | _, [] => []
  | i, a :: as => sparseRow a i bs ++ sparseTerms bs (i + 1) as

def sparseMultiply (width : ℕ) (as bs : List ℕ) :=
  applyTerms (sparseTerms bs 0 as) (List.replicate width 0)

private theorem add_zero_word {xs : List ℕ} (hx : Valid xs) (i : ℕ) :
    addAt i 0 xs = xs := by
  induction xs generalizing i with
  | nil => rfl
  | cons x xs ih =>
    have tail : Valid xs := fun d hd ↦ hx d (by simp [hd])
    have eq := Nat.mod_eq_of_lt (hx x (by simp))
    cases i with
    | zero => simp [addAt, carry, eq, ih tail]
    | succ i => rw [addAt, ih tail]

private theorem apply_cons (ts : List (ℕ × ℕ)) (xs : List ℕ) (i v : ℕ) :
    applyTerms ((i, v) :: ts) xs = applyTerms ts (addAt i v xs) := rfl

private theorem sparse_row_eq (a k : ℕ) (bs : List ℕ) {xs : List ℕ} (hx : Valid xs) :
    applyTerms (sparseRow a k bs) xs = applyTerms (row a k bs) xs := by
  induction bs generalizing k xs with
  | nil => rfl
  | cons b bs ih =>
    rw [sparseRow, row, apply_cons, apply_cons]
    by_cases ha : a = 0
    · subst a
      have hp : product 0 b = (0, 0) := by simp [product, cross]
      have hz : sparseRow 0 (k + 1) bs = [] := by cases bs <;> simp [sparseRow]
      rw [ite_eq_left rfl, hp, add_zero_word hx, add_zero_word hx, ← ih _ hx, hz]
    rw [ite_eq_right ha]
    by_cases hb : b = 0
    · subst b
      have hp : product a 0 = (0, 0) := by simp [product, cross]
      rw [ite_eq_left rfl, hp, add_zero_word hx, add_zero_word hx, ih _ hx]
    rw [ite_eq_right hb, apply_cons, apply_cons]
    exact ih _ (addAt_valid (addAt_valid hx _ _) _ _)

private theorem apply_valid (ts : List (ℕ × ℕ)) {xs : List ℕ} (hx : Valid xs) :
    Valid (applyTerms ts xs) := by
  induction ts generalizing xs with
  | nil => exact hx
  | cons t ts ih => exact ih (addAt_valid hx t.1 t.2)

private theorem apply_append (ts us : List (ℕ × ℕ)) (xs : List ℕ) :
    applyTerms (ts ++ us) xs = applyTerms us (applyTerms ts xs) := List.foldl_append

private theorem sparse_terms_eq (as bs : List ℕ) (i : ℕ) {xs : List ℕ} (hx : Valid xs) :
    applyTerms (sparseTerms bs i as) xs = applyTerms (terms bs i as) xs := by
  induction as generalizing i xs with
  | nil => rfl
  | cons a as ih =>
    rw [sparseTerms, terms, apply_append, apply_append, sparse_row_eq _ _ _ hx,
      ih _ (apply_valid _ hx)]

/-- Omitting zero products preserves the whole output array at any width. -/
theorem sparseMultiply_eq (width : ℕ) (as bs : List ℕ) :
    sparseMultiply width as bs = multiply width as bs := by
  apply sparse_terms_eq
  intro x hx
  rw [(List.mem_replicate.mp hx).2]
  decide

private theorem mul_words {xs ys : List ℕ} {x y : ℕ} (hx : Represents xs x)
    (hy : Represents ys y) (h : Fits (x * y)) : Represents (sparseMultiply 72 xs ys) (x * y) := by
  rw [sparseMultiply_eq]
  have eq := multiply_exact hx.1 hy.1 72 (by rw [hx.2.2, hy.2.2]; exact h)
  rwa [hx.2.2, hy.2.2] at eq

private theorem sub_words {xs ys : List ℕ} {x y : ℕ} (hx : Represents xs x)
    (hy : Represents ys y) (h : y ≤ x) :
    Represents (subtractWords xs ys 0).1 (x - y) := by
  obtain ⟨_, hv, hl, he⟩ := difference_exact hx.1 hy.1 (hx.2.1.trans hy.2.1.symm)
    (Nat.zero_le 1) (by rw [hy.2.2, hx.2.2, add_zero]; exact h)
  rw [hx.2.2, hy.2.2, add_zero] at he
  exact ⟨hv, hl.trans hx.2.1, he⟩

def wordCmp (xs ys : List ℕ) : Ordering :=
  let sign := compareWords xs ys
  if sign < 0 then .lt else if sign > 0 then .gt else .eq

theorem wordCmp_exact {xs ys : List ℕ} {x y : ℕ} (hx : Represents xs x)
    (hy : Represents ys y) : wordCmp xs ys = compare x y := by
  have e := compare_exact hx.1 hy.1 (hx.2.1.trans hy.2.1.symm)
  rw [hx.2.2, hy.2.2] at e
  unfold wordCmp
  rw [e, order]
  rcases lt_trichotomy x y with lt | eq | gt
  · rw [compare_lt_iff_lt.mpr lt]
    simp [lt, not_lt_of_ge lt.le]
  · simp [eq]
  · rw [compare_gt_iff_gt.mpr gt]
    simp [gt]

/-- Form the left side once and vary only the cut during the search. -/
def meanCmp (n s : ℕ) : ℕ → Ordering :=
  let count := encode n
  let lhs := sparseMultiply 72 (encode 2) (encode s)
  fun k ↦ wordCmp lhs (sparseMultiply 72 count (encode k))

def sdCmp (n s q : ℕ) : ℕ → Ordering :=
  let nq := sparseMultiply 72 (encode n) (encode q)
  let ss := sparseMultiply 72 (encode s) (encode s)
  let nn := sparseMultiply 72 (encode n) (encode n)
  let lhs := sparseMultiply 72 (encode 4) (subtractWords nq ss 0).1
  fun k ↦
    let kk := sparseMultiply 72 (encode k) (encode k)
    wordCmp lhs (sparseMultiply 72 nn kk)

private theorem fits_small {x : ℕ} (hx : x < base) : Fits x :=
  hx.trans_le (Nat.le_self_pow (by decide : 72 ≠ 0) base)

private theorem fits_square {x : ℕ} (h : Fits (x ^ 2)) : Fits x :=
  lt_of_le_of_lt (Nat.le_self_pow (by decide : 2 ≠ 0) x) h

/-- All arithmetic hypotheses follow from finite input words, the count
bound and a finite magnitude probe. -/
theorem comparisons {n : ℕ} (hn64 : n < 2 ^ 64) (d : Fin n → ℕ)
    (hf : ∀ i, finite (d i)) {w : ℕ} (hw : w < stop) :
    let z := coord ∘ d
    let s := (signed z).natAbs
    let q := (squares z).toNat
    let k := cut w
    meanCmp n s k = compare (2 * s) (n * k) ∧
    sdCmp n s q k = compare (4 * (n * q - s ^ 2)) (n ^ 2 * k ^ 2) := by
  intro z s q k
  obtain ⟨le, hnq, hss, hnn, hkk, h2s, hnk, hvar, hcut⟩ := Capacity.normal_bounds hn64 d hf hw
  have hq : Fits q := by
    rcases n.eq_zero_or_pos with zero | pos
    · have h := (moments hn64 z (fun i ↦ coord_bound (hf i))).2
      have empty : IsEmpty (Fin n) := by rw [zero]; infer_instance
      have eq : squares z = 0 := h.trans (by simp)
      unfold q
      rw [eq]
      exact fits_small (by decide)
    exact lt_of_le_of_lt (Nat.le_mul_of_pos_left q pos) hnq
  have ns := encode_exact (fits_square hnn)
  have ss := encode_exact (fits_square hss)
  have ks := encode_exact (fits_square hkk)
  constructor
  · exact wordCmp_exact (mul_words (encode_exact (fits_small (by decide))) ss h2s)
      (mul_words ns ks hnk)
  · simp only [sq] at hss hnn hkk le hvar hcut ⊢
    have diff := sub_words (mul_words ns (encode_exact hq) hnq) (mul_words ss ss hss) le
    exact wordCmp_exact (mul_words (encode_exact (fits_small (by decide))) diff hvar)
      (mul_words (mul_words ns ns hnn) (mul_words ks ks hkk) hcut)

end UnivariateML.Normal.WordFit
