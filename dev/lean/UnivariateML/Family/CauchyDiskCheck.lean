module

public import UnivariateML.Family.CauchyDisk
public import UnivariateML.Family.LogisticCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint Cauchy word checks for rational disks

## Deviations
The center scale and the two moment bounds are supplied as rational
numbers. Disk witnesses require positive radius. The three other outcomes
use only finite sample words. Search and wire handling
are external.
-/

@[expose] public section

namespace UnivariateML.Cauchy.Disk.Check

open Generic.Binary64 Generic.RationalExp Logistic.Check
open Weibull.Check (rational cast_rational)

variable {n : ℕ}

def first (m s y : ℚ) := 2 * s * (y - m) / ((m - y) ^ 2 + s ^ 2)
def second (m s y : ℚ) := ((m - y) ^ 2 - s ^ 2) / ((m - y) ^ 2 + s ^ 2)

def Small (x : Fin n → ℚ) :=
  ∀ j, 2 * (Finset.univ.filter fun i ↦ x i = x j).card < n

/-- Compare multisets so input order and repeated observations do not matter. -/
def Reflected (x : Fin n → ℚ) :=
  (List.ofFn x).Perm (List.ofFn fun i ↦ -x i)

theorem reflection {xs : Fin n → ℕ} (h : Reflected (rational ∘ xs)) (l t : ℝ) :
    logLik (decode ∘ xs) l t = logLik (decode ∘ xs) (-l) t := by
  have he := (List.Perm.map (fun q : ℚ ↦ logDensity l t q) h).sum_eq
  simp only [List.map_ofFn, List.sum_ofFn, Function.comp_apply, Rat.cast_neg, cast_rational] at he
  unfold logLik
  refine he.trans (Finset.sum_congr rfl fun i _ ↦ ?_)
  unfold logDensity
  simp only [Function.comp_apply, sub_neg_eq_add, neg_sub_left]
  ring_nf

/-- The non-disk outcomes are recomputed from exact rational observations.
In particular the two encodings of zero belong to the same atom. -/
def twice (xs : Fin n → ℕ) (j : Fin n) :=
  2 * (Finset.univ.filter fun i ↦ rational (xs i) = rational (xs j)).card

private theorem twice_eq (xs : Fin n → ℕ) (j : Fin n) :
    twice xs j = 2 * multiplicity (decode ∘ xs) (decode (xs j)) := by
  simp only [twice, multiplicity, Function.comp_apply, ← cast_rational, Rat.cast_inj]

def Majority (xs : Fin n → ℕ) :=
  (∀ i, finite (xs i)) ∧ ∃ j, n < twice xs j

def Balanced (xs : Fin n → ℕ) :=
  (∀ i, finite (xs i)) ∧ ∃ j, twice xs j = n ∧ ∃ i,
    rational (xs j) ≠ rational (xs i) ∧
    ∀ l, rational (xs l) = rational (xs j) ∨ rational (xs l) = rational (xs i)

def Split (xs : Fin n → ℕ) :=
  (∀ i, finite (xs i)) ∧ ∃ j, twice xs j = n ∧ ∃ i l,
    rational (xs i) ≠ rational (xs j) ∧ rational (xs l) ≠ rational (xs j) ∧
    rational (xs i) ≠ rational (xs l)

instance (xs : Fin n → ℕ) : Decidable (Majority xs) := by
  unfold Majority finite
  infer_instance

instance (xs : Fin n → ℕ) : Decidable (Balanced xs) := by
  unfold Balanced finite
  infer_instance

instance (xs : Fin n → ℕ) : Decidable (Split xs) := by
  unfold Split finite
  infer_instance

open Filter Topology

theorem unbounded {xs : Fin n → ℕ} (h : Majority xs) :
    ∃ a, Tendsto (fun s ↦ logLik (decode ∘ xs) a s) (𝓝[>] 0) atTop := by
  obtain ⟨_, j, hj⟩ := h
  rw [twice_eq] at hj
  exact ⟨_, majority_collapse _ hj⟩

theorem multiple {xs : Fin n → ℕ} (h : Balanced xs) :
    let L := fun p : ℝ × ℝ ↦ logLik (decode ∘ xs) p.1 p.2
    (∃ p ∈ domain, IsMaxOn L domain p) ∧ ¬ ∃! p, p ∈ domain ∧ IsMaxOn L domain p := by
  intro L
  obtain ⟨_, j, hj, i, hi, hl⟩ := h
  rw [twice_eq] at hj
  have hn : 0 < n := Nat.zero_lt_of_lt j.isLt
  constructor
  · apply (joint_exists_iff hn (decode ∘ xs)).2
    refine Or.inr ⟨decode (xs j), decode (xs i), ?_, hj, ?_⟩
    · simpa only [ne_eq, ← cast_rational, Rat.cast_inj] using hi
    · simpa only [Function.comp_apply, ← cast_rational, Rat.cast_inj] using hl
  · intro hu
    exact (Nat.ne_of_lt ((jointMLE_iff hn _).1 hu (decode (xs j)))) hj

theorem unattained {xs : Fin n → ℕ} (h : Split xs) :
    let L := fun p : ℝ × ℝ ↦ logLik (decode ∘ xs) p.1 p.2
    BddAbove (L '' domain) ∧ ¬ ∃ p ∈ domain, IsMaxOn L domain p := by
  intro L
  obtain ⟨_, j, hj, i, l, hi, hl, hil⟩ := h
  rw [twice_eq] at hj
  constructor
  · refine ⟨collapseValue (decode ∘ xs) (decode (xs j)), ?_⟩
    rintro _ ⟨p, hp, rfl⟩
    exact (half_bound (decode ∘ xs) (m := p.1) (s := p.2) hp.2 hj).1
  · apply half_no_jointMLE (decode ∘ xs) hj (i := i) (j := l)
    all_goals
      simp only [ne_eq, Function.comp_apply, ← cast_rational, Rat.cast_inj]
      assumption

def Accept (xs : Fin n → ℕ) (m s r U V : ℚ) (a b : ℕ) :=
  let x := rational ∘ xs
  let f := first m s ∘ x
  let g := second m s ∘ x
  let d := 2 * s * r / (1 - r)
  0 < n ∧ (∀ i, finite (xs i)) ∧ Small x ∧
  0 < s ∧ 0 < r ∧ r < 1 ∧ 0 ≤ U ∧ 0 ≤ V ∧ V ≤ n ∧
  (∑ i, f i) ^ 2 + (∑ i, g i) ^ 2 ≤ U ^ 2 ∧
  (∑ i, ((f i) ^ 2 - (g i) ^ 2)) ^ 2 + (∑ i, 2 * f i * g i) ^ 2 ≤ V ^ 2 ∧
  U + r * V ≤ n * r - 2 * n * r ^ 2 / (1 - r) ∧
  finite a ∧ finite b ∧
  (Fits ⟨m - d, m + d⟩ a ∨ (a = 0 ∧ m = 0 ∧ Reflected x)) ∧
  Fits ⟨s * (1 - r) / (1 + r), s * (1 + r) / (1 - r)⟩ b

instance (xs : Fin n → ℕ) (m s r U V : ℚ) (a b : ℕ) :
    Decidable (Accept xs m s r U V a b) := by
  unfold Accept Small finite Reflected
  infer_instance

theorem mass {xs : Fin n → ℕ} (hn : 0 < n) (h : Small (rational ∘ xs)) :
    ∀ z, 2 * multiplicity (decode ∘ xs) z < n := by
  intro z
  by_cases hz : ∃ j, decode (xs j) = z
  · obtain ⟨j, rfl⟩ := hz
    have he (i : Fin n) : decode (xs i) = decode (xs j) ↔ rational (xs i) = rational (xs j) := by
      rw [← cast_rational, ← cast_rational, Rat.cast_inj]
    simpa only [multiplicity, Function.comp_apply, he] using h j
  · push Not at hz
    simpa [multiplicity, hz] using hn

theorem certified {xs : Fin n → ℕ} {m s r U V : ℚ} {a b : ℕ}
    (h : Accept xs m s r U V a b) :
    let L := fun p : ℝ × ℝ ↦ logLik (decode ∘ xs) p.1 p.2
    ∃ p ∈ domain, IsMaxOn L domain p ∧
      (∀ q ∈ domain, IsMaxOn L domain q → q = p) ∧ rounds p.1 a ∧ rounds p.2 b := by
  intro L
  obtain ⟨hn, _, hx, hs, hr, h1, hu, hv, hv', hU, hV, hc, ha, hb, fa, fb⟩ := h
  obtain ⟨⟨l, t⟩, ⟨hp, hm⟩, huniq⟩ := jointMLE hn _ (mass hn hx)
  have hs' : 0 < (s : ℝ) := Rat.cast_pos.mpr hs
  have hr' : 0 < (r : ℝ) := Rat.cast_pos.mpr hr
  have ht : 0 < t := hp.2
  have hd := localized (m := (m : ℝ)) (U := (U : ℝ)) (V := (V : ℝ))
    hn hs' ht hm hr' (Rat.cast_nonneg.mpr hu) (Rat.cast_nonneg.mpr hv)
    (by exact_mod_cast hv')
  have h₂ := Rat.cast_le (K := ℝ) |>.mpr hU
  have h₃ := Rat.cast_le (K := ℝ) |>.mpr hV
  simp only [Function.comp_apply, first, second, Rat.cast_add, Rat.cast_sum,
    Rat.cast_pow, Rat.cast_sub, Rat.cast_mul, Rat.cast_div, Rat.cast_ofNat, cast_rational] at h₂ h₃
  have h₄ := Rat.cast_le (K := ℝ) |>.mpr hc
  push_cast at h₄
  obtain ⟨hl, ht'⟩ := box hs' ht hr'.le (by exact_mod_cast h1) (hd h₂ h₃ h₄)
  refine ⟨(l, t), hp, hm, fun q hq hq' ↦ huniq q ⟨hq, hq'⟩,
    ?_, fits_correct hb fb ?_⟩
  · rcases fa with fa | ⟨rfl, _, href⟩
    · apply fits_correct ha fa
      unfold Box.Has
      push_cast
      obtain ⟨hl₁, hl₂⟩ := abs_le.mp hl
      exact ⟨by linarith, by linarith⟩
    · have he : (-l, t) = (l, t) :=
        huniq (-l, t) ⟨⟨Set.mem_univ _, ht⟩,
          fun q hq ↦ (hm hq).trans (reflection href l t).le⟩
      have hl0 : l = 0 := by
        have he' : -l = l := congrArg Prod.fst he
        linarith
      rw [hl0]
      apply signed_cell ha
      rw [show left 0 = 0 by decide, show right 0 = 1 by decide,
        Int.cast_zero, Int.cast_one, zero_mul, one_mul]
      exact ⟨Or.inr ⟨rfl, by decide⟩, Or.inl unit_pos⟩
  · unfold Box.Has
    push_cast
    exact ht'

end UnivariateML.Cauchy.Disk.Check
