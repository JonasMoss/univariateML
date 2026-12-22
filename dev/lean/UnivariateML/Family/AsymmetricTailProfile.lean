module

public import UnivariateML.Family.AsymmetricProfile
public import UnivariateML.Family.AsymmetricGap
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Pivoted asymmetric profile certificates

Subtract an observed log excess from all observations and the fitted location.
Repeats of the pivot then have exactly zero displacement, even when the power
would magnify any uncertainty in an individual log beyond the working range.
Bound responses directly at both ends of each location interval.
## Deviations
The test is sufficient. It requires a finite positive power word and
enough precision to separate the endpoint scores.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic.TailProfile

open Real Generic.RationalExp Generic.Binary64 Logistic.Bounds Logistic.Check Public
open LocationScale.Score
open Weibull.Check (rational cast_rational)

variable {n : ℕ} {A B : ℚ}

structure Probe (n : ℕ) where
  c : Box
  left : Fin n → Tail.Witness
  right : Fin n → Tail.Witness


def envelope (A B : ℚ) (z : Fin n → Box) (k : ℚ) (p : Probe n) (i : Fin n) : Box :=
  ⟨(Tail.resp A B (Profile.arg (z i) (pointBox k) p.c.hi) (p.right i)).lo,
    (Tail.resp A B (Profile.arg (z i) (pointBox k) p.c.lo) (p.left i)).hi⟩

def width (A B : ℚ) (z : Fin n → Box) (k : ℚ) (p : Probe n) :=
  total fun i ↦ diff (product (diff (z i) p.c) (envelope A B z k p i)) (inverse (pointBox k))

def Test (A B : ℚ) (z : Fin n → Box) (k : ℚ) (p : Probe n) :=
  0 < k ∧ p.c.lo ≤ p.c.hi ∧
  (∀ i, Tail.Valid (Profile.arg (z i) (pointBox k) p.c.lo) (p.left i)) ∧
  (∀ i, Tail.Valid (Profile.arg (z i) (pointBox k) p.c.hi) (p.right i)) ∧
  ((0 ≤ (total fun i ↦
       Tail.resp A B (Profile.arg (z i) (pointBox k) p.c.lo) (p.left i)).lo ∧
    (total fun i ↦
       Tail.resp A B (Profile.arg (z i) (pointBox k) p.c.hi) (p.right i)).hi ≤ 0) ∨
    (A = B ∧ (Check.paired z p.c ∨
      (Gap.Test (fun i ↦ Profile.arg (z i) (pointBox k) p.c.lo) ∧
       Gap.Test (fun i ↦ Pair.negBox (Profile.arg (z i) (pointBox k) p.c.hi))))))

instance (A B : ℚ) (z : Fin n → Box) (k : ℚ) (p : Probe n) :
    Decidable (Test A B z k p) := by unfold Test; infer_instance

private theorem pt (q : ℚ) : (pointBox q).Has q := ⟨le_rfl, le_rfl⟩

private theorem probe {z : Fin n → Box} {k : ℚ} {p : Probe n} {y : Fin n → ℝ}
    (ha : 0 < A) (hb : 0 < B) (h2 : DirectLog 6 48 2 logTwoBox)
    (hz : ∀ i, (z i).Has (y i)) (h : Test A B z k p) :
    ∃ t, p.c.Has t ∧ loc (psi A B) y t k = 0 ∧
      (width A B z k p).Has (spread (psi A B) y t k) := by
  obtain ⟨pos, ord, left, right, signs⟩ := h
  have pl (i : Fin n) := Tail.resp_has ha hb h2 (left i)
    (product_has (pt k) (diff_has (hz i) (pt p.c.lo)))
  have pr (i : Fin n) := Tail.resp_has ha hb h2 (right i)
    (product_has (pt k) (diff_has (hz i) (pt p.c.hi)))
  have hk : 0 < (k : ℝ) := Rat.cast_pos.mpr pos
  have hs : 0 ≤ loc (psi A B) y p.c.lo k ∧ loc (psi A B) y p.c.hi k ≤ 0 := by
    rcases signs with ⟨hl, hr⟩ | ⟨rfl, paired | ⟨hl, hr⟩⟩
    · exact ⟨(Rat.cast_nonneg.mpr hl).trans (total_has pl).1,
        (total_has pr).2.trans (Rat.cast_nonpos.mpr hr)⟩
    · exact Check.paired_signs ha hz hk paired
    · constructor
      · exact Gap.nonneg (Rat.cast_pos.mpr ha)
          (fun i ↦ product_has (pt k) (diff_has (hz i) (pt p.c.lo))) hl
      · have h := Gap.nonneg (Rat.cast_pos.mpr ha)
          (fun i ↦ Pair.neg_has (product_has (pt k) (diff_has (hz i) (pt p.c.hi)))) hr
        simpa only [loc, Gap.odd, Finset.sum_neg_distrib, neg_nonneg] using h
  obtain ⟨t, ht, eq⟩ := loc_zero (psi_continuous A B) (Rat.cast_le.mpr ord) hs.1 hs.2
  have mono := (psi_strict (Rat.cast_pos.mpr ha) (Rat.cast_pos.mpr hb)).monotone
  refine ⟨t, ht, eq, total_has fun i ↦ diff_has (product_has (diff_has (hz i) ht)
    ?_) (inverse_has pos (pt k))⟩
  exact ⟨(pr i).1.trans (mono (mul_le_mul_of_nonneg_left (sub_le_sub_left ht.2 _) hk.le)),
    (mono (mul_le_mul_of_nonneg_left (sub_le_sub_left ht.1 _) hk.le)).trans (pl i).2⟩

def offsets (xs : Fin n → ℕ) (pivot : Fin n) (z : Fin n → Box) (i : Fin n) :=
  if rational (xs i) = rational (xs pivot) then pointBox 0 else diff (z i) (z pivot)

def Accept (f : Model) (xs : Fin n → ℕ) (pivot : Fin n) (z : Fin n → Box) (c k : Box)
    (l r : Probe n) (a : ℕ) (out : Pair.Levels.Scale) :=
  (∀ i, finite (xs i)) ∧ (∃ i j, rational (xs i) ≠ rational (xs j)) ∧
  (∀ i, 0 < rational (xs i) - f.threshold ∧
    LogCheck 16 48 (rational (xs i) - f.threshold) (z i)) ∧
  0 < f.upper ∧ 0 < f.lower ∧
  let y := offsets xs pivot z
  Test f.upper f.lower y k.lo l ∧ Test f.upper f.lower y k.hi r ∧
  (width f.upper f.lower y k.lo l).hi ≤ 0 ∧
  0 ≤ (width f.upper f.lower y k.hi r).lo ∧
  Profile.Transport y c k l.c ∧ finite a ∧ Fits k a ∧ DirectLog 6 48 2 logTwoBox ∧
  Pair.Levels.Scale.Check (diff c (Pair.negBox (z pivot))) out

instance (f : Model) (xs : Fin n → ℕ) (pivot : Fin n) (z : Fin n → Box) (c k : Box)
    (l r : Probe n) (a : ℕ) (out : Pair.Levels.Scale) :
    Decidable (Accept f xs pivot z c k l r a out) := by
  unfold Accept finite
  infer_instance

theorem certified {f : Model} {xs : Fin n → ℕ} {pivot : Fin n} {z : Fin n → Box} {c k : Box}
    {l r : Probe n} {a : ℕ} {out : Pair.Levels.Scale}
    (h : Accept f xs pivot z c k l r a out) :
    (∀ i, finite (xs i)) ∧
    ∃ p ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive p ∧
      (∀ q ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive q → q = p) ∧
      rounds p.1 a ∧ Pair.Levels.Scale.Result p.2 out := by
  obtain ⟨fin, ⟨i, j, hij⟩, hz, ha, hb, tl, tr, low, high, move, fa, fp, log2, result⟩ := h
  have hx (m : Fin n) : f.threshold < (decode ∘ xs) m := by
    rw [Function.comp_apply, ← cast_rational]
    exact Rat.cast_lt.mpr (sub_pos.mp (hz m).1)
  have hne : LocationScale.Nonconstant (decode ∘ xs) := by
    refine ⟨i, j, ?_⟩
    rw [Function.comp_apply, Function.comp_apply, ← cast_rational, ← cast_rational]
    exact_mod_cast hij
  have hy (m : Fin n) : (z m).Has (logs f (decode ∘ xs) m) := by
    unfold logs
    simpa only [Rat.cast_sub, cast_rational, Function.comp_apply] using
      log_correct (hz m).1 (hz m).2
  obtain ⟨p, hp, hm, hu, ht⟩ := maximum hx hne ha hb
  obtain ⟨hc, hw⟩ := scores (loss_deriv _ _) ht
  simp only [transform, inv_inv] at hc hw
  let x := logs f (decode ∘ xs)
  have hd (m : Fin n) : (offsets xs pivot z m).Has (x m - x pivot) := by
    unfold offsets
    split
    · rename_i h
      simp only [x, logs, Function.comp_apply, ← cast_rational, h, sub_self]
      simpa using pt 0
    · exact diff_has (hy m) (hy pivot)
  have hc' : loc (psi f.upper f.lower) (fun m ↦ x m - x pivot)
      (log p.2 - x pivot) p.1 = 0 := by
    simpa only [loc, sub_sub_sub_cancel_right, x] using hc
  have hw' : spread (psi f.upper f.lower) (fun m ↦ x m - x pivot)
      (log p.2 - x pivot) p.1 = 0 := by
    simpa only [spread, sub_sub_sub_cancel_right, x] using hw
  obtain ⟨u, bu, eu, wu⟩ := probe ha hb log2 hd tl
  obtain ⟨v, _, ev, wv⟩ := probe ha hb log2 hd tr
  obtain ⟨offset, fit⟩ := Profile.localize (k := k) ha hb (Nat.zero_lt_of_lt i.isLt) hd
    tl.1 tr.1 hp.1 hc' hw' bu eu ev
    (wu.2.trans (Rat.cast_nonpos.mpr low)) ((Rat.cast_nonneg.mpr high).trans wv.1) move
  refine ⟨fin, p, hp, hm, hu, fits_correct fa fp fit, ?_⟩
  have center : (diff c (Pair.negBox (z pivot))).Has (log p.2) := by
    simpa only [x, sub_neg_eq_add, sub_add_cancel] using diff_has offset (Pair.neg_has (hy pivot))
  cases out with
  | word s e b =>
    obtain ⟨hs, fb, fs⟩ := result
    exact fits_correct fb fs (restored hp.2 center log2 hs)
  | limit high => exact Pair.scale_limit (high := high) hp.2 center log2 result

end UnivariateML.AsymmetricLogistic.TailProfile
