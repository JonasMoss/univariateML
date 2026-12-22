module

public import UnivariateML.Family.AsymmetricProfile
public import UnivariateML.Family.AsymmetricMidpoint
public import UnivariateML.Family.AsymmetricGap
public import UnivariateML.Family.AsymmetricSymmetry
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Pivoted asymmetric profile certificates

Subtract an observed log excess from all observations and the fitted location.
Repeats of the pivot then have exactly zero displacement, even when the power
would magnify any uncertainty in an individual log beyond the working range.
Bound responses directly at both ends of each location interval.
At an exact scale tie a pairing of the sample indices can certify the
scale independently of the precision of the log enclosures.
## Deviations
The test is sufficient. It requires a finite positive power word and
enough precision to separate the endpoint scores.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic.TailProfile

open Real Generic.RationalExp Generic.Binary64 Logistic.Bounds Logistic.Check Public
open LocationScale.Score
open Weibull.Check (rational cast_rational lowerCut upperCut)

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
    (A = B ∧ Check.paired z p.c) ∨
      (Gap.Test A B (fun i ↦ Profile.arg (z i) (pointBox k) p.c.lo) ∧
       Gap.Test B A (fun i ↦ Pair.negBox (Profile.arg (z i) (pointBox k) p.c.hi))))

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
    rcases signs with ⟨hl, hr⟩ | ⟨rfl, paired⟩ | ⟨hl, hr⟩
    · exact ⟨(Rat.cast_nonneg.mpr hl).trans (total_has pl).1,
        (total_has pr).2.trans (Rat.cast_nonpos.mpr hr)⟩
    · exact Check.paired_signs ha hz hk paired
    · constructor
      · exact Gap.nonneg ha hb
          (fun i ↦ product_has (pt k) (diff_has (hz i) (pt p.c.lo))) hl
      · have h := Gap.nonneg hb ha
          (fun i ↦ Pair.neg_has (product_has (pt k) (diff_has (hz i) (pt p.c.hi)))) hr
        simpa only [loc, Gap.reflect, Finset.sum_neg_distrib, neg_nonneg] using h
  obtain ⟨t, ht, eq⟩ := loc_zero (psi_continuous A B) (Rat.cast_le.mpr ord) hs.1 hs.2
  have mono := (psi_strict (Rat.cast_pos.mpr ha) (Rat.cast_pos.mpr hb)).monotone
  refine ⟨t, ht, eq, total_has fun i ↦ diff_has (product_has (diff_has (hz i) ht)
    ?_) (inverse_has pos (pt k))⟩
  exact ⟨(pr i).1.trans (mono (mul_le_mul_of_nonneg_left (sub_le_sub_left ht.2 _) hk.le)),
    (mono (mul_le_mul_of_nonneg_left (sub_le_sub_left ht.1 _) hk.le)).trans (pl i).2⟩

def offsets (xs : Fin n → ℕ) (pivot : Fin n) (z : Fin n → Box) (i : Fin n) :=
  if rational (xs i) = rational (xs pivot) then pointBox 0 else diff (z i) (z pivot)

/-- The fitted scale lies strictly on one side of an exact pivot, even when
the absolute log enclosure straddles a rounding midpoint. -/
def ScaleTest (f : Model) (n : ℕ) (m : ℚ) (c z : Box) (pivotScale : Bool)
    (out : Pair.Levels.Scale) : Prop :=
  if pivotScale then
    match out with
    | .word _ _ b => finite b ∧
        ((2 * n * f.upper < f.lower ∧ lowerCut b < m * (1 + c.lo) ∧ m ≤ upperCut b) ∨
         (2 * n * f.lower < f.upper ∧ lowerCut b ≤ m ∧ c.hi < 1 ∧ m < upperCut b * (1 - c.hi)))
    | .limit _ => False
  else Pair.Levels.Scale.Check (diff c (Pair.negBox z)) out

instance (f : Model) (n : ℕ) (m : ℚ) (c z : Box) (flag : Bool) (out : Pair.Levels.Scale) :
    Decidable (ScaleTest f n m c z flag out) := by
  cases flag <;> cases out <;> simp only [ScaleTest, Bool.false_eq_true, ite_false, ite_true,
    finite] <;> infer_instance

private theorem pivot_rounds {m : ℚ} {s : ℝ} {c : Box} {b : ℕ}
    (hm : 0 < m) (hs : 0 < s) (hu : s < m) (hc : c.Has (log s - log m))
    (fb : finite b) (hl : lowerCut b < m * (1 + c.lo)) (hr : m ≤ upperCut b) :
    rounds s b := by
  have pos : 0 < (m : ℝ) := Rat.cast_pos.mpr hm
  have h : 1 + (c.lo : ℝ) ≤ s / m := by
    have he := Real.add_one_le_exp (log s - log m)
    rw [exp_sub, exp_log hs, exp_log pos] at he
    exact le_trans (by linarith [hc.1]) he
  have lo : (lowerCut b : ℝ) < s := by
    refine (Rat.cast_lt.mpr hl).trans_le ?_
    push_cast
    rw [mul_comm]
    exact (le_div_iff₀ pos).mp h
  have hi := hu.trans_le (Rat.cast_le.mpr hr)
  unfold lowerCut at lo
  unfold upperCut at hi
  push_cast at lo hi
  exact signed_cell fb ⟨.inl lo, .inl hi⟩

private theorem above_rounds {m : ℚ} {s : ℝ} {c : Box} {b : ℕ}
    (hm : 0 < m) (hs : 0 < s) (hu : (m : ℝ) < s) (hc : c.Has (log s - log m))
    (fb : finite b) (hl : lowerCut b ≤ m) (hd : c.hi < 1)
    (hr : m < upperCut b * (1 - c.hi)) : rounds s b := by
  have pos : 0 < (m : ℝ) := Rat.cast_pos.mpr hm
  have h : 1 - (c.hi : ℝ) ≤ m / s := by
    have he := Real.add_one_le_exp (log m - log s)
    rw [exp_sub, exp_log pos, exp_log hs] at he
    exact le_trans (by linarith [hc.2]) he
  have lo := (Rat.cast_le.mpr hl).trans_lt hu
  have hi : s < (upperCut b : ℝ) := by
    apply lt_of_mul_lt_mul_right _ (show 0 ≤ 1 - (c.hi : ℝ) by
      exact sub_nonneg.mpr (by exact_mod_cast hd.le))
    rw [mul_comm s]
    refine ((le_div_iff₀ hs).mp h).trans_lt ?_
    exact_mod_cast hr
  unfold lowerCut at lo
  unfold upperCut at hi
  push_cast at lo hi
  exact signed_cell fb ⟨.inl lo, .inl hi⟩

def Accept (f : Model) (xs : Fin n → ℕ) (pivot : Fin n) (z : Fin n → Box) (c k : Box)
    (l r : Probe n) (a : ℕ) (out : Pair.Levels.Scale) (pivotScale : Bool)
    (mirror : Option (Fin n → Fin n)) :=
  (∀ i, finite (xs i)) ∧ (∃ i j, rational (xs i) ≠ rational (xs j)) ∧
  (∀ i, 0 < rational (xs i) - f.threshold ∧
    LogCheck 16 48 (rational (xs i) - f.threshold) (z i)) ∧
  0 < f.upper ∧ 0 < f.lower ∧
  let y := offsets xs pivot z
  Test f.upper f.lower y k.lo l ∧ Test f.upper f.lower y k.hi r ∧
  (width f.upper f.lower y k.lo l).hi ≤ 0 ∧
  0 ≤ (width f.upper f.lower y k.hi r).lo ∧
  Profile.Transport y c k l.c ∧ finite a ∧ Fits k a ∧ DirectLog 6 48 2 logTwoBox ∧
  match mirror with
  | none => ScaleTest f n (rational (xs pivot) - f.threshold) c (z pivot) pivotScale out
  | some σ =>
    match out with
    | .word _ _ b => pivotScale = false ∧ Symmetry.Check f xs σ b
    | .limit _ => False

instance (f : Model) (xs : Fin n → ℕ) (pivot : Fin n) (z : Fin n → Box) (c k : Box)
    (l r : Probe n) (a : ℕ) (out : Pair.Levels.Scale) (pivotScale : Bool)
    (mirror : Option (Fin n → Fin n)) :
    Decidable (Accept f xs pivot z c k l r a out pivotScale mirror) := by
  cases mirror <;> cases out <;> unfold Accept finite <;> infer_instance

theorem certified {f : Model} {xs : Fin n → ℕ} {pivot : Fin n} {z : Fin n → Box} {c k : Box}
    {l r : Probe n} {a : ℕ} {out : Pair.Levels.Scale} {pivotScale : Bool}
    {mirror : Option (Fin n → Fin n)}
    (h : Accept f xs pivot z c k l r a out pivotScale mirror) :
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
  cases mirror
  case some σ =>
    cases out with
    | limit _ => exact False.elim result
    | word _ _ _ => exact Symmetry.certified (Nat.zero_lt_of_lt i.isLt) ha hx hp.1 hp.2 hc result.2
  have center : (diff c (Pair.negBox (z pivot))).Has (log p.2) := by
    simpa only [x, sub_neg_eq_add, sub_add_cancel] using diff_has offset (Pair.neg_has (hy pivot))
  simp only at result
  unfold ScaleTest at result
  split at result
  · cases out with
    | limit _ => exact False.elim result
    | word s e b =>
      have dist : c.Has (log p.2 - log ((rational (xs pivot) - f.threshold : ℚ) : ℝ)) := by
        simpa only [Rat.cast_sub, cast_rational, Function.comp_apply, x, logs] using offset
      rcases result with ⟨fb, (⟨small, hl, hr⟩ | ⟨small, hl, hd, hr⟩)⟩
      · have below := Midpoint.below_scale (y := fun i ↦ (decode ∘ xs) i - f.threshold)
          pivot ha hb small hp.1 hp.2 (sub_pos.mpr (hx pivot)) hc
        refine pivot_rounds (hz pivot).1 hp.2 ?_ dist fb hl hr
        simpa only [Rat.cast_sub, cast_rational, Function.comp_apply] using below
      · have above := Midpoint.above_scale (y := fun i ↦ (decode ∘ xs) i - f.threshold)
          pivot ha hb small hp.1 hp.2 (sub_pos.mpr (hx pivot)) hc
        refine above_rounds (hz pivot).1 hp.2 ?_ dist fb hl hd hr
        simpa only [Rat.cast_sub, cast_rational, Function.comp_apply] using above
  cases out with
  | word s e b =>
    obtain ⟨hs, fb, fs⟩ := result
    exact fits_correct fb fs (restored hp.2 center log2 hs)
  | limit high => exact Pair.scale_limit (high := high) hp.2 center log2 result

end UnivariateML.AsymmetricLogistic.TailProfile
