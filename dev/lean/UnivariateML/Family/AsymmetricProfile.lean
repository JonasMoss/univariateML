module

public import UnivariateML.Family.AsymmetricLevels
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Profile certificates for arbitrary nonconstant log excesses

At each proposed precision enclose the unique location zero, then bound
the spread score on that small interval. The spread is strictly increasing
along location zeros. Transport the lower location interval to the fitted
precision by comparing the standardized arguments observation by observation.

## Deviations
The test is sufficient. It requires a finite positive power word and
enough precision to separate the endpoint scores.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic.Profile

open Real Generic.RationalExp Generic.Binary64 Logistic.Bounds Logistic.Check Public
open LocationScale.Score
open Weibull.Check (rational cast_rational)

variable {n : ℕ} {A B : ℚ}

structure Probe (n : ℕ) where
  c : Box
  left : Fin n → Box
  right : Fin n → Box

def envelope (p : Probe n) (i : Fin n) : Box := ⟨(p.right i).lo, (p.left i).hi⟩

-- Larger arguments need more range reduction. Both choices are checked.
def reduction (e : Fin n → Box) : ℕ :=
  if ∀ i, 1 / 1000000 ≤ (e i).lo ∧ (e i).hi ≤ 1000000 then 16 else 64

def Test (A B : ℚ) (z : Fin n → Box) (k : ℚ) (p : Probe n) :=
  p.c.lo ≤ p.c.hi ∧
  Logistic.Bounds.Valid (reduction p.left) 48 z (pointBox p.c.lo) (pointBox k) p.left ∧
  Logistic.Bounds.Valid (reduction p.right) 48 z (pointBox p.c.hi) (pointBox k) p.right ∧
  0 ≤ (Check.center A B p.left).lo ∧ (Check.center A B p.right).hi ≤ 0

instance (A B : ℚ) (z : Fin n → Box) (k : ℚ) (p : Probe n) :
    Decidable (Test A B z k p) := by unfold Test; infer_instance

private theorem pt (q : ℚ) : (pointBox q).Has q := ⟨le_rfl, le_rfl⟩

private theorem probe {z : Fin n → Box} {k : ℚ} {p : Probe n} {y : Fin n → ℝ}
    (ha : 0 < A) (hb : 0 < B) (hz : ∀ i, (z i).Has (y i)) (h : Test A B z k p) :
    ∃ t, p.c.Has t ∧ loc (psi A B) y t k = 0 ∧
      (Check.width A B z p.c (pointBox k) (envelope p)).Has (spread (psi A B) y t k) := by
  obtain ⟨ord, left, right, hl, hr⟩ := h
  have pl := (Check.bounds ha hb left hz (pt _) (pt _)).1
  have pr := (Check.bounds ha hb right hz (pt _) (pt _)).1
  have hk : 0 < (k : ℝ) := Rat.cast_pos.mpr left.1
  obtain ⟨t, ht, eq⟩ := loc_zero (psi_continuous A B) (Rat.cast_le.mpr ord)
    ((Rat.cast_nonneg.mpr hl).trans pl.1) (pr.2.trans (Rat.cast_nonpos.mpr hr))
  refine ⟨t, ht, eq, total_has fun i ↦ diff_has (product_has (diff_has (hz i) ht)
    (Check.resp_has (w := envelope p i) ha hb (right.2 i).1 ?_)) (inverse_has left.1 (pt k))⟩
  have bound (q : ℚ) {e : Fin n → Box}
      (he : Logistic.Bounds.Valid (reduction e) 48 z (pointBox q) (pointBox k) e) :
      (e i).Has (exp ((k : ℝ) * (y i - q))) := by
    simpa only [Rat.cast_one, one_mul] using power_correct (by norm_num : (0 : ℚ) < 1)
      (product_has (pt k) (diff_has (hz i) (pt q))) (he.2 i).2
  exact ⟨(bound _ right).1.trans (exp_le_exp.mpr
    (mul_le_mul_of_nonneg_left (sub_le_sub_left ht.2 _) hk.le)),
    (exp_le_exp.mpr (mul_le_mul_of_nonneg_left (sub_le_sub_left ht.1 _) hk.le)).trans
      (bound _ left).2⟩

def arg (z k : Box) (c : ℚ) := product k (diff z (pointBox c))

def Transport (z : Fin n → Box) (c k l : Box) :=
  ∀ i, (arg (z i) (pointBox k.lo) l.lo).hi ≤ (arg (z i) k c.lo).lo ∧
    (arg (z i) k c.hi).hi ≤ (arg (z i) (pointBox k.lo) l.hi).lo

instance (z : Fin n → Box) (c k l : Box) : Decidable (Transport z c k l) := by
  unfold Transport
  infer_instance

private theorem transport {z : Fin n → Box} {c k l : Box} {y : Fin n → ℝ} {t s v : ℝ}
    (ha : 0 < A) (hb : 0 < B) (hn : 0 < n) (hz : ∀ i, (z i).Has (y i))
    (hk : 0 < k.lo) (hs : k.Has s) (hv : l.Has v)
    (he : loc (psi A B) y v k.lo = 0) (ht : loc (psi A B) y t s = 0)
    (h : Transport z c k l) : c.Has t := by
  have hm := psi_strict (Rat.cast_pos.mpr ha) (Rat.cast_pos.mpr hb)
  have anti := loc_strict (x := y) hm hn ((Rat.cast_pos.mpr hk).trans_le hs.1)
  have bound (i : Fin n) (q : ℚ) {w : Box} {r : ℝ} (hw : w.Has r) :
      (arg (z i) w q).Has (r * (y i - q)) := product_has hw (diff_has (hz i) (pt q))
  have pos := (Rat.cast_pos (K := ℝ)).mpr hk
  constructor
  · apply le_of_not_gt
    intro bad
    apply (anti bad).not_ge
    dsimp only
    rw [ht, ← he]
    exact Finset.sum_le_sum fun i _ ↦ hm.monotone
      ((mul_le_mul_of_nonneg_left (sub_le_sub_left hv.1 _) pos.le).trans
        ((bound i _ (pt k.lo)).2.trans ((Rat.cast_le.mpr (h i).1).trans (bound i _ hs).1)))
  · apply le_of_not_gt
    intro bad
    apply (anti bad).not_ge
    dsimp only
    rw [ht, ← he]
    exact Finset.sum_le_sum fun i _ ↦ hm.monotone
      ((bound i _ hs).2.trans ((Rat.cast_le.mpr (h i).2).trans
        ((bound i _ (pt k.lo)).1.trans
          (mul_le_mul_of_nonneg_left (sub_le_sub_left hv.2 _) pos.le))))

/-- Localize any simultaneous score zero from a pair of profiled probes.
This also applies after subtracting a common pivot from the log excesses. -/
theorem localize {z : Fin n → Box} {c k l : Box} {y : Fin n → ℝ} {t s u v : ℝ}
    (ha : 0 < A) (hb : 0 < B) (hn : 0 < n) (hz : ∀ i, (z i).Has (y i))
    (hl : 0 < k.lo) (hr : 0 < k.hi) (hs : 0 < s)
    (hc : loc (psi A B) y t s = 0) (hw : spread (psi A B) y t s = 0)
    (bu : l.Has u) (eu : loc (psi A B) y u k.lo = 0) (ev : loc (psi A B) y v k.hi = 0)
    (wu : spread (psi A B) y u k.lo ≤ 0) (wv : 0 ≤ spread (psi A B) y v k.hi)
    (move : Transport z c k l) : c.Has t ∧ k.Has s := by
  have mono := psi_strict (Rat.cast_pos.mpr ha) (Rat.cast_pos.mpr hb)
  have fit : k.Has s := by
    constructor
    · exact le_of_not_gt fun h ↦ (spread_lt mono hn hs h hc eu).not_ge (wu.trans hw.ge)
    · exact le_of_not_gt fun h ↦ (spread_lt mono hn (Rat.cast_pos.mpr hr) h ev hc).not_ge
        (hw.le.trans wv)
  exact ⟨transport (k := k) ha hb hn hz hl fit bu eu hc move, fit⟩

def Accept (f : Model) (xs : Fin n → ℕ) (z : Fin n → Box) (c k : Box)
    (l r : Probe n) (a : ℕ) (out : Pair.Levels.Scale) :=
  (∀ i, finite (xs i)) ∧ (∃ i j, rational (xs i) ≠ rational (xs j)) ∧
  (∀ i, 0 < rational (xs i) - f.threshold ∧
    LogCheck 16 48 (rational (xs i) - f.threshold) (z i)) ∧
  0 < f.upper ∧ 0 < f.lower ∧
  Test f.upper f.lower z k.lo l ∧ Test f.upper f.lower z k.hi r ∧
  (Check.width f.upper f.lower z l.c (pointBox k.lo) (envelope l)).hi ≤ 0 ∧
  0 ≤ (Check.width f.upper f.lower z r.c (pointBox k.hi) (envelope r)).lo ∧
  Transport z c k l.c ∧ finite a ∧ Fits k a ∧ DirectLog 6 48 2 logTwoBox ∧
  Pair.Levels.Scale.Check c out

instance (f : Model) (xs : Fin n → ℕ) (z : Fin n → Box) (c k : Box)
    (l r : Probe n) (a : ℕ) (out : Pair.Levels.Scale) :
    Decidable (Accept f xs z c k l r a out) := by
  unfold Accept finite
  infer_instance

theorem certified {f : Model} {xs : Fin n → ℕ} {z : Fin n → Box} {c k : Box}
    {l r : Probe n} {a : ℕ} {out : Pair.Levels.Scale}
    (h : Accept f xs z c k l r a out) :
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
  obtain ⟨u, bu, eu, wu⟩ := probe ha hb hy tl
  obtain ⟨v, _, ev, wv⟩ := probe ha hb hy tr
  obtain ⟨center, fit⟩ := localize (k := k) ha hb (Nat.zero_lt_of_lt i.isLt) hy
    tl.2.1.1 tr.2.1.1 hp.1 hc hw bu eu ev
    (wu.2.trans (Rat.cast_nonpos.mpr low)) ((Rat.cast_nonneg.mpr high).trans wv.1) move
  refine ⟨fin, p, hp, hm, hu, fits_correct fa fp fit, ?_⟩
  cases out with
  | word s e b =>
    obtain ⟨hs, fb, fs⟩ := result
    exact fits_correct fb fs (restored hp.2 center log2 hs)
  | limit high => exact Pair.scale_limit (high := high) hp.2 center log2 result

end UnivariateML.AsymmetricLogistic.Profile
