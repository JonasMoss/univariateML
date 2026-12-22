module

public import UnivariateML.Family.AsymmetricPair
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Scalar witnesses for two distinct positive excesses

The log intervals follow the sorted excesses. The likelihood and score
equations keep the original sample order. At equal shapes the scale
squared is the exact product of the two excesses. This lets a rational
midpoint test replace the exponential enclosure at a tie.

## Deviations
This is a sufficient check for two finite observations. It requires
separated log intervals and a finite power word. For scale overflow we
use the sufficient threshold 2¹⁰²⁴, above the last finite rounding cut.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic.Pair

open Real Generic.RationalExp Generic.Binary64 Logistic.Bounds Logistic.Check Public
open Weibull.Check (rational cast_rational)

def half (x : Box) := product x (pointBox (1 / 2))

theorem half_has {x : Box} {v : ℝ} (h : x.Has v) : (half x).Has (v / 2) := by
  simpa [half, div_eq_mul_inv] using product_has h (pt (1 / 2))

def power (H l r : Box) := product H (inverse (half (diff r l)))

def center (A B : ℚ) (K t l r : Box) :=
  if A = B then half (diff l (negBox r))
  else diff (if A < B then l else r) (product t (inverse K))

def Ordered (a b : ℚ) (l r : Box) :=
  0 < a ∧ a < b ∧ LogCheck 16 48 a l ∧ LogCheck 16 48 b r

instance (a b : ℚ) (l r : Box) : Decidable (Ordered a b l r) := by
  unfold Ordered
  infer_instance

private theorem ordered_logs {a b : ℚ} {l r : Box} (h : Ordered a b l r) :
    0 < a ∧ 0 < b ∧ a ≠ b ∧ l.Has (min (log a) (log b)) ∧ r.Has (max (log a) (log b)) := by
  obtain ⟨ha, hab, hl, hr⟩ := h
  have hb := ha.trans hab
  have hle := log_le_log (Rat.cast_pos.mpr ha) (Rat.cast_le.mpr hab.le)
  rw [min_eq_left hle, max_eq_right hle]
  exact ⟨ha, hb, hab.ne, log_correct ha hl, log_correct hb hr⟩

def Enclose (f : Model) (xs : Fin 2 → ℕ) (H t l r : Box) (a : ℕ) :=
  let x := rational (xs 0) - f.threshold
  let y := rational (xs 1) - f.threshold
  let K := power H l r
  (∀ i, finite (xs i)) ∧ (Ordered x y l r ∨ Ordered y x l r) ∧
  0 < f.upper ∧ 0 < f.lower ∧ 0 < H.lo ∧ Check f.upper f.lower H ∧
  DirectLog 6 48 2 logTwoBox ∧ 0 < (half (diff r l)).lo ∧ 0 < K.lo ∧
  Odds f.upper f.lower H t ∧ finite a ∧ Fits K a

instance (f : Model) (xs : Fin 2 → ℕ) (H t l r : Box) (a : ℕ) :
    Decidable (Enclose f xs H t l r a) := by
  unfold Enclose finite
  infer_instance

def General (f : Model) (xs : Fin 2 → ℕ) (H t s l r : Box) (e : ℤ) (a b : ℕ) :=
  Enclose f xs H t l r a ∧
  PowerCheck 2 48 1 (reduced (center f.upper f.lower (power H l r) t l r) e) s ∧
  finite b ∧ Fits (restore s e) b

instance (f : Model) (xs : Fin 2 → ℕ) (H t s l r : Box) (e : ℤ) (a b : ℕ) :
    Decidable (General f xs H t s l r e a b) := by
  unfold General finite
  infer_instance

private theorem center_has {A B : ℚ} {H t K l r : Box} {h k c u v : ℝ}
    (hh : H.Has h) (hk : K.Has k) (hl : l.Has u) (hr : r.Has v)
    (ph : 0 < H.lo) (pk : 0 < K.lo) (ho : Odds A B H t)
    (hc : if (A : ℝ) = B then c = (u + v) / 2 else if (A : ℝ) < B then
      c = u - log ((B - 1 / h) / (A + 1 / h)) / k
      else c = v - log ((B + 1 / h) / (A - 1 / h)) / k) :
    (center A B K t l r).Has c := by
  simp only [Rat.cast_inj, Rat.cast_lt] at hc
  unfold Odds at ho
  unfold center
  have hi := inverse_has ph hh
  have hn := neg_has hi
  have hinv := inverse_has pk hk
  split_ifs at ho hc ⊢
  · rw [hc]
    simpa [sub_neg_eq_add] using half_has (diff_has hl (neg_has hr))
  · have ht := ratio_has ho (diff_has (pt B) hi) (diff_has (pt A) hn)
    rw [hc]
    simpa only [sub_neg_eq_add, one_div, div_eq_mul_inv, one_mul] using
      diff_has hl (product_has ht hinv)
  · have ht := ratio_has ho (diff_has (pt B) hn) (diff_has (pt A) hi)
    rw [hc]
    simpa only [sub_neg_eq_add, one_div, div_eq_mul_inv, one_mul] using
      diff_has hr (product_has ht hinv)


private theorem sorted_logs {a b : ℚ} {l r : Box}
    (h : Ordered a b l r ∨ Ordered b a l r) :
    0 < a ∧ 0 < b ∧ a ≠ b ∧ l.Has (min (log a) (log b)) ∧ r.Has (max (log a) (log b)) := by
  rcases h with h | h
  · exact ordered_logs h
  obtain ⟨hb, ha, hn, hl, hr⟩ := ordered_logs h
  rw [min_comm, max_comm]
  exact ⟨ha, hb, hn.symm, hl, hr⟩

private theorem enclosed {f : Model} {xs : Fin 2 → ℕ} {H t l r : Box} {a : ℕ}
    (h : Enclose f xs H t l r a) :
    (∀ i, finite (xs i)) ∧ DirectLog 6 48 2 logTwoBox ∧
    ∃ p ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive p ∧
      (∀ q ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive q → q = p) ∧
      rounds p.1 a ∧ (center f.upper f.lower (power H l r) t l r).Has (log p.2) ∧
      (f.upper = f.lower → p.2 ^ 2 =
        (((rational (xs 0) - f.threshold) * (rational (xs 1) - f.threshold) : ℚ) : ℝ)) := by
  obtain ⟨fin, ord, ha, hb, ph, chk, log2, pd, pk, odds, fa, fp⟩ := h
  obtain ⟨x0, x1, diffx, hl, hr⟩ := sorted_logs ord
  have hx (i : Fin 2) : (f.threshold : ℝ) < (decode ∘ xs) i := by
    rw [Function.comp_apply, ← cast_rational]
    apply Rat.cast_lt.mpr
    fin_cases i
    · exact sub_pos.mp x0
    · exact sub_pos.mp x1
  have ne : (decode ∘ xs) 0 ≠ (decode ∘ xs) 1 := by
    simp only [Function.comp_apply, ← cast_rational, ne_eq, Rat.cast_inj]
    exact fun he ↦ diffx (congrArg (· - f.threshold) he)
  let z := logs f (decode ∘ xs)
  have nz : z 0 ≠ z 1 := by
    intro he
    exact ne (sub_left_inj.mp (log_injOn_pos (sub_pos.mpr (hx 0)) (sub_pos.mpr (hx 1)) he))
  have lo : l.Has (min (z 0) (z 1)) := by
    simpa only [z, logs, Function.comp_apply, Rat.cast_sub, cast_rational] using hl
  have hi : r.Has (max (z 0) (z 1)) := by
    simpa only [z, logs, Function.comp_apply, Rat.cast_sub, cast_rational] using hr
  obtain ⟨p, hp, hm, hu, ht⟩ := maximum hx ⟨0, 1, ne⟩ ha hb
  have scores := general_pair_scores nz ht
  simp only [transform, inv_inv] at scores
  obtain ⟨hh, plus, minus⟩ := scores
  have hc := general_pair_location (Rat.cast_pos.mpr ha) (Rat.cast_pos.mpr hb)
    (show 0 < p.1 from hp.1) plus minus
  rw [one_div] at plus minus
  have bh := checked ha hb hh plus minus (by ring) chk
  have bk : (power H l r).Has p.1 := by
    have d := half_has (diff_has hi lo)
    have pos := (Rat.cast_pos.mpr pd).trans_le d.1
    have m := product_has bh (inverse_has pd d)
    rwa [mul_inv_cancel_right₀ pos.ne'] at m
  have bc := center_has bh bk lo hi ph pk odds hc
  refine ⟨fin, log2, p, hp, hm, hu, fits_correct fa fp bk, bc, ?_⟩
  intro eq
  simp only [eq, ite_true, min_add_max] at hc
  have hlog : log (p.2 ^ 2) = z 0 + z 1 := by
    rw [log_pow, Nat.cast_ofNat, hc]
    ring
  apply log_injOn_pos (pow_pos (show 0 < p.2 from hp.2) 2)
    (Rat.cast_pos.mpr (mul_pos x0 x1))
  rw [hlog, Rat.cast_mul, log_mul (Rat.cast_pos.mpr x0).ne' (Rat.cast_pos.mpr x1).ne']
  simp only [z, logs, Function.comp_apply, Rat.cast_sub, cast_rational]

/-- Check the square of a positive cut exactly and require ownership by b. -/
def AtCut (x : ℚ) (b : ℕ) (u : ℚ) :=
  0 < u ∧ x = u ^ 2 ∧ Fits (pointBox u) b

instance (x : ℚ) (b : ℕ) (u : ℚ) : Decidable (AtCut x b u) := by
  unfold AtCut
  infer_instance

def Tie (f : Model) (xs : Fin 2 → ℕ) (H t l r : Box) (a b : ℕ) :=
  let x := (rational (xs 0) - f.threshold) * (rational (xs 1) - f.threshold)
  f.upper = f.lower ∧ finite b ∧
    (AtCut x b (Weibull.Check.lowerCut b) ∨ AtCut x b (Weibull.Check.upperCut b)) ∧
    Enclose f xs H t l r a

instance (f : Model) (xs : Fin 2 → ℕ) (H t l r : Box) (a b : ℕ) :
    Decidable (Tie f xs H t l r a b) := by
  unfold Tie finite
  infer_instance

private theorem at_cut {x u : ℚ} {b : ℕ} {s : ℝ} (hb : finite b)
    (hs : 0 < s) (he : s ^ 2 = x) (h : AtCut x b u) : rounds s b := by
  obtain ⟨pos, rfl, fit⟩ := h
  rw [Rat.cast_pow] at he
  have eq : s = u := by nlinarith [show (0 : ℝ) < u from Rat.cast_pos.mpr pos]
  rw [eq]
  exact fits_correct hb fit (pt u)

theorem tie_certified {f : Model} {xs : Fin 2 → ℕ} {H t l r : Box} {a b : ℕ}
    (h : Tie f xs H t l r a b) :
    (∀ i, finite (xs i)) ∧
    ∃ p ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive p ∧
      (∀ q ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive q → q = p) ∧
      rounds p.1 a ∧ rounds p.2 b := by
  obtain ⟨eq, fb, cut, enc⟩ := h
  obtain ⟨fin, _, p, hp, hm, hu, ha, _, square⟩ := enclosed enc
  refine ⟨fin, p, hp, hm, hu, ha, ?_⟩
  rcases cut with h | h <;> exact at_cut fb hp.2 (square eq) h

theorem general_certified {f : Model} {xs : Fin 2 → ℕ} {H t s l r : Box} {e : ℤ} {a b : ℕ}
    (h : General f xs H t s l r e a b) :
    (∀ i, finite (xs i)) ∧
    ∃ p ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive p ∧
      (∀ q ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive q → q = p) ∧
      rounds p.1 a ∧ rounds p.2 b := by
  obtain ⟨h, hs, fb, fs⟩ := h
  obtain ⟨fin, log2, p, hp, hm, hu, ha, bc, _⟩ := enclosed h
  have bs := restored (show 0 < p.2 from hp.2) bc log2 hs
  exact ⟨fin, p, hp, hm, hu, ha, fits_correct fb fs bs⟩

/-- Compare the scale in log space to avoid exponentiating a potentially
enormous center. The low endpoint includes the tie owned by positive zero. -/
def Extreme (f : Model) (xs : Fin 2 → ℕ) (H t l r : Box) (a : ℕ) (high : Bool) :=
  let c := center f.upper f.lower (power H l r) t l r
  Enclose f xs H t l r a ∧
    (if high then 1024 * logTwoBox.hi ≤ c.lo else c.hi ≤ -1075 * logTwoBox.hi)

instance (f : Model) (xs : Fin 2 → ℕ) (H t l r : Box) (a : ℕ) (high : Bool) :
    Decidable (Extreme f xs H t l r a high) := by
  unfold Extreme
  infer_instance

set_option exponentiation.threshold 5000 in
private theorem cut_lt :
    (cut (stop - 1) : ℝ) * unit < 2 ^ 1024 := by
  norm_num [cut, stop, mantissa, shift, exponent, unit]

private theorem rounds_positive_zero {x : ℝ} (hx : 0 < x) (hu : x ≤ unit) : rounds x 0 := by
  apply signed_cell (by unfold finite; decide)
  rw [show left 0 = 0 by decide, show right 0 = 1 by decide, Int.cast_zero, zero_mul,
    Int.cast_one, one_mul]
  refine ⟨Or.inl hx, ?_⟩
  rcases hu.eq_or_lt with h | h
  · exact Or.inr ⟨h, by unfold ownsRight; decide⟩
  · exact Or.inl h

theorem scale_limit {s : ℝ} {c : Box} {high : Bool}
    (hs : 0 < s) (bc : c.Has (log s)) (log2 : DirectLog 6 48 2 logTwoBox)
    (test : if high then 1024 * logTwoBox.hi ≤ c.lo else c.hi ≤ -1075 * logTwoBox.hi) :
    if high then (cut (stop - 1) : ℝ) * unit < s else rounds s 0 := by
  have hl : logTwoBox.Has (log 2) := by
    simpa using direct_correct (by norm_num : (0 : ℚ) < 2) log2
  split_ifs at test ⊢
  · apply cut_lt.trans_le
    apply (log_le_log_iff (by positivity) hs).mp
    rw [log_pow]
    apply le_trans _ bc.1
    have h := (Rat.cast_le (K := ℝ)).mpr test
    push_cast at h ⊢
    linarith [hl.2]
  · apply rounds_positive_zero hs
    apply (log_le_log_iff hs unit_pos).mp
    rw [unit, log_inv, log_pow]
    apply le_trans bc.2
    have h := (Rat.cast_le (K := ℝ)).mpr test
    push_cast at h ⊢
    linarith [hl.2]

theorem extreme_certified {f : Model} {xs : Fin 2 → ℕ} {H t l r : Box} {a : ℕ} {high : Bool}
    (h : Extreme f xs H t l r a high) :
    (∀ i, finite (xs i)) ∧
    ∃ p ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive p ∧
      (∀ q ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive q → q = p) ∧
      rounds p.1 a ∧ (if high then (cut (stop - 1) : ℝ) * unit < p.2 else rounds p.2 0) := by
  obtain ⟨h, test⟩ := h
  obtain ⟨fin, log2, p, hp, hm, hu, ha, bc, _⟩ := enclosed h
  refine ⟨fin, p, hp, hm, hu, ha, ?_⟩
  exact scale_limit hp.2 bc log2 test

end UnivariateML.AsymmetricLogistic.Pair
