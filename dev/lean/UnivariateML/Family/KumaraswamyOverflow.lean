module

public import UnivariateML.Family.KumaraswamyCheck
public import UnivariateML.Generic.Binary64Search
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Kumaraswamy certificates near binary64 overflow

Check tiny powers after multiplying by 2^1024. Bound the logarithms
of their complements by rational functions. A single lower probe can
force the second shape beyond the last finite rounding cell.

## Deviations

Only second-shape overflow is checked, jointly or with the first shape
held. A failed check is inconclusive.
-/

@[expose] public section
namespace UnivariateML.Kumaraswamy.Check.Tail
open Set Real Generic.Binary64 Generic.RationalExp Logistic.Bounds
open Logistic.Check (pointBox Fits fits_correct)
open Weibull.Check (rational cast_rational)
variable {n d : ℕ}

def scale : ℚ := 2 ^ 1024
def limit : ℚ := (cut (stop - 1) : ℚ) * (2 ^ 1075 : ℚ)⁻¹

theorem cast_limit : (limit : ℝ) = (cut (stop - 1) : ℝ) * unit := by
  unfold limit unit
  push_cast
  rfl

def shift (a : ℚ) (z : Box) : Box :=
  ⟨a*z.lo + 1024*logTwoBox.lo, a*z.hi + 1024*logTwoBox.hi⟩

def Power (d : ℕ) (a : ℚ) (z q : Box) :=
  ((shift a z).hi ≤ 0 ∧ q.lo = 0 ∧ 1 ≤ scale*q.hi) ∨
  PowerCheck 6 d 1 (shift a z) ⟨scale*q.lo, scale*q.hi⟩

instance (d : ℕ) (a : ℚ) (z q : Box) : Decidable (Power d a z q) := by
  unfold Power
  infer_instance

theorem power {a : ℚ} {z q : Box} {v : ℝ} (ha : 0 < a)
    (ht : logTwoBox.Has (log 2)) (hz : z.Has v) (h : Power d a z q) :
    q.Has (exp (a*v)) := by
  have ap : 0 < (a : ℝ) := Rat.cast_pos.mpr ha
  have hs : (shift a z).Has (a*v + (1024 : ℕ)*log 2) := by
    unfold Box.Has shift
    push_cast
    exact ⟨add_le_add (mul_le_mul_of_nonneg_left hz.1 ap.le)
      (mul_le_mul_of_nonneg_left ht.1 (by norm_num)),
      add_le_add (mul_le_mul_of_nonneg_left hz.2 ap.le)
        (mul_le_mul_of_nonneg_left ht.2 (by norm_num))⟩
  have hq : (Box.mk (scale*q.lo) (scale*q.hi)).Has (exp (a*v + (1024 : ℕ)*log 2)) := by
    rcases h with ⟨neg, zero, hi⟩|pc
    · refine ⟨?_, (exp_le_one_iff.mpr (hs.2.trans (Rat.cast_nonpos.mpr neg))).trans ?_⟩
      · simp only [zero, mul_zero, Rat.cast_zero]
        exact (exp_pos _).le
      exact_mod_cast hi
    simpa only [Rat.cast_one, one_mul] using power_correct (by norm_num : (0 : ℚ) < 1) hs pc
  have eq : exp (a*v + (1024 : ℕ)*log 2) = (scale : ℝ)*exp (a*v) := by
    rw [exp_add, exp_nat_mul, exp_log (by norm_num), mul_comm]
    simp only [scale, Rat.cast_pow, Rat.cast_ofNat]
  rw [eq] at hq
  have sp : 0 < (scale : ℝ) := by unfold scale; positivity
  simp only [Box.Has, mem_Icc, Rat.cast_mul, mul_le_mul_iff_right₀ sp] at hq
  exact hq

def complement (q : Box) : Box := ⟨-(q.hi/(1-q.hi)), -q.lo⟩

theorem log_gap {q : Box} {u : ℝ} (hu : 0 < u) (h : q.Has u) (hp : q.hi < 1) :
    (complement q).Has (log (1-u)) := by
  have hi : (q.hi : ℝ) < 1 := by exact_mod_cast hp
  have p := sub_pos.mpr (h.2.trans_lt hi)
  have ub := log_le_sub_one_of_pos p
  have lb := log_le_sub_one_of_pos (inv_pos.mpr p)
  rw [log_inv] at lb
  have eq : (1-u)⁻¹ - 1 = u/(1-u) := by field_simp; ring
  rw [eq] at lb
  have le : u/(1-u) ≤ (q.hi : ℝ)/(1-q.hi) :=
    (div_le_div_of_nonneg_right h.2 p.le).trans (div_le_div_of_nonneg_left
      (hu.le.trans h.2) (sub_pos.mpr hi) (sub_le_sub_left h.2 1))
  unfold Box.Has complement
  push_cast
  exact ⟨by linarith, by linarith [h.1]⟩

structure Witness (n : ℕ) where
  a : ℚ
  q : Fin n → Box

def Witness.probe (w : Witness n) : Probe n := ⟨w.a, w.q, complement ∘ w.q⟩

def Valid (d : ℕ) (z : Fin n → Box) (w : Witness n) :=
  0 < w.a ∧ 0 < w.probe.g.lo ∧
  ∀ i, (w.q i).hi < 1 ∧ Power d w.a (z i) (w.q i)

instance (d : ℕ) (z : Fin n → Box) (w : Witness n) : Decidable (Valid d z w) := by
  unfold Valid
  infer_instance

theorem enclose {w : Witness n} {z : Fin n → Box} {x : Fin n → ℝ}
    (ht : logTwoBox.Has (log 2)) (hz : ∀ i, (z i).Has (log (x i))) (h : Valid d z w) :
    w.probe.b.Has (shape x w.a) ∧ (w.probe.s z).Has (score x w.a) := by
  have hq (i : Fin n) : (w.q i).Has (exp (-(w.a * t x i))) := by
    simpa only [t, mul_neg, neg_neg] using power h.1 ht (hz i) (h.2.2 i).2
  have hp (i : Fin n) : 0 < (diff one (w.q i)).lo := sub_pos.mpr (h.2.2 i).1
  obtain ⟨hb, hs⟩ := Probe.enclose_of_bounds (p := w.probe) h.2.1 hp hz hq
    (fun i ↦ log_gap (exp_pos _) (hq i) (h.2.2 i).1)
  refine ⟨hb, ?_⟩
  rw [show score x w.a = fixedScore x (shape x w.a) w.a by
    unfold score fixedScore shape
    ring]
  exact hs hb

def Data (d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) :=
  DirectLog 6 48 2 logTwoBox ∧ ∀ i,
    finite (xs i) ∧ 0 < rational (xs i) ∧ rational (xs i) < 1 ∧
    LogCheck 16 d (rational (xs i)) (z i)

instance (d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) : Decidable (Data d xs z) := by
  unfold Data finite
  infer_instance

lemma two {xs : Fin n → ℕ} {z : Fin n → Box} (h : Data d xs z) :
    logTwoBox.Has (log 2) := by
  simpa only [Rat.cast_ofNat] using direct_correct (by norm_num : (0 : ℚ) < 2) h.1

def Overflow (d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (w : Witness n) :=
  Data d xs z ∧ (∃ i j, rational (xs i) ≠ rational (xs j)) ∧
    Valid d z w ∧ 0 < (w.probe.s z).lo ∧ limit < w.probe.b.lo

instance (d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (w : Witness n) :
    Decidable (Overflow d xs z w) := by
  unfold Overflow
  infer_instance

theorem overflow {xs : Fin n → ℕ} {z : Fin n → Box} {w : Witness n}
    (h : Overflow d xs z w) :
    (∀ i, finite (xs i)) ∧
    ∃ p ∈ domain, IsMaxOn (fun q ↦ logLik (decode ∘ xs) q.1 q.2) domain p ∧
      (∀ q ∈ domain, IsMaxOn (fun s ↦ logLik (decode ∘ xs) s.1 s.2) domain q → q = p) ∧
      (cut (stop - 1) : ℝ) * unit < p.2 ∧ (∀ u, ¬ rounds p.2 u) := by
  obtain ⟨data, ⟨i,j,ne⟩, valid, sign, large⟩ := h
  obtain ⟨hx,hz⟩ := inputs data.2
  have hn := Nat.zero_lt_of_lt i.isLt
  have hij : (decode ∘ xs) i ≠ (decode ∘ xs) j := by
    simp only [Function.comp_apply, ← cast_rational]
    exact_mod_cast ne
  obtain ⟨p, ⟨hp, hm⟩, uniq⟩ := existsUnique_joint hn hx ⟨i,j,hij⟩
  refine ⟨fun k ↦ (data.2 k).1, p, hp, hm, fun q hq hmax ↦ uniq q ⟨hq,hmax⟩, ?_⟩
  obtain ⟨hb, hs⟩ := enclose (two data) hz valid
  obtain ⟨eq, mx⟩ := at_maximum hn hx hp hm
  have ha : 0 < (w.a : ℝ) := Rat.cast_pos.mpr valid.1
  have le : (w.a : ℝ) ≤ p.1 := by
    by_contra! bad
    have zero := (mx.isLocalMax (isOpen_Ioi.mem_nhds hp.1)).hasDerivAt_eq_zero
      (profile_deriv hn hx hp.1)
    have anti := (profile_strictConcave hn hx).strictAntiOn_deriv
      (fun _ h ↦ (profile_deriv hn hx h).differentiableAt) hp.1 ha bad
    rw [(profile_deriv hn hx ha).deriv, (profile_deriv hn hx hp.1).deriv, zero] at anti
    exact ((Rat.cast_pos.mpr sign).trans_le hs.1).not_ge anti.le
  rw [eq]
  have gt := (Rat.cast_lt.mpr large).trans_le (hb.1.trans (shape_mono hn hx ha hp.1 le))
  rw [cast_limit] at gt
  exact ⟨gt, Search.no_rounds_of_overflow (gt.le.trans (le_abs_self _))⟩

def HeldOverflow (d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (w : Witness n) (a : ℕ) :=
  Data d xs z ∧ 0 < n ∧ finite a ∧ Valid d z w ∧ w.a ≤ rational a ∧ limit < w.probe.b.lo

instance (d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (w : Witness n) (a : ℕ) :
    Decidable (HeldOverflow d xs z w a) := by
  unfold HeldOverflow finite
  infer_instance

theorem held_overflow {xs : Fin n → ℕ} {z : Fin n → Box} {w : Witness n} {a : ℕ}
    (h : HeldOverflow d xs z w a) :
    (∀ i, finite (xs i)) ∧ finite a ∧ 0 < decode a ∧
    ∃ v > 0, (∀ u > 0, u ≠ v →
      logLik (decode ∘ xs) (decode a) u < logLik (decode ∘ xs) (decode a) v) ∧
      (cut (stop - 1) : ℝ) * unit < v ∧ (∀ u, ¬ rounds v u) := by
  obtain ⟨data, hn, fa, valid, le, large⟩ := h
  obtain ⟨hx,hz⟩ := inputs data.2
  have ha : 0 < (w.a : ℝ) := Rat.cast_pos.mpr valid.1
  have bound : (w.a : ℝ) ≤ decode a := by rw [← cast_rational]; exact_mod_cast le
  have pos := ha.trans_le bound
  obtain ⟨hp, strict⟩ := held_a hn hx pos
  have hb := (enclose (two data) hz valid).1
  have gt := (Rat.cast_lt.mpr large).trans_le (hb.1.trans (shape_mono hn hx ha pos bound))
  rw [cast_limit] at gt
  exact ⟨fun i ↦ (data.2 i).1, fa, pos, _, hp, strict, gt,
    Search.no_rounds_of_overflow (gt.le.trans (le_abs_self _))⟩

def Pair (d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (l r : Witness n) (a b : ℕ) :=
  Data d xs z ∧ (∃ i j, rational (xs i) ≠ rational (xs j)) ∧
  finite a ∧ finite b ∧ Fits ⟨l.a, r.a⟩ a ∧ Fits ⟨l.probe.b.lo, r.probe.b.hi⟩ b ∧
  Valid d z l ∧ Valid d z r ∧ 0 < (l.probe.s z).lo ∧ (r.probe.s z).hi < 0

instance (d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box) (l r : Witness n) (a b : ℕ) :
    Decidable (Pair d xs z l r a b) := by
  unfold Pair finite
  infer_instance

theorem certified {xs : Fin n → ℕ} {z : Fin n → Box} {l r : Witness n} {a b : ℕ}
    (h : Pair d xs z l r a b) :
    (∀ i, finite (xs i)) ∧
    ∃ p ∈ domain, IsMaxOn (fun q ↦ logLik (decode ∘ xs) q.1 q.2) domain p ∧
      (∀ q ∈ domain, IsMaxOn (fun s ↦ logLik (decode ∘ xs) s.1 s.2) domain q → q = p) ∧
      rounds p.1 a ∧ rounds p.2 b := by
  obtain ⟨inp, ⟨i,j,ne⟩, fa, fb, ca, cb, vl, vr, sl, sr⟩ := h
  obtain ⟨hx, hz⟩ := inputs inp.2
  have hn := Nat.zero_lt_of_lt i.isLt
  have hij : (decode ∘ xs) i ≠ (decode ∘ xs) j := by
    simp only [Function.comp_apply, ← cast_rational]
    exact_mod_cast ne
  obtain ⟨p, ⟨hp, hm⟩, uniq⟩ := existsUnique_joint hn hx ⟨i,j,hij⟩
  obtain ⟨bl, dl⟩ := enclose (two inp) hz vl
  obtain ⟨br, dr⟩ := enclose (two inp) hz vr
  obtain ⟨ah,bh⟩ := bracket hn hx hp hm (Rat.cast_pos.mpr vl.1) (Rat.cast_pos.mpr vr.1)
    ((Rat.cast_pos.mpr sl).trans_le dl.1) (dr.2.trans_lt (by exact_mod_cast sr))
  exact ⟨fun k ↦ (inp.2 k).1, p, hp, hm, fun q hq hmax ↦ uniq q ⟨hq,hmax⟩,
    fits_correct fa ca ah, fits_correct fb cb ⟨bl.1.trans bh.1, bh.2.trans br.2⟩⟩

end UnivariateML.Kumaraswamy.Check.Tail
