module

public import UnivariateML.Family.PowerGammaProfile
public import UnivariateML.Family.GammaCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Binary64 witnesses for free scale with fixed power

The full shape interval feeds the scale calculation. A negative signed
power handles the inverse family without rounding intermediate reciprocals.

## Deviations

The exponential enclosures must fit the supplied Taylor budget.
The search and witness generator are external.
-/

@[expose] public section
namespace UnivariateML.PowerGamma.Check
open Real Set Generic.Binary64 Generic.RationalExp Logistic.Bounds
open Weibull.Check (rational cast_rational)
open Logistic.Check (pointBox)
open Gamma.Check (average average_has LogBox Probe WordCheck WordResult)

structure Witness (n : ℕ) where
  logs : Fin n → Box
  ys : Fin n → Box
  logMean : Box
  left : Probe
  right : Probe
  logShape : Box
  result : Box

variable {n m d p a c : ℕ} {xs : Fin n → ℕ} {w : Witness n} {inv held : Bool}

def exponent (inv : Bool) (p : ℕ) := if inv then -rational p else rational p

def terms (inv : Bool) (p : ℕ) (w : Witness n) (i : Fin n) :=
  product (pointBox (exponent inv p)) (w.logs i)

def gap (inv : Bool) (p : ℕ) (w : Witness n) :=
  diff w.logMean (average (terms inv p w))

def shape (w : Witness n) : Box := ⟨w.left.t, w.right.t⟩

def logScale (inv : Bool) (p : ℕ) (w : Witness n) :=
  product (diff w.logMean w.logShape) (pointBox (exponent inv p)⁻¹)

def Bracket (inv : Bool) (m d p : ℕ) (w : Witness n) :=
  Probe.GapValid m d w.left ∧ Probe.GapValid m d w.right ∧
    (gap inv p w).hi < w.left.gap.lo ∧ w.right.gap.hi < (gap inv p w).lo

instance (inv : Bool) (m d p : ℕ) (w : Witness n) : Decidable (Bracket inv m d p w) := by
  unfold Bracket
  infer_instance

def Accept (inv held : Bool) (m d : ℕ) (xs : Fin n → ℕ) (p : ℕ) (w : Witness n) (a c : ℕ) :=
  0 < n ∧ finite p ∧ 0 < rational p ∧
  (∀ i, finite (xs i) ∧ 0 < rational (xs i) ∧ LogCheck m d (rational (xs i)) (w.logs i) ∧
    PowerCheck m d 1 (terms inv p w i) (w.ys i)) ∧
  LogBox m d (average w.ys) w.logMean ∧ LogBox m d (shape w) w.logShape ∧
  PowerCheck m d 1 (logScale inv p w) w.result ∧ WordCheck w.result c ∧
  (if held then finite a ∧ 0 < rational a ∧ w.left.t = rational a ∧ w.right.t = rational a
   else Bracket inv m d p w ∧ WordCheck (shape w) a)

instance (inv held : Bool) (m d : ℕ) (xs : Fin n → ℕ) (p : ℕ) (w : Witness n) (a c : ℕ) :
    Decidable (Accept inv held m d xs p w a c) := by
  unfold Accept finite
  infer_instance

private theorem exp_has {z y : Box} {t : ℝ} (hz : z.Has t) (h : PowerCheck m d 1 z y) :
    y.Has (exp t) := by
  simpa using power_correct (by norm_num : (0 : ℚ) < 1) hz h

private theorem point (inv : Bool) (p : ℕ) :
    (pointBox (exponent inv p)).Has (signed inv (decode p)) := by
  cases inv <;> simp [pointBox, Box.Has, exponent, signed, cast_rational]

private theorem Accept.data (h : Accept inv held m d xs p w a c) :
    0 < decode p ∧ (∀ i, 0 < (decode ∘ xs) i) ∧
    (∀ i, (terms inv p w i).Has (signed inv (decode p) * log ((decode ∘ xs) i))) ∧
    w.logMean.Has (log (Gamma.avg (sample inv (decode ∘ xs) (decode p)))) := by
  obtain ⟨_, _, hp, data, hm, _⟩ := h
  have ht (i : Fin n) : (terms inv p w i).Has
      (signed inv (decode p) * log ((decode ∘ xs) i)) := by
    apply product_has (point inv p)
    rw [Function.comp_apply, ← cast_rational]
    exact log_correct (data i).2.1 (data i).2.2.1
  refine ⟨by rw [← cast_rational]; exact Rat.cast_pos.mpr hp, fun i ↦ ?_, ht, ?_⟩
  · rw [Function.comp_apply, ← cast_rational]
    exact Rat.cast_pos.mpr (data i).2.1
  · exact hm.correct (average_has fun i ↦ exp_has (ht i) (data i).2.2.2)

private theorem Accept.scale (h : Accept inv held m d xs p w a c) {t : ℝ}
    (ht : (shape w).Has t) :
    WordResult (PowerGamma.scale inv (decode ∘ xs) (decode p) t) c := by
  obtain ⟨_, _, _, _, _, hs, he, hc, _⟩ := id h
  apply hc.correct
  unfold PowerGamma.scale
  rw [div_eq_mul_inv]
  apply exp_has _ he
  apply product_has (diff_has h.data.2.2.2 (hs.correct ht))
  cases inv <;> simp [pointBox, Box.Has, exponent, signed, cast_rational]

theorem Accept.joint (h : Accept inv false m d xs p w a c) :
    ∃ t b, WordResult t a ∧ WordResult b c ∧ ∀ q : ℝ × ℝ, q ∈ Gamma.domain ∧
      IsMaxOn (fun z : ℝ × ℝ ↦ logLik inv (decode ∘ xs) (decode p) z.1 z.2)
        Gamma.domain q ↔ q = (t, b) := by
  obtain ⟨hp, hx, ht, hm⟩ := h.data
  have hg := diff_has hm (average_has ht)
  have last := h.2.2.2.2.2.2.2.2
  simp only [Bool.false_eq_true, ite_false] at last
  obtain ⟨⟨L, R, lo, hi⟩, word⟩ := last
  obtain ⟨t, it, hu⟩ := PowerGamma.joint inv h.1 hx hp
    (Rat.cast_pos.mpr L.1) (Rat.cast_pos.mpr R.1)
    (sub_pos.mpr (hg.2.trans_lt ((Rat.cast_lt.mpr lo).trans_le L.correct.1)))
    (sub_neg.mpr (R.correct.2.trans_lt ((Rat.cast_lt.mpr hi).trans_le hg.1)))
  have hb : (shape w).Has t := ⟨it.1.le, it.2.le⟩
  exact ⟨t, _, word.correct hb, h.scale hb, hu⟩

theorem Accept.heldShape (h : Accept inv true m d xs p w a c) :
    0 < decode a ∧ ∃ b, WordResult b c ∧ ∀ z, z ∈ Ioi 0 ∧
      IsMaxOn (logLik inv (decode ∘ xs) (decode p) (decode a)) (Ioi 0) z ↔ z = b := by
  have last := h.2.2.2.2.2.2.2.2
  simp only [ite_true] at last
  obtain ⟨_, ha, l, r⟩ := last
  have ht : (shape w).Has (decode a) := by simp [shape, Box.Has, l, r, cast_rational]
  have pos : 0 < decode a := by rw [← cast_rational]; exact Rat.cast_pos.mpr ha
  exact ⟨pos, _, h.scale ht, PowerGamma.heldShape inv h.1 h.data.2.1 h.data.1 pos⟩

def Constant (_inv : Bool) (xs : Fin n → ℕ) (p : ℕ) :=
  0 < n ∧ finite p ∧ 0 < rational p ∧
    ∀ i, finite (xs i) ∧ 0 < rational (xs i) ∧ ∀ j, xs j = xs i

instance (inv : Bool) (xs : Fin n → ℕ) (p : ℕ) : Decidable (Constant inv xs p) := by
  unfold Constant finite
  infer_instance

theorem Constant.unbounded (h : Constant inv xs p) :
    Filter.Tendsto (fun t ↦ logLik inv (decode ∘ xs) (decode p) t
      (scale inv (decode ∘ xs) (decode p) t)) Filter.atTop Filter.atTop := by
  let i : Fin n := ⟨0, h.1⟩
  rw [show decode ∘ xs = fun _ ↦ decode (xs i) by
    funext j; exact congrArg decode ((h.2.2.2 i).2.2 j)]
  exact constant_unbounded inv h.1 _ (by rw [← cast_rational]; exact Rat.cast_pos.mpr h.2.2.1)

end UnivariateML.PowerGamma.Check
