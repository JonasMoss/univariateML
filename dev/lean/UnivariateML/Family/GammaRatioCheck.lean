module

public import UnivariateML.Family.GammaPrimitive
public import UnivariateML.Family.GammaRatioShift
public import UnivariateML.Generic.ArbReplay
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Enclosing a log gamma ratio by shifted primitives

## Deviations

The inputs satisfy 0 < x ≤ y. The supplied positive shift is checked,
and the logarithms are verified using exact rational exponential bounds.
-/

@[expose] public section
namespace UnivariateML.GammaRatioCheck

open Generic.ArbReplay Generic.RationalExp GammaPrimitive GammaRatioShift Real

structure Witness where
  k : ℕ
  first : LogBall
  last : LogBall
  correction : LogBall

def Valid (x y : ℚ) (w : Witness) :=
  0 < x ∧ x ≤ y ∧ 0 < w.k ∧
    w.first.Valid (x+w.k) ∧ w.last.Valid (y+w.k) ∧
    w.correction.Valid (factor x y w.k)

variable {x y : ℚ} {w : Witness}

instance : Decidable (Valid x y w) := by unfold Valid; infer_instance

def value (x y : ℚ) (w : Witness) : Box :=
  let a := x+w.k
  let b := y+w.k
  ⟨main b w.last.value.lo - main a w.first.value.hi + w.correction.value.lo,
   (main b w.last.value.hi - extra b) - (main a w.first.value.lo - extra a) +
     w.correction.value.hi⟩

private theorem bound {z : ℚ} {l : LogBall} (hz : 1 ≤ z) (h : l.Valid z) :
    ((main z l.value.lo : ℚ) : ℝ) ≤ main (z : ℝ) (log z) ∧
      main (z : ℝ) (log z) ≤ ((main z l.value.hi : ℚ) : ℝ) := by
  have hl := LogBall.sound h
  have pos : 0 ≤ (z : ℝ) - 1/2 := by
    have : (1 : ℝ) ≤ z := by exact_mod_cast hz
    linarith
  unfold main
  push_cast
  constructor
  · linarith only [mul_le_mul_of_nonneg_left hl.1 pos]
  · linarith only [mul_le_mul_of_nonneg_left hl.2 pos]

theorem Valid.sound (h : Valid x y w) :
    (value x y w).Has (log (Real.Gamma y / Real.Gamma x)) := by
  obtain ⟨hx,le,hk,ha,hb,hc⟩ := h
  have hy := hx.trans_le le
  have hk' : (1 : ℚ) ≤ w.k := by exact_mod_cast (show 1 ≤ w.k from hk)
  have a := bound (by linarith : 1 ≤ x+w.k) ha
  have b := bound (by linarith : 1 ≤ y+w.k) hb
  have c := LogBall.sound hc
  have ab := GammaPrimitive.bounds (Rat.cast_pos (K := ℝ) |>.mpr
    (show 0 < x+w.k by positivity)) (Rat.cast_le.mpr (show x+w.k ≤ y+w.k by linarith))
  rw [shift hx hy w.k]
  simp only [Rat.cast_add,Rat.cast_natCast] at a b ab
  unfold value Box.Has
  simp only [Set.mem_Icc,Rat.cast_add,Rat.cast_sub]
  refine ⟨add_le_add ((sub_le_sub b.1 a.2).trans ab.1) c.1,add_le_add (ab.2.trans ?_) c.2⟩
  have cast (t : ℚ) : ((extra t : ℚ) : ℝ) = extra (t : ℝ) := by simp [extra]
  simp only [cast,Rat.cast_add,Rat.cast_natCast]
  exact sub_le_sub (sub_le_sub b.2 le_rfl) (sub_le_sub a.1 le_rfl)

end UnivariateML.GammaRatioCheck
