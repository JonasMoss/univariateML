module

public import UnivariateML.Family.WeibullHeld
public import UnivariateML.Family.LogisticCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Rational score signs at public cuts for ten conditional fits

## Deviations
Only strict signs are used here. A failed test is inconclusive.
The caller supplies log and exponential enclosures, all checked below.
-/

@[expose] public section

namespace UnivariateML.Held

open Generic.RationalExp Logistic.Bounds Logistic.Check Real

variable {n m d : ℕ}

inductive Family where
  | weibull | frechet | gumbel | logistic | loglogistic
  deriving DecidableEq, Repr

def Family.logged : Family → Bool
  | .gumbel | .logistic => false
  | _ => true

def Family.reverse : Family → Bool
  | .gumbel | .frechet => true
  | _ => false

def Family.sigmoid : Family → Bool
  | .logistic | .loglogistic => true
  | _ => false

structure Witness (n : ℕ) where
  z : Fin n → Box
  lower : Box
  upper : Box
  eLower : Fin n → Box
  eUpper : Fin n → Box

private theorem pt (q : ℚ) : (pointBox q).Has q := ⟨le_rfl, le_rfl⟩

def Axis (f : Family) (m d : ℕ) (y : ℚ) (z : Box) :=
  f.logged = true → 0 < y ∧ LogCheck m d y z

instance (f : Family) (m d : ℕ) (y : ℚ) (z : Box) : Decidable (Axis f m d y z) := by
  unfold Axis
  infer_instance

def axisBox (f : Family) (y : ℚ) (z : Box) :=
  let b := if f.logged then z else pointBox y
  if f.reverse then diff (pointBox 0) b else b

noncomputable def axis (f : Family) (y : ℝ) :=
  let t := if f.logged then log y else y
  if f.reverse then -t else t

theorem axis_has {f : Family} {y : ℚ} {z : Box} (h : Axis f m d y z) :
    (axisBox f y z).Has (axis f y) := by
  have hb : (if f.logged then z else pointBox y).Has (if f.logged then log y else y) := by
    split
    · rename_i e
      exact log_correct (h e).1 (h e).2
    · exact pt y
  unfold axisBox axis
  dsimp only
  split
  · simpa only [Rat.cast_zero, zero_sub] using diff_has (pt 0) hb
  · exact hb

def rate (f : Family) (s : ℚ) := if f.logged then s else s⁻¹

def scoreBox (f : Family) (center : Bool) (z : Fin n → Box) (c : Box) (k : ℚ)
    (e : Fin n → Box) : Box :=
  if f.sigmoid then
    if center then location e else scale z c (pointBox k) e
  else
    let r := fun i ↦ diff (e i) (pointBox 1)
    if center then total r else
      total fun i ↦ diff (product (diff (z i) c) (r i)) (pointBox k⁻¹)

noncomputable def score (f : Family) (center : Bool) (y : Fin n → ℝ) (c k : ℝ) :=
  if f.sigmoid then
    if center then Logistic.loc y c k else Logistic.spread y c k
  else
    if center then Weibull.Held.loc y c k else Weibull.Held.spread y c k

theorem score_has {z e : Fin n → Box} {c : Box} {k : ℚ} {y : Fin n → ℝ} {t : ℝ}
    (f : Family) (center : Bool) (h : Valid m d z c (pointBox k) e)
    (hz : ∀ i, (z i).Has (y i)) (hc : c.Has t) :
    (scoreBox f center z c k e).Has (score f center y t k) := by
  unfold scoreBox score
  split
  · have hh := correct h hz hc (pt k)
    split
    · exact hh.1
    · exact hh.2
  · have hr (i : Fin n) : (diff (e i) (pointBox 1)).Has (exp (k * (y i - t)) - 1) := by
      have he := power_correct (by norm_num : (0 : ℚ) < 1)
        (product_has (pt k) (diff_has (hz i) hc)) (h.2 i).2
      simpa only [Rat.cast_one, one_mul] using diff_has he (pt 1)
    dsimp only
    split
    · exact total_has hr
    · apply total_has
      intro i
      simpa only [Rat.cast_inv] using
        diff_has (product_has (diff_has (hz i) hc) (hr i)) (pt k⁻¹)


/-- On the original parameter axis the lower cut needs a positive score
for increasing centers and for inverse precision. -/
def positiveSide (f : Family) (center lower : Bool) : Bool :=
  lower == (if center then !f.reverse else !f.logged)

def Test (m d : ℕ) (f : Family) (center lower : Bool) (z : Fin n → Box)
    (a s : ℚ) (c : Box) (e : Fin n → Box) :=
  let b := axisBox f a c
  let k := rate f s
  let r := scoreBox f center z b k e
  Axis f m d a c ∧ 0 < s ∧ Valid m d z b (pointBox k) e ∧
    if positiveSide f center lower then 0 < r.lo else r.hi < 0

instance (m d : ℕ) (f : Family) (center lower : Bool) (z : Fin n → Box)
    (a s : ℚ) (c : Box) (e : Fin n → Box) : Decidable (Test m d f center lower z a s c e) := by
  unfold Test
  dsimp only
  infer_instance

def Sign (f : Family) (center lower : Bool) (y : Fin n → ℝ) (a s : ℝ) :=
  let k := if f.logged then s else s⁻¹
  let r := score f center (fun i ↦ axis f (y i)) (axis f a) k
  (f.logged = true → 0 < a) ∧ 0 < s ∧
    if positiveSide f center lower then 0 < r else r < 0

theorem test_correct {f : Family} {center lower : Bool} {z e : Fin n → Box}
    {a s : ℚ} {c : Box} {y : Fin n → ℝ}
    (hz : ∀ i, (z i).Has (axis f (y i))) (h : Test m d f center lower z a s c e) :
    Sign f center lower y a s := by
  obtain ⟨ha, hs, hv, hr⟩ := h
  have he := score_has f center hv hz (axis_has ha)
  have eq : (rate f s : ℝ) = if f.logged then (s : ℝ) else (s : ℝ)⁻¹ := by
    unfold rate
    split <;> simp
  rw [eq] at he
  refine ⟨fun h ↦ Rat.cast_pos.mpr (ha h).1, Rat.cast_pos.mpr hs, ?_⟩
  split at hr
  · rename_i hpos
    rw [ite_eq_left hpos]
    exact lt_of_lt_of_le (Rat.cast_pos.mpr hr) he.1
  · rename_i hneg
    rw [ite_eq_right hneg]
    exact lt_of_le_of_lt he.2 (Rat.cast_lt.mpr hr |>.trans_eq Rat.cast_zero)

end UnivariateML.Held
