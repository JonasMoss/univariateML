module

public import UnivariateML.Family.AsymmetricLogisticBracket
public import UnivariateML.Family.LogisticCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Rational rectangle witnesses for asymmetric logistic likelihoods

## Deviations
The shapes are positive rationals. The caller supplies boxes enclosing
the transformed observations. Conclusions concern the transformed likelihood.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic.Check

open Generic.RationalExp Logistic.Bounds Logistic.Check LocationScale LocationScale.Score

variable {n m d : ℕ} {A B : ℚ}

def resp (A B : ℚ) (w : Box) : Box :=
  ⟨A - (A+B) / (1+w.lo), A - (A+B) / (1+w.hi)⟩

theorem resp_has (ha : 0 < A) (hb : 0 < B) {w : Box} {t : ℝ}
    (hp : 0 < w.lo) (h : w.Has (Real.exp t)) :
    (resp A B w).Has (psi A B t) := by
  unfold Box.Has resp psi
  push_cast
  have hl : 0 < (w.lo : ℝ) := Rat.cast_pos.mpr hp
  have hn := add_pos (Rat.cast_pos (K := ℝ) |>.mpr ha) (Rat.cast_pos.mpr hb)
  constructor
  · exact sub_le_sub_left (div_le_div_of_nonneg_left hn.le
      (by positivity) (add_le_add_right h.1 _)) _
  · exact sub_le_sub_left (div_le_div_of_nonneg_left hn.le
      (by positivity) (add_le_add_right h.2 _)) _

def center (A B : ℚ) (e : Fin n → Box) := total fun i ↦ resp A B (e i)

def width (A B : ℚ) (x : Fin n → Box) (c k : Box) (e : Fin n → Box) :=
  total fun i ↦ diff (product (diff (x i) c) (resp A B (e i))) (inverse k)

theorem bounds (ha : 0 < A) (hb : 0 < B) {x e : Fin n → Box}
    {c k : Box} {y : Fin n → ℝ} {t s : ℝ}
    (h : Logistic.Bounds.Valid m d x c k e)
    (hx : ∀ i, (x i).Has (y i)) (hc : c.Has t) (hk : k.Has s) :
    (center A B e).Has (loc (psi A B) y t s) ∧
    (width A B x c k e).Has (spread (psi A B) y t s) := by
  have hw (i : Fin n) : (resp A B (e i)).Has (psi A B (s * (y i - t))) := by
    apply resp_has ha hb (h.2 i).1
    have he := power_correct (by norm_num : (0 : ℚ) < 1)
      (product_has hk (diff_has (hx i) hc)) (h.2 i).2
    simpa only [Rat.cast_one, one_mul] using he
  exact ⟨total_has hw, total_has fun i ↦
    diff_has (product_has (diff_has (hx i) hc) (hw i)) (inverse_has h.1 hk)⟩

def Accept (m d : ℕ) (A B : ℚ) (z : Fin n → Box) (w : Witness n) :=
  0 < A ∧ 0 < B ∧ w.c.lo ≤ w.c.hi ∧ 0 < w.k.lo ∧ w.k.lo ≤ w.k.hi ∧
  Logistic.Bounds.Valid m d z (pointBox w.c.lo) w.k w.left ∧
  Logistic.Bounds.Valid m d z (pointBox w.c.hi) w.k w.right ∧
  Logistic.Bounds.Valid m d z w.c (pointBox w.k.lo) w.bottom ∧
  Logistic.Bounds.Valid m d z w.c (pointBox w.k.hi) w.top ∧
  0 ≤ (center A B w.left).lo ∧ (center A B w.right).hi ≤ 0 ∧
  (width A B z w.c (pointBox w.k.lo) w.bottom).hi ≤ 0 ∧
  0 ≤ (width A B z w.c (pointBox w.k.hi) w.top).lo

instance (m d : ℕ) (A B : ℚ) (z : Fin n → Box) (w : Witness n) :
    Decidable (Accept m d A B z w) := by
  unfold Accept
  infer_instance

theorem correct {z : Fin n → Box} {w : Witness n} {x : Fin n → ℝ}
    (h : Accept m d A B z w) (hx : ∀ i, (z i).Has (x i)) (hne : Nonconstant x)
    {p : ℝ × ℝ} (hp : p ∈ domain ∧ IsMaxOn (logLik (loss A B) x) domain p) :
    w.c.Has p.1 ∧ w.k.Has p.2⁻¹ := by
  obtain ⟨ha, hb, hc, hk, hu, l, r, b, t, hl, hr, hbot, htop⟩ := h
  have pt (q : ℚ) : (pointBox q).Has q := ⟨le_rfl, le_rfl⟩
  exact bracket (Rat.cast_pos.mpr ha) (Rat.cast_pos.mpr hb) hne
    (Rat.cast_le.mpr hc) (Rat.cast_pos.mpr hk) (Rat.cast_le.mpr hu)
    (fun _ f ↦ (Rat.cast_nonneg.mpr hl).trans (bounds ha hb l hx (pt _) f).1.1)
    (fun _ f ↦ (bounds ha hb r hx (pt _) f).1.2.trans (Rat.cast_nonpos.mpr hr))
    (fun _ f ↦ (bounds ha hb b hx f (pt _)).2.2.trans (Rat.cast_nonpos.mpr hbot))
    (fun _ f ↦ (Rat.cast_nonneg.mpr htop).trans (bounds ha hb t hx f (pt _)).2.1) hp

open Generic.Binary64

/-- For a log-scale location and reciprocal shape spread, check both
coordinates after transforming back. -/
theorem words {z : Fin n → Box} {w : Witness n} {x : Fin n → ℝ}
    (h : Accept m d A B z w) (hx : ∀ i, (z i).Has (x i)) (hne : Nonconstant x)
    {p : ℝ × ℝ} (hp : p ∈ domain ∧ IsMaxOn (logLik (loss A B) x) domain p)
    {s : Box} {u v : ℕ} (hs : PowerCheck m d 1 w.c s)
    (hu : finite u) (hv : finite v) (fu : Fits s u) (fv : Fits w.k v) :
    rounds (Real.exp p.1) u ∧ rounds p.2⁻¹ v := by
  obtain ⟨hc, hk⟩ := correct h hx hne hp
  have he := power_correct (by norm_num : (0 : ℚ) < 1) hc hs
  rw [Rat.cast_one, one_mul] at he
  exact ⟨fits_correct hu fu he, fits_correct hv fv hk⟩

end UnivariateML.AsymmetricLogistic.Check
