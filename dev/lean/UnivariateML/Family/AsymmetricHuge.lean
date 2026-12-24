module

public import UnivariateML.Family.AsymmetricBalanced
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Rectangles around the response zero for two enormous shapes

Shift the location by log(B/A) divided by the power. Exponentials
of the new residuals are near one. Restore the factor B/A exactly
before applying the original response map. The spread score changes
by a multiple of the location score and so has the same joint zeros.

## Deviations
The certificate requires a finite power and proves a scale word or boundary.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic.Huge

open Real Generic.RationalExp Generic.Binary64 Logistic.Bounds Logistic.Check Public
open LocationScale.Score Set
open Weibull.Check (rational cast_rational)

variable {n : ℕ} {A B : ℚ}

-- The shifted rectangle also covers intermediate shapes, where the
-- residuals can be much larger than in the equal-shape limit.
def powers (z : Fin n → Box) (c k : Box) (i : Fin n) : Box :=
  let t := product k (diff (z i) c)
  ⟨(bounds 1 10 t.lo).lo, (bounds 1 10 t.hi).hi⟩

def face (A B : ℚ) (z : Fin n → Box) (c k : Box) (i : Fin n) :=
  product (pointBox (B/A)) (powers z c k i)

def Valid (A B : ℚ) (z : Fin n → Box) (c k : Box) :=
  Logistic.Bounds.Valid 1 10 z c k (powers z c k) ∧
    ∀ i, 0 < (face A B z c k i).lo

instance (A B : ℚ) (z : Fin n → Box) (c k : Box) : Decidable (Valid A B z c k) := by
  unfold Valid
  infer_instance

noncomputable def response (A B : ℚ) (t : ℝ) := psi A B (t + log ((B : ℝ)/A))

private theorem pt (q : ℚ) : (pointBox q).Has q := ⟨le_rfl, le_rfl⟩

private theorem enclose {z : Fin n → Box} {x : Fin n → ℝ} {c k : Box} {t s : ℝ}
    (ha : 0 < A) (hb : 0 < B) (hz : ∀ i, (z i).Has (x i))
    (h : Valid A B z c k) (hc : c.Has t) (hk : k.Has s) :
    (Check.center A B (face A B z c k)).Has (loc (response A B) x t s) ∧
    (Check.width A B z c k (face A B z c k)).Has (spread (response A B) x t s) := by
  have each (i : Fin n) : (Check.resp A B (face A B z c k i)).Has
      (response A B (s * (x i - t))) := by
    apply Check.resp_has ha hb (h.2 i)
    have he := power_correct (by norm_num : (0 : ℚ) < 1)
      (product_has hk (diff_has (hz i) hc)) (h.1.2 i).2
    have pos : 0 < (B : ℝ)/A := div_pos (Rat.cast_pos.mpr hb) (Rat.cast_pos.mpr ha)
    rw [exp_add, exp_log pos, mul_comm]
    simpa only [face, Rat.cast_div, Rat.cast_one, one_mul] using product_has (pt (B/A)) he
  exact ⟨total_has each, total_has fun i ↦
    diff_has (product_has (diff_has (hz i) hc) (each i)) (inverse_has h.1.1 hk)⟩

private theorem localize {psi : ℝ → ℝ} {x : Fin n → ℝ} {l u a b : ℝ}
    (hm : StrictMono psi) (hcont : Continuous psi) (hn : 0 < n)
    (hc : l ≤ u)
    (ha : 0 < a) (hk : a ≤ b)
    (hl : ∀ k ∈ Icc a b, 0 ≤ loc psi x l k) (hu : ∀ k ∈ Icc a b, loc psi x u k ≤ 0)
    (hlo : ∀ c ∈ Icc l u, spread psi x c a ≤ 0) (hhi : ∀ c ∈ Icc l u, 0 ≤ spread psi x c b)
    {y r : ℝ} (hpos : 0 < r) (hc0 : loc psi x y r = 0) (hs0 : spread psi x y r = 0) :
    y ∈ Icc l u ∧ r ∈ Icc a b := by
  have ha' := left_mem_Icc.mpr hk
  have hb' := right_mem_Icc.mpr hk
  have hprec : r ∈ Icc a b := by
    constructor
    · obtain ⟨t, ht, hz⟩ := loc_zero hcont hc (hl a ha') (hu a ha')
      exact le_of_not_gt fun h ↦ (spread_lt hm hn hpos h hc0 hz).not_ge
        ((hlo t ht).trans hs0.ge)
    · obtain ⟨t, ht, hz⟩ := loc_zero hcont hc (hl b hb') (hu b hb')
      exact le_of_not_gt fun h ↦ (spread_lt hm hn (ha.trans_le hk) h hz hc0).not_ge
        (hs0.le.trans (hhi t ht))
  have hanti := loc_strict (x := x) hm hn hpos
  exact ⟨⟨le_of_not_gt fun h ↦ (hanti h).not_ge (hc0.le.trans (hl _ hprec)),
    le_of_not_gt fun h ↦ (hanti h).not_ge ((hu _ hprec).trans hc0.ge)⟩, hprec⟩

private theorem shifted {x : Fin n → ℝ} {c k : ℝ} (hk : 0 < k)
    (hl : loc (psi A B) x c k = 0) (hs : spread (psi A B) x c k = 0) :
    let y := c + log ((B : ℝ)/A) / k
    loc (response A B) x y k = 0 ∧ spread (response A B) x y k = 0 := by
  let r := log ((B : ℝ)/A) / k
  have eq (i : Fin n) : response A B (k * (x i - (c+r))) = psi A B (k * (x i - c)) := by
    unfold response r
    congr 1
    field_simp
    ring
  change loc _ _ (c+r) _ = 0 ∧ spread _ _ (c+r) _ = 0
  constructor
  · unfold loc
    simp only [eq]
    exact hl
  · unfold loc at hl
    unfold spread at hs ⊢
    simp only [eq]
    have aux (i : Fin n) (w : ℝ) :
        (x i - (c+r))*w - k⁻¹ = ((x i - c)*w - k⁻¹) - r*w := by ring
    simp_rw [aux]
    rw [Finset.sum_sub_distrib, hs, ← Finset.mul_sum, hl, mul_zero, sub_zero]

def Rect (A B : ℚ) (z : Fin n → Box) (c k : Box) :=
  0 < A ∧ 0 < B ∧ c.lo ≤ c.hi ∧ 0 < k.lo ∧ k.lo ≤ k.hi ∧
  Valid A B z (pointBox c.lo) k ∧ Valid A B z (pointBox c.hi) k ∧
  Valid A B z c (pointBox k.lo) ∧ Valid A B z c (pointBox k.hi) ∧
  0 ≤ (Check.center A B (face A B z (pointBox c.lo) k)).lo ∧
  (Check.center A B (face A B z (pointBox c.hi) k)).hi ≤ 0 ∧
  (Check.width A B z c (pointBox k.lo) (face A B z c (pointBox k.lo))).hi ≤ 0 ∧
  0 ≤ (Check.width A B z c (pointBox k.hi) (face A B z c (pointBox k.hi))).lo

instance (A B : ℚ) (z : Fin n → Box) (c k : Box) : Decidable (Rect A B z c k) := by
  unfold Rect
  infer_instance

private theorem rectangle {z : Fin n → Box} {x : Fin n → ℝ} {c k : Box} {t s : ℝ}
    (hn : 0 < n) (hz : ∀ i, (z i).Has (x i)) (h : Rect A B z c k) (hs : 0 < s)
    (hl : loc (psi A B) x t s = 0) (hw : spread (psi A B) x t s = 0) :
    c.Has (t + log ((B : ℝ)/A) / s) ∧ k.Has s := by
  obtain ⟨ha, hb, co, kp, ko, l, r, b, u, ll, rr, bb, uu⟩ := h
  have mono : StrictMono (response A B) := fun _ _ h ↦
    psi_strict (Rat.cast_pos.mpr ha) (Rat.cast_pos.mpr hb) (add_lt_add_left h _)
  have cont : Continuous (response A B) :=
    (psi_continuous A B).comp (continuous_id.add continuous_const)
  obtain ⟨lc, sc⟩ := shifted hs hl hw
  exact localize mono cont hn (Rat.cast_le.mpr co) (Rat.cast_pos.mpr kp) (Rat.cast_le.mpr ko)
    (fun _ f ↦ (Rat.cast_nonneg.mpr ll).trans (enclose ha hb hz l (pt _) f).1.1)
    (fun _ f ↦ (enclose ha hb hz r (pt _) f).1.2.trans (Rat.cast_nonpos.mpr rr))
    (fun _ f ↦ (enclose ha hb hz b f (pt _)).2.2.trans (Rat.cast_nonpos.mpr bb))
    (fun _ f ↦ (Rat.cast_nonneg.mpr uu).trans (enclose ha hb hz u f (pt _)).2.1)
    hs lc sc

def original (c k d : Box) := diff c (product d (inverse k))

def Accept (f : Model) (xs : Fin n → ℕ) (z : Fin n → Box)
    (c k d : Box) (a : ℕ) (out : Pair.Levels.Scale) :=
  (∀ i, finite (xs i)) ∧ (∃ i j, rational (xs i) ≠ rational (xs j)) ∧
  (∀ i, 0 < rational (xs i) - f.threshold ∧
    LogCheck 16 48 (rational (xs i) - f.threshold) (z i)) ∧
  Rect f.upper f.lower z c k ∧ finite a ∧ Fits k a ∧
  DirectLog 6 48 2 logTwoBox ∧ LogCheck 16 48 (f.lower / f.upper) d ∧
  Pair.Levels.Scale.Check (original c k d) out

instance (f : Model) (xs : Fin n → ℕ) (z : Fin n → Box)
    (c k d : Box) (a : ℕ) (out : Pair.Levels.Scale) : Decidable (Accept f xs z c k d a out) := by
  unfold Accept finite
  infer_instance

theorem certified {f : Model} {xs : Fin n → ℕ} {z : Fin n → Box}
    {c k d : Box} {a : ℕ} {out : Pair.Levels.Scale} (h : Accept f xs z c k d a out) :
    (∀ i, finite (xs i)) ∧
    ∃ p ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive p ∧
      (∀ q ∈ positive, IsMaxOn (likelihood f (decode ∘ xs)) positive q → q = p) ∧
      rounds p.1 a ∧ Pair.Levels.Scale.Result p.2 out := by
  obtain ⟨hfin, ⟨i, j, hij⟩, hz, hw, ha, fa, hl, hd, test⟩ := h
  have hx (i : Fin n) : f.threshold < (decode ∘ xs) i := by
    rw [Function.comp_apply, ← cast_rational]
    exact Rat.cast_lt.mpr (sub_pos.mp (hz i).1)
  have hne : LocationScale.Nonconstant (decode ∘ xs) := by
    refine ⟨i, j, ?_⟩
    rw [Function.comp_apply, Function.comp_apply, ← cast_rational, ← cast_rational]
    exact_mod_cast hij
  have hy (i : Fin n) : (z i).Has (logs f (decode ∘ xs) i) := by
    unfold logs
    simpa only [Rat.cast_sub, cast_rational, Function.comp_apply] using
      log_correct (hz i).1 (hz i).2
  obtain ⟨p, hp, hm, hu, ht⟩ := maximum hx hne hw.1 hw.2.1
  obtain ⟨lc, sc⟩ := scores (loss_deriv _ _) ht
  simp only [transform, inv_inv] at lc sc
  obtain ⟨hc, hk⟩ := rectangle (Nat.zero_lt_of_lt i.isLt) hy hw hp.1 lc sc
  have shift := log_correct (div_pos hw.2.1 hw.1) hd
  have recover : (original c k d).Has (log p.2) := by
    simpa only [original, Rat.cast_div, ← div_eq_mul_inv, add_sub_cancel_right] using
      diff_has hc (product_has shift (inverse_has hw.2.2.2.1 hk))
  refine ⟨hfin, p, hp, hm, hu, fits_correct ha fa hk, ?_⟩
  cases out with
  | word s e b =>
    obtain ⟨hs, fb, fs⟩ := test
    exact fits_correct fb fs (restored hp.2 recover hl hs)
  | limit high => exact Pair.scale_limit (high := high) hp.2 recover hl test

end UnivariateML.AsymmetricLogistic.Huge
