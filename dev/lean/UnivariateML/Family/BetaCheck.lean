module

public import UnivariateML.Family.BetaRectangle
public import UnivariateML.Family.GammaCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Binary64 beta witnesses

The lower and upper corners share the same sample log bounds. Each held
word specifies the exact singleton used for that coordinate.

## Deviations

Only finite nearest-even outputs are certified. The search for corners
and the choice of log boxes are external.
-/

@[expose] public section
namespace UnivariateML.Beta.Check
open Set Real Generic.Binary64 Generic.RationalExp Logistic.Bounds
open Logistic.Check (Fits fits_correct)
open Weibull.Check (rational cast_rational)
open Gamma.Check (average average_has plus plus_has)

structure Corner where
  a : ℚ
  b : ℚ
  za : Box
  zb : Box
  zs : Box

structure Witness (n : ℕ) where
  x : Fin n → Box
  y : Fin n → Box
  lo : Corner
  hi : Corner

variable {n m d k i j : ℕ} {xs : Fin n → ℕ} {w : Witness n}

abbrev Valid (m d k : ℕ) (p : Corner) :=
  0 < p.a ∧ 0 < p.b ∧ LogCheck m d (p.a + k) p.za ∧
    LogCheck m d (p.b + k) p.zb ∧ LogCheck m d (p.a + p.b + k) p.zs

def test (k : ℕ) (u : Box) (a b : ℚ) (z s : Box) :=
  plus (diff (Gamma.Bounds.enclosure (a + b) k s) (Gamma.Bounds.enclosure a k z)) u

abbrev Free (l h : ℚ) (lo hi : Box) :=
  0 < lo.lo ∧ hi.hi < 0 ∧ l ≤ h

abbrev Held (l h : ℚ) (i : ℕ) := l = rational i ∧ h = rational i

def Checked (first second : Bool) (m d k : ℕ) (w : Witness n) (i j : ℕ) :=
  0 < n ∧ finite i ∧ finite j ∧ Fits ⟨w.lo.a, w.hi.a⟩ i ∧ Fits ⟨w.lo.b, w.hi.b⟩ j ∧
  Valid m d k w.lo ∧ Valid m d k w.hi ∧
  (if first then Held w.lo.a w.hi.a i else Free w.lo.a w.hi.a
    (test k (average w.x) w.lo.a w.lo.b w.lo.za w.lo.zs)
    (test k (average w.x) w.hi.a w.hi.b w.hi.za w.hi.zs)) ∧
  (if second then Held w.lo.b w.hi.b j else Free w.lo.b w.hi.b
    (test k (average w.y) w.lo.b w.lo.a w.lo.zb w.lo.zs)
    (test k (average w.y) w.hi.b w.hi.a w.hi.zb w.hi.zs))

instance (f g : Bool) (m d k : ℕ) (w : Witness n) (i j : ℕ) :
    Decidable (Checked f g m d k w i j) := by
  unfold Checked finite Valid Held Free
  infer_instance

def Accept (first second : Bool) (m d k : ℕ) (xs : Fin n → ℕ) (w : Witness n) (i j : ℕ) :=
  ((first || second) = true ∨ ∃ r s, rational (xs r) ≠ rational (xs s)) ∧
  (∀ r, finite (xs r) ∧ 0 < rational (xs r) ∧ rational (xs r) < 1 ∧
    LogCheck m d (rational (xs r)) (w.x r) ∧ LogCheck m d (1 - rational (xs r)) (w.y r)) ∧
  Checked first second m d k w i j

instance (f g : Bool) (m d k : ℕ) (xs : Fin n → ℕ) (w : Witness n) (i j : ℕ) :
    Decidable (Accept f g m d k xs w i j) := by
  unfold Accept finite
  infer_instance

private theorem test_has {a b : ℚ} {u z s : Box} {t : ℝ}
    (hu : u.Has t) (ha : 0 < a) (hb : 0 < b)
    (hz : LogCheck m d (a + k) z) (hs : LogCheck m d (a + b + k) s) :
    (test k u a b z s).Has (score t a b) := by
  have h := Gamma.Bounds.enclosure_correct (add_pos ha hb) hs
  rw [Rat.cast_add] at h
  exact plus_has (diff_has h (Gamma.Bounds.enclosure_correct ha hz)) hu

variable {f g : Bool}

private theorem axis {l h v w : ℚ} {u a : ℝ} {lo hi : Box}
    (hl : lo.Has (score u l v)) (hh : hi.Has (score u h w))
    (ok : if f then Held l h i else Free l h lo hi) (fix : f → a = decode i) :
    (l : ℝ) ≤ h ∧ Axis u l h v w a ∧ (f → clip l h a = a) := by
  split at ok
  · rename_i he
    rw [ok.1, ok.2, cast_rational, fix he]
    exact ⟨le_rfl, Or.inl ⟨le_rfl, le_rfl⟩, by simp [clip]⟩
  · rename_i he
    exact ⟨Rat.cast_le.mpr ok.2.2, Or.inr ⟨(Rat.cast_pos.mpr ok.1).trans_le hl.1,
      hh.2.trans_lt (Rat.cast_lt_zero.mpr ok.2.1)⟩, fun hf ↦ (he hf).elim⟩

/-- Real log enclosures shared by raw and transformed beta samples. -/
def Evidence (x : Fin n → ℝ) (w : Witness n) :=
  (∀ r, x r ∈ Ioo (0 : ℝ) 1) ∧ (∀ r, (w.x r).Has (log (x r))) ∧
    ∀ r, (w.y r).Has (log (1 - x r))

variable {x : Fin n → ℝ}

private theorem Checked.correct (h : Checked f g m d k w i j) (ev : Evidence x w) {a b : ℝ}
    (hp : (a, b) ∈ domain) (fa : f → a = decode i) (fb : g → b = decode j)
    (hm : ∀ c e, (c, e) ∈ domain → (f → c = a) → (g → e = b) →
      logLik x (c, e) ≤ logLik x (a, b)) :
    rounds a i ∧ rounds b j := by
  obtain ⟨hn, fi, fj, ri, rj, L, H, A, B⟩ := id h
  have ux := average_has ev.2.1
  have uy := average_has ev.2.2
  obtain ⟨la, sa, ea⟩ := axis
    (test_has ux L.1 L.2.1 L.2.2.1 L.2.2.2.2)
    (test_has ux H.1 H.2.1 H.2.2.1 H.2.2.2.2) A fa
  obtain ⟨lb, sb, eb⟩ := axis
    (test_has uy L.2.1 L.1 L.2.2.2.1 (by rw [add_comm w.lo.b]; exact L.2.2.2.2))
    (test_has uy H.2.1 H.1 H.2.2.2.1 (by rw [add_comm w.hi.b]; exact H.2.2.2.2)) B fb
  have pa := Rat.cast_pos (K := ℝ) |>.mpr L.1
  have pb := Rat.cast_pos (K := ℝ) |>.mpr L.2.1
  obtain ⟨ra, rb⟩ := rectangle hn pa pb la lb hp sa sb
    (hm _ _ ⟨pa.trans_le (le_max_left ..), pb.trans_le (le_max_left ..)⟩ ea eb)
  exact ⟨fits_correct fi ri ra, fits_correct fj rj rb⟩

theorem Checked.joint (h : Checked false false m d k w i j) (ev : Evidence x w)
    (hne : ∃ r s, x r ≠ x s) :
    ∃ p : ℝ × ℝ, rounds p.1 i ∧ rounds p.2 j ∧ ∀ q,
      q ∈ domain ∧ IsMaxOn (logLik x) domain q ↔ q = p := by
  obtain ⟨⟨a, b⟩, ⟨hp, hm⟩, hu⟩ := jointMLE h.1 ev.1 hne
  have t := h.correct ev hp (by simp) (by simp) (fun _ _ he _ _ ↦ hm he)
  exact ⟨(a, b), t.1, t.2, fun q ↦ ⟨hu q, by rintro rfl; exact ⟨hp, hm⟩⟩⟩

theorem Checked.heldFirst (h : Checked true false m d k w i j) (ev : Evidence x w) :
    0 < decode i ∧ ∃ b, rounds b j ∧ ∀ z, z ∈ Ioi 0 ∧
      IsMaxOn (fun t ↦ logLik x (decode i, t)) (Ioi 0) z ↔ z = b := by
  obtain ⟨_, _, _, _, _, L, _, A, _⟩ := id h
  simp only [ite_true] at A
  have pa : 0 < decode i := by rw [← cast_rational, ← A.1]; exact Rat.cast_pos.mpr L.1
  obtain ⟨b, ⟨pb, hm⟩, hu⟩ := Beta.heldFirst h.1 ev.1 pa
  have t := h.correct ev (a := decode i) (b := b) ⟨pa, pb⟩ (by simp) (by simp)
    (by intro c e he hc _; rw [hc rfl]; exact hm he.2)
  exact ⟨pa, b, t.2, fun z ↦ ⟨hu z, by rintro rfl; exact ⟨pb, hm⟩⟩⟩

theorem Checked.heldSecond (h : Checked false true m d k w i j) (ev : Evidence x w) :
    0 < decode j ∧ ∃ a, rounds a i ∧ ∀ z, z ∈ Ioi 0 ∧
      IsMaxOn (fun t ↦ logLik x (t, decode j)) (Ioi 0) z ↔ z = a := by
  obtain ⟨_, _, _, _, _, L, _, _, B⟩ := id h
  simp only [ite_true] at B
  have pb : 0 < decode j := by rw [← cast_rational, ← B.1]; exact Rat.cast_pos.mpr L.2.1
  obtain ⟨a, ⟨pa, hm⟩, hu⟩ := Beta.heldSecond h.1 ev.1 pb
  have t := h.correct ev (a := a) (b := decode j) ⟨pa, pb⟩ (by simp) (by simp)
    (by intro c e he _ hh; rw [hh rfl]; exact hm he.1)
  exact ⟨pb, a, t.1, fun z ↦ ⟨hu z, by rintro rfl; exact ⟨pa, hm⟩⟩⟩

private theorem Accept.evidence (h : Accept f g m d k xs w i j) :
    Evidence (decode ∘ xs) w := by
  have data := h.2.1
  refine ⟨fun r ↦ ?_, fun r ↦ ?_, fun r ↦ ?_⟩
  · rw [Function.comp_apply, ← cast_rational]
    exact ⟨Rat.cast_pos.mpr (data r).2.1, by exact_mod_cast (data r).2.2.1⟩
  · rw [Function.comp_apply, ← cast_rational]
    exact log_correct (data r).2.1 (data r).2.2.2.1
  · have t := log_correct (sub_pos.mpr (data r).2.2.1) (data r).2.2.2.2
    simpa [cast_rational] using t

theorem Accept.joint (h : Accept false false m d k xs w i j) :
    ∃ p : ℝ × ℝ, rounds p.1 i ∧ rounds p.2 j ∧ ∀ q,
      q ∈ domain ∧ IsMaxOn (logLik (decode ∘ xs)) domain q ↔ q = p := by
  obtain ⟨r, s, ne⟩ := h.1.resolve_left (by decide)
  exact h.2.2.joint h.evidence
    ⟨r, s, by simpa [← cast_rational] using ne⟩

theorem Accept.heldFirst (h : Accept true false m d k xs w i j) :
    0 < decode i ∧ ∃ b, rounds b j ∧ ∀ z, z ∈ Ioi 0 ∧
      IsMaxOn (fun t ↦ logLik (decode ∘ xs) (decode i, t)) (Ioi 0) z ↔ z = b := by
  exact h.2.2.heldFirst h.evidence

theorem Accept.heldSecond (h : Accept false true m d k xs w i j) :
    0 < decode j ∧ ∃ a, rounds a i ∧ ∀ z, z ∈ Ioi 0 ∧
      IsMaxOn (fun t ↦ logLik (decode ∘ xs) (t, decode j)) (Ioi 0) z ↔ z = a := by
  exact h.2.2.heldSecond h.evidence

def Constant (xs : Fin n → ℕ) :=
  0 < n ∧ ∀ r, finite (xs r) ∧ 0 < rational (xs r) ∧ rational (xs r) < 1 ∧
    ∀ s, xs s = xs r

instance (xs : Fin n → ℕ) : Decidable (Constant xs) := by
  unfold Constant finite
  infer_instance

theorem Constant.unbounded (h : Constant xs) :
    ∃ c ∈ Ioo (0 : ℝ) 1, Filter.Tendsto
      (fun t ↦ logLik (decode ∘ xs) (t * c, t * (1 - c))) Filter.atTop Filter.atTop := by
  let r : Fin n := ⟨0, h.1⟩
  obtain ⟨_, lo, hi, eq⟩ := h.2 r
  have hc : decode (xs r) ∈ Ioo (0 : ℝ) 1 := by
    rw [← cast_rational]
    exact ⟨Rat.cast_pos.mpr lo, by exact_mod_cast hi⟩
  refine ⟨_, hc, ?_⟩
  rw [show decode ∘ xs = fun _ ↦ decode (xs r) by funext s; exact congrArg decode (eq s)]
  exact constant_unbounded h.1 hc

end UnivariateML.Beta.Check
