module

public import UnivariateML.Family.GammaProfiles
public import UnivariateML.Family.DigammaBounds
public import UnivariateML.Family.LogisticCheck
public import UnivariateML.Generic.Binary64Search
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Rounding certificates for four gamma fits

Use a common positive shape interval for both coordinates. For a large
shape, bound log minus digamma directly to avoid cancellation.

## Deviations

The infinity sentinel certifies absence of a finite rounding for a free
coordinate. Held words must be finite. The shifted approximation
and all logarithm witnesses may be refined independently.
-/

@[expose] public section
namespace UnivariateML.Gamma.Check
open Set Real Generic.Binary64 Generic.RationalExp Logistic.Bounds
open Logistic.Check (pointBox Fits fits_correct)
open Weibull.Check (rational cast_rational)

structure Probe where
  t : ℚ
  shifts : ℕ
  logT : Box
  logShift : Box

structure Witness (n : ℕ) where
  ys : Fin n → Box
  zs : Fin n → Box
  center : Box
  left : Probe
  right : Probe

variable {m d n a b : ℕ} {p : Probe} {v z : Box} {u : ℝ}

def LogBox (m d : ℕ) (v z : Box) :=
  0 < v.lo ∧ LogCheck m d v.lo z ∧ LogCheck m d v.hi z

instance (m d : ℕ) (v z : Box) : Decidable (LogBox m d v z) := by
  unfold LogBox
  infer_instance

private theorem LogBox.correct (h : LogBox m d v z) (hv : v.Has u) :
    z.Has (log u) := by
  have hp : 0 < (v.lo : ℝ) := Rat.cast_pos.mpr h.1
  have hu := hp.trans_le hv.1
  have hh : 0 < v.hi := Rat.cast_pos.mp (hu.trans_le hv.2)
  exact ⟨(log_correct h.1 h.2.1).1.trans (log_le_log hp hv.1),
    (log_le_log hu hv.2).trans (log_correct hh h.2.2).2⟩

private theorem point (q : ℚ) : (pointBox q).Has q := ⟨le_rfl, le_rfl⟩

def average (y : Fin n → Box) := product (total y) (pointBox (n : ℚ)⁻¹)

private theorem average_has {y : Fin n → ℝ} {w : Fin n → Box}
    (hw : ∀ i, (w i).Has (y i)) : (average w).Has (avg y) := by
  rw [avg, div_eq_mul_inv]
  apply product_has (total_has hw)
  simpa using point (n : ℚ)⁻¹

def Probe.Valid (m d : ℕ) (p : Probe) :=
  0 < p.t ∧ LogCheck m d (p.t + p.shifts) p.logShift

def Probe.GapValid (m d : ℕ) (p : Probe) :=
  0 < p.t ∧ (p.shifts = 0 ∨ (Probe.Valid m d p ∧ LogCheck m d p.t p.logT))

instance (m d : ℕ) (p : Probe) : Decidable (Probe.Valid m d p) := by
  unfold Probe.Valid
  infer_instance

instance (m d : ℕ) (p : Probe) : Decidable (Probe.GapValid m d p) := by
  unfold Probe.GapValid
  infer_instance

def Probe.psi (p : Probe) := Bounds.enclosure p.t p.shifts p.logShift

def Probe.gap (p : Probe) :=
  if p.shifts = 0 then (⟨Bounds.lower p.t⁻¹, Bounds.upper p.t⁻¹⟩ : Box)
  else diff p.logT p.psi

private theorem Probe.Valid.correct (h : Probe.Valid m d p) : p.psi.Has (digamma p.t) :=
  Bounds.enclosure_correct h.1 h.2

private theorem Probe.GapValid.correct (h : Probe.GapValid m d p) :
    p.gap.Has (scoreGap p.t) := by
  unfold Probe.gap
  split
  · have H := Bounds.gap_bounds (Rat.cast_pos.mpr h.1)
    simp only [Box.Has, mem_Icc, Bounds.lower, Bounds.upper]
    push_cast
    exact H
  · rename_i ne
    obtain ⟨hp, hl⟩ := h.2.resolve_left ne
    exact diff_has (log_correct h.1 hl) hp.correct

open Profiles (Family Mode y score second Support)
variable {xs : Fin n → ℕ} {w : Witness n} {f : Family} {mode : Mode}

def obs (f : Family) (xs : Fin n → ℕ) (w : Witness n) (i : Fin n) :=
  match f with
  | .gamma => pointBox (rational (xs i))
  | .invgamma => pointBox (rational (xs i))⁻¹
  | .lgamma => w.ys i
  | .naka => pointBox (rational (xs i) ^ 2)

def Data (f : Family) (m d : ℕ) (xs : Fin n → ℕ) (w : Witness n) :=
  0 < n ∧ 0 < (average (obs f xs w)).lo ∧
    ∀ i, finite (xs i) ∧ 0 < rational (xs i) ∧
      (f = .lgamma → 1 < rational (xs i) ∧ LogCheck m d (rational (xs i)) (w.ys i))

instance (f : Family) (m d : ℕ) (xs : Fin n → ℕ) (w : Witness n) :
    Decidable (Data f m d xs w) := by
  unfold Data finite
  infer_instance

private theorem Data.support (h : Data f m d xs w) : Support f (decode ∘ xs) := by
  intro i
  rw [Function.comp_apply, ← cast_rational]
  split
  · rename_i hf
    exact_mod_cast ((h.2.2 i).2.2 hf).1
  · exact Rat.cast_pos.mpr (h.2.2 i).2.1

private theorem Data.obs_has (h : Data f m d xs w) (i : Fin n) :
    (obs f xs w i).Has (y f (decode ∘ xs) i) := by
  obtain ⟨_, hp, hl⟩ := h.2.2 i
  cases f
  · simpa [obs, y, cast_rational] using point (rational (xs i))
  · simpa [obs, y, cast_rational] using point (rational (xs i))⁻¹
  · simpa [obs, y, cast_rational] using log_correct hp (hl rfl).2
  · have H := point (rational (xs i) ^ 2)
    rw [Rat.cast_pow, cast_rational] at H
    exact H

def plus (x y : Box) : Box := ⟨x.lo + y.lo, x.hi + y.hi⟩

private theorem plus_has {x y : Box} {r s : ℝ} (hx : x.Has r) (hy : y.Has s) :
    (plus x y).Has (r + s) := by
  unfold Box.Has plus
  push_cast
  exact ⟨add_le_add hx.1 hy.1, add_le_add hx.2 hy.2⟩

def other (f : Family) (c k : Box) :=
  match f with
  | .gamma => product c (inverse k)
  | .invgamma | .lgamma => product k (inverse c)
  | .naka => c

def test (f : Family) (mode : Mode) (c L B : Box) (b : ℕ) (p : Probe) :=
  match mode with
  | .joint => diff p.gap (diff B L)
  | .heldShape => pointBox 0
  | .heldOther =>
    match f with
    | .gamma => diff (diff L B) p.psi
    | .invgamma | .lgamma => diff (plus L B) p.psi
    | .naka => diff p.gap (diff (plus (diff B L)
        (product c (pointBox (rational b)⁻¹))) (pointBox 1))

def Ready (f : Family) (mode : Mode) (m d : ℕ) (p : Probe) :=
  if mode = .joint ∨ f = .naka then Probe.GapValid m d p else Probe.Valid m d p

instance (f : Family) (mode : Mode) (m d : ℕ) (p : Probe) :
    Decidable (Ready f mode m d p) := by
  unfold Ready
  infer_instance

def span (w : Witness n) : Box := ⟨w.left.t, w.right.t⟩

def WordCheck (v : Box) (b : ℕ) :=
  if b = stop then (cut (stop - 1) : ℚ) * (2 ^ 1075 : ℚ)⁻¹ ≤ v.lo
  else finite b ∧ Fits v b

instance (v : Box) (b : ℕ) : Decidable (WordCheck v b) := by
  unfold WordCheck finite
  infer_instance

def WordResult (t : ℝ) (b : ℕ) :=
  if b = stop then ∀ j, ¬ rounds t j else rounds t b

private theorem WordCheck.correct (h : WordCheck v b) (hv : v.Has u) :
    WordResult u b := by
  unfold WordResult
  unfold WordCheck at h
  split <;> rename_i hb
  · rw [ite_eq_left hb] at h
    apply Search.no_rounds_of_overflow
    have le := Rat.cast_le (K := ℝ) |>.mpr h
    push_cast at le
    exact le.trans (hv.1.trans (le_abs_self _))
  · rw [ite_eq_right hb] at h
    exact fits_correct h.1 h.2 hv

def Bracket (f : Family) (mode : Mode) (m d : ℕ) (xs : Fin n → ℕ) (w : Witness n)
    (a b : ℕ) :=
  (∀ i, LogBox m d (obs f xs w i) (w.zs i)) ∧
  LogBox m d (if mode = .joint then average (obs f xs w) else pointBox (rational b)) w.center ∧
  Ready f mode m d w.left ∧ Ready f mode m d w.right ∧
  0 < (test f mode (average (obs f xs w)) (average w.zs) w.center b w.left).lo ∧
  (test f mode (average (obs f xs w)) (average w.zs) w.center b w.right).hi < 0 ∧
  WordCheck (span w) a

instance (f : Family) (mode : Mode) (m d : ℕ) (xs : Fin n → ℕ) (w : Witness n)
    (a b : ℕ) : Decidable (Bracket f mode m d xs w a b) := by
  unfold Bracket
  infer_instance

def Accept (f : Family) (mode : Mode) (m d : ℕ) (xs : Fin n → ℕ) (w : Witness n)
    (a b : ℕ) :=
  Data f m d xs w ∧
  match mode with
  | .joint => Bracket f .joint m d xs w a b ∧
      WordCheck (other f (average (obs f xs w)) (span w)) b
  | .heldShape => finite a ∧ 0 < rational a ∧
      WordCheck (other f (average (obs f xs w)) (pointBox (rational a))) b
  | .heldOther => finite b ∧ 0 < rational b ∧ Bracket f .heldOther m d xs w a b

instance (f : Family) (mode : Mode) (m d : ℕ) (xs : Fin n → ℕ) (w : Witness n)
    (a b : ℕ) : Decidable (Accept f mode m d xs w a b) := by
  cases mode <;> unfold Accept finite <;> exact inferInstanceAs (Decidable (_ ∧ _))

private theorem other_has {c k : Box} {s t : ℝ} (hc : c.Has s) (hk : k.Has t)
    (pc : 0 < c.lo) (pk : 0 < k.lo) :
    (other f c k).Has (second f s t) := by
  cases f <;> simp only [other, second, div_eq_mul_inv]
  · exact product_has hc (inverse_has pk hk)
  · exact product_has hk (inverse_has pc hc)
  · exact product_has hk (inverse_has pc hc)
  · exact hc

private theorem Ready.pos (h : Ready f mode m d p) : 0 < p.t := by
  unfold Ready at h
  split at h <;> exact h.1

private theorem test_has {c L B : Box} {s l : ℝ} (hc : c.Has s) (hl : L.Has l)
    (hb : LogBox m d (if mode = .joint then c else pointBox (rational b)) B)
    (hp : Ready f mode m d p) :
    (test f mode c L B b p).Has (score f mode s l (decode b) p.t) := by
  have fixed : (pointBox (rational b)).Has (decode b) := by
    rw [← cast_rational]; exact point _
  cases mode with
  | joint =>
    have g : Probe.GapValid m d p := by simpa [Ready] using hp
    exact diff_has g.correct (diff_has (hb.correct hc) hl)
  | heldShape => simpa [test, score] using point 0
  | heldOther =>
    have H := hb.correct fixed
    cases f
    · have g : Probe.Valid m d p := by simpa [Ready] using hp
      exact diff_has (diff_has hl H) g.correct
    · have g : Probe.Valid m d p := by simpa [Ready] using hp
      exact diff_has (plus_has hl H) g.correct
    · have g : Probe.Valid m d p := by simpa [Ready] using hp
      exact diff_has (plus_has hl H) g.correct
    · have g : Probe.GapValid m d p := by simpa [Ready] using hp
      have hq : (pointBox (rational b)⁻¹).Has (decode b)⁻¹ := by
        simpa [cast_rational] using point (rational b)⁻¹
      have one : (pointBox 1).Has 1 := by simpa using point 1
      rw [test, score, div_eq_mul_inv]
      exact diff_has g.correct (diff_has (plus_has (diff_has H hl) (product_has hc hq)) one)

private theorem Bracket.signs (h : Bracket f mode m d xs w a b) (data : Data f m d xs w) :
    let x := y f (decode ∘ xs)
    0 < w.left.t ∧ 0 < w.right.t ∧
    0 < score f mode (avg x) (avgLog x) (decode b) w.left.t ∧
    score f mode (avg x) (avgLog x) (decode b) w.right.t < 0 := by
  obtain ⟨logs, center, left, right, lo, hi, _⟩ := h
  have hc := average_has data.obs_has
  have hl := average_has fun i ↦ (logs i).correct (data.obs_has i)
  exact ⟨left.pos, right.pos,
    (Rat.cast_pos.mpr lo).trans_le (test_has hc hl center left).1,
    (test_has hc hl center right).2.trans_lt (Rat.cast_lt_zero.mpr hi)⟩

private theorem Bracket.round (h : Bracket f mode m d xs w a b)
    {t : ℝ} (ht : t ∈ Ioo (w.left.t : ℝ) (w.right.t : ℝ)) : WordResult t a :=
  h.2.2.2.2.2.2.correct ⟨ht.1.le, ht.2.le⟩

theorem Accept.joint (h : Accept f .joint m d xs w a b) :
    ∃ p : ℝ × ℝ, WordResult p.1 a ∧ WordResult p.2 b ∧ ∀ q : ℝ × ℝ,
      q ∈ domain ∧ IsMaxOn (fun t : ℝ × ℝ ↦ Profiles.logLik f (decode ∘ xs) t.1 t.2)
        domain q ↔ q = p := by
  obtain ⟨data, br, fit⟩ := h
  obtain ⟨hl, hr, lo, hi⟩ := br.signs data
  obtain ⟨t, ht, best⟩ := Profiles.joint f data.1 data.support
    (Rat.cast_pos.mpr hl) (Rat.cast_pos.mpr hr) lo hi
  have hk : (span w).Has t := ⟨ht.1.le, ht.2.le⟩
  exact ⟨_, br.round ht, fit.correct
    (other_has (average_has data.obs_has) hk data.2.1 hl), best⟩

theorem Accept.heldShape (h : Accept f .heldShape m d xs w a b) :
    finite a ∧ 0 < decode a ∧ ∃ s, WordResult s b ∧ ∀ t,
      t ∈ Ioi 0 ∧ IsMaxOn (Profiles.logLik f (decode ∘ xs) (decode a)) (Ioi 0) t ↔ t = s := by
  obtain ⟨data, fa, pos, fit⟩ := h
  have ha : 0 < decode a := by rw [← cast_rational]; exact Rat.cast_pos.mpr pos
  have hk : (pointBox (rational a)).Has (decode a) := by
    rw [← cast_rational]; exact point _
  exact ⟨fa, ha, _, fit.correct (other_has (average_has data.obs_has) hk data.2.1 pos),
    Profiles.heldShape f data.1 data.support ha⟩

theorem Accept.heldOther (h : Accept f .heldOther m d xs w a b) :
    finite b ∧ 0 < decode b ∧ ∃ t, WordResult t a ∧ ∀ u, u ∈ Ioi 0 ∧
      IsMaxOn (fun s ↦ Profiles.logLik f (decode ∘ xs) s (decode b)) (Ioi 0) u ↔ u = t := by
  obtain ⟨data, fb, pos, br⟩ := h
  have hb : 0 < decode b := by rw [← cast_rational]; exact Rat.cast_pos.mpr pos
  obtain ⟨hl, hr, lo, hi⟩ := br.signs data
  obtain ⟨t, ht, best⟩ := Profiles.heldOther f data.1 data.support hb
    (Rat.cast_pos.mpr hl) (Rat.cast_pos.mpr hr) lo hi
  exact ⟨fb, hb, t, br.round ht, best⟩

end UnivariateML.Gamma.Check
