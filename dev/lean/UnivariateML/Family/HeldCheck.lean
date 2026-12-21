module

public import UnivariateML.Family.WeibullHeldUnique
public import UnivariateML.Family.LogisticHeldUnique
public import UnivariateML.Family.GumbelHeldUnique
public import UnivariateML.Family.HeldReflection
public import UnivariateML.Family.HeldScores
public import UnivariateML.Family.GumbelHeld
public import UnivariateML.Family.FrechetHeld
public import UnivariateML.Family.LogLogisticHeld
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Binary64 certificates for ten single-free-parameter fits

## Deviations
The checker requires strict signs at the candidate's public cuts.
The separate reflection test permits exact logistic location ties.
Rejection gives no classification. The native solver and witness
generator are outside the proof.
-/

@[expose] public section

namespace UnivariateML.Held

open Set Real Generic.Binary64 Generic.RationalExp Weibull.Check
open LocScaleInstances (logisticLoss)

variable {n m d : ℕ}

/-- Conditional likelihood on the public parameter axis. For Fréchet,
the sample supplied here is the exact excess above the held threshold. -/
def Best (f : Family) (center : Bool) (y : Fin n → ℝ) (h t : ℝ) : Prop :=
  let pos := Ioi (0 : ℝ)
  match f, center with
  | .weibull, true => t ∈ pos ∧ IsMaxOn (Weibull.logLik y h) pos t
  | .weibull, false => t ∈ pos ∧ IsMaxOn (fun r ↦ Weibull.logLik y r h) pos t
  | .frechet, true => t ∈ pos ∧ IsMaxOn (Weibull.Inverse.logLik y h) pos t
  | .frechet, false => t ∈ pos ∧ IsMaxOn (fun r ↦ Weibull.Inverse.logLik y r h) pos t
  | .gumbel, true => IsMaxOn (fun r ↦ Gumbel.logLik y r h) univ t
  | .gumbel, false => t ∈ pos ∧ IsMaxOn (Gumbel.logLik y h) pos t
  | .logistic, true => IsMaxOn (fun r ↦ LocationScale.logLik logisticLoss y (r, h)) univ t
  | .logistic, false =>
    t ∈ pos ∧ IsMaxOn (fun r ↦ LocationScale.logLik logisticLoss y (h, r)) pos t
  | .loglogistic, true => t ∈ pos ∧ IsMaxOn (fun r ↦ LogLogistic.logLik y (h, r)) pos t
  | .loglogistic, false => t ∈ pos ∧ IsMaxOn (fun r ↦ LogLogistic.logLik y (r, h)) pos t

def Side (f : Family) (center lower : Bool) (y : Fin n → ℝ) (h cut : ℝ) :=
  Sign f center lower y (if center then cut else h) (if center then h else cut)

variable {f : Family} {center : Bool} {y : Fin n → ℝ} {h l u : ℝ}

theorem localize (hn : 0 < n) (hy : f.logged = true → ∀ i, 0 < y i)
    (a : Side f center true y h l) (b : Side f center false y h u) :
    ∃ t, Best f center y h t ∧ t ∈ Ioo l u := by
  cases f <;> cases center
  · exact (Weibull.Held.precision hn (hy rfl) (a.1 rfl) a.2.1 b.2.1 a.2.2 b.2.2).exists
  · obtain ⟨t, ht, hs⟩ :=
      (Weibull.Held.center (l := log l) (u := log u) hn (hy rfl) a.2.1 a.2.2 b.2.2).exists
    exact ⟨t, ht, (log_lt_log_iff (a.1 rfl) ht.1).mp hs.1,
      (log_lt_log_iff ht.1 (b.1 rfl)).mp hs.2⟩
  · exact (Frechet.Held.precision hn (hy rfl) (a.1 rfl) a.2.1 b.2.1 a.2.2 b.2.2).exists
  · exact (Frechet.Held.center hn (hy rfl) a.2.1 (a.1 rfl) (b.1 rfl) b.2.2 a.2.2).exists
  · exact (Gumbel.Held.precision (x := y) (c := h) hn a.2.1 b.2.1 b.2.2 a.2.2).exists
  · exact (Gumbel.Held.center (x := y) (l := l) (u := u) hn a.2.1 b.2.2 a.2.2).exists
  · have hl : 0 < l := a.2.1
    have hu : 0 < u := b.2.1
    obtain ⟨k, ⟨hk, best⟩, hlo, hhi⟩ := (Logistic.Held.precision (x := y) (c := h)
      hn (inv_pos.mpr hu) (inv_pos.mpr hl) b.2.2 a.2.2).exists
    refine ⟨k⁻¹, ⟨inv_pos.mpr hk, ?_⟩, ?_, ?_⟩
    · intro s hs
      have H := best (show s⁻¹ ∈ Ioi (0 : ℝ) from inv_pos.mpr hs)
      change Logistic.objective y h s⁻¹ ≤ Logistic.objective y h k at H
      rw [Logistic.objective_eq, Logistic.objective_eq, inv_inv] at H
      exact H
    · simpa only [inv_inv] using (inv_lt_inv₀ (inv_pos.mpr hl) hk).mpr hhi
    · simpa only [inv_inv] using (inv_lt_inv₀ hk (inv_pos.mpr hu)).mpr hlo
  · have hh : 0 < h := a.2.1
    obtain ⟨t, ht, hc⟩ := (Logistic.Held.center (x := y) (l := l) (u := u)
      hn (inv_pos.mpr hh) a.2.2 b.2.2).exists
    simp only [Logistic.objective_eq, inv_inv] at ht
    exact ⟨t, ht, hc⟩
  · exact (LogLogistic.Held.precision hn (hy rfl) (a.1 rfl) a.2.1 b.2.1 a.2.2 b.2.2).exists
  · exact (LogLogistic.Held.center hn (hy rfl) a.2.1 (a.1 rfl) (b.1 rfl) a.2.2 b.2.2).exists


/-- Uniqueness ranges over the entire conditional domain, independently
of which maximizers lie inside the proposed cell. -/
theorem unique (hn : 0 < n) (hy : f.logged = true → ∀ i, 0 < y i)
    (a : Side f center true y h l) (b : Side f center false y h u) :
    ∃! t, Best f center y h t := by
  cases f <;> cases center
  · exact Weibull.Held.precision_unique hn (hy rfl) (a.1 rfl) b.2.1 b.2.2
  · exact Weibull.Held.center_unique hn (hy rfl) a.2.1
  · exact Frechet.Held.precision_unique hn (hy rfl) (a.1 rfl) b.2.1 b.2.2
  · exact Frechet.Held.center_unique hn (hy rfl) a.2.1
  · exact Gumbel.Held.precision_unique (x := y) (c := h) hn a.2.1 a.2.2
  · exact Gumbel.Held.center_unique (x := y) hn a.2.1
  · exact Logistic.Held.precision_unique (x := y) (c := h) hn a.2.1 a.2.2
  · exact Logistic.Held.center_unique (x := y) hn a.2.1
  · exact LogLogistic.Held.precision_unique hn (hy rfl) (a.1 rfl) b.2.1 b.2.2
  · exact LogLogistic.heldShape_unique hn (hy rfl) a.2.1

def sample (f : Family) (xs : Fin n → ℕ) (mu : ℕ) :=
  fun i ↦ if f = .frechet then rational (xs i) - rational mu else rational (xs i)

noncomputable def observations (f : Family) (xs : Fin n → ℕ) (mu : ℕ) :=
  fun i ↦ if f = .frechet then decode (xs i) - decode mu else decode (xs i)

private theorem sample_eq (f : Family) (xs : Fin n → ℕ) (mu : ℕ) (i : Fin n) :
    (sample f xs mu i : ℝ) = observations f xs mu i := by
  unfold sample observations
  split <;> simp only [Rat.cast_sub, cast_rational]

def Accept (m d : ℕ) (f : Family) (center : Bool) (xs : Fin n → ℕ)
    (fixed mu : ℕ) (w : Witness n) (word : ℕ) :=
  let y := sample f xs mu
  let z := fun i ↦ axisBox f (y i) (w.z i)
  let r := rational fixed
  0 < n ∧ finite fixed ∧ finite mu ∧ (f ≠ .frechet → mu = 0) ∧ finite word ∧
  (∀ i, finite (xs i) ∧ Axis f m d (y i) (w.z i)) ∧
  Test m d f center true z (if center then lowerCut word else r)
    (if center then r else lowerCut word) w.lower w.eLower ∧
  Test m d f center false z (if center then upperCut word else r)
    (if center then r else upperCut word) w.upper w.eUpper

instance (m d : ℕ) (f : Family) (center : Bool) (xs : Fin n → ℕ)
    (fixed mu : ℕ) (w : Witness n) (word : ℕ) :
    Decidable (Accept m d f center xs fixed mu w word) := by
  unfold Accept finite Axis
  dsimp only
  infer_instance

/-- With center free, fix spread or shape. Otherwise fix the center.
Only Fréchet takes a threshold. Pass a zero word elsewhere. -/
def check (m d : ℕ) (f : Family) (center : Bool) (xs : Fin n → ℕ)
    (fixed mu : ℕ) (w : Witness n) (word : ℕ) : Bool :=
  decide (Accept m d f center xs fixed mu w word)

theorem check_correct {xs : Fin n → ℕ} {fixed mu word : ℕ} {w : Witness n}
    (ok : check m d f center xs fixed mu w word = true) :
    0 < n ∧ finite fixed ∧ finite mu ∧ (∀ i, finite (xs i)) ∧
    (f.logged = true → ∀ i, 0 < observations f xs mu i) ∧
    ((center = true ∨ f.logged = true) → 0 < decode fixed) ∧
    ∃ t, (∀ r, Best f center (observations f xs mu) (decode fixed) r ↔ r = t) ∧
      rounds t word := by
  obtain ⟨hn, hf, hm, _, hw, hx, ha, hb⟩ := of_decide_eq_true ok
  have hy (hlog : f.logged = true) (i : Fin n) : 0 < observations f xs mu i := by
    rw [← sample_eq]
    exact Rat.cast_pos.mpr ((hx i).2 hlog).1
  have hz (i : Fin n) :
      (axisBox f (sample f xs mu i) (w.z i)).Has (axis f (observations f xs mu i)) := by
    rw [← sample_eq]
    exact axis_has (hx i).2
  have a : Side f center true (observations f xs mu) (decode fixed) (lowerCut word) := by
    unfold Side
    simpa only [apply_ite Rat.cast, cast_rational] using test_correct hz ha
  have b : Side f center false (observations f xs mu) (decode fixed) (upperCut word) := by
    unfold Side
    simpa only [apply_ite Rat.cast, cast_rational] using test_correct hz hb
  obtain ⟨t, best, cell⟩ := localize hn hy a b
  obtain ⟨q, _, uniq⟩ := unique hn hy a b
  refine ⟨hn, hf, hm, fun i ↦ (hx i).1, hy, ?_, t, fun r ↦ ?_,
    signed_cell hw (Weibull.Check.interior cell.1 cell.2)⟩
  · cases center
    · intro hlog
      exact a.1 (hlog.resolve_left Bool.false_ne_true)
    · exact fun _ ↦ a.2.1
  · exact ⟨fun hr ↦ (uniq r hr).trans (uniq t best).symm, fun eq ↦ eq.symm ▸ best⟩

end UnivariateML.Held
