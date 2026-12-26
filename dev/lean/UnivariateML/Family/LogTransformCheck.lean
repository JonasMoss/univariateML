module

public import UnivariateML.Family.Transfers2
public import UnivariateML.Family.LogisticCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Normal fits on logarithms and log odds

Check enclosures of the exact transformed observations, using exact
products to recognize a vanishing mean. Compare mean squared residuals
to squared scale cuts before taking any square root.

## Deviations

These sufficient tests cover finite words and positive samples (strictly
below one for log odds). The result is about the free words. A held word
is taken as an exact parameter, including either sign of zero for location.
-/

@[expose] public section
namespace UnivariateML.LogTransformCheck
open Set Real Generic.Binary64 Generic.RationalExp Logistic.Bounds
open Logistic.Check (pointBox Fits fits_correct)
open Weibull.Check (rational cast_rational lowerCut upperCut)

inductive Family
  | lnorm
  | logitnorm
  deriving DecidableEq

inductive Mode
  | joint
  | heldLoc
  | heldScale
  deriving DecidableEq

variable {n m d μ σ : ℕ} {xs : Fin n → ℕ} {z : Fin n → Box} {f : Family}

def arg (f : Family) (w : ℕ) :=
  if f = .lnorm then rational w else rational w / (1 - rational w)

def Data (f : Family) (xs : Fin n → ℕ) :=
  0 < n ∧ ∀ i, finite (xs i) ∧ 0 < rational (xs i) ∧
    (f = .lnorm ∨ rational (xs i) < 1)

instance (f : Family) (xs : Fin n → ℕ) : Decidable (Data f xs) := by
  unfold Data finite
  infer_instance

def average (z : Fin n → Box) := product (total z) (pointBox (n : ℚ)⁻¹)

def center (f : Family) (xs : Fin n → ℕ) (z : Fin n → Box) (μ : ℕ) :=
  if μ = 0 ∧ (∏ i, arg f (xs i)) = 1 then pointBox 0 else average z

def variance (z : Fin n → Box) (c : Box) :=
  average fun i ↦ product (diff (z i) c) (diff (z i) c)

def Scale (v : Box) (σ : ℕ) :=
  0 < v.lo ∧ 0 ≤ lowerCut σ ∧ 0 < upperCut σ ∧
  (lowerCut σ ^ 2 < v.lo ∨ lowerCut σ ^ 2 = v.lo ∧ mag σ % 2 = 0) ∧
  (v.hi < upperCut σ ^ 2 ∨ v.hi = upperCut σ ^ 2 ∧ ownsRight σ)

instance (v : Box) (σ : ℕ) : Decidable (Scale v σ) := by
  unfold Scale ownsRight
  infer_instance

def Accept (f : Family) (mode : Mode) (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box)
    (μ σ : ℕ) :=
  Data f xs ∧ finite μ ∧ finite σ ∧ (∀ i, LogCheck m d (arg f (xs i)) (z i)) ∧
  match mode with
  | .joint => Fits (center f xs z μ) μ ∧ Scale (variance z (center f xs z μ)) σ
  | .heldScale => Fits (center f xs z μ) μ ∧ 0 < rational σ
  | .heldLoc => Scale (variance z (pointBox (rational μ))) σ

instance (f : Family) (mode : Mode) (m d : ℕ) (xs : Fin n → ℕ) (z : Fin n → Box)
    (μ σ : ℕ) : Decidable (Accept f mode m d xs z μ σ) := by
  cases mode <;> unfold Accept finite <;> exact inferInstanceAs (Decidable (_ ∧ _ ∧ _ ∧ _ ∧ _))

def Collapse (f : Family) (mode : Mode) (xs : Fin n → ℕ) (μ : ℕ) :=
  Data f xs ∧
  match mode with
  | .joint => ∀ i j, xs i = xs j
  | .heldLoc => finite μ ∧ rational μ = 0 ∧ ∀ i, arg f (xs i) = 1
  | .heldScale => False

instance (f : Family) (mode : Mode) (xs : Fin n → ℕ) (μ : ℕ) :
    Decidable (Collapse f mode xs μ) := by
  cases mode <;> simp only [Collapse, finite] <;> infer_instance

private theorem Scale.correct {v : Box} {t : ℝ} (hw : finite σ)
    (h : Scale v σ) (ht : v.Has t) : 0 < t ∧ rounds (√t) σ := by
  obtain ⟨pos, leftPos, rightPos, l, r⟩ := h
  have hp := (Rat.cast_pos.mpr pos).trans_le ht.1
  refine ⟨hp, signed_cell hw ?_⟩
  have hl : (lowerCut σ : ℝ) = left σ * unit := by
    unfold lowerCut unit
    push_cast
    rfl
  have hu : (upperCut σ : ℝ) = right σ * unit := by
    unfold upperCut unit
    push_cast
    rfl
  rw [← hl, ← hu]
  constructor
  · have lo : (lowerCut σ : ℝ) ^ 2 < t ∨ (lowerCut σ : ℝ) ^ 2 = t ∧ mag σ % 2 = 0 := by
      rcases l with lt | ⟨eq, even⟩
      · exact Or.inl (lt_of_lt_of_le (by exact_mod_cast lt) ht.1)
      · have le := ht.1
        rw [← eq, Rat.cast_pow] at le
        exact le.lt_or_eq.imp_right (fun q ↦ ⟨q, even⟩)
    rcases lo with lt | ⟨eq, even⟩
    · exact Or.inl (lt_sqrt_of_sq_lt lt)
    · exact Or.inr ⟨by rw [← eq, sqrt_sq (Rat.cast_nonneg.mpr leftPos)], even⟩
  · have hi : t < (upperCut σ : ℝ) ^ 2 ∨ t = (upperCut σ : ℝ) ^ 2 ∧ ownsRight σ := by
      rcases r with lt | ⟨eq, even⟩
      · exact Or.inl (lt_of_le_of_lt ht.2 (by exact_mod_cast lt))
      · have le := ht.2
        rw [eq, Rat.cast_pow] at le
        exact le.lt_or_eq.imp_right (fun q ↦ ⟨q, even⟩)
    rcases hi with lt | ⟨eq, even⟩
    · exact Or.inl ((sqrt_lt' (Rat.cast_pos.mpr rightPos)).mpr lt)
    · exact Or.inr ⟨by rw [eq, sqrt_sq (Rat.cast_pos.mpr rightPos).le], even⟩

noncomputable def transform (f : Family) (x : Fin n → ℝ) : Fin n → ℝ :=
  match f with
  | .lnorm => Lognormal.logSample x
  | .logitnorm => LogitNormal.logits x

noncomputable def likelihood (f : Family) (x : Fin n → ℝ) :=
  match f with
  | .lnorm => Lognormal.logLik x
  | .logitnorm => LogitNormal.logLik x

private theorem Data.pos (h : Data f xs) (i : Fin n) : 0 < (decode ∘ xs) i := by
  rw [Function.comp_apply, ← cast_rational]
  exact Rat.cast_pos.mpr (h.2 i).2.1

private theorem Data.inside (h : Data .logitnorm xs) (i : Fin n) :
    (decode ∘ xs) i ∈ Ioo (0 : ℝ) 1 := by
  refine ⟨h.pos i, ?_⟩
  rw [Function.comp_apply, ← cast_rational]
  exact_mod_cast (h.2 i).2.2.resolve_left (by decide)

private theorem Data.arg_pos (h : Data f xs) (i : Fin n) : 0 < arg f (xs i) := by
  unfold arg
  split
  · exact (h.2 i).2.1
  · rename_i l
    exact div_pos (h.2 i).2.1 (sub_pos.mpr ((h.2 i).2.2.resolve_left l))

private theorem cast_log (f : Family) (xs : Fin n → ℕ) (i : Fin n) :
    log (arg f (xs i) : ℝ) = transform f (decode ∘ xs) i := by
  cases f <;> simp [arg, transform, Lognormal.logSample, LogitNormal.logits, LogitNormal.logit,
    cast_rational]

private theorem average_has {y : Fin n → ℝ} (hz : ∀ i, (z i).Has (y i)) :
    (average z).Has (Normal.mean y) := by
  rw [Normal.mean, div_eq_mul_inv]
  apply product_has (total_has hz)
  simpa using (show (pointBox (n : ℚ)⁻¹).Has (((n : ℚ)⁻¹ : ℚ) : ℝ) from ⟨le_rfl, le_rfl⟩)

private theorem center_has (h : Data f xs) (μ : ℕ)
    (hz : ∀ i, (z i).Has (transform f (decode ∘ xs) i)) :
    (center f xs z μ).Has (Normal.mean (transform f (decode ∘ xs))) := by
  unfold center
  split
  · rename_i eq
    have hp : ∏ i, (arg f (xs i) : ℝ) = 1 := by exact_mod_cast eq.2
    have sum := log_prod (s := Finset.univ) (f := fun i ↦ (arg f (xs i) : ℝ))
      (fun i _ ↦ (Rat.cast_pos.mpr (h.arg_pos i)).ne')
    simp only [hp, log_one, cast_log] at sum
    simp [Normal.mean, ← sum, Box.Has, pointBox]
  · exact average_has hz

private theorem sd_correct {c : Box} {t : ℝ} {y : Fin n → ℝ}
    (hz : ∀ i, (z i).Has (y i)) (hc : c.Has t)
    (hw : finite σ) (h : Scale (variance z c) σ) :
    (∃ i, y i ≠ t) ∧ rounds (Normal.sd y t) σ := by
  have hv : (variance z c).Has (Normal.residual y t / n) := by
    apply average_has (y := fun i ↦ (y i - t)^2)
    intro i
    rw [sq]
    exact product_has (diff_has (hz i) hc) (diff_has (hz i) hc)
  obtain ⟨hp, hr⟩ := h.correct hw hv
  refine ⟨?_, hr⟩
  by_contra! he
  simp [Normal.residual, he] at hp

private theorem nonconstant (hn : 0 < n) {x : Fin n → ℝ}
    (h : ∃ i, transform f x i ≠ Normal.mean (transform f x)) :
    ∃ i j, x i ≠ x j := by
  by_contra! he
  obtain ⟨i, hi⟩ := h
  have same (j : Fin n) : transform f x j = transform f x i := by
    cases f <;> simp [transform, Lognormal.logSample, LogitNormal.logits, he j i]
  apply hi
  have pos : (0 : ℝ) < n := by exact_mod_cast hn
  rw [Normal.mean, Finset.sum_congr rfl (fun j _ ↦ same j)]
  simp [mul_div_cancel_left₀ _ pos.ne']

private theorem log_boxes (h : Data f xs)
    (logs : ∀ i, LogCheck m d (arg f (xs i)) (z i)) :
    ∀ i, (z i).Has (transform f (decode ∘ xs) i) := by
  intro i
  rw [← cast_log]
  exact log_correct (h.arg_pos i) (logs i)

theorem Accept.joint (h : Accept f .joint m d xs z μ σ) :
    ∃ p : ℝ × ℝ, (∀ q, q ∈ Normal.domain ∧ IsMaxOn
      (fun r : ℝ × ℝ ↦ likelihood f (decode ∘ xs) r.1 r.2) Normal.domain q ↔ q = p) ∧
      rounds p.1 μ ∧ rounds p.2 σ := by
  obtain ⟨data, fm, fs, logs, fit, scale⟩ := h
  have hz := log_boxes data logs
  have hc := center_has data μ hz
  obtain ⟨hn, hs⟩ := sd_correct hz hc fs scale
  have ne := nonconstant data.1 hn
  let y := transform f (decode ∘ xs)
  refine ⟨(Normal.mean y, Normal.sd y (Normal.mean y)), ?_, fits_correct fm fit hc, hs⟩
  cases f
  · exact Lognormal.jointMLE data.1 data.pos ne
  · exact LogitNormal.jointMLE data.1 data.inside ne

theorem Accept.heldScale (h : Accept f .heldScale m d xs z μ σ) :
    finite σ ∧ 0 < decode σ ∧ ∃ t, rounds t μ ∧
      ∀ u, IsMaxOn (fun v ↦ likelihood f (decode ∘ xs) v (decode σ)) univ u ↔ u = t := by
  obtain ⟨data, fm, fs, logs, fit, scale⟩ := h
  have hp : 0 < decode σ := by rw [← cast_rational]; exact Rat.cast_pos.mpr scale
  refine ⟨fs, hp, _, fits_correct fm fit (center_has data μ (log_boxes data logs)), ?_⟩
  cases f
  · exact Lognormal.heldSd data.1 _ data.pos hp
  · exact LogitNormal.heldScale data.1 _ hp

theorem Accept.heldLoc (h : Accept f .heldLoc m d xs z μ σ) :
    finite μ ∧ ∃ s, rounds s σ ∧ ∀ t, t ∈ Ioi 0 ∧
      IsMaxOn (likelihood f (decode ∘ xs) (decode μ)) (Ioi 0) t ↔ t = s := by
  obtain ⟨data, fm, fs, logs, scale⟩ := h
  have hc : (pointBox (rational μ)).Has (decode μ) := by
    rw [← cast_rational]
    exact ⟨le_rfl, le_rfl⟩
  obtain ⟨ne, hs⟩ := sd_correct (log_boxes data logs) hc fs scale
  refine ⟨fm, _, hs, ?_⟩
  cases f
  · exact Lognormal.heldMean data.1 data.pos ne
  · exact LogitNormal.heldLocation data.1 ne

theorem Collapse.joint (h : Collapse f .joint xs μ) :
    ¬ BddAbove ((fun q : ℝ × ℝ ↦ likelihood f (decode ∘ xs) q.1 q.2) '' Normal.domain) := by
  have constant : ¬ ∃ i j, (decode ∘ xs) i ≠ (decode ∘ xs) j := by
    rintro ⟨i, j, ne⟩
    exact ne (congrArg decode (h.2 i j))
  cases f
  · exact Lognormal.constant_unbounded h.1.1 h.1.pos constant
  · exact LogitNormal.constant_unbounded h.1.1 constant

theorem Collapse.heldLoc (h : Collapse f .heldLoc xs μ) :
    finite μ ∧ ¬ BddAbove (likelihood f (decode ∘ xs) (decode μ) '' Ioi 0) := by
  obtain ⟨data, fm, zero, common⟩ := h
  have eq (i : Fin n) : transform f (decode ∘ xs) i = decode μ := by
    rw [← cast_log, common i, ← cast_rational, zero]
    simp
  refine ⟨fm, ?_⟩
  cases f
  · exact Lognormal.heldMean_unbounded data.1 data.pos eq
  · exact LogitNormal.heldLocation_unbounded data.1 eq

end UnivariateML.LogTransformCheck
