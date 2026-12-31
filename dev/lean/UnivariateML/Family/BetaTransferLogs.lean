module

public import UnivariateML.Family.BetaCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Checked log statistics for fixed beta transformations

The beta prime and nonstandard beta maps send binary64 inputs to rational
points of the unit interval. The other three maps first raise a positive
rational ratio to a held real power. Bound the power before taking odds or
complements, retaining the dependence of both log statistics on the input.

## Deviations

Only active transformation words matter. For a powered map the supplied
Taylor budget must cover the scaled log ratio. Acceptance is sufficient.
-/

@[expose] public section
namespace UnivariateML.Beta.Transfer
open Set Real Generic.Binary64 Generic.RationalExp
open Weibull.Check (rational cast_rational)

inductive Family
  | betapr | nsbeta | genbeta | gb2 | fpareto
  deriving DecidableEq

structure Spec where
  family : Family
  min : ℕ
  max : ℕ
  scale : ℕ
  power : ℕ

structure LogWitness where
  r : Box
  w : Box
  u : Box
  v : Box

def Spec.powered (s : Spec) : Bool :=
  match s.family with
  | .betapr | .nsbeta => false
  | _ => true

def Spec.Valid (s : Spec) :=
  (if s.family = .nsbeta then
    finite s.min ∧ finite s.max ∧ rational s.min < rational s.max
  else finite s.scale ∧ 0 < rational s.scale) ∧
  (s.family = .fpareto → finite s.min) ∧
  (s.powered → finite s.power ∧ 0 < rational s.power)

instance (s : Spec) : Decidable s.Valid := by
  unfold Spec.Valid finite
  infer_instance

def Support (s : Spec) (x : ℕ) :=
  (if s.family = .nsbeta ∨ s.family = .fpareto then rational s.min < rational x
   else 0 < rational x) ∧
  (s.family = .nsbeta → rational x < rational s.max) ∧
  (s.family = .genbeta → rational x < rational s.scale)

instance (s : Spec) (x : ℕ) : Decidable (Support s x) := by
  unfold Support
  infer_instance

/-- Direct unit-interval value for rational maps, base of the power otherwise. -/
def ratio (s : Spec) (x : ℕ) : ℚ :=
  match s.family with
  | .betapr => rational x / (rational s.scale + rational x)
  | .nsbeta => (rational x - rational s.min) / (rational s.max - rational s.min)
  | .fpareto => (rational x - rational s.min) / rational s.scale
  | _ => rational x / rational s.scale

noncomputable def obs (s : Spec) (x : ℕ) : ℝ :=
  let y := (ratio s x : ℝ)
  let w := y ^ decode s.power
  if s.powered then (if s.family = .genbeta then w else w / (1 + w)) else y

def interval (s : Spec) (x : ℕ) (z : LogWitness) : Box :=
  if s.powered then
    if s.family = .genbeta then z.w
    else ⟨z.w.lo / (1 + z.w.lo), z.w.hi / (1 + z.w.hi)⟩
  else ⟨ratio s x, ratio s x⟩

def Logs (m d : ℕ) (l h : ℚ) (u : Box) :=
  0 < l ∧ LogCheck m d l u ∧ LogCheck m d h u

instance (m d : ℕ) (l h : ℚ) (u : Box) : Decidable (Logs m d l h u) := by
  unfold Logs
  infer_instance

def Good (s : Spec) (m d : ℕ) (x : ℕ) (z : LogWitness) :=
  s.Valid ∧ finite x ∧ Support s x ∧
  (s.powered → 0 < ratio s x ∧ LogCheck m d (ratio s x) z.r ∧
    PowerCheck m d (rational s.power) z.r z.w ∧ 0 < z.w.lo) ∧
  Logs m d (interval s x z).lo (interval s x z).hi z.u ∧
  Logs m d (1 - (interval s x z).hi) (1 - (interval s x z).lo) z.v

instance (s : Spec) (m d : ℕ) (x : ℕ) (z : LogWitness) : Decidable (Good s m d x z) := by
  unfold Good finite
  infer_instance

variable {s : Spec} {m d x : ℕ} {z : LogWitness}

private theorem odds_mono {a b : ℝ} (ha : 0 < a) (hab : a ≤ b) :
    a / (1 + a) ≤ b / (1 + b) := by
  have hb := ha.trans_le hab
  rw [div_le_div_iff₀ (by positivity) (by positivity)]
  linarith

theorem Good.interval_has (h : Good s m d x z) : (interval s x z).Has (obs s x) := by
  unfold interval obs
  dsimp only
  split
  · rename_i hp
    obtain ⟨hy, hr, hw, hl⟩ := h.2.2.2.1 hp
    have H := power_correct (h.1.2.2 hp).2 (log_correct hy hr) hw
    rw [cast_rational, mul_comm, ← Real.rpow_def_of_pos (Rat.cast_pos.mpr hy)] at H
    split
    · exact H
    · unfold Box.Has
      simp only [mem_Icc, Rat.cast_div, Rat.cast_add, Rat.cast_one]
      have hp' : 0 < (z.w.lo : ℝ) := Rat.cast_pos.mpr hl
      exact ⟨odds_mono hp' H.1, odds_mono (hp'.trans_le H.1) H.2⟩
  · exact ⟨le_rfl, le_rfl⟩

private theorem Logs.correct {l h : ℚ} {u : Box} {a : ℝ} (ok : Logs m d l h u)
    (lo : (l : ℝ) ≤ a) (hi : a ≤ h) : 0 < a ∧ u.Has (log a) := by
  have hp := Rat.cast_pos (K := ℝ) |>.mpr ok.1
  have ha := hp.trans_le lo
  have hh : 0 < h := Rat.cast_pos.mp (ha.trans_le hi)
  exact ⟨ha, (log_correct ok.1 ok.2.1).1.trans (log_le_log hp lo),
    (log_le_log ha hi).trans (log_correct hh ok.2.2).2⟩

theorem Good.correct (h : Good s m d x z) :
    obs s x ∈ Ioo (0 : ℝ) 1 ∧ z.u.Has (log (obs s x)) ∧ z.v.Has (log (1 - obs s x)) := by
  obtain ⟨lo, hi⟩ := h.interval_has
  obtain ⟨hp, hu⟩ := h.2.2.2.2.1.correct lo hi
  obtain ⟨hq, hv⟩ := h.2.2.2.2.2.correct (a := 1 - obs s x)
    (by push_cast; exact sub_le_sub_left hi _) (by push_cast; exact sub_le_sub_left lo _)
  exact ⟨⟨hp, sub_pos.mp hq⟩, hu, hv⟩

end UnivariateML.Beta.Transfer
