module

public import UnivariateML.Family.GammaProfiles
public import UnivariateML.Family.WeibullCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Unbounded gamma-family likelihoods from binary64 samples

A constant transformed sample allows the joint shape to diverge. In the
Nakagami family the same path works with the second coefficient held at
the exact common squared observation.

## Deviations

The checks concern nonempty samples in the positive support, strictly
above one for log-gamma. The held scale must be finite and positive.
-/

@[expose] public section
namespace UnivariateML.Gamma.Check
open Set Filter Real Generic.Binary64
open Weibull.Check (rational cast_rational)

variable {n : ℕ} {xs : Fin n → ℕ} {f : Profiles.Family} {b : ℕ}

def Constant (f : Profiles.Family) (xs : Fin n → ℕ) :=
  0 < n ∧ ∃ c, (∀ i, xs i = xs c) ∧ finite (xs c) ∧
    (if f = .lgamma then (1 : ℚ) else 0) < rational (xs c)

instance (f : Profiles.Family) (xs : Fin n → ℕ) : Decidable (Constant f xs) := by
  unfold Constant finite
  infer_instance

theorem Constant.joint (h : Constant f xs) :
    ¬ BddAbove ((fun q : ℝ × ℝ ↦ Profiles.logLik f (decode ∘ xs) q.1 q.2) '' domain) := by
  obtain ⟨hn, c, eq, _, hc⟩ := h
  let u := decode (xs c)
  have he : decode ∘ xs = fun _ ↦ u := funext fun i ↦ congrArg decode (eq i)
  have hp : (if f = .lgamma then (1 : ℝ) else 0) < u := by
    have H := Rat.cast_lt (K := ℝ) |>.mpr hc
    simpa [u, cast_rational, apply_ite] using H
  rw [he]
  cases f
  · change 0 < u at hp
    rintro ⟨M, hM⟩
    obtain ⟨t, ht, hgt⟩ := ((eventually_gt_atTop (0 : ℝ)).and
      ((Gamma.constant_unbounded hn hp).eventually_gt_atTop M)).exists
    exact hgt.not_ge (hM ⟨(t, (t / u)⁻¹), ⟨ht, inv_pos.mpr (div_pos ht hp)⟩,
      by simp [Profiles.logLik]⟩)
  · change 0 < u at hp
    rintro ⟨M, hM⟩
    obtain ⟨t, ht, hgt⟩ := ((eventually_gt_atTop (0 : ℝ)).and
      ((Transfer.InvGamma.constant_unbounded hn hp).eventually_gt_atTop M)).exists
    exact hgt.not_ge (hM ⟨(t, t / u⁻¹), ⟨ht, div_pos ht (inv_pos.mpr hp)⟩, rfl⟩)
  · change 1 < u at hp
    rintro ⟨M, hM⟩
    obtain ⟨t, ht, hgt⟩ := ((eventually_gt_atTop (0 : ℝ)).and
      ((LogGamma.constant_unbounded hn hp).eventually_gt_atTop M)).exists
    exact hgt.not_ge (hM ⟨(t, t / log u), ⟨ht, div_pos ht (log_pos hp)⟩, rfl⟩)
  · change 0 < u at hp
    exact Nakagami.joint_unbounded hn (x := fun _ ↦ u) (fun _ ↦ hp) (by simp)

def NakaConstant (xs : Fin n → ℕ) (b : ℕ) :=
  0 < n ∧ finite b ∧ 0 < rational b ∧
    ∀ i, finite (xs i) ∧ 0 < rational (xs i) ∧ rational (xs i) ^ 2 = rational b

instance (xs : Fin n → ℕ) (b : ℕ) : Decidable (NakaConstant xs b) := by
  unfold NakaConstant finite
  infer_instance

theorem NakaConstant.unbounded (h : NakaConstant xs b) :
    ¬ BddAbove ((fun t ↦ Profiles.logLik .naka (decode ∘ xs) t (decode b)) '' Ioi 0) := by
  obtain ⟨hn, _, hb, data⟩ := h
  have hp : 0 < decode b := by rw [← cast_rational]; exact Rat.cast_pos.mpr hb
  have hx (i : Fin n) : 0 < (decode ∘ xs) i := by
    rw [Function.comp_apply, ← cast_rational]
    exact Rat.cast_pos.mpr (data i).2.1
  have he (i : Fin n) : Nakagami.squared (decode ∘ xs) i = decode b := by
    rw [Nakagami.squared, Function.comp_apply, ← cast_rational, ← cast_rational]
    exact_mod_cast (data i).2.2
  rintro ⟨M, hM⟩
  obtain ⟨t, ht, hgt⟩ := ((eventually_gt_atTop (0 : ℝ)).and
    ((Nakagami.constant_unbounded hn hx hp he).eventually_gt_atTop M)).exists
  exact hgt.not_ge (hM ⟨t, ht, rfl⟩)

end UnivariateML.Gamma.Check
