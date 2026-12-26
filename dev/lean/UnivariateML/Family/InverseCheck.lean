module

public import UnivariateML.Family.ClosedForm
public import UnivariateML.Family.LogisticCheck
public import UnivariateML.Generic.Binary64Search
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact inverse exponential and inverse Gaussian certificates

Compute rational targets directly from input words. In particular, the residual
uses the exact arithmetic mean before rounding either coefficient.

## Deviations

These are per-input implications for nonempty positive finite data. A shape
word equal to the positive infinity sentinel certifies that no finite word
rounds the real maximizer. Separate checks handle unbounded likelihoods.
-/

@[expose] public section

namespace UnivariateML.InverseCheck

open Set Generic.Binary64 InverseGaussian
open Weibull.Check (rational cast_rational)
open Logistic.Check (pointBox Fits fits_correct)

variable {n : ℕ} {xs : Fin n → ℕ} {μ k : ℕ}

abbrev Positive (w : ℕ) := finite w ∧ 0 < rational w
abbrev Data (x : Fin n → ℕ) := 0 < n ∧ ∀ i, Positive (x i)

instance (w : ℕ) : Decidable (Positive w) := by
  unfold Positive finite
  infer_instance

private theorem pos {w : ℕ} (h : Positive w) : 0 < decode w := by
  rw [← cast_rational]
  exact Rat.cast_pos.mpr h.2

private theorem data (h : Data xs) : ∀ i, 0 < (decode ∘ xs) i :=
  fun i ↦ pos (h.2 i)

def Check (q : ℚ) (w : ℕ) := finite w ∧ Fits (pointBox q) w

instance (q : ℚ) (w : ℕ) : Decidable (Check q w) := by
  unfold Check finite
  infer_instance

private theorem checked {q : ℚ} {w : ℕ} (h : Check q w) : rounds q w :=
  fits_correct h.1 h.2 ⟨le_rfl, le_rfl⟩

def ShapeCheck (q : ℚ) (w : ℕ) :=
  if w = stop then (cut (stop - 1) : ℚ) * (2 ^ 1075 : ℚ)⁻¹ ≤ q else Check q w

instance (q : ℚ) (w : ℕ) : Decidable (ShapeCheck q w) := by
  unfold ShapeCheck
  infer_instance

def ShapeResult (v : ℝ) (w : ℕ) :=
  if w = stop then ∀ u, ¬ rounds v u else rounds v w

private theorem shape_checked {q : ℚ} (h : ShapeCheck q k) : ShapeResult q k := by
  unfold ShapeResult
  unfold ShapeCheck at h
  split <;> rename_i hw
  · rw [ite_eq_left hw] at h
    apply Search.no_rounds_of_overflow
    have le := Rat.cast_le (K := ℝ) |>.mpr h
    push_cast at le
    exact le.trans (le_abs_self _)
  · rw [ite_eq_right hw] at h
    exact checked h

noncomputable def invLogLik (x : Fin n → ℝ) (θ : ℝ) :=
  Exponential.logLik (fun i ↦ (x i)⁻¹) θ - 2 * ∑ i, Real.log (x i)

abbrev InvExp (x : Fin n → ℕ) (w : ℕ) :=
  Data x ∧ Check (n / ∑ i, (rational (x i))⁻¹) w

theorem InvExp.certified (h : InvExp xs k) :
    ∃ θ, rounds θ k ∧ ∀ a, a ∈ Ioi 0 ∧ IsMaxOn (invLogLik (decode ∘ xs)) (Ioi 0) a ↔ a = θ := by
  let y := fun i ↦ ((decode ∘ xs) i)⁻¹
  have hy (i) : 0 < y i := inv_pos.mpr (data h.1 i)
  refine ⟨Exponential.rate y, ?_, fun a ↦ ?_⟩
  · have hr := checked h.2
    push_cast at hr
    simpa only [cast_rational, Exponential.rate, y, Function.comp_apply] using hr
  · rw [← Exponential.mle h.1.1 (fun i ↦ (hy i).le) ⟨⟨0, h.1.1⟩, hy _⟩ a]
    simp only [IsMaxOn, IsMaxFilter, Filter.eventually_principal, invLogLik,
      sub_le_sub_iff_right, y]

def avg (x : Fin n → ℕ) : ℚ := (∑ i, rational (x i)) / n

def estimate (x : Fin n → ℕ) (m : ℚ) : ℚ :=
  n / ∑ i, (rational (x i) - m) ^ 2 / (m ^ 2 * rational (x i))

private theorem cast_avg (x : Fin n → ℕ) : (avg x : ℝ) = mean (decode ∘ x) := by
  unfold avg mean
  push_cast
  simp only [cast_rational, Function.comp_apply]

private theorem cast_estimate (x : Fin n → ℕ) (m : ℚ) :
    (estimate x m : ℝ) = shape (decode ∘ x) m := by
  unfold estimate shape InverseGaussian.residual
  push_cast
  simp only [cast_rational, Function.comp_apply]

abbrev HeldShape (x : Fin n → ℕ) (m s : ℕ) :=
  Data x ∧ Positive s ∧ Check (avg x) m

theorem HeldShape.certified (h : HeldShape xs μ k) :
    ∃ m, rounds m μ ∧ ∀ a, a ∈ Ioi 0 ∧
      IsMaxOn (fun u ↦ logLik (decode ∘ xs) u (decode k)) (Ioi 0) a ↔ a = m := by
  have H := checked h.2.2
  rw [cast_avg] at H
  exact ⟨_, H, heldShape h.1.1 (data h.1) (pos h.2.1)⟩

abbrev HeldMean (x : Fin n → ℕ) (m s : ℕ) :=
  Data x ∧ Positive m ∧ (∃ i, rational (x i) ≠ rational m) ∧
    ShapeCheck (estimate x (rational m)) s

theorem HeldMean.certified (h : HeldMean xs μ k) :
    ∃ s, ShapeResult s k ∧ ∀ a, a ∈ Ioi 0 ∧
      IsMaxOn (logLik (decode ∘ xs) (decode μ)) (Ioi 0) a ↔ a = s := by
  have H := shape_checked h.2.2.2
  rw [cast_estimate, cast_rational] at H
  refine ⟨_, H, heldMean h.1.1 (data h.1) (pos h.2.1) ?_⟩
  obtain ⟨i, hi⟩ := h.2.2.1
  refine ⟨i, ?_⟩
  rw [Function.comp_apply, ← cast_rational, ← cast_rational]
  exact_mod_cast hi

abbrev Joint (x : Fin n → ℕ) (m s : ℕ) :=
  Data x ∧ (∃ i j, rational (x i) ≠ rational (x j)) ∧
    Check (avg x) m ∧ ShapeCheck (estimate x (avg x)) s

theorem Joint.certified (h : Joint xs μ k) :
    ∃ m s, rounds m μ ∧ ShapeResult s k ∧ ∀ p : ℝ × ℝ, p ∈ domain ∧
      IsMaxOn (fun q ↦ logLik (decode ∘ xs) q.1 q.2) domain p ↔ p = (m, s) := by
  have hm := checked h.2.2.1
  have hs := shape_checked h.2.2.2
  rw [cast_avg] at hm
  rw [cast_estimate, cast_avg] at hs
  refine ⟨_, _, hm, hs, jointMLE h.1.1 (data h.1) ?_⟩
  obtain ⟨i, j, hij⟩ := h.2.1
  refine ⟨i, j, ?_⟩
  simp only [Function.comp_apply, ← cast_rational]
  exact_mod_cast hij

abbrev Constant (x : Fin n → ℕ) (m : ℕ) :=
  Data x ∧ Positive m ∧ ∀ i, x i = m

theorem Constant.unbounded (h : Constant xs μ) :
    ¬ BddAbove (logLik (decode ∘ xs) (decode μ) '' Ioi 0) ∧
    ¬ BddAbove ((fun p : ℝ × ℝ ↦ logLik (decode ∘ xs) p.1 p.2) '' domain) := by
  have eq (i) : (decode ∘ xs) i = decode μ := congrArg decode (h.2.2 i)
  refine ⟨heldMean_unbounded h.1.1 (data h.1) (pos h.2.1) eq,
    constant_unbounded h.1.1 (data h.1) ?_⟩
  rintro ⟨i, j, hij⟩
  exact hij ((eq i).trans (eq j).symm)

end UnivariateML.InverseCheck
