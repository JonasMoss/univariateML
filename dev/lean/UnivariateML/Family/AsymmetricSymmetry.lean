module

public import UnivariateML.Family.AsymmetricProfile
public import UnivariateML.Family.AsymmetricGap
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Multiplicative symmetry of excesses

When both held shapes coincide, pairing excesses with product u² makes
the location score vanish at log u for every positive power. An involution
on the original indices accounts for multiplicities and allows fixed points.

## Deviations
The rational test covers finite scale words at a positive rounding cut.
It certifies only the scale, given a positive solution of the location score.
-/

@[expose] public section

namespace UnivariateML.AsymmetricLogistic.Symmetry

open Real Generic.Binary64 Logistic.Bounds Logistic.Check Public LocationScale.Score
open Weibull.Check (rational cast_rational lowerCut upperCut)

variable {n : ℕ}

theorem scale_eq {y : Fin n → ℝ} {A k u s : ℝ} (hn : 0 < n) (ha : 0 < A)
    (hy : ∀ i, 0 < y i) (hk : 0 < k) (hu : 0 < u) (hs : 0 < s)
    (hc : loc (psi A A) (fun i ↦ log (y i)) (log s) k = 0)
    (e : Equiv.Perm (Fin n)) (prod : ∀ i, y i * y (e i) = u ^ 2) : s = u := by
  let r := fun i ↦ psi A A (k * (log (y i) - log u))
  have neg (i : Fin n) : r (e i) = -r i := by
    have h := congrArg log (prod i)
    rw [log_mul (hy i).ne' (hy (e i)).ne', log_pow] at h
    norm_num at h
    have he : log (y (e i)) - log u = -(log (y i) - log u) := by linarith
    unfold r
    rw [he, mul_neg, Gap.reflect]
  have h := Equiv.sum_comp e r
  simp only [neg, Finset.sum_neg_distrib] at h
  have hz : ∑ i, r i = 0 := by linarith
  apply log_injOn_pos hs hu
  exact (loc_strict (x := fun i ↦ log (y i)) (psi_strict ha ha) hn hk).injective
    (hc.trans hz.symm)

def AtCut (f : Model) (xs : Fin n → ℕ) (σ : Fin n → Fin n) (b : ℕ) (u : ℚ) :=
  0 < u ∧ Fits (pointBox u) b ∧ ∀ i,
    (rational (xs i) - f.threshold) * (rational (xs (σ i)) - f.threshold) = u ^ 2

instance (f : Model) (xs : Fin n → ℕ) (σ : Fin n → Fin n) (b : ℕ) (u : ℚ) :
    Decidable (AtCut f xs σ b u) := by
  unfold AtCut
  infer_instance

def Check (f : Model) (xs : Fin n → ℕ) (σ : Fin n → Fin n) (b : ℕ) :=
  f.upper = f.lower ∧ finite b ∧ (∀ i, σ (σ i) = i) ∧
  (AtCut f xs σ b (lowerCut b) ∨ AtCut f xs σ b (upperCut b))

instance (f : Model) (xs : Fin n → ℕ) (σ : Fin n → Fin n) (b : ℕ) :
    Decidable (Check f xs σ b) := by
  unfold Check finite
  infer_instance

theorem certified {f : Model} {xs : Fin n → ℕ} {σ : Fin n → Fin n} {b : ℕ} {s k : ℝ}
    (hn : 0 < n) (ha : 0 < f.upper) (hx : ∀ i, f.threshold < (decode ∘ xs) i)
    (hk : 0 < k) (hs : 0 < s)
    (hc : loc (psi f.upper f.lower) (logs f (decode ∘ xs)) (log s) k = 0)
    (h : Check f xs σ b) : rounds s b := by
  obtain ⟨eq, fb, inv, cut⟩ := h
  rw [← eq] at hc
  let e : Equiv.Perm (Fin n) := ⟨σ, σ, inv, inv⟩
  have atCut (u : ℚ) (hu : AtCut f xs σ b u) : rounds s b := by
    obtain ⟨pos, fit, prod⟩ := hu
    have he := scale_eq hn (Rat.cast_pos.mpr ha) (fun i ↦ sub_pos.mpr (hx i))
      hk (Rat.cast_pos.mpr pos) hs hc e (fun i ↦ by
        simpa only [Rat.cast_mul, Rat.cast_sub, cast_rational, Rat.cast_pow, Function.comp_apply,
          e, Equiv.coe_fn_mk] using congrArg (Rat.cast : ℚ → ℝ) (prod i))
    rw [he]
    exact fits_correct fb fit (Pair.pt u)
  exact cut.elim (atCut _) (atCut _)

end UnivariateML.AsymmetricLogistic.Symmetry
