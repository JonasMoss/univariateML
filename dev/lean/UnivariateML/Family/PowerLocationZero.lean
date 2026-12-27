module

public import UnivariateML.Family.GEDLocationCheck
public import UnivariateML.Family.GenGammaLocationCheck
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact zero locations in the power checks

## Deviations

These sufficient tests cover reflection for GED and the all-one and
arithmetic-mean identities for Prentice location. Inputs are rational.
-/

@[expose] public section
namespace UnivariateML.PowerLocationZero
open Real Set Generic.Binary64

variable {n : ℕ} {x : Fin n → ℚ} {p s : ℚ} {w : ℕ}

private theorem exactZero : rounds 0 0 := by
  refine ⟨by unfold finite mag; decide,by simp,cell_nearest unit_pos ?_⟩
  constructor
  · right
    simp [mag,lower]
  · left
    rw [abs_zero]
    exact mul_pos (Nat.cast_pos.mpr (by decide)) unit_pos

def Symmetric (x : Fin n → ℚ) (p s : ℚ) (w : ℕ) (r : Fin n → Fin n) :=
  0 < n ∧ 1 < p ∧ 0 < s ∧ w = 0 ∧ (∀ i j, r i = r j → i = j) ∧ ∀ i, x (r i) = -x i

instance {r : Fin n → Fin n} : Decidable (Symmetric x p s w r) := by
  unfold Symmetric; infer_instance

theorem Symmetric.correct {r : Fin n → Fin n} (ok : Symmetric x p s w r) :
    rounds 0 w ∧ ∀ u : ℝ,
      IsMaxOn (fun m ↦ Ged.logLik p (GEDLocationCheck.data x) (m,s)) univ u ↔ u = 0 := by
  obtain ⟨hn,hp,hs,rfl,inj,reflect⟩ := ok
  let e := Equiv.ofBijective r (Finite.injective_iff_bijective.mp
    (show Function.Injective r from fun i j ↦ inj i j))
  let y := GEDLocationCheck.data x
  have hp' : (1 : ℝ) < p := by exact_mod_cast hp
  have hs' : (0 : ℝ) < s := Rat.cast_pos.mpr hs
  obtain ⟨t,best,uniq⟩ := Ged.heldScale_existsUnique hp' hn y hs'
  have eq : Ged.residualSum p y (-t) = Ged.residualSum p y t := by
    unfold Ged.residualSum
    rw [← Equiv.sum_comp e]
    apply Finset.sum_congr rfl
    intro i _
    have h : y (e i) = -y i := by
      change (x (r i) : ℝ) = -(x i : ℝ)
      rw [reflect,Rat.cast_neg]
    rw [h,neg_sub_neg,abs_sub_comm]
  have hmin := Ged.heldScale (μ := -t) _ y (zero_lt_one.trans hp') hs'
  have other := uniq (-t) (hmin.mpr (fun v hv ↦ eq.le.trans ((Ged.heldScale _ y
    (zero_lt_one.trans hp') hs').mp best hv)))
  have z : t = 0 := by linarith
  subst t
  exact ⟨exactZero,fun u ↦ ⟨uniq u,fun h ↦ h.symm ▸ best⟩⟩

def UnitMean (x : Fin n → ℚ) (p s : ℚ) (w : ℕ) :=
  0 < n ∧ p ≠ 0 ∧ 0 < s ∧ w = 0 ∧ (∀ i, 0 < x i) ∧
    ((∀ i, x i = 1) ∨ (p = s ∧ ∑ i, x i = n))

instance : Decidable (UnitMean x p s w) := by unfold UnitMean; infer_instance

open GenGammaLocationCheck

theorem UnitMean.correct (ok : UnitMean x p s w) :
    rounds 0 w ∧ ∀ u : ℝ, u ≠ 0 →
      objective (data x) (p/s) u < objective (data x) (p/s) 0 := by
  obtain ⟨hn,hp,hs,rfl,hx,h⟩ := ok
  have ht : (p : ℝ)/s ≠ 0 := div_ne_zero (Rat.cast_ne_zero.mpr hp) (Rat.cast_pos.mpr hs).ne'
  obtain ⟨m,eq,best⟩ := location hn (fun i ↦ show 0 < data x i from Rat.cast_pos.mpr (hx i)) ht
  have sum : ∑ i, (data x i)^((p : ℝ)/s) = (n : ℝ) := by
    rcases h with h|⟨rfl,h⟩
    · simp [data,h]
    · rw [div_self (Rat.cast_ne_zero.mpr hp)]
      simpa [data] using congrArg (fun q : ℚ ↦ (q : ℝ)) h
  rw [sum] at eq
  have one := mul_right_cancel₀ (show (n : ℝ) ≠ 0 by positivity) (eq.trans (one_mul _).symm)
  have z := (mul_eq_zero.mp (Real.exp_injective (one.trans Real.exp_zero.symm))).resolve_left ht
  subst m
  exact ⟨exactZero,best⟩

end UnivariateML.PowerLocationZero
