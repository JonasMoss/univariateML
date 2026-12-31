module

public import Asymptotics.Families.PowbendThreeMoments
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The critical power-bend partition expansion

The harmonic sum arises again in the increment of the first-rank
partition. The error on each retained rank is at most the square
of the cutoff. All larger ranks are bounded by their undamped mass.
A uniform Lipschitz estimate separates movement of the exponent.

## Deviations

These estimates apply to nonnegative cutoffs. The joint comparison
uses exponents at least five halves, a neighborhood of the truth.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Three

noncomputable section

open Boundary Heavy

variable {n : ℕ}

variable {t q a b s : ℝ}

theorem Z_lip (ha : 1 < a) (ht : 0 ≤ t) (hs : a ≤ s) (hq : a ≤ q) :
    |Z (q,t) - Z (s,t)| ≤ Singular.B a 0 * |q-s| := by
  have aux (x y : ℝ) (hx : a ≤ x) (hy : x < y) :
      |Z (y,t) - Z (x,t)| ≤ Singular.B a 0 * |y-x| := by
    obtain ⟨c,hc,he⟩ := exists_hasDerivAt_eq_slope (fun z ↦ Z (z,t))
      (fun z ↦ -Singular.B z t) hy
      (fun z hz ↦
        (Singular.deriv_Z (ha.trans_le (hx.trans hz.1)) ht).continuousAt.continuousWithinAt)
      (fun z hz ↦ Singular.deriv_Z (ha.trans_le (hx.trans hz.1.le)) ht)
    rw [eq_div_iff (sub_pos.mpr hy).ne'] at he
    rw [← he,abs_mul,abs_neg,abs_of_nonneg (Singular.B_nonneg _ _)]
    exact mul_le_mul_of_nonneg_right (Singular.B_le ha (hx.trans hc.1.le) ht) (abs_nonneg _)
  rcases lt_trichotomy s q with h|h|h
  · exact aux _ _ hs h
  · simp [h]
  rw [abs_sub_comm,abs_sub_comm q]
  exact aux _ _ hq h

def atom (t : ℝ) (k : ℕ) := weight (2,0) k - weight (2,t) k

theorem atom_bounds (ht : 0 ≤ t) (k : ℕ) :
    0 ≤ atom t k ∧ t / rank k - t^2 ≤ atom t k ∧ atom t k ≤ t / rank k := by
  have hr := rank_pos k
  have hh : weight (2,t) k = weight (2,0) k * exp (-(t * rank k)) := by
    rw [weight,weight,← exp_add]
    unfold potential
    congr 1
    ring
  have hu : 0 ≤ t * rank k := mul_nonneg ht hr.le
  have hlow : 1 - t * rank k ≤ exp (-(t * rank k)) := by
    linarith [add_one_le_exp (-(t * rank k))]
  have hhigh : exp (-(t * rank k)) ≤ 1 - t * rank k + (t * rank k)^2 := by
    rw [exp_neg,inv_le_iff_one_le_mul₀ (exp_pos _)]
    have haux : 0 ≤ 1 - t * rank k + (t * rank k)^2 := by
      nlinarith [sq_nonneg (t * rank k - 1)]
    nlinarith [mul_le_mul_of_nonneg_left (add_one_le_exp (t * rank k)) haux,
      pow_nonneg hu 3]
  unfold atom
  refine ⟨sub_nonneg.mpr (Singular.wt_le le_rfl ht k),?_⟩
  rw [hh,base]
  have hl := hlow
  rw [mul_comm t] at hl
  constructor <;> field_simp <;> nlinarith

theorem increment (N : ℕ) (ht : 0 ≤ t) :
    |Z (2,0) - Z (2,t) - t * harmonicSum N| ≤ (N:ℝ)*t^2 + 2 / rank N := by
  have h₀ := summable_weight (valid (by norm_num : (1:ℝ)<2) le_rfl)
  have ht' := summable_weight (valid (by norm_num : (1:ℝ)<2) ht)
  have hl := Finset.sum_le_sum (s := Finset.range N) (fun k _ ↦ (atom_bounds ht k).2.1)
  have hu := Finset.sum_le_sum (s := Finset.range N) (fun k _ ↦ (atom_bounds ht k).2.2)
  have hsum : (∑ k ∈ Finset.range N, atom t k) = prefixMass N -
      ∑ k ∈ Finset.range N, weight (2,t) k := by simp [atom,prefixMass,Finset.sum_sub_distrib]
  have ha : (∑ k ∈ Finset.range N, t / rank k) = t * harmonicSum N := by
    simp [harmonicSum,Finset.mul_sum,div_eq_mul_inv]
  rw [Finset.sum_sub_distrib,ha,Finset.sum_const,Finset.card_range,nsmul_eq_mul] at hl
  rw [ha,hsum] at hu
  have h₁ : (∑ k ∈ Finset.range N, atom t k) ≤ Z (2,0) - Z (2,t) := by
    rw [Z,Z,← h₀.tsum_sub ht']
    exact (h₀.sub ht').sum_le_tsum _ (fun k _ ↦ (atom_bounds ht k).1)
  have h₂ : (∑ k ∈ Finset.range N, weight (2,t) k) ≤ Z (2,t) :=
    ht'.sum_le_tsum _ fun _ _ ↦ (weight_pos _ _).le
  rw [abs_le]
  constructor <;> linarith [(tail N).2,div_pos two_pos (rank_pos N),
    mul_nonneg (Nat.cast_nonneg N) (sq_nonneg t)]

def L₂ := Singular.B (3/2) 0
def L₃ := Singular.B (5/2) 0

theorem numerator (N : ℕ) (hs : 5 / 2 ≤ s) (ht : 0 ≤ t) :
    |Z (2,0) - Z (s-1,t) - t * harmonicSum N| ≤
      (N:ℝ)*t^2 + 2 / rank N + L₂ * |s-3| := by
  have h := Z_lip (s := 2) (q := s-1) (by norm_num : (1:ℝ)<3/2) ht (by norm_num) (by linarith)
  rw [show s-1-2 = s-3 by ring] at h
  unfold L₂
  exact (abs_le.mpr ⟨by linarith [(abs_le.mp h).2,(abs_le.mp (increment N ht)).1],
    by linarith [(abs_le.mp h).1,(abs_le.mp (increment N ht)).2]⟩)

theorem denominator (hs : 5 / 2 ≤ s) (ht : 0 ≤ t) :
    |Z (3,0) - Z (s,t)| ≤ t * Z (2,0) + L₃ * |s-3| := by
  have h := Singular.Z_drift (a := 3) (by norm_num : (1:ℝ) < 3 - 1)
    (le_refl 3) ht one_pos le_rfl
  rw [rpow_one,show (3:ℝ)-1 = 2 by norm_num] at h
  apply (abs_sub_le _ (Z (3,t)) _).trans
  rw [abs_sub_comm (Z (3,t))]
  exact add_le_add h (Z_lip (by norm_num : (1:ℝ)<5/2) ht (by norm_num) hs)

end
end Asymptotics.Powbend.Three
end
