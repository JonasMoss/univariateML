module

public import Asymptotics.Families.FKMLContactCriticalRatio
import all Asymptotics.Families.FKMLFractionalOptimal
import all Asymptotics.Families.FKMLContactGapSpanFloor
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Score control for the fractional contact gain

On a bounded set away from the support wall the score change is the
shift times a sum of reciprocal products. Comparison with the change
at the exact root controls this sum without a second-moment assumption.
Two tangents convert the score bound into a bound on the height error.

## Deviations
Finite sums only. The empirical root is separated from zero. The
probability bounds that enforce these restrictions enter separately.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
open Asymptotics.FKMLJoint (Pair)
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector (active anchor witness witness_bound)


open Asymptotics.Edge

namespace PeakControl

variable {n : ℕ} {x : ℕ → ℝ} {A C z v u d B M a : ℝ}

def slope (n : ℕ) (x : ℕ → ℝ) (A C u : ℝ) :=
  A*(∑ j ∈ Finset.range n, (x j + u)⁻¹) - C

def height (n : ℕ) (x : ℕ → ℝ) (A C u : ℝ) :=
  A*(∑ j ∈ Finset.range n, Window.logMark u (x j)) - u*C

private theorem change_eq (hA : 0 < A) (hx : ∀ j < n, 0 < x j)
    (hv : ∀ j < n, 0 < x j + v) (C : ℝ) :
    |slope n x A C 0 - slope n x A C v| =
      A*|v| * (∑ j ∈ Finset.range n, (x j*(x j + v))⁻¹) := by
  have hh (j : ℕ) (hj : j ∈ Finset.range n) :
      (x j)⁻¹-(x j + v)⁻¹ = v*(x j*(x j + v))⁻¹ := by
    have h := Finset.mem_range.mp hj
    rw [inv_sub_inv (hx j h).ne' (hv j h).ne',add_sub_cancel_left,div_eq_mul_inv]
  have hs : 0 ≤ ∑ j ∈ Finset.range n, (x j*(x j + v))⁻¹ :=
    Finset.sum_nonneg fun j hj ↦ (inv_pos.mpr (mul_pos
      (hx j (Finset.mem_range.mp hj)) (hv j (Finset.mem_range.mp hj)))).le
  simp only [slope,add_zero,sub_sub_sub_cancel_right,← mul_sub,← Finset.sum_sub_distrib]
  rw [Finset.sum_congr rfl hh,← Finset.mul_sum,← mul_assoc,abs_mul,abs_mul,
    abs_of_pos hA,abs_of_nonneg hs]

private theorem upper (hA : 0 < A) (hx : ∀ j < n, 0 < x j)
    (hu : ∀ j < n, 0 < x j + u) (hv : ∀ j < n, 0 < x j + v) (C : ℝ) :
    height n x A C v - height n x A C u ≤ (v-u)*slope n x A C u := by
  by_cases he : v = u
  · simp [he]
  have hsum := Finset.sum_le_sum (s:=Finset.range n)
    (fun i hi ↦ (mark_tangent (hx i (Finset.mem_range.mp hi))
      (hv i (Finset.mem_range.mp hi)) (hu i (Finset.mem_range.mp hi)) he).le)
  rw [Finset.sum_sub_distrib,← Finset.mul_sum] at hsum
  unfold height slope
  linear_combination A * hsum

theorem height_diff (hA : 0 < A) (hx : ∀ j < n, 0 < x j)
    (hu : ∀ j < n, 0 < x j + u) (hv : ∀ j < n, 0 < x j + v)
    (hs : |slope n x A C u| ≤ M) (hr : |slope n x A C v| ≤ M) :
    |height n x A C v - height n x A C u| ≤ |v - u| * M := by
  rw [abs_le,neg_le]
  constructor
  · rw [neg_sub,abs_sub_comm]
    refine (upper hA hx hv hu C).trans ((le_abs_self _).trans ?_)
    rw [abs_mul]
    exact mul_le_mul_of_nonneg_left hr (abs_nonneg _)
  refine (upper hA hx hu hv C).trans ((le_abs_self _).trans ?_)
  rw [abs_mul]
  exact mul_le_mul_of_nonneg_left hs (abs_nonneg _)

def factor (d B : ℝ) := 1+2*B/d

def cap (d B a M : ℝ) := M+B*factor d B*(M/a)

theorem slope_bound (hA : 0 < A) (hd : 0 < d) (ha : 0 < a) (hM : 0 < M)
    (hx : ∀ j < n, 0 < x j) (hz : ∀ j < n, 0 < x j + z)
    (hv : ∀ j < n, d ≤ x j + v)
    (hs : slope n x A C z = 0) (hm : |slope n x A C 0| ≤ M)
    (hza : a ≤ |z|) (hzb : |z| ≤ B) (hvb : |v| ≤ B) :
    |slope n x A C v| ≤ cap d B a M := by
  have hB := (ha.trans_le hza).trans_le hzb
  have hF : 0 < factor d B := by unfold factor; positivity
  let U := fun y : ℝ ↦ ∑ j ∈ Finset.range n, (x j*(x j+y))⁻¹
  have hz₀ : A*U z ≤ M/a := by
    have hh := change_eq hA hx hz C
    rw [hs,sub_zero] at hh
    rw [le_div_iff₀ ha,mul_right_comm]
    have hn : 0 ≤ U z := Finset.sum_nonneg fun j hj ↦ (inv_pos.mpr (mul_pos
      (hx j (Finset.mem_range.mp hj)) (hz j (Finset.mem_range.mp hj)))).le
    exact (mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hza hA.le) hn).trans
      (hh.symm.le.trans hm)
  have hUV : U v ≤ factor d B * U z := by
    unfold U
    rw [Finset.mul_sum]
    apply Finset.sum_le_sum
    intro j hj
    have hj' := Finset.mem_range.mp hj
    have h₁ := hx j hj'
    have h₂ := hz j hj'
    have h₃ := hd.trans_le (hv j hj')
    have hxz : x j + z ≤ factor d B*(x j + v) := by
      unfold factor
      have hi := mul_le_mul_of_nonneg_left (hv j hj') (by positivity : 0 ≤ 2*B/d)
      rw [div_mul_cancel₀ _ hd.ne'] at hi
      linarith [(abs_le.mp hzb).2,(abs_le.mp hvb).1]
    rw [← one_div,← div_eq_mul_inv,div_le_div_iff₀ (by positivity) (by positivity)]
    nlinarith only [mul_le_mul_of_nonneg_left hxz h₁.le]
  have he : |slope n x A C 0 - slope n x A C v| ≤ B*factor d B*(M/a) := by
    rw [change_eq hA hx (fun j hj ↦ hd.trans_le (hv j hj)) C]
    calc
      _ ≤ A*|v| * (factor d B * U z) := mul_le_mul_of_nonneg_left hUV (by positivity)
      _ = (|v| * factor d B)*(A*U z) := by ring
      _ ≤ (|v| * factor d B)*(M/a) := mul_le_mul_of_nonneg_left hz₀ (by positivity)
      _ ≤ _ := mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_right hvb hF.le) (by positivity)
  rw [abs_sub_comm] at he
  unfold cap
  linarith [(abs_sub_abs_le_abs_sub _ _).trans he]

theorem close (hA : 0 < A) (hd : 0 < d) (ha : 0 < a) (hM : 0 < M)
    (hx : ∀ j < n, 2 * d ≤ x j) (hz : ∀ j < n, 2 * d ≤ x j + z)
    (hs : slope n x A C z = 0) (hm : |slope n x A C 0| ≤ M)
    (hza : a ≤ |z|) (hzb : |z| ≤ B) (hu : u = 0 ∨ u = z)
    (hvu : |v - u| ≤ d) (hvu' : |v - u| ≤ 1) :
    |height n x A C v - height n x A C u| ≤ |v - u| * cap d (B+1) a M := by
  have h₀ (j) (hj : j < n) : 0 < x j := by linarith [hx j hj]
  have h₁ (j) (hj : j < n) : 0 < x j + z := by linarith [hz j hj]
  have h₂ (j) (hj : j < n) : 2 * d ≤ x j + u := by
    rcases hu with rfl|rfl
    · simpa using hx j hj
    exact hz j hj
  have h₃ (j) (hj : j < n) : d ≤ x j + v := by linarith [h₂ j hj,(abs_le.mp hvu).1]
  have hB := (ha.trans_le hza).trans_le hzb
  have hu' : |u| ≤ B := by
    rcases hu with rfl|rfl
    · simpa using hB.le
    exact hzb
  have hvb : |v| ≤ B+1 := by linarith [(abs_sub_abs_le_abs_sub v u).trans hvu']
  apply height_diff hA h₀ (fun j hj ↦ by linarith [h₂ j hj]) (fun j hj ↦ hd.trans_le (h₃ j hj))
  · exact slope_bound hA hd ha hM h₀ h₁ (fun j hj ↦ by linarith [h₂ j hj])
      hs hm hza (by linarith) (by linarith)
  exact slope_bound hA hd ha hM h₀ h₁ h₃ hs hm hza (by linarith) hvb

end PeakControl

end Asymptotics.FKMLContact
