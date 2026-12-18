module

public import Asymptotics.Families.TukeyAliasStationary
import all Asymptotics.Families.TukeyLambdaHeld
import all Asymptotics.Families.TukeyLambdaBase
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The binding observation determines the endpoint score

## Deviations

A single bound handles both orientations and both location masks. Its
error is deterministic given a bound on local shape and the normalized
spacing sum. Contact on the uniform branch is exact.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

variable {n : ℕ} {s x a r d t K : ℝ} {held right : Bool}

variable {k : ℕ} {e : Fin k ↪ Fin 3} {μ b m : ℝ} {X U : ℕ → ℝ} {q : V}

theorem clearance_nonneg (hm : held = true → m = 0) {u : ℝ}
    (hx : |2 * u - 1 - m| ≤ r) :
    0 ≤ clearanceAt held right m r (distance held right u) := by
  cases held
  · cases right <;> norm_num [clearanceAt, width, offset, distance] <;>
      linarith [(abs_le.mp hx).1, (abs_le.mp hx).2]
  rw [hm rfl, sub_zero] at hx
  simp [clearanceAt, width, offset, distance]
  linarith

theorem clearance_contact (hb : 0 < b) (hU : ∀ i, 2 * U i - 1 = (X i - μ) / b)
    (hq : q = candidate μ b m r 1) (hc : Contacts e n X q)
    (hm : tied e = true → m = 0) (hr : 0 < r) (right : Bool) :
    ∃ i : Fin n, clearanceAt (tied e) right m r (distance (tied e) right (U i)) = 0 := by
  have hL (i) (hi : X i = q 0 - q 1) : 2*U i-1 = m-r := by
    rw [hU, hi, hq]
    change (μ+b*m-b*r*1-μ)/b = _
    field_simp; ring
  have hR (i) (hi : X i = q 0 + q 1) : 2*U i-1 = m+r := by
    rw [hU, hi, hq]
    change (μ+b*m+b*r*1-μ)/b = _
    field_simp; ring
  by_cases he : 0 ∈ range e
  · have ht : tied e = false := by simp [tied, he]
    rw [ht]
    cases right
    · obtain ⟨i,hi,h⟩ := (hc.2 he).1
      refine ⟨⟨i,hi⟩, ?_⟩
      simp [clearanceAt, width, offset, distance]
      linarith [hL i h]
    obtain ⟨i,hi,h⟩ := (hc.2 he).2
    refine ⟨⟨i,hi⟩, ?_⟩
    simp [clearanceAt, width, offset, distance]
    linarith [hR i h]
  have ht := tied_iff.mpr he
  rw [ht]
  rcases hc.1 with ⟨i,hi,h⟩|⟨i,hi,h⟩
  · refine ⟨⟨i,hi⟩, ?_⟩
    simp [clearanceAt, width, offset, distance, hL i h, hm ht, abs_of_pos hr]
  refine ⟨⟨i,hi⟩, ?_⟩
  simp [clearanceAt, width, offset, distance, hR i h, hm ht, abs_of_pos hr]

theorem Sparse.contact (H : Sparse n (fun i ↦ distance (tied e) right (U i)) d a)
    (hb : 0 < b) (hU : ∀ i, 2 * U i - 1 = (X i - μ) / b)
    (hq : q = candidate μ b m r 1) (hc : Contacts e n X q)
    (hm : tied e = true → m = 0) (hr : 0 < r)
    (hi : ∀ i : Fin n, |2 * U i - 1 - m| ≤ r) :
    clearanceAt (tied e) right m r d = 0 := by
  obtain ⟨_, j, hj, hg, _⟩ := H
  obtain ⟨i, he⟩ := clearance_contact hb hU hq hc hm hr right
  have h : d ≤ distance (tied e) right (U i) := by
    by_cases hij : i = j
    · exact hij.symm ▸ hj.ge
    exact (sub_pos.mp (hg i (Finset.mem_erase.mpr ⟨hij, Finset.mem_univ _⟩))).le
  apply le_antisymm
  · apply le_trans _ he.le
    unfold clearanceAt
    exact add_le_add_left (mul_le_mul_of_nonneg_left h (by cases tied e <;> norm_num [width])) _
  rw [← hj]
  exact clearance_nonneg hm (hi j)

theorem Sparse.inward (H : Sparse n (fun i ↦ distance held right (U i)) d a)
    (hs : s ∈ Ico (1 / 2 : ℝ) 1) (hm : held = true → m = 0)
    (hr : 0 < r) (hr' : r ≤ 2) (hm' : |m| ≤ 1 / 2)
    (hi : ∀ i : Fin n, |2 * U i - 1 - m| < r)
    (hw : IsLocalMax (axisLog held right s m r U n) 0) :
    let x := clearanceAt held right m r d / r
    x ∈ Ioo (0:ℝ) 2 ∧
      |slope s x - n * rate held| ≤ 4*(1-s) + 8*(1-s)*(a*(n*√(n:ℝ))) := by
  intro x
  let y := fun i : Fin n ↦ position held right m r (U i)
  have hx (i : Fin n) : y i ∈ Ioo (0:ℝ) 2 := position_mem hm (hi i)
  have hv : x ≤ 1 := by
    unfold x
    rw [div_le_iff₀ hr]
    cases held <;> cases right <;> norm_num [clearanceAt, width, offset] <;>
      linarith [H.1, (abs_le.mp hm').1, (abs_le.mp hm').2]
  have hy : held = true → ∀ i, y i ≤ 1 := by
    rintro rfl i
    exact position_folded hr
  have hb (i : Fin n) (he : distance held right (U i) = d) : y i = x ∧ y i ≤ 1 := by
    have hj : y i = x := by unfold y position; rw [he]
    exact ⟨hj, hj.le.trans hv⟩
  have hg (i : Fin n) : distance held right (U i) - d ≤ 2*y i := by
    obtain ⟨j, hj, hp, _⟩ := H.2
    have hp' := clearance_nonneg (right := right) hm (hi j).le
    change distance held right (U j) = d at hj
    rw [hj] at hp'
    have hD : 0 ≤ distance held right (U i)-d := by
      by_cases h : i = j
      · rw [h, hj, sub_self]
      exact (hp i (Finset.mem_erase.mpr ⟨h, Finset.mem_univ _⟩)).le
    have hW : 1 ≤ width held := by cases held <;> norm_num [width]
    have he : y i*r = clearanceAt held right m r (distance held right (U i)) :=
      div_mul_cancel₀ _ hr.ne'
    unfold clearanceAt at hp' he
    linarith only [hp', he, mul_le_mul_of_nonneg_right hW hD,
      mul_le_mul_of_nonneg_left hr' (hx i).1.le]
  exact sparse_force H hs hx hy hb hg (axis_equation hs hr hx hw)

theorem binding (he : 1 ∈ range e) (he' : 2 ∈ range e)
    (hb : 0 < b) (hU : ∀ i, 2 * U i - 1 = (X i - μ) / b)
    (hn : 0 < n) (ha : 0 < a) (ha' : a ≤ 1 / 2)
    (hw : wins e μ b X n q) (hl : Localized μ b a n X q)
    (hc : q 2 = 1 → Contacts e n X q) (hk : localShape n (q 2) ≤ K)
    (H : Sparse n (fun i ↦ distance (tied e) right (U i)) d a) :
    let m := (q 0-μ)/b
    let r := q 1/q 2/b
    Balance (size (tied e)) (√(n:ℝ)) ((4+8*K)*a) (q 2) r
      (clearanceAt (tied e) right m r d) := by
  intro m r
  have hr0 : |r-1| < a := hl.radius
  have hr : 0 < r := by linarith [(abs_lt.mp hr0).1]
  have hm : tied e = true → m = 0 := by
    intro hd
    have hh := hw.1.2
    rw [slice, Held.chart_range] at hh
    have h0 : q 0 = μ := hh 0 (tied_iff.mp hd)
    simp [m, h0]
  have hv (i) : |2*U i-1-m| = |X i-q 0|/b := by
    rw [hU, show (X i-μ)/b - m = (X i-q 0)/b by unfold m; ring,
      abs_div, abs_of_pos hb]
  have hq : q = candidate μ b m r (q 2) := by
    have hp := hl.shape.1
    ext i
    fin_cases i
    · change q 0 = μ + b*m
      unfold m; field_simp; ring
    · change q 1 = b*r*q 2
      unfold r; field_simp
    · rfl
  have hinner (hs : q 2 < 1) := by
    have hi (i : Fin n) : |2*U i-1-m| < r := by
      rw [hv]
      exact div_lt_div_of_pos_right (hl.interior hs i i.2) hb
    have hs' : q 2 ∈ Ico (1/2:ℝ) 1 := ⟨by linarith [hl.inward], hs⟩
    have hh : wins e μ b X n (candidate μ b m r (q 2)) := (congrArg (wins e μ b X n) hq).mp hw
    exact H.inward hs' hm hr (by linarith [(abs_lt.mp hr0).2])
      (hl.location.le.trans ha') hi (axis_local he he' hb hU hs' hm hr hi hh right)
  refine ⟨fun h ↦ ?_, fun h ↦ (hinner h).1, fun h ↦ ?_⟩
  · have hq' : q = candidate μ b m r 1 := hq.trans (by rw [h])
    apply H.contact hb hU hq' (hc h) hm hr
    intro i
    rw [hv]
    exact div_le_div_of_nonneg_right (hl.supported i i.2) hb.le
  exact force_accuracy (Nat.cast_pos.mpr hn) ha.le hk hl.inward.le (hinner h).2

end Asymptotics.TukeyLambdaRegular.Alias
end
end
