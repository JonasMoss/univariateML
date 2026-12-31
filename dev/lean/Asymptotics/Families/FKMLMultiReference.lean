module

public import Asymptotics.Families.FKMLPivotLeftPath
public import Asymptotics.Families.FKMLShiftSlope
import all Asymptotics.Families.FKMLPivotLeftPath
import all Asymptotics.Families.FKMLPivotPath
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Central score at a displaced FKML endpoint

## Deviations
Issue #114. The bound is local to the fractional tail. It is uniform in
the central direction, including directions off the constraint cone.
The two fast shape tangents span the first two central coordinates.
-/

@[expose] public section
noncomputable section
open Real Set RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {t r : ℝ}

private theorem score_split (ht : 0 < t) (r p : ℝ) (v : V) :
    ⟪score t r p, v⟫ = pivotScore true t r p * (t * v 0) +
      pivotScore false t r p * (v 1 - t * v 0) + rightScore t r p * v 2 := by
  simp [pivotScore, pivotVector, score, PiLp.inner_apply, Fin.sum_univ_succ, RCLike.inner_apply]
  field_simp
  ring

private theorem score_split_bound {p u M A B D h : ℝ} (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hM : 0 < M) (h₁ : |pivotScore true t r u - pivotScore true t r p| * M ≤ A * h)
    (h₂ : |pivotScore false t r u - pivotScore false t r p| * M ≤ B * h)
    (h₃ : |rightScore t r u - rightScore t r p| * M ≤ D * h) (v : V) :
    |⟪score t r u, v⟫ - ⟪score t r p, v⟫| * M ≤ (A + 2 * B + D) * h * ‖v‖ := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hv (i : Fin 3) : |v i| ≤ ‖v‖ := PiLp.norm_apply_le v i
  have hv₀ : |t * v 0| ≤ ‖v‖ := by
    rw [abs_mul, abs_of_pos ht0]
    exact (mul_le_of_le_one_left (abs_nonneg _) ht.2.le).trans (hv _)
  have hv₁ : |v 1 - t * v 0| ≤ 2 * ‖v‖ := by
    linarith only [abs_sub (v 1) (t * v 0),hv 1,hv₀]
  rw [score_split ht0, score_split ht0, add_sub_add_comm, add_sub_add_comm,
    ← sub_mul, ← sub_mul, ← sub_mul]
  apply (mul_le_mul_of_nonneg_right ((abs_add_le _ _).trans
    (add_le_add (abs_add_le _ _) le_rfl)) hM.le).trans
  rw [abs_mul (_ - _), abs_mul (_ - _), abs_mul (_ - _)]
  have bound {a b x y : ℝ} (ha : |a| * M ≤ x) (hb : |b| ≤ y) :
      |a| * |b| * M ≤ x * y := by
    rw [mul_right_comm]
    exact mul_le_mul ha hb (abs_nonneg _) ((mul_nonneg (abs_nonneg _) hM.le).trans ha)
  linarith only [bound h₁ hv₀, bound h₂ hv₁, bound h₃ (hv 2)]

/-- A common relative clearance at the true and reference endpoints
controls changes of all the central scores in the dual norm. -/
theorem multi_score_diff (k : Bool) (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) {c : ℝ} (hc : c ∈ Ioc (0 : ℝ) 1) :
    ∃ C > (0 : ℝ), ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) d, ∀ u ∈ Ioo (0 : ℝ) 1,
      ∀ b : ℝ, |b| ≤ d → gap t r u = pivotGap k (gap t r p) b →
      c * gap t r p ≤ gap t r p + b → ∀ v : V,
      |⟪score t r u, v⟫ - ⟪score t r p, v⟫| * (c * gap t r p / 4) ≤ C * |b| * ‖v‖ := by
  obtain ⟨A,hA,a,ha,h₁⟩ := PivotLeft.uniform_closed true ht hr
  obtain ⟨B,hB,b₀,hb₀,h₂⟩ := PivotLeft.uniform_closed false ht hr
  obtain ⟨D,hD,d₀,hd₀,h₃⟩ := shift_slope_closed ht hr
  let e := min a (min b₀ d₀)
  have he : e ∈ Ioo (0 : ℝ) 1 :=
    ⟨lt_min ha.1 (lt_min hb₀.1 hd₀), (min_le_left _ _).trans_lt ha.2⟩
  obtain ⟨δ,hδ,_,hs⟩ := path_radius_closed ht hr he
  let d := min δ (1/4)
  have hd : 0 < d := lt_min hδ.1 (by norm_num)
  refine ⟨2 * A + 2 * (2 * B) + 2 * D, by positivity, d, hd, ?_⟩
  intro p hp u hu b hb hu' hclear v
  have ht0 : 0 < t := by linarith [ht.1]
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  have hpδ : p < δ := hp.2.trans_le (min_le_left _ _)
  have hpe := hpδ.trans_le hδ.2
  obtain ⟨hge,hg1⟩ := lt_min_iff.mp (hs p ⟨hp.1,hpδ⟩)
  have hg0 : 0 < gap t r p := (rpow_pos_of_pos hp.1 t).trans_le
    (power_le_gap ht0 hr' ⟨hp.1.le,hpe.trans he.2⟩)
  obtain ⟨_,hgu,hgb⟩ := PivotLeft.gap_bounds k hc
    (show gap t r p ∈ Ioo (0 : ℝ) (1/2) from ⟨hg0,by linarith [hδ.1]⟩)
    (hb.trans (min_le_right _ _)) hclear
  rw [← hu'] at hgu hgb
  have hue : u < e := by
    have hle : u ≤ gap t r u := by
      apply le_trans _ (power_le_gap ht0 hr' ⟨hu.1.le,hu.2⟩)
      simpa using rpow_le_rpow_of_exponent_ge hu.1 hu.2.le ht.2.le
    linarith only [hle,hge,(abs_le.mp hgb).2, hb.trans (min_le_left _ _ : d ≤ δ),hg0]
  let M := c * gap t r p / 4
  have hM : 0 < M := div_pos (mul_pos hc.1 hg0) (by norm_num)
  have hMp : M ≤ gap t r p := by
    unfold M
    linarith only [mul_le_mul_of_nonneg_right hc.2 hg0.le,hg0]
  have hMu : M ≤ gap t r u := by unfold M; linarith only [hgu,mul_pos hc.1 hg0]
  have hat : e ≤ a := min_le_left _ _
  have hbt : e ≤ b₀ := (min_le_right _ _).trans (min_le_left _ _)
  have hdt : e ≤ d₀ := (min_le_right _ _).trans (min_le_right _ _)
  refine score_split_bound (A := 2 * A) (B := 2 * B) (D := 2 * D) ht hM ?_ ?_ ?_ v
  · refine (PivotLeft.ratio ht0 ha.2 hM ⟨hp.1,hpe.trans_le hat⟩ ⟨hu.1,hue.trans_le hat⟩
      hMp hMu (fun z hz ↦ (h₁ z hz).1)).trans ?_
    linarith only [mul_le_mul_of_nonneg_left hgb hA.le]
  · refine (PivotLeft.ratio ht0 hb₀.2 hM ⟨hp.1,hpe.trans_le hbt⟩ ⟨hu.1,hue.trans_le hbt⟩
      hMp hMu (fun z hz ↦ (h₂ z hz).1)).trans ?_
    linarith only [mul_le_mul_of_nonneg_left hgb hB.le]
  have hM1 : M ≤ 1 := by linarith only [hMp,hg1,hδ.1]
  apply (mul_le_of_le_one_right (abs_nonneg _) hM1).trans
  apply (h₃ p ⟨hp.1,hpe.trans_le hdt⟩ u ⟨hu.1,hue.trans_le hdt⟩).trans
  linarith only [mul_le_mul_of_nonneg_left hgb hD.le]

end Asymptotics.FKMLMixed
