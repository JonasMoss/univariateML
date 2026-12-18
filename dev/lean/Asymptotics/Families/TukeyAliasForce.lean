module

public import Asymptotics.Families.TukeyAliasSpacings
import all Asymptotics.Families.TukeyAliasClearance
import all Asymptotics.Families.TukeyFractionalResidual
import all Asymptotics.Families.TukeyCriticalLocation
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Effect of moving an endpoint group on the Tukey score

## Deviations

The location constraint determines the coefficient of the radius change.
For a single moving endpoint the opposite singularity cancels against
the affine derivative. For tied endpoints the observation is folded.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

variable {n : ℕ} {s x a r d t K : ℝ} {held right : Bool}

def rate (held : Bool) := size held / 2

def force (held : Bool) (s x : ℝ) := (1-rate held*x)*slope s x

theorem slope_limits (hs : s ∈ Ico (1 / 2 : ℝ) 1) (hx : x ∈ Ioo (0 : ℝ) 2) :
    x*slope s x ≤ 4*(1-s) ∧ -(4*(1-s)) ≤ (2-x)*slope s x := by
  have hp : 0 < s := by linarith [hs.1]
  have hy : 2-x ∈ Ioo (0:ℝ) 2 := ⟨by linarith [hx.2], by linarith [hx.1]⟩
  have he : slope s (2-x) = -slope s x := by
    unfold slope
    rw [← subuniformPhysicalScore_eq hp hs.2 hy, ← subuniformPhysicalScore_eq hp hs.2 hx]
    exact subuniformPhysicalScore_reflect hp hs.2 hx
  have h : 2*(1-s)/s ≤ 4*(1-s) := by
    rw [div_le_iff₀ hp]
    nlinarith [hs.1, hs.2]
  have hb := (slope_bound hp hs.2 hy).trans h
  rw [he] at hb
  exact ⟨(slope_bound hp hs.2 hx).trans h, by linarith⟩

theorem slope_near (hs : s ∈ Ico (1 / 2 : ℝ) 1) (hx : x ∈ Ioo (0 : ℝ) 2) (h : x ≤ 1) :
    |x*slope s x| ≤ 4*(1-s) := by
  obtain ⟨hl, hr⟩ := slope_limits hs hx
  refine abs_le.mpr ⟨?_, hl⟩
  rcases le_total 0 (slope s x) with hp|hp
  · linarith [mul_nonneg hx.1.le hp, hs.2]
  nlinarith

theorem force_bound (hs : s ∈ Ico (1 / 2 : ℝ) 1) (hx : x ∈ Ioo (0 : ℝ) 2)
    (hy : held = true → x ≤ 1) : |force held s x| * x ≤ 4*(1-s) := by
  rw [← show |force held s x * x| = |force held s x| * x by rw [abs_mul, abs_of_pos hx.1]]
  cases held
  · obtain ⟨hl, hr⟩ := slope_limits hs hx
    change |(1-1/2*x)*slope s x*x| ≤ _
    refine abs_le.mpr ⟨?_, ?_⟩
    · linarith only [mul_le_mul_of_nonneg_right hr hx.1.le,
        mul_nonneg (sub_nonneg.mpr hs.2.le) (sub_nonneg.mpr hx.2.le)]
    linarith only [mul_le_mul_of_nonneg_left hl (sub_nonneg.mpr hx.2.le),
      mul_nonneg (sub_nonneg.mpr hs.2.le) hx.1.le]
  · have h := hy rfl
    rw [force, show rate true = 1 by norm_num [rate, size], one_mul, mul_assoc,
      mul_comm (slope s x), abs_mul, abs_of_nonneg (sub_nonneg.mpr h)]
    exact (mul_le_of_le_one_left (abs_nonneg _) (by linarith [hx.1])).trans (slope_near hs hx h)

theorem force_main (hs : s ∈ Ico (1 / 2 : ℝ) 1) (hx : x ∈ Ioo (0 : ℝ) 2) (h : x ≤ 1) :
    |slope s x - force held s x| ≤ 4*(1-s) := by
  rw [show slope s x - force held s x = rate held * (x*slope s x) by unfold force; ring, abs_mul]
  exact (mul_le_of_le_one_left (abs_nonneg _) (by cases held <;> norm_num [rate, size])).trans
    (slope_near hs hx h)

theorem force_other (hs : s ∈ Ico (1 / 2 : ℝ) 1) (hx : x ∈ Ioo (0 : ℝ) 2)
    (hy : held = true → x ≤ 1) {g : ℝ} (hg : 0 < g) (hd : g ≤ 2 * x) :
    |force held s x| ≤ 8*(1-s)*g⁻¹ := by
  rw [← div_eq_mul_inv, le_div_iff₀ hg]
  linarith only [force_bound hs hx hy, mul_le_mul_of_nonneg_left hd (abs_nonneg (force held s x))]

theorem sparse_force {D y : Fin n → ℝ} (H : Sparse n D d a)
    (hs : s ∈ Ico (1 / 2 : ℝ) 1) (hx : ∀ i, y i ∈ Ioo (0 : ℝ) 2)
    (hy : held = true → ∀ i, y i ≤ 1) (hb : ∀ i, D i = d → y i = x ∧ y i ≤ 1)
    (hg : ∀ i, D i - d ≤ 2 * y i)
    (he : ∑ i, force held s (y i) = n * rate held) :
    x ∈ Ioo (0:ℝ) 2 ∧
    |slope s x - n * rate held| ≤ 4 * (1 - s) + 8 * (1 - s) * (a * (n * √(n : ℝ))) := by
  obtain ⟨_, j, hj, hp, hm⟩ := H
  obtain ⟨hj', hj1⟩ := hb j hj
  subst x
  refine ⟨hx j, ?_⟩
  have hn : 0 ≤ 8*(1-s) := by linarith [hs.2]
  have ht : |∑ i ∈ Finset.univ.erase j, force held s (y i)| ≤ 8*(1-s)*(a*(n*√(n : ℝ))) := by
    apply (Finset.abs_sum_le_sum_abs _ _).trans
    apply le_trans _ (mul_le_mul_of_nonneg_left hm hn)
    rw [Finset.mul_sum]
    exact Finset.sum_le_sum fun i hi ↦ force_other hs (hx i) (fun h ↦ hy h i) (hp i hi) (hg i)
  rw [← he, ← Finset.add_sum_erase _ _ (Finset.mem_univ j), ← sub_sub]
  exact (abs_sub _ _).trans (add_le_add (force_main hs (hx j) hj1) ht)

theorem force_accuracy (hn : 0 < (n : ℝ)) (ha : 0 ≤ a)
    (hs : localShape n s ≤ K) (hl : 1 - s ≤ a)
    (he : |slope s x - n * rate held| ≤ 4 * (1 - s) + 8 * (1 - s) * (a * (n * √(n : ℝ)))) :
    |slope s x / (√(n : ℝ))^2 - size held / 2| ≤ (4+8*K)*a := by
  have hn' : (1:ℝ) ≤ n := by exact_mod_cast Nat.succ_le_of_lt (Nat.cast_pos.mp hn)
  rw [Real.sq_sqrt hn.le, div_sub' hn.ne', abs_div, abs_of_pos hn, div_le_iff₀ hn]
  unfold localShape at hs
  unfold rate at he
  linarith only [he, hl, mul_le_mul_of_nonneg_left hn' ha,
    mul_le_mul_of_nonneg_right hs (mul_nonneg ha hn.le)]

end Asymptotics.TukeyLambdaRegular.Alias
end
end
