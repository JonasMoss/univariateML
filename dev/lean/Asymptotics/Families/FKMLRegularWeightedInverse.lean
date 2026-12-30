module

public import Asymptotics.Families.FKMLRegularRemainder
import all Asymptotics.Families.FKMLRegularInverse
import all Asymptotics.Families.FKMLRegularRemainder
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A movable center for regular FKML scores

The weight pays for both logarithms and the change in quantile divided
by the distance to the nearer probability endpoint times the slope.
These pointwise constants work throughout the closed shape square.

## Deviations
The step has to be small in the weighted norm. No assertion of a
uniform L² bound over the full square is made.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal RealInnerProductSpace
namespace Asymptotics.FKMLRegular.Window

variable {q : Chart} {a b p u v E W : ℝ} {h : ScoreSpace}

def Ready (a b p W : ℝ) :=
  1 + |log p| ≤ W ∧ 1 + |log (1 - p)| ≤ W ∧
    4 * drift a b p ≤ W * min p (1 - p) * slopeQ a b p

private theorem lower_term {l x r : ℝ} (hp : 0 < p) (hu : 0 < u)
    (ha : |a - 1| ≤ 2) (hl : |l| ≤ r) (hx : |x| ≤ r)
    (hr : r * (1 + |log p|) ≤ E) (he : E ≤ 1 / 100) (hd : |log u - log p| ≤ E) :
    p ^ (a - 1) / 2 ≤ exp l * u ^ (a + x - 1) := by
  have hh := (abs_le.mp (exponent_bound ha hl hx hr (by linarith) hd)).1
  have hg := Real.add_one_le_exp (l + log u * (a + x - 1) - log p * (a - 1))
  rw [exp_sub, exp_add, ← rpow_def_of_pos hu, ← rpow_def_of_pos hp] at hg
  have hf : 1 / 2 ≤ exp l * u ^ (a + x - 1) / p ^ (a - 1) := by linarith
  linarith only [(le_div_iff₀ (by positivity : 0 < p ^ (a - 1))).mp hf]

private theorem bracketed {r : ℝ} (hp : p ∈ Ioo (0 : ℝ) 1)
    (hr : 0 ≤ r) (hr' : r ≤ 1 / 2)
    (hu : u ∈ Icc (p - r * min p (1 - p)) (p + r * min p (1 - p))) :
    u ∈ Ioo (0 : ℝ) 1 ∧ |log u - log p| ≤ 2 * r ∧
      |log (1 - u) - log (1 - p)| ≤ 2 * r := by
  have hp' := sub_pos.mpr hp.2
  have h₁ := mul_le_mul_of_nonneg_left (min_le_left p (1 - p)) hr
  have h₂ := mul_le_mul_of_nonneg_left (min_le_right p (1 - p)) hr
  have h₃ : 0 < u := by nlinarith [hu.1, hp.1]
  have h₄ : 0 < 1 - u := by nlinarith [hu.2]
  refine ⟨⟨h₃, sub_pos.mp h₄⟩, log_relative hp.1 h₃ hr hr' ?_, log_relative hp' h₄ hr hr' ?_⟩
  all_goals rw [abs_le]; constructor <;> linarith [hu.1, hu.2]

private theorem solve {F g : ℝ → ℝ} {L d x : ℝ} (hd : 0 ≤ d)
    (hf : ∀ y ∈ Icc (p - d) (p + d), HasDerivAt F (g y) y ∧ L ≤ g y)
    (hx : |F p - x| ≤ L * d) : ∃ u ∈ Icc (p - d) (p + d), F u = x := by
  have hc : ContinuousOn F (Icc (p - d) (p + d)) :=
    fun y hy ↦ (hf y hy).1.continuousAt.continuousWithinAt
  have aux (a b : ℝ) (hab : a ≤ b) (hs : Icc a b ⊆ Icc (p - d) (p + d)) :
      L * (b - a) ≤ F b - F a := by
    rcases hab.eq_or_lt with he | he
    · simp [he]
    obtain ⟨z, hz, heq⟩ := exists_hasDerivAt_eq_slope F g he (hc.mono hs)
      (fun y hy ↦ (hf y (hs (Ioo_subset_Icc_self hy))).1)
    rw [eq_div_iff (sub_pos.mpr he).ne'] at heq
    exact (mul_le_mul_of_nonneg_right (hf z (hs (Ioo_subset_Icc_self hz))).2
      (sub_nonneg.mpr hab)).trans_eq heq
  have h₁ := aux (p - d) p (by linarith) (Icc_subset_Icc le_rfl (by linarith))
  have h₂ := aux p (p + d) (by linarith) (Icc_subset_Icc (by linarith) le_rfl)
  exact intermediate_value_Icc (by linarith : p - d ≤ p + d) hc
    (show x ∈ Icc _ _ from by rw [abs_le] at hx; constructor <;> linarith)


theorem inverse (hq : q ∈ domain) (hp : p ∈ Ioo (0 : ℝ) 1)
    (hw : Ready q.2.1 q.2.2 p W) (he : ‖h‖ * W ≤ 1 / 100) :
    inverseAt q h p (‖h‖ * W) := by
  let E := ‖h‖ * W
  let d := E / 2 * min p (1 - p)
  let F := trial q.2.1 q.2.2 (h 0) (h 1) (h 2) (h 3)
  let g := fun u ↦ exp (h 1) * slopeQ (q.2.1 + h 2) (q.2.2 + h 3) u
  have hw₀ : 0 < W := lt_of_lt_of_le (by positivity) hw.1
  have h₀ : 0 ≤ E := mul_nonneg (norm_nonneg _) hw₀.le
  have h₁ : E ≤ 1 / 100 := he
  have hf (a : ℝ) (ha : a ∈ Icc (-1 : ℝ) 1) : |a - 1| ≤ 2 := by
    rw [abs_le]; constructor <;> linarith [ha.1, ha.2]
  have hp' := sub_pos.mpr hp.2
  have hl := mul_le_mul_of_nonneg_left hw.1 (norm_nonneg h)
  have hr := mul_le_mul_of_nonneg_left hw.2.1 (norm_nonneg h)
  have near (u : ℝ) (hu : u ∈ Icc (p - d) (p + d)) :
      u ∈ Ioo (0 : ℝ) 1 ∧ |log u - log p| ≤ E ∧ |log (1 - u) - log (1 - p)| ≤ E := by
    simpa only [show 2 * (E / 2) = E by ring] using
      bracketed hp (div_nonneg h₀ (by norm_num : (0 : ℝ) ≤ 2)) (by linarith) hu
  have hd : 0 ≤ d := mul_nonneg (div_nonneg h₀ (by norm_num : (0 : ℝ) ≤ 2)) (le_min hp.1.le hp'.le)
  have hf' (u : ℝ) (hu : u ∈ Icc (p - d) (p + d)) :
      HasDerivAt F (g u) u ∧ slopeQ q.2.1 q.2.2 p / 2 ≤ g u := by
    obtain ⟨hi, hl', hr'⟩ := near u hu
    refine ⟨trial_deriv _ _ _ _ _ _ hi, ?_⟩
    simp only [g, slopeQ, add_div, mul_add]
    exact add_le_add
      (lower_term hp.1 hi.1 (hf _ hq.2.1) (PiLp.norm_apply_le h 1) (PiLp.norm_apply_le h 2)
        hl he hl')
      (lower_term hp' (sub_pos.mpr hi.2) (hf _ hq.2.2) (PiLp.norm_apply_le h 1)
        (PiLp.norm_apply_le h 3) hr he hr')
  have hx : |F p - quantile q.2.1 q.2.2 p| ≤ slopeQ q.2.1 q.2.2 p / 2 * d := by
    apply (drift_bound hp _ _ (PiLp.norm_apply_le h 0) (PiLp.norm_apply_le h 1)
      (PiLp.norm_apply_le h 2) (PiLp.norm_apply_le h 3) (by linarith) (by linarith)).trans
    unfold d E
    linarith only [mul_le_mul_of_nonneg_left hw.2.2 (norm_nonneg h)]
  obtain ⟨u, hu, heq⟩ := solve hd hf' hx
  refine ⟨u, (near u hu).1, ?_, (near u hu).2⟩
  unfold F trial quantile at heq
  simp only [physical, move]
  linear_combination q.1.2 * heq


theorem residual_estimate (hq : q ∈ domain) (hp : p ∈ Ioo (0 : ℝ) 1)
    (hw : Ready q.2.1 q.2.2 p W) (he : ‖h‖ * W ≤ 1 / 100) :
    |residual q h p| ≤ 181 * (‖h‖ * W) ^ 2 := by
  have hf (a : ℝ) (ha : a ∈ Icc (-1 : ℝ) 1) : |a - 1| ≤ 2 := by
    rw [abs_le]; constructor <;> linarith [ha.1, ha.2]
  apply residual_bound hq.1 hp (hf _ hq.2.1) (hf _ hq.2.2) (inverse hq hp hw he)
    (mul_le_mul_of_nonneg_left hw.1 (norm_nonneg _))
    (mul_le_mul_of_nonneg_left hw.2.1 (norm_nonneg _)) he
  have h₀ : 0 ≤ drift q.2.1 q.2.2 p := by
    have := hp.1
    have := sub_pos.mpr hp.2
    unfold drift cost
    positivity
  simp only [mul_assoc]
  apply mul_le_mul_of_nonneg_left _ (norm_nonneg _)
  linarith [hw.2.2]

private theorem small_score (hq : q ∈ domain) (hp : p ∈ Ioo (0 : ℝ) 1)
    (hw : Ready q.2.1 q.2.2 p W) (he : ‖h‖ * W ≤ 1 / 100) :
    |⟪scoreVector q.2.1 q.2.2 p, h⟫| ≤ 8 * (‖h‖ * W) := by
  have hw' : 1 ≤ W := by linarith [hw.1, abs_nonneg (log p)]
  have hn := (le_mul_of_one_le_right (norm_nonneg h) hw').trans he
  have h₀ := (le_mul_of_one_le_right (norm_nonneg h) hw')
  have hx {a x : ℝ} (ha : a ∈ Icc (-1 : ℝ) 1) (hi : Fin 4) (hl : 1 + |log x| ≤ W) :
      |a + h hi - 1| * (‖h‖ * W) + |h hi| * |log x| ≤ 4 * (‖h‖ * W) := by
    have hv : |h hi| ≤ ‖h‖ := PiLp.norm_apply_le h hi
    have hh : |a + h hi - 1| ≤ 3 := by
      rw [abs_le]; constructor <;> linarith [ha.1, ha.2, (abs_le.mp hv).1, (abs_le.mp hv).2]
    have ht := mul_le_mul hv (show |log x| ≤ W by linarith) (abs_nonneg _) (norm_nonneg _)
    linarith [mul_le_mul_of_nonneg_right hh ((norm_nonneg _).trans h₀)]
  have hl := (inverse hq hp hw he).log_bound hq.1 hp
  have ht := max_le (hx hq.2.1 2 hw.1) (hx hq.2.2 3 hw.2.1)
  have hr := residual_estimate hq hp hw he
  unfold residual at hr
  have hh := mul_le_mul_of_nonneg_left he ((norm_nonneg _).trans h₀)
  rw [abs_le] at hl hr ⊢
  constructor <;> linarith [show |h 1| ≤ ‖h‖ from PiLp.norm_apply_le h 1, norm_nonneg h]

theorem score_bound (hq : q ∈ domain) (hp : p ∈ Ioo (0 : ℝ) 1)
    (hw : Ready q.2.1 q.2.2 p W) (v : ScoreSpace) :
    |⟪scoreVector q.2.1 q.2.2 p, v⟫| ≤ 8 * (‖v‖ * W) := by
  have hc : Tendsto (fun r : ℝ ↦ ‖r • v‖ * W) (𝓝[>] 0) (𝓝 0) := by
    have hh : Continuous (fun r : ℝ ↦ ‖r • v‖ * W) := by fun_prop
    simpa using hh.continuousWithinAt (x := 0) (s := Ioi 0) |>.tendsto
  obtain ⟨r, hr, hs⟩ := (eventually_mem_nhdsWithin.and
    (hc.eventually_lt_const (by norm_num : (0 : ℝ) < 1 / 100))).exists
  have hr' : 0 < r := hr
  have hh := small_score hq hp hw hs.le
  rw [real_inner_smul_right, abs_mul, norm_smul, Real.norm_eq_abs, abs_of_pos hr'] at hh
  exact le_of_mul_le_mul_left (by linarith only [hh]) hr'

end Asymptotics.FKMLRegular.Window
