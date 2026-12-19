module

public import Asymptotics.Families.GB2CubicShift
public import Asymptotics.Chaining.SumModulus

set_option linter.style.header false

/-! # Two moment scales for translated GB2 layers

When the join and width range over a rectangle of size r, the change
of variable in the observation supplies an extra factor r in both
moments. Thus the centered sum has fourth moment of order n r^5 plus
n² r^6, uniformly bounded on the cube-root scale.

## Deviations

Only the unweighted smoothing profile is summed. The two rates enter
through the true sampling law.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory
open scoped NNReal ENNReal
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift Chaining
noncomputable section

def moving (r : ℝ) (p : Box) (x : ℝ) := layer (r * wid p) (x - r * loc p)

def varianceBound (A B : ℝ) := peak A B * lip^2 * ∫ x : ℝ, exp (-|x|/1)

variable {A B r : ℝ}

theorem vb_nonneg (hA : 0 < A) (hB : 0 < B) : 0 ≤ varianceBound A B := by
  unfold varianceBound peak
  positivity

theorem moving_scale (hr : 0 < r) (p : Box) (x : ℝ) :
    moving r p (r*x) = r * profile p x := by
  unfold moving profile
  rw [← mul_sub, layer_scale hr]

theorem moving_lip (hr : 0 < r) (p q : Box) (x : ℝ) :
    |moving r p x - moving r q x| ≤ r * lip * dist p q := by
  have h := (profile_diff p q (x/r)).trans (mul_le_of_le_one_right
    (mul_nonneg lip_pos.le dist_nonneg)
    (exp_le_one_iff.mpr (div_nonpos_of_nonpos_of_nonneg (by simp) (by norm_num))))
  have hh := mul_le_mul_of_nonneg_left h hr.le
  rwa [← abs_of_pos hr, ← abs_mul, abs_of_pos hr, mul_sub, ← moving_scale hr,
    ← moving_scale hr, mul_div_cancel₀ _ hr.ne', ← mul_assoc] at hh

theorem moving_meas (r : ℝ) (p : Box) : Measurable (moving r p) :=
  (layer_measurable _).comp (measurable_id.sub_const _)

theorem moving_four (hA : 0 < A) (hB : 0 < B) (hr : 0 < r) (p : Box) :
    MemLp (moving r p) 4 (law A B) := by
  let _ := probability hA hB
  have hw := mul_nonneg hr.le (box_bounds p).2.1
  refine MemLp.of_bound (moving_meas _ _).aestronglyMeasurable (r * wid p) ?_
  filter_upwards with x
  unfold moving
  rw [norm_of_nonneg (layer_bounds hw _).1]
  exact (layer_bounds hw _).2

theorem moving_second (hA : 0 < A) (hB : 0 < B) (hr : 0 < r) (p q : Box) :
    (∫ x, (moving r p x - moving r q x)^2 ∂law A B) ≤
      r^3 * varianceBound A B * dist p q ^ 2 := by
  let g x := (profile p x - profile q x)^2
  rw [substitute A B hr _ g (by intro x; simp only [g, moving_scale hr, ← mul_sub, mul_pow]),
    mul_assoc]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  have hp : 0 < peak A B := by unfold peak; positivity
  let c := peak A B * (lip * dist p q)^2
  refine (integral_mono_of_nonneg (ae_of_all _ fun x ↦
    mul_nonneg (exp_pos _).le (sq_nonneg _)) ((exp_integrable one_pos).const_mul c) ?_).trans ?_
  · filter_upwards with x
    dsimp only [c, g]
    rw [mul_assoc (peak A B)]
    apply mul_le_mul (density_le hA hB _) _ (sq_nonneg _) hp.le
    have h := pow_le_pow_left₀ (abs_nonneg _) (profile_diff p q x) 2
    rwa [sq_abs, mul_pow, ← exp_nat_mul,
      show ((2 : ℕ) : ℝ) * (-|x|/2) = -|x|/1 by push_cast; ring] at h
  · rw [integral_const_mul]
    unfold c varianceBound
    exact le_of_eq (by ring)

theorem moving_fourth (hA : 0 < A) (hB : 0 < B) (hr : 0 < r) (p q : Box) :
    (∫ x, (moving r p x - moving r q x)^4 ∂law A B) ≤
      r^5 * (lip^2 * varianceBound A B) * dist p q ^ 4 := by
  let _ := probability hA hB
  let g x := moving r p x - moving r q x
  have hg : MemLp g 4 (law A B) := (moving_four hA hB hr p).sub (moving_four hA hB hr q)
  let c := (r * lip * dist p q)^2
  refine (integral_mono (integrable_pow_of_memLp hg 4 (by norm_num))
    ((integrable_pow_of_memLp hg 2 (by norm_num)).const_mul c) ?_).trans ?_
  · intro x
    have h : g x ^ 2 ≤ c := by
      rw [← sq_abs]
      exact pow_le_pow_left₀ (abs_nonneg _) (moving_lip hr p q x) 2
    exact (show g x ^ 4 = g x ^ 2 * g x ^ 2 by ring).le.trans
      (mul_le_mul_of_nonneg_right h (sq_nonneg _))
  · rw [integral_const_mul]
    exact (mul_le_mul_of_nonneg_left (moving_second hA hB hr p q) (sq_nonneg _)).trans_eq
      (by ring)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
theorem moving_continuous (hA : 0 < A) (hB : 0 < B) (hr : 0 < r)
    (sample : IIDSample P (law A B)) (n : ℕ) (w : Ω) :
    Continuous (fun p ↦ localEmpiricalSum sample (moving r) n p w) := by
  let _ := probability hA hB
  let L : ℝ≥0 := ⟨r * lip, mul_nonneg hr.le lip_pos.le⟩
  have hc (x) : LipschitzWith L (fun p ↦ moving r p x) :=
    lipschitzWith_iff_dist_le_mul.mpr fun p q ↦ moving_lip hr p q x
  have hm : LipschitzWith L (fun p ↦ ∫ x, moving r p x ∂law A B) := by
    apply lipschitzWith_iff_dist_le_mul.mpr
    intro p q
    rw [dist_eq_norm, ← integral_sub ((moving_four hA hB hr p).integrable (by norm_num))
      ((moving_four hA hB hr q).integrable (by norm_num))]
    exact (norm_integral_le_of_norm_le_const (ae_of_all _ (moving_lip hr p q))).trans
      (by simp only [probReal_univ, mul_one]; exact le_rfl)
  exact continuous_finsetSum _ fun i _ ↦ (hc (sample.obs i w)).continuous.sub hm.continuous

end
end Asymptotics.GB2Cubic
end
