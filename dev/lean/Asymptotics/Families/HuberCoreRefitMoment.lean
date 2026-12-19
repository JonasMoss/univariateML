module

public import Asymptotics.Families.HuberCoreKernel
public import Asymptotics.Families.GB2CubicShift
public import Asymptotics.Chaining.SumModulus

set_option linter.style.header false

/-! # Moving Huber cores on a planar window

Use the same join and width rectangle as for the double Pareto model.
A translated bump has spatial Lipschitz constant one and vanishes
off the doubled window. The probability of this window contributes
one extra power of the radius to every positive increment moment.

## Deviations

Only the center and width move here. The effective scale is one.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped NNReal ENNReal
namespace Asymptotics.HuberCore
open HuberLaplaceWindow LeftHuberLaplaceMoments Chaining
open GB2Cubic (Box loc wid box_bounds)
noncomputable section

attribute [local instance] LeftHuberLaplaceMoments.probability

theorem spatial {u : ℝ} (hu : 0 ≤ u) (x y : ℝ) :
    |bump u x - bump u y| ≤ |x-y| := by
  rcases hu.eq_or_lt with rfl|hu
  · simp
  let f z := max (u-|z|) 0
  have he (z) : bump u z = f z ^ 2 / (2*u) := by
    unfold f bump
    split_ifs with h
    · rw [max_eq_left (sub_nonneg.mpr h)]
    rw [max_eq_right (sub_nonpos.mpr (le_of_not_ge h))]
    simp
  have hf (z) : f z ≤ u := max_le (sub_le_self _ (abs_nonneg _)) hu.le
  have hd : |f x - f y| ≤ |x-y| := by
    refine (abs_max_sub_max_le_abs _ _ _).trans ?_
    rw [sub_sub_sub_cancel_left]
    exact (abs_abs_sub_abs_le_abs_sub y x).trans_eq (abs_sub_comm y x)
  have hp : 0 ≤ f x + f y := add_nonneg (le_max_right _ _) (le_max_right _ _)
  rw [he,he,← sub_div,show f x ^ 2 - f y ^ 2 = (f x + f y) * (f x - f y) by ring,
    abs_div,abs_mul,abs_of_nonneg hp,abs_of_pos (by positivity : 0 < 2*u),
    div_le_iff₀ (by positivity),mul_comm (f x + f y)]
  exact mul_le_mul hd (by rw [two_mul]; exact add_le_add (hf x) (hf y)) hp (abs_nonneg _)

def band (r c : ℝ) := (Icc (-r) r).indicator (fun _ : ℝ ↦ c)

theorem band_integrable (r c : ℝ) : Integrable (band r c) law :=
  (integrable_const _).indicator measurableSet_Icc

theorem band_nonneg {c : ℝ} (hc : 0 ≤ c) (r x : ℝ) : 0 ≤ band r c x :=
  indicator_nonneg (fun _ _ ↦ hc) x

theorem band_bound {r c : ℝ} (hr : 0 ≤ r) (hc : 0 ≤ c) :
    (∫ x, band r c x ∂law) ≤ r * c := by
  rw [law_integral]
  have hi : IntegrableOn (fun _ : ℝ ↦ c/2) (Icc (-r) r) volume :=
    integrableOn_const measure_Icc_lt_top.ne
  refine (integral_mono_of_nonneg (ae_of_all _ fun x ↦
    mul_nonneg (by positivity) (band_nonneg hc r x))
    ((integrable_indicator_iff measurableSet_Icc).mpr hi) ?_).trans ?_
  · filter_upwards with x
    unfold band
    by_cases hx : x ∈ Icc (-r) r
    · rw [indicator_of_mem hx,indicator_of_mem hx]
      have h := mul_le_of_le_one_left hc (exp_le_one_iff.mpr (neg_nonpos.mpr (abs_nonneg x)))
      linarith only [h]
    simp only [indicator_of_notMem hx,mul_zero,le_refl]
  · rw [integral_indicator measurableSet_Icc,setIntegral_const,smul_eq_mul,
      Real.volume_real_Icc_of_le (by linarith)]
    exact le_of_eq (by ring)

def moving (r : ℝ) (p : Box) (x : ℝ) := bump (r * wid p) (x - r * loc p)

variable {r : ℝ}

theorem moving_lip (hr : 0 < r) (p q : Box) (x : ℝ) :
    |moving r p x - moving r q x| ≤ 2 * r * dist p q := by
  have hl : |loc p - loc q| ≤ dist p q := PiLp.dist_apply_le p.val q.val 0
  have hw : |wid p - wid q| ≤ dist p q := PiLp.dist_apply_le p.val q.val 1
  have hp := mul_nonneg hr.le (box_bounds p).2.1
  have hq := mul_nonneg hr.le (box_bounds q).2.1
  have h₁ := spatial hp (x-r*loc p) (x-r*loc q)
  have h₂ := increment hp hq (x-r*loc q)
  rw [sub_sub_sub_cancel_left,abs_sub_comm (r * loc q),← mul_sub,abs_mul,abs_of_pos hr] at h₁
  rw [← mul_sub,abs_mul,abs_of_pos hr] at h₂
  refine (abs_sub_le _ (bump (r*wid p) (x-r*loc q)) _).trans ((add_le_add h₁ h₂).trans ?_)
  linarith only [mul_le_mul_of_nonneg_left hl hr.le, mul_le_mul_of_nonneg_left hw hr.le,
    mul_nonneg hr.le (dist_nonneg (x := p) (y := q))]

theorem moving_outside (hr : 0 < r) (p : Box) {x : ℝ} (hx : ¬ |x| ≤ 2 * r) :
    moving r p x = 0 := by
  rw [moving,bump,ite_eq_right]
  intro h
  apply hx
  have hm := mul_le_of_le_one_right hr.le (box_bounds p).1
  have hw := mul_le_of_le_one_right hr.le (box_bounds p).2.2
  have ht := abs_sub_abs_le_abs_sub x (r*loc p)
  rw [abs_mul,abs_of_pos hr] at ht
  linarith only [hm,hw,h,ht]

theorem moving_meas (hr : 0 < r) (p : Box) : Measurable (moving r p) :=
  (bump_obs (mul_nonneg hr.le (box_bounds p).2.1)).measurable.comp (measurable_id.sub_const _)

theorem moving_four (hr : 0 < r) (p : Box) : MemLp (moving r p) 4 law := by
  have hw := mul_nonneg hr.le (box_bounds p).2.1
  refine MemLp.of_bound (moving_meas hr _).aestronglyMeasurable (r * wid p / 2) ?_
  filter_upwards with x
  unfold moving
  rw [norm_of_nonneg (bounds hw _).1]
  exact (bounds hw _).2

theorem moving_moment (hr : 0 < r) (p q : Box) {k : ℕ} (hk : 0 < k) :
    (∫ x, |moving r p x - moving r q x|^k ∂law) ≤
      (2*r)^(k+1) * dist p q ^ k := by
  let c := (2*r*dist p q)^k
  have hc : 0 ≤ c := by unfold c; positivity
  refine (integral_mono_of_nonneg (ae_of_all _ fun _ ↦ by positivity)
    (band_integrable (2*r) c) ?_).trans ((band_bound (by positivity) hc).trans_eq ?_)
  · filter_upwards with x
    unfold band
    by_cases hx : |x| ≤ 2*r
    · rw [indicator_of_mem (abs_le.mp hx)]
      exact pow_le_pow_left₀ (abs_nonneg _) (moving_lip hr p q x) k
    rw [indicator_of_notMem (fun h ↦ hx (abs_le.mpr h)),moving_outside hr p hx,
      moving_outside hr q hx,sub_self,abs_zero,zero_pow hk.ne']
  · unfold c
    rw [mul_pow (2*r),pow_succ']
    ring

theorem moving_continuous {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (hr : 0 < r) (sample : IIDSample P law) (n : ℕ) (w : Ω) :
    Continuous (fun p ↦ localEmpiricalSum sample (moving r) n p w) := by
  let L : ℝ≥0 := ⟨2 * r, by positivity⟩
  have hc (x) : LipschitzWith L (fun p ↦ moving r p x) :=
    lipschitzWith_iff_dist_le_mul.mpr fun p q ↦ moving_lip hr p q x
  have hm : LipschitzWith L (fun p ↦ ∫ x, moving r p x ∂law) := by
    apply lipschitzWith_iff_dist_le_mul.mpr
    intro p q
    rw [dist_eq_norm, ← integral_sub ((moving_four hr p).integrable (by norm_num))
      ((moving_four hr q).integrable (by norm_num))]
    exact (norm_integral_le_of_norm_le_const (ae_of_all _ (moving_lip hr p q))).trans
      (by simp only [probReal_univ, mul_one]; exact le_rfl)
  exact continuous_finsetSum _ fun i _ ↦ (hc (sample.obs i w)).continuous.sub hm.continuous

end
end Asymptotics.HuberCore
end
