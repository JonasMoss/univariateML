module

public import Asymptotics.Families.GB2CubicShiftMean
public import Asymptotics.Families.GB2CubicShiftTail
public import Asymptotics.Families.GB2CubicOffset

set_option linter.style.header false

/-! # Perturbing all regular coordinates of the smoothing gain

A small change of the tail rates multiplies the empirical layer.
Monotonicity in the width reduces this term to a single nonnegative
sum at the largest width. For a join shift use the centered modulus
and the translated density bound.

## Deviations

The gain is taken relative to the sharp fit at the same parameters.
It is zero at zero width by convention.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory Set
open scoped ENNReal
namespace Asymptotics.GB2Cubic
open GB2DoubleParetoEnvelope LeftGB2DoubleParetoDrift
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {A B T : ℝ}

def total (s : IIDSample P (law A B)) (n : ℕ) (ω : Ω) (m u : ℝ) :=
  ∑ i ∈ Finset.range n, layer u (s.obs i ω - m)

def gain (s : IIDSample P (law A B)) (n : ℕ) (ω : Ω) (m L R u : ℝ) :=
  (n : ℝ) * offset L R u - (L+R) * total s n ω m u

omit [IsProbabilityMeasure P] in
@[simp] theorem gain_zero (s : IIDSample P (law A B)) (n : ℕ) (ω : Ω) (m L R : ℝ) :
    gain s n ω m L R 0 = 0 := by simp [gain, total, offset, correction_zero]

omit [IsProbabilityMeasure P] in
theorem gain_eq (s : IIDSample P (law A B)) (n : ℕ) (ω : Ω) (m : ℝ)
    {L R u : ℝ} (hL : 0 < L) (hR : 0 < R) (hu : 0 < u) :
    gain s n ω m L R u =
      (∑ i ∈ Finset.range n, GB2LogLaw.logDensity m u⁻¹ (L*u) (R*u) (s.obs i ω)) -
      ∑ i ∈ Finset.range n, limitLog L R m (s.obs i ω) := by
  have h (x : ℝ) : GB2LogLaw.logDensity m u⁻¹ (L*u) (R*u) x - limitLog L R m x =
      offset L R u - (L+R) * layer u (x-m) := by
    rw [GB2LayerCommon.doublePareto_split (inv_pos.mpr hu) (mul_pos hL hu) (mul_pos hR hu),
      show u⁻¹ * (L*u) = L by field_simp, show u⁻¹ * (R*u) = R by field_simp,
      show u⁻¹ * (x-m) = (x-m)/u by ring]
    unfold offset layer LeftGB2DoubleParetoMoment.kernel
    ring
  simp_rw [← Finset.sum_sub_distrib, h, Finset.sum_sub_distrib, Finset.sum_const,
    Finset.card_range, nsmul_eq_mul, ← Finset.mul_sum]
  rfl

omit [IsProbabilityMeasure P] in
theorem total_mono (s : IIDSample P (law A B)) (n : ℕ) (ω : Ω) {u r : ℝ}
    (hu : u ∈ Icc 0 r) : |total s n ω 0 u| ≤ total s n ω 0 r := by
  unfold total
  rw [abs_of_nonneg (Finset.sum_nonneg (fun _ _ ↦ (layer_bounds hu.1 _).1))]
  rcases hu.2.eq_or_lt with e|h
  · exact le_of_eq (by rw [e])
  exact Finset.sum_le_sum fun _ _ ↦ (layer_mono hu.1 h _).le

theorem total_tail (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (s : IIDSample P (law A B))
    {d : ℕ → ℝ} (hd : Tendsto d atTop (𝓝 0)) (hd0 : ∀ n, 0 ≤ d n) {a : ℝ} (ha : 0 < a) :
    Tendsto (fun n ↦ P {ω | a ≤ step n * T * d n * total s n ω 0 (step n * T)})
      atTop (𝓝 0) := by
  let _ := probability hA hB
  have ht := ENNReal.continuous_ofReal.continuousAt.tendsto.comp
    (hd.mul_const (T^3 * peak A B * mass / a))
  rw [zero_mul, ENNReal.ofReal_zero] at ht
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  let r := step n * T
  have hr := mul_pos (step_pos hn) hT
  let f (x : ℝ) := layer r (x-0)
  have hi : Integrable f (law A B) := by
    have hm : Measurable f := (layer_measurable _).comp (measurable_id.sub_const _)
    exact (integrable_const r).mono' hm.aestronglyMeasurable
      (ae_of_all _ fun x ↦ by
        rw [show f x = layer r (x-0) by rfl, norm_of_nonneg (layer_bounds hr.le _).1]
        exact (layer_bounds hr.le _).2)
  let S (ω : Ω) := r * d n * total s n ω 0 r
  have hj (i : ℕ) : Integrable (fun ω ↦ f (s.obs i ω)) P := (s.law i).integrable_comp hi
  have hS : Integrable S P := (integrable_finsetSum _ (fun i _ ↦ hj i)).const_mul _
  have hnon : ∀ᵐ ω ∂P, 0 ≤ S ω := ae_of_all _ fun ω ↦
    mul_nonneg (mul_nonneg hr.le (hd0 n))
      (Finset.sum_nonneg fun _ _ ↦ (layer_bounds hr.le _).1)
  have he (i : ℕ) : (∫ ω, f (s.obs i ω) ∂P) = meanLayer A B 0 r :=
    (s.law i).integral_comp hi.aestronglyMeasurable
  have hm := mul_meas_ge_le_integral_of_nonneg hnon hS a
  have hb : P.real {ω | a ≤ S ω} ≤ d n * (T^3 * peak A B * mass / a) := by
    change a * P.real {ω | a ≤ S ω} ≤ ∫ ω, r * d n*(∑ i ∈ Finset.range n, f (s.obs i ω)) ∂P at hm
    rw [integral_const_mul, integral_finsetSum _ (fun i _ ↦ hj i)] at hm
    simp_rw [he, Finset.sum_const, Finset.card_range, nsmul_eq_mul] at hm
    rw [← mul_div_assoc, le_div_iff₀ ha, mul_comm _ a]
    refine hm.trans ((mul_le_mul_of_nonneg_left
      (mul_le_mul_of_nonneg_left (mean_bound hA hB hr.le 0) (Nat.cast_nonneg n))
      (mul_nonneg hr.le (hd0 n))).trans_eq ?_)
    calc
      _ = (n * step n^3) * (d n * (T^3 * peak A B * mass)) := by ring
      _ = _ := by rw [step_cube hn, one_mul]
  exact (ENNReal.ofReal_toReal (measure_ne_top P {ω | a ≤ S ω})).symm.le.trans
    (ENNReal.ofReal_le_ofReal hb)

omit [IsProbabilityMeasure P] in
theorem total_diff (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B)) (n : ℕ) (ω : Ω)
    {m u r d : ℝ} (hm : |m| ≤ r * d) (hu : u ∈ Icc 0 r) :
    |total s n ω m u - total s n ω 0 u| ≤
      |fluctuation s n ω m u - fluctuation s n ω 0 u| +
      n * (peak A B * ((A+B) * (r * d)) * (r^2 * mass)) := by
  have he (z) : total s n ω z u = fluctuation s n ω z u + n * meanLayer A B z u := by
    simp [total, fluctuation, meanLayer, Finset.sum_sub_distrib, Finset.sum_const,
      Finset.card_range, nsmul_eq_mul]
  rw [he m, he 0, add_sub_add_comm, ← mul_sub]
  apply (abs_add_le _ _).trans
  rw [abs_mul, Nat.abs_cast]
  have hp : 0 < peak A B := by unfold peak; positivity
  have hh := mass_pos
  apply add_le_add le_rfl
  apply mul_le_mul_of_nonneg_left _ (Nat.cast_nonneg _)
  refine (mean_diff hA hB hu.1 m).trans ?_
  have hd := (abs_nonneg _).trans hm
  have hr := hu.1.trans hu.2
  gcongr
  exacts [hu.1, hu.2]

omit [IsProbabilityMeasure P] in
theorem gain_diff (hA : 0 < A) (hB : 0 < B) (s : IIDSample P (law A B)) (n : ℕ) (ω : Ω)
    {m L R u r d K : ℝ} (hd : r * d ≤ 1) (hm : |m| ≤ r * d) (hu : u ∈ Icc 0 r)
    (hL : |L - A| ≤ r * d) (hR : |R - B| ≤ r * d)
    (ho : |offset L R u - offset A B u| ≤ K * r ^ 2 * (r * d)) :
    |gain s n ω m L R u - gain s n ω 0 A B u| ≤
      (A+B+2) * |fluctuation s n ω m u - fluctuation s n ω 0 u| +
      2 * (r * d * total s n ω 0 r) +
      n * r^3 * d * (K + (A+B+2) * peak A B * (A+B) * mass) := by
  have hc : |(L+R)-(A+B)| ≤ 2 * (r * d) := by
    rw [show L+R-(A+B) = (L-A)+(R-B) by ring, two_mul]
    exact (abs_add_le _ _).trans (add_le_add hL hR)
  have ht : |L+R| ≤ A+B+2 := by
    have h := abs_add_le (A+B) ((L+R)-(A+B))
    rw [add_sub_cancel, abs_of_pos (add_pos hA hB)] at h
    linarith only [h, hc, hd]
  have he : gain s n ω m L R u - gain s n ω 0 A B u =
      (n:ℝ) * (offset L R u - offset A B u) -
      (L+R) * (total s n ω m u - total s n ω 0 u) -
      ((L+R)-(A+B)) * total s n ω 0 u := by unfold gain; ring
  rw [he]
  refine (abs_sub _ _).trans ((add_le_add (abs_sub _ _) le_rfl).trans ?_)
  rw [abs_mul, abs_mul, abs_mul, Nat.abs_cast]
  have h₁ := mul_le_mul_of_nonneg_left ho (Nat.cast_nonneg n)
  have h₂ := mul_le_mul ht (total_diff hA hB s n ω hm hu) (abs_nonneg _) (by positivity)
  have h₃ := mul_le_mul hc (total_mono s n ω hu) (abs_nonneg _) ((abs_nonneg _).trans hc)
  exact (add_le_add (add_le_add h₁ h₂) h₃).trans_eq (by ring)

end
end Asymptotics.GB2Cubic
end
