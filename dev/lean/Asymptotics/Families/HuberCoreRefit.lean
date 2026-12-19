module

public import Asymptotics.Families.HuberCoreRefitShift
public import Asymptotics.Families.GB2CubicMoving
import Asymptotics.Vendor.BinetReal

set_option linter.style.header false

/-! # Uniform stability of the Huber gain at Laplace truth

Compare the smoothed and sharp log likelihoods at the same location
and effective scale. Translation of the population integral moves
the density, so the mean error is at most proportional to the shift
times the squared width. A scale change costs at most a constant times
the width times the scale error on a slightly enlarged core. Markov's
inequality suffices for this last term, while the centered translation
uses the two-dimensional modulus on the join and width rectangle.

## Deviations

The gain is relative to the Laplace law at the same nuisance parameters.
This comparison covers shrinking deterministic regions, including bounded
root-n sets. Localization of unrestricted maximizers is separate.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory Set
open scoped ENNReal
namespace Asymptotics.HuberCore
open HuberLaplaceWindow LeftHuberLaplaceMoments LeftHuberLaplaceExperiment
open GB2Cubic (step step_limit step_cube step_pos rootN_radius)
noncomputable section

attribute [local instance] LeftHuberLaplaceMoments.probability

theorem mean_shift {u : ℝ} (hu : 0 ≤ u) (m : ℝ) :
    |(∫ x, bump u (x-m) ∂law) - ∫ x, bump u (x-0) ∂law| ≤ |m| * u^2 / 2 := by
  let f (a x : ℝ) := exp (-|x+a|)/2 * bump u x
  have he (a : ℝ) : (∫ x, bump u (x-a) ∂law) = ∫ x in Icc (-u) u, f a x := by
    rw [law_integral, ← integral_add_right_eq_self (fun x ↦ exp (-|x|)/2 * bump u (x-a)) a,
      setIntegral_eq_integral_of_forall_compl_eq_zero]
    · simp [f]
    intro x hx
    simp [f,bump,show ¬ |x| ≤ u from fun h ↦ hx (abs_le.mp h)]
  have hi (a) : IntegrableOn (f a) (Icc (-u) u) :=
    (show Continuous (f a) by
      have := bump_obs hu
      unfold f
      fun_prop).integrableOn_Icc
  rw [he,he,← integral_sub (hi m) (hi 0),← Real.norm_eq_abs]
  refine (norm_setIntegral_le_of_norm_le_const (C := |m|/2 * (u/2))
    measure_Icc_lt_top ?_).trans_eq ?_
  · intro x _
    have h := Azurite.DLMF.abs_exp_sub_exp_le (neg_nonpos.mpr (abs_nonneg (x+m)))
      (neg_nonpos.mpr (abs_nonneg x))
    rw [neg_sub_neg,abs_sub_comm |x|] at h
    have hd := h.trans (abs_abs_sub_abs_le_abs_sub (x+m) x)
    rw [add_sub_cancel_left] at hd
    simp only [f,add_zero,Real.norm_eq_abs,← sub_mul,← sub_div,abs_mul,abs_div,
      abs_of_pos (by norm_num : (0:ℝ) < 2),abs_of_nonneg (bounds hu x).1]
    exact mul_le_mul (div_le_div_of_nonneg_right hd (by norm_num)) (bounds hu x).2
      (bounds hu x).1 (by positivity)
  · rw [Real.volume_real_Icc_of_le (by linarith)]
    ring

theorem scale_cost {m b u r δ : ℝ} (hm : |m| ≤ r) (hb : |b - 1| ≤ δ) (hd : δ ≤ 1 / 2)
    (hu : u ∈ Icc 0 r) (x : ℝ) :
    |bump u ((x-m)/b) - bump u (x-m)| ≤ band (3*r) (4*r*δ) x := by
  have hr := hu.1.trans hu.2
  have hδ := (abs_nonneg _).trans hb
  obtain ⟨hl,hg⟩ := abs_le.mp hb
  have hp : 0 < b := by linarith
  by_cases hx : |x-m| ≤ 2*r
  · have ha : |x| ≤ 3*r := by linarith [abs_sub_abs_le_abs_sub x m]
    rw [band,indicator_of_mem (abs_le.mp ha)]
    apply (spatial hu.1 _ _).trans
    rw [show (x-m)/b-(x-m) = (x-m)*(1-b)/b by field_simp,
      abs_div,abs_mul,abs_of_pos hp,abs_sub_comm 1,div_le_iff₀ hp]
    refine (mul_le_mul hx hb (abs_nonneg _) (by positivity)).trans ?_
    nlinarith only [mul_le_mul_of_nonneg_left (show 1/2 ≤ b by linarith)
      (show 0 ≤ 4*r*δ by positivity)]
  have hy : ¬ |(x-m)/b| ≤ u := by
    rw [abs_div,abs_of_pos hp,div_le_iff₀ hp]
    exact fun h ↦ hx (h.trans ((mul_le_mul hu.2 (by linarith : b ≤ 2) hp.le hr).trans_eq
      (mul_comm _ _)))
  rw [bump,ite_eq_right hy,bump,ite_eq_right (fun h ↦ hx (h.trans (by linarith [hu.2]))),
    sub_self,abs_zero]
  exact band_nonneg (by positivity) _ _

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {T : ℝ}

theorem scale_tail (hT : 0 < T) (sample : IIDSample P law)
    {d : ℕ → ℝ} (hd : Tendsto d atTop (𝓝 0)) (hd0 : ∀ n, 0 ≤ d n) {a : ℝ} (ha : 0 < a) :
    Tendsto (fun n ↦ P {ω | a ≤ ∑ i ∈ Finset.range n,
      band (3*(step n*T)) (4*(step n*T)*(step n*T*d n)) (sample.obs i ω)}) atTop (𝓝 0) := by
  have ht := ENNReal.continuous_ofReal.continuousAt.tendsto.comp (hd.mul_const (12 * T^3 / a))
  rw [zero_mul, ENNReal.ofReal_zero] at ht
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  let r := step n * T
  have hr : 0 < r := mul_pos (step_pos hn) hT
  let c := 4*r*(r*d n)
  have hc : 0 ≤ c := by have := hd0 n; unfold c; positivity
  let f := band (3*r) c
  let S ω := ∑ i ∈ Finset.range n, f (sample.obs i ω)
  have hi : Integrable f law := band_integrable _ _
  have hj (i : ℕ) : Integrable (fun ω ↦ f (sample.obs i ω)) P := (sample.law i).integrable_comp hi
  have hS : Integrable S P := integrable_finsetSum _ (fun i _ ↦ hj i)
  have hnon : ∀ᵐ ω ∂P, 0 ≤ S ω := ae_of_all _ fun ω ↦
    Finset.sum_nonneg fun _ _ ↦ band_nonneg hc _ _
  have he (i : ℕ) : (∫ ω, f (sample.obs i ω) ∂P) = ∫ x, f x ∂law :=
    (sample.law i).integral_comp hi.aestronglyMeasurable
  have hm := mul_meas_ge_le_integral_of_nonneg hnon hS a
  have hb : P.real {ω | a ≤ S ω} ≤ d n * (12 * T^3 / a) := by
    unfold S at hm
    rw [integral_finsetSum _ (fun i _ ↦ hj i)] at hm
    simp_rw [he, Finset.sum_const, Finset.card_range, nsmul_eq_mul] at hm
    rw [← mul_div_assoc, le_div_iff₀ ha, mul_comm _ a]
    refine hm.trans ((mul_le_mul_of_nonneg_left (band_bound (by positivity : 0 ≤ 3*r) hc)
      (Nat.cast_nonneg n)).trans_eq ?_)
    unfold c r
    linear_combination 12 * d n * T^3 * step_cube hn
  exact (ENNReal.ofReal_toReal (measure_ne_top P {ω | a ≤ S ω})).symm.le.trans
    (ENNReal.ofReal_le_ofReal hb)

omit [IsProbabilityMeasure P] in
theorem gain_diff (sample : IIDSample P law) (n : ℕ) (ω : Ω)
    {m b u r δ : ℝ} (hm : |m| ≤ δ) (hb : |b - 1| ≤ δ) (hd : δ ≤ 1 / 2) (hr : δ ≤ r)
    (hu : u ∈ Icc 0 r) :
    |(∑ i ∈ Finset.range n, contrast u ((sample.obs i ω - m)/b)) -
      ∑ i ∈ Finset.range n, contrast u (sample.obs i ω)| ≤
      (∑ i ∈ Finset.range n, band (3*r) (4*r*δ) (sample.obs i ω)) +
      (|fluctuation sample n ω m u - fluctuation sample n ω 0 u| + n * (δ*r^2/2)) := by
  let S (z : ℝ) := ∑ i ∈ Finset.range n, bump u (sample.obs i ω - z)
  have he (z) : S z = fluctuation sample n ω z u + n * (∫ x, bump u (x-z) ∂law) := by
    simp [S,fluctuation,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  have hm' : |S m - S 0| ≤
      |fluctuation sample n ω m u - fluctuation sample n ω 0 u| + n * (δ*r^2/2) := by
    rw [he m,he 0,add_sub_add_comm,← mul_sub]
    apply (abs_add_le _ _).trans
    rw [abs_mul,Nat.abs_cast]
    refine add_le_add le_rfl (mul_le_mul_of_nonneg_left ((mean_shift hu.1 m).trans ?_)
      (Nat.cast_nonneg n))
    have := hu.1
    have := (abs_nonneg _).trans hm
    gcongr
    exact hu.2
  simp only [contrast,Finset.sum_sub_distrib,sub_sub_sub_cancel_left]
  rw [abs_sub_comm]
  refine (abs_sub_le _ (S m) _).trans (add_le_add ?_ (by simpa only [S,sub_zero] using hm'))
  unfold S
  rw [← Finset.sum_sub_distrib]
  exact (Finset.abs_sum_le_sum_abs _ _).trans
    (Finset.sum_le_sum fun _ _ ↦ scale_cost (hm.trans hr) hb hd hu _)

theorem uniform_gain_shrinking (hT : 0 < T) (sample : IIDSample P law)
    {d : ℕ → ℝ} (hd : Tendsto d atTop (𝓝 0)) (hd0 : ∀ n, 0 ≤ d n) {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun n ↦ P {ω | ∃ m b u : ℝ, |m| ≤ step n*T*d n ∧ |b-1| ≤ step n*T*d n ∧
      u ∈ Icc 0 (step n * T) ∧ ε ≤ |(∑ i ∈ Finset.range n, contrast u ((sample.obs i ω - m)/b)) -
        ∑ i ∈ Finset.range n, contrast u (sample.obs i ω)|}) atTop (𝓝 0) := by
  have hr : Tendsto (fun n ↦ step n * T) atTop (𝓝 0) := by
    simpa using (tendsto_nhdsWithin_iff.mp step_limit).1.mul_const T
  have hrd := hr.mul hd
  rw [zero_mul] at hrd
  have hj := hd.mul_const (T^3/2)
  rw [zero_mul] at hj
  have ha : 0 < ε/3 := by positivity
  have h := (negligible_centered hT sample hd hd0 ha).add (scale_tail hT sample hd hd0 ha)
  rw [zero_add] at h
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop 0,hd.eventually (gt_mem_nhds one_pos),
    hrd.eventually (gt_mem_nhds (by norm_num : (0:ℝ) < 1/2)),hj.eventually (gt_mem_nhds ha)]
    with n hn hdn hrd' hj'
  refine (measure_mono ?_).trans (measure_union_le _ _)
  rintro ω ⟨m,b,u,hm,hb,hu,he⟩
  by_cases hc : ε/3 ≤ |fluctuation sample n ω m u - fluctuation sample n ω 0 u|
  · exact Or.inl ⟨m,u,hm,hu,hc⟩
  right
  have hbnd := he.trans (gain_diff sample n ω hm hb hrd'.le
    (mul_le_of_le_one_right (mul_pos (step_pos hn) hT).le hdn.le) hu)
  have heq : (n : ℝ) * (step n*T*d n*(step n*T)^2/2) = d n*(T^3/2) := by
    linear_combination d n * T^3 / 2 * step_cube hn
  rw [heq] at hbnd
  change ε/3 ≤ ∑ i ∈ Finset.range n,
    band (3*(step n*T)) (4*(step n*T)*(step n*T*d n)) (sample.obs i ω)
  linarith only [hbnd,hj',lt_of_not_ge hc]

/-- Uniform comparison to the fixed-nuisance gain on bounded root-n sets.
Here b denotes the ratio of the candidate effective scale to the true one. -/
theorem uniform_gain (hT : 0 < T) (sample : IIDSample P law) {M ε : ℝ}
    (hM : 0 ≤ M) (hε : 0 < ε) :
    Tendsto (fun n : ℕ ↦ P {ω | ∃ m b u : ℝ, |m| ≤ M / sqrt (n : ℝ) ∧ |b-1| ≤ M / sqrt (n : ℝ) ∧
      u ∈ Icc 0 (step n * T) ∧ ε ≤ |(∑ i ∈ Finset.range n, contrast u ((sample.obs i ω - m)/b)) -
        ∑ i ∈ Finset.range n, contrast u (sample.obs i ω)|}) atTop (𝓝 0) := by
  have hd := (tendsto_nhdsWithin_iff.mp step_limit).1.sqrt.mul_const (M/T)
  rw [sqrt_zero, zero_mul] at hd
  simpa only [rootN_radius hT] using uniform_gain_shrinking hT sample hd (fun _ ↦ by positivity) hε

end
end Asymptotics.HuberCore
end
