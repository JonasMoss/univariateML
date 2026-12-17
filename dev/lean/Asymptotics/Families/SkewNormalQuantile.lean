module

public import Asymptotics.Families.HalfNormalSelectionRate
public import TauCeti.Probability.Distributions.Exponential.Basic
import Mathlib.MeasureTheory.Integral.IntervalIntegral.FundThmCalculus
import Mathlib.Analysis.Calculus.Deriv.MeanValue

set_option linter.style.header false

/-! # A half-normal clock

The inverse cumulative hazard takes a mean-one exponential clock to a
half-normal observation. Translating the Gaussian tail integral bounds
the hazard from below by the density at the endpoint. This gives a
global Lipschitz bound for the clock transform, sharp at zero.

## Deviations

The inverse is extended by zero to negative clock readings. This does
not affect the exponential law.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.SkewNormalQuantile
open HalfStudentNormalConfine (Q)
open HalfNormalSelectionRate (c c_pos c_eq_peak)
open SgedHalfFaceExperiment

noncomputable def f (b : ℝ) := halfDensity 2 (sqrt 2 * b)
noncomputable def S (b x : ℝ) := 1 - ∫ u in (0:ℝ)..x, f b u
noncomputable def G (b x : ℝ) := -log (S b x)

variable {b : ℝ}

private theorem f_eq (hb : 0 < b) (x : ℝ) :
    f b x = c b * exp (-((x / (sqrt 2 * b)) ^ 2)) := by
  rw [c_eq_peak hb, f, halfDensity, rpow_two]

private theorem f_pos (hb : 0 < b) (x : ℝ) : 0 < f b x :=
  HalfStudentNormalConfine.H_pos hb x

private theorem f_cont (hb : 0 < b) : Continuous (f b) := by
  simp_rw [show f b = fun x ↦ c b * exp (-((x / (sqrt 2 * b)) ^ 2)) from funext (f_eq hb)]
  fun_prop

private theorem f_total (hb : 0 < b) : (∫ x in Ioi (0:ℝ), f b x) = 1 :=
  half_integral two_pos (by positivity)

private theorem f_int (hb : 0 < b) : IntegrableOn (f b) (Ioi 0) :=
  Integrable.of_integral_ne_zero ((f_total hb).trans_ne one_ne_zero)

private theorem S_tail (hb : 0 < b) {x : ℝ} (hx : 0 ≤ x) :
    S b x = ∫ u in Ioi x, f b u := by
  unfold S
  rw [← intervalIntegral.integral_Ioi_sub_Ioi (f_int hb) hx, f_total hb, sub_sub_cancel]

private theorem S_pos (hb : 0 < b) {x : ℝ} (hx : 0 ≤ x) : 0 < S b x := by
  rw [S_tail hb hx, setIntegral_pos_iff_support_of_nonneg_ae
    (ae_of_all _ (fun u ↦ (f_pos hb u).le)) ((f_int hb).mono_set (Ioi_subset_Ioi hx))]
  have hf : Function.support (f b) = univ := eq_univ_of_forall fun u ↦ (f_pos hb u).ne'
  rw [hf, univ_inter, Real.volume_Ioi]
  exact ENNReal.zero_lt_top

private theorem S_bound (hb : 0 < b) {x : ℝ} (hx : 0 ≤ x) :
    c b * S b x ≤ f b x := by
  have hshift : S b x = ∫ u in Ioi (0:ℝ), f b (u + x) := by
    rw [S_tail hb hx, ← integral_indicator measurableSet_Ioi,
      ← integral_add_right_eq_self _ x, ← integral_indicator measurableSet_Ioi]
    congr 1
    funext u
    simp [indicator]
  rw [hshift, ← integral_const_mul]
  have h : (∫ u in Ioi (0:ℝ), f b x * f b u) = f b x := by
    rw [integral_const_mul, f_total hb, mul_one]
  refine le_trans ?_ h.le
  refine integral_mono_of_nonneg (ae_of_all _ fun u ↦
    (mul_pos (c_pos hb) (f_pos hb (u+x))).le) ((f_int hb).const_mul _) ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with u hu
  change c b * f b (u+x) ≤ f b x * f b u
  simp only [f_eq hb]
  rw [mul_mul_mul_comm, ← exp_add, ← mul_assoc]
  apply mul_le_mul_of_nonneg_left _ (sq_nonneg (c b) |>.trans_eq (pow_two _))
  rw [exp_le_exp, add_div]
  have hx' : 0 ≤ x / (sqrt 2 * b) := by positivity
  have hu' : 0 ≤ u / (sqrt 2 * b) := by positivity [show 0 < u from hu]
  nlinarith only [mul_nonneg hu' hx']

private theorem G_deriv (hb : 0 < b) {x : ℝ} (hx : 0 ≤ x) :
    HasDerivAt (G b) (f b x / S b x) x := by
  have hf := f_cont hb
  have h := intervalIntegral.integral_hasDerivAt_right (hf.intervalIntegrable 0 x)
    hf.stronglyMeasurable.stronglyMeasurableAtFilter hf.continuousAt
  have hS : HasDerivAt (S b) (-(f b x)) x := h.const_sub 1
  have hG := (hS.log (S_pos hb hx).ne').neg
  rw [neg_div, neg_neg] at hG
  exact hG

private theorem G_slope (hb : 0 < b) {x y : ℝ} (hx : 0 ≤ x) (hxy : x ≤ y) :
    c b * (y - x) ≤ G b y - G b x := by
  rcases hxy.eq_or_lt with rfl | hxy
  · simp
  obtain ⟨z, hz, he⟩ := exists_hasDerivAt_eq_slope (G b) (fun u ↦ f b u / S b u) hxy
    (fun _ hu ↦ (G_deriv hb (hx.trans hu.1)).continuousAt.continuousWithinAt)
    (fun _ hu ↦ G_deriv hb (hx.trans hu.1.le))
  apply (le_div_iff₀ (sub_pos.mpr hxy)).mp
  rw [← he]
  exact (le_div_iff₀ (S_pos hb (hx.trans hz.1.le))).mpr (S_bound hb (hx.trans hz.1.le))

private theorem G_zero (b : ℝ) : G b 0 = 0 := by simp [G, S]

private theorem G_lb (hb : 0 < b) {x : ℝ} (hx : 0 ≤ x) : c b * x ≤ G b x := by
  simpa [G_zero] using G_slope hb le_rfl hx

private theorem G_strict (hb : 0 < b) : StrictMonoOn (G b) (Ici 0) := by
  intro x hx y _ h
  exact sub_pos.mp ((mul_pos (c_pos hb) (sub_pos.mpr h)).trans_le (G_slope hb hx h.le))

theorem G_onto (hb : 0 < b) {t : ℝ} (ht : 0 ≤ t) :
    ∃ x, 0 ≤ x ∧ G b x = t := by
  have h : 0 ≤ t / c b := div_nonneg ht (c_pos hb).le
  have h' := G_lb hb h
  rw [mul_div_cancel₀ _ (c_pos hb).ne'] at h'
  obtain ⟨x,hx,he⟩ := intermediate_value_Icc h
    (show ContinuousOn (G b) (Icc 0 (t / c b)) from
      fun _ hu ↦ (G_deriv hb hu.1).continuousAt.continuousWithinAt)
    (show t ∈ Icc (G b 0) (G b (t / c b)) from ⟨by rwa [G_zero], h'⟩)
  exact ⟨x, hx.1, he⟩

/-- The inverse cumulative hazard, extended to the whole clock axis. -/
noncomputable def H (b t : ℝ) : ℝ :=
  if hb : 0 < b then (G_onto hb (le_max_left 0 t)).choose else 0

private theorem H_spec (hb : 0 < b) (t : ℝ) : 0 ≤ H b t ∧ G b (H b t) = max 0 t := by
  rw [H, dite_eq_left hb]
  exact (G_onto hb (le_max_left 0 t)).choose_spec

theorem H_nonneg (hb : 0 < b) (t : ℝ) : 0 ≤ H b t := (H_spec hb t).1

private theorem G_H (hb : 0 < b) {t : ℝ} (ht : 0 ≤ t) : G b (H b t) = t :=
  (H_spec hb t).2.trans (max_eq_right ht)

theorem H_zero (hb : 0 < b) : H b 0 = 0 :=
  (G_strict hb).injOn (H_nonneg hb _) le_rfl ((G_H hb le_rfl).trans (G_zero b).symm)

theorem H_mono (hb : 0 < b) : Monotone (H b) := by
  intro t u h
  apply ((G_strict hb).le_iff_le (H_nonneg hb _) (H_nonneg hb _)).mp
  rw [(H_spec hb t).2, (H_spec hb u).2]
  exact max_le_max le_rfl h

theorem H_pos (hb : 0 < b) {t : ℝ} (ht : 0 < t) : 0 < H b t := by
  apply ((G_strict hb).lt_iff_lt (show (0:ℝ) ∈ Ici 0 from le_rfl) (H_nonneg hb _)).mp
  rwa [G_zero, G_H hb ht.le]

theorem H_measurable (hb : 0 < b) : Measurable (H b) := (H_mono hb).measurable

theorem H_lipschitz (hb : 0 < b) {t u : ℝ} (ht : 0 ≤ t) (hu : 0 ≤ u) :
    c b * |H b t - H b u| ≤ |t - u| := by
  wlog h : u ≤ t generalizing t u
  · rw [abs_sub_comm, abs_sub_comm t u]
    exact this hu ht (le_of_not_ge h)
  rw [abs_of_nonneg (sub_nonneg.mpr (H_mono hb h)), abs_of_nonneg (sub_nonneg.mpr h)]
  simpa only [G_H hb ht, G_H hb hu] using G_slope hb (H_nonneg hb u) (H_mono hb h)

theorem H_upper (hb : 0 < b) {t : ℝ} (ht : 0 ≤ t) : c b * H b t ≤ t := by
  simpa [H_zero hb, abs_of_nonneg ht, abs_of_nonneg (H_nonneg hb t)] using H_lipschitz hb ht le_rfl

theorem H_lower (hb : 0 < b) {t : ℝ} (ht : 0 ≤ t) : 1 - exp (-t) ≤ c b * H b t := by
  have hx := H_nonneg hb t
  have h : exp (-t) = S b (H b t) := by
    calc
      _ = exp (-G b (H b t)) := by rw [G_H hb ht]
      _ = _ := by rw [G, neg_neg, exp_log (S_pos hb hx)]
  rw [h, S, sub_sub_cancel]
  have hbound : ∀ x ∈ Icc 0 (H b t), f b x ≤ c b := by
    intro x _
    rw [f_eq hb]
    exact mul_le_of_le_one_right (c_pos hb).le (exp_le_one_iff.mpr (neg_nonpos.mpr (sq_nonneg _)))
  refine (intervalIntegral.integral_mono_on hx ((f_cont hb).intervalIntegrable _ _)
    (intervalIntegrable_const (c := c b)) hbound).trans_eq ?_
  rw [intervalIntegral.integral_const, sub_zero, smul_eq_mul, mul_comm]

theorem H_ratio (hb : 0 < b) :
    Tendsto (fun t ↦ c b * H b t / t) (𝓝[>] 0) (𝓝 1) := by
  have hlim : Tendsto (fun t : ℝ ↦ 1 / (1 + t)) (𝓝[>] 0) (𝓝 1) := by
    have h : ContinuousAt (fun t : ℝ ↦ 1 / (1 + t)) 0 := by fun_prop (disch := norm_num)
    simpa using (h.continuousWithinAt (s := Ioi (0:ℝ))).tendsto
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hlim tendsto_const_nhds
  · filter_upwards [self_mem_nhdsWithin] with t ht
    have ht' : 0 < t := ht
    have h : exp (-t) ≤ (1+t)⁻¹ := by
      rw [exp_neg]
      exact inv_anti₀ (show 0 < 1 + t by positivity)
        (show 1 + t ≤ exp t by linarith [add_one_le_exp t])
    apply (le_div_iff₀ ht').mpr
    refine le_trans ?_ (H_lower hb ht'.le)
    calc
      _ = 1 - (1+t)⁻¹ := by field_simp; ring
      _ ≤ _ := sub_le_sub_left h _
  · filter_upwards [self_mem_nhdsWithin] with t ht
    exact (div_le_one (show 0 < t from ht)).mpr (H_upper hb (le_of_lt ht))

private theorem Q_tail (hb : 0 < b) {x : ℝ} (hx : 0 ≤ x) :
    Q b (Ioi x) = ENNReal.ofReal (S b x) := by
  rw [S_tail hb hx, Q, halfLaw, withDensity_apply _ measurableSet_Ioi,
    Measure.restrict_restrict_of_subset (Ioi_subset_Ioi hx)]
  exact (ofReal_integral_eq_lintegral_ofReal ((f_int hb).mono_set (Ioi_subset_Ioi hx))
    (ae_of_all _ fun u ↦ (f_pos hb u).le)).symm

/-- Applying the inverse clock to a standard exponential yields the
half-normal law, including its physical scale. -/
theorem H_law (hb : 0 < b) : (expMeasure 1).map (H b) = Q b := by
  let _ : IsProbabilityMeasure (expMeasure 1) := isProbabilityMeasure_expMeasure one_pos
  let _ : IsProbabilityMeasure (Q b) := half_probability two_pos (by positivity)
  let _ : IsProbabilityMeasure ((expMeasure 1).map (H b)) :=
    (Measure.isProbabilityMeasure_map_iff (H_measurable hb).aemeasurable).mpr inferInstance
  have htail (x : ℝ) (hx : 0 ≤ x) :
      (expMeasure 1).map (H b) (Ioi x) = Q b (Ioi x) := by
    have hg : 0 ≤ G b x := (mul_nonneg (c_pos hb).le hx).trans (G_lb hb hx)
    have he : H b ⁻¹' Ioi x = Ioi (G b x) := by
      ext t
      change x < H b t ↔ G b x < t
      rw [← (G_strict hb).lt_iff_lt hx (H_nonneg hb t), (H_spec hb t).2, lt_max_iff]
      simp [not_lt.mpr hg]
    rw [Measure.map_apply (H_measurable hb) measurableSet_Ioi, he,
      TauCeti.Probability.measure_Ioi_expMeasure one_pos, ite_eq_left hg, one_mul, G, neg_neg,
      exp_log (S_pos hb hx), Q_tail hb hx]
  apply Measure.ext_of_Iic
  intro x
  by_cases hx : 0 ≤ x
  · rw [← compl_Ioi, measure_compl measurableSet_Ioi (measure_ne_top _ _),
      measure_compl measurableSet_Ioi (measure_ne_top _ _), htail x hx, measure_univ, measure_univ]
  have h0 : Q b (Ioi 0) = 1 := by rw [Q_tail hb le_rfl]; simp [S]
  have hQ : Q b (Iic 0) = 0 := by
    rw [← compl_Ioi, measure_compl measurableSet_Ioi (measure_ne_top _ _), measure_univ, h0,
      tsub_self]
  have hH : ((expMeasure 1).map (H b)) (Iic 0) = 0 := by
    rw [← compl_Ioi, measure_compl measurableSet_Ioi (measure_ne_top _ _), measure_univ,
      htail 0 le_rfl, h0, tsub_self]
  have hsub := Iic_subset_Iic.mpr (le_of_not_ge hx)
  rw [measure_mono_null hsub hQ, measure_mono_null hsub hH]

end Asymptotics.SkewNormalQuantile
