module

public import Asymptotics.Families.TukeyAliasMean
public import Asymptotics.Local.Uniform
public import Asymptotics.Local.UniformEvent
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Uniform fixed-support likelihood expansion through shape one

## Deviations

The sample is in true quantile coordinates. The uniform expansion allows
arbitrary inward shapes in a sufficiently small fixed neighborhood.
It does not assume a preliminary rate for the selected shape.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal
namespace Asymptotics.TukeyLambdaRegular.Alias
open Threshold TukeyUniformShapeScore

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem mean_limit : Tendsto (fun s ↦ ∫ u, coeff s u ∂uniformLaw 0 1)
    (𝓝[<] 1) (𝓝 (-information / 2)) := by
  rw [← coeff_mean]
  exact tendsto_integral_filter_of_dominated_convergence
    (fun u ↦ 8 * weight u ^ 2)
    (strip_left.mono fun _ hs ↦ (coeff_meas hs.1).aestronglyMeasurable)
    (strip_left.mono fun _ hs ↦ unit_ae.mono fun u hu ↦ by
      rw [Real.norm_eq_abs]
      exact coeff_bound hu hs.1)
    (weight_integrable.const_mul 8)
    (ae_of_all _ fun u ↦ (coeff_cont one_pos u).continuousWithinAt.tendsto)

variable (X : IIDSample P (uniformLaw 0 1))

theorem uniform_law :
    ∀ᵐ ω ∂P, ∀ ε > 0, ∀ᶠ n : ℕ in atTop, ∀ s ∈ strip,
      |empiricalMean X (coeff s) n ω - ∫ u, coeff s u ∂uniformLaw 0 1| < ε := by
  let f := fun u (s : strip) ↦ coeff s u
  have hc (u) : Continuous (f u) := by
    apply continuous_iff_continuousAt.mpr
    exact fun s ↦ (coeff_cont (strip_pos s.2) u).comp continuous_subtype_val.continuousAt
  have hb (u : ℝ) (s : strip) : ‖f u s‖ ≤ 8 * weight u ^ 2 := by
    rw [Real.norm_eq_abs]
    by_cases hu : u ∈ Ioo (0 : ℝ) 1
    · exact coeff_bound hu s.2
    · simp only [f, coeff, indicator_of_notMem hu, abs_zero]
      positivity
  let : Nonempty strip := ⟨1, by norm_num [strip]⟩
  have h := X.uniform_strong_law hc (fun s ↦ coeff_meas s.2) (weight_integrable.const_mul 8) hb
  filter_upwards [h] with ω hw
  intro ε he
  filter_upwards [hw ε he] with n hn s hs
  rw [← Real.norm_eq_abs]
  exact hn ⟨s, hs⟩

theorem unit_observations :
    ∀ᵐ ω ∂P, ∀ i, X.obs i ω ∈ Ioo (0 : ℝ) 1 := by
  exact ae_all_iff.mpr fun i ↦ ((X.law i).ae_iff (p := fun u ↦ u ∈ Ioo (0 : ℝ) 1)
    measurableSet_Ioo.mem).mpr unit_ae

def total (n : ℕ) (ω : Ω) (s : ℝ) := ∑ i ∈ Finset.range n, gain (X.obs i ω) s

def quadratic (z v : ℝ) := v * z - information * v^2 / 2

theorem total_eq {ω : Ω} (hx : ∀ i, X.obs i ω ∈ Ioo (0 : ℝ) 1)
    {n : ℕ} (hn : 0 < n) (s : ℝ) :
    let v := √(n : ℝ) * (1-s)
    total X n ω s - quadratic (normalizedScore X score n ω) v =
      (empiricalMean X (coeff s) n ω + information / 2) * v^2 := by
  intro v
  have h : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have he : total X n ω s = (1-s) * (∑ i ∈ Finset.range n, score (X.obs i ω)) +
      (1-s)^2 * ∑ i ∈ Finset.range n, coeff s (X.obs i ω) := by
    simp only [total, gain_exact (hx _), Finset.sum_add_distrib, ← Finset.mul_sum]
  rw [he, quadratic, normalizedScore, empiricalMean, smul_eq_mul, smul_eq_mul]
  unfold v
  rw [mul_pow, Real.sq_sqrt h.le]
  field_simp
  ring

/-- One deterministic neighborhood suffices at each tolerance. The coefficient
of the squared local parameter can be made uniformly small on that neighborhood. -/
theorem expansion {ε : ℝ} (he : 0 < ε) :
    ∃ δ > 0, δ ≤ 1 / 2 ∧ ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ s ∈ Icc (1-δ) 1,
      let v := √(n : ℝ) * (1-s)
      |total X n ω s - quadratic (normalizedScore X score n ω) v| ≤ ε * v^2 := by
  obtain ⟨a, ha, hh⟩ := Metric.tendsto_nhdsWithin_nhds.mp mean_limit (ε/2) (by positivity)
  obtain ⟨δ, hd, hd'⟩ := exists_between (lt_min ha (by norm_num : (0 : ℝ) < 1/2))
  have hd1 := (lt_min_iff.mp hd').1
  have hd2 := (lt_min_iff.mp hd').2.le
  refine ⟨δ, hd, hd2, ?_⟩
  filter_upwards [uniform_law X, unit_observations X] with ω hw hx
  filter_upwards [hw (ε/2) (by positivity), eventually_gt_atTop 0] with n hn hn' s hs
  intro v
  have hstrip : s ∈ strip := ⟨by linarith [hs.1], hs.2⟩
  have hmean : |(∫ u, coeff s u ∂uniformLaw 0 1) + information / 2| < ε/2 := by
    rcases hs.2.eq_or_lt with h|h
    · subst s
      rw [coeff_mean, neg_div, neg_add_cancel, abs_zero]
      positivity
    · have hl := hh (show s ∈ Iio (1 : ℝ) from h) (by
        rw [Real.dist_eq, abs_lt]
        constructor <;> linarith [hs.1])
      rwa [Real.dist_eq, neg_div, sub_neg_eq_add] at hl
  have hb : |empiricalMean X (coeff s) n ω + information / 2| ≤ ε := by
    have h := abs_add_le (empiricalMean X (coeff s) n ω - ∫ u, coeff s u ∂uniformLaw 0 1)
      ((∫ u, coeff s u ∂uniformLaw 0 1) + information / 2)
    rw [← add_assoc, sub_add_cancel] at h
    linarith [hn s hstrip]
  rw [total_eq X hx hn', abs_mul, abs_of_nonneg (sq_nonneg (√(n : ℝ) * (1-s)))]
  exact mul_le_mul_of_nonneg_right hb (sq_nonneg _)

private theorem total_meas {s : ℝ} (hs : s ∈ strip) (n : ℕ) :
    AEMeasurable (fun ω ↦ total X n ω s) P := by
  apply Finset.aemeasurable_fun_sum
  intro i _
  have hm : Measurable (fun u ↦ (1-s) * score u + (1-s)^2 * coeff s u) :=
    (measurable_const.mul score_measurable).add (measurable_const.mul (coeff_meas hs))
  apply (hm.comp_aemeasurable (X.law i).aemeasurable).congr
  filter_upwards [unit_observations X] with ω hw using (gain_exact (hw i) s).symm

/-- The same neighborhood works simultaneously over all candidate shapes
with probability tending to one, including for random localized trials. -/
theorem expansion_probability [IsProbabilityMeasure P] {ε : ℝ} (he : 0 < ε) :
    ∃ δ > 0, δ ≤ 1 / 2 ∧ Tendsto (fun n : ℕ ↦ P {ω | ∀ s ∈ Icc (1-δ) 1,
      let v := √(n : ℝ) * (1-s)
      |total X n ω s - quadratic (normalizedScore X score n ω) v| ≤ ε * v^2}ᶜ) atTop (𝓝 0) := by
  obtain ⟨δ, hd, hd', ha⟩ := expansion X he
  let D := Icc (1-δ) 1
  let : Nonempty D := ⟨1, sub_le_self _ hd.le, le_rfl⟩
  have hs (s : D) : s.val ∈ strip := ⟨by linarith [s.2.1], s.2.2⟩
  let F (n : ℕ) (ω : Ω) (s : D) :=
    let v := √(n : ℝ) * (1-s.val)
    |total X n ω s.val - quadratic (normalizedScore X score n ω) v| - ε * v^2
  have hm (n) (s : D) : AEMeasurable (fun ω ↦ F n ω s) P := by
    have hz := (clt X).forall_aemeasurable n
    let v := √(n : ℝ) * (1-s.val)
    have hq : AEMeasurable (fun ω ↦ quadratic (normalizedScore X score n ω) v) P :=
      (aemeasurable_const.mul hz).sub aemeasurable_const
    simp only [F, ← Real.norm_eq_abs]
    exact ((total_meas X (hs s) n).sub hq).norm.sub aemeasurable_const
  have hc : ∀ᵐ ω ∂P, ∀ n, Continuous (F n ω) := by
    filter_upwards [unit_observations X] with ω hw n
    have ht : Continuous (fun s : D ↦ total X n ω s.val) := by
      apply continuous_finsetSum
      intro i _
      exact continuous_iff_continuousAt.mpr fun s ↦
        (gain_analytic (hw i) (strip_pos (hs s))).continuousAt.comp
          continuous_subtype_val.continuousAt
    have hv : Continuous (fun s : D ↦ √(n : ℝ) * (1-s.val)) := by fun_prop
    exact (ht.sub ((hv.mul continuous_const).sub
      ((continuous_const.mul (hv.pow 2)).div_const 2))).abs.sub (continuous_const.mul (hv.pow 2))
  have hg : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ t, F n ω t ≤ 0 := by
    filter_upwards [ha] with ω hw
    filter_upwards [hw] with n hn t using sub_nonpos.mpr (hn t t.2)
  refine ⟨δ, hd, hd', (tendsto_measure_uniform_failure F hm hc hg).congr ?_⟩
  intro n
  simp only [F, sub_nonpos, Subtype.forall, D]

end Asymptotics.TukeyLambdaRegular.Alias
end
end
