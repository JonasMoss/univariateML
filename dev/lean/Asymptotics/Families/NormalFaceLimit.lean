module

public import Asymptotics.Families.NormalFaceReport
public import Asymptotics.Families.EMGNormalMomentsLaw
public import Asymptotics.Families.BhattMatchedEightSample
import PaperLib.Probability.FunctionalLimit.ContinuousMapping

set_option linter.style.header false

/-! # Joint score and selection limits at normal truth

The mean, total SD, shape power, exact normal selection indicator and
twice the log likelihood gain all follow from the same four Gaussian
coordinates. Coordinate two is the EMG cubic score and coordinate three
the Bhattacharjee quartic score, counting from zero. The projection uses
twice the curvature coefficient, equal to the variance of the corresponding
shape score. The sign map is continuous off a Gaussian null hyperplane.

## Deviations

The proxy limits are unconditional at standard normal truth. The transfer
to a fitted report assumes measurability and an error tending to zero in
probability. The shape component is the rescaled third or fourth power
of the chart parameter.
-/

@[expose] public section

open Filter Topology MeasureTheory ProbabilityTheory Real

namespace Asymptotics.NormalFaceFit
open BoundaryQuadratic (projected)
open EMGNormalMoments (V law information score at_coordinate)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
local notation "N" => gaussianReal 0 1

noncomputable def result (held : Bool) (i : Fin 4) (b : ℝ) (z : V) : Report :=
  let u := projected b (z i)
  (if held then 0 else z 0, z 1 / 2, u, if z i ≤ 0 then 1 else 0, 2 * b * u^2)

theorem measurable_result (held : Bool) (i : Fin 4) (b : ℝ) :
    Measurable (result held i b) := by
  have hc : Measurable (fun z : V ↦ if z i ≤ 0 then (1 : ℝ) else 0) :=
    Measurable.ite (measurableSet_le (by fun_prop) measurable_const)
      measurable_const measurable_const
  have hm : Measurable (fun z : V ↦ if held then 0 else z 0) := by
    cases held <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  have hu : Measurable (fun z : V ↦ projected b (z i)) := by unfold projected; fun_prop
  exact hm.prodMk ((show Measurable (fun z : V ↦ z 1 / 2) by fun_prop).prodMk
    (hu.prodMk (hc.prodMk ((hu.pow_const 2).const_mul _))))

theorem continuousAt_result (held : Bool) (i : Fin 4) (b : ℝ) {z : V} (h : z i ≠ 0) :
    ContinuousAt (result held i b) z := by
  have hc : ContinuousAt (fun w : V ↦ if w i ≤ 0 then (1 : ℝ) else 0) z := by
    have hp : ContinuousAt (fun w : V ↦ w i) z := by fun_prop
    apply (continuous_const (y := if z i ≤ 0 then (1 : ℝ) else 0)).continuousAt.congr
    rcases lt_or_gt_of_ne h with h | h
    · filter_upwards [hp.eventually (gt_mem_nhds h)] with w hw
      change w i < 0 at hw
      simp [h.le, hw.le]
    · filter_upwards [hp.eventually (lt_mem_nhds h)] with w hw
      change 0 < w i at hw
      simp [not_le.mpr h, not_le.mpr hw]
  have hm : Continuous (fun w : V ↦ if held then 0 else w 0) := by
    cases held <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  have hu : Continuous (fun w : V ↦ projected b (w i)) := by unfold projected; fun_prop
  have hs : Continuous (fun w : V ↦ w 1 / 2) := by fun_prop
  exact hm.continuousAt.prodMk (hs.continuousAt.prodMk
    (hu.continuousAt.prodMk (hc.prodMk ((hu.pow 2).const_mul _).continuousAt)))

theorem coordinate_ne_zero (i : Fin 4) : ∀ᵐ z ∂law, z i ≠ 0 := by
  have hv : 0 < information i i := EMGNormalMoments.scoreMoments.posDef.diag_pos
  let := nullSingletonClass_gaussianReal (μ := 0) (Real.toNNReal_pos.mpr hv).ne'
  rw [ae_iff]
  simp only [ne_eq, not_not]
  change law ((fun z : V ↦ z i) ⁻¹' {0}) = 0
  rw [← Measure.map_apply (by fun_prop) (measurableSet_singleton _),
    (EMGNormalMoments.coordinate i).map_eq, measure_singleton]

private theorem coordinate_scale (s : IIDSample P N) (n : ℕ) (ω : Ω) :
    normalizedScore s score n ω 1 = √(n : ℝ) * (second (data s n ω) - 1) := by
  rw [at_coordinate]
  change √(n : ℝ) * ((∑ j : Fin n, ((s.obs j ω)^2 - 1)) / (n : ℝ)) = _
  simp only [second, data, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul, mul_one]
  by_cases hn : n = 0
  · simp [hn]
  rw [sub_div, div_self (by positivity : (n : ℝ) ≠ 0)]

variable [IsProbabilityMeasure P]

/-- The decision is exact in the proxy, so the discontinuity of its indicator
requires the absence of a tie in the limiting Gaussian experiment. -/
theorem proxy_limit (s : IIDSample P N) (held : Bool) (i : Fin 4) (b : ℝ) (f : Rows ℝ)
    (hf : ∀ {n : ℕ} (x : Fin n → ℝ), f x = (∑ j, score (x j) i) / (n : ℝ)) :
    TendstoInDistribution (fun n ω ↦ let x := data s n ω;
      proxy x (if held then 0 else first x) (f x) b)
      atTop (result held i b) (fun _ ↦ P) law := by
  have hc : ∀ᵐ z ∂law, ContinuousAt (result held i b) (id z) :=
    (coordinate_ne_zero i).mono fun _ h ↦ continuousAt_result held i b h
  have H := (EMGNormalMoments.joint s).comp_of_ae_continuousAt_eval
    (measurable_result held i b) hc
  refine H.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  have hm : normalizedScore s score n ω 0 = √(n : ℝ) * first (data s n ω) := by
    rw [at_coordinate]
    rfl
  have hz : normalizedScore s score n ω i = √(n : ℝ) * f (data s n ω) := by
    rw [at_coordinate, hf]
    rfl
  change result held i b (normalizedScore s score n ω) = _
  unfold result proxy
  rw [hm, coordinate_scale, hz]
  cases held <;> simp

/-- Transfer to the EMG report using the cubic score. -/
theorem emg_limit (s : IIDSample P N) (Y : ℕ → Ω → Report)
    (hmeas : ∀ n, AEMeasurable (Y n) P)
    (herror : TendstoInMeasure P (fun n ω ↦ let x := data s n ω;
      Y n ω - proxy x (first x) (EMGNormalSample.score x) (1 / 3)) atTop (fun _ ↦ 0)) :
    TendstoInDistribution Y atTop (result false 2 (1 / 3)) (fun _ ↦ P) law :=
  limit_of_sub_tendstoInMeasure
    (proxy_limit s false 2 (1 / 3) EMGNormalSample.score (fun _ ↦ rfl)) hmeas herror

/-- Transfer to the Bhattacharjee report with either a held or a fitted mean. -/
theorem bhatt_limit (s : IIDSample P N) (held : Bool) (Y : ℕ → Ω → Report)
    (hmeas : ∀ n, AEMeasurable (Y n) P)
    (herror : TendstoInMeasure P (fun n ω ↦ let x := data s n ω;
      Y n ω - proxy x (if held then 0 else first x) (BhattMatchedEight.empirical x) (1 / 2700))
        atTop (fun _ ↦ 0)) :
    TendstoInDistribution Y atTop (result held 3 (1 / 2700)) (fun _ ↦ P) law :=
  limit_of_sub_tendstoInMeasure
    (proxy_limit s held 3 (1 / 2700) BhattMatchedEight.empirical (fun _ ↦ rfl)) hmeas herror

end Asymptotics.NormalFaceFit
