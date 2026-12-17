module

public import Asymptotics.Families.HalfStudentFiniteTruth
public import Asymptotics.Families.HalfStudentNormalRate
public import TauCeti.Probability.Distributions.Exponential.Basic
import Mathlib.MeasureTheory.Integral.IntervalIntegral.FundThmCalculus
import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.MeasureTheory.Integral.IntegralEqImproper

set_option linter.style.header false

/-! # An exponential clock for the half-Student sample

The inverse cumulative hazard takes a mean-one exponential clock to a
half-Student observation. The endpoint density normalizes the derivative
at zero. The inverse can grow quickly far from zero, so we use a separate
lower bound valid at every nonnegative clock reading.

## Deviations

The inverse is extended by zero to negative clock readings. This does
not affect the exponential law.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.SkewTHalfQuantile
open HalfStudentFiniteTruth

noncomputable def c (b t : ℝ) := H b t 0
noncomputable def S (b t x : ℝ) := 1 - ∫ u in (0 : ℝ)..x, H b t u
noncomputable def G (b t x : ℝ) := -log (S b t x)

variable {b t : ℝ}

theorem c_pos (hb : 0 < b) (t : ℝ) : 0 < c b t := H_pos hb t _

theorem H_le_c (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (x : ℝ) : H b t x ≤ c b t := by
  unfold c H
  rw [zero_div]
  apply mul_le_mul_of_nonneg_left _ (by positivity)
  rw [← log_le_log_iff (HalfStudentNormalConfine.kernel_pos _ _)
    (HalfStudentNormalConfine.kernel_pos _ _), HalfStudentNormalRate.kernel_log ht]
  exact sub_le_self _ (Twopiece2HalfJoint.studentLoss_nonneg ht.1 _)

private theorem H_int (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) :
    IntegrableOn (H b t) (Ioi 0) :=
  Integrable.of_integral_ne_zero ((H_integral hb ht.1).trans_ne one_ne_zero)

private theorem S_tail (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) {x : ℝ} (hx : 0 ≤ x) :
    S b t x = ∫ u in Ioi x, H b t u := by
  unfold S
  rw [← intervalIntegral.integral_Ioi_sub_Ioi (H_int hb ht) hx, H_integral hb ht.1, sub_sub_cancel]

private theorem S_pos (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) {x : ℝ} (hx : 0 ≤ x) :
    0 < S b t x := by
  rw [S_tail hb ht hx, setIntegral_pos_iff_support_of_nonneg_ae
    (ae_of_all _ (fun u ↦ (H_pos hb t u).le)) ((H_int hb ht).mono_set (Ioi_subset_Ioi hx))]
  have hf : Function.support (H b t) = univ := eq_univ_of_forall fun u ↦ (H_pos hb t u).ne'
  rw [hf, univ_inter, Real.volume_Ioi]
  exact ENNReal.zero_lt_top

theorem G_deriv (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) {x : ℝ} (hx : 0 ≤ x) :
    HasDerivAt (G b t) (H b t x / S b t x) x := by
  have hf := H_cont (b := b) ht
  have h := intervalIntegral.integral_hasDerivAt_right (hf.intervalIntegrable 0 x)
    hf.stronglyMeasurable.stronglyMeasurableAtFilter hf.continuousAt
  have hS : HasDerivAt (S b t) (-(H b t x)) x := h.const_sub 1
  have hG := (hS.log (S_pos hb ht hx).ne').neg
  rw [neg_div, neg_neg] at hG
  exact hG

theorem G_zero (b t : ℝ) : G b t 0 = 0 := by simp [G, S]

theorem G_strict (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) :
    StrictMonoOn (G b t) (Ici 0) := by
  refine strictMonoOn_of_deriv_pos (convex_Ici _)
    (fun _ hx ↦ (G_deriv hb ht hx).continuousAt.continuousWithinAt) ?_
  intro x hx
  have h : 0 ≤ x := interior_subset hx
  rw [(G_deriv hb ht h).deriv]
  exact div_pos (H_pos hb t _) (S_pos hb ht h)

theorem G_onto (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) {v : ℝ} (hv : 0 ≤ v) :
    ∃ x, 0 ≤ x ∧ G b t x = v := by
  have hlim : Tendsto (S b t) atTop (𝓝 0) :=
    (tendsto_integral_Ioi_zero (f := H b t) (μ := volume) tendsto_id).congr'
      ((eventually_ge_atTop 0).mono fun _ hx ↦ (S_tail hb ht hx).symm)
  obtain ⟨y,hy,hs⟩ := ((eventually_ge_atTop 0).and
    (hlim.eventually (gt_mem_nhds (exp_pos (-v))))).exists
  have h' : v ≤ G b t y := by
    have h := log_le_log (S_pos hb ht hy) hs.le
    rw [log_exp] at h
    unfold G
    linarith
  obtain ⟨x,hx,he⟩ := intermediate_value_Icc hy
    (show ContinuousOn (G b t) (Icc 0 y) from
      fun _ hu ↦ (G_deriv hb ht hu.1).continuousAt.continuousWithinAt)
    (show v ∈ Icc (G b t 0) (G b t y) from ⟨by rwa [G_zero], h'⟩)
  exact ⟨x, hx.1, he⟩

/-- The inverse cumulative hazard, extended to the whole clock axis. -/
noncomputable def invClock (b t v : ℝ) : ℝ :=
  if h : 0 < b ∧ t ∈ Icc (0 : ℝ) 1 then (G_onto h.1 h.2 (le_max_left 0 v)).choose else 0

private theorem spec (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (v : ℝ) :
    0 ≤ invClock b t v ∧ G b t (invClock b t v) = max 0 v := by
  rw [invClock, dite_eq_left ⟨hb, ht⟩]
  exact (G_onto hb ht (le_max_left 0 v)).choose_spec

theorem invClock_nonneg (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (v : ℝ) :
    0 ≤ invClock b t v := (spec hb ht v).1

theorem G_invClock (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) {v : ℝ} (hv : 0 ≤ v) :
    G b t (invClock b t v) = v := (spec hb ht v).2.trans (max_eq_right hv)

theorem invClock_zero (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) : invClock b t 0 = 0 :=
  (G_strict hb ht).injOn (invClock_nonneg hb ht _) le_rfl
    ((G_invClock hb ht le_rfl).trans (G_zero b t).symm)

theorem invClock_mono (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) : Monotone (invClock b t) := by
  intro v u h
  apply ((G_strict hb ht).le_iff_le (invClock_nonneg hb ht _) (invClock_nonneg hb ht _)).mp
  rw [(spec hb ht v).2, (spec hb ht u).2]
  exact max_le_max le_rfl h

theorem invClock_pos (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) {v : ℝ} (hv : 0 < v) :
    0 < invClock b t v := by
  apply ((G_strict hb ht).lt_iff_lt (show (0 : ℝ) ∈ Ici 0 from le_rfl)
    (invClock_nonneg hb ht _)).mp
  rwa [G_zero, G_invClock hb ht hv.le]

theorem invClock_measurable (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) :
    Measurable (invClock b t) := (invClock_mono hb ht).measurable

theorem invClock_lower (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) {v : ℝ} (hv : 0 ≤ v) :
    1 - exp (-v) ≤ c b t * invClock b t v := by
  have hx := invClock_nonneg hb ht v
  have h : exp (-v) = S b t (invClock b t v) := by
    calc
      _ = exp (-G b t (invClock b t v)) := by rw [G_invClock hb ht hv]
      _ = _ := by rw [G, neg_neg, exp_log (S_pos hb ht hx)]
  rw [h, S, sub_sub_cancel]
  refine (intervalIntegral.integral_mono_on hx ((H_cont ht).intervalIntegrable _ _)
    (intervalIntegrable_const (c := c b t)) (fun x _ ↦ H_le_c hb ht x)).trans_eq ?_
  rw [intervalIntegral.integral_const, sub_zero, smul_eq_mul, mul_comm]

theorem invClock_zero_limit (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) :
    Tendsto (invClock b t) (𝓝[>] 0) (𝓝[>] 0) := by
  refine tendsto_nhdsWithin_iff.mpr ⟨tendsto_order.mpr ⟨?_, ?_⟩, ?_⟩
  · exact fun _ ha ↦ Eventually.of_forall fun v ↦ ha.trans_le (invClock_nonneg hb ht v)
  · intro x hx
    have h : 0 < G b t x := (G_zero b t) ▸
      G_strict hb ht (show (0 : ℝ) ∈ Ici 0 from le_rfl) hx.le hx
    filter_upwards [self_mem_nhdsWithin, eventually_nhdsWithin_of_eventually_nhds
      (gt_mem_nhds h)] with v hv hv'
    apply ((G_strict hb ht).lt_iff_lt (invClock_nonneg hb ht v) hx.le).mp
    rwa [G_invClock hb ht (le_of_lt hv)]
  · filter_upwards [self_mem_nhdsWithin] with v hv
    exact invClock_pos hb ht hv

theorem invClock_ratio (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) :
    Tendsto (fun v ↦ c b t * invClock b t v / v) (𝓝[>] 0) (𝓝 1) := by
  have h : Tendsto (fun u ↦ G b t u / u) (𝓝[>] 0) (𝓝 (c b t)) := by
    have hd := (G_deriv hb ht le_rfl).tendsto_slope_zero.mono_left (nhdsGT_le_nhdsNE _)
    simpa [G_zero, S, c, smul_eq_mul, div_eq_inv_mul] using hd
  have hh := (tendsto_const_nhds (x := c b t)).div
    (h.comp (invClock_zero_limit hb ht)) (c_pos hb t).ne'
  rw [div_self (c_pos hb t).ne'] at hh
  apply hh.congr'
  filter_upwards [self_mem_nhdsWithin] with v hv
  change c b t / (G b t (invClock b t v) / invClock b t v) = _
  rw [G_invClock hb ht (le_of_lt hv), div_div_eq_mul_div]

private theorem Q_tail (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) {x : ℝ} (hx : 0 ≤ x) :
    Q b t (Ioi x) = ENNReal.ofReal (S b t x) := by
  rw [S_tail hb ht hx, Q, withDensity_apply _ measurableSet_Ioi,
    Measure.restrict_restrict_of_subset (Ioi_subset_Ioi hx)]
  exact (ofReal_integral_eq_lintegral_ofReal ((H_int hb ht).mono_set (Ioi_subset_Ioi hx))
    (ae_of_all _ fun u ↦ (H_pos hb t u).le)).symm

theorem invClock_law (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) :
    (expMeasure 1).map (invClock b t) = Q b t := by
  let _ : IsProbabilityMeasure (expMeasure 1) := isProbabilityMeasure_expMeasure one_pos
  let _ : IsProbabilityMeasure (Q b t) := probability hb ht
  let _ : IsProbabilityMeasure ((expMeasure 1).map (invClock b t)) :=
    (Measure.isProbabilityMeasure_map_iff (invClock_measurable hb ht).aemeasurable).mpr
      inferInstance
  have htail (x : ℝ) (hx : 0 ≤ x) :
      (expMeasure 1).map (invClock b t) (Ioi x) = Q b t (Ioi x) := by
    have hg : 0 ≤ G b t x := by
      simpa only [G_zero] using (G_strict hb ht).monotoneOn
        (show (0 : ℝ) ∈ Ici 0 from le_rfl) hx hx
    have he : invClock b t ⁻¹' Ioi x = Ioi (G b t x) := by
      ext v
      change x < invClock b t v ↔ G b t x < v
      rw [← (G_strict hb ht).lt_iff_lt hx (invClock_nonneg hb ht v), (spec hb ht v).2,
        lt_max_iff]
      simp [not_lt.mpr hg]
    rw [Measure.map_apply (invClock_measurable hb ht) measurableSet_Ioi, he,
      TauCeti.Probability.measure_Ioi_expMeasure one_pos, ite_eq_left hg, one_mul, G, neg_neg,
      exp_log (S_pos hb ht hx), Q_tail hb ht hx]
  apply Measure.ext_of_Iic
  intro x
  by_cases hx : 0 ≤ x
  · rw [← compl_Ioi, measure_compl measurableSet_Ioi (measure_ne_top _ _),
      measure_compl measurableSet_Ioi (measure_ne_top _ _), htail x hx, measure_univ, measure_univ]
  have h0 : Q b t (Ioi 0) = 1 := by rw [Q_tail hb ht le_rfl]; simp [S]
  have hQ : Q b t (Iic 0) = 0 := by
    rw [← compl_Ioi, measure_compl measurableSet_Ioi (measure_ne_top _ _), measure_univ, h0,
      tsub_self]
  have hH : ((expMeasure 1).map (invClock b t)) (Iic 0) = 0 := by
    rw [← compl_Ioi, measure_compl measurableSet_Ioi (measure_ne_top _ _), measure_univ,
      htail 0 le_rfl, h0, tsub_self]
  have hsub := Iic_subset_Iic.mpr (le_of_not_ge hx)
  rw [measure_mono_null hsub hQ, measure_mono_null hsub hH]

end Asymptotics.SkewTHalfQuantile
