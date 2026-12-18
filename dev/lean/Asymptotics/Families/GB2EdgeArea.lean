module

public import Asymptotics.Families.GB2EdgeGap
public import Asymptotics.Families.GB2EdgeContinuous
public import Asymptotics.Families.GB2EdgeDensity
public import Asymptotics.Families.GB2EdgeEnvelope
import Mathlib.MeasureTheory.Integral.DominatedConvergence
import Mathlib.MeasureTheory.Measure.Haar.NormedSpace

set_option linter.style.header false

/-! # The first variation of the normalizing constant at a one-sided GB2 edge

Subtracting the translated exponential before integrating leaves a difference
with a common integrable envelope over all unit width directions. Its integral
identifies the drift in the limiting experiment, even as either width vanishes.
The argument avoids separate expansions in the two shape parameters.

## Deviations

The convergence is first order. The finer derivative estimates for exact
axis selection are separate from this result.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GB2Edge
noncomputable section

variable {r u k : ℝ}

theorem correction_scale (r u k : ℝ) {w : ℝ} (hw : 0 < w) :
    correction r (w*u) (w*k) = correction (r*w) u k := by
  have he : (fun z ↦ kernel r (w*u) (w*k) (w*z)) = kernel (r*w) u k := by
    ext z
    unfold kernel
    rw [penalty_scale _ _ _ hw]
    ring_nf
  have hi := Measure.integral_comp_mul_left (kernel r (w*u) (w*k)) w
  rw [he, abs_of_pos (inv_pos.mpr hw), smul_eq_mul] at hi
  unfold correction
  rw [hi, ← mul_assoc, mul_assoc r w, mul_inv_cancel₀ hw.ne', mul_one]

private def diff (r u k z : ℝ) :=
  (Ioi (0:ℝ)).indicator (fun x ↦ exp (-r*x)) z - kernel r u k z

private def envelope (z : ℝ) :=
  (Ioi (0:ℝ)).indicator (fun x ↦ 2 * exp (-1*x)) z +
  (Iic (0:ℝ)).indicator (fun x ↦ exp (1/2*x)) z

private theorem env_integrable : Integrable envelope volume :=
  (IntegrableOn.integrable_indicator
    ((integrableOn_exp_mul_Ioi (by norm_num : (-1:ℝ) < 0) 0).const_mul 2) measurableSet_Ioi).add
    ((integrableOn_exp_mul_Iic (by norm_num : (0:ℝ) < 1 / 2) 0).integrable_indicator
      measurableSet_Iic)

private theorem diff_meas (r : ℝ) (hu : 0 ≤ u) (hk : 0 ≤ k) : Measurable (diff r u k) := by
  have hm := (penalty_anti hu hk).measurable
  unfold diff kernel
  exact Measurable.sub (Measurable.indicator (by fun_prop) measurableSet_Ioi)
    (Measurable.exp (Measurable.sub (by fun_prop) (hm.const_mul _)))

private theorem diff_bound (hr : 0 ≤ r) (hr' : r ≤ 1 / 2) (hu : 0 ≤ u) (hk : 0 ≤ k)
    (hw : u + k = 1) (z : ℝ) : ‖diff r u k z‖ ≤ envelope z := by
  have hp := penalty_nonneg hu hk z
  have ha : 0 ≤ (1+r*k)*penalty u k z := by positivity
  rw [Real.norm_eq_abs]
  rcases lt_or_ge 0 z with hz|hz
  · simp only [diff, envelope, indicator_of_mem (show z ∈ Ioi (0:ℝ) from hz),
      indicator_of_notMem (show z ∉ Iic (0:ℝ) from hz.not_ge), add_zero, kernel]
    rw [exp_sub, div_eq_mul_inv, ← exp_neg, ← mul_one_sub,
      abs_of_nonneg (mul_nonneg (exp_pos _).le (sub_nonneg.mpr
        (exp_le_one_iff.mpr (neg_nonpos.mpr ha))))]
    have h1 := exp_le_one_iff.mpr (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hr) hz.le)
    have h2 : 1 - exp (-((1+r*k)*penalty u k z)) ≤ (1+r*k)*penalty u k z := by
      linarith [add_one_le_exp (-((1+r*k)*penalty u k z))]
    have h3 : 1+r*k ≤ 2 := by nlinarith
    rw [neg_one_mul]
    exact (mul_le_of_le_one_left (sub_nonneg.mpr
      (exp_le_one_iff.mpr (neg_nonpos.mpr ha))) h1).trans
        (h2.trans (mul_le_mul h3 (penalty_exp_bound hu hk hw hz.le) hp (by norm_num)))
  · simp only [diff, envelope, indicator_of_mem (show z ∈ Iic (0:ℝ) from hz),
      indicator_of_notMem (show z ∉ Ioi (0:ℝ) from not_lt.mpr hz), zero_add,
      zero_sub, abs_neg, kernel, abs_of_pos (exp_pos _)]
    have hl := penalty_lower hu hk (by rw [hw]; norm_num) z
    rw [hw, one_mul] at hl
    apply exp_le_exp.mpr
    nlinarith [mul_nonneg (mul_nonneg hr hk) hp]

private theorem diff_zero (u k z : ℝ) :
    diff 0 u k z = (Ioi (0:ℝ)).indicator (fun _ ↦ (1:ℝ)) z - exp (-penalty u k z) := by
  simp [diff, kernel]

theorem area_integrable (hu : 0 ≤ u) (hk : 0 ≤ k) (hw : u + k = 1) :
    Integrable (fun z : ℝ ↦ (Ioi (0:ℝ)).indicator (fun _ ↦ (1:ℝ)) z -
      exp (-penalty u k z)) volume := by
  simp_rw [← diff_zero]
  exact env_integrable.mono' (diff_meas 0 hu hk).aestronglyMeasurable
    (ae_of_all _ (diff_bound le_rfl (by norm_num) hu hk hw))

theorem drift_gap (hu : 0 ≤ u) (hk : 0 ≤ k) (hw : u + k = 1) (b : ℝ) :
    b + area (penalty u k) < ∫ z in Ioi 0, penalty u k (z-b) :=
  area_lt (penalty_nonneg hu hk) (penalty_anti hu hk).measurable (area_integrable hu hk hw) b
    (penalty_integrable hu hk hw b)

theorem drift_kink (hk : 0 ≤ k) (hw : 0 + k = 1) : area (penalty 0 k) < 0 := by
  apply area_neg (penalty_nonneg le_rfl hk) (penalty_anti le_rfl hk).measurable
    (area_integrable le_rfl hk hw)
  intro z hz
  simp [penalty, max_eq_right (neg_nonpos.mpr hz)]

private theorem diff_integral (hr : 0 < r) (hu : 0 ≤ u) (hk : 0 ≤ k) (hw : u + k = 1) :
    1 - r * (∫ z, diff r u k z) = r * ∫ z, kernel r u k z := by
  have hi := integrableOn_exp_mul_Ioi (neg_neg_of_pos hr) 0
  unfold diff
  rw [integral_sub (hi.integrable_indicator measurableSet_Ioi)
    (kernel_integrable hr hu hk (by rw [hw]; norm_num)), integral_indicator measurableSet_Ioi,
    integral_exp_mul_Ioi (neg_neg_of_pos hr), mul_zero, exp_zero]
  field_simp
  ring

variable {R U K : ℕ → ℝ}

private theorem diff_limit (hr : ∀ n, 0 ≤ R n) (hu : ∀ n, 0 ≤ U n) (hk : ∀ n, 0 ≤ K n)
    (hw : ∀ n, U n + K n = 1) (tr : Tendsto R atTop (𝓝 0))
    (tu : Tendsto U atTop (𝓝 u)) (tk : Tendsto K atTop (𝓝 k)) :
    Tendsto (fun n ↦ ∫ z, diff (R n) (U n) (K n) z) atTop (𝓝 (area (penalty u k))) := by
  have hw' := tendsto_nhds_unique (tu.add tk) (tendsto_const_nhds.congr fun n ↦ (hw n).symm)
  unfold area
  simp_rw [← diff_zero]
  apply tendsto_integral_filter_of_dominated_convergence envelope
  · exact Eventually.of_forall fun n ↦ (diff_meas _ (hu n) (hk n)).aestronglyMeasurable
  · filter_upwards [tr.eventually (gt_mem_nhds (by norm_num : (0:ℝ)<1 / 2))] with n hn
    exact ae_of_all _ (diff_bound (hr n) hn.le (hu n) (hk n) (hw n))
  · exact env_integrable
  · refine ae_of_all _ fun z ↦ ?_
    have ht := penalty_limit hu hk (by rw [hw']; norm_num) tu tk (tendsto_const_nhds (x := z))
    have he := Real.continuous_exp.continuousAt.tendsto.comp (tr.neg.mul_const z)
    have hm := Real.continuous_exp.continuousAt.tendsto.comp
      ((tr.neg.mul_const z).sub (((tr.mul tk).const_add 1).mul ht))
    by_cases hz : z ∈ Ioi (0:ℝ)
    · simpa only [Function.comp_def, diff, kernel, indicator_of_mem hz] using he.sub hm
    · simpa only [Function.comp_def, diff, kernel, indicator_of_notMem hz] using
        (tendsto_const_nhds (x := (0:ℝ))).sub hm

/-- Per unit total width. A zero rate argument gives the limiting drift. -/
def drift (r u k : ℝ) :=
  if 0 < r then correction r u k / r else area (penalty u k)

private theorem sandwich (hr : 0 ≤ r) (hu : 0 ≤ u) (hk : 0 ≤ k) (hw : u + k = 1) :
    let m := ∫ z, diff r u k z
    m ≤ drift r u k ∧ drift r u k ≤ m / (1-r*m) := by
  dsimp only
  rcases hr.eq_or_lt with rfl|hr
  · simp [drift, diff_zero, area]
  let m := ∫ z, diff r u k z
  have hm : 0 < 1-r*m := by
    unfold m
    rw [diff_integral hr hu hk hw, kernel_mass hr hu hk (by rw [hw]; norm_num)]
    positivity
  rw [drift, ite_eq_left hr, correction, ← diff_integral hr hu hk hw]
  change m ≤ -log (1-r*m) / r ∧ -log (1-r*m) / r ≤ m / (1-r*m)
  constructor
  · rw [le_div_iff₀ hr]
    linarith [log_le_sub_one_of_pos hm]
  · have h := log_le_sub_one_of_pos (inv_pos.mpr hm)
    rw [log_inv] at h
    apply (div_le_div_of_nonneg_right h hr.le).trans
    exact le_of_eq (by field_simp; ring)

/-- Simultaneous convergence at all directions, including both open axes.
The parameter r is total physical width times the bulk rate. -/
theorem drift_limit (hr : ∀ n, 0 ≤ R n) (hu : ∀ n, 0 ≤ U n) (hk : ∀ n, 0 ≤ K n)
    (hw : ∀ n, U n + K n = 1) (tr : Tendsto R atTop (𝓝 0))
    (tu : Tendsto U atTop (𝓝 u)) (tk : Tendsto K atTop (𝓝 k)) :
    Tendsto (fun n ↦ drift (R n) (U n) (K n)) atTop (𝓝 (area (penalty u k))) := by
  have ht := diff_limit hr hu hk hw tr tu tk
  have hd := (tr.mul ht).const_sub 1
  rw [zero_mul, sub_zero] at hd
  have hh := ht.div hd one_ne_zero
  rw [div_one] at hh
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le ht hh
    (fun n ↦ (sandwich (hr n) (hu n) (hk n) (hw n)).1)
    (fun n ↦ (sandwich (hr n) (hu n) (hk n) (hw n)).2)

end
end Asymptotics.GB2Edge
end
