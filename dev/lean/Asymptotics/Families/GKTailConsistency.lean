module

public import Asymptotics.Families.GKTailWald
import Mathlib.Analysis.SpecialFunctions.Integrability.Basic

set_option linter.style.header false

/-!
# Consistency of g-and-k fits with free tail and held skew

At a fixed positive scale, the log density has a constant upper bound.
At a held median the envelope can grow logarithmically near that point.
The logarithmic singularity is integrable in normal coordinates. The
result holds at every true exponent including zero.

## Deviations

The fitted median or scale must be held at truth. Both can be held.
The estimator is a measurable sequence maximizing the likelihood with
probability tending to one. No rate or limiting distribution is asserted.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport
open scoped Matrix ENNReal

namespace Asymptotics.GKTail

noncomputable section


variable {p q : Param} {g z : ℝ}

private def dip (z : ℝ) := (Icc (-1) 1).indicator (fun y ↦ |log y|) z

private theorem measurable_dip : Measurable dip :=
  by
    unfold dip
    apply Measurable.indicator _ measurableSet_Icc
    simp only [← Real.norm_eq_abs]
    exact measurable_log.norm

private theorem integrable_dip : Integrable dip (gaussianReal 0 1) := by
  have hi : IntervalIntegrable log volume (-1) 1 := intervalIntegral.intervalIntegrable_log'
  have hc : Continuous (gaussianPDFReal 0 1) := by
    rw [gaussianPDFReal_def]
    fun_prop
  have h := (intervalIntegrable_iff_integrableOn_Icc_of_le (by norm_num :
    (-1:ℝ) ≤ 1)).mp (hi.abs.mul_continuousOn hc.continuousOn)
  rw [gaussianReal_of_var_ne_zero _ one_ne_zero, integrable_withDensity_iff
    (measurable_gaussianPDF _ _) (ae_of_all _ fun _ ↦ gaussianPDF_lt_top)]
  refine (h.integrable_indicator measurableSet_Icc).congr (ae_of_all _ fun x ↦ ?_)
  dsimp only [dip, gaussianPDF]
  rw [ENNReal.toReal_ofReal (gaussianPDFReal_nonneg _ _ _)]
  by_cases hx : x ∈ Icc (-1:ℝ) 1 <;> simp [hx]

private theorem dip_upper (z : ℝ) : -log |z| ≤ dip z := by
  by_cases h : z ∈ Icc (-1:ℝ) 1
  · rw [dip, indicator_of_mem h, log_abs]
    exact neg_le_abs _
  · rw [dip, indicator_of_notMem h]
    have hh : 1 ≤ |z| := le_of_not_ge (fun ha ↦ h (abs_le.mp ha))
    exact neg_nonpos.mpr (log_nonneg hh)

theorem continuous_inverse (hp : p ∈ D) (g : ℝ) :
    Continuous (fun x ↦ inv g x p) := by
  let e := (mono hp g).orderIsoOfSurjective _ (surj hp g)
  have he : (fun x ↦ inv g x p) = e.symm := by
    funext x
    obtain ⟨y, rfl⟩ := surj hp g x
    exact (inv_eval hp g y).trans (e.symm_apply_apply y).symm
  rw [he]
  exact e.symm.continuous

private theorem dip_bound (hp : p ∈ D) (g : ℝ) {x : ℝ} (hx : x ≠ p.1.1) :
    -log |x - p.1.1| ≤ -log (p.1.2 / 5) + dip (inv g x p) := by
  obtain ⟨z, rfl⟩ := surj hp g x
  rw [inv_eval hp]
  have hz : z ≠ 0 := by
    intro h
    exact hx (by simp [h, Q, forward, GK.shape])
  have hs := hp.1
  have hb : |z| / 5 ≤ |(GK.shape g).B z| := by
    dsimp [GK.shape]
    rw [abs_mul, abs_of_pos (by positivity :
      0 < (9 * exp (g*z) + 1) / (5 * (exp (g*z) + 1)))]
    field_simp
    linarith [exp_pos (g*z)]
  have hl : p.1.2 / 5 * |z| ≤ |Q g p z - p.1.1| := by
    rw [Q, forward, add_sub_cancel_left, abs_mul,
      abs_of_pos (by positivity : 0 < p.1.2 * exp (p.2 * (GK.shape g).L z))]
    rw [div_mul_eq_mul_div, mul_div_assoc]
    exact mul_le_mul (le_mul_of_one_le_right hs.le (UnivariateML.GKTail.expansion g z hp.2))
      hb (by positivity) (by positivity)
  have h := log_le_log (by positivity) hl
  rw [log_mul (by positivity) (abs_pos.mpr hz).ne'] at h
  linarith [dip_upper z]

def fixedMedian (u : ℝ) : Hold := {a | a.1 = u}

def fixedScale (s : ℝ) : Hold := {a | a.2 = s}

theorem median_upper (hp : p ∈ D) (g : ℝ) : Upper g p (fixedMedian p.1.1) := by
  let _ := prob hp g
  have hi : Integrable (fun x ↦ dip (inv g x p)) (μ g p) := by
    change Integrable (dip ∘ fun x ↦ inv g x p) ((gaussianReal 0 1).map (Q g p))
    rw [integrable_map_measure
      (measurable_dip.comp (continuous_inverse hp g).measurable).aestronglyMeasurable
      (Q_cont hp g).measurable.aemeasurable]
    simpa only [Function.comp_def, inv_eval hp] using integrable_dip
  refine ⟨fun x ↦ log 1000 + 1 - log (p.1.2 / 5) + dip (inv g x p),
    (integrable_const _).add hi, ?_⟩
  have hn : ∀ᵐ x ∂μ g p, x ≠ p.1.1 := by simpa [ae_iff] using atomless hp g p.1.1
  filter_upwards [hn] with x hx
  intro q hq
  have he : q.1.1 = p.1.1 := hq.2
  have hd : 0 < |x - p.1.1| := abs_pos.mpr (sub_ne_zero.mpr hx)
  have hb := UnivariateML.GKTail.score_separated hq.1.1 hq.1.2 (eval_inv hq.1 g x)
    hd (by rw [he])
  rw [L_inv hq.1]
  linarith [dip_bound hp g hx, abs_nonneg (inv g x q)]

theorem scale_upper (hp : p ∈ D) (g : ℝ) : Upper g p (fixedScale p.1.2) := by
  let _ := prob hp g
  refine ⟨fun _ ↦ -log (p.1.2 / 500) + 1, integrable_const _, ae_of_all _ fun x q hq ↦ ?_⟩
  have he : q.1.2 = p.1.2 := hq.2
  rw [L_inv hq.1]
  exact (UnivariateML.GKTail.score_scale hq.1.1 hq.1.2 hp.1 he.ge g _).trans
    (sub_le_self _ (abs_nonneg _))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (sample : IIDSample P (μ g p)) {S : Set Param} (m : EstimatorSequence Ω Param)

theorem consistent_on {H : Hold} (hp : p ∈ S) (hS : S ⊆ adm H)
    (hH : IsClosed H) (hu : Upper g p H)
    (hm : MaximizesInProbability sample (L g) S m) :
    Consistent P m.estimate p := by
  apply consistent_of_competitive (hS hp) hH hu sample m
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  exact fun _ hbad h ↦ hbad ⟨hS h.1, h.2 hp⟩

/-- Median held at truth. Scale and tail may both vary. -/
theorem median_held (hp : p ∈ S) (hS : S ⊆ adm (fixedMedian p.1.1))
    (hm : MaximizesInProbability sample (L g) S m) : Consistent P m.estimate p :=
  consistent_on sample m hp hS (isClosed_eq continuous_fst continuous_const)
    (median_upper (hS hp).1 g) hm

/-- Scale held at truth. Median and tail may both vary. -/
theorem scale_held (hp : p ∈ S) (hS : S ⊆ adm (fixedScale p.1.2))
    (hm : MaximizesInProbability sample (L g) S m) : Consistent P m.estimate p :=
  consistent_on sample m hp hS (isClosed_eq continuous_snd continuous_const)
    (scale_upper (hS hp).1 g) hm

end
end Asymptotics.GKTail
end
