module

public import Asymptotics.Families.GPDUnitScore
public import Asymptotics.Families.GPDUnitWinner
import all Asymptotics.Endpoint.GPDJoint
import all Asymptotics.Endpoint.GPDJointLimit
import all Asymptotics.Endpoint.PowerBeta
import all UnivariateML.Family.Endpoint

set_option linter.style.header false

/-!
# Verification of the uniform GPD profile bounds

Ordinary consistency localizes the fit. Only the observed score and
maximum gap need tightness before applying the deterministic comparison.

## Deviations

The normalized sample consists of excesses over the held threshold.
Every measurable selection of exact global fits is allowed, with exact
maximization almost surely for each positive sample size.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

namespace Face

theorem highProbability_tendsto {E : Type*} [NormedAddCommGroup E]
    {X : ℕ → Ω → E} {u : E} (h : Consistent P X u) :
    Tendsto (fun nw ↦ X nw.1 nw.2) (highProbability P) (𝓝 u) := by
  rw [Metric.tendsto_nhds]
  intro ε hε
  rw [highProbability_iff]
  simpa only [not_lt] using tendstoInMeasure_iff_dist.mp h ε hε

theorem highProbability_of_ae {Q : ℕ × Ω → Prop}
    (h : ∀ᶠ n in atTop, ∀ᵐ w ∂P, Q (n, w)) :
    ∀ᶠ nw in highProbability P, Q nw := by
  rw [highProbability_iff]
  apply tendsto_const_nhds.congr'
  filter_upwards [h] with n hn
  exact (ae_iff.mp hn).symm

/-- A high probability comparison can be restricted to each fixed
ball in a reference statistic bounded in probability. -/
theorem highProbability_of_bounded {E : Type*} [NormedAddCommGroup E]
    {X : ℕ → Ω → E} {Q : ℕ × Ω → Prop} (hb : BoundedInProbability P X)
    (h : ∀ C > (0 : ℝ), ∀ᶠ nw in highProbability P, ‖X nw.1 nw.2‖ ≤ C → Q nw) :
    ∀ᶠ nw in highProbability P, Q nw := by
  rw [highProbability_iff]
  refine tendsto_order.mpr ⟨fun _ h ↦ Eventually.of_forall fun _ ↦ h.trans_le bot_le, ?_⟩
  intro η hη
  have hhalf : 0 < η / 2 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨R, hR, ht⟩ := hb _ hhalf
  have hl := (highProbability_iff.mp (h (R+1) (by positivity))).eventually (Iio_mem_nhds hhalf)
  filter_upwards [ht, hl] with n hn hx
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add hn hx).trans_le (ENNReal.add_halves η).le)
  intro w hw
  by_cases hh : R < ‖X n w‖
  · exact Or.inl hh
  exact Or.inr fun hf ↦ hw (hf ((not_lt.mp hh).trans (lt_add_one _).le))

end Face

namespace Endpoint.GPDJoint.Unit

open Face UnitProfile

variable [IsProbabilityMeasure P]

private theorem moment_bound (D : IIDSample P (distanceLaw 1)) :
    ∃ K : ℝ, ∀ᶠ nw in highProbability P,
      ∑ i : Fin nw.1, moment (D.obs i nw.2) ≤ nw.1 * K := by
  let := distanceLaw_probability one_pos
  have hm : Measurable moment := by unfold moment; fun_prop
  have hi : Integrable moment (distanceLaw 1) :=
    SupportFractionalInverseMoment.integrable_rpow_neg uniform_edge.1 uniform_edge.2
      (by norm_num) (by norm_num)
  let K := ∫ x, moment x ∂distanceLaw 1
  have hc : Consistent P (empiricalMean D moment) K :=
    tendstoInMeasure_of_tendsto_ae (fun n ↦ by
      unfold empiricalMean
      exact ((Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦
        hm.comp_aemeasurable (D.law i).aemeasurable).const_smul (n : ℝ)⁻¹).aestronglyMeasurable)
      (D.empiricalMean_tendsto_ae hm hi)
  refine ⟨K + 1, ?_⟩
  filter_upwards [(highProbability_tendsto hc).eventually (Iio_mem_nhds (lt_add_one _)),
    highProbability_atTop P (eventually_gt_atTop (0 : ℕ))] with nw hh hn
  change empiricalMean D moment nw.1 nw.2 < K + 1 at hh
  rw [empiricalMean, smul_eq_mul, ← Fin.sum_univ_eq_sum_range] at hh
  exact ((inv_mul_lt_iff₀ (by positivity : 0 < (nw.1 : ℝ))).mp hh).le

omit [IsProbabilityMeasure P] in
private theorem score_formula (D : IIDSample P (distanceLaw 1))
    {n : ℕ} (hn : 0 < n) (w : Ω) :
    -normalizedScore D (distanceScore 1) n w * sqrt n =
      n + ∑ i : Fin n, log (D.obs i w) := by
  have ht : 0 < sqrt (n : ℝ) := by positivity
  simp only [normalizedScore, smul_eq_mul, distanceScore, inv_one, Finset.sum_sub_distrib,
    Finset.sum_neg_distrib, Finset.sum_const, Finset.card_range, nsmul_eq_mul, mul_one]
  rw [← Fin.sum_univ_eq_sum_range]
  field_simp
  ring

private theorem data_good (s : IIDSample P (powerBetaLaw 1))
    (M : EstimatorSequence Ω (ℝ × ℝ)) (hf : GlobalFits s M) :
    ∀ᶠ nw in highProbability P,
      let D := distanceSample s
      let A := endpointEstimate M nw.1 nw.2
      let B := shapeEstimate M nw.1 nw.2
      (∀ i, 0 < D.obs i nw.2 ∧ D.obs i nw.2 < 1) ∧ 1 ≤ B ∧
      IsMaxOn (fitLikelihood (fun i : Fin nw.1 ↦ 1 - D.obs i nw.2)) fitDomain (unchart A B) := by
  have hx : ∀ᵐ w ∂P, ∀ i, 0 < s.obs i w ∧ s.obs i w < 1 := ae_all_iff.mpr fun i ↦
    ((s.law i).ae_iff (show Measurable (fun x : ℝ ↦ 0 < x ∧ x < 1) by fun_prop)).mpr
      (powerBetaLaw_support one_pos)
  have hc := highProbability_tendsto (global_consistency_one_le le_rfl s M hf)
  have hξ := hc.snd_nhds.eventually (Iio_mem_nhds (show (unchart 1 1).2 < 0 by norm_num [unchart]))
  have hm : ∀ᶠ nw in highProbability P, (∀ i, 0 < s.obs i nw.2 ∧ s.obs i nw.2 < 1) ∧
      M.estimate nw.1 nw.2 ∈ fitDomain ∧
      IsMaxOn (fitLikelihood (fun i : Fin nw.1 ↦ s.obs i nw.2)) fitDomain (M.estimate nw.1 nw.2) :=
    highProbability_of_ae (by
      filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
      exact hx.and (hf n hn))
  filter_upwards [hm, hξ] with nw h hh
  change (M.estimate nw.1 nw.2).2 < 0 at hh
  refine ⟨fun i ↦ ?_, ?_, ?_⟩
  · change 0 < 1 - s.obs i nw.2 ∧ 1 - s.obs i nw.2 < 1
    exact ⟨sub_pos.mpr (h.1 i).2, sub_lt_self _ (h.1 i).1⟩
  · exact (le_div_iff_of_neg hh).mpr (by rw [one_mul]; exact h.2.1.2)
  · simp only [endpointEstimate, shapeEstimate, unchart_chart hh.ne, distanceSample,
      Function.comp_apply, sub_sub_cancel]
    exact h.2.2


private theorem min_tendsto (s : IIDSample P (powerBetaLaw 1)) :
    Tendsto (fun nw ↦ Threshold.sampleMin (distanceSample s) nw.1 nw.2)
      (highProbability P) (𝓝 0) := by
  let := isProbabilityMeasure_expMeasure (one_pos : (0 : ℝ) < 1)
  rw [Metric.tendsto_nhds]
  intro ε hε
  refine highProbability_of_bounded (boundedInProbability_of_limit (uniform_gap_score s)) ?_
  intro C hC
  filter_upwards [highProbability_atTop P
    (tendsto_natCast_atTop_atTop.eventually (eventually_gt_atTop (C / ε)))] with nw hn
  intro hh
  have h1 := (norm_fst_le _).trans hh
  rw [Real.dist_eq, sub_zero]
  rw [Real.norm_eq_abs, abs_mul, Nat.abs_cast] at h1
  have hh' := (div_lt_iff₀ hε).mp hn
  exact lt_of_mul_lt_mul_left (h1.trans_lt hh') (Nat.cast_nonneg _)

theorem profile (s : IIDSample P (powerBetaLaw 1))
    (M : EstimatorSequence Ω (ℝ × ℝ)) (hf : GlobalFits s M) :
    let D := distanceSample s
    let z := fun n w ↦ -normalizedScore D (distanceScore 1) n w
    let c := fun (n : ℕ) w ↦ (n : ℝ) * sqrt n *
      (endpointEstimate M n w - (1 - Threshold.sampleMin D n w))
    Approximates P z 0 (rootNError (shapeEstimate M) 1) c 0 0 := by
  intro D z c
  let := distanceLaw_probability one_pos
  let : NullSingletonClass (distanceLaw 1) := by rw [uniform_distance]; infer_instance
  let := isProbabilityMeasure_expMeasure (one_pos : (0 : ℝ) < 1)
  let H (n : ℕ) (w : Ω) := endpointEstimate M n w - (1 - Threshold.sampleMin D n w)
  suffices hs : Approximates P z 0 (rootNError (shapeEstimate M) 1)
      (fun n w ↦ (n : ℝ) * sqrt n * H n w / 1) 0 0 by simpa only [div_one] using hs
  apply of_endpoint_score uniform_edge.1 uniform_edge.2 D one_pos
  intro δ hδ
  obtain ⟨ha, hb⟩ := chart_consistent_one_le le_rfl M (global_consistency_one_le le_rfl s M hf)
  have hA := highProbability_tendsto ha
  have hB := highProbability_tendsto hb
  have hm := min_tendsto s
  have hH : Tendsto (fun nw ↦ H nw.1 nw.2) (highProbability P) (𝓝 0) := by
    simpa only [sub_zero, sub_self] using hA.sub (hm.const_sub 1)
  obtain ⟨K,hK⟩ := moment_bound D
  let ρ := sqrt (δ / 2)
  have hρ : 0 < ρ := by unfold ρ; positivity
  have hs : Tendsto (fun nw ↦ 2 * (H nw.1 nw.2) ^ (1 / 4 : ℝ) * K)
      (highProbability P) (𝓝 0) := by
    simpa using (((Real.continuous_rpow_const (by norm_num :
      0 ≤ (1 / 4 : ℝ))).continuousAt.tendsto.comp hH).const_mul 2).mul_const K
  have hd : Tendsto (fun nw ↦ |shapeEstimate M nw.1 nw.2 / endpointEstimate M nw.1 nw.2 - 1|)
      (highProbability P) (𝓝 0) := by
    simpa using ((hB.div hA one_ne_zero).sub_const 1).abs
  refine highProbability_of_bounded (boundedInProbability_of_limit (uniform_gap_score s)) ?_
  intro C hC
  let ε := δ / (2 * C + 8)
  have hε : 0 < ε := by unfold ε; positivity
  have hn := Real.tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))
  filter_upwards [data_good s M hf, hK, hs.eventually (Iio_mem_nhds hρ),
    hd.eventually (Iio_mem_nhds hδ), hm.eventually (Iio_mem_nhds (by norm_num : (0:ℝ) < 1/2)),
    hA.eventually (Ioo_mem_nhds zero_lt_one one_lt_two),
    hB.eventually (Iio_mem_nhds (show (1 : ℝ) < 1 + δ / 2 by linarith)),
    highProbability_atTop P (eventually_gt_atTop (0 : ℕ)),
    highProbability_atTop P (hn.eventually (eventually_ge_atTop C)),
    highProbability_atTop P (hn.eventually (eventually_ge_atTop (4 * C / δ))),
    log_trials uniform_edge.1 uniform_edge.2 D hC hε]
    with nw hfit hk hr hd' hm' ha' hb' hn' ht ht' hl
  intro hbound
  rcases nw with ⟨n, w⟩
  dsimp only [Function.comp_apply, Set.mem_Iio, Set.mem_Ioo] at *
  have h1 := (norm_fst_le _).trans hbound
  have h2 := (norm_snd_le _).trans hbound
  have hgap : n * Threshold.sampleMin D n w ≤ C := (le_abs_self _).trans h1
  have hz : max (z n w) 0 ≤ C := max_le ((neg_le_abs _).trans h2) hC.le
  have he : 1 - Threshold.sampleMin D n w + H n w = endpointEstimate M n w :=
    add_sub_cancel _ _
  obtain ⟨hmin, hj⟩ := UnivariateML.Endpoint.min_spec hn' (fun i : Fin n ↦ D.obs i w)
  rw [← Threshold.sampleMin_eq_fin D hn'] at hmin hj
  refine winner (m := Threshold.sampleMin D n w) hn' (fun i ↦ D.obs i w)
    (fun i ↦ hfit.1 i) hmin hj hm'.le (score_formula D hn' w) (by rw [he]; exact ha'.1)
    (by rw [he]; exact ha'.2.le) hfit.2.1 (by rw [he]; exact hfit.2.2)
    (by rw [he]; exact hd'.le) (by linarith only [hb']) hδ ?_
    (sq_sqrt (by positivity : 0 ≤ δ / 2)).le hk hr.le hε ?_ (hz.trans ht) (hl.2 hgap)
  · linarith only [hgap, (div_le_iff₀ hδ).mp ht']
  · exact (mul_le_mul_of_nonneg_right (by linarith only [hz] : 2 * max (z n w) 0 + 8 ≤
      2 * C + 8) hε.le).trans_eq (mul_div_cancel₀ _ (by positivity))

end Endpoint.GPDJoint.Unit

end Asymptotics

end
