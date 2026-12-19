module

public import Asymptotics.Families.LeftGammaRace
public import Asymptotics.Families.GPDUnitProfile
import Asymptotics.Basic.Empirical
import TauCeti.Probability.Distributions.Exponential.Basic

set_option linter.style.header false

/-! # Bulk rate of an approximate left gamma maximizer

At a fixed fitted width, replace the fitted rate by the reciprocal
sample mean. Both rates are consistent, so the change of the edge
term vanishes on bounded width windows. The bulk gain bounds a squared
error, which identifies the rate on the root-n scale.

## Deviations

The assumptions are rate consistency, tightness of fitted widths,
feasibility with high probability and approximate maximization in the
rate on bounded windows. The deterministic comparison allows zero width.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaSoft
open Face LeftGammaRace
open Twopiece4GedProfilePath (path_eval criterion)
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {r : ℝ}

theorem mean_consistent (hr : 0 < r) (s : IIDSample P (expMeasure r)) :
    Consistent P (empiricalMean s id) r⁻¹ := by
  let _ := isProbabilityMeasure_expMeasure hr
  obtain ⟨hl, hm, _⟩ := Threshold.exponential_moments hr
  have ht := s.empiricalMean_tendsto_ae measurable_id (hl.integrable (by norm_num))
  simp only [id_eq, hm] at ht
  refine tendstoInMeasure_of_tendsto_ae (fun n ↦ ?_) ht
  exact ((Finset.aemeasurable_fun_sum _ fun i _ ↦
    (s.law i).aemeasurable).const_mul (n : ℝ)⁻¹).aestronglyMeasurable

theorem local_uniform (hr : 0 < r) (s : IIDSample P (expMeasure r))
    {A : ℕ × Ω → ℝ} (hc : Tendsto A (highProbability P) (𝓝 r))
    {R ε : ℝ} (hR : 0 < R) (he : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ hn : 0 < i.1, ∀ t ∈ Icc (0 : ℝ) R,
      |localCriterion hn (marks s i.1 i.2) (A i / r) t -
        Twopiece4GedProfilePath.criterion hn (marks s i.1 i.2) t| < ε := by
  obtain ⟨δ, hδ, hd⟩ := drift_uniform hR (half_pos he)
  have hc' : Tendsto (fun i ↦ A i / r) (highProbability P) (𝓝 1) := by
    simpa only [div_self hr.ne'] using hc.div_const r
  apply highProbability_of_bounded (boundedInProbability_of_limit (sample_path_limit hr s hR))
  intro C hC
  have hu := Metric.tendsto_nhds.mp hc' (min δ (ε / 2 / C)) (by positivity)
  filter_upwards [hc'.eventually (lt_mem_nhds zero_lt_one), hu, highProbability_atTop P hd]
    with i hi hsmall hdi hnorm hn t ht
  rw [Real.dist_eq, lt_min_iff] at hsmall
  let y := Twopiece4GedProfilePath.criterion hn (marks s i.1 i.2) t
  have hy : |y| ≤ C := by
    have h := (ContinuousMap.norm_coe_le_norm (samplePath R s i.1 i.2) ⟨t, ht⟩).trans hnorm
    rw [samplePath, path_eval hn, Real.norm_eq_abs] at h
    exact h
  have he' : |(A i / r - 1) * y| < ε / 2 := by
    rw [abs_mul]
    exact (mul_le_mul_of_nonneg_left hy (abs_nonneg _)).trans_lt
      ((lt_div_iff₀ hC).mp hsmall.2)
  have h₁ := abs_lt.mp (hdi _ hsmall.1 t ht)
  have h₂ := abs_lt.mp he'
  rw [local_eq hn _ hi ht.1]
  unfold y at h₂
  exact abs_lt.mpr ⟨by linarith only [h₁.1, h₂.1], by linarith only [h₁.2, h₂.2]⟩

private theorem bulk_drop {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} {A t y : ℝ}
    (ha : 0 < A) (hy : 0 < y) (hm : (∑ i, x i) / (n : ℝ) = y) (r : ℝ) :
    (n : ℝ) * (sqrt (A * y) - 1) ^ 2 ≤ profiled hn r x (y⁻¹, t) - profiled hn r x (A, t) +
      (localCriterion hn (rawMarks r x) (A / r) t -
       localCriterion hn (rawMarks r x) (y⁻¹ / r) t) := by
  have hv := mul_pos ha hy
  have hlog := log_le_sub_one_of_pos (sqrt_pos.mpr hv)
  rw [log_sqrt hv.le] at hlog
  have hk : (sqrt (A * y) - 1) ^ 2 ≤ A * y - 1 - log (A * y) := by
    nlinarith [sq_sqrt hv.le]
  have he := (div_eq_iff (by positivity : (n : ℝ) ≠ 0)).mp hm
  apply (mul_le_mul_of_nonneg_left hk (Nat.cast_nonneg n)).trans_eq
  simp only [profiled, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul, ← Finset.mul_sum, he, log_mul ha.ne' hy.ne', log_inv,
    ← mul_assoc, inv_mul_cancel₀ hy.ne']
  ring

theorem bulk_inverse_negligible (hr : 0 < r) (s : IIDSample P (expMeasure r))
    (m : EstimatorSequence Ω (ℝ × ℝ))
    (hc : Consistent P (fun n ω ↦ (m.estimate n ω).1) r)
    (hd : ∀ᶠ i in highProbability P, m.estimate i.1 i.2 ∈ profileDomain)
    (ht : BoundedInProbability P (fun n ω ↦ (m.estimate n ω).2))
    (hfit : ∀ R > (0 : ℝ), ∀ ε > (0 : ℝ), ∀ᶠ i in highProbability P,
      ∀ hn : 0 < i.1, (m.estimate i.1 i.2).2 ≤ R → ∀ A ∈ Ioc (0 : ℝ) R,
        profiled hn r (fun j ↦ s.obs j i.2) (A, (m.estimate i.1 i.2).2) ≤
          profiled hn r (fun j ↦ s.obs j i.2) (m.estimate i.1 i.2) + ε) :
    TendstoInMeasure P (fun (n : ℕ) ω ↦ sqrt (n : ℝ) *
      ((m.estimate n ω).1⁻¹ - empiricalMean s id n ω)) atTop (fun _ ↦ 0) := by
  let A (i : ℕ × Ω) := (m.estimate i.1 i.2).1
  let y (i : ℕ × Ω) := empiricalMean s id i.1 i.2
  let t (i : ℕ × Ω) := (m.estimate i.1 i.2).2
  have ha : Tendsto A (highProbability P) (𝓝 r) := highProbability_tendsto hc
  have hy : Tendsto y (highProbability P) (𝓝 r⁻¹) :=
    highProbability_tendsto (mean_consistent hr s)
  have hb : Tendsto (fun i ↦ (y i)⁻¹) (highProbability P) (𝓝 r) := by
    simpa only [inv_inv] using hy.inv₀ (inv_ne_zero hr.ne')
  have hp := hy.eventually (lt_mem_nhds (inv_pos.mpr hr))
  let e (i : ℕ × Ω) := sqrt (i.1 : ℝ) * (sqrt (A i * y i) - 1)
  have he : Tendsto e (highProbability P) (𝓝 0) := by
    rw [Metric.tendsto_nhds]
    intro ε hε
    apply highProbability_of_bounded ht
    intro C hC
    let R := C + r + 1
    have hR : 0 < R := by unfold R; positivity
    have hrR : r < R := by unfold R; linarith
    have hδ : 0 < ε ^ 2 / 3 := by positivity
    filter_upwards [hd, hp, hb.eventually (gt_mem_nhds hrR),
      highProbability_atTop P (eventually_gt_atTop (0 : ℕ)),
      hfit R hR _ hδ, local_uniform hr s ha hR hδ, local_uniform hr s hb hR hδ]
      with i hi hyi hbi hn hf h₁ h₂ hw
    have ht' : t i ∈ Icc (0 : ℝ) R := by
      have hu : t i ≤ C := (le_abs_self _).trans hw
      exact ⟨hi.2, hu.trans (by unfold R; linarith)⟩
    have hmax := hf hn ht'.2 (y i)⁻¹ ⟨inv_pos.mpr hyi, le_of_lt hbi⟩
    have hm : (∑ j : Fin i.1, s.obs j i.2) / (i.1 : ℝ) = y i := by
      rw [Fin.sum_univ_eq_sum_range (f := fun j : ℕ ↦ s.obs j i.2)]
      simp [y, empiricalMean, div_eq_mul_inv, mul_comm]
    have hcost := bulk_drop hn (t := t i) (show 0 < A i from hi.1) hyi hm r
    have hu := (abs_lt.mp (h₁ hn _ ht')).2
    have hl := (abs_lt.mp (h₂ hn _ ht')).1
    change profiled hn r (fun j ↦ s.obs j i.2) ((y i)⁻¹, t i) ≤
      profiled hn r (fun j ↦ s.obs j i.2) (A i, t i) + ε ^ 2 / 3 at hmax
    have hs : (e i) ^ 2 < ε ^ 2 := by
      unfold e
      rw [mul_pow, sq_sqrt (Nat.cast_nonneg _)]
      unfold marks at hu hl
      unfold rawMarks at hcost
      linarith only [hmax, hcost, hu, hl]
    rw [Real.dist_eq, sub_zero]
    exact lt_of_pow_lt_pow_left₀ 2 hε.le (by simpa using hs)
  have hk := he.mul (((ha.mul hy).sqrt.add_const 1).div ha hr.ne')
  rw [zero_mul] at hk
  have hx : Tendsto (fun i : ℕ × Ω ↦ sqrt (i.1 : ℝ) * ((A i)⁻¹ - y i))
      (highProbability P) (𝓝 0) := by
    apply (show Tendsto _ _ (𝓝 (0 : ℝ)) from by simpa only [neg_zero] using hk.neg).congr'
    filter_upwards [hd, hp] with i hi hyi
    have hi' : 0 < A i := hi.1
    have hs := sq_sqrt (mul_pos hi' hyi).le
    unfold e
    simp only [Pi.div_apply]
    field_simp
    linear_combination -sqrt (i.1 : ℝ) * hs
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  simpa only [not_lt] using highProbability_iff.mp (Metric.tendsto_nhds.mp hx ε hε)

end
end Asymptotics.GenBetaSoft
end
