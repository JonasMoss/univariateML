module

public import UnivariateML.Family.Poilog
public import Asymptotics.Families.DiscreteCommon
public import Asymptotics.Confine.MeanGapSlack

set_option linter.style.header false

/-! # Consistency of Poisson-lognormal likelihood maximizers

Applies on the full domain including the Poisson boundary and to any
restriction containing the truth, such as fixed meanlog or sdlog.

## Deviations

The probability statement concerns a measurable sequence maximizing
with probability tending to one. It does not select a numerical root
or provide a free-scale limit distribution.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory UnivariateML.Poilog

namespace Asymptotics.Poilog

noncomputable def logDensity (k : ℕ) (p : Parameter) := Real.log (mass p k)

theorem exp_logDensity (p : Parameter) (k : ℕ) :
    DiscreteCommon.mass logDensity p k = mass p k :=
  Real.exp_log (mass_pos p k)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Parameter}

theorem excludes_away {D : Set Parameter} (hD : D ⊆ domain) (hp : p ∈ D)
    (sample : IIDSample P (law p)) {ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, Excludes P (meanGap sample logDensity p)
      (D ∩ {q | ε ≤ dist q p}) δ := by
  obtain ⟨F,d,hd,h⟩ := finite_separation (hD hp) hε
  apply DiscreteCommon.excludes_of_count_law sample
    (fun q _ ↦ by
      rw [funext (exp_logDensity q)]
      exact UnivariateML.MixedPoisson.normalized (measurable_rate q) (rate_pos q))
    hp (integrable_log_mass p) (fun k ↦ by rw [exp_logDensity, singleton]) F hd
  intro q hq
  obtain ⟨j,hj,hj'⟩ := h q (hD hq.1) hq.2
  exact ⟨hq.1,j,hj,by rw [exp_logDensity,exp_logDensity]; exact hj'⟩

omit [IsProbabilityMeasure P] in
/-- A positive observation occurs almost surely, and from then on
a maximizing parameter exists for every nonempty closed restriction. -/
theorem ae_eventually_exists_mle (sample : IIDSample P (law p)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ D : Set Parameter, IsClosed D → D.Nonempty →
      ∃ q ∈ D, IsMaxOn (sampleLogLikelihood sample logDensity n ω) D q := by
  let f (x : ℕ) := if x = 1 then (1 : ℝ) else 0
  have hint : Integrable f (law p) :=
    (integrable_const (1 : ℝ)).mono' Measurable.of_discrete.aestronglyMeasurable
      (ae_of_all _ fun x ↦ by unfold f; split_ifs <;> norm_num)
  have h := sample.empiricalMean_tendsto_ae Measurable.of_discrete hint
  have he : ∫ x, f x ∂law p = mass p 1 :=
    DiscreteCommon.frequency_integral_mass _ (singleton p) 1
  rw [he] at h
  filter_upwards [h] with ω hω
  filter_upwards [hω.eventually (Ioi_mem_nhds (mass_pos p 1))] with n hn
  have hw : ∃ i < n, 0 < sample.obs i ω := by
    by_contra! hzero
    have hsum : (∑ i ∈ Finset.range n, f (sample.obs i ω)) = 0 := by
      apply Finset.sum_eq_zero
      intro i hi
      simp [f, Nat.eq_zero_of_le_zero (hzero i (Finset.mem_range.mp hi))]
    change 0 < empiricalMean sample f n ω at hn
    simp [empiricalMean,hsum] at hn
  obtain ⟨i,hi,hx⟩ := hw
  intro D hD hne
  exact exists_mle (x := fun j ↦ sample.obs j ω) hi hx hD hne

theorem consistent {D : Set Parameter} (hD : D ⊆ domain) (hp : p ∈ D)
    (sample : IIDSample P (law p))
    (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity D m) :
    Consistent P m.estimate p := by
  have he := fun ε hε ↦ excludes_away hD hp sample (ε := ε) hε
  obtain ⟨d,hd,h⟩ := he 1 one_pos
  apply consistent_of_positive_excludes m (K := D) (domain := D) (slack := fun _ _ ↦ 0)
    ⟨d,hd,h.mono (by simp) le_rfl⟩ he
    (by rw [tendstoInMeasure_iff_dist]; intro ε hε; simp [not_le.mpr hε])
  exact hm.meanGap_le_slack hp fun _ _ ↦ le_rfl

end Asymptotics.Poilog
end
