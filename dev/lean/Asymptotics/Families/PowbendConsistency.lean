module

public import Asymptotics.Families.Powbend
public import Asymptotics.Families.PowbendGap
import all Asymptotics.ExpFamily.Families.Zeta
import Mathlib.MeasureTheory.Integral.Bochner.SumMeasure

set_option linter.style.header false

/-!
# Strong consistency throughout the power-bend domain

Every admissible law has finite entropy. This gives a common probability-one
event for all estimators that eventually match or exceed the true likelihood,
including every correctly held submodel. This argument also applies to a
fitted cutoff at zero, without a finite first rank moment.

## Deviations

At a fitted zero-cutoff truth the result is consistency. No scaling or weak
limit of the estimation error at that boundary is claimed.
-/

@[expose] public section

open Set MeasureTheory ProbabilityTheory Filter Topology Real RealInnerProductSpace
open scoped Matrix

namespace Asymptotics.Powbend

open UnivariateML.Powbend ExpFamily

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {p : Param}

/-- The empirical distribution and likelihood use the same shifted count index. -/
def data (sample : IIDSample P (law p)) (n : ℕ) (ω : Ω) (i : Fin n) : ℕ :=
  sample.obs i ω

private theorem log_integrable_model {d : ℕ} (F : Model ℕ d)
    {q : EuclideanSpace ℝ (Fin d)} (hq : q ∈ F.domain) :
    Integrable (fun k ↦ F.logDensity k q) (F.law q) := by
  let _ := F.isProbabilityMeasure_law hq
  exact ((F.directional_partition_moments hq q).1.integrable (by norm_num)).sub
    (integrable_const (F.partition q))

theorem log_integrable (hp : p ∈ domain) : Integrable (fun k ↦ logMass k p) (law p) := by
  rcases hp with hp|⟨hw, hs⟩
  · let q : EuclideanSpace ℝ (Fin 2) := !₂[p.1, p.2]
    have h := log_integrable_model model (q := q) hp
    simp_rw [logDensity_eq, model_law] at h
    exact h
  · let q : EuclideanSpace ℝ (Fin 1) := !₂[p.1]
    have hq : 1 < q 0 := hs
    have he : p = freeS 0 q := by rw [freeS_coord, ← hw]; rfl
    rw [he, zero_law hq]
    change Integrable (fun k ↦ density (freeS 0) k q) _
    rw [zero_density]
    have h (k : ℕ) : Zeta.model.logDensity k q = Zeta.logDensity k q := by
      change ⟪Zeta.statistic k, q⟫ - Real.log (Zeta.normalizer (q 0)) = _
      rw [Zeta.statistic_inner, Zeta.logCount, mul_neg, Zeta.logDensity]
    simpa only [h] using log_integrable_model Zeta.model (q := q) hq

theorem entropy_sum (hp : p ∈ domain) :
    HasSum (entropyTerm p) ((∫ k, logMass k p ∂law p) - 1) := by
  let _ := prob hp
  let f (k : ℕ) := logMass k p - 1
  have hf : Integrable f (law p) := (log_integrable hp).sub (integrable_const _)
  have he : (∫ k, f k ∂law p) = (∫ k, logMass k p ∂law p) - 1 := by
    simp [f, integral_sub (log_integrable hp) (integrable_const (1:ℝ)), Measure.real]
  rw [← he]
  rw [← Measure.sum_smul_dirac (law p)] at hf ⊢
  convert hasSum_integral_measure hf using 1
  funext k
  rw [integral_smul_measure, integral_dirac, singleton_mass, ENNReal.toReal_ofReal (exp_pos _).le]
  rfl

theorem frequencies (sample : IIDSample P (law p)) :
    ∀ᵐ ω ∂P, ∀ k, Tendsto (fun n ↦ frequency (data sample n ω) k) atTop
        (𝓝 (exp (logMass k p))) := by
  apply ae_all_iff.mpr
  intro k
  let f : ℕ → ℝ := ({k} : Set ℕ).indicator (fun _ ↦ (1:ℝ))
  have hi : Integrable f (law p) := by
    have hfin : law p {k} ≠ ⊤ := by rw [singleton_mass]; exact ENNReal.ofReal_ne_top
    exact (integrableOn_const hfin).integrable_indicator (measurableSet_singleton k)
  have he : (∫ i, f i ∂law p) = exp (logMass k p) := by
    unfold f
    rw [integral_indicator (measurableSet_singleton k), setIntegral_const, measureReal_def,
      singleton_mass, ENNReal.toReal_ofReal (exp_pos _).le, smul_eq_mul, mul_one]
  have ht := sample.empiricalMean_tendsto_ae (Measurable.of_discrete (f := f)) hi
  rw [he] at ht
  filter_upwards [ht] with ω hw
  refine hw.congr (fun n ↦ ?_)
  simp only [empiricalMean, smul_eq_mul, frequency, data]
  rw [← Fin.sum_univ_eq_sum_range]
  congr 1
  apply Finset.sum_congr rfl
  intro i _
  by_cases he : sample.obs i.val ω = k <;> simp only [f, Set.indicator, mem_singleton_iff, he,
    ite_true, ite_false]

theorem empirical_logMass (sample : IIDSample P (law p)) (hp : p ∈ domain) :
    ∀ᵐ ω ∂P, Tendsto (fun n : ℕ ↦ (n : ℝ)⁻¹ * logLik (data sample n ω) p) atTop
      (𝓝 (∫ k, logMass k p ∂law p)) := by
  filter_upwards [sample.empiricalMean_tendsto_ae Measurable.of_discrete
    (log_integrable hp)] with ω hw
  refine hw.congr (fun n ↦ ?_)
  simp only [empiricalMean, smul_eq_mul, logLik, data]
  rw [← Fin.sum_univ_eq_sum_range]

/-- Almost sure convergence for all eventually likelihood-dominating paths.
A correct hold keeps the truth feasible, so this includes the held cases. -/
theorem strong_consistency (sample : IIDSample P (law p)) (hp : p ∈ domain) :
    ∀ᵐ ω ∂P, ∀ q : ℕ → Param, (∀ᶠ n in atTop,
      q n ∈ domain ∧ logLik (data sample n ω) p ≤ logLik (data sample n ω) (q n)) →
      Tendsto q atTop (𝓝 p) := by
  filter_upwards [frequencies sample, empirical_logMass sample hp] with ω hf hll
  intro q hq
  exact parameters_of_logMass (mass_consistency (fun n ↦ data sample n ω) q
    (entropy_sum hp) hll hf hq)

theorem eventual_unique (sample : IIDSample P (law p)) (hp : p ∈ domain)
    {H : Set Param} (hH : IsClosed H) (hc : Convex ℝ H) (ht : p ∈ H) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∃! q, q ∈ domain ∩ H ∧
      IsMaxOn (logLik (data sample n ω)) (domain ∩ H) q := by
  filter_upwards [frequencies sample] with ω hf
  have hh (k : ℕ) : ∀ᶠ n in atTop, ∃ i, data sample n ω i = k := by
    filter_upwards [(hf k).eventually (Ioi_mem_nhds (exp_pos _))] with n hn
    by_contra! h
    have he : frequency (data sample n ω) k = 0 := by simp [frequency, h]
    exact (show 0 < frequency (data sample n ω) k from hn).ne he.symm
  filter_upwards [hh 0, hh 2] with n hi hj
  obtain ⟨i, hi⟩ := hi
  obtain ⟨j, hj⟩ := hj
  exact unique_attainment _ hH hc ⟨p, hp, ht⟩ i j (by rw [hj]; norm_num)
    (Or.inl (by rw [hi, hj]; norm_num))

theorem eventual_separation (sample : IIDSample P (law p)) (hp : p ∈ domain)
    (ε : ℝ) (hε : 0 < ε) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∀ q ∈ domain, logLik (data sample n ω) p ≤
      logLik (data sample n ω) q → dist q p < ε := by
  classical
  filter_upwards [strong_consistency sample hp] with ω hw
  let A (n : ℕ) (q : Param) := q ∈ domain ∧
    logLik (data sample n ω) p ≤ logLik (data sample n ω) q ∧ ε ≤ dist q p
  let path (n : ℕ) := if h : ∃ q, A n q then h.choose else p
  have hlim := hw path (Eventually.of_forall (fun n ↦ by
    unfold path
    split
    · rename_i h
      exact ⟨h.choose_spec.1, h.choose_spec.2.1⟩
    · exact ⟨hp, le_rfl⟩))
  filter_upwards [Metric.tendsto_nhds.mp hlim ε hε] with n hn
  intro q hq hll
  by_contra! hbad
  have h : ∃ q, A n q := ⟨q, hq, hll, hbad⟩
  rw [show path n = h.choose by unfold path; rw [dite_eq_left h]] at hn
  exact hn.not_ge h.choose_spec.2.2

theorem consistent [IsProbabilityMeasure P] (sample : IIDSample P (law p)) (hp : p ∈ domain)
    {H : Set Param} (ht : p ∈ H) (m : EstimatorSequence Ω Param)
    (hm : MaximizesInProbability sample logMass (domain ∩ H) m) :
    Consistent P m.estimate p := by
  rw [Consistent, tendstoInMeasure_iff_dist]
  intro ε hε
  let A (n : ℕ) := {x : Fin n → ℕ |
    ∀ q ∈ domain, logLik x p ≤ logLik x q → dist q p < ε}
  have hf := mass_failure sample A (eventual_separation sample hp ε hε)
  unfold MaximizesInProbability at hm
  have hub := hm.add hf
  rw [add_zero] at hub
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hub
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ ?_)
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hbad
  by_contra h
  obtain ⟨⟨hmem, hmax⟩, hgood⟩ := not_or.mp h |>.imp not_not.mp not_not.mp
  rw [funext (sampleLogLikelihood_eq_fin sample logMass n ω)] at hmax
  exact (hgood _ hmem.1 (hmax (show p ∈ domain ∩ H from ⟨hp, ht⟩))).not_ge hbad

/-- A measurable choice on the countable set of data vectors. Even if only
almost-everywhere measurability of observations is given, one null set
suffices for all sample sizes. -/
theorem exists_estimator [IsProbabilityMeasure P] (sample : IIDSample P (law p))
    (hp : p ∈ domain) {H : Set Param} (hH : IsClosed H) (hc : Convex ℝ H) (ht : p ∈ H) :
    ∃ m : EstimatorSequence Ω Param,
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ domain ∩ H ∧
        IsMaxOn (sampleLogLikelihood sample logMass n ω) (domain ∩ H) (m.estimate n ω)) ∧
      (∀ᵐ ω ∂P, Tendsto (fun n ↦ m.estimate n ω) atTop (𝓝 p)) ∧
      MaximizesInProbability sample logMass (domain ∩ H) m ∧ Consistent P m.estimate p := by
  classical
  let fits (n : ℕ) (x : Fin n → ℕ) (q : Param) :=
    q ∈ domain ∩ H ∧ IsMaxOn (logLik x) (domain ∩ H) q
  let pick (n : ℕ) (x : Fin n → ℕ) : Param :=
    if h : ∃ q, fits n x q then h.choose else (0, 1)
  let Y (i : ℕ) := (sample.law i).aemeasurable.mk (sample.obs i)
  let X (n : ℕ) (ω : Ω) (i : Fin n) := Y i ω
  have hm (n : ℕ) : Measurable (X n) :=
    Measurable.of_eval fun i ↦ (sample.law i).aemeasurable.measurable_mk
  let m : EstimatorSequence Ω Param := ⟨fun n ↦ pick n ∘ X n, fun n ↦
    (measurable_of_countable (f := pick n)).comp (hm n)⟩
  let A (n : ℕ) := {x | fits n x (pick n x)}
  have ha : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, data sample n ω ∈ A n := by
    filter_upwards [eventual_unique sample hp hH hc ht] with ω hw
    filter_upwards [hw] with n hn
    have h : ∃ q, fits n (data sample n ω) q := hn.exists
    change fits n (data sample n ω) (pick n (data sample n ω))
    unfold pick
    rw [dite_eq_left h]
    exact h.choose_spec
  have he : ∀ᵐ ω ∂P, ∀ i, sample.obs i ω = Y i ω :=
    ae_all_iff.mpr (fun i ↦ (sample.law i).aemeasurable.ae_eq_mk)
  have he' : ∀ᵐ ω ∂P, ∀ n, m.estimate n ω = pick n (data sample n ω) := by
    filter_upwards [he] with ω hw
    intro n
    exact congrArg (pick n) (funext fun i ↦ (hw i).symm)
  have hfit : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, fits n (data sample n ω) (m.estimate n ω) := by
    filter_upwards [ha, he'] with ω h h'
    filter_upwards [h] with n hn
    rw [h']
    exact hn
  have hll (n : ℕ) (ω : Ω) :
      sampleLogLikelihood sample logMass n ω = logLik (data sample n ω) :=
    funext (sampleLogLikelihood_eq_fin sample logMass n ω)
  have hmax : MaximizesInProbability sample logMass (domain ∩ H) m := by
    refine (mass_failure sample A ha).congr (fun n ↦ measure_congr ?_)
    filter_upwards [he'] with ω hw
    simp only [hll, hw]
    rfl
  refine ⟨m, ?_, ?_, hmax, consistent sample hp ht m hmax⟩
  · simp_rw [hll]
    exact hfit
  · filter_upwards [strong_consistency sample hp, hfit] with ω hw h
    apply hw
    filter_upwards [h] with n hn
    exact ⟨hn.1.1, hn.2 (show p ∈ domain ∩ H from ⟨hp, ht⟩)⟩

end Asymptotics.Powbend

end
