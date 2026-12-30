module

public import Asymptotics.Families.PowbendProfile
import Asymptotics.Basic.AffinityTest

set_option linter.style.header false

/-!
# Joint cutoff localization by an affinity test

With high probability the fitted exponent is close to truth and the
centered log-rank sum is bounded on the root-n scale. Under these two
conditions the profile bound reduces a cutoff excursion to a likelihood
comparison at a deterministic exponent and cutoff. Independence gives
an exponentially small upper bound using the affinity at that cutoff.

## Deviations

The estimator may be any measurable sequence maximizing the full
likelihood with probability tending to one.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Singular

noncomputable section

variable {s t q β : ℝ} {n : ℕ}

open Heavy

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (sample : IIDSample P (law (s, 0))) (m : EstimatorSequence Ω Param)

theorem affinity_slack (hs : 1 < s) (ht : 0 ≤ t) (n : ℕ) (b : ℝ) :
    P {ω | logLik (data sample n ω) (s, 0) - b ≤ logLik (data sample n ω) (s, t)} ≤
      ENNReal.ofReal (exp (b/2) * exp (-(n:ℝ) * (1 - A s t))) := by
  have hi := affinity_integral hs ht
  have htest := affinity_test_slack sample Measurable.of_discrete hi.1
    (fun k ↦ (g_pos s t k).le) n b
  rw [hi.2] at htest
  refine le_trans (measure_mono ?_) (htest.trans (ENNReal.ofReal_le_ofReal ?_))
  · intro ω hω
    change logLik (data sample n ω) (s, 0) - b ≤ logLik (data sample n ω) (s, t) at hω
    unfold logLik data at hω
    change exp (-b/2) ≤ ∏ i ∈ Finset.range n, g s t (sample.obs i ω)
    simp only [g, ← exp_sum, ← Finset.sum_div, Finset.sum_sub_distrib, exp_le_exp]
    rw [← Fin.sum_univ_eq_sum_range, ← Fin.sum_univ_eq_sum_range]
    linarith
  · have ha : 0 ≤ A s t :=
      tsum_nonneg fun k ↦ mul_nonneg (p_pos _ _).le (g_pos _ _ _).le
    apply mul_le_mul_of_nonneg_left _ (exp_pos _).le
    rw [show -(n:ℝ) * (1 - A s t) = (n:ℝ) * (A s t - 1) by ring, exp_nat_mul]
    apply pow_le_pow_left₀ ha _ n
    simpa using add_one_le_exp (A s t - 1)

theorem rare_slack (hs : 1 < s) {r : ℕ → ℝ} (hr : ∀ᶠ n in atTop, 0 < r n)
    (hl : Tendsto (fun n : ℕ ↦ (n:ℝ) * (1 - A s (r n))) atTop atTop) (b : ℝ) :
    Tendsto (fun n ↦ P {ω | logLik (data sample n ω) (s, 0) - b ≤
      logLik (data sample n ω) (s, r n)}) atTop (𝓝 0) := by
  have hub : Tendsto (fun n : ℕ ↦ ENNReal.ofReal
      (exp (b/2) * exp (-(n:ℝ) * (1 - A s (r n))))) atTop (𝓝 0) := by
    simp_rw [neg_mul]
    have h := tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp hl)
    simpa using ENNReal.tendsto_ofReal (h.const_mul (exp (b/2)))
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hub
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [hr] with n hn
  exact affinity_slack sample hs hn.le n b

/-- Remove the exceptional events for consistency, exact fitting and
tightness of the log-rank score. A final exceptional set can depend on
the chosen score bound. -/
theorem sieve (hs : 1 < s) (hm : MaximizesInProbability sample logMass domain m)
    (E : ℕ → Set Ω)
    (h : ∀ R : ℝ, 0 ≤ R → ∃ δ : ℝ, 0 < δ ∧ ∃ F : ℕ → Set Ω,
      Tendsto (fun n ↦ P (F n)) atTop (𝓝 0) ∧
      ∀ᶠ n in atTop, ∀ ω,
        |(m.estimate n ω).1 - s| < δ → 0 ≤ (m.estimate n ω).2 →
        IsMaxOn (logLik (data sample n ω)) domain (m.estimate n ω) →
        |score sample n ω| ≤ R → ω ∉ F n → ω ∉ E n) :
    Tendsto (fun n ↦ P (E n)) atTop (𝓝 0) := by
  have hc := consistent sample (Boundary.valid hs le_rfl) (mem_univ _) m
    (by rw [inter_univ]; exact hm)
  refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
  intro η hη
  have hh := ENNReal.half_pos hη.ne'
  obtain ⟨R, hR, ht⟩ := boundedInProbability_of_limit (log_clt sample hs) _ hh
  obtain ⟨δ, hδ, F, hF, hgood⟩ := h R hR
  have hfail := (((tendstoInMeasure_iff_dist.mp hc) δ hδ).add hm).add hF
  rw [zero_add, zero_add] at hfail
  filter_upwards [ht, hgood, hfail.eventually (Iio_mem_nhds hh)] with n hn hg hf
  refine lt_of_le_of_lt ?_ ((ENNReal.add_lt_add hn hf).trans_le (ENNReal.add_halves η).le)
  refine (measure_mono ?_).trans ((measure_union_le _ _).trans
    (add_le_add le_rfl ((measure_union_le _ _).trans
      (add_le_add (measure_union_le _ _) le_rfl))))
  intro ω hω
  by_contra hbad
  obtain ⟨hz, hbad⟩ := not_or.mp hbad
  obtain ⟨hbad, ho⟩ := not_or.mp hbad
  obtain ⟨hd, hm⟩ := not_or.mp hbad
  obtain ⟨hp, hmax⟩ := not_not.mp hm
  rw [funext (sampleLogLikelihood_eq_fin sample logMass n ω)] at hmax
  have hd' : dist (m.estimate n ω) (s, 0) < δ := lt_of_not_ge hd
  rw [Prod.dist_eq, Real.dist_eq] at hd'
  exact hg ω (max_lt_iff.mp hd').1 (mem_domain.mp hp).1 hmax (le_of_not_gt hz) ho hω

omit [IsProbabilityMeasure P] in
theorem score_eq (hn : 0 < n) (ω : Ω) :
    sqrt (n:ℝ) * score sample n ω = total (data sample n ω) - n * M s 0 := by
  rw [score, mul_inv_cancel_left₀ (by positivity : sqrt (n:ℝ) ≠ 0)]

theorem profile_test (c : Control s) (hm : MaximizesInProbability sample logMass domain m)
    {ε : ℝ} {r : ℕ → ℝ} (hr : ∀ᶠ n in atTop, 0 < r n)
    (hr' : ∀ᶠ n in atTop, r n ≤ 1)
    (he : ∀ᶠ (n : ℕ) in atTop, sqrt (n : ℝ) * (r n) ^ c.β ≤ ε)
    (hl : Tendsto (fun n : ℕ ↦ (n:ℝ) * (1 - A s (r n))) atTop atTop) :
    Tendsto (fun n ↦ P {ω | r n ≤ (m.estimate n ω).2}) atTop (𝓝 0) := by
  apply sieve sample m c.shape hm
  intro R _
  obtain ⟨δ, hδ, hd⟩ := c.neighborhood
  refine ⟨δ, hδ, _, rare_slack sample c.shape hr hl (c.gain ε R), ?_⟩
  filter_upwards [hr, hr', he, eventually_gt_atTop (0:ℕ)] with n hn hn' hb hn0
  intro ω hq _ hmax hz ho hw
  apply ho
  apply c.comparison (data sample n ω) hn0 hd hq hmax hn hn' hb _ hw
  rw [← score_eq sample hn0 ω, abs_mul, abs_of_nonneg (sqrt_nonneg _)]
  exact mul_le_mul_of_nonneg_left hz (sqrt_nonneg _)

end
end Asymptotics.Powbend.Singular

end
