module

public import Asymptotics.Families.PowbendSingular

set_option linter.style.header false

/-!
# Transfer of Hellinger separation to a joint cutoff rate

After localization the entire interval between zero and the fitted
cutoff satisfies a likelihood comparison at the true exponent. Its
slack is a continuous function of the log-rank score. This gives a
tightness criterion with the same separation as for a held exponent.

## Deviations

The result controls the order in probability. It makes no assertion
about a nondegenerate distribution at the faster scale.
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

namespace Control

variable (c : Control s)

def slack (z : ℝ) := c.gain 1 |z|

theorem continuous_slack : Continuous c.slack := by
  unfold slack gain
  fun_prop

def interval (n : ℕ) (ω : Ω) : Prop :=
  0 ≤ (m.estimate n ω).2 ∧
    ∀ u : ℝ, 0 < u → u ≤ (m.estimate n ω).2 →
      logLik (data sample n ω) (s, 0) - c.slack (score sample n ω) ≤
        logLik (data sample n ω) (s, u)

theorem interval_test (hm : MaximizesInProbability sample logMass domain m) :
    Tendsto (fun n ↦ P {ω | ¬ c.interval sample m n ω}) atTop (𝓝 0) := by
  apply localized sample m c hm
  intro _ _
  obtain ⟨δ, hδ, hd⟩ := c.neighborhood
  refine ⟨δ, hδ, 1, one_pos, ?_⟩
  intro n hn ω hq hw hw' hmax _ he
  apply not_not.mpr
  refine ⟨hw, ?_⟩
  intro u hu hu'
  have h := (mul_le_mul_of_nonneg_left (rpow_le_rpow hu.le hu' c.pos.le)
    (sqrt_nonneg (n : ℝ))).trans he
  apply c.comparison (data sample n ω) hn hd hq hmax hu (hu'.trans hw') h _ hu'
  rw [← score_eq sample hn ω, abs_mul, abs_of_nonneg (sqrt_nonneg _)]

include c in
theorem rate (hm : MaximizesInProbability sample logMass domain m)
    (u : ℕ → ℝ) (h : ℝ → ℝ) (hh : Tendsto h atTop atTop)
    (hsep : ∀ R : ℝ, 0 < R → ∀ᶠ n in atTop,
      0 < u n ∧ h R ≤ (n : ℝ) * (1 - A s (R / u n))) :
    BoundedInProbability P (fun n ω ↦ u n * (m.estimate n ω).2) := by
  intro η hη
  have h1 := ENNReal.half_pos hη.ne'
  have h2 := ENNReal.half_pos h1.ne'
  obtain ⟨b, _, hb⟩ := boundedInProbability_of_limit
    ((log_clt sample c.shape).continuous_comp c.continuous_slack) _ h2
  have htail : Tendsto (fun R ↦ ENNReal.ofReal (exp (b/2) * exp (-h R))) atTop (𝓝 0) := by
    have hlim := tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp hh)
    simpa using ENNReal.tendsto_ofReal (hlim.const_mul (exp (b/2)))
  obtain ⟨R, hR, hrare⟩ := ((eventually_gt_atTop (0:ℝ)).and
    (htail.eventually (Iio_mem_nhds h1))).exists
  refine ⟨R, hR.le, ?_⟩
  filter_upwards [(c.interval_test sample m hm).eventually (Iio_mem_nhds h2),
    hb, hsep R hR] with n hf hb hn
  have htest := affinity_slack sample c.shape (div_pos hR hn.1).le n b
  have hl := htest.trans_lt ((ENNReal.ofReal_le_ofReal (mul_le_mul_of_nonneg_left
    (exp_le_exp.mpr (show -(n : ℝ) * (1 - A s (R / u n)) ≤ -h R by
      rw [neg_mul]
      exact neg_le_neg hn.2)) (exp_pos (b/2)).le)).trans_lt hrare)
  have hsum := (ENNReal.add_lt_add hf hb).trans_le (ENNReal.add_halves _).le
  refine lt_of_le_of_lt ?_ ((ENNReal.add_lt_add hsum hl).trans_le (ENNReal.add_halves _).le)
  refine (measure_mono ?_).trans ((measure_union_le _ _).trans
    (add_le_add (measure_union_le _ _) le_rfl))
  intro ω hω
  by_contra hbad
  obtain ⟨hbad, ho⟩ := not_or.mp hbad
  obtain ⟨hi, hs⟩ := not_or.mp hbad
  obtain ⟨hw, hcmp⟩ := not_not.mp hi
  change R < ‖u n * (m.estimate n ω).2‖ at hω
  rw [Real.norm_of_nonneg (mul_nonneg hn.1.le hw)] at hω
  have hc := hcmp (R / u n) (div_pos hR hn.1) ((div_le_iff₀ hn.1).mpr
    (by rw [mul_comm]; exact hω.le))
  have hle : c.slack (score sample n ω) ≤ b := (le_abs_self _).trans (le_of_not_gt hs)
  exact ho ((sub_le_sub_left hle _).trans hc)

end Control

end
end Asymptotics.Powbend.Singular

end
