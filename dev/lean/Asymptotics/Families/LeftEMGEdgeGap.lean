module

public import Asymptotics.Basic.SmoothingGap
public import Asymptotics.Families.LeftEMGEdgeRace

set_option linter.style.header false

/-!
# Width exclusion for a Gaussian-smoothed support

The Gaussian first-mark penalty has a global linear minorant on the
inward half-line by strict log concavity of the normal CDF.

## Deviations

The comparison uses a bound on the unpenalized profile and the
contribution of at least one binding observation. It does not require
a compact window for the displacement.
-/

public section

open Filter Real Topology
open UnivariateML.SkewLSGaussian

namespace Asymptotics.LeftEMGEdgeRace

theorem loss_pos (z : ℝ) : 0 < loss z :=
  neg_pos.mpr (log_neg (cdf_pos z) (cdf_lt_one z))

theorem loss_zero : loss 0 = log 2 := by
  rw [loss, cdf_zero, one_div, log_inv, neg_neg]

theorem loss_convex : ConvexOn ℝ Set.univ loss :=
  cdf_strictLogConcave.concaveOn.neg

theorem loss_bot : Tendsto loss atBot atTop := by
  have h : Tendsto Φ atBot (𝓝[>] (0 : ℝ)) :=
    tendsto_nhdsWithin_iff.mpr ⟨cdf_atBot, Eventually.of_forall fun z ↦ cdf_pos z⟩
  exact tendsto_neg_atBot_atTop.comp (tendsto_log_nhdsGT_zero.comp h)

theorem loss_linear : ∃ c : ℝ, 0 < c ∧ ∀ z : ℝ, 0 ≤ z → c * z ≤ loss (-z) := by
  apply SmoothingGap.linear_of_convex (loss_pos 0)
  · exact neg_lt_neg (log_lt_log (cdf_pos _) (cdf_strictMono zero_lt_one))
  · exact loss_convex

/-- A Gaussian first penalty suffices for strict defeat by hard support,
uniformly in the displacement and the profiled slope in a positive interval. -/
theorem loss_gap {a b : ℝ} (ha : 0 < a) (hb : 0 < b) :
    ∃ ε : ℝ, 0 < ε ∧ ∀ {x t k H R P : ℝ}, 0 < t → t < ε → a ≤ k → k ≤ b →
      H ≤ k * x → R ≤ a * t / 2 → loss (-x / t) ≤ P → H + R - P < 0 :=
  SmoothingGap.linear_gap loss_pos loss_antitone loss_linear ha hb

/-- The very same width interval loses against the exact endpoint
simultaneously in every finite race and in the infinite experiment. -/
theorem race_width_gap :
    ∃ ε : ℝ, 0 < ε ∧ ∀ {w : ℝ}, 0 < w → w < ε → ∀ (x : ℕ → ℝ) (d : ℝ),
      criterion x w d < 0 ∧ ∀ n, raceCriterion n x w d < 0 := by
  obtain ⟨ε, hε, hgap⟩ := loss_gap (a := 1) (b := 1) zero_lt_one zero_lt_one
  refine ⟨ε, hε, ?_⟩
  intro w hw hwe x d
  have h := hgap hw hwe le_rfl le_rfl (one_mul d).ge
    (show (0 : ℝ) ≤ 1 * w / 2 by positivity) (le_refl (loss (-d / w)))
  rw [add_zero] at h
  constructor
  · exact sub_neg_of_lt (h.trans_le (tsum_nonneg fun _ ↦ loss_nonneg _))
  · intro n
    unfold raceCriterion
    have hs : 0 ≤ ∑ i ∈ Finset.range (n - 1),
        loss ((Twopiece4GedRaceConvergence.raceGap n x i - d) / w) :=
      Finset.sum_nonneg fun _ _ ↦ loss_nonneg _
    have hw' : 0 ≤ w ^ 2 / (2 * (n : ℝ)) := by positivity
    linarith only [h, hs, hw']

end Asymptotics.LeftEMGEdgeRace

end
