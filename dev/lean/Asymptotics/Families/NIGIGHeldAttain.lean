module

public import Asymptotics.Families.NIGIGDecision
public import Asymptotics.Families.NIGLevyEvents
import all Asymptotics.Families.NIGIGComparison
import Mathlib.Tactic

set_option linter.style.header false

/-! # Compact attainment at positive-rate IG truth with location fixed

The held location cuts out a closed subspace in the root-n window.
Its intersection with the nonnegative noise half-ball contains the
true IG law. Therefore it suffices to confine ordinary trials that
match or beat the truth.

## Deviations

The observations are oriented distances from the true threshold.
Confinement is a hypothesis. Attainment allows ties.
-/

public section
open Real Set Filter Topology MeasureTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGIGHeld
open NIGContinuationIGLaw NIGContinuationIGScoreMoments NIGIGCompetitor
open NIGIGExpansion NIGIGApprox NIGSecondIGTrace
open NIGDistinctEscape (nigLog observationDensity)
open NIGLevyFit (trials)
open NIGIGSelect (data data_ll data_ig)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {h t R : ℝ}

/-- On a full-measure set every sufficiently late confined trial problem
has a maximizer in the finite model or on the supported IG face. -/
theorem attain (hh : 0 < h) (ht : 0 < t) (hR : 0 < R) (s : IIDSample P (law h t)) :
    ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop,
      (∀ p ∈ trials true 0, base s n ω ≤ sampleLogLikelihood s nigLog n ω p →
        0 ≤ p.2.1 ∧ ‖√(n : ℝ) • shift h t (chart p)‖ ≤ R) →
      NIGLevySelect.Finite true 0 (data s n ω) ∨ NIGLevySelect.IGWin true 0 (data s n ω) := by
  let K := Metric.closedBall (0 : V) R ∩ {v : V | 0 ≤ v 3 ∧ v 2 = 0}
  have hk : IsCompact K := (isCompact_closedBall (0 : V) R).inter_right
    ((isClosed_le continuous_const (by fun_prop : Continuous fun v : V ↦ v 3)).inter
      (isClosed_eq (by fun_prop : Continuous fun v : V ↦ v 2) continuous_const))
  have hk0 : (0 : V) ∈ K := ⟨Metric.mem_closedBall_self hR.le, by simp⟩
  filter_upwards [support_window hh ht s] with ω hs
  filter_upwards [hs R hR, trial_window hh ht hR, eventually_gt_atTop 0] with n hy hw hn hc
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  let L := fun v : V ↦ ll s n ω ((√(n : ℝ))⁻¹ • v)
  have hL : ContinuousOn L K := by
    unfold L ll
    apply continuousOn_finsetSum
    intro i hi
    apply logModel_continuousOn (by fun_prop) (by fun_prop) (by fun_prop) (by fun_prop)
    intro v hv
    obtain ⟨hH, hT, hr, hrT, hm⟩ := hw v
      (by simpa only [Metric.mem_closedBall, dist_zero_right] using hv.1) hv.2.1
    exact ⟨hH, hT, hr, hrT, hm.trans_lt (hy i (Finset.mem_range.mp hi))⟩
  obtain ⟨v, hv, hmax⟩ := hk.exists_isMaxOn ⟨0, hk0⟩ hL
  let u := (√(n : ℝ))⁻¹ • v
  have hu2 : u 2 = 0 := by simp only [u, PiLp.smul_apply, hv.2.2, smul_zero]
  have hmax' (p : Param) (hp : p ∈ trials true 0) :
      finLogLikelihood nigLog (data s n ω) p ≤ ll s n ω u := by
    rw [data_ll]
    rcases le_total (sampleLogLikelihood s nigLog n ω p) (base s n ω) with hlow|hhigh
    · have h0 : L 0 = base s n ω := by simp [L, ll, logModel, base]
      exact hlow.trans (h0.symm.le.trans (hmax hk0))
    obtain ⟨hβ, hfit⟩ := hc p hp hhigh
    have hz : 0 ≤ shift h t (chart p) 3 := inv_nonneg.mpr ((abs_nonneg _).trans hp.1.2.le)
    have hloc : shift h t (chart p) 2 = 0 := hp.2 rfl
    have hmem : √(n : ℝ) • shift h t (chart p) ∈ K :=
      ⟨by simpa only [Metric.mem_closedBall, dist_zero_right] using hfit,
        mul_nonneg (sqrt_nonneg _) hz, by rw [PiLp.smul_apply, hloc, smul_zero]⟩
    have he : L (√(n : ℝ) • shift h t (chart p)) ≤ L v := hmax hmem
    unfold L at he
    rwa [inv_smul_smul₀ (by positivity : √(n : ℝ) ≠ 0), reexpress s hp.1 hβ n ω] at he
  obtain ⟨hH, hT, hr, hrt, hx⟩ := hw v
    (by simpa only [Metric.mem_closedBall, dist_zero_right] using hv.1) hv.2.1
  rcases (show 0 ≤ u 3 from hr).eq_or_lt with e | e
  · right
    refine ⟨1, h + u 0, t + u 1, u 2, Or.inl rfl, hH, hT, fun _ ↦ hu2, ?_, ?_⟩
    · intro i
      rw [one_mul]
      exact sub_pos.mpr (hx.trans_lt (hy i i.isLt))
    simp only [one_mul, data_ig]
    simpa only [ll, logModel, ite_eq_left e.symm] using hmax'
  · have hβ : 0 < 1 / u 3 - (t + u 1) :=
      sub_pos.mpr ((lt_div_iff₀ e).mpr (by rw [mul_comm]; exact hrt))
    left
    refine ⟨(1/u 3, 1/u 3 - (t + u 1), sqrt ((h + u 0) * u 3), u 2),
      ⟨⟨sqrt_pos.mpr (mul_pos hH e), ?_⟩, fun _ ↦ hu2⟩, ?_⟩
    · change |1 / u 3 - (t + u 1)| < 1 / u 3
      rw [abs_of_pos hβ]
      exact sub_lt_self _ hT
    simpa only [data_ll, ll, logModel, ite_eq_right e.ne', sampleLogLikelihood, nigLog,
      observationDensity] using hmax'

end Asymptotics.NIGIGHeld
end
