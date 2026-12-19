module

public import Asymptotics.Families.GB2CubicProfile
public import Asymptotics.Families.GB2CubicFit

set_option linter.style.header false

/-! # Fitted versus fitted GB2 smoothing gain

Profile over a nonempty compact nuisance set at each sample size.
The same uniform error controls the gain at both the sharp and
smoothed nuisance maximizers. Therefore the profiled process and its
maximizing width and gain have the fixed-nuisance limits.

## Deviations

The width interval is compact in cube-root units. The nuisance search
must eventually lie in a shrinking neighborhood of the true join and
rates of size little-oh of the cube-root step.
-/

@[expose] public section
open Real Filter Topology MeasureTheory ProbabilityTheory Set
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift
noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {A B T : ℝ}

theorem joint_gain (s : IIDSample P (law A B)) (n : ℕ) (ω : Ω) (p : Regular) (u : ℝ) :
    jointLog n (data s ω) u p = jointLog n (data s ω) 0 p +
      gain s n ω p.1 p.2.1 p.2.2 u := by
  rw [jointLog_sharp]
  simp [jointLog, gain, total, data, ratio, bump_eq, Finset.sum_add_distrib,
    Finset.sum_sub_distrib, Finset.sum_const, Finset.card_range, nsmul_eq_mul, Finset.mul_sum]

theorem profiled_close (hA : 0 < A) (hB : 0 < B) (hT : 0 < T) (s : IIDSample P (law A B))
    {K : Search} {n : ℕ} {b ε : ℝ} (hK : K.within A B b) {ω : Ω}
    (he : ω ∉ errors s n (step n * T) b ε) :
    dist (profiled hT K n (data s ω)) (likelihood hA hB hT s n ω) < ε := by
  apply ContinuousMap.dist_lt_of_nonempty
  intro t
  let u := step n * width T t
  have hu : u ∈ Icc 0 (step n*T) :=
    ⟨scaled_width hT n t, mul_le_mul_of_nonneg_left (width_bounds hT t).2 (step_nonneg _)⟩
  have herr (p) (hp : p ∈ K.region) :
      |jointLog n (data s ω) u p - jointLog n (data s ω) 0 p - gain s n ω 0 A B u| < ε := by
    rw [joint_gain, add_sub_cancel_left]
    exact lt_of_not_ge fun h ↦ he ⟨_, _, _, _, hK p hp, hu, h⟩
  obtain ⟨p, hp, ep, bp⟩ := attained K n (data s ω) hu.1
  obtain ⟨q, hq, eq, bq⟩ := attained K n (data s ω) (le_refl 0)
  rw [Real.dist_eq, gain_path hA hB hT]
  change |maximum K n (data s ω) u - maximum K n (data s ω) 0 - gain s n ω 0 A B u| < ε
  rw [ep, eq, abs_lt]
  exact ⟨(abs_lt.mp (herr q hq)).1.trans_le (by gcongr; exact bp _ hq),
    lt_of_le_of_lt (by gcongr; exact bq _ hp) (abs_lt.mp (herr p hp)).2⟩

def LocalSearch (K : ℕ → Search) (A B T : ℝ) : Prop :=
  ∃ d : ℕ → ℝ, Tendsto d atTop (𝓝 0) ∧ (∀ n, 0 ≤ d n) ∧
    ∀ᶠ n in atTop, (K n).within A B (step n*T*d n)

theorem local_of_rootN (hT : 0 < T) {K : ℕ → Search} {M : ℝ} (hM : 0 ≤ M)
    (hk : ∀ᶠ n in atTop, (K n).within A B (M / sqrt (n : ℝ))) : LocalSearch K A B T := by
  refine ⟨fun n ↦ sqrt (step n) * (M/T), ?_, fun n ↦ by positivity, ?_⟩
  · simpa using (tendsto_nhdsWithin_iff.mp step_limit).1.sqrt.mul_const (M/T)
  · simpa only [rootN_radius hT] using hk

def refit (s : IIDSample P (law A B)) (hT : 0 < T) (K : ℕ → Search) (n : ℕ) (ω : Ω) :=
  profiled hT (K n) n (data s ω)

variable [IsProbabilityMeasure P]

theorem refit_error (hA : 0 < A) (hB : 0 < B) (hT : 0 < T)
    (s : IIDSample P (law A B)) {K : ℕ → Search} (hK : LocalSearch K A B T) :
    TendstoInMeasure P (fun n ω ↦ refit s hT K n ω - likelihood hA hB hT s n ω)
      atTop (fun _ ↦ 0) := by
  obtain ⟨d, hd, hd0, hk⟩ := hK
  apply tendstoInMeasure_iff_dist.mpr
  intro ε hε
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (uniform_gain hA hB hT s hd hd0 hε) (.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [hk] with n hn
  apply measure_mono
  intro ω hw
  by_contra he
  have h := profiled_close hA hB hT s hn he
  rw [dist_eq_norm] at h
  exact h.not_ge (by simpa only [mem_ofPred_eq, dist_zero_right, refit] using hw)

theorem refit_limit (hA : 0 < A) (hB : 0 < B) (hT : 0 < T)
    (s : IIDSample P (law A B)) {K : ℕ → Search} (hK : LocalSearch K A B T) :
    ∃ Q : ProbabilityMeasure Paths, Marginals A B T Q ∧
      TendstoInDistribution (refit s hT K) atTop (fun f : Paths ↦ f + driftPath A B T)
        (fun _ ↦ P) (Q : Measure Paths) := by
  obtain ⟨Q, hm, hL⟩ := likelihood_limit hA hB hT s
  exact ⟨Q, hm, limit_of_sub_tendstoInMeasure hL (fun n ↦ profiled_meas s hT (K n) n)
    (refit_error hA hB hT s hK)⟩

theorem refit_winner (hA : 0 < A) (hB : 0 < B) (hT : 0 < T)
    (s : IIDSample P (law A B)) {K : ℕ → Search} (hK : LocalSearch K A B T) :
    let L := refit s hT K
    ∃ Q : ProbabilityMeasure Paths, Marginals A B T Q ∧
      (∀ n, AEMeasurable (fun ω ↦ best (L n ω)) P) ∧
      ∀ a : ℕ → Ω → Window, (∀ n, AEMeasurable (a n) P) →
        Tendsto (fun n ↦ P {ω | ¬ IsMaxOn (L n ω) univ (a n ω)}) atTop (𝓝 0) →
        TendstoInDistribution (fun n ω ↦ outcome T (L n ω) (a n ω)) atTop
          (solution A B T) (fun _ ↦ P) (Q : Measure Paths) := by
  obtain ⟨Q, hm, hL⟩ := refit_limit hA hB hT s hK
  exact ⟨Q, hm, report_of_path_limit hA hB hT hm hL⟩

end
end Asymptotics.GB2Cubic
end
