module

public import Asymptotics.Families.GenBetaGammaGap
public import Asymptotics.Families.GenBetaGammaJoint

set_option linter.style.header false

/-! # Global generalized beta fits at the gamma face

For both upper-shape masks, local compact maximization produces a
measurable global choice with probability tending to one. The law holds
for every such choice, including the joint gamma comparison.

## Deviations

The upper shape differs from one and the endpoint is held. Reported
coordinates are displacements in adjusted rate, shape and squared power.
Shifted exponentials lose uniformly with probability tending to one.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaGamma
noncomputable section

open ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
open GenBetaGammaScore (V raw score information)
open GenBetaGammaFaceChart (correction)
variable {q r : ℝ} {h : V}
local notation "μ" => gammaMeasure q r

open GenBetaGammaScore (scoreMoments)
local notation "J" => Matrix.toEuclideanCLM (𝕜 := ℝ) (information q r)

open Face
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "L" => ell q r
local notation "S" => score q r

local notation "Q" => multivariateGaussian 0 (information q r)
variable {s : IIDSample P (gammaMeasure q r)} {m a : EstimatorSequence Ω V} {held restricted : Bool}

local notation "F" => trialLog q r

def domain (q r : ℝ) (held restricted : Bool) := trialDomain q r ∩ cone held restricted

theorem zero_mem (hq : 0 < q) (hr : 0 < r) : (0 : V) ∈ domain q r held restricted := by
  simp [domain, trialDomain, space, cone, productRate, hq, hr]

theorem localize (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1) (s : IIDSample P μ)
    {ε : ℝ} (he : 0 < ε) :
    ∀ᶠ i in highProbability P, ∀ h ∈ trialDomain q r,
      sampleLogLikelihood s F i.1 i.2 0 ≤ sampleLogLikelihood s F i.1 i.2 h → ‖h‖ < ε := by
  obtain ⟨δ, hd, hg⟩ := trial_gap hq hr h₁ s he
  filter_upwards [hg, highProbability_atTop P (eventually_gt_atTop 0)] with i hi hn h hh hl
  by_contra! hne
  exact (not_lt.mpr hl) ((hi h hh hne).trans_lt (sub_lt_self _
    (mul_pos (by exact_mod_cast hn) hd)))

omit [IsProbabilityMeasure P] in
theorem wins_iff {D : Set V} :
    MaximizesInProbability s F D m ↔ ∀ᶠ i in highProbability P,
      m.estimate i.1 i.2 ∈ D ∧
      IsMaxOn (sampleLogLikelihood s F i.1 i.2) D (m.estimate i.1 i.2) := Iff.rfl

theorem consistent (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1)
    (hm : MaximizesInProbability s F (domain q r held restricted) m) :
    Consistent P m.estimate 0 := by
  rw [Consistent, tendstoInMeasure_iff_norm]
  intro ε he
  have hh : ∀ᶠ i in highProbability P, ‖m.estimate i.1 i.2‖ < ε := by
    filter_upwards [localize hq hr h₁ s he, wins_iff.mp hm] with i hi hw
    exact hi _ hw.1.1 (hw.2 (zero_mem hq hr))
  simpa only [sub_zero, not_lt] using highProbability_iff.mp hh

theorem window_iff (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1)
    {R : ℝ} (hR : 0 < R) (hv : window held restricted R ⊆ trialDomain q r) :
    MaximizesInProbability s L (window held restricted R) m ↔
      MaximizesInProbability s F (domain q r held restricted) m := by
  rw [maximizes_iff hq hr s hv]
  have hs : window held restricted R ⊆ domain q r held restricted :=
    fun _ hh ↦ ⟨hv hh, hh.2⟩
  have hloc := localize hq hr h₁ s hR
  constructor
  · intro hm
    apply wins_iff.mpr
    filter_upwards [hloc, wins_iff.mp hm] with i hi hw
    refine ⟨hs hw.1, isMaxOn_iff.mpr ?_⟩
    intro h hh
    rcases le_total (sampleLogLikelihood s F i.1 i.2 h)
      (sampleLogLikelihood s F i.1 i.2 0) with hl | hl
    · exact hl.trans (hw.2 (window_zero hR))
    exact hw.2 (show h ∈ window held restricted R from
      ⟨by rw [Metric.mem_closedBall, dist_zero_right]; exact (hi h hh.1 hl).le, hh.2⟩)
  intro hm
  apply wins_iff.mpr
  filter_upwards [hloc, wins_iff.mp hm] with i hi hw
  have hn := hi _ hw.1.1 (hw.2 (zero_mem hq hr))
  exact ⟨⟨by rw [Metric.mem_closedBall, dist_zero_right]; exact hn.le, hw.1.2⟩, hw.2.of_subset hs⟩

/-- A measurable choice that also beats every feasible shifted exponential.
When the upper shape is held, only shift zero needs to be considered.
We obtain the stronger comparison for either mask. -/
theorem exists_global (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1) (s : IIDSample P μ)
    (held restricted : Bool) :
    ∃ m : EstimatorSequence Ω V, MaximizesInProbability s F (domain q r held restricted) m ∧
      ∀ᶠ i in highProbability P, ∀ c t : ℝ, 0 ≤ c → 0 < t → (∀ j < i.1, c ≤ s.obs j i.2) →
        shiftLog s i.1 i.2 c t < sampleLogLikelihood s F i.1 i.2 (m.estimate i.1 i.2) := by
  obtain ⟨R, hR, h⟩ := exists_local hq hr s
  obtain ⟨T, hT, ht⟩ := small_ball hq hr
  let d := min R T
  have hd : 0 < d := lt_min hR hT
  obtain ⟨m, hm⟩ := h (window held restricted d)
    ((isCompact_closedBall _ _).inter_right (cone_closed _ _)) ⟨0, window_zero hd⟩
    (fun _ hh ↦ ⟨Metric.closedBall_subset_closedBall (min_le_left _ _) hh.1, hh.2.1⟩)
  have hg := (window_iff hq hr h₁ hd (window_valid ht (min_le_right _ _))).mp hm
  refine ⟨m, hg, ?_⟩
  filter_upwards [exclude_shift hq hr h₁ s, wins_iff.mp hg] with i hi hw c t hc ht hf
  exact (hi c t hc ht hf).trans_le (hw.2 (zero_mem hq hr))

theorem global_law (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1)
    (hm : MaximizesInProbability s F (domain q r held false) m)
    (ha : MaximizesInProbability s F (domain q r held true) a) :
    TendstoInDistribution (report s m a) atTop
      (reportedLimit held (Chaining.faceInformation (scoreMoments hq hr h₁).posDef))
        (fun _ ↦ P) Q := by
  obtain ⟨R, hR, ht⟩ := small_ball hq hr
  exact window_law hq hr h₁ hR
    ((window_iff hq hr h₁ hR (window_valid ht le_rfl)).mpr hm)
    ((window_iff hq hr h₁ hR (window_valid ht le_rfl)).mpr ha)
    (consistent hq hr h₁ hm) (consistent hq hr h₁ ha)

end
end Asymptotics.GenBetaGamma
end
