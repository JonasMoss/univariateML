module

public import Asymptotics.Families.GenBetaGammaExclude
public import Asymptotics.Families.GenBetaGammaFaceApprox
public import Asymptotics.Families.GenBetaGammaShift

import TauCeti.Probability.Distributions.Gamma.Basic

set_option linter.style.header false

/-! # Global exclusion at gamma truth

A single affinity comparison over the ordinary three-parameter model
also excludes gamma trials by approximation. Every feasible shifted
exponential can be compared with an excluded shape-one gamma trial.

## Deviations

Positive rate, nonunit positive upper shape. Shifted exponential trials
use the inclusive endpoint convention.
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

open Face
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "F" => trialLog q r

open GenBetaPowerLocal (positiveDomain)
open GenBetaMoving (logKernel)
open TauCeti.Probability

omit [IsProbabilityMeasure P] in
theorem baseline (s : IIDSample P μ) (n : ℕ) (ω : Ω) :
    sampleLogLikelihood s F n ω 0 =
      ∑ j ∈ Finset.range n, log (gammaPDFReal q r (s.obs j ω)) := by
  simp [sampleLogLikelihood, trialLog]

theorem trial_gap (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1) (s : IIDSample P μ)
    {ε : ℝ} (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P, ∀ h ∈ trialDomain q r, ε ≤ ‖h‖ →
      sampleLogLikelihood s F i.1 i.2 h ≤ sampleLogLikelihood s F i.1 i.2 0 - i.1 * δ := by
  let U := Metric.ball (0 : V) (ε/2)
  obtain ⟨η, hη, hgap⟩ := affinity_gap hq hr h₁ (U := U) (Metric.ball_mem_nhds _ (half_pos he))
  let D := {v | v ∈ positiveDomain ∧ fromFinite q r v ∉ U}
  obtain ⟨δ, hd, hg⟩ := excludes_of_ratio hq hr s (D := D) (fun _ hv ↦ hv.1) hη
    (fun _ hv ↦ hgap _ hv.1 hv.2)
  have hx : ∀ᵐ ω ∂P, ∀ j : ℕ, 0 < s.obs j ω := ae_all_iff.mpr fun j ↦
    ((s.law j).ae_iff (measurableSet_setOfPred.mp measurableSet_Ioi)).mpr
      (ae_pos_gammaMeasure q r)
  have hx' : ∀ᶠ i in highProbability P, ∀ j : ℕ, 0 < s.obs j i.2 :=
    highProbability_iff.mpr (tendsto_const_nhds.congr fun _ ↦ (ae_iff.mp hx).symm)
  refine ⟨δ, hd, ?_⟩
  filter_upwards [hg, hx'] with i hi hy h hh hn
  rw [baseline]
  rcases (show 0 ≤ h 2 from hh.1).eq_or_lt with hu | hu
  · have ht : 0 < r + h 0 := by simpa [productRate, ← hu] using hh.2.2
    obtain ⟨v, hv, hvh, hvl⟩ := gamma_approx q r hh.2.1 ht
    rw [fromGamma_trial q r hu.symm] at hvh
    have hev := hvh.norm.eventually (lt_mem_nhds ((half_lt_self he).trans_le hn))
    have htend := tendsto_finsetSum (Finset.range i.1) fun j _ ↦ hvl _ (hy j)
    simp only [sampleLogLikelihood, trialLog, ite_eq_left hu.symm]
    apply le_of_tendsto htend
    filter_upwards [hev] with n hnv
    exact hi _ ⟨hv n, by simpa [U, Metric.mem_ball] using le_of_lt hnv⟩
  have hp := trialParam_mem hu hh.2.1 hh.2.2
  have hd' : trialParam q r h ∈ D := by
    refine ⟨hp, ?_⟩
    rw [fromFinite_trialParam q r hu]
    simpa [U, Metric.mem_ball] using (half_lt_self he).le.trans hn
  refine le_trans (le_of_eq ?_) (hi _ hd')
  apply Finset.sum_congr rfl
  intro j _
  simp only [trialLog, ite_eq_right hu.ne', GenBetaSuperunitShape.physicalLog_eq _ (hy j)]
  rfl

def shiftLog (s : IIDSample P μ) (n : ℕ) (ω : Ω) (c t : ℝ) :=
  ∑ j ∈ Finset.range n, (log t - t * (s.obs j ω - c))

theorem exclude_shift (hq : 0 < q) (hr : 0 < r) (h₁ : q ≠ 1) (s : IIDSample P μ) :
    ∀ᶠ i in highProbability P, ∀ c t : ℝ, 0 ≤ c → 0 < t → (∀ j < i.1, c ≤ s.obs j i.2) →
      shiftLog s i.1 i.2 c t < sampleLogLikelihood s F i.1 i.2 0 := by
  obtain ⟨δ, hd, hg⟩ := trial_gap hq hr h₁ s (abs_pos.mpr (sub_ne_zero.mpr (Ne.symm h₁)))
  filter_upwards [hg, shift_cover hq hr s (half_pos hd),
    highProbability_atTop P (eventually_gt_atTop 0)] with i hi hs hn c t hc ht hf
  obtain ⟨u, hu, hu'⟩ := hs c t hc ht hf
  have he := hi (fromGamma q r 1 u) (fromGamma_mem q r one_pos hu)
    (coord (fromGamma q r 1 u) 1)
  simp only [sampleLogLikelihood, trialLog_fromGamma] at he
  have hp := mul_pos (show (0:ℝ) < i.1 by exact_mod_cast hn) hd
  exact hu'.trans_lt (by unfold sampleLogLikelihood; linarith)

end
end Asymptotics.GenBetaGamma
end
