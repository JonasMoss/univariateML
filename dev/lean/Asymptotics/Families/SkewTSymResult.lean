module

public import Asymptotics.Families.SkewTSymJoint
public import Asymptotics.Families.SkewTSymSelection
public import Asymptotics.Families.SkewTSymKurtosis

set_option linter.style.header false

/-! # Which skew-t branch wins at a normal truth?

All global maximizers agree on the branch with probability tending to
one. The decision uses the raw sample and requires no true parameters.

## Deviations

Agreement is about the branch. Uniqueness within the winning branch
is not required.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTSym
noncomputable section

open ProbabilityTheory (gaussianReal)
open scoped ENNReal NNReal
open Twopiece3NormalDirect (V N)
open Supp3STSymmetric (efficientScore)
open Singular.SkewNormal (truth)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
open SkewNormalInterior (law)
open SkewTFace (Choice nullSet)
open Face

open Singular.SkewNormal (truthAt directDomain)
open SkewTFace (Wins)
open SkewTHalfAttainment (finiteChart)
open EMGNormalMoments (moment centre)

theorem kurtosis_affine {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {σ : ℝ} (hσ : 0 < σ) :
    sampleKurtosis (fun j ↦ (x j - μ) / σ) = sampleKurtosis x := by
  by_cases hn : n = 0
  · subst n
    simp [sampleKurtosis, moment]
  let y := fun j ↦ (x j - μ) / σ
  have hc : centre y false = (centre x false - μ) / σ := by
    simp [centre, y, ← Finset.sum_div, Finset.sum_sub_distrib]
    field_simp
  have hm (k : ℕ) : moment y (centre y false) k = moment x (centre x false) k / σ ^ k := by
    rw [hc]
    simp only [moment, y, ← sub_div, sub_sub_sub_cancel_right, div_pow, ← Finset.sum_div]
    rw [div_right_comm]
  change sampleKurtosis y = _
  rw [sampleKurtosis, hm, hm, div_pow, ← pow_mul, show 2 * 2 = 4 by decide,
    div_div_div_cancel_right₀ (pow_ne_zero _ hσ.ne')]
  rfl

theorem kurtosis_truth (s : IIDSample P (law truth)) :
    ∀ᶠ i in highProbability P, 3 < sampleKurtosis (fun j : Fin i.1 ↦ s.obs j i.2) ↔
      0 < normalizedScore s efficientScore i.1 i.2 3 := by
  revert s
  rw [law_truth]
  exact kurtosis_sign

variable {μ σ : ℝ}

theorem winners_sign (hσ : 0 < σ) (s : IIDSample P (law (truthAt μ σ))) :
    ∀ᶠ i in highProbability P, ∀ q, Wins univ s i.1 i.2 q →
      (q ∈ nullSet ↔ decidingScore (standardSample hσ s) i.1 i.2 ≤ 0) ∧
      (q ∈ finiteChart ↔ 0 < decidingScore (standardSample hσ s) i.1 i.2) :=
  SkewTFace.all_branches_of_sign (show truthAt μ σ ∈ directDomain from hσ)
    (Z := decidingScore (standardSample hσ s))
    (fun _ hm ↦ (exact_selection (peeling _) (standard_choice hσ (Or.inl rfl) hm)).1)

theorem kurtosis_test (hσ : 0 < σ) (s : IIDSample P (law (truthAt μ σ))) :
    ∀ᶠ i in highProbability P, ∀ q, Wins univ s i.1 i.2 q →
      (q ∈ nullSet ↔ sampleKurtosis (fun j : Fin i.1 ↦ s.obs j i.2) ≤ 3) ∧
      (q ∈ finiteChart ↔ 3 < sampleKurtosis (fun j : Fin i.1 ↦ s.obs j i.2)) := by
  filter_upwards [winners_sign hσ s, kurtosis_truth (standardSample hσ s)] with i hi hk q hq
  rw [← decidingScore_last] at hk
  have he := kurtosis_affine (fun j : Fin i.1 ↦ s.obs j i.2) μ hσ
  have h : 3 < sampleKurtosis (fun j : Fin i.1 ↦ s.obs j i.2) ↔
      0 < decidingScore (standardSample hσ s) i.1 i.2 := by rw [← he]; exact hk
  obtain ⟨hf, ht⟩ := hi q hq
  exact ⟨hf.trans (by simpa only [not_lt] using not_congr h.symm), ht.trans h.symm⟩

theorem half_laws (hσ : 0 < σ) (s : IIDSample P (law (truthAt μ σ))) :
    Tendsto (fun n ↦ P {ω | ∃ q ∈ nullSet, Wins univ s n ω q}) atTop (𝓝 (1 / 2)) ∧
    Tendsto (fun n ↦ P {ω | ∃ q ∈ finiteChart, Wins univ s n ω q}) atTop (𝓝 (1 / 2)) := by
  obtain ⟨v, hv, hs⟩ := tail_score_limit (standardSample hσ s)
  exact SkewTFace.branch_probabilities_of_sign (show truthAt μ σ ∈ directDomain from hσ)
    hv hs (winners_sign hσ s)

open Twopiece3NormalDirect (ell ell_joint_measurable)
open SkewTFace (reported twiceGain twiceGain_eq)

theorem likelihood_ratio {s : IIDSample P (law (truthAt μ σ))} (hσ : 0 < σ)
    {m r : EstimatorSequence Ω V} (hm : Choice univ s m) (hr : Choice nullSet s r) :
    TendstoInDistribution (twiceGain s m r) atTop id (fun _ ↦ P)
      FaceHessianCommon.chiBarLaw := by
  have hp : truthAt μ σ ∈ directDomain := hσ
  have hm' := standard_choice hσ (Or.inl rfl) hm
  have hr' := standard_choice hσ (Or.inr rfl) hr
  have he : ∀ᶠ i in highProbability P, twiceGain s m r i.1 i.2 =
      twiceGain (standardSample hσ s) (standardFit μ σ m) (standardFit μ σ r) i.1 i.2 := by
    filter_upwards [twiceGain_eq hp hm hr,
      twiceGain_eq Singular.SkewNormal.direct_truth_mem hm' hr',
      hm, hr, SkewTFace.winners hp s one_pos] with i ha hb hu hv hw
    have h₁ := (SkewTFace.direct_log s i.1 i.2 (hw _ (mem_univ _) _ hu).1).1
    have h₂ := (SkewTFace.direct_log s i.1 i.2 (hw _ rfl _ hv).1).1
    rw [ha, hb]
    simp only [standardFit, standard_likelihood hσ s i.1 i.2 hu.1.1,
      standard_likelihood hσ s i.1 i.2 hv.1.1, log_mul (pow_pos hσ i.1).ne' h₁.ne',
      log_mul (pow_pos hσ i.1).ne' h₂.ne', add_sub_add_left_eq_sub]
  refine limit_of_sub_tendstoInMeasure (lr_law hm' hr') ?_ ?_
  · intro n
    have ha (a : EstimatorSequence Ω V) :
        AEMeasurable (fun ω ↦ sampleLogLikelihood s ell n ω ((reported a).estimate n ω)) P := by
      unfold sampleLogLikelihood
      apply Finset.aemeasurable_fun_sum
      intro i _
      have hi := ell_joint_measurable.comp_aemeasurable
        ((s.law i).aemeasurable.prodMk ((reported a).measurable_estimate n).aemeasurable)
      exact hi
    change AEMeasurable (fun ω ↦ twiceGain s m r n ω) P
    simp only [twiceGain, SkewTFace.difference, SkewTFace.joint, fitPair, sub_sub_sub_cancel_left]
    exact ((ha m).sub (ha r)).const_mul _
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (highProbability_iff.mp he)
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ measure_mono ?_
  intro ω hω hw
  change ε ≤ ‖twiceGain s m r n ω -
    twiceGain (standardSample hσ s) (standardFit μ σ m) (standardFit μ σ r) n ω - 0‖ at hω
  simp only [hw, sub_self, norm_zero, not_le.mpr hε] at hω

end
end Asymptotics.SkewTSym
end
