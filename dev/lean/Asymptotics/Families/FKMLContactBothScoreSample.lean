module

public import Asymptotics.Families.FKMLContactFreeHessianSample
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform centering of both fitted FKML shape scores, issue #142

The same polynomial endpoint floors used for the Hessian supply a
common envelope for each coordinate of the fixed-endpoint score.
-/

public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {a b p t ε : ℝ}

theorem contact_score_le (ha : a ∈ Ioc (1/3:ℝ) 1) (hb : b ∈ ShapeRange)
    (hp : p ∈ Ioo (0:ℝ) 1) : ‖score a b p‖ ≤ 21 * L p := by
  rcases ha.2.eq_or_lt with h|h
  · subst a
    apply le_of_tendsto (contact_score_limit (by linarith [hb.1] : 0 < b) hp).norm
    filter_upwards [Ioo_mem_nhdsLT (by norm_num : (1/3:ℝ)<1)] with a ha using score_le ha hb hp
  exact score_le ⟨ha.1,h⟩ hb hp

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw)

theorem score_sample_snd (ht : t ∈ Ico (1/2:ℝ) 1) (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P, ∀ a b e h : ℝ, |a-1| ≤ δ → |b-t| ≤ δ →
      |e| ≤ δ → |h| ≤ δ → a ≤ 1 → |e| ≤ (i.1:ℝ)^(-(1:ℝ)/3) → |h| ≤ (i.1:ℝ)^(-(1:ℝ)/3) →
      let l := 1+(1+h)/t-e
      let d := fun j ↦ gap 1 t (s.obs j i.2)-e
      let u := fun j ↦ trialProb l (d j) a b
      (∀ j < i.1, (i.1:ℝ)^(-2:ℝ) ≤ d j ∧ (i.1:ℝ)^(-2:ℝ) ≤ l-d j) →
      |(i.1:ℝ)⁻¹ * (∑ j ∈ Finset.range i.1, (score a b (u j)).2)| ≤ ε := by
  have hi := (contact_score_memLp ht).integrable one_le_two
  have h := uniform_trial_mean s ht he score
    (fun _ hp ↦ (raw_smooth one_pos (by linarith [ht.1] : 0 < t) hp).continuousAt)
    (fun {a b p} ha hb hp ↦ (contact_score_le ha hb hp).trans (by
      have hL : 1 ≤ L p := by unfold L; linarith [abs_nonneg (log p),abs_nonneg (log (1-p))]
      nlinarith)) hi Prod.snd continuous_snd norm_snd_le
  have hm : (∫ p, (score 1 t p).2 ∂unitLaw) = 0 := by
    rw [← snd_integral hi,contact_score_mean ht]
    rfl
  simpa only [hm,sub_zero] using h

theorem score_sample_fst (ht : t ∈ Ico (1/2:ℝ) 1) (he : 0 < ε) :
    ∃ δ > (0:ℝ), ∀ᶠ i in highProbability P, ∀ a b e h : ℝ, |a-1| ≤ δ → |b-t| ≤ δ →
      |e| ≤ δ → |h| ≤ δ → a ≤ 1 → |e| ≤ (i.1:ℝ)^(-(1:ℝ)/3) → |h| ≤ (i.1:ℝ)^(-(1:ℝ)/3) →
      let l := 1+(1+h)/t-e
      let d := fun j ↦ gap 1 t (s.obs j i.2)-e
      let u := fun j ↦ trialProb l (d j) a b
      (∀ j < i.1, (i.1:ℝ)^(-2:ℝ) ≤ d j ∧ (i.1:ℝ)^(-2:ℝ) ≤ l-d j) →
      |(i.1:ℝ)⁻¹ * (∑ j ∈ Finset.range i.1, (score a b (u j)).1)| ≤ ε := by
  have hi := (contact_score_memLp ht).integrable one_le_two
  have h := uniform_trial_mean s ht he score
    (fun _ hp ↦ (raw_smooth one_pos (by linarith [ht.1] : 0 < t) hp).continuousAt)
    (fun {a b p} ha hb hp ↦ (contact_score_le ha hb hp).trans (by
      have hL : 1 ≤ L p := by unfold L; linarith [abs_nonneg (log p),abs_nonneg (log (1-p))]
      nlinarith)) hi Prod.fst continuous_fst norm_fst_le
  have hm : (∫ p, (score 1 t p).1 ∂unitLaw) = 0 := by
    rw [← fst_integral hi,contact_score_mean ht]
    rfl
  simpa only [hm,sub_zero] using h

end Asymptotics.FKMLContact
