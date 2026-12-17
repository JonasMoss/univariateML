module

public import Asymptotics.Families.NIGNormalPhysical
public import Asymptotics.Families.NIGNormalSelector
import Mathlib.Tactic

set_option linter.style.header false

/-! # Ordinary NIG attainment in the original observation units

The standardization of a Gaussian sample adds the same log Jacobian to
every ordinary trial. Its bijection of the constrained domains preserves
attainment for every sample size and every realization, including ties.

## Deviations

The scale must be positive. A held location and tilt use the compatible
raw coefficients specified by the mask and the Gaussian mean and scale.
-/

@[expose] public section
open Real Set MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGNormalFit
open NIGNormalDecision NIGDistinctEscape

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ} {M σ : ℝ}

theorem gaussian_standardize (hσ : 0 < σ) (M : ℝ) :
    HasLaw (fun x : ℝ ↦ (x-M)/σ) (gaussianReal 0 1) (gaussianReal M (σ^2).toNNReal) := by
  refine ⟨by fun_prop,?_⟩
  rw [show (fun x : ℝ ↦ (x-M)/σ) = (fun x : ℝ ↦ x/σ) ∘ (fun x : ℝ ↦ x-M) from rfl,
    ← Measure.map_map (by fun_prop) (by fun_prop),gaussianReal_map_sub_const,
    sub_self,gaussianReal_map_div_const,zero_div]
  congr 1
  apply NNReal.eq
  simp [Real.coe_toNNReal _ (sq_nonneg σ),div_self (pow_ne_zero 2 hσ.ne')]

noncomputable def sample (hl : HasLaw (fun x : ℝ ↦ (x-M)/σ) (gaussianReal 0 1) ν)
    (s : IIDSample P ν) : IIDSample P (gaussianReal 0 1) where
  obs i ω := (s.obs i ω - M)/σ
  independent := s.independent.comp (fun _ x ↦ (x-M)/σ) (fun _ ↦ by fun_prop)
  law i := hl.comp (s.law i)

theorem sample_log (hσ : 0 < σ) (hl : HasLaw (fun x : ℝ ↦ (x-M)/σ) (gaussianReal 0 1) ν)
    (s : IIDSample P ν) (n : ℕ) (ω : Ω) {p : Param} (hp : p ∈ feasible) :
    finLogLikelihood nigLog (data (sample hl s) n ω) (standardize M σ p) =
      sampleLogLikelihood s nigLog n ω p + n * log σ := by
  rw [sampleLogLikelihood_eq_fin]
  simp only [finLogLikelihood,data,sample,standardize_log hσ hp,Finset.sum_add_distrib,
    Finset.sum_const,Finset.card_fin,nsmul_eq_mul]

theorem raw_iff (hσ : 0 < σ) (m : Mask)
    (hl : HasLaw (fun x : ℝ ↦ (x-M)/σ) (gaussianReal 0 1) ν) (s : IIDSample P ν)
    (n : ℕ) (ω : Ω) :
    WinBranch m (data (sample hl s) n ω) .finite ↔
      ∃ p ∈ rawTrials m M σ, ∀ q ∈ rawTrials m M σ,
        sampleLogLikelihood s nigLog n ω q ≤ sampleLogLikelihood s nigLog n ω p := by
  rw [winBranch_finite_iff]
  have hr (p) (hp : p ∈ trials m) : restore M σ p ∈ rawTrials m M σ := by
    rwa [← standardize_mem hσ,standardize_restore hσ]
  constructor
  · rintro ⟨p,hp,hb⟩
    refine ⟨restore M σ p,hr p hp,fun q hq ↦ ?_⟩
    rw [← add_le_add_iff_right (n * log σ),← sample_log hσ hl s n ω hq.1,
      ← sample_log hσ hl s n ω (hr p hp).1,standardize_restore hσ]
    exact hb _ ((standardize_mem hσ m M q).mpr hq)
  rintro ⟨p,hp,hb⟩
  refine ⟨standardize M σ p,(standardize_mem hσ m M p).mpr hp,fun q hq ↦ ?_⟩
  rw [← standardize_restore hσ M q,sample_log hσ hl s n ω (hr q hq).1,
    sample_log hσ hl s n ω hp.1]
  exact add_le_add_left (hb _ (hr q hq)) _

end Asymptotics.NIGNormalFit
