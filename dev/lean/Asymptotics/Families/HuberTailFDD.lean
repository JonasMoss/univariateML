module

public import Asymptotics.Families.HuberTailCovariance
public import Asymptotics.Families.HuberTailCLT
public import UnivariateML.Family.LocScaleHuber

set_option linter.style.header false

/-! # The finite-dimensional Huber likelihood experiment at normal truth

All signed projections of a finite collection of likelihood ratios
on the log scale have Gaussian limits, including singular projections.
The deterministic mean at shift t is minus six times exp(-t).

## Deviations

The location and scale are fixed. A floor of one keeps the cutoff
positive in initial rows and is eventually inactive at every fixed
shift. No tightness or localization assumption enters this result.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HuberTail
open LeftHuberNormalMoments
noncomputable section

open LeftHuberNormalNoise LeftHuberNormalExperiment UnivariateML.LocScaleHuber

variable {b : ℕ → ℝ}

def level (b : ℕ → ℝ) (n : ℕ) (t : ℝ) := max 1 (cutoff (b n) t)

theorem level_pos (b : ℕ → ℝ) (n : ℕ) (t : ℝ) : 0 < level b n t :=
  lt_of_lt_of_le zero_lt_one (le_max_left _ _)

theorem level_eq (hb : Base b) (t : ℝ) :
    ∀ᶠ n in atTop, level b n t = cutoff (b n) t := by
  filter_upwards [((cutoff_limit t).comp hb.1).eventually (eventually_ge_atTop 1)] with n hn
  exact max_eq_right hn

theorem level_limit (hb : Base b) (t : ℝ) : Tendsto (fun n ↦ level b n t) atTop atTop :=
  ((cutoff_limit t).comp hb.1).congr' ((level_eq hb t).mono fun _ h ↦ h.symm)

theorem level_scale (hb : Base b) (t : ℝ) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*exp (-(level b n t)^2/2)/(level b n t)^5)
      atTop (𝓝 (sqrt (2*π)*exp (-t))) := by
  apply (shift_scale hb t).congr'
  filter_upwards [level_eq hb t] with n hn
  rw [hn]

def noise (b : ℕ → ℝ) (n : ℕ) (t z : ℝ) :=
  bump (level b n t) z - ∫ x, bump (level b n t) x ∂gaussianReal 0 1

theorem noise_two (b : ℕ → ℝ) (n : ℕ) (s : ℝ) :
    MemLp (noise b n s) 2 (gaussianReal 0 1) :=
  (bump_memLp (level_pos b n s)).sub (memLp_const _)

theorem noise_zero (b : ℕ → ℝ) (n : ℕ) (u : ℝ) : (∫ z,noise b n u z ∂gaussianReal 0 1) = 0 := by
    unfold noise
    rw [integral_sub ((bump_memLp (level_pos b n u)).integrable (by norm_num))
      (integrable_const _),integral_const]
    simp

theorem noise_small (hb : Base b) (t : ℝ) :
    RareProjection.Small (gaussianReal 0 1) (fun n ↦ noise b n t) := by
  refine RareProjection.Small.center (g := fun n ↦ bump (level b n t)) ?_
    (scaled_mean_square _ (level_limit hb t) (level_scale hb t))
  have hn (n : ℕ) (z : ℝ) : 0 ≤ bump (level b n t) z := by unfold bump; positivity
  refine ⟨fun n ↦ (show Continuous (bump (level b n t)) by unfold bump; fun_prop).measurable,
    fun n ↦ ?_,?_⟩
  · simpa [abs_of_nonneg (hn n _)] using moment_integrable (d:=0) (level_pos b n t)
      zero_le_one (by norm_num : 0<3)
  simpa [abs_of_nonneg (hn _ _)] using
    scaled_third _ (level_limit hb t) (d:=0) zero_le_one (level_scale hb t)

theorem noise_cov (hb : Base b) (s t : ℝ) :
    Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ z, noise b n s z * noise b n t z ∂gaussianReal 0 1)
      atTop (𝓝 (kernel s t)) := by
  apply (sample_covariance hb s t).congr'
  filter_upwards [level_eq hb s,level_eq hb t] with n hs ht
  rw [← hs,← ht]
  rfl

def drift (b : ℕ → ℝ) (n : ℕ) (t : ℝ) :=
  (n:ℝ) * ((∫ x, bump (level b n t) x ∂gaussianReal 0 1) -
    log (normalizer (level b n t) / sqrt (2*π)))

theorem shift_drift (hb : Base b) (t : ℝ) :
    Tendsto (fun n ↦ drift b n t) atTop (𝓝 (-6 * exp (-t))) := by
  have H := drift_limit _ (fun n ↦ level_pos b n t) (level_limit hb t) (level_scale hb t)
  have hπ : 0 < sqrt (2*π) := by positivity
  rw [show -info (sqrt (2*π)*exp (-t))/2 = -6 * exp (-t) by unfold info; field_simp; ring] at H
  apply H.congr
  intro n
  rw [normalizer_identity (level_pos b n t)]
  rfl

variable {Ω ι : Type*} [MeasurableSpace Ω] [Fintype ι] {P : Measure Ω} [IsProbabilityMeasure P]

theorem finite_projection (hb : Base b) (t a : ι → ℝ)
    (sample : IIDSample P (gaussianReal 0 1)) :
    TendstoInDistribution (fun n ω ↦ ∑ j,a j * (∑ i ∈ Finset.range n,
        (bump (level b n (t j)) (sample.obs i ω) -
          log (normalizer (level b n (t j)) / sqrt (2*π)))))
      atTop (fun z : ℝ ↦ z + ∑ j,a j * (-6 * exp (-(t j)))) (fun _ ↦ P)
      (gaussianReal 0 (∑ i,∑ j,a i*a j*kernel (t i) (t j)).toNNReal) := by
  have hN := RareProjection.projection sample (fun n i ↦ noise b n (t i))
    (fun i ↦ noise_small hb (t i))
    (fun n i ↦ noise_two b n (t i))
    (fun n i ↦ noise_zero b n (t i)) (fun i j ↦ kernel (t i) (t j))
    (fun i j ↦ noise_cov hb (t i) (t j)) a
  have hM : TendstoInMeasure P (fun (n:ℕ) (_:Ω) ↦ ∑ j,a j * drift b n (t j))
      atTop (fun _ ↦ ∑ j,a j * (-6 * exp (-(t j)))) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦
      tendsto_finsetSum Finset.univ fun j _ ↦ (shift_drift hb (t j)).const_mul (a j))
  have H := hN.add_of_tendstoInMeasure_const hM (fun _ ↦ aemeasurable_const)
  refine H.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  rw [Pi.add_apply,← Finset.sum_add_distrib]
  apply Finset.sum_congr rfl
  intro j _
  simp only [noise,drift,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  ring

end
end Asymptotics.HuberTail
end
