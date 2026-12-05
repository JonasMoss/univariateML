module

public import Asymptotics.Families.CuspSubcriticalFDD
import all Asymptotics.Families.CuspSubcriticalFDD
import all Asymptotics.Families.CuspFamilyExperiment
public import Mathlib.MeasureTheory.Constructions.KolmogorovExtension
public import Mathlib.Probability.Distributions.Gaussian.Multivariate
import Mathlib.Probability.Distributions.Gaussian.HasGaussianLaw.Basic

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory WithLp
open scoped ENNReal NNReal Matrix

namespace Asymptotics.RateupGaussianProcess

variable {X T : Type*} [DecidableEq T] [MeasurableSpace X] {ν : Measure X}

/-- Limits of scaled second-moment kernels are positive semidefinite,
including the potentially degenerate finite projections. -/
theorem kernel_posSemidef_of_moments (D : ℕ → T → X → ℝ)
    (hD : ∀ n t, MemLp (D n t) 2 ν) (C : T → T → ℝ)
    (hC : ∀ s t, Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,D n s x*D n t x ∂ν) atTop (𝓝 (C s t)))
    (I : Finset T) :
    (Matrix.of (fun s t : I ↦ C s t)).PosSemidef := by
  classical
  apply Matrix.PosSemidef.of_dotProduct_mulVec_nonneg
  · ext s t
    change C t s = C s t
    apply tendsto_nhds_unique (hC t s)
    simpa only [mul_comm (D _ t _)] using hC s t
  · intro a
    let F (n : ℕ) (x : X) := ∑ s : I,a s*D n s x
    have he (n : ℕ) (x : X) : F n x^2 = ∑ s : I,∑ t : I,a s*a t*(D n s x*D n t x) := by
      unfold F
      rw [pow_two,Finset.sum_mul]
      apply Finset.sum_congr rfl
      intro s _
      rw [Finset.mul_sum]
      apply Finset.sum_congr rfl
      intro t _
      ring
    have hs (n : ℕ) : (∫ x,F n x^2 ∂ν) =
        ∑ s : I,∑ t : I,a s*a t*(∫ x,D n s x*D n t x ∂ν) := by
      simp_rw [he]
      have hprod (s t : I) : Integrable (fun x ↦ D n s x*D n t x) ν := (hD n s).integrable_mul (hD n t)
      rw [integral_finsetSum (Finset.univ : Finset I) (fun s _ ↦ integrable_finsetSum (Finset.univ : Finset I) (fun t _ ↦
        (hprod s t).const_mul (a s*a t)))]
      apply Finset.sum_congr rfl
      intro s _
      rw [integral_finsetSum (Finset.univ : Finset I) (fun t _ ↦ (hprod s t).const_mul (a s*a t))]
      simp_rw [integral_const_mul]
    have H := tendsto_finsetSum Finset.univ (fun s : I ↦ fun _ ↦ tendsto_finsetSum Finset.univ
      (fun t : I ↦ fun _ ↦ (hC s t).const_mul (a s*a t)))
    have H' : Tendsto (fun n : ℕ ↦ (n:ℝ)*∫ x,F n x^2 ∂ν) atTop
        (𝓝 (∑ s : I,∑ t : I,a s*a t*C s t)) := by
      apply H.congr
      intro n
      rw [hs,Finset.mul_sum]
      apply Finset.sum_congr rfl
      intro s _
      rw [Finset.mul_sum]
      apply Finset.sum_congr rfl
      intro t _
      ring
    have h := ge_of_tendsto H' (Eventually.of_forall fun n ↦
      mul_nonneg (Nat.cast_nonneg n) (integral_nonneg fun x ↦ sq_nonneg _))
    simp only [Matrix.mulVec,dotProduct,Matrix.of_apply,star_trivial]
    simp_rw [Finset.mul_sum]
    convert h using 1
    apply Finset.sum_congr rfl
    intro s _
    apply Finset.sum_congr rfl
    intro t _
    ring

/-- Gaussian finite-dimensional marginals for an arbitrary PSD kernel. -/
noncomputable def gaussianMarginal (C : T → T → ℝ) (I : Finset T) : Measure (I → ℝ) :=
  (multivariateGaussian 0 (Matrix.of (fun s t : I ↦ C s t))).map (MeasurableEquiv.toLp 2 (I → ℝ)).symm

instance (C : T → T → ℝ) (I : Finset T) : IsProbabilityMeasure (gaussianMarginal C I) :=
  (Measure.isProbabilityMeasure_map_iff (MeasurableEquiv.toLp 2 (I → ℝ)).symm.measurable.aemeasurable).mpr inferInstance

theorem gaussianMarginal_projective (C : T → T → ℝ)
    (hC : ∀ I : Finset T, (Matrix.of (fun s t : I ↦ C s t)).PosSemidef) :
    IsProjectiveMeasureFamily (α := fun _ : T ↦ ℝ) (gaussianMarginal C) := by
  intro I J hJI
  nth_rw 2 [gaussianMarginal]
  rw [Measure.map_map]
  · have he : (Finset.restrict₂ («π» := fun _ ↦ ℝ) hJI ∘ (MeasurableEquiv.toLp 2 (I → ℝ)).symm) =
        ofLp ∘ (EuclideanSpace.restrict₂ hJI) := by ext; simp
    rw [he]
    have hmp : MeasurePreserving ofLp
        (multivariateGaussian 0 (Matrix.of (fun s t : J ↦ C s t))) (gaussianMarginal C J) :=
      ⟨by fun_prop,rfl⟩
    rw [(hmp.comp (measurePreserving_restrict₂_multivariateGaussian (hC I) hJI)).map_eq]
  · exact Finset.measurable_restrict₂ _
  · fun_prop

/-- The Gaussian process law on the product measurable space. This
does not claim the existence of a continuous modification. -/
noncomputable def gaussianProcessLaw (C : T → T → ℝ)
    (hC : ∀ I : Finset T, (Matrix.of (fun s t : I ↦ C s t)).PosSemidef) : Measure (T → ℝ) :=
  projectiveLimit (gaussianMarginal C) (gaussianMarginal_projective C hC)

instance (C : T → T → ℝ)
    (hC : ∀ I : Finset T, (Matrix.of (fun s t : I ↦ C s t)).PosSemidef) :
    IsProbabilityMeasure (gaussianProcessLaw C hC) :=
  isProbabilityMeasure_projectiveLimit _

theorem gaussianProcessLaw_marginal (C : T → T → ℝ)
    (hC : ∀ I : Finset T, (Matrix.of (fun s t : I ↦ C s t)).PosSemidef) (I : Finset T) :
    (gaussianProcessLaw C hC).map I.restrict = gaussianMarginal C I :=
  isProjectiveLimit_projectiveLimit (gaussianMarginal_projective C hC) I

section GED
open GedSubunit Cusp

theorem location_covariance_psd {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2) (I : Finset ℝ) :
    (Matrix.of (fun s t : I ↦ locationSubcriticalCov p s t)).PosSemidef := by
  let := law_isProbabilityMeasure hp
  let D (n : ℕ) (t : ℝ) (x : ℝ) :=
    logDensity x (p.1+subcriticalStep p.2.2 n*t,p.2.1,p.2.2)-logDensity x p
  let B (n : ℕ) (t : ℝ) := (|subcriticalStep p.2.2 n*t|/p.2.1)^p.2.2
  have hm (n : ℕ) (t : ℝ) : Measurable (D n t) := (measurable_logDensity _).sub (measurable_logDensity _)
  have hb (n : ℕ) (t x : ℝ) : |D n t x|≤B n t := by
    have h := contrast_abs_bound hp (by linarith : p.2.2≤1) (p.1+subcriticalStep p.2.2 n*t) x
    simpa [D,B,show p.1+subcriticalStep p.2.2 n*t-p.1=subcriticalStep p.2.2 n*t by ring] using h
  have h2 (n : ℕ) (t : ℝ) : MemLp (D n t) 2 (law p) :=
    MemLp.of_bound (hm n t).aestronglyMeasurable (B n t) (ae_of_all _ fun x ↦ by simpa only [Real.norm_eq_abs] using hb n t x)
  exact kernel_posSemidef_of_moments D h2 (locationSubcriticalCov p)
    (location_subcritical_row_covariance hp hv) I

/-- Product-space Gaussian process with the exact fractional-Brownian
kernel of the local translation experiment. -/
theorem location_gaussian_process_exists {p : Parameter} (hp : p∈domain) (hv : p.2.2<1/2) :
    ∃ μ : Measure (ℝ → ℝ), IsProbabilityMeasure μ ∧
      ∀ I : Finset ℝ, μ.map I.restrict = gaussianMarginal (locationSubcriticalCov p) I := by
  classical
  exact ⟨gaussianProcessLaw (locationSubcriticalCov p) (location_covariance_psd hp hv),
    inferInstance,gaussianProcessLaw_marginal _ _⟩

end GED

section SGED
open SgedSubunit Cusp
open SgedKernel (Parameter width logDensity density law logDensity_measurable)

theorem join_covariance_psd {p : Parameter} (hp : p∈domain) (hv : p.1<1/2) (I : Finset ℝ) :
    (Matrix.of (fun s t : I ↦ joinSubcriticalCov p s t)).PosSemidef := by
  let := probability hp
  let D (n : ℕ) (t : ℝ) (x : ℝ) :=
    logDensity x (p.1,p.2.1+subcriticalStep p.1 n*t,p.2.2.1,p.2.2.2)-logDensity x p
  let B (n : ℕ) (t : ℝ) := (|subcriticalStep p.1 n*t|/p.2.2.1)^p.1+(|subcriticalStep p.1 n*t|/p.2.2.2)^p.1
  have hm (n : ℕ) (t : ℝ) : Measurable (D n t) := (logDensity_measurable _).sub (logDensity_measurable _)
  have hb (n : ℕ) (t x : ℝ) : |D n t x|≤B n t := by
    have h := contrast_bound hp (by linarith : p.1≤1) (p.2.1+subcriticalStep p.1 n*t) x
    simpa [D,B,shift,shiftBound,show p.2.1+subcriticalStep p.1 n*t-p.2.1=subcriticalStep p.1 n*t by ring] using h
  have h2 (n : ℕ) (t : ℝ) : MemLp (D n t) 2 (law p) :=
    MemLp.of_bound (hm n t).aestronglyMeasurable (B n t) (ae_of_all _ fun x ↦ by simpa only [Real.norm_eq_abs] using hb n t x)
  exact kernel_posSemidef_of_moments D h2 (joinSubcriticalCov p)
    (join_subcritical_row_covariance hp hv) I

/-- Product-space Gaussian process with the exact fractional-Brownian
kernel of the local translation experiment. -/
theorem join_gaussian_process_exists {p : Parameter} (hp : p∈domain) (hv : p.1<1/2) :
    ∃ μ : Measure (ℝ → ℝ), IsProbabilityMeasure μ ∧
      ∀ I : Finset ℝ, μ.map I.restrict = gaussianMarginal (joinSubcriticalCov p) I := by
  classical
  exact ⟨gaussianProcessLaw (joinSubcriticalCov p) (join_covariance_psd hp hv),
    inferInstance,gaussianProcessLaw_marginal _ _⟩

end SGED

end Asymptotics.RateupGaussianProcess
end
