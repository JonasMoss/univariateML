module

public import Asymptotics.Families.SkewTSymStochastic
public import Asymptotics.Families.SkewTSymMean
public import Asymptotics.Families.FacePeelingJoint

set_option linter.style.header false

/-! # Relative likelihood expansion including the symmetric boundary

The centered residual estimate is uniform over the whole local feasible
set. Together with normalization it yields a quadratic approximation
with error small relative to one plus squared local distance.

## Deviations

Standard normal truth in the efficient centered chart.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTSym
noncomputable section

open ProbabilityTheory RealInnerProductSpace Chaining
open scoped ENNReal NNReal
open Twopiece3NormalDirect (V N)
open Supp3STSymmetric (efficientScore information scoreMoments)
open Singular.SkewNormal (truth score logDensity shellLikelihood)
local notation "G₀" => gaussianReal 0 1
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
open SkewNormalInterior (law)
open SkewTFace (Choice nullSet)
open Face
local notation "J" => Matrix.toEuclideanCLM (𝕜 := ℝ) information
local notation "Q" => multivariateGaussian 0 information⁻¹

theorem standard_peeling (s : IIDSample P G₀) :
    RelativePeeling P (localDomain space 0) (contrast s obj 0) J
      (normalizedScore s efficientScore) := by
  intro ε hε η hη
  obtain ⟨δ, hd, hst⟩ := stochastic s (ε / 2) (by positivity) η hη
  obtain ⟨ρ, hr, hm⟩ := mean_expansion (ε / 2) (by positivity)
  let r := min δ (ρ / 2)
  have hpos : 0 < r := lt_min hd (half_pos hr)
  refine ⟨r, hpos, ?_⟩
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  apply lt_of_le_of_lt (measure_mono ?_) (hst n hn)
  rintro ω ⟨a, ha, han, herr⟩ hg
  let q := localMap (0 : V) n a
  have hq : q ∈ space := ha
  have hs : 0 < √(n : ℝ) := sqrt_pos.mpr (by exact_mod_cast hn)
  have he : q = (√(n : ℝ))⁻¹ • a := by simp [q, localMap_apply, scale_eq hn]
  have hnorm : ‖q‖ ≤ r := by
    rw [he, norm_smul, Real.norm_of_nonneg (inv_nonneg.mpr hs.le), ← div_eq_inv_mul]
    rw [scale_eq hn] at han
    exact (div_le_iff₀ hs).mpr (by simpa [mul_comm] using han)
  have hscale : √(n : ℝ) • q = a := by rw [he, smul_inv_smul₀ hs.ne']
  have h₁ := hg q hq (hnorm.trans (min_le_left _ _))
  have h₂ := hm q hq (hnorm.trans_lt ((min_le_right _ _).trans_lt (half_lt_self hr)))
  have h := relative_face_expansion (θ := (0 : V)) («J» := J) (ℓ := obj)
    (score := efficientScore) s hn ω q (ε := ε / 2) (by positivity)
    (by simpa only [sub_zero] using h₁) (by simpa only [sub_zero] using h₂)
  dsimp only at h
  rw [sub_zero, hscale, show 2 * (ε / 2) = ε by ring] at h
  exact (not_le_of_gt herr) h

theorem peeling (s : IIDSample P (law truth)) :
    RelativePeeling P (localDomain space 0) (contrast s obj 0) J
      (normalizedScore s efficientScore) := by
  revert s
  rw [law_truth]
  exact standard_peeling

theorem score_law (s : IIDSample P (law truth)) :
    TendstoInDistribution (normalizedScore s efficientScore) atTop (fun z : V ↦ J z)
      (fun _ ↦ P) Q := by
  have H : ScoreMoments (law truth) efficientScore information := law_truth.symm ▸ scoreMoments
  have h := (H.inverse_information_clt s).continuous_comp (J).continuous
  have he (z : V) : J (Matrix.toEuclideanCLM (𝕜 := ℝ) information⁻¹ z) = z := by
    rw [← mul_apply_eq_comp, ← map_mul, Matrix.mul_nonsing_inv _
      ((Matrix.isUnit_iff_isUnit_det _).mp H.posDef.isUnit), map_one]
    rfl
  simpa [Function.comp_def, he] using h

end
end Asymptotics.SkewTSym
end
