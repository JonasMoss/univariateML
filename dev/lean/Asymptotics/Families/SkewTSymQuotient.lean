module

public import Asymptotics.Families.SkewTSymFit

set_option linter.style.header false

/-! # Half-Hölder estimates for reciprocal-degree difference quotients

At depths below the square root of the separation, compare both
quotients at that same positive depth using the quadratic Taylor bound.
Otherwise the larger denominator absorbs the Lipschitz error directly.

## Deviations

The interpolation estimate is deterministic. The model-specific
envelope and its integrability are supplied separately.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewTSym
open Twopiece3NormalDirect (N V domain ell truth)
open Supp3STDirectLip (axis coordinate_bound)
open SkewStudentNormalCDF (shapeScore)
local notation "p₀" => Singular.SkewNormal.truth
noncomputable section


private theorem large_depth {t s D B f g : ℝ} (hB : 0 ≤ B)
    (ht : √D ≤ t) (hd : 0 < D) (hs : |t - s| ≤ D)
    (hg : |g| ≤ B) (hl : |t * f - s * g| ≤ 2 * B * D) :
    |f - g| ≤ 6 * B * √D := by
  have hp := sqrt_pos.mpr hd
  have hj := mul_le_mul hs hg (abs_nonneg _) hd.le
  rw [← abs_mul] at hj
  apply le_of_mul_le_mul_left _ hp
  refine (mul_le_mul_of_nonneg_right ht (abs_nonneg _)).trans ?_
  rw [← abs_of_pos (hp.trans_le ht), ← abs_mul,
    show t * (f - g) = (t * f - s * g) - (t - s) * g by ring]
  refine ((abs_sub _ _).trans (add_le_add hl hj)).trans ?_
  nlinarith only [mul_nonneg hB hd.le, congrArg (fun x ↦ B * x) (Real.sq_sqrt hd.le)]

theorem quotient_holder {f g : ℝ → ℝ} {t s D B : ℝ}
    (hB : 0 ≤ B) (hd : 0 < D) (hs : |t - s| ≤ D)
    (hf : |f t| ≤ B) (hg : |g s| ≤ B)
    (hl : |t * f t - s * g s| ≤ 2 * B * D)
    (hc : |√D * f √D - √D * g √D| ≤ 2 * B * D)
    (hft : |f t - f 0| ≤ B * t) (hgs : |g s - g 0| ≤ B * s)
    (hfd : |f √D - f 0| ≤ B * √D) (hgd : |g √D - g 0| ≤ B * √D) :
    |f t - g s| ≤ 6 * B * √D := by
  rcases le_total (√D) t with ht|ht
  · exact large_depth hB ht hd hs hg hl
  rcases le_total (√D) s with hu|hu
  · rw [abs_sub_comm]
    exact large_depth hB hu hd ((abs_sub_comm s t).le.trans hs) hf
      ((abs_sub_comm _ _).le.trans hl)
  have h : |f √D - g √D| ≤ 2 * B * √D := by
    apply le_of_mul_le_mul_left _ (sqrt_pos.mpr hd)
    rw [show √D * |f √D - g √D| = |√D * f √D - √D * g √D| by
      rw [← mul_sub, abs_mul, abs_of_nonneg (sqrt_nonneg D)]]
    refine hc.trans_eq ?_
    nlinarith only [congrArg (fun x ↦ B * x) (Real.sq_sqrt hd.le)]
  have ht' := hft.trans (mul_le_mul_of_nonneg_left ht hB)
  have hu' := hgs.trans (mul_le_mul_of_nonneg_left hu hB)
  rw [abs_le] at h hfd hgd ht' hu' ⊢
  constructor <;> linarith only [h, hfd, hgd, ht', hu']

def base (q : V) : V := truth (nuisance q)
def line (q : V) (t : ℝ) := base q + t • axis

def slope (q : V) (x : ℝ) :=
  if q 3 = 0 then shapeScore (q 2) (SkewNormalInterior.z x (nuisance q))
  else (ell x q - ell x (base q)) / q 3

theorem line_self (q : V) : line q (q 3) = q := by
  ext i
  fin_cases i <;> simp [line, base, truth, nuisance, axis]

theorem line_three (q : V) (t : ℝ) : line q t 3 = t := by
  simp [line, base, truth, axis]

theorem nuis_line (q : V) (t : ℝ) : nuisance (line q t) = nuisance q := by
  ext i
  fin_cases i <;> simp [line, base, truth, nuisance, axis]

theorem base_line (q : V) (t : ℝ) : base (line q t) = base q := by
  simp [base, nuis_line]

theorem base_phys (r : V) : base (phys r) = truth (Singular.SkewNormal.toDirect (ctr r)) := by
  rw [base, nuisance_phys]

theorem slope_identity (q : V) (x : ℝ) : q 3 * slope q x = ell x q - ell x (base q) := by
  unfold slope
  split
  · rename_i h
    have hh := line_self q
    rw [h, line, zero_smul, add_zero] at hh
    rw [h, zero_mul, hh, sub_self]
  · rename_i h
    exact mul_div_cancel₀ _ h

theorem slope_zero (x : ℝ) : slope (truth p₀) x = Supp3STSymmetric.reciprocalScore x 0 1 := by
  simp [slope, truth, Singular.SkewNormal.truth, shapeScore, SkewNormalInterior.z, nuisance,
    Supp3STSymmetric.reciprocalScore]

theorem slope_measurable (q : V) : Measurable (slope q) := by
  change Measurable (fun x ↦ slope q x)
  by_cases h : q 3 = 0
  · simp only [slope, ite_eq_left h, shapeScore, SkewNormalInterior.z]
    have hp : Continuous UnivariateML.SkewLSGaussian.φ :=
      continuous_iff_continuousAt.mpr fun _ ↦
        (UnivariateML.SkewLSGaussian.phi_hasDerivAt _).continuousAt
    have hc : Continuous UnivariateML.SkewLSGaussian.Φ :=
      continuous_iff_continuousAt.mpr fun _ ↦
        (UnivariateML.SkewLSGaussian.cdf_hasDerivAt _).continuousAt
    fun_prop
  simp only [slope, ite_eq_right h]
  exact ((Twopiece3NormalDirect.ell_measurable _).sub
    (Twopiece3NormalDirect.ell_measurable _)).div_const _

theorem nuis_dist (q r : V) : dist (nuisance q) (nuisance r) ≤ dist q r := by
  rw [dist_eq_norm, dist_eq_norm, ← sq_le_sq₀ (norm_nonneg _) (norm_nonneg _),
    EuclideanSpace.real_norm_sq_eq, EuclideanSpace.real_norm_sq_eq]
  simp only [Fin.sum_univ_three, Fin.sum_univ_four, PiLp.sub_apply, nuisance]
  simp
  nlinarith [sq_nonneg (q 3 - r 3)]

theorem line_dist (q r : V) (t : ℝ) : dist (line q t) (line r t) ≤ dist q r := by
  rw [dist_eq_norm, dist_eq_norm, ← sq_le_sq₀ (norm_nonneg _) (norm_nonneg _),
    EuclideanSpace.real_norm_sq_eq, EuclideanSpace.real_norm_sq_eq]
  simp [Fin.sum_univ_four, line, base, truth, axis, nuisance]
  nlinarith [sq_nonneg (q 3 - r 3)]

theorem base_dist (q r : V) : dist (base q) (base r) ≤ dist q r := by
  simpa [line] using line_dist q r 0

theorem line_base_dist (q : V) {t : ℝ} (ht : 0 ≤ t) :
    dist (line q t) (base q) = t := by
  have hn : ‖axis‖ = 1 := by
    rw [← sq_eq_sq₀ (norm_nonneg _) zero_le_one, EuclideanSpace.real_norm_sq_eq]
    simp [Fin.sum_univ_four, axis]
  rw [dist_eq_norm, line, add_sub_cancel_left, norm_smul, hn, mul_one, Real.norm_of_nonneg ht]

end
end Asymptotics.SkewTSym
end
