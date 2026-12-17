module

public import Asymptotics.Families.SkewTHalfPenalty
import Mathlib.Analysis.Calculus.ContDiff.RCLike

set_option linter.style.header false

/-! # Compact Lipschitz bound for the skew-t selection loss

The ordinary Student CDF uses inverse degrees of freedom s/(1+s).
Its smooth extension across zero gives joint differentiability up
to the Gaussian face. Compactness gives a common Lipschitz constant.

## Deviations

The bound is uniform for bounded numerator and standardized residual.
Large positive observations require a separate tail estimate.
-/

@[expose] public section

open Real Set
namespace Asymptotics.SkewTHalfCompactLip

open SkewTHalfPenalty (loss)
open SkewStudentNormalCDF (ordinaryCDFExt ordinaryCDFExt_contDiff cdfInv_eq kernelDomain)
open SkewStudentCDF (cdfInv_pos)

private noncomputable def arg (p : ℝ × ℝ × ℝ) : ℝ :=
  p.2.1 / sqrt (1 + p.1 * p.2.2^2)

private theorem smooth {K : Set (ℝ × ℝ × ℝ)} (hK : ∀ p ∈ K, 0 ≤ p.1) :
    ContDiffOn ℝ 1 (fun p ↦ loss p.1 (arg p)) K := by
  let f (p : ℝ × ℝ × ℝ) := (p.1 / (1 + p.1), arg p)
  have hf : ContDiffOn ℝ 1 f K := by
    apply ContDiffOn.prodMk
    · refine ContDiffOn.div (by fun_prop) (by fun_prop) ?_
      exact fun p hp ↦ (show 0 < 1 + p.1 by positivity [hK p hp]).ne'
    · unfold arg
      have hd (p) (hp : p ∈ K) : 0 < 1 + p.1 * p.2.2^2 := by positivity [hK p hp]
      refine ContDiffOn.div (by fun_prop) (ContDiffOn.sqrt (by fun_prop) ?_) ?_
      · exact fun p hp ↦ (hd p hp).ne'
      · exact fun p hp ↦ (sqrt_pos.mpr (hd p hp)).ne'
  have hm : MapsTo f K kernelDomain := by
    intro p hp
    have h : 0 ≤ (f p).1 := div_nonneg (hK p hp) (by positivity [hK p hp])
    exact ⟨lt_of_lt_of_le (by norm_num) h,
      lt_of_lt_of_le (by norm_num) (mul_nonneg h (sq_nonneg _))⟩
  have he (p) (hp : p ∈ K) :
      ordinaryCDFExt (f p).1 (f p).2 = SkewStudentCDF.cdfInv p.1 (arg p) :=
    (cdfInv_eq (hK p hp) _).symm
  have hc : ContDiffOn ℝ 1 (fun p ↦ SkewStudentCDF.cdfInv p.1 (arg p)) K :=
    (ordinaryCDFExt_contDiff.comp hf hm).congr (fun p hp ↦ (he p hp).symm)
  exact (hc.log (fun p hp ↦ (cdfInv_pos (hK p hp) _).ne')).neg

theorem compact (B : ℝ) :
    ∃ C > (0 : ℝ), ∀ s ∈ Icc (0 : ℝ) 1, ∀ t ∈ Icc (0 : ℝ) 1,
      ∀ v w : ℝ, |v| ≤ B → |w| ≤ B →
        |loss s (v / sqrt (1 + s*w^2)) - loss t (v / sqrt (1 + t*w^2))| ≤ C * |s-t| := by
  let K := Icc (0 : ℝ) 1 ×ˢ Icc (-B) B ×ˢ Icc (-B) B
  have hc : Convex ℝ K := (convex_Icc _ _).prod ((convex_Icc _ _).prod (convex_Icc _ _))
  have hk : IsCompact K := isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc)
  obtain ⟨C, hC⟩ := (smooth (K := K) (fun _ h ↦ h.1.1)).exists_lipschitzOnWith
    one_ne_zero hc hk
  refine ⟨(C : ℝ) + 1, by positivity, ?_⟩
  intro s hs t ht v w hv hw
  have h : (v, w) ∈ Icc (-B) B ×ˢ Icc (-B) B := ⟨abs_le.mp hv, abs_le.mp hw⟩
  have hst := hC.dist_le_mul (s, v, w) ⟨hs, h⟩ (t, v, w) ⟨ht, h⟩
  rw [Real.dist_eq, Prod.dist_eq, dist_self, max_eq_left dist_nonneg, Real.dist_eq] at hst
  exact hst.trans (mul_le_mul_of_nonneg_right (le_add_of_nonneg_right zero_le_one) (abs_nonneg _))

#print axioms compact

end Asymptotics.SkewTHalfCompactLip
end
