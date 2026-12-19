module

public import Asymptotics.Families.SkewTSymChart

set_option linter.style.header false

/-! # Symmetric skew-t score and radial bound

The zero-df-perturbation line is an ordinary centered skew-normal
likelihood. The difference from that line costs at most a polynomial
times the reciprocal degrees of freedom.

## Deviations

Standard normal truth. No differentiability of the inverse cubic chart
at zero is assumed.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal
namespace Asymptotics.SkewTSym
open Twopiece3NormalDirect (V N domain ell)
open Supp3STSymmetric (directPoint centeredEll efficientScore information scoreMoments)
open Singular.SkewNormal (truth direct_truth_mem truth_mem)
noncomputable section


theorem law_truth : SkewNormalInterior.law truth = gaussianReal 0 1 := by
  rw [SkewNormalInterior.law, gaussianReal_of_var_ne_zero _ one_ne_zero]
  simp_rw [Singular.SkewNormal.directDensity_truth]
  rfl

def adjust : V →L[ℝ] N × ℝ :=
  (show V →ₗ[ℝ] N × ℝ from
    { toFun := fun r ↦ (WithLp.toLp 2 ![r 0, r 1 - r 3, r 2], r 3)
      map_add' := by
        intro r s
        apply Prod.ext
        · ext i
          fin_cases i <;> simp
          ring
        simp
      map_smul' := by
        intro a r
        apply Prod.ext
        · ext i
          fin_cases i <;> simp
          ring
        simp }).toContinuousLinearMap

theorem adjust_eq (r : V) : (truth, (0 : ℝ)) + adjust r = (ctr r, r 3) := by
  change (truth + WithLp.toLp 2 ![r 0, r 1 - r 3, r 2], 0 + r 3) = _
  apply Prod.ext
  · ext i
    fin_cases i <;> simp [truth, ctr]
    ring
  simp

theorem obj_derivative (x : ℝ) :
    HasFDerivAt (obj x) (innerSL ℝ (efficientScore x)) 0 := by
  have h := (adjust.hasFDerivAt (x := 0)).const_add (truth, (0 : ℝ))
  rw [show (fun r ↦ (truth, (0 : ℝ)) + adjust r) = fun r ↦ (ctr r, r 3) from
    funext adjust_eq] at h
  have h₁ : (ctr 0, (0 : V) 3) = (Singular.SkewNormal.truthAt 0 1, 0) := by
    rw [ctr_zero, Singular.SkewNormal.truthAt_standard]
    rfl
  have hd := Supp3STSymmetric.centered_derivative x (m := 0) (s := 1) one_pos
  rw [← h₁] at hd
  apply (hd.comp 0 h).congr_fderiv
  ext r
  simp [efficientScore, Singular.SkewNormal.symmetryScore, Singular.SkewNormal.H3,
    Supp3STSymmetric.reciprocalScore, adjust, PiLp.inner_apply, Fin.sum_univ_four,
    Fin.sum_univ_three]
  ring

theorem ctr_bound (r : V) : ‖ctr r - truth‖ ≤ ‖adjust‖ * ‖r‖ := by
  have he : ctr r - truth = (adjust r).1 := by
    have h := congrArg Prod.fst (adjust_eq r)
    rw [Prod.fst_add] at h
    exact sub_eq_iff_eq_add'.mpr h.symm
  rw [he]
  exact (norm_fst_le _).trans (adjust.le_opNorm r)

theorem coord_bound (r : V) : |r 3| ≤ ‖r‖ := by
  simpa [Real.norm_eq_abs] using PiLp.norm_apply_le r 3

open Supp3STDirectLip (localRadius localBound radius_pos local_box local_feasible)

def projected (r : V) := directPoint (ctr r) 0

theorem projected_continuous : ContinuousAt projected 0 := by
  have he : projected = fun r ↦ phys r - r 3 • Supp3STDirectLip.axis := by
    funext r
    simp [phys, projected, directPoint]
  rw [he]
  exact phys_continuousAt_zero.sub
    ((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 3).continuousAt.smul continuousAt_const)

theorem projected_zero : projected 0 = Twopiece3NormalDirect.truth truth := by
  rw [← phys_zero, phys, PiLp.zero_apply]
  rfl

theorem projected_distance (r : V) : ‖phys r - projected r‖ = |r 3| := by
  have he : phys r - projected r = r 3 • Supp3STDirectLip.axis := by
    simp [phys, projected, directPoint]
  have hn : ‖Supp3STDirectLip.axis‖ = 1 := by
    rw [← sq_eq_sq₀ (norm_nonneg _) (by norm_num : (0 : ℝ) ≤ 1)]
    rw [EuclideanSpace.real_norm_sq_eq, Fin.sum_univ_four]
    norm_num [Supp3STDirectLip.axis]
  rw [he, norm_smul, hn, mul_one, Real.norm_eq_abs]

end
end Asymptotics.SkewTSym
end
