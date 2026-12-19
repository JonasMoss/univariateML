module

public import Asymptotics.Families.SkewTSymMeanChart
public import Asymptotics.Families.SkewTSymQuotient

set_option linter.style.header false

/-! # Separating the two empirical remainders at symmetry

Apply the skew-normal shell theorem in centered coordinates. The
additional term is exactly the reciprocal shape times an increment
of a process indexed by the original physical parameters.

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

theorem residual_split {r : V} (hr : r ∈ space) (x : ℝ) :
    shellResidual obj efficientScore 0 r x =
      shellResidual logDensity score truth (ctr r - truth) x +
        r 3 * (slope (phys r) x - slope (phys 0) x) := by
  have h := slope_identity (phys r) x
  rw [phys_last, base_phys] at h
  have hc := Supp3STSymmetric.centerLine_eq hr.1 x
  rw [Supp3STSymmetric.centeredEll, Supp3STSymmetric.directPoint_zero] at hc
  have he : obj x r = logDensity x (ctr r) + r 3 * slope (phys r) x := by
    unfold obj
    rw [h, hc]
    ring
  have hz : obj x 0 = logDensity x truth := by
    simpa [obj, phys, ctr_zero, Supp3STSymmetric.centeredEll] using
      Supp3STSymmetric.centerLine_eq zero_mem.1 x
  rw [shellResidual, zero_add, he, hz, shellResidual, add_sub_cancel,
    phys_zero, slope_zero]
  simp [efficientScore, score, Singular.SkewNormal.symmetryScore, Singular.SkewNormal.H3,
    Supp3STSymmetric.reciprocalScore, truth, ctr, PiLp.inner_apply, Fin.sum_univ_four,
    Fin.sum_univ_three]
  ring

theorem sn_integrable {h : N} (hh : ‖h‖ ≤ shellLikelihood.radius) :
    Integrable (shellResidual logDensity score truth h) G₀ := by
  let ρ := shellLikelihood.radius
  have hρ : 0 < ρ := shellLikelihood.radius_pos
  let u : Metric.closedBall (0 : N) 1 := ⟨ρ⁻¹ • h, by
    rw [Metric.mem_closedBall, dist_zero_right, norm_smul, Real.norm_of_nonneg (by positivity),
      ← div_eq_inv_mul, div_le_one hρ]
    exact hh⟩
  have hu : ρ • (u : N) = h := smul_inv_smul₀ hρ.ne' h
  have hi : Integrable (shellClass logDensity score truth ρ u) G₀ :=
    (shellLikelihood.lp_shell ρ hρ le_rfl u).integrable (by norm_num)
  have he : (fun x ↦ shellClass logDensity score truth ρ u x * ρ) =
      shellResidual logDensity score truth h := by
    funext x
    rw [shellClass, hu, div_mul_cancel₀ _ hρ.ne']
  exact he ▸ hi.mul_const ρ

omit [IsProbabilityMeasure P] in
theorem process_split (s : IIDSample P G₀) {r : V} (hr : r ∈ space)
    (hc : ‖ctr r - truth‖ ≤ shellLikelihood.radius)
    (hi : Integrable (slope (phys r)) G₀) (hz : Integrable (slope (phys 0)) G₀)
    (n : ℕ) (ω : Ω) :
    empiricalProcess s (shellResidual obj efficientScore 0) n r ω =
    empiricalProcess s (shellResidual logDensity score truth) n (ctr r - truth) ω +
      r 3 * (empiricalProcess s slope n (phys r) ω - empiricalProcess s slope n (phys 0) ω) := by
  have he := integral_add (sn_integrable hc) ((hi.sub hz).const_mul (r 3))
  simp only [Pi.sub_apply] at he
  rw [integral_const_mul, integral_sub hi hz] at he
  simp only [empiricalProcess, normalizedScore, smul_eq_mul, residual_split hr, he,
    ← mul_sub, ← Finset.sum_sub_distrib]
  simp only [mul_comm (r 3) ((√(n : ℝ))⁻¹ * _), mul_assoc, ← mul_add,
    Finset.sum_mul, ← Finset.sum_add_distrib]
  congr 1
  apply Finset.sum_congr rfl
  intro i _
  ring

theorem scaled_error {r : V} {s a b ε : ℝ} (hs : 0 ≤ s) (he : 0 < ε)
    (ha : s * |a| ≤ ε / (2 * (1 + ‖adjust‖ ^ 2)) * (1 + ‖s • (ctr r - truth)‖ ^ 2))
    (hb : |b| < ε / 2) :
    s * |a + r 3 * b| ≤ ε * (1 + ‖s • r‖ ^ 2) := by
  rw [norm_smul, Real.norm_of_nonneg hs] at ha ⊢
  have h₁ : s * |a| ≤ ε / 2 * (1 + (s * ‖r‖) ^ 2) := by
    have huu := pow_le_pow_left₀ (mul_nonneg hs (norm_nonneg _))
      (mul_le_mul_of_nonneg_left (ctr_bound r) hs) 2
    refine ha.trans ?_
    rw [div_mul_eq_mul_div, div_le_iff₀ (by positivity)]
    nlinarith only [mul_le_mul_of_nonneg_left huu he.le, mul_nonneg he.le (sq_nonneg ‖adjust‖),
      mul_nonneg he.le (sq_nonneg (s * ‖r‖))]
  have h₂ : s * |r 3 * b| ≤ ε / 2 * (1 + (s * ‖r‖) ^ 2) := by
    rw [abs_mul]
    refine (mul_le_mul_of_nonneg_left (mul_le_mul (coord_bound r) hb.le
      (abs_nonneg _) (norm_nonneg _)) hs).trans ?_
    have hx : s * ‖r‖ ≤ 1 + (s * ‖r‖) ^ 2 := by nlinarith [sq_nonneg (s * ‖r‖ - 1)]
    linarith only [mul_le_mul_of_nonneg_left hx he.le]
  refine (mul_le_mul_of_nonneg_left (abs_add_le _ _) hs).trans ?_
  linarith only [h₁, h₂]

end
end Asymptotics.SkewTSym
end
