import Asymptotics.Intrinsic.SquareModulus
import Asymptotics.Intrinsic.PowerFeature
import Asymptotics.Families.Ged

/-! # Two-point control for the GED location chart

## Deviations
Fixed kernel width and exponent. The radial estimate follows by taking one displacement to be zero.
-/
open Real MeasureTheory
namespace Asymptotics.Ged
open Intrinsic

private theorem location_pair {w a r : ℝ} (hw : 0 < w)
    (ha : 1 / 2 < a) (ha' : a ≤ 1) (hr : 0 < r) (m : ℝ) :
    ∃ B : ℝ → ℝ, MemLp B 2 volume ∧ ∀ᵐ x ∂volume, ∀ u v : ℝ, ‖u‖ ≤ r → ‖v‖ ≤ r →
      (2 * (√(density (m+u,w,a) x) - √(density (m+v,w,a) x)))^2 ≤
        B x ^ 2 * (‖u‖ + ‖v‖) * ‖u-v‖ := by
  let K := exp (-log (2*w*Gamma (1+1/a))/2)
  let b := (2*w^a)⁻¹
  have hb : 0 < b := by unfold b; positivity
  have he (t x : ℝ) : √(density (t,w,a) x) = gedRoot K b a (x-t) := by
    unfold gedRoot K b density logDensity
    dsimp only
    rw [div_rpow (abs_nonneg _) hw.le,← exp_add]
    apply (sqrt_eq_iff_eq_sq (exp_pos _).le (exp_pos _).le).mpr
    rw [sq,← exp_add]
    congr 1
    ring
  obtain ⟨W,hW,h⟩ := gedRoot_pair hr hb K ha ha'
  let B := fun x ↦ √((W (x-m))^2)
  have hi : Integrable (fun x ↦ W (x-m)^2) volume := hW.comp_sub_right m
  have hB : MemLp B 2 volume := by
    have hm : AEStronglyMeasurable B volume :=
      Real.continuous_sqrt.comp_aestronglyMeasurable hi.aestronglyMeasurable
    apply (memLp_two_iff_integrable_sq hm).mpr
    simpa only [B,Real.sq_sqrt (sq_nonneg _)] using hi
  refine ⟨B,hB,?_⟩
  filter_upwards [volume.ae_ne m] with x hx
  intro u v hu hv
  rw [he,he,← sub_sub,← sub_sub]
  simp only [Real.norm_eq_abs,B,Real.sq_sqrt (sq_nonneg _)] at hu hv ⊢
  exact h _ (sub_ne_zero.mpr hx) u v hu hv

theorem location_square_modulus {w a : ℝ} (hw : 0 < w)
    (ha : 1 / 2 < a) (ha' : a ≤ 1) (m : ℝ) :
    SquareModulus volume (fun h : ℝ ↦ density (m+h,w,a)) := by
  obtain ⟨B,hB,h⟩ := location_pair hw ha ha' one_pos m
  exact ⟨1,B,one_pos,hB,h⟩

theorem location_root_envelope {w a r : ℝ} (hw : 0 < w)
    (ha : 1 / 2 < a) (ha' : a ≤ 1) (hr : 0 < r) (m : ℝ) :
    ∃ W : ℝ → ℝ, Integrable W volume ∧
      ∀ h : ℝ, ‖h‖ ≤ r → ∀ᵐ x ∂volume,
        (2 * (√(density (m+h,w,a) x) - √(density (m,w,a) x)))^2 ≤ W x * ‖h‖^2 := by
  obtain ⟨B,hB,h⟩ := location_pair hw ha ha' hr m
  refine ⟨_,hB.integrable_sq,fun t ht ↦ ?_⟩
  filter_upwards [h] with x hx
  simpa [mul_assoc,← sq] using hx t 0 ht (by simpa using hr.le)

#print axioms power_secant
#print axioms cusp_secant
#print axioms edge_secant
#print axioms anchor_integrable
#print axioms PowerEnvelope.threshold
#print axioms cusp_envelope_iff
#print axioms edge_envelope_iff
#print axioms gedRoot_envelope
#print axioms location_root_envelope
#print axioms power_pair
#print axioms gedRoot_pair
#print axioms location_square_modulus
end Asymptotics.Ged
