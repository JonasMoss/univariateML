import Asymptotics.Intrinsic.PowerFeature
import Asymptotics.Families.Ged

/-! # Power features in the GED location chart

## Deviations
Fixed kernel width and exponent. Only the doubled-root envelope is tested.
The density formula extends to positive shapes below the free-fit bound.
-/
open Real MeasureTheory
namespace Asymptotics.Ged
open Intrinsic

theorem location_root_envelope {w a r : ℝ} (hw : 0 < w)
    (ha : 1/2 < a) (ha' : a ≤ 1) (hr : 0 < r) (m : ℝ) :
    ∃ W : ℝ → ℝ, Integrable W volume ∧
      ∀ h : ℝ, ‖h‖ ≤ r → ∀ᵐ x ∂volume,
        (2 * (√(density (m+h,w,a) x) - √(density (m,w,a) x)))^2 ≤ W x * ‖h‖^2 := by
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
  obtain ⟨W,hW,h⟩ := gedRoot_envelope hr hb K ha ha'
  refine ⟨_,hW.comp_sub_right m,fun t ht ↦ ?_⟩
  filter_upwards [volume.ae_ne m] with x hx
  rw [he,he,← sub_sub,Real.norm_eq_abs,sq_abs]
  exact h t ht _ (sub_ne_zero.mpr hx)

#print axioms power_secant
#print axioms cusp_secant
#print axioms edge_secant
#print axioms anchor_integrable
#print axioms PowerEnvelope.threshold
#print axioms cusp_envelope_iff
#print axioms edge_envelope_iff
#print axioms gedRoot_envelope
#print axioms location_root_envelope
end Asymptotics.Ged
