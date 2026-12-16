module

public import Asymptotics.Families.BroadScore
public import Asymptotics.Families.BroadBasic
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

/-! # Centering the broad shape score by differentiation

The integral of the unnormalized broad kernel is the reciprocal of its
peak density. Differentiating its negative logarithm identifies the
normalizer derivative as the negative mean of the raw shape score.

## Deviations

A locally integrable envelope for the differentiated kernel is assumed
uniformly on the indicated positive shape interval.
-/

public section

open Filter MeasureTheory Set Real Topology
namespace Asymptotics.ThinEdge

private theorem inv_mass_of_density {L φ : ℝ → ℝ} {c : ℝ} (hc : 0 < c)
    (hm : (∫ x in Ioi (0 : ℝ), exp (-L x)) = 1)
    (hd : ∀ x, halfDensity L c x = c * exp (-φ x)) :
    (∫ x in Ioi (0 : ℝ), exp (-φ x)) = c⁻¹ := by
  have h := half_integral hc hm
  simp_rw [hd] at h
  rw [integral_const_mul] at h
  exact mul_left_cancel₀ hc.ne' (h.trans (mul_inv_cancel₀ hc.ne').symm)

theorem power_inv_mass {v : ℝ} (hv : 0 < v) :
    (∫ x in Ioi (0 : ℝ), exp (-powPhi v x)) = (powerScale v)⁻¹ :=
  inv_mass_of_density (L := power (powerScale v) v) (powerScale_pos hv)
    (power_mass hv) (power_density (powerScale_pos hv) v)

theorem student_inv_mass {v : ℝ} (hv : 0 < v) :
    (∫ x in Ioi (0 : ℝ), exp (-stuPhi v x)) = (studentScale v)⁻¹ :=
  inv_mass_of_density (L := student (studentScale v) v) (studentScale_pos hv)
    (student_mass hv) (student_density (studentScale_pos hv) v)

theorem center_deriv {v : ℝ} {φ g : ℝ → ℝ → ℝ} {L : ℝ → ℝ} {C : ℝ → ℝ}
    (hv : 0 < v) (hc : ∀ u, 0 < u → 0 < C u)
    (hd : ∀ x, halfDensity L (C v) x = C v * exp (-φ v x)) (hcont : Continuous (φ v))
    (hm : ∀ u, 0 < u → (∫ x in Ioi (0 : ℝ), exp (-φ u x)) = (C u)⁻¹)
    (hmc : ∀ u, 0 < u → Measurable (φ u)) (hmg : Measurable (g v))
    (hg : ∀ u, 0 < u → ∀ x, 0 < x → HasDerivAt (fun w ↦ -φ w x) (g u x) u)
    (henv : ∃ H : ℝ → ℝ, IntegrableOn H (Ioi 0) ∧
      ∀ u ∈ Icc (v / 2) (2 * v), ∀ x, 0 < x → |exp (-φ u x) * g u x| ≤ H x) :
    HasDerivAt (fun w ↦ log (C w)) (-(∫ x, g v x ∂halfLaw L (C v))) v := by
  obtain ⟨H, hi, hb⟩ := henv
  let F (u x : ℝ) := exp (-φ u x)
  let D (u x : ℝ) := F u x * g u x
  have hK : Icc (v / 2) (2 * v) ∈ 𝓝 v := Icc_mem_nhds (by linarith) (by linarith)
  have hp := hc v hv
  have hF (u : ℝ) (hu : 0 < u) : Measurable (F u) := (hmc u hu).neg.exp
  have hint : IntegrableOn (F v) (Ioi 0) :=
    Integrable.of_integral_ne_zero ((hm v hv).trans_ne (inv_ne_zero hp.ne'))
  obtain ⟨_, hder⟩ := hasDerivAt_integral_of_dominated_loc_of_deriv_le
    (F := F) (F' := D) hK
    ((lt_mem_nhds hv).mono fun u hu ↦ (hF u hu).aestronglyMeasurable) hint
    (((hF v hv).mul hmg).aestronglyMeasurable)
    ((ae_restrict_mem measurableSet_Ioi).mono fun x hx u hu ↦ by
      rw [Real.norm_eq_abs]
      exact hb u hu x hx) hi
    ((ae_restrict_mem measurableSet_Ioi).mono fun x hx u hu ↦
      (hg u ((half_pos hv).trans_le hu.1) x hx).exp)
  have he : (fun w ↦ (C w)⁻¹) =ᶠ[𝓝 v] fun w ↦ ∫ x in Ioi (0 : ℝ), F w x :=
    (lt_mem_nhds hv).mono fun u hu ↦ (hm u hu).symm
  have hlog := ((hder.congr_of_eventuallyEq he).log (inv_ne_zero hp.ne')).neg
  rw [show -(fun w ↦ log ((C w)⁻¹)) = (fun w ↦ log (C w)) by funext w; simp] at hlog
  apply hlog.congr_deriv
  have hD : Continuous (halfDensity L (C v)) := by
    rw [funext hd]
    exact continuous_const.mul (continuous_exp.comp hcont.neg)
  rw [halfLaw, integral_withDensity_eq_integral_toReal_smul hD.measurable.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp only [hd, ENNReal.toReal_ofReal (mul_pos hp (exp_pos _)).le, smul_eq_mul, mul_assoc]
  rw [integral_const_mul, div_inv_eq_mul, mul_comm]

end Asymptotics.ThinEdge
