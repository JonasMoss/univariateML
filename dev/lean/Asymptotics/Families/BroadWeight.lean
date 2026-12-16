module

public import Asymptotics.Families.BroadInformation

set_option linter.style.header false

/-! # Sampling moments from a common weighted density bound

Evaluate the envelope for nearby unnormalized densities at the reference
scale and shape. This gives an integrable squared weight for the
sampling law, and hence a first moment when the weight is at least one.

## Deviations

The density identity and the envelope are inputs. Clipping at zero
extends the weight to the real line without changing the sampling moments.
-/

public section

open Set Filter Topology Real MeasureTheory

namespace Asymptotics.ThinEdge

variable {L W : ℝ → ℝ} {φ : ℝ → ℝ → ℝ} {v c : ℝ}

theorem integrable_weight_sq (hc : 0 < c) (hL : Continuous L)
    (hd : ∀ x, halfDensity L c x = c * exp (-φ v x)) (hm : Measurable W)
    (hb : ∃ B : ℝ → ℝ, IntegrableOn B (Ioi 0) ∧
      ∀ᶠ q in 𝓝 (jointPoint v).truth, ∀ x : ℝ, 0 < x →
        exp (-φ (q 1) (x / exp (q 0))) * (W x) ^ 2 ≤ B x) :
    Integrable (fun x ↦ (W (max x 0)) ^ 2) (halfLaw L c) := by
  have hf : Measurable (halfDensity L c) := by
    unfold halfDensity
    fun_prop
  rw [halfLaw, integrable_withDensity_iff_integrable_smul' hf.ennreal_ofReal
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  obtain ⟨B, hi, h⟩ := hb
  apply (hi.const_mul c).mono' (by fun_prop)
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with x hx
  have hbound := h.self_of_nhds x hx
  change exp (-φ v (x / exp 0)) * (W x) ^ 2 ≤ B x at hbound
  rw [exp_zero, div_one] at hbound
  rw [smul_eq_mul, max_eq_left (le_of_lt hx), hd, ENNReal.toReal_ofReal (by positivity),
    Real.norm_eq_abs, abs_of_nonneg (by positivity), mul_assoc]
  exact mul_le_mul_of_nonneg_left hbound hc.le

theorem integrable_weight (hc : 0 < c) (hL : Continuous L)
    (hd : ∀ x, halfDensity L c x = c * exp (-φ v x)) (hm : Measurable W)
    (hw : ∀ x, 0 ≤ x → 1 ≤ W x)
    (hb : ∃ B : ℝ → ℝ, IntegrableOn B (Ioi 0) ∧
      ∀ᶠ q in 𝓝 (jointPoint v).truth, ∀ x : ℝ, 0 < x →
        exp (-φ (q 1) (x / exp (q 0))) * (W x) ^ 2 ≤ B x) :
    Integrable (fun x ↦ W (max x 0)) (halfLaw L c) := by
  apply (integrable_weight_sq hc hL hd hm hb).mono'
    (hm.comp (measurable_id.max measurable_const)).aestronglyMeasurable
  filter_upwards with x
  have h := hw _ (le_max_right x 0)
  rw [Function.comp_apply, id_eq, Real.norm_eq_abs,
    abs_of_nonneg (zero_le_one.trans h), sq]
  exact le_mul_of_one_le_right (zero_le_one.trans h) h

end Asymptotics.ThinEdge
end
