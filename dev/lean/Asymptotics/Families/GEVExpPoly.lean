module

public import Asymptotics.Families.GEVRegularWeights
import Mathlib.LinearAlgebra.Span.Defs

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory Real
open scoped ENNReal

namespace Asymptotics.GEVRegular

/-- Exponential polynomials whose tilt rates are bounded below. Products
add their lower bounds, so the polynomial-edge proof never asks for
higher than the available inverse-gap moments. -/
@[expose] def expPoly (r : ℝ) : Submodule ℝ (ℝ → ℝ) :=
  Submodule.span ℝ {f | ∃ j : ℕ, ∃ t : ℝ, r≤t ∧ f=(fun z ↦ z^j*exp (-(t*z)))}

theorem expPoly_monomial (j : ℕ) {r t : ℝ} (h : r≤t) :
    (fun z : ℝ ↦ z^j*exp (-(t*z)))∈expPoly r :=
  Submodule.subset_span ⟨j,t,h,rfl⟩

theorem expPoly_mono {r s : ℝ} (h : r≤s) : expPoly s≤expPoly r := by
  apply Submodule.span_mono
  rintro _ ⟨j,t,ht,rfl⟩
  exact ⟨j,t,h.trans ht,rfl⟩

theorem expPoly_const (a : ℝ) {r : ℝ} (hr : r≤0) :
    (fun _ : ℝ ↦ a)∈expPoly r := by
  have h := (expPoly r).smul_mem a (expPoly_monomial 0 hr)
  convert h using 1
  funext z
  simp [Pi.smul_apply,smul_eq_mul]

theorem expPoly_id {r : ℝ} (hr : r≤0) : (fun z : ℝ ↦ z)∈expPoly r := by
  simpa using expPoly_monomial 1 hr

theorem expPoly_exp {r t : ℝ} (h : r≤t) :
    (fun z : ℝ ↦ exp (-(t*z)))∈expPoly r := by
  simpa using expPoly_monomial 0 h

theorem expPoly_mul {r s : ℝ} {f g : ℝ→ℝ}
    (hf : f∈expPoly r) (hg : g∈expPoly s) : (fun z ↦ f z*g z)∈expPoly (r+s) := by
  unfold expPoly at hf hg
  induction hf, hg using Submodule.span_induction₂ with
  | mem_mem f g hf hg =>
      obtain ⟨j,t,ht,rfl⟩ := hf
      obtain ⟨k,u,hu,rfl⟩ := hg
      have h := expPoly_monomial (j+k) (add_le_add ht hu)
      convert h using 1
      funext z
      rw [pow_add,show -((t+u)*z)=-(t*z)+ -(u*z) by ring,exp_add]
      ring
  | zero_left g hg =>
      convert (expPoly (r+s)).zero_mem using 1
      funext z; simp
  | zero_right f hf =>
      convert (expPoly (r+s)).zero_mem using 1
      funext z; simp
  | add_left f₁ f₂ g hf₁ hf₂ hg h₁ h₂ =>
      convert (expPoly (r+s)).add_mem h₁ h₂ using 1
      funext z; simp [Pi.add_apply,add_mul]
  | add_right f g₁ g₂ hf hg₁ hg₂ h₁ h₂ =>
      convert (expPoly (r+s)).add_mem h₁ h₂ using 1
      funext z; simp [Pi.add_apply,mul_add]
  | smul_left a f g hf hg h =>
      convert (expPoly (r+s)).smul_mem a h using 1
      funext z; simp [Pi.smul_apply,smul_eq_mul,mul_assoc]
  | smul_right a f g hf hg h =>
      convert (expPoly (r+s)).smul_mem a h using 1
      funext z; simp [Pi.smul_apply,smul_eq_mul,mul_left_comm]

theorem expPoly_continuous {r : ℝ} {f : ℝ→ℝ} (hf : f∈expPoly r) :
    Continuous f := by
  unfold expPoly at hf
  induction hf using Submodule.span_induction with
  | mem f hf =>
      obtain ⟨j,t,ht,rfl⟩ := hf
      fun_prop
  | zero => exact continuous_const
  | add f g hf hg h₁ h₂ => exact h₁.add h₂
  | smul a f hf h => exact h.const_smul a

theorem expPoly_integrable {r : ℝ} (hr : -1<r) {f : ℝ→ℝ} (hf : f∈expPoly r) :
    Integrable f Frechet.standardLaw := by
  unfold expPoly at hf
  induction hf using Submodule.span_induction with
  | mem f hf =>
      obtain ⟨j,t,ht,rfl⟩ := hf
      apply (standard_weight_integrable (hr.trans_le ht) j).mono' (by fun_prop)
      exact ae_of_all _ fun z ↦ by simp [Real.norm_eq_abs,abs_mul,abs_pow,abs_of_pos (exp_pos _)]
  | zero => exact integrable_zero _ _ _
  | add f g hf hg h₁ h₂ => exact h₁.add h₂
  | smul a f hf h => exact h.const_mul a

theorem expPoly_weighted_integrable {r : ℝ} (hr : -1<r) {f : ℝ→ℝ}
    (hf : f∈expPoly r) :
    Integrable (fun z ↦ LocScale.baseDensity Gumbel.loss z*f z) := by
  have hi := expPoly_integrable hr hf
  let d := LocScale.baseDensity Gumbel.loss
  have hm : Measurable (fun z ↦ ENNReal.ofReal (d z)) := by
    unfold d LocScale.baseDensity Gumbel.loss
    fun_prop
  rw [Frechet.standardLaw,integrable_withDensity_iff_integrable_smul' hm
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hi
  have hd0 (z : ℝ) : 0≤d z := (exp_pos _).le
  simpa only [ENNReal.toReal_ofReal (hd0 _),smul_eq_mul] using hi

end Asymptotics.GEVRegular
end
