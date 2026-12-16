module

public import Asymptotics.Families.FrechetMajorant
public import Asymptotics.Families.FrechetMajorantDerivatives
import Mathlib.MeasureTheory.Function.L1Space.Integrable

set_option linter.style.header false

/-!
# Fréchet tail and threshold moments

## Deviations

Integrability is pointwise in the positive shape and scale.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.Frechet

/-- Arbitrary inverse-gap moments and log moments under the standardized law. -/
theorem standard_weight_integrable (j : ℕ) {r : ℝ} (hr : 0 ≤ r) :
    Integrable (fun z : ℝ ↦ |z|^j * Real.exp (-(r*z))) standardLaw := by
  let d := LocScale.baseDensity Gumbel.loss
  have hm : Measurable (fun z ↦ ENNReal.ofReal (d z)) := by
    unfold d LocScale.baseDensity Gumbel.loss
    fun_prop
  rw [standardLaw,integrable_withDensity_iff_integrable_smul' hm
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  refine (Gumbel.integrable_weight j hr).congr ?_
  apply ae_of_all
  intro z
  change |z|^j * d z * Real.exp (-(r*z)) =
    (ENNReal.ofReal (d z)).toReal • (|z|^j * Real.exp (-(r*z)))
  rw [ENNReal.toReal_ofReal (show 0 ≤ d z from (Real.exp_pos _).le),smul_eq_mul]
  ring

/-- Mixed log and negative-power moments in physical space. -/
theorem reported_weight_integrable {k μ s : ℝ} (hk : 0 < k) (hs : 0 < s)
    (j : ℕ) {r : ℝ} (hr : 0 ≤ r) :
    Integrable (fun x ↦ |standardize k μ s x|^j *
      Real.exp (-(r*standardize k μ s x))) (reportedLaw k μ s) := by
  have h := standard_weight_integrable j hr
  rw [← standardize_map_reportedLaw (μ:=μ) hk hs] at h
  exact (integrable_map_measure (by fun_prop : AEStronglyMeasurable
    (fun z : ℝ ↦ |z|^j*Real.exp (-(r*z))) ((reportedLaw k μ s).map (standardize k μ s)))
    (measurable_standardize k μ s).aemeasurable).mp h

/-- Every inverse power of the cutoff used by the majorant is integrable,
even jointly with any integer power of the standardized log gap. -/
theorem cutoff_inverse_weight_integrable {p : Param} (hp : p ∈ positiveDomain)
    (j m : ℕ) :
    Integrable (fun x ↦ |standardize p.1 p.2.1 p.2.2 x|^j * (cutoff p x)⁻¹^m) (law p) := by
  have hk : 0 < p.1 := hp.1
  have hs : 0 < p.2.2 := hp.2
  let W := fun x ↦ |standardize p.1 p.2.1 p.2.2 x|^j
  let r : ℝ := (m:ℝ)/p.1
  let C := (2/p.2.2)^m
  let D := (4/p.2.2)^m
  have hi : Integrable (fun x ↦ W x*Real.exp (-(r*standardize p.1 p.2.1 p.2.2 x))) (law p) :=
    reported_weight_integrable hk hs j (r:=r) (by dsimp [r]; positivity)
  have hj : Integrable W (law p) := by
    have h := reported_weight_integrable (μ:=p.2.1) hk hs j (r:=0) le_rfl
    simpa [W,law,reportedLaw] using h
  apply ((hi.const_mul C).add (hj.const_mul D)).mono'
    (by apply Measurable.aestronglyMeasurable; unfold cutoff standardize; fun_prop)
  filter_upwards [ae_above_threshold p] with x hx
  have hy : 0 < x-p.2.1 := sub_pos.mpr hx
  have hc : 0 < cutoff p x := cutoff_pos hp hx
  have hW : 0 ≤ W x := by unfold W; positivity
  have he : ((x-p.2.1)/2)⁻¹^m =
      C*Real.exp (-(r*standardize p.1 p.2.1 p.2.2 x)) := by
    unfold C r standardize
    rw [show -((m:ℝ)/p.1*(p.1*Real.log ((x-p.2.1)/p.2.2))) =
      -(m:ℝ)*Real.log ((x-p.2.1)/p.2.2) by field_simp,
      show -(m:ℝ)*Real.log ((x-p.2.1)/p.2.2) =
        (m:ℝ)*(-Real.log ((x-p.2.1)/p.2.2)) by ring,
      Real.exp_nat_mul,Real.exp_neg,Real.exp_log (div_pos hy hs),← mul_pow]
    congr 1
    field_simp [hy.ne',hs.ne']
  rw [Real.norm_of_nonneg (mul_nonneg hW (pow_nonneg (inv_nonneg.mpr hc.le) _))]
  change W x*(cutoff p x)⁻¹^m ≤ C*(W x*Real.exp (-(r*standardize p.1 p.2.1 p.2.2 x))) + D*W x
  unfold cutoff
  rw [min_def]
  split
  · rw [he]
    nlinarith [mul_nonneg (show 0≤D by unfold D; positivity) hW]
  · have hD : (p.2.2/4)⁻¹^m=D := by unfold D; rw [inv_div]
    rw [hD]
    nlinarith [mul_nonneg (show 0≤C by unfold C; positivity) (mul_nonneg hW (Real.exp_pos (-(r*standardize p.1 p.2.1 p.2.2 x))).le)]

/-- Uniform integrable first and second gap-derivative envelopes on a
fixed threshold neighborhood. These do not deteriorate with sample size. -/
theorem gap_derivative_envelopes {p : Param} (hp : p ∈ positiveDomain) {R : ℝ} (hR : 0 ≤ R) :
    ∃ E F : ℝ → ℝ, Integrable E (law p) ∧ Integrable F (law p) ∧
      ∀ᵐ x ∂law p, ∀ μ : ℝ, μ ≤ p.2.1+R →
        |deriv (smoothGap (cutoff p x)) (x-μ)| ≤ E x ∧
        |deriv (deriv (smoothGap (cutoff p x))) (x-μ)| ≤ F x := by
  let := law_probability_pos hp
  let E (x : ℝ) := 1+(5/2)*(1+R/(cutoff p x))^2
  let F (x : ℝ) := (15/4)/(cutoff p x)*(1+R/(cutoff p x))
  have h1 : Integrable (fun x ↦ (cutoff p x)⁻¹) (law p) := by
    simpa using cutoff_inverse_weight_integrable hp 0 1
  have h2 : Integrable (fun x ↦ (cutoff p x)⁻¹^2) (law p) := by
    simpa using cutoff_inverse_weight_integrable hp 0 2
  refine ⟨E,F,?_,?_,?_⟩
  · have he : E = fun x ↦ (7/2:ℝ)+5*R*(cutoff p x)⁻¹+(5/2)*R^2*(cutoff p x)⁻¹^2 := by
      funext x
      unfold E
      ring
    rw [he]
    exact (integrable_const _).add (h1.const_mul _)|>.add (h2.const_mul _)
  · have he : F = fun x ↦ (15/4:ℝ)*(cutoff p x)⁻¹ + (15/4)*R*(cutoff p x)⁻¹^2 := by
      funext x
      unfold F
      ring
    rw [he]
    exact (h1.const_mul _).add (h2.const_mul _)
  filter_upwards [ae_above_threshold p] with x hx
  intro μ hμ
  have hy : -R ≤ x-μ := by linarith
  exact ⟨smoothGap_deriv_bound (cutoff_pos hp hx) hR hy,
    smoothGap_second_bound (cutoff_pos hp hx) hR hy⟩

end Asymptotics.Frechet

end
