module

public import UnivariateML.Family.PoilogHeat
import all UnivariateML.Family.PoilogHeat
import Mathlib.MeasureTheory.Integral.IntegralEqImproper
import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp

set_option linter.style.header false

/-! # Heat equation and curvature of the Poisson-lognormal count likelihood

Integration by parts in the Gaussian variable removes the apparent
singularity of the scale derivative divided by scale. In half-variance
coordinates the first two derivatives use only adjacent count probabilities.

## Deviations

The derivative statements use half-variance as the parameter on the
nonnegative half-line. At zero they give right derivatives.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal NNReal

namespace UnivariateML.Poilog
open MixedPoisson

noncomputable section

private theorem pdf_product {f : ℝ → ℝ} (hf : Integrable f (gaussianReal 0 1)) :
    Integrable (fun z ↦ gaussianPDFReal 0 1 z * f z) := by
  rw [gaussianReal,ite_eq_right one_ne_zero] at hf
  have hi := (integrable_withDensity_iff_integrable_smul'
    (measurable_gaussianPDF _ _) (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)).mp hf
  simpa [smul_eq_mul] using hi

private theorem pdf_deriv (z : ℝ) :
    HasDerivAt (gaussianPDFReal 0 1) (-z * gaussianPDFReal 0 1 z) z := by
  rw [gaussianPDFReal_def]
  simp only [NNReal.coe_one,mul_one,sub_zero]
  convert (((((hasDerivAt_id' z).pow 2).neg).div_const 2).exp.const_mul
    (Real.sqrt (2 * Real.pi))⁻¹) using 1
  simp only [Pi.neg_apply,Pi.pow_apply]
  ring

/-- Half-variance parametrization. -/
def heat (μ : ℝ) (k : ℕ) (h : ℝ) := mass (μ,Real.sqrt (2*h)) k

/-- The second log-location derivative on the count mass scale. -/
def operator (k : ℕ) (f : ℕ → ℝ) :=
  (k:ℝ)^2 * f k - (2*k+1:ℝ)*((k+1:ℝ)*f (k+1)) +
    (k+1:ℝ)*((k+2:ℝ)*f (k+2))

def shifted (μ : ℝ) (k : ℕ) (h : ℝ) := operator k (fun j ↦ heat μ j h)

def varScore (μ : ℝ) (k : ℕ) (h : ℝ) := shifted μ k h / heat μ k h

def varCurvature (μ : ℝ) (k : ℕ) (h : ℝ) :=
  operator k (fun j ↦ shifted μ j h) / heat μ k h - varScore μ k h ^ 2

theorem heat_pos (μ : ℝ) (k : ℕ) (h : ℝ) : 0 < heat μ k h := mass_pos _ _

private theorem stein (μ s : ℝ) (k : ℕ) :
    first μ k s = s * operator k (mass (μ,s)) := by
  let f (z : ℝ) := g k (μ+s*z)
  let f' (z : ℝ) := s * H k (μ+s*z)
  let w := gaussianPDFReal 0 1
  let w' (z : ℝ) := -z*w z
  let γ := gaussianReal 0 1
  have h1 (z : ℝ) : HasDerivAt f (f' z) z := by
    have hd := (dg k (μ+s*z)).comp z (((hasDerivAt_id' z).const_mul s).const_add μ)
    simpa only [Function.comp_def,mul_one,mul_comm (H _ _)] using hd
  have hU (i : ℕ) : Integrable (fun z ↦ u i (μ+s*z)) γ :=
    integrable_pmf (measurable_rate (μ,s)) (rate_pos _) i
  have hG (i : ℕ) : Integrable (fun z ↦ g i (μ+s*z)) γ :=
    ((hU i).const_mul _).sub ((hU (i+1)).const_mul _)
  have hH : Integrable (fun z ↦ H k (μ+s*z)) γ :=
    ((hG k).const_mul _).sub ((hG (k+1)).const_mul _)
  have h2 : Integrable (w' * f) := by
    apply (pdf_product (integrable_first μ s k)).neg.congr
    exact ae_of_all _ fun z ↦ by simp only [Pi.neg_apply,Pi.mul_apply,w,w',f]; ring
  have hh := integral_mul_deriv_eq_deriv_mul_of_integrable
    (u := w) (u' := w') (v := f) (v' := f') (fun x _ ↦ pdf_deriv x) (fun x _ ↦ h1 x)
    (pdf_product (hH.const_mul s)) h2 (pdf_product (hG k))
  have he : first μ k s = s * ∫ z, H k (μ+s*z) ∂γ := by
    rw [first,← integral_const_mul]
    unfold γ
    rw [integral_gaussianReal_eq_integral_smul one_ne_zero,
      integral_gaussianReal_eq_integral_smul one_ne_zero]
    change _ = ∫ z, w z * f' z
    rw [hh,← integral_neg]
    apply integral_congr_ae
    exact ae_of_all _ fun z ↦ by simp only [smul_eq_mul,w,w',f]; ring
  have heG (i : ℕ) : (∫ z, g i (μ+s*z) ∂γ) =
      i*mass (μ,s) i - (i+1:ℝ)*mass (μ,s) (i+1) := by
    unfold g
    rw [integral_sub ((hU i).const_mul _) ((hU (i+1)).const_mul _),
      integral_const_mul,integral_const_mul]
    rfl
  rw [he]
  unfold H
  rw [integral_sub ((hG k).const_mul _) ((hG (k+1)).const_mul _),
    integral_const_mul,integral_const_mul,heG,heG,Nat.cast_succ,operator]
  ring

theorem heat_zero (μ : ℝ) (k : ℕ) : heat μ k 0 = pmf (Real.exp μ) k := by
  simp [heat]

theorem varScore_zero (μ : ℝ) (k : ℕ) :
    varScore μ k 0 = ((k:ℝ)-Real.exp μ)^2 - Real.exp μ := by
  have he : shifted μ k 0 = H k μ := by
    simp only [shifted,operator,heat_zero,H,g,u,Nat.cast_succ]
    ring
  rw [varScore,he,H_eq,heat_zero,u,mul_div_cancel_right₀ _ (pmf_pos (Real.exp_pos _) k).ne']

theorem heat_deriv (μ : ℝ) (k : ℕ) {h : ℝ} (hh : 0 ≤ h) :
    HasDerivWithinAt (heat μ k) (shifted μ k h) (Ici 0) h := by
  rcases hh.eq_or_lt with rfl|hh
  · have he : shifted μ k 0 = H k μ := by
      simp only [shifted,operator,heat_zero,H,g,u,Nat.cast_succ]
      ring
    rw [he]
    exact (mass_half_variance_deriv μ k).Ici_of_Ioi
  · have hr := ((hasDerivAt_id' h).const_mul 2).sqrt (by positivity)
    have hd := (mass_deriv μ (Real.sqrt (2*h)) k).comp h hr
    rw [stein,mul_one] at hd
    have hs : 0 < Real.sqrt (2*h) := by positivity
    apply HasDerivAt.hasDerivWithinAt
    convert hd using 1
    · rfl
    dsimp [shifted]
    field_simp
    rfl

theorem varScore_deriv (μ : ℝ) (k : ℕ) {h : ℝ} (hh : 0 ≤ h) :
    HasDerivWithinAt (fun t ↦ Real.log (heat μ k t)) (varScore μ k h) (Ici 0) h :=
  (heat_deriv μ k hh).log (heat_pos _ _ _).ne'

theorem varCurvature_deriv (μ : ℝ) (k : ℕ) {h : ℝ} (hh : 0 ≤ h) :
    HasDerivWithinAt (varScore μ k) (varCurvature μ k h) (Ici 0) h := by
  have hd : HasDerivWithinAt (shifted μ k)
      (operator k (fun j ↦ shifted μ j h)) (Ici 0) h :=
    (((heat_deriv μ k hh).const_mul ((k:ℝ)^2)).sub
      (((heat_deriv μ (k+1) hh).const_mul (k+1:ℝ)).const_mul (2*k+1:ℝ))).add
      (((heat_deriv μ (k+2) hh).const_mul (k+2:ℝ)).const_mul (k+1:ℝ))
  convert hd.div (heat_deriv μ k hh) (heat_pos _ _ _).ne' using 1
  · rfl
  simp only [varCurvature,varScore]
  field_simp [(heat_pos μ k h).ne']

theorem varCurvature_continuous (μ : ℝ) (k : ℕ) : Continuous (varCurvature μ k) := by
  have hc (i : ℕ) : Continuous (heat μ i) :=
    (continuous_mass i).comp (show Continuous (fun t : ℝ ↦ (μ,Real.sqrt (2*t))) by fun_prop)
  have hs (i : ℕ) : Continuous (shifted μ i) := by unfold shifted operator; fun_prop
  have hp (i : ℕ) (t : ℝ) := (heat_pos μ i t).ne'
  have h2 : Continuous (fun h ↦ operator k (fun j ↦ shifted μ j h)) := by
    unfold operator
    fun_prop
  exact (h2.div (hc k) (hp k)).sub (((hs k).div (hc k) (hp k)).pow 2)

end
end UnivariateML.Poilog
end
