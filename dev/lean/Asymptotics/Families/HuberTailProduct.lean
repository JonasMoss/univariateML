module

public import Asymptotics.Families.LeftHuberNormalExperiment
import Mathlib.MeasureTheory.Integral.Gamma

set_option linter.style.header false

/-! # Exact normal overshoot coordinates for two Huber cutoffs

At the more distant cutoff, measure overshoot in units of the
reciprocal reference cutoff. The product of the two tail gains
becomes a polynomial times an exponentially tilted density.

## Deviations

The location and Gaussian scale are fixed at standard normal truth.
This calculation gives the uncentered second moment.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.HuberTail
open LeftHuberNormalMoments
noncomputable section

def cutoff (b t : ℝ) := b + t / b

def kernel (s t : ℝ) :=
  exp (-max s t) * (12 + 6 * |s - t| + |s - t|^2)

def weight (b : ℝ) := sqrt (2*π) * b^5 * exp (b^2/2)

def product (b s t z : ℝ) := bump (cutoff b s) z * bump (cutoff b t) z

def poly (d u : ℝ) := u^2 * (u+d)^2 * exp (-u)

def profile (b s t u : ℝ) := poly (t-s) u * exp (-((t+u)^2 / (2*b^2)))

variable {s t b : ℝ}

private theorem even_product (hs : 0 < cutoff b s) (ht : 0 < cutoff b t) :
    (∫ z, product b s t z ∂gaussianReal 0 1) =
      2 * ∫ z in Ioi 0, gaussianPDFReal 0 1 z * product b s t z := by
  have hi : Integrable (product b s t) (gaussianReal 0 1) :=
    (LeftHuberNormalNoise.bump_memLp hs).integrable_mul (LeftHuberNormalNoise.bump_memLp ht)
  rw [gaussianReal_of_var_ne_zero _ (by norm_num : (1:NNReal) ≠ 0),
    integrable_withDensity_iff_integrable_smul' (measurable_gaussianPDF _ _)
      (ae_of_all _ fun _ ↦ gaussianPDF_lt_top)] at hi
  simp only [gaussianPDF,ENNReal.toReal_ofReal (gaussianPDFReal_nonneg _ _ _),smul_eq_mul] at hi
  rw [integral_gaussianReal_eq_integral_smul (by norm_num)]
  simp only [smul_eq_mul]
  let F z := gaussianPDFReal 0 1 z * product b s t z
  have he (z : ℝ) : F (-z) = F z := by simp [F,gaussianPDFReal,product,bump]
  have hhalf := integral_add_compl (s := Ioi (0:ℝ)) measurableSet_Ioi (show Integrable F from hi)
  rw [compl_Ioi] at hhalf
  have hr := integral_comp_neg_Ioi 0 F
  simp_rw [he,neg_zero] at hr
  rw [← hhalf,← hr,two_mul]

private theorem product_shift (hb : 0 < b) (ht : 0 < cutoff b t) (hst : s ≤ t)
    {x : ℝ} (hx : 0 < x) :
    weight b * 2 * (gaussianPDFReal 0 1 (x + cutoff b t) *
      product b s t (x + cutoff b t)) =
      exp (-t) / 2 * b * profile b s t (b*x) := by
  have hp : 0 < sqrt (2 * π) := by positivity
  have ht' : 0 < x + cutoff b t := add_pos hx ht
  have ha : 0 ≤ x + cutoff b t - cutoff b s := by
    unfold cutoff
    linarith [div_le_div_of_nonneg_right hst hb.le]
  have he : b^2/2 + (-((x + cutoff b t)^2/2)) =
      -t + (- (b*x) + -((t+b*x)^2 / (2*b^2))) := by
    unfold cutoff
    field_simp
    ring
  simp only [weight,gaussianPDFReal,NNReal.coe_one,sub_zero,mul_one,product,bump,
    abs_of_pos ht',max_eq_left ha,add_sub_cancel_right,max_eq_left hx.le,profile,poly]
  have h := congrArg exp he
  rw [exp_add,exp_add,exp_add] at h
  rw [show x + cutoff b t - cutoff b s = (b*x + (t-s))/b by
    unfold cutoff; field_simp; ring]
  field_simp
  simpa only [mul_assoc] using h

theorem scaled_product (hb : 0 < b) (hs : 0 < cutoff b s) (ht : 0 < cutoff b t)
    (hst : s ≤ t) :
    weight b * (∫ z, product b s t z ∂gaussianReal 0 1) =
      exp (-t) / 2 * ∫ u in Ioi 0, profile b s t u := by
  let F z := gaussianPDFReal 0 1 z * product b s t z
  rw [even_product hs ht,← mul_assoc,← integral_indicator measurableSet_Ioi]
  have H := (measurePreserving_add_right (volume : Measure ℝ) (cutoff b t)).integral_comp
    (Homeomorph.addRight _).measurableEmbedding ((Ioi (0:ℝ)).indicator F)
  have he (x : ℝ) : weight b * 2 * (Ioi (0:ℝ)).indicator F (x + cutoff b t) =
      (exp (-t) / 2 * b) * (Ioi (0:ℝ)).indicator (fun y ↦ profile b s t (b*y)) x := by
    by_cases hx : 0 < x
    · rw [indicator_of_mem (show x + cutoff b t ∈ Ioi 0 from add_pos hx ht),indicator_of_mem hx]
      exact product_shift hb ht hst hx
    rw [indicator_of_notMem (show x ∉ Ioi 0 from hx),mul_zero]
    by_cases hp : 0 < x + cutoff b t
    · rw [indicator_of_mem hp]
      simp [F,product,bump,abs_of_pos hp,max_eq_right (le_of_not_gt hx)]
    rw [indicator_of_notMem (show x + cutoff b t ∉ Ioi 0 from hp),mul_zero]
  rw [← H,← integral_const_mul]
  change (∫ x, weight b * 2 * (Ioi (0:ℝ)).indicator F (x + cutoff b t)) = _
  simp_rw [he]
  rw [integral_const_mul,integral_indicator measurableSet_Ioi,
    integral_comp_mul_left_Ioi (profile b s t) 0 hb,mul_zero,smul_eq_mul]
  field_simp

end
end Asymptotics.HuberTail
end
