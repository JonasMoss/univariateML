module

public import Asymptotics.Families.GQuantileWald
public import UnivariateML.Generic.GQuantile
public import Mathlib.Probability.Distributions.Gaussian.Real
import Mathlib.MeasureTheory.Function.JacobianOneDim

/-!
# Gaussian transport for the quantile families

For a fixed pair of shapes we use the pushforward of the standard normal law,
and recover the likelihood from the derivative of the quantile transformation.
The likelihood ratio in the Wald argument is a change of variables in one
dimension. The normalizing constant cancels.

## Deviations

This module deals with full real support and positive Jacobian. A one-sided
model at a parameter boundary requires a separate argument.
-/

@[expose] public section

open Set MeasureTheory ProbabilityTheory Real UnivariateML.GQuantile
open Asymptotics.GQuantileWald
open scoped ENNReal NNReal

namespace Asymptotics.GQuantileTransport

noncomputable section

/-- Data and analytic conditions independent of the unknown location and scale. -/
structure Transport (s : Shape) (k : ℝ) : Prop where
  reg : Regular s
  nonneg : 0 ≤ k
  derivB : ∀ z, HasDerivAt s.B (s.D z) z
  derivL : ∀ z, HasDerivAt s.L (s.P z) z
  onto : Function.Surjective (forward s 0 1 k)

variable {s : Shape} {k : ℝ}

def tform (s : Shape) (k : ℝ) (p : V) := forward s (p 0) (p 1) k

def law (s : Shape) (k : ℝ) (p : V) :=
  (gaussianReal 0 1).map (tform s k p)

def base (s : Shape) (k : ℝ) (x : ℝ) :=
  score s 1 k (Function.invFun (forward s 0 1 k) x)

theorem Transport.increasing (h : Transport s k) {p : V} (hp : p ∈ D) :
    StrictMono (tform s k p) :=
  strict h.reg h.derivB h.derivL (p 0) hp h.nonneg

theorem Transport.deriv (h : Transport s k) (p : V) (z : ℝ) :
    HasDerivAt (tform s k p) (jac s (p 1) k z) z :=
  derivative _ _ _ z (h.derivB z) (h.derivL z)

theorem Transport.cont (h : Transport s k) (p : V) : Continuous (tform s k p) :=
  continuous_iff_continuousAt.mpr fun z ↦ (h.deriv p z).continuousAt

theorem Transport.surj (h : Transport s k) {p : V} (hp : p ∈ D) :
    Function.Surjective (tform s k p) := by
  intro x
  obtain ⟨z,hz⟩ := h.onto ((x - p 0) / p 1)
  refine ⟨z, ?_⟩
  have hh := (eq_div_iff (show 0 < p 1 from hp).ne').mp hz
  simp only [forward, zero_add, one_mul] at hh
  unfold tform forward
  linarith

theorem Transport.base_eq (h : Transport s k) (z : ℝ) :
    base s k (forward s 0 1 k z) = score s 1 k z := by
  have hi := strict h.reg h.derivB h.derivL 0 zero_lt_one h.nonneg
  rw [base, Function.leftInverse_invFun hi.injective z]

theorem Transport.base_cont (h : Transport s k) : Continuous (base s k) := by
  have hi := strict h.reg h.derivB h.derivL 0 zero_lt_one h.nonneg
  let e := hi.orderIsoOfSurjective _ h.onto
  have hc : Continuous (fun z ↦ score s 1 k z) := by
    unfold score
    apply Continuous.sub (by fun_prop)
    apply Continuous.log
    · have hd := h.reg.contD
      have hl := h.reg.contL
      have hp := h.reg.contP
      have hb := h.reg.contB
      unfold jac
      fun_prop
    · intro z
      exact (h.reg.positive zero_lt_one h.nonneg z).ne'
  have he : base s k = (fun z ↦ score s 1 k z) ∘ e.symm := by
    funext x
    obtain ⟨z,rfl⟩ := h.onto x
    change base s k _ = score s 1 k (e.symm (e z))
    rw [h.base_eq, e.symm_apply_apply]
  exact he.symm ▸ hc.comp e.symm.continuous

theorem Transport.log_eq (h : Transport s k) {p : V} (hp : p ∈ D) (z : ℝ) :
    L (base s k) (tform s k p z) p = score s 1 k z - log (p 1) := by
  have hs : 0 < p 1 := hp
  have he : (tform s k p z - p 0) / p 1 = forward s 0 1 k z := by
    unfold tform forward
    field_simp
    ring
  rw [L, he, h.base_eq]

theorem Transport.score_eq (h : Transport s k) {p : V} (hp : p ∈ D) (z : ℝ) :
    L (base s k) (tform s k p z) p = score s (p 1) k z := by
  have hs : 0 < p 1 := hp
  have he : jac s (p 1) k z = p 1 * jac s 1 k z := by unfold jac; ring
  rw [h.log_eq hp, score, score, he, log_mul hs.ne'
    (h.reg.positive zero_lt_one h.nonneg _).ne']
  ring

private theorem Transport.change (h : Transport s k) {p : V} (hp : p ∈ D) (g : ℝ → ℝ) :
    (∫ x, g x) = ∫ z, jac s (p 1) k z * g (tform s k p z) := by
  have he : tform s k p '' univ = univ := by
    rw [image_univ, (h.surj hp).range_eq]
  have hh := integral_image_eq_integral_abs_deriv_smul MeasurableSet.univ
    (fun z _ ↦ (h.deriv p z).hasDerivWithinAt) (h.increasing hp).injective.injOn g
  simpa only [he, setIntegral_univ, abs_of_pos (h.reg.positive
    (show 0 < p 1 from hp) h.nonneg _), smul_eq_mul] using hh

private def density (s : Shape) (k : ℝ) (p : V) (x : ℝ) :=
  (sqrt (2 * π))⁻¹ * exp (L (base s k) x p)

private theorem Transport.pdf (h : Transport s k) {p : V} (hp : p ∈ D) (z : ℝ) :
    jac s (p 1) k z * density s k p (tform s k p z) = gaussianPDFReal 0 1 z := by
  have hp' := h.reg.positive (show 0 < p 1 from hp) h.nonneg z
  rw [density, h.score_eq hp, score, exp_sub, exp_log hp', gaussianPDFReal_def]
  simp only [NNReal.coe_one, mul_one, sub_zero]
  field_simp

theorem Transport.ratio (h : Transport s k) {p q : V} (hp : p ∈ D) (hq : q ∈ D) :
    (∫ x, exp (L (base s k) x q - L (base s k) x p) ∂law s k p) = 1 := by
  have hc (θ : V) : Continuous (fun x ↦ L (base s k) x θ) :=
    (h.base_cont.comp ((continuous_id.sub continuous_const).div_const _)).sub continuous_const
  have hc' : Continuous (fun x ↦ exp (L (base s k) x q - L (base s k) x p)) :=
    ((hc q).sub (hc p)).rexp
  rw [law, integral_map (h.cont p).measurable.aemeasurable
    hc'.aestronglyMeasurable,
    integral_gaussianReal_eq_integral_smul (by norm_num)]
  calc
    _ = ∫ x, density s k q x := by
      rw [h.change hp (density s k q)]
      apply integral_congr_ae
      refine ae_of_all _ fun z ↦ ?_
      dsimp only
      rw [← h.pdf hp z, smul_eq_mul, exp_sub]
      unfold density
      field_simp
    _ = 1 := by
      rw [h.change hq]
      simp_rw [h.pdf hq]
      exact integral_gaussianPDFReal_eq_one _ (by norm_num)

theorem Transport.entropy (h : Transport s k) {p : V} (hp : p ∈ D)
    {A B : ℝ} (hb : ∀ z, |score s 1 k z| ≤ A + B * z ^ 2) :
    Integrable (fun x ↦ L (base s k) x p) (law s k p) := by
  have hc : Continuous (fun x ↦ L (base s k) x p) :=
    (h.base_cont.comp ((continuous_id.sub continuous_const).div_const _)).sub continuous_const
  rw [law, integrable_map_measure hc.aestronglyMeasurable
    (h.cont p).measurable.aemeasurable]
  have hi : Integrable (fun z : ℝ ↦ z ^ 2) (gaussianReal 0 1) :=
    (memLp_two_iff_integrable_sq (measurable_id.aestronglyMeasurable)).mp
      (memLp_id_gaussianReal' 2 (by norm_num))
  refine (((integrable_const A).add (hi.const_mul B)).add
    (integrable_const |log (p 1)|)).mono' (hc.comp (h.cont p)).aestronglyMeasurable ?_
  refine ae_of_all _ fun z ↦ ?_
  change ‖L (base s k) (tform s k p z) p‖ ≤ A + B*z^2 + |log (p 1)|
  rw [Real.norm_eq_abs, h.log_eq hp]
  exact (abs_sub _ _).trans (add_le_add_left (hb z) _)

theorem Transport.calibrated (h : Transport s k) {p : V} (hp : p ∈ D)
    {A B C r : ℝ} (hb : ∀ z, |score s 1 k z| ≤ A + B * z ^ 2)
    (ht : Tail (base s k) C r) : Law (base s k) p (law s k p) := by
  refine ⟨?_, h.entropy hp hb, fun _ hq ↦ h.ratio hp hq, ?_⟩
  · intro x
    obtain ⟨z,rfl⟩ := h.surj hp x
    rw [law, Measure.map_apply (h.cont p).measurable (measurableSet_singleton _),
      show tform s k p ⁻¹' {tform s k p z} = {z} by
        ext y; exact (h.increasing hp).injective.eq_iff]
    exact gaussianReal_absolutelyContinuous 0 one_ne_zero (measure_singleton _)
  · intro q hq he
    have ha := ae_of_ae_map (h.cont p).measurable.aemeasurable he
    have hh : (fun z ↦ L (base s k) (tform s k p z) q) =ᵐ[volume]
        (fun z ↦ L (base s k) (tform s k p z) p) :=
      (gaussianReal_absolutelyContinuous' 0 one_ne_zero).ae_eq ha
    have hc (θ : V) : Continuous (fun z ↦ L (base s k) (tform s k p z) θ) :=
      (h.base_cont.comp (((h.cont p).sub continuous_const).div_const _)).sub continuous_const
    have eq := Measure.eq_of_ae_eq hh (hc q) (hc p)
    apply identifiable ht hp hq
    intro x
    obtain ⟨z,rfl⟩ := h.surj hp x
    exact congrFun eq z

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem Transport.consistent (h : Transport s k) {p : V} (hp : p ∈ D)
    {A B C r : ℝ} (hb : ∀ z, |score s 1 k z| ≤ A + B * z ^ 2)
    (ht : Tail (base s k) C r) (sample : IIDSample P (law s k p))
    (m : EstimatorSequence Ω V) (hm : MaximizesInProbability sample (L (base s k)) D m) :
    Consistent P m.estimate p := by
  let := (sample.law 0).isProbabilityMeasure_iff.mp inferInstance
  exact GQuantileWald.consistent ht (h.calibrated hp hb ht) hp sample m hm

end
end Asymptotics.GQuantileTransport
end
