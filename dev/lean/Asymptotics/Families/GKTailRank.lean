module

public import Asymptotics.Families.GKTailEnvelope
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.MeasureTheory.Integral.IntervalIntegral.FundThmCalculus

set_option linter.style.header false

/-!
# Rank of the g-and-k score with a free tail

A direction annihilating the score almost surely annihilates the
derivative of the CDF at every threshold. Since the Gaussian density
is strictly positive, the same is true of every inverse quantile.
The quantiles at latent coordinates zero, one and two then separate
the three affine parameters.

## Deviations

We use injectivity of the chosen affine coordinates. The three concrete
hold patterns have this property.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileBounds RealInnerProductSpace
open scoped Matrix ENNReal InnerProductSpace

namespace Asymptotics.GKTail.Regular

noncomputable section


variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
variable {C : Chart d} {g x : ℝ} {q : EuclideanSpace ℝ (Fin d)}
  {K : Set (EuclideanSpace ℝ (Fin d))}


def Independent (C : Chart d) :=
  ∀ v : V, ⟪C.a, v⟫ = 0 → ⟪C.b, v⟫ = 0 → ⟪C.c, v⟫ = 0 → v = 0

theorem deriv_Φ (z : ℝ) : HasDerivAt Φ (gaussianPDFReal 0 1 z) z := by
  have he (y : ℝ) : Φ y = ∫ t in Iic y, gaussianPDFReal 0 1 t := by
    rw [Φ, ← integral_indicator_one measurableSet_Iic,
      integral_gaussianReal_eq_integral_smul (by norm_num),
      ← integral_indicator measurableSet_Iic]
    apply integral_congr_ae
    exact ae_of_all _ fun x ↦ by by_cases h : x ∈ Iic y <;> simp [h]
  have h : Φ = fun y ↦ (∫ t in (0:ℝ)..y, gaussianPDFReal 0 1 t) + Φ 0 := by
    funext y
    rw [he, he, ← intervalIntegral.integral_Iic_sub_Iic
      (integrable_gaussianPDFReal 0 1).integrableOn
      (integrable_gaussianPDFReal 0 1).integrableOn, sub_add_cancel]
  have hc : Continuous (gaussianPDFReal 0 1) := by rw [gaussianPDFReal_def]; fun_prop
  rw [h]
  exact (intervalIntegral.integral_hasDerivAt_right (hc.intervalIntegrable 0 z)
    hc.stronglyMeasurable.stronglyMeasurableAtFilter hc.continuousAt).add_const _

private theorem detect (hr : Independent C) (hq : q ∈ fit C) {v : V}
    (h : ∀ x, ⟪dZ C g x q, v⟫ = 0) : v = 0 := by
  have he (z) : ⟪delta C g z q, v⟫ = 0 := by
    have hi := h (Q g (par C q) z)
    have hj := pos_jac (extend hq) g z
    unfold dZ J Z at hi
    rw [inverse (extend hq), real_inner_smul_left] at hi
    exact (mul_eq_zero.mp hi).resolve_left (neg_ne_zero.mpr (inv_ne_zero hj.ne'))
  have ha : ⟪C.a, v⟫ = 0 := by simpa [delta, GK.shape] using he 0
  have hb (z : ℝ) (hz : 0 < z) :
      ⟪C.b, v⟫ + (par C q).1.2 * (GK.shape g).L z * ⟪C.c, v⟫ = 0 := by
    have hB : 0 < (GK.shape g).B z := by dsimp [GK.shape]; positivity
    apply (mul_eq_zero.mp (show exp ((par C q).2 * (GK.shape g).L z) * (GK.shape g).B z *
      (⟪C.b, v⟫ + (par C q).1.2 * (GK.shape g).L z * ⟪C.c, v⟫) = 0 from ?_)).resolve_left
      (mul_pos (exp_pos _) hB).ne'
    have hh := he z
    simp only [delta, inner_add_left, real_inner_smul_left, ha] at hh
    linarith
  have hL : (GK.shape g).L 1 < (GK.shape g).L 2 :=
    log_lt_log (by norm_num) (by norm_num)
  have hp : par C q ∈ D := hq
  have ht := mul_lt_mul_of_pos_left hL hp.1
  have hc : ⟪C.c, v⟫ = 0 := by
    apply (mul_eq_zero.mp (show ((par C q).1.2 * (GK.shape g).L 2 -
      (par C q).1.2 * (GK.shape g).L 1) * ⟪C.c, v⟫ = 0 from ?_)).resolve_left
      (sub_pos.mpr ht).ne'
    linarith [hb 1 one_pos, hb 2 (by norm_num)]
  exact hr v ha (by simpa only [hc, mul_zero, add_zero] using hb 1 one_pos) hc

theorem rank (hr : Independent C) (hq : q ∈ fit C) (hK : K ∈ 𝓝 q) (hc : IsCompact K)
    (hs : K ⊆ dom C) (g : ℝ) (v : V)
    (hv : ∀ᵐ x ∂μ g (par C q), ⟪grad C g x q, v⟫ = 0) : v = 0 := by
  have h0 := mem_of_mem_nhds hK
  have hg := smooth_grad hc hs g
  obtain ⟨n, hn⟩ := hg.grow
  obtain ⟨W, hw, hb⟩ := envelope hc hs g hq h0 n
  let F (w : V) (x : ℝ) := exp (ell C g x w - ell C g x q)
  let H (w : V) (x : ℝ) := F w x • innerSL ℝ (grad C g x w)
  have hf (w) (h : w ∈ K) : Measurable (F w) :=
    ((log_data (hs h) g).measurable.sub (log_data (hs h0) g).measurable).exp
  have hhm : Measurable (H q) :=
    (hf q h0).smul ((innerSL ℝ).continuous.measurable.comp (hg.data q h0).measurable)
  have hh (x w) (h : w ∈ K) : ‖H w x‖ ≤ W x := by
    unfold H F
    rw [norm_smul, innerSL_apply_norm, Real.norm_of_nonneg (exp_pos _).le]
    exact (mul_le_mul_of_nonneg_left (hn x w h) (exp_pos _).le).trans (hb x w h)
  apply detect (g := g) hr hq
  intro x
  let ν := (μ g (par C q)).restrict (Iic x)
  have hhi : Integrable (H q) ν :=
    hw.restrict.mono' hhm.aestronglyMeasurable (ae_of_all _ fun y ↦ hh y q h0)
  have hi : Integrable (F q) ν := by
    let _ := prob hq g
    simp [F]
  have hder := hasFDerivAt_integral_of_dominated_of_fderiv_le
    (F := F) (F' := H) (μ := ν) hK
    (eventually_of_mem hK fun t ht ↦ (hf t ht).aestronglyMeasurable) hi
    hhm.aestronglyMeasurable (ae_of_all _ hh) hw.restrict
    (ae_of_all _ fun y t ht ↦ ((deriv_ell g y (hs ht)).sub_const (ell C g y q)).exp)
  have he : Φ ∘ Z C g x =ᶠ[𝓝 q] fun t ↦ ∫ y, F t y ∂ν :=
    eventually_of_mem hK fun t ht ↦ (ratio_cdf hq (hs ht) g x).symm
  have hd := (deriv_Φ (Z C g x q)).comp_hasFDerivAt q (deriv_Z g x (hs h0))
  have h := congrArg (fun A : V →L[ℝ] ℝ ↦ A v) (hd.unique (hder.congr_of_eventuallyEq he))
  rw [ContinuousLinearMap.integral_apply hhi] at h
  have hz : (∫ y, H q y v ∂ν) = 0 := by
    apply integral_eq_zero_of_ae
    filter_upwards [ae_restrict_of_ae hv] with y hy
    simp [H, hy]
  rw [hz] at h
  exact (mul_eq_zero.mp h).resolve_left (gaussianPDFReal_pos _ _ _ one_ne_zero).ne'

end
end Asymptotics.GKTail.Regular
end
