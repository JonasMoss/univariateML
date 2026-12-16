module

public import Asymptotics.Families.EdgeFamily
public import Asymptotics.Basic.ScoreCovariance
import Mathlib.MeasureTheory.Measure.OpenPos

set_option linter.style.header false

/-! # Joint score moments for broad scale and shape

Center the shape coordinate under the half-line law. A linear combination
vanishing almost surely then gives an affine relation on the positive
half-line, by continuity and positivity of the density.

## Deviations

The scale score is already centered. Square integrability and the absence of
an affine relation are hypotheses on the two univariate score functions.
-/

@[expose] public section

open MeasureTheory Set RealInnerProductSpace
open scoped InnerProductSpace

namespace Asymptotics.ThinEdge

noncomputable def jointScore (μ : Measure ℝ) (f g : ℝ → ℝ) (x : ℝ) :
    EuclideanSpace ℝ (Fin 2) :=
  WithLp.toLp 2 ![f x, g x - ∫ y, g y ∂μ]

theorem jointScore_inner (μ : Measure ℝ) (f g : ℝ → ℝ) (x : ℝ)
    (w : EuclideanSpace ℝ (Fin 2)) :
    ⟪jointScore μ f g x, w⟫_ℝ = w 0 * f x + w 1 * (g x - ∫ y, g y ∂μ) := by
  simp [jointScore, PiLp.inner_apply, Fin.sum_univ_two, mul_comm]

theorem Family.joint_moments {L : ℝ → ℝ → ℝ} {c v : ℝ} (h : Family L c v)
    {f g : ℝ → ℝ} {I : ℝ} (hp : 0 < I)
    (hf : Measurable f ∧ (∫ x, f x ∂halfLaw (L v) c) = 0 ∧
      (∫ x, f x ^ 2 ∂halfLaw (L v) c) = I)
    (hg : Measurable g) (hi : MemLp g 2 (halfLaw (L v) c))
    (hfc : ContinuousOn f (Ioi 0)) (hgc : ContinuousOn g (Ioi 0))
    (hr : ∀ a b d : ℝ, (∀ x : ℝ, 0 < x → a * f x + b * g x = d) → a = 0 ∧ b = 0) :
    let μ := halfLaw (L v) c
    ScoreMoments μ (jointScore μ f g) (scoreCovariance μ (jointScore μ f g)) := by
  intro μ
  let _ : IsProbabilityMeasure μ := h.probability
  have hf2 : MemLp f 2 μ :=
    (memLp_two_iff_integrable_sq hf.1.aestronglyMeasurable).mpr
      (Integrable.of_integral_ne_zero (hf.2.2.trans_ne hp.ne'))
  let m := ∫ y, g y ∂μ
  have hg2 : MemLp (fun x ↦ g x - m) 2 μ := hi.sub (memLp_const m)
  apply ScoreMoments.of_projections
  · unfold jointScore
    apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
    apply Measurable.of_eval
    intro i
    fin_cases i
    · exact hf.1
    · exact hg.sub_const _
  · intro w
    simp_rw [jointScore_inner]
    exact (hf2.const_mul (w 0)).add (hg2.const_mul (w 1))
  · intro w
    simp_rw [jointScore_inner]
    have hm : (∫ x, g x - m ∂μ) = 0 := by
      rw [integral_sub (hi.integrable (by norm_num)) (integrable_const _), integral_const]
      simp [m, μ]
    rw [integral_add ((hf2.integrable (by norm_num)).const_mul _)
      ((hg2.integrable (by norm_num)).const_mul _), integral_const_mul, integral_const_mul,
      show (∫ x, f x ∂μ) = 0 from hf.2.1, hm]
    ring
  · intro w hw
    have hac : volume.restrict (Ioi (0 : ℝ)) ≪ μ :=
      withDensity_absolutelyContinuous' h.density_cont.measurable.ennreal_ofReal.aemeasurable
        (ae_of_all _ fun _ ↦ (ENNReal.ofReal_pos.mpr (mul_pos h.peak (Real.exp_pos _))).ne')
    have he : (fun x ↦ w 0 * f x + w 1 * g x) =ᵐ[volume.restrict (Ioi (0 : ℝ))]
        fun _ ↦ w 1 * m := by
      filter_upwards [hac.ae_le hw] with x hx
      rw [jointScore_inner] at hx
      unfold m
      linarith only [hx]
    have hc := Measure.eqOn_open_of_ae_eq he isOpen_Ioi
      ((continuousOn_const.mul hfc).add (continuousOn_const.mul hgc)) continuousOn_const
    obtain ⟨h₀,h₁⟩ := hr (w 0) (w 1) (w 1 * m) (fun _ hx ↦ hc hx)
    ext i
    fin_cases i
    · exact h₀
    · exact h₁

end Asymptotics.ThinEdge
