module

public import Asymptotics.ExpFamily.Basic
public import Asymptotics.Uniform.ExpTail
import Mathlib.Tactic

set_option linter.style.header false

/-! # The finite-sample bound for the library's one-dimensional exponential families

`ExpFamily.Model X 1` has an explicit partition function and an open natural domain.
Its laws are natural members of the closed family in `Asymptotics.Uniform.ExpTail`, so
`P (D > c) ≤ 2 exp (-c / 2)` holds for the likelihood ratio statistic over its domain.

## Deviations

The supremum runs over the natural domain of the model, without the limit laws. That statistic is
at most the one over the closed family. The closed version is `ExpTail.lrStat_tail`.
-/

public section

open Set MeasureTheory RealInnerProductSpace
open scoped ENNReal NNReal

namespace Asymptotics.Uniform.ExpTail

variable {X : Type*} [MeasurableSpace X] (F : ExpFamily.Model X 1)
  {p q : EuclideanSpace ℝ (Fin 1)}

private theorem inner_one (x : X) (p : EuclideanSpace ℝ (Fin 1)) :
    ⟪F.statistic x, p⟫ = p 0 * F.statistic x 0 := by
  simp [PiLp.inner_apply]

private theorem normalizer_eq (hp : p ∈ F.domain) :
    normalizer F.base (fun x ↦ F.statistic x 0) (p 0) =
      ENNReal.ofReal (Real.exp (F.partition p)) := by
  have h (x : X) : ENNReal.ofReal (Real.exp (p 0 * F.statistic x 0)) =
      ENNReal.ofReal (Real.exp (F.partition p)) *
        ENNReal.ofReal (Real.exp (⟪F.statistic x, p⟫ - F.partition p)) := by
    rw [← ENNReal.ofReal_mul (Real.exp_pos _).le, ← Real.exp_add, inner_one]
    ring_nf
  simp only [normalizer, h]
  rw [lintegral_const_mul' _ _ ENNReal.ofReal_ne_top, F.normalized p hp, mul_one]

private theorem weight_eq (hp : p ∈ F.domain) (x : X) :
    weight F.base (fun x ↦ F.statistic x 0) (.natural (p 0)) (F.statistic x 0) =
      ENNReal.ofReal (Real.exp (F.logDensity x p)) := by
  rw [weight, normalizer_eq F hp, ← ENNReal.ofReal_div_of_pos (Real.exp_pos _), ← Real.exp_sub,
    ExpFamily.Model.logDensity, inner_one]

/-- The laws of the model are natural members of the closed family. -/
theorem natural_mem (hp : p ∈ F.domain) :
    .natural (p 0) ∈ closedFamily F.base (fun x ↦ F.statistic x 0) := by
  constructor <;> rw [normalizer_eq F hp]
  · exact (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
  · exact ENNReal.ofReal_ne_top

theorem law_natural (hp : p ∈ F.domain) :
    law F.base (fun x ↦ F.statistic x 0) (.natural (p 0)) = F.law p := by
  simp only [law, ExpFamily.Model.law, weight_eq F hp]

/-- The bound at every sample size for an `ExpFamily.Model` with one parameter. -/
theorem lrStat_tail_model {ι : Type*} [Fintype ι] (hp : p ∈ F.domain) (c : ℝ≥0) :
    Measure.pi (fun _ : ι ↦ F.law p)
      {x | c < lrStat (fun q ↦ ((∑ i, F.logDensity (x i) q : ℝ) : EReal)) F.domain {p}} ≤
      2 * ENNReal.ofReal (Real.exp (-c / 2)) := by
  have hT : Measurable fun x ↦ F.statistic x 0 :=
    (EuclideanSpace.proj (𝕜 := ℝ) (0 : Fin 1)).measurable.comp F.measurable_statistic
  let e : EuclideanSpace ℝ (Fin 1) → Member := fun q ↦ .natural (q 0)
  have hlog (x : ι → X) {q} (hq : q ∈ F.domain) :
      ((∑ i, F.logDensity (x i) q : ℝ) : EReal) =
        logLik F.base (fun x ↦ F.statistic x 0) x (e q) := by
    simp only [logLik, e, weight_eq F hq]
    rw [← ENNReal.ofReal_prod_of_nonneg fun _ _ ↦ (Real.exp_pos _).le, ← Real.exp_sum,
      ENNReal.log_ofReal_of_pos (Real.exp_pos _), Real.log_exp]
  rw [← law_natural F hp]
  refine (measure_mono fun x hx ↦ ?_).trans (lrStat_tail hT (natural_mem F hp) c)
  refine lt_of_lt_of_le (mem_ofPred.mp hx) ?_
  rw [lrStat_congr (fun q hq ↦ hlog x hq) (by rintro q rfl; exact hlog x hp)]
  change lrStat (logLik F.base (fun x ↦ F.statistic x 0) x ∘ e) F.domain {p} ≤ _
  rw [← lrStat_image, image_singleton]
  exact lrStat_mono_model (by rintro _ ⟨q, hq, rfl⟩; exact natural_mem F hq)

end Asymptotics.Uniform.ExpTail

end
