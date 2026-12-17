module

public import Asymptotics.Families.NIGNormalDecisionLaw
import PaperLib.Probability.FunctionalLimit.ContinuousMapping
import Mathlib.Tactic

set_option linter.style.header false

/-! # Mixed rates for the NIG shape triangle at normal truth

The signed coordinate has root-n scale. The other coordinate takes
a square root of the shape and therefore has fourth-root scale. In
scaled moment coordinates the denominator tends to one, including on
the zero-shape part of the limiting law.

## Deviations

This is a transfer theorem from the full scaled moment limit. The
formula uses Lean's total real square root and division outside the
shape region. No finite-sample support assumption is needed.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
namespace Asymptotics.NIGNormalFit
open NIGBoundaryNormalInformation NIGNormalDecision

noncomputable def triangle (n : ℕ) (u : V) : ℝ × ℝ :=
  let T := (u 2)^2 + u 3
  (√(n : ℝ) * (u 2 / sqrt (1 + T)), sqrt (√(n : ℝ)) * sqrt (T / (1 + T)))

private noncomputable def triangleMap (w : V × ℝ) : ℝ × ℝ :=
  let r := w.2 * (w.1 2)^2 + w.1 3
  (w.1 2 / sqrt (1 + w.2 * r), sqrt (r / (1 + w.2 * r)))

private theorem triangleMap_eq (n : ℕ) (u : V) :
    triangleMap (√(n : ℝ) • u, (√(n : ℝ))⁻¹) = triangle n u := by
  rcases n.eq_zero_or_pos with rfl | hn
  · simp [triangleMap,triangle]
  let s := √(n : ℝ)
  have hs : 0 < s := by unfold s; positivity
  have he : s⁻¹ * (s * u 2)^2 + s * u 3 = s * ((u 2)^2 + u 3) := by
    field_simp
  simp only [triangleMap,triangle,PiLp.smul_apply,smul_eq_mul,show √(n : ℝ) = s from rfl,
    he,inv_mul_cancel_left₀ hs.ne',mul_div_assoc,Real.sqrt_mul hs.le]

private theorem triangleMap_cont (z : V) : ContinuousAt triangleMap (z,0) := by
  unfold triangleMap
  fun_prop (disch := simp)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem triangle_limit (m : Mask) (u : ℕ → Ω → V)
    (h : TendstoInDistribution (fun (n : ℕ) ω ↦ √(n : ℝ) • u n ω)
      atTop (fit m) (fun _ ↦ P) law)
    (_hm : ∀ n, AEMeasurable (u n) P) :
    TendstoInDistribution (fun n ω ↦ triangle n (u n ω)) atTop
      (fun z ↦ (fit m z 2, sqrt (fit m z 3))) (fun _ ↦ P) law := by
  have ht : Tendsto (fun n : ℕ ↦ (√(n:ℝ))⁻¹) atTop (𝓝 0) :=
    (Real.tendsto_sqrt_atTop.comp (tendsto_natCast_atTop_atTop (R := ℝ))).inv_tendsto_atTop
  have hm : TendstoInMeasure P (fun (n : ℕ) _ ↦ (√(n : ℝ))⁻¹) atTop (fun _ ↦ 0) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦ ht)
  have hj := h.prodMk_of_tendstoInMeasure_const _ _ _ hm (fun _ ↦ aemeasurable_const)
  have hf : Measurable triangleMap := by unfold triangleMap; fun_prop
  apply (hj.comp_of_ae_continuousAt_eval hf (ae_of_all _ fun z ↦ triangleMap_cont (fit m z))).congr
  · exact fun n ↦ ae_of_all _ fun ω ↦ triangleMap_eq n (u n ω)
  · exact ae_of_all _ fun z ↦ by simp [triangleMap]

end Asymptotics.NIGNormalFit
