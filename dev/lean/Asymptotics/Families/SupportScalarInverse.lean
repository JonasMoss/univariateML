module

public import Asymptotics.Families.SupportExtremePlugIn
import Mathlib.Analysis.Calculus.InverseFunctionTheorem.Deriv

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.SupportScalarInverse

/-- Measurable extension of the scalar local inverse, with derivative and
the exact right inverse property on a neighborhood of the true moment. -/
theorem exists_inverse {f : ℝ→ℝ} {x D : ℝ} (hf : HasStrictDerivAt f D x) (hD : D≠0) :
    ∃ g : ℝ→ℝ, Measurable g ∧ HasDerivAt g D⁻¹ (f x) ∧ g (f x)=x ∧
      (∀ᶠ y in 𝓝 (f x), f (g y)=y) := by
  classical
  let H := hf.hasStrictFDerivAt_equiv hD
  let e := H.toOpenPartialHomeomorph f
  let g := e.target.piecewise e.symm (fun _ ↦ x)
  have hx : x∈e.source := H.mem_toOpenPartialHomeomorph_source
  have hfx : f x∈e.target := H.image_mem_toOpenPartialHomeomorph_target
  have hcont : Measurable g :=
    e.continuousOn_symm.measurable_piecewise continuousOn_const e.open_target.measurableSet
  have he : g=ᶠ[𝓝 (f x)] hf.localInverse f D x hD := by
    filter_upwards [e.open_target.mem_nhds hfx] with y hy
    exact Set.piecewise_eq_of_mem _ _ _ hy
  have hg := (hf.to_localInverse hD).hasDerivAt.congr_of_eventuallyEq he
  have hzero : g (f x)=x := by
    change e.target.piecewise e.symm (fun _ ↦ x) (f x)=x
    rw [Set.piecewise_eq_of_mem _ _ _ hfx]
    exact e.left_inv hx
  refine ⟨g,hcont,hg,hzero,?_⟩
  filter_upwards [e.open_target.mem_nhds hfx] with y hy
  rw [show g y=e.symm y from Set.piecewise_eq_of_mem _ _ _ hy]
  exact e.right_inv hy

/-- Root-n moment convergence implies the estimator lies in every fixed
neighborhood with probability tending to one. -/
theorem neighborhood_probability {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {m : ℕ→Ω→ℝ} {x : ℝ}
    (ht : BoundedInProbability P (fun (n : ℕ) w ↦ sqrt (n:ℝ)*(m n w-x)))
    {s : Set ℝ} (hs : s∈𝓝 x) :
    Tendsto (fun n ↦ P {w | m n w∉s}) atTop (𝓝 0) := by
  obtain ⟨δ,hδ,hball⟩ := Metric.mem_nhds_iff.mp hs
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  obtain ⟨R,hR,hT⟩ := ht η hη
  have hsc : Tendsto (fun n : ℕ ↦ sqrt (n:ℝ)) atTop atTop :=
    tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop
  filter_upwards [hT,hsc.eventually (eventually_gt_atTop (R/δ))] with n hT hsc
  apply (measure_mono ?_).trans_lt hT
  intro w hw
  have hh : δ≤|m n w-x| := by
    by_contra! h
    exact hw (hball (by simpa [Metric.mem_ball,Real.dist_eq] using h))
  change R<‖sqrt (n:ℝ)*(m n w-x)‖
  rw [Real.norm_eq_abs,abs_mul,abs_of_nonneg (sqrt_nonneg _)]
  have hlt := (div_lt_iff₀ hδ).mp hsc
  exact hlt.trans_le (by simpa [mul_comm] using mul_le_mul_of_nonneg_left hh (sqrt_nonneg (n:ℝ)))

end Asymptotics.SupportScalarInverse
