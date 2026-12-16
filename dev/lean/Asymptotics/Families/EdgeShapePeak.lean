module

public import Asymptotics.Families.EdgeShapeKernel
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false

/-! # Positive continuous peak for a compactified shape family

The kernel is positive near zero for every shape. One integrable
tail bound covers the entire shape interval. Dominated convergence
allows a fixed exceptional radius at the uniform limit.

## Deviations

Kernel continuity is needed only off radius one. The peak concerns
the positive half-line before scaling either side of the density.
-/

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.ThinEdge.ShapeKernel

variable {K : ℝ → ℝ → ℝ} {m t : ℝ}

private theorem envelope (h : ShapeKernel K m) :
    ∃ g : ℝ → ℝ, Integrable g volume ∧
      ∀ t ∈ Icc 0 m⁻¹, ∀ y ≥ 0, ‖K t y‖ ≤ g y := by
  obtain ⟨C, hC, htail⟩ := h.tail
  refine ⟨fun y ↦ 2 * C * (1 + y ^ 2)⁻¹,
    integrable_inv_one_add_sq.const_mul _, ?_⟩
  intro t ht y hy
  dsimp only
  rw [Real.norm_eq_abs, abs_of_nonneg (h.nonneg t ht y hy), ← div_eq_mul_inv]
  refine (htail t ht y hy).trans ?_
  rw [div_le_div_iff₀ (by positivity) (by positivity)]
  linarith

private theorem kernel_integrable (h : ShapeKernel K m) (ht : t ∈ Icc 0 m⁻¹) :
    IntegrableOn (K t) (Ioi 0) := by
  obtain ⟨g, hi, hg⟩ := h.envelope
  have hm : Antitone (fun y : ℝ ↦ K t (max y 0)) := fun _ _ hxy ↦
    h.decreasing t ht (le_max_right _ _) (le_max_right _ _) (max_le_max_right _ hxy)
  have hm' : AEStronglyMeasurable (K t) (volume.restrict (Ioi 0)) := by
    apply hm.measurable.aestronglyMeasurable.congr
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with y hy
    rw [max_eq_left (le_of_lt hy)]
  refine hi.integrableOn.mono' hm' ?_
  filter_upwards [ae_restrict_mem measurableSet_Ioi] with y hy
  exact hg t ht y (le_of_lt hy)

theorem kernel_mass_pos (h : ShapeKernel K m) (ht : t ∈ Icc 0 m⁻¹) :
    0 < ∫ y in Ioi (0 : ℝ), K t y := by
  have hn : 0 ≤ᵐ[volume.restrict (Ioi (0 : ℝ))] K t := by
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with y hy
    exact h.nonneg t ht y (le_of_lt hy)
  apply (setIntegral_pos_iff_support_of_nonneg_ae hn (h.kernel_integrable ht)).mpr
  have hc : ContinuousWithinAt (K t) (Ioi 0) 0 :=
    (h.cont t ht 0 le_rfl zero_ne_one).comp (f := fun y ↦ (t, y)) (s := Ioi (0 : ℝ)) (x := 0)
      (continuous_const.prodMk continuous_id).continuousWithinAt
      (fun _ hy ↦ ⟨ht, le_of_lt hy⟩)
  have hp : ∀ᶠ y in 𝓝[>] (0 : ℝ), 0 < K t y :=
    hc.eventually (lt_mem_nhds (by rw [h.zero t ht]; exact zero_lt_one))
  obtain ⟨r, hr, hsub⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp hp
  exact lt_of_lt_of_le (isOpen_Ioo.measure_pos volume (nonempty_Ioo.mpr hr))
    (measure_mono fun _ hy ↦ ⟨(show 0 < K t _ from hsub hy).ne', hy.1⟩)

theorem peak_pos (h : ShapeKernel K m) (ht : t ∈ Icc 0 m⁻¹) : 0 < shapePeak K t :=
  inv_pos.mpr (h.kernel_mass_pos ht)

theorem peak_cont (h : ShapeKernel K m) :
    ContinuousOn (shapePeak K) (Icc 0 m⁻¹) := by
  obtain ⟨g, hi, hg⟩ := h.envelope
  intro t ht
  apply Tendsto.inv₀ _ (h.kernel_mass_pos ht).ne'
  apply tendsto_integral_filter_of_dominated_convergence g
  · filter_upwards [self_mem_nhdsWithin] with u hu
    exact (h.kernel_integrable hu).aestronglyMeasurable
  · filter_upwards [self_mem_nhdsWithin] with u hu
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with y hy
    exact hg u hu y (le_of_lt hy)
  · exact hi.integrableOn
  · filter_upwards [ae_restrict_mem measurableSet_Ioi,
      ae_restrict_of_ae (volume.ae_ne (1 : ℝ))] with y hy hy'
    exact (h.cont t ht y (le_of_lt hy) hy').comp
      (f := fun u ↦ (u, y)) (s := Icc 0 m⁻¹) (x := t)
      (continuous_id.prodMk continuous_const).continuousWithinAt
      (fun _ hu ↦ ⟨hu, le_of_lt hy⟩)

end Asymptotics.ThinEdge.ShapeKernel
end
