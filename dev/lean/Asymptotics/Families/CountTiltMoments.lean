module

public import Asymptotics.Families.CountTiltPoisson
import Mathlib.MeasureTheory.Integral.Bochner.SumMeasure

set_option linter.style.header false

/-! # Differentiating shifted moments of count weights

## Deviations

Differentiation of a shifted sum requires summability of the corresponding
weighted bounds. Each shift is treated separately.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory InnerProductSpace RealInnerProductSpace
open scoped NNReal ENNReal InnerProductSpace

namespace Asymptotics.CountTilt

noncomputable section

variable {d : ℕ} {p : V d} {U : Set (V d)} {A : ℕ → Jet (V d)}

theorem gradient_ratio {μ : Measure ℕ} [IsProbabilityMeasure μ]
    {ℓ : ℕ → V d → ℝ} (h : Regular μ p U (relative p A) ℓ)
    (hpos : ∀ k, 0 < (A k).val p)
    (v : V d) (hv : ∀ k, ⟪score μ (relative p A) k p, v⟫_ℝ = 0) :
    ∃ c : ℝ, ∀ k, ⟪(A k).grad p, v⟫_ℝ = c * (A k).val p := by
  refine ⟨⟪∫ k, (relative p A k).grad p ∂μ, v⟫_ℝ,fun k ↦ ?_⟩
  have he := hv k
  rw [h.score_at,inner_sub_left,sub_eq_zero] at he
  rw [← he]
  change _ = ⟪((A k).val p)⁻¹ • (A k).grad p, v⟫_ℝ * (A k).val p
  rw [real_inner_smul_left]
  field_simp [(hpos k).ne']

theorem sum_deriv (ho : IsOpen U) (hp : p ∈ U) (h : ∀ k, Valid p U (A k))
    {w : ℕ → ℝ} (hw : ∀ k, 0 ≤ w k) (j : ℕ)
    (hs : Summable (fun k ↦ w k * (A (k + j)).bound))
    {F : V d → ℝ} (hf : ∀ q ∈ U, HasSum (fun k ↦ w k * (A (k + j)).val q) (F q))
    (hpos : ∀ q ∈ U, 0 < F q) (v : V d)
    {c : ℝ} (hc : ∀ k, ⟪(A k).grad p, v⟫_ℝ = c * (A k).val p) :
    HasDerivAt (fun t : ℝ ↦ F (p + t • v)) (c * F p) 0 := by
  let J := fun k ↦ (A (k + j)).scale (w k)
  let ν : Measure ℕ := Measure.count
  have hJ : Family ν p U J := by
    refine ⟨ae_of_all _ fun k ↦ (h _).scale (hw k),?_,
      fun _ _ ↦ Measurable.of_discrete.aestronglyMeasurable,
      fun _ _ ↦ Measurable.of_discrete.aestronglyMeasurable,
      fun _ _ ↦ Measurable.of_discrete.aestronglyMeasurable,
      fun _ _ ↦ Measurable.of_discrete.aestronglyMeasurable⟩
    exact integrable_count_iff.mpr hs.norm
  have he (q : V d) (hq : q ∈ U) : (marginal ν J).val q = F q := by
    change (∫ k, (J k).val q ∂ν) = F q
    rw [integral_countable (hJ.val_i hq)]
    simpa [ν,measureReal_def,J,Jet.scale] using (hf q hq).tsum_eq
  have hV := hJ.marginal_valid ho hp (fun q hq ↦ by rw [he q hq]; exact hpos q hq)
  have hd := (hV.dv p hp).congr_of_eventuallyEq
    (show F =ᶠ[𝓝 p] (marginal ν J).val from
      (Filter.eventually_of_mem (ho.mem_nhds hp) fun q hq ↦ (he q hq).symm))
  have hr : HasDerivAt (fun t : ℝ ↦ p + t • v) v 0 := by
    simpa using (((hasDerivAt_id' (0:ℝ)).smul_const v).const_add p)
  have hd' := hd.comp_hasDerivAt_of_eq (0:ℝ) hr (by simp)
  have he' : ⟪(marginal ν J).grad p, v⟫_ℝ = c*F p := by
    rw [real_inner_comm v,← he p hp,marginal,← integral_inner (hJ.grad_i hp),← integral_const_mul]
    apply integral_congr_ae
    refine ae_of_all _ fun k ↦ ?_
    simp only [J,Jet.scale,real_inner_smul_left,real_inner_comm _ v]
    rw [hc]
    ring
  rw [innerSL_apply_apply, he'] at hd'
  exact hd'

end
end Asymptotics.CountTilt
end
