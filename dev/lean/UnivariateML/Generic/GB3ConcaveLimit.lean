module

public import Mathlib.Analysis.Convex.Function
public import Mathlib.Analysis.Normed.Module.Basic
public import Mathlib.Topology.MetricSpace.ProperSpace
public import Mathlib.Topology.Sequences

import Mathlib.Tactic

/-!
# Localization of concave objectives at a strict limiting maximizer
-/

@[expose] public section

open Set Filter
open scoped Topology

namespace UnivariateML.GB3ConcaveLimit

/-- Local sequential convergence and concavity force every sequence
reaching the strict limiting maximum to converge in parameter space. -/
theorem tends_to_strict_max {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    [ProperSpace E] {D : Set E} {f : ℕ → E → ℝ} {g : E → ℝ} {z : E}
    (hD : IsOpen D) (hz : z ∈ D) (hc : ∀ j, ConcaveOn ℝ D (f j))
    (hmax : ∀ y ∈ D, y ≠ z → g y < g z)
    (htrace : ∀ (φ : ℕ → ℕ), StrictMono φ → ∀ (v : ℕ → E) (y : E),
      (∀ j, v j ∈ D) → y ∈ D → Tendsto v atTop (𝓝 y) →
      Tendsto (fun j ↦ f (φ j) (v j)) atTop (𝓝 (g y)))
    {v : ℕ → E} (hv : ∀ j, v j ∈ D)
    (hval : ∀ L < g z, ∀ᶠ j in atTop, L ≤ f j (v j)) :
    Tendsto v atTop (𝓝 z) := by
  obtain ⟨δ,hδ,hδ'⟩ := Metric.isOpen_iff.mp hD z hz
  apply Metric.tendsto_nhds.mpr
  intro ε hε
  by_contra h
  have hf : ∃ᶠ j in atTop, ε ≤ dist (v j) z := by
    simpa only [not_le, Filter.Frequently] using h
  obtain ⟨φ,hφ,hφ'⟩ := extraction_of_frequently_atTop hf
  let ρ := min (δ/2) ε
  have hρ : 0 < ρ := lt_min (half_pos hδ) hε
  have hρ' : ρ < δ := (min_le_left _ _).trans_lt (half_lt_self hδ)
  let t := fun j ↦ ρ / dist (v (φ j)) z
  have hd (j : ℕ) : 0 < dist (v (φ j)) z := hε.trans_le (hφ' j)
  have ht (j : ℕ) : 0 < t j := div_pos hρ (hd j)
  have ht' (j : ℕ) : t j ≤ 1 :=
    (div_le_one (hd j)).mpr ((min_le_right _ _).trans (hφ' j))
  let w := fun j ↦ (1-t j) • z + t j • v (φ j)
  have hw (j : ℕ) : w j ∈ Metric.sphere z ρ := by
    rw [Metric.mem_sphere, dist_eq_norm]
    have he : w j - z = t j • (v (φ j) - z) := by
      simp only [w,sub_smul,one_smul,smul_sub]
      abel
    rw [he,norm_smul,Real.norm_eq_abs,abs_of_pos (ht j),← dist_eq_norm]
    exact div_mul_cancel₀ _ (hd j).ne'
  have hSphere : Metric.sphere z ρ ⊆ D := fun _ hy ↦ hδ'
    (Metric.mem_ball.mpr ((Metric.mem_sphere.mp hy).trans_lt hρ'))
  obtain ⟨y,hy,ψ,hψ,hy'⟩ := (isCompact_sphere z ρ).tendsto_subseq hw
  have hmine : y ≠ z := by
    intro he
    rw [he,Metric.mem_sphere,dist_self] at hy
    exact hρ.ne' hy.symm
  have hsmall := hmax y (hSphere hy) hmine
  obtain ⟨L,hLy,hLz⟩ := exists_between hsmall
  let σ := φ ∘ ψ
  have hσ : StrictMono σ := hφ.comp hψ
  have htrace₁ := htrace σ hσ (w ∘ ψ) y (fun j ↦ hSphere (hw (ψ j))) (hSphere hy) hy'
  have htrace₂ := htrace σ hσ (fun _ ↦ z) z (fun _ ↦ hz) hz tendsto_const_nhds
  have hval' := hσ.tendsto_atTop.eventually (hval L hLz)
  obtain ⟨j,hj,hjz,hjy⟩ := (hval'.and
    ((htrace₂.eventually (Ioi_mem_nhds hLz)).and
      (htrace₁.eventually (Iio_mem_nhds hLy)))).exists
  have H := (hc (σ j)).2 hz (hv (σ j)) (sub_nonneg.mpr (ht' (ψ j))) (ht (ψ j)).le
    (by ring : 1-t (ψ j)+t (ψ j)=1)
  change (1-t (ψ j)) * f (σ j) z + t (ψ j) * f (σ j) (v (σ j)) ≤ f (σ j) (w (ψ j)) at H
  have he₁ := mul_le_mul_of_nonneg_left hjz.le (sub_nonneg.mpr (ht' (ψ j)))
  have he₂ := mul_le_mul_of_nonneg_left hj (ht (ψ j)).le
  change f (σ j) (w (ψ j)) < L at hjy
  linarith only [H,he₁,he₂,hjy]

end UnivariateML.GB3ConcaveLimit

end
