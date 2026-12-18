module

public import Asymptotics.Families.SupportMixed
import all Asymptotics.Threshold.JumpJoint

set_option linter.style.header false

/-!
# Separating a rare endpoint from a score at a different scale

A locally bounded score, multiplied by a bounded converging sequence,
satisfies the rare-window hypothesis even if the score has no variance.

## Deviations

Only a scalar score is treated here. The score limit itself is an input
to the separate joint convergence theorem.
-/

public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
namespace Asymptotics.SupportMixed

theorem rareRows_of_bound {ν : Measure ℝ} [IsProbabilityMeasure ν]
    {c α : ℝ} (h : Edge.EdgeLaw ν c α) {f : ℝ → ℝ} (hf : Measurable f)
    {b C : ℝ} (hb : 0 < b) (hC : ∀ x ≤ b, |f x| ≤ C)
    {k : ℕ → ℝ} {l : ℝ} (hk : Tendsto k atTop (𝓝 l)) :
    RareRows ν c α (fun n x ↦ k n * f x) := by
  intro M hM u g
  let B (n : ℕ) := Iic (M / Edge.scale c α n)
  let a n := ∫ y, g n y ∂ν
  let S (n : ℕ) (x : ℝ) := ⟪k n * f x,u⟫
  have hs (n : ℕ) : Measurable (S n) := by unfold S; fun_prop
  have hm : Tendsto a atTop (𝓝 1) := by
    have H : Tendsto a atTop (𝓝 (∫ _ : ℝ, (1:ℂ) ∂ν)) := by
      apply tendsto_integral_filter_of_norm_le_const
      · exact Eventually.of_forall fun n ↦
          (Threshold.scoreChar_measurable 1 (hs n) n).aestronglyMeasurable
      · exact ⟨1,Eventually.of_forall fun n ↦ ae_of_all _ fun x ↦
          (Threshold.scoreChar_norm 1 (S n) n x).le⟩
      · apply ae_of_all
        intro x
        have hx := Threshold.sqrt_inv_tendsto.mul
          (((hk.mul_const (f x)).inner (tendsto_const_nhds (x := u)) (𝕜 := ℝ)).inner
            (tendsto_const_nhds (x := (1:ℝ))) (𝕜 := ℝ))
        rw [zero_mul] at hx
        have hc := (Complex.continuous_ofReal.continuousAt.tendsto.comp hx).mul_const Complex.I
        simpa only [Complex.ofReal_zero,zero_mul,Complex.exp_zero] using!
          Complex.continuous_exp.continuousAt.tendsto.comp hc
    simpa using H
  have hmean := (hm.sub (tendsto_const_nhds (x := (1:ℂ)))).norm
  rw [sub_self,norm_zero] at hmean
  have ht := (((Threshold.sqrt_inv_tendsto.mul hk.norm).mul_const C).mul_const ‖u‖).add hmean
  rw [zero_mul,zero_mul,zero_mul,zero_add] at ht
  have H := (Edge.scaled_tail h M hM).mul ht
  rw [mul_zero] at H
  have hb' : Tendsto (fun n ↦ M / Edge.scale c α n) atTop (𝓝 0) := by
    simpa [div_eq_mul_inv] using (Edge.scale_tendsto h).inv_tendsto_atTop.const_mul M
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds H
    (Eventually.of_forall fun n ↦
      mul_nonneg (Nat.cast_nonneg _) (integral_nonneg fun _ ↦ norm_nonneg _))
  filter_upwards [hb'.eventually (Iic_mem_nhds hb)] with n hn
  let D := (√(n:ℝ))⁻¹ * ‖k n‖ * C * ‖u‖ + ‖a n - 1‖
  have hbound : (∫ x in B n, ‖g n x - a n‖ ∂ν) ≤ ∫ _ in B n, D ∂ν := by
    apply integral_mono_ae
    · exact ((Threshold.scoreChar_integrable (ν := ν) 1 (hs n) n).sub
        (integrable_const (a n))).norm.integrableOn
    · exact integrable_const _
    filter_upwards [ae_restrict_mem (μ := ν) measurableSet_Iic] with x hx
    change ‖g n x - a n‖ ≤ D
    rw [show g n x - a n = (g n x - 1) - (a n - 1) by ring]
    refine (norm_sub_le _ _).trans (add_le_add_left ?_ _)
    refine (Threshold.scoreChar_bound 1 (S n) n x).trans ?_
    rw [norm_one,mul_one]
    have hS := norm_inner_le_norm (𝕜 := ℝ) (k n * f x) u
    rw [norm_mul,Real.norm_eq_abs (f x)] at hS
    have hS' := hS.trans (mul_le_mul_of_nonneg_right
      (mul_le_mul_of_nonneg_left (hC x (le_trans hx hn)) (norm_nonneg _)) (norm_nonneg _))
    exact (mul_le_mul_of_nonneg_left hS' (by positivity : 0 ≤ (√(n:ℝ))⁻¹)).trans_eq (by ring)
  rw [setIntegral_const,smul_eq_mul] at hbound
  rw [mul_assoc (n:ℝ)]
  exact mul_le_mul_of_nonneg_left hbound (Nat.cast_nonneg _)

end Asymptotics.SupportMixed
end
