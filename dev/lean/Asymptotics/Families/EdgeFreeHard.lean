module

public import Asymptotics.Families.EdgeFreePath
public import Asymptotics.Families.EdgeHardPath

set_option linter.style.header false

/-! # The hard branch with free log scale and shape

The capped first depth determines the join and the width is exactly zero.
At every positive trial shape the crossing term vanishes. The joint bulk
expansion thus approximates this random path uniformly in the regular
parameter, almost surely and in probability.

## Deviations

The path is set to zero for early sample sizes at which some trial shape
is nonpositive. For a compact parameter set all trial shapes are eventually
positive. The cap is retained throughout.
-/

@[expose] public section

open Set MeasureTheory Filter Real Topology

namespace Asymptotics.ThinEdge

local notation "E" => JointParam
local notation "op" => Matrix.toEuclideanCLM (n := Fin 2) (𝕜 := ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
  {T : Type*} [MetricSpace T] {N : ℝ → ℝ} {L φ : ℝ → ℝ → ℝ} {c v : ℝ}

section Path

variable (s : IIDSample P ν) (h : Family L c v) (hN : ContinuousOn N (Ioi 0))
  (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0)) (R : ℝ) (κ : C(T, E))

include h hN hφ in
theorem freeGain_hard_cont {n : ℕ} (x : Fin n → ℝ) (D : ℝ)
    (hp : ∀ t, 0 < jointTrial v n (κ t) 1) :
    Continuous (fun t ↦ freeGain L N φ v c x D 0 (κ t)) := by
  have hu := jointTrial_cont v n κ 1
  have hr := jointTrial_cont v n κ 0
  have hN' : Continuous (fun t ↦ N (jointTrial v n (κ t) 1)) := hN.comp_continuous hu hp
  have he (t : T) := h.zero _ (hp t)
  simp only [freeGain, sampleGain, zero_div, add_zero, Real.log_one, mul_zero, div_zero,
    max_self, he, Finset.sum_const_zero, sub_zero]
  apply continuous_finsetSum
  intro i _
  refine ((hN'.sub hr).sub ?_).sub continuous_const
  have hg : Continuous (fun t ↦ max (x i - D / (n * c)) 0 / exp (jointTrial v n (κ t) 0)) :=
    continuous_const.div (Real.continuous_exp.comp hr) (fun _ ↦ (exp_pos _).ne')
  exact hφ.comp_continuous (hu.prodMk hg)
    (fun t ↦ ⟨hp t, div_nonneg (le_max_right _ _) (exp_pos _).le⟩)

noncomputable def freeHardPath (n : ℕ) (ω : Ω) : C(T, ℝ) := by
  classical
  exact if hp : ∀ t, 0 < jointTrial v n (κ t) 1 then
    ⟨_, freeGain_hard_cont h hN hφ κ (fun i : Fin n ↦ s.obs i ω) (capDepth s c R n ω) hp⟩ else 0

theorem freeHardPath_apply {n : ℕ} (hp : ∀ t, 0 < jointTrial v n (κ t) 1) (ω : Ω) (t : T) :
    freeHardPath s h hN hφ R κ n ω t =
      freeGain L N φ v c (fun i : Fin n ↦ s.obs i ω) (capDepth s c R n ω) 0 (κ t) := by
  rw [freeHardPath, dite_eq_left hp]
  rfl

theorem freeHardPath_meas [CompactSpace T] (hφm : Measurable (φ v)) (n : ℕ) :
    AEMeasurable (freeHardPath s h hN hφ R κ n) P := by
  apply ContinuousMap.aemeasurable_iff_eval.mpr
  intro t
  by_cases hp : ∀ t, 0 < jointTrial v n (κ t) 1
  · let q := jointTrial v n (κ t)
    simp only [freeHardPath_apply s h hN hφ R κ hp, freeGain, sampleGain, zero_div,
      add_zero, Real.log_one, mul_zero, div_zero, max_self, h.zero _ (hp t),
      Finset.sum_const_zero, sub_zero]
    apply Finset.aemeasurable_fun_sum
    intro i _
    have hb : Continuous (fun z : ℝ × ℝ ↦
        φ (q 1) (max (z.1 - z.2 / (n * c)) 0 / exp (q 0))) :=
      hφ.comp_continuous (continuous_const.prodMk (show Continuous (fun z : ℝ × ℝ ↦
        max (z.1 - z.2 / (n * c)) 0 / exp (q 0)) by fun_prop))
        (fun z ↦ ⟨hp t, div_nonneg (le_max_right _ _) (exp_pos _).le⟩)
    have hm : Measurable (fun z : ℝ × ℝ ↦ jointGain N φ v z.1 (z.2 / (n * c)) q) :=
      (measurable_const.sub hb.measurable).sub (measurable_const.sub (hφm.comp measurable_fst))
    exact hm.comp_aemeasurable ((s.law i).aemeasurable.prodMk (capDepth_meas s c R n))
  · simp only [freeHardPath, dite_eq_right hp]
    exact aemeasurable_const

end Path

variable [CompactSpace T] (s : IIDSample P (halfLaw (L v) c)) (h : Family L c v)
    (hN : ContinuousOn N (Ioi 0)) (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
    (R : ℝ) (κ : C(T, E)) {f : ℝ → E} {J : Matrix (Fin 2) (Fin 2) ℝ}

theorem freeHardPath_error_ae (hR : 0 < R) (hb : JointExpansion s N φ v c f (op J)) :
    ∀ᵐ ω ∂P, Tendsto (fun n ↦ freeHardPath s h hN hφ R κ n ω -
      field J κ (continuous_const (y := capDepth s c R n ω)) (continuous_const (y := 0))
        (0, normalizedScore s f n ω)) atTop (𝓝 0) := by
  let M := c * R + ‖κ‖
  have hB := mul_pos h.peak hR
  have hM : 0 < M := add_pos_of_pos_of_nonneg hB (norm_nonneg _)
  filter_upwards [hb.approx h.peak hM, sample_pos s] with ω hw hx
  refine Metric.tendsto_nhds.mpr fun ε hε ↦ ?_
  filter_upwards [hw _ (half_pos hε), jointTrial_pos h.shape κ] with n hn hp
  rw [dist_zero_right]
  refine lt_of_le_of_lt ((ContinuousMap.norm_le _ (half_pos hε).le).mpr ?_) (half_lt_self hε)
  intro t
  rw [ContinuousMap.sub_apply, Real.norm_eq_abs, freeHardPath_apply s h hN hφ R κ hp]
  have hm := capDepth_least s h.peak hR n hx
  have h₀ : 0 ≤ capDepth s c R n ω := by
    rcases hm.1 with h' | ⟨i, h'⟩
    · exact h'.symm ▸ hB.le
    · rw [← h', depths]
      exact mul_nonneg (mul_nonneg h.peak.le (Nat.cast_nonneg n)) (hx i).le
  have hd : |capDepth s c R n ω| ≤ M := (abs_of_nonneg h₀).le.trans
    ((hm.2 (mem_insert _ _)).trans (le_add_of_nonneg_right (norm_nonneg _)))
  have hr : ‖κ t‖ ≤ M := (κ.norm_coe_le_norm t).trans (le_add_of_nonneg_left hB.le)
  have he := hn L _ 0 _ hd le_rfl hM.le hr
  simpa only [field, ContinuousMap.coe_mk, ContinuousMap.zero_apply, empirical, div_zero,
    max_self, h.zero _ (hp t), Finset.sum_const_zero, sub_zero] using he

theorem freeHardPath_error [IsProbabilityMeasure P] (hR : 0 < R)
    (hb : JointExpansion s N φ v c f (op J)) (hφm : Measurable (φ v)) (hf : Measurable f) :
    TendstoInMeasure P (fun n ω ↦ freeHardPath s h hN hφ R κ n ω -
      field J κ (continuous_const (y := capDepth s c R n ω)) (continuous_const (y := 0))
        (0, normalizedScore s f n ω)) atTop 0 := by
  refine tendstoInMeasure_of_tendsto_ae ?_ (freeHardPath_error_ae s h hN hφ R κ hR hb)
  intro n
  have hs : AEMeasurable (normalizedScore s f n) P := by
    unfold normalizedScore
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦
      hf.comp_aemeasurable (s.law i).aemeasurable).const_smul (sqrt (n : ℝ))⁻¹
  refine AEMeasurable.aestronglyMeasurable
    ((freeHardPath_meas s h hN hφ R κ hφm n).sub ?_)
  apply ContinuousMap.aemeasurable_iff_eval.mpr
  intro t
  have hm : Measurable (fun z : ℝ × E ↦
      field J κ (continuous_const (y := z.1)) (continuous_const (y := 0)) (0, z.2) t) := by
    simp only [field, ContinuousMap.coe_mk, ContinuousMap.zero_apply]
    fun_prop
  exact hm.comp_aemeasurable ((capDepth_meas s c R n).prodMk hs)

end Asymptotics.ThinEdge

end
