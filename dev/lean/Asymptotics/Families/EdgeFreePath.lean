module

public import Asymptotics.Families.EdgeJointApprox

set_option linter.style.header false

/-! # Continuous likelihood paths with local scale and shape

A compact set of regular trials lies in the positive shape region for
all sufficiently large sample sizes. Before that happens we return a
constant zero path. The crossing loss and the shifted broad loss are
only evaluated at nonnegative residuals.

## Deviations

These paths use positive widths. We assume measurability of the broad
loss at truth on the whole line because the unshifted sample term is
evaluated before clipping.
-/

@[expose] public section

open Set MeasureTheory Filter Real Topology

namespace Asymptotics.ThinEdge

local notation "E" => JointParam

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
  {T : Type*} [MetricSpace T] {D A : T → ℝ} {N : ℝ → ℝ}
  {L φ : ℝ → ℝ → ℝ} {c v : ℝ}

theorem jointTrial_cont (v : ℝ) (n : ℕ) (η : C(T, E)) (i : Fin 2) :
    Continuous (fun t ↦ jointTrial v n (η t) i) := by
  apply (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) i).comp
  unfold jointTrial
  fun_prop

theorem jointTrial_pos [CompactSpace T] (hv : 0 < v) (η : C(T, E)) :
    ∀ᶠ n : ℕ in atTop, ∀ t, 0 < jointTrial v n (η t) 1 := by
  have ht : Tendsto (fun n : ℕ ↦ ‖η‖ / sqrt n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  filter_upwards [ht.eventually (gt_mem_nhds hv)] with n hn t
  have hb : |η t 1 / sqrt n| < v := by
    rw [abs_div, abs_of_nonneg (sqrt_nonneg _)]
    exact lt_of_le_of_lt (div_le_div_of_nonneg_right
      ((PiLp.norm_apply_le (η t) 1).trans (η.norm_coe_le_norm t)) (sqrt_nonneg _)) hn
  rw [jointTrial_one]
  linarith only [(abs_lt.mp hb).1]

variable (s : IIDSample P ν) (h : Family L c v) (hN : ContinuousOn N (Ioi 0))
  (hφ : ContinuousOn (Function.uncurry φ) (Ioi 0 ×ˢ Ici 0))
  (η : C(T, E)) (hD : Continuous D) (hA : Continuous A) (ha : ∀ t, 0 < A t)

include h hN hφ hD hA ha in
theorem freeGain_cont {n : ℕ} (x : Fin n → ℝ)
    (hp : ∀ t, 0 < jointTrial v n (η t) 1) :
    Continuous (fun t ↦ freeGain L N φ v c x (D t) (A t) (η t)) := by
  by_cases hn : n = 0
  · subst n
    simp only [freeGain, sampleGain, Nat.cast_zero, zero_mul, Finset.univ_eq_empty,
      Finset.sum_empty, sub_zero]
    exact continuous_const
  have hn' : 0 < (n : ℝ) := by positivity
  have hu := jointTrial_cont v n η 1
  have hr := jointTrial_cont v n η 0
  have hN' : Continuous (fun t ↦ N (jointTrial v n (η t) 1)) :=
    hN.comp_continuous hu hp
  have hb (i : Fin n) : Continuous (fun t ↦ jointGain N φ v (x i) (D t / (n * c))
      (jointTrial v n (η t))) := by
    refine ((hN'.sub hr).sub ?_).sub continuous_const
    have hg : Continuous (fun t ↦
        max (x i - D t / (n * c)) 0 / exp (jointTrial v n (η t) 0)) :=
      ((continuous_const.sub (hD.div_const _)).max continuous_const).div
        (Real.continuous_exp.comp hr) (fun _ ↦ (exp_pos _).ne')
    exact hφ.comp_continuous (hu.prodMk hg)
      (fun t ↦ ⟨hp t, div_nonneg (le_max_right _ _) (exp_pos _).le⟩)
  have hs (i : Fin n) : Continuous (fun t ↦ L (jointTrial v n (η t) 1)
      (max ((D t - c * n * x i) / A t) 0)) :=
    (crossingMark (c * n) h.joint hD hA hu ha hp (x i)).continuous
  unfold freeGain sampleGain
  refine ((continuous_finsetSum _ (fun i _ ↦ hb i)).sub ?_).sub
    (continuous_finsetSum _ (fun i _ ↦ hs i))
  refine continuous_const.mul (Continuous.log (continuous_const.add
    (hA.div (continuous_const.mul (Real.continuous_exp.comp hr)) (fun _ ↦ by positivity))) ?_)
  intro t
  have := ha t
  positivity

noncomputable def freePath (n : ℕ) (ω : Ω) : C(T, ℝ) := by
  classical
  exact if hp : ∀ t, 0 < jointTrial v n (η t) 1 then
    ⟨_, freeGain_cont h hN hφ η hD hA ha (fun i : Fin n ↦ s.obs i ω) hp⟩ else 0

theorem freePath_apply {n : ℕ} (hp : ∀ t, 0 < jointTrial v n (η t) 1) (ω : Ω) (t : T) :
    freePath s h hN hφ η hD hA ha n ω t =
      freeGain L N φ v c (fun i : Fin n ↦ s.obs i ω) (D t) (A t) (η t) := by
  rw [freePath, dite_eq_left hp]
  rfl

theorem freePath_meas [CompactSpace T] (hφm : Measurable (φ v)) (n : ℕ) :
    AEMeasurable (freePath s h hN hφ η hD hA ha n) P := by
  apply ContinuousMap.aemeasurable_iff_eval.mpr
  intro t
  by_cases hp : ∀ t, 0 < jointTrial v n (η t) 1
  · let q := jointTrial v n (η t)
    have hm : Measurable (fun x : Fin n → ℝ ↦ freeGain L N φ v c x (D t) (A t) (η t)) := by
      have hb (i : Fin n) : Continuous (fun x : Fin n → ℝ ↦
          φ (q 1) (max (x i - D t / (n * c)) 0 / exp (q 0))) :=
        hφ.comp_continuous (continuous_const.prodMk (show Continuous (fun x : Fin n → ℝ ↦
          max (x i - D t / (n * c)) 0 / exp (q 0)) by fun_prop))
          (fun x ↦ ⟨hp t, div_nonneg (le_max_right _ _) (exp_pos _).le⟩)
      have he (i : Fin n) : Continuous (fun x : Fin n → ℝ ↦
          L (q 1) (max ((D t - c * n * x i) / A t) 0)) :=
        h.joint.comp_continuous (continuous_const.prodMk (show Continuous (fun x : Fin n → ℝ ↦
          max ((D t - c * n * x i) / A t) 0) by fun_prop))
          (fun x ↦ ⟨hp t, le_max_right _ _⟩)
      unfold freeGain sampleGain jointGain
      exact ((Finset.measurable_fun_sum _ fun i _ ↦
        ((measurable_const.sub (hb i).measurable).sub
          (measurable_const.sub (hφm.comp (measurable_pi_apply i))))).sub measurable_const).sub
          (Finset.measurable_fun_sum _ fun i _ ↦ (he i).measurable)
    simp only [freePath_apply s h hN hφ η hD hA ha hp]
    exact hm.comp_aemeasurable (AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable)
  · simp only [freePath, dite_eq_right hp]
    exact aemeasurable_const

end Asymptotics.ThinEdge
