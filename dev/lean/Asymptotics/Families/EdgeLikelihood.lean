module

public import Asymptotics.Families.EdgeApprox

set_option linter.style.header false

/-! # The held-shape sample likelihood as a random continuous function

The local trials may be parametrized by any compact metric space.
We prove continuity in the trial and measurability in the data before
transferring the approximating Gaussian and Poisson limit in sup norm.

## Deviations

A continuous field of likelihoods here uses positive widths. The uniform
error comparison also applies to admissible hard trials, but a compact
positive-width space cannot represent that change in support.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Filter Real Topology
namespace Asymptotics.ThinEdge
open HalfFacePathLaw HalfPoissonFiniteLaw

local notation "E" => EuclideanSpace ℝ (Fin 1)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {ν : Measure ℝ}
  {T : Type*} [MetricSpace T] {D A : T → ℝ} {φ f : ℝ → ℝ}
  {L : ℝ → ℝ → ℝ} {c v I R : ℝ}

noncomputable def heldPath (s : IIDSample P ν) (h : Family L c v)
    (hφ : Continuous φ) (η : C(T, E)) (hD : Continuous D) (hA : Continuous A)
    (ha : ∀ t, 0 < A t) (n : ℕ) (ω : Ω) : C(T, ℝ) where
  toFun t := heldGain (L v) φ c (fun i : Fin n ↦ s.obs i ω) (D t) (A t) (η t 0)
  continuous_toFun := by
    by_cases hn : n = 0
    · subst n
      simp only [heldGain, sampleGain, Nat.cast_zero, zero_mul, Finset.univ_eq_empty,
        Finset.sum_empty, sub_zero]
      exact continuous_const
    have hn' : 0 < (n : ℝ) := by positivity
    have hl := h.cont
    have ht : Continuous (fun t ↦ η t 0) :=
      (PiLp.continuous_apply 2 (fun _ : Fin 1 ↦ ℝ) 0).comp η.continuous
    unfold heldGain sampleGain broadGain
    fun_prop (disch := intros t; have := ha t; positivity)

variable [CompactSpace T]

theorem heldPath_meas (s : IIDSample P ν) (h : Family L c v)
    (hφ : Continuous φ) (η : C(T, E)) (hD : Continuous D) (hA : Continuous A)
    (ha : ∀ t, 0 < A t) (n : ℕ) :
    AEMeasurable (heldPath s h hφ η hD hA ha n) P := by
  apply ContinuousMap.aemeasurable_iff_eval.mpr
  intro t
  have hm : Measurable (fun x : Fin n → ℝ ↦ heldGain (L v) φ c x (D t) (A t) (η t 0)) := by
    have hl := h.cont.measurable
    have hp := hφ.measurable
    unfold heldGain sampleGain broadGain
    fun_prop
  exact hm.comp_aemeasurable (AEMeasurable.of_eval fun i ↦ (s.law i).aemeasurable)


theorem Family.held_limit [IsProbabilityMeasure P] (h : Family L c v)
    (s : IIDSample P (halfLaw (L v) c)) (hφ : Continuous φ)
    (hb : BroadExpansion s φ f c I)
    (hs : ScoreMoments (halfLaw (L v) c) (scalarScore f) (scalarInfo I)) (hR : 0 < R)
    (η : C(T, E)) (hD : Continuous D) (hA : Continuous A)
    (ha : ∀ t, 0 < A t) (hcap : ∀ t, D t ≤ c * R) :
    let g := crossingMark c h.joint hD hA continuous_const ha (fun _ ↦ h.shape)
    let _ := compound_probability (c := c) hR
      (crossingMark_cont c h.joint hD hA continuous_const ha (fun _ ↦ h.shape)).measurable
    TendstoInDistribution (heldPath s h hφ η hD hA ha) atTop
      (field (scalarInfo I) η hD hA) (fun _ ↦ P)
      ((compound c R g).prod (multivariateGaussian 0 (scalarInfo I))) := by
  let _ := compound_probability (c := c) hR
    (crossingMark_cont c h.joint hD hA continuous_const ha (fun _ ↦ h.shape)).measurable
  have hw := h.field_limit s hs hR η hD hA continuous_const ha (fun _ ↦ h.shape) hcap
  have hy := heldPath_meas s h hφ η hD hA ha
  refine tendstoInDistribution_of_tendstoInMeasure_sub _ _ hw ?_ hy
  refine tendstoInMeasure_of_tendsto_ae
    (fun n ↦ ((hy n).sub (hw.forall_aemeasurable n)).aestronglyMeasurable) ?_
  let d : C(T, ℝ) := ⟨D, hD⟩
  let a : C(T, ℝ) := ⟨A, hA⟩
  let M := 1 + ‖d‖ + ‖a‖ + ‖η‖
  have hM : 0 < M := by unfold M; positivity
  filter_upwards [hb.approx h.peak hM] with ω hω
  refine Metric.tendsto_nhds.mpr fun ε he ↦ ?_
  filter_upwards [hω _ (half_pos he)] with n hn
  rw [Pi.zero_apply, dist_zero_right]
  refine lt_of_le_of_lt ((ContinuousMap.norm_le _ (half_pos he).le).mpr ?_) (half_lt_self he)
  intro t
  have hd : |D t| ≤ M := by
    have hz : |D t| ≤ ‖d‖ := d.norm_coe_le_norm t
    unfold M
    linarith [norm_nonneg a, norm_nonneg η]
  have ha' : A t ≤ M := by
    have hz : |A t| ≤ ‖a‖ := a.norm_coe_le_norm t
    unfold M
    linarith [le_abs_self (A t), norm_nonneg d, norm_nonneg η]
  have hr : |η t 0| ≤ M := by
    have hz : |η t 0| ≤ ‖η‖ := (PiLp.norm_apply_le (η t) 0).trans (η.norm_coe_le_norm t)
    unfold M
    linarith [norm_nonneg d, norm_nonneg a]
  simp only [Pi.sub_apply, ContinuousMap.sub_apply, Real.norm_eq_abs]
  rw [field_apply h]
  exact hn (L v) (D t) (A t) (η t) hd (ha t).le ha' hr

end Asymptotics.ThinEdge
