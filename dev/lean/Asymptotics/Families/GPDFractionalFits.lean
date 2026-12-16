module

public import Asymptotics.Families.GPDHeldScaleEdge
public import Asymptotics.Families.GPDHeldScaleCenteredJoint
public import Asymptotics.Families.GPDHeldShapeJointSupport
public import Asymptotics.Endpoint.GPDHeld
import all Asymptotics.Endpoint.GPDJointLimit
import all Asymptotics.Endpoint.GPDHeld
import all Asymptotics.Families.GPDHeldScaleEdge
import all Asymptotics.Families.GPDHeldScaleProfile
import all Asymptotics.Families.GPDHeldShapeShift
import all UnivariateML.Family.GPD
import all UnivariateML.Family.LocScaleGPD

set_option linter.style.header false

/-!
# GPD fits at arbitrary width in the fractional regime

The normalized endpoint has width one. Rescaling multiplies threshold
and scale errors by the original width and leaves shape unchanged.

## Deviations

Data are excesses over the true threshold. A free threshold is measured
relative to that origin. These transfers retain the exact maximization
hypotheses of the normalized theorems. They concern −1 < ξ < −1/2.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.GPD UnivariateML.LocScaleGPD

namespace Asymptotics.Endpoint.GPDJoint

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {c α : ℝ}

/-- Feasibility is preserved even at a trial with closed uniform support. -/
private theorem domain_scale {n : ℕ} (x : Fin n → ℝ) (hc : 0 < c) (σ ξ : ℝ) :
    ξ ∈ shapeDomain (fun i ↦ c * x i) (c * σ) ↔ ξ ∈ shapeDomain x σ := by
  simp only [shapeDomain, scaleDomain, mem_ofPred_eq, mul_pos_iff_of_pos_left hc,
    mul_nonneg_iff_of_pos_left hc, mul_le_mul_iff_right₀ hc, mul_left_comm ξ c,
    ← mul_add]

private theorem log_scale {n : ℕ} (x : Fin n → ℝ) (hc : 0 < c) (σ ξ : ℝ)
    (hs : 0 < σ) :
    UnivariateML.GPD.logLik (fun i ↦ c * x i) (c * σ) ξ =
      UnivariateML.GPD.logLik x σ ξ - (n : ℝ) * Real.log c := by
  simp only [UnivariateML.GPD.logLik, UnivariateML.GPD.logDensity,
    Real.log_mul hc.ne' hs.ne', mul_div_mul_left _ _ hc.ne']
  have he : (n : ℝ) * Real.log c = ∑ _ : Fin n, Real.log c := by simp
  rw [he, ← Finset.sum_sub_distrib]
  apply Finset.sum_congr rfl
  intro j _
  ring

private theorem translated_scale {n : ℕ} (x : Fin n → ℝ) (hc : 0 < c) (t : ℝ) :
    (fun i ↦ c * (x i / c - t)) = fun i ↦ x i - c * t := by
  funext i
  rw [mul_sub, mul_div_cancel₀ _ hc.ne']

omit [IsProbabilityMeasure P] in
/-- The log likelihood shifts by a common constant for all feasible
competitors, including nonnegative shapes and the uniform member. -/
theorem normalize_threshold_shape (hc : 0 < c) (ha : 0 < α)
    (s : IIDSample P (scaledTruthLaw c α)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (c / α) M X) :
    HeldScaleThresholdFits (normalizeSample hc s) (1 / α) (normalizedEndpoint c M) X := by
  intro n hn
  filter_upwards [hm n hn] with w hw
  let y : Fin n → ℝ := fun i ↦ s.obs i w
  let z := fun (t : ℝ) (i : Fin n) ↦ y i / c - t
  let m := M.estimate n w / c
  have hs : c * (1 / α) = c / α := by ring
  have he : c * m = M.estimate n w := mul_div_cancel₀ _ hc.ne'
  have hd (t η : ℝ) : η ∈ shapeDomain (fun i ↦ y i - c * t) (c / α) ↔
      η ∈ shapeDomain (z t) (1 / α) := by
    rw [← domain_scale (z t) hc, hs]
    unfold z
    rw [translated_scale y hc]
  have hl (t η : ℝ) :
      UnivariateML.GPD.logLik (fun i ↦ y i - c * t) (c / α) η =
        UnivariateML.GPD.logLik (z t) (1 / α) η - (n : ℝ) * Real.log c := by
    rw [← log_scale (z t) hc _ η (one_div_pos.mpr ha), hs]
    unfold z
    rw [translated_scale y hc]
  refine ⟨(hd m _).mp ?_, ?_⟩
  · rw [he]
    exact hw.1
  intro t η h
  apply (sub_le_sub_iff_right ((n : ℝ) * Real.log c)).mp
  change UnivariateML.GPD.logLik (z t) _ _ - _ ≤
    UnivariateML.GPD.logLik (z m) _ _ - _
  rw [← hl, ← hl, he]
  exact hw.2 _ η ((hd t η).mpr h)

/-- Threshold and shape in physical units with scale held at c / α. -/
theorem threshold_shape_fractional (hc : 0 < c) (ha : 1 < α) (h2 : α < 2)
    (s : IIDSample P (scaledTruthLaw c α)) (M X : EstimatorSequence Ω ℝ)
    (hm : HeldScaleThresholdFits s (c / α) M X) :
    let := isProbabilityMeasure_expMeasure (show 0 < α from zero_lt_one.trans ha)
    let := poissonLaw_probability α
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n : ℝ) * M.estimate n w,
      endpointScale α n * (X.estimate n w + 1 / α))) atTop
      (fun z : ℝ × ℝ ↦ (c * z.1, z.2 / α)) (fun _ ↦ P)
      ((expMeasure α).prod ((poissonLaw α).map (poissonRoot α))) := by
  let := isProbabilityMeasure_expMeasure (show 0 < α from zero_lt_one.trans ha)
  let := poissonLaw_probability α
  have h := heldScale_fractional_centered_joint ha h2 _ _ _
    (normalize_threshold_shape hc (by linarith) s M X hm)
  refine (h.continuous_comp (g := fun z : ℝ × ℝ ↦ (c * z.1, z.2)) (by fun_prop)).congr
    (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  refine Prod.ext ?_ rfl
  dsimp [normalizedEndpoint]
  field_simp

/-- At fixed threshold and scale the reported scalar is shape. -/
def ShapeFits (s : IIDSample P (scaledTruthLaw c α)) (X : EstimatorSequence Ω ℝ) : Prop :=
  Tendsto (fun n ↦ P {w | ¬ (-1 ≤ X.estimate n w ∧
    ∀ η : ℝ, -1 ≤ η → fitLikelihood (fun i : Fin n ↦ s.obs i w) (c / α, η) ≤
      fitLikelihood (fun i : Fin n ↦ s.obs i w) (c / α, X.estimate n w))}) atTop (𝓝 0)

omit [IsProbabilityMeasure P] in
theorem normalize_shape (hc : 0 < c) (ha : 0 < α)
    (s : IIDSample P (scaledTruthLaw c α)) (X : EstimatorSequence Ω ℝ)
    (hm : ShapeFits s X) :
    HeldScaleFitsNormalized (normalizeSample hc s) (shapeOnlyPairEstimator (1 / α) X) := by
  unfold HeldScaleFitsNormalized
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hm
    (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
  intro w hw h
  apply hw
  refine ⟨⟨⟨one_div_pos.mpr ha, h.1⟩, rfl⟩, ?_⟩
  rintro ⟨σ, η⟩ ⟨⟨_, hη⟩, he⟩
  change σ = 1 / α at he
  subst σ
  let y : Fin n → ℝ := fun i ↦ s.obs i w / c
  have hs (t : ℝ) : fitLikelihood (fun i : Fin n ↦ s.obs i w) (c / α, t) =
      fitLikelihood y (1 / α, t) / c ^ n := by
    simpa only [y, mul_div_cancel₀ _ hc.ne', mul_one_div] using
      likelihood_scale_equiv y hc (1 / α, t)
  have hh := h.2 η hη
  rw [hs, hs] at hh
  exact (div_le_div_iff_of_pos_right (pow_pos hc _)).mp hh

theorem shape_fractional (hc : 0 < c) (ha : 1 < α) (h2 : α < 2)
    (s : IIDSample P (scaledTruthLaw c α)) (X : EstimatorSequence Ω ℝ)
    (hm : ShapeFits s X) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n w ↦ endpointScale α n * (X.estimate n w + 1 / α))
      atTop (fun z ↦ poissonRoot α z / α) (fun _ ↦ P) (poissonLaw α) :=
  heldScale_fractional_reportedShape_limit ha h2 _ _
    (normalize_shape hc (zero_lt_one.trans ha) s X hm)

/-- A is the physical support width, so the fitted scale is A / α. -/
def ThresholdWidthFits (s : IIDSample P (scaledTruthLaw c α))
    (M A : EstimatorSequence Ω ℝ) : Prop :=
  Tendsto (fun n ↦ P {w | ¬ (0 < A.estimate n w ∧ ∀ t b, 0 < b →
    fitLikelihood (fun i : Fin n ↦ s.obs i w - t) (unchart b α) ≤
      fitLikelihood (fun i : Fin n ↦ s.obs i w - M.estimate n w)
        (unchart (A.estimate n w) α))}) atTop (𝓝 0)

omit [IsProbabilityMeasure P] in
theorem normalize_threshold_width (hc : 0 < c)
    (s : IIDSample P (scaledTruthLaw c α)) (M A : EstimatorSequence Ω ℝ)
    (hm : ThresholdWidthFits s M A) :
    FreeThresholdHeldShapeFits (normalizeSample hc s)
      (normalizedEndpoint c M) (normalizedEndpoint c A) := by
  unfold FreeThresholdHeldShapeFits
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hm
    (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
  intro w hw h
  apply hw
  refine ⟨div_pos h.1 hc, ?_⟩
  intro t b hb
  let y : Fin n → ℝ := fun i ↦ s.obs i w
  have hs (u v : ℝ) : fitLikelihood (fun i ↦ y i - c * u) (unchart (c * v) α) =
      fitLikelihood (fun i ↦ y i / c - u) (unchart v α) / c ^ n := by
    have hh := likelihood_scale_equiv (fun i ↦ y i / c - u) hc (unchart v α)
    rw [translated_scale y hc] at hh
    simpa only [unchart, mul_div_assoc] using hh
  have he := hs (M.estimate n w / c) (A.estimate n w / c)
  simp only [mul_div_cancel₀ _ hc.ne'] at he
  have hh := h.2 (c * t) (c * b) (mul_pos hc hb)
  change fitLikelihood (fun i ↦ y i - c * t) (unchart (c * b) α) ≤
    fitLikelihood (fun i ↦ y i - M.estimate n w) (unchart (A.estimate n w) α) at hh
  rw [hs, he] at hh
  exact (div_le_div_iff_of_pos_right (pow_pos hc _)).mp hh

/-- The physical scale error is the width error divided by α. -/
theorem scale_fractional (hc : 0 < c) (ha : 1 < α) (h2 : α < 2)
    (s : IIDSample P (scaledTruthLaw c α)) (A : EstimatorSequence Ω ℝ)
    (hm : ScaledHeldShapeFits s A) :
    let := poissonLaw_probability α
    TendstoInDistribution (fun n w ↦ endpointScale α n * (A.estimate n w / α - c / α))
      atTop (fun z ↦ c * poissonRoot α z / α) (fun _ ↦ P) (poissonLaw α) := by
  let := poissonLaw_probability α
  have h := heldShape_poisson_scaled hc ha h2 s A hm
  refine (h.continuous_comp (g := fun z : ℝ ↦ z / α) (by fun_prop)).congr
    (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [Function.comp_apply, ← sub_div, mul_div_assoc]

/-- The threshold error and reported scale error have independent limits. -/
theorem threshold_scale_fractional (hc : 0 < c) (ha : 1 < α) (h2 : α < 2)
    (s : IIDSample P (scaledTruthLaw c α)) (M A : EstimatorSequence Ω ℝ)
    (hm : ThresholdWidthFits s M A) :
    let := isProbabilityMeasure_expMeasure (zero_lt_one.trans ha)
    let := poissonLaw_probability α
    TendstoInDistribution (fun (n : ℕ) w ↦ ((n : ℝ) * M.estimate n w,
      endpointScale α n * (A.estimate n w / α - c / α))) atTop
      (fun z : ℝ × ℝ ↦ (c * z.1, c * z.2 / α)) (fun _ ↦ P)
      ((expMeasure α).prod ((poissonLaw α).map (poissonRoot α))) := by
  let := isProbabilityMeasure_expMeasure (zero_lt_one.trans ha)
  let := poissonLaw_probability α
  have h := held_shape_fractional_joint_limit ha h2 _ _ _
    (normalize_threshold_width hc s M A hm)
  refine (h.continuous_comp (g := fun z : ℝ × ℝ ↦ (c * z.1, c * z.2 / α))
    (by fun_prop)).congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  have ha' := zero_lt_one.trans ha
  apply Prod.ext
  · dsimp [normalizedEndpoint]
    field_simp
  · dsimp [normalizedEndpoint]
    field_simp

end Asymptotics.Endpoint.GPDJoint

end
