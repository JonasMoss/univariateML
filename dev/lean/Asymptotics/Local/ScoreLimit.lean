module

public import Asymptotics.Local.OneBound
public import Asymptotics.Face.BoundProbability

set_option linter.style.header false

/-!
# Score limits from a relative remainder at the fitted parameter

A score expansion evaluated at a fitted parameter can suffice even when
no fixed neighbourhood of the truth works for every observation. For a
root the inverse information gives the asymptotic linear representation.
A variational inequality on one halfspace instead gives the projected
Gaussian law and the limiting probability of exact contact.

## Deviations

The score expansion and the first-order optimality conditions are hypotheses.
These pointwise results neither construct a fit nor establish its optimality.
-/

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix

namespace Asymptotics

variable {d : ℕ} {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X}

local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (n := Fin d) (𝕜 := ℝ)

variable {f : X → EuclideanSpace ℝ (Fin d)} {J : Matrix (Fin d) (Fin d) ℝ}

/-- A first-order approximation by the projected inverse-information score.
A perturbation vanishing in probability also recovers exact contact. -/
theorem score_bound_approx (s : IIDSample P ν) (mom : ScoreMoments ν f J)
    (m : EstimatorSequence Ω E) {t : E}
    {g : ℕ → Ω → E}
    (hr : ∀ ε > (0 : ℝ), Tendsto (fun n ↦ P {ω |
      ¬ ‖g n ω - (normalizedScore s f n ω - op J (rootNError m.estimate t n ω))‖ ≤
        ε * ‖rootNError m.estimate t n ω‖}) atTop (𝓝 0))
    (v : E) (hv : v ≠ 0)
    (hvi : Tendsto (fun n ↦ P {ω | ¬ (0 ≤ ⟪v, rootNError m.estimate t n ω⟫ ∧
      ∀ y : E, 0 ≤ ⟪v, y⟫ → ⟪g n ω, y - rootNError m.estimate t n ω⟫ ≤ 0)}) atTop (𝓝 0)) :
    let x := rootNError m.estimate t
    let b := fun n ω ↦ op J⁻¹ (normalizedScore s f n ω)
    TendstoInMeasure P (fun n ω ↦ x n ω - Face.project v (op J⁻¹ v) (b n ω))
      atTop (fun _ ↦ 0) ∧
      ∃ a : ℕ → Ω → E, TendstoInMeasure P (fun n ω ↦ a n ω - b n ω) atTop (fun _ ↦ 0) ∧
        Tendsto (fun n ↦ P {ω | ¬ (⟪v, x n ω⟫ = 0 ↔ ⟪v, a n ω⟫ ≤ 0)}) atTop (𝓝 0) := by
  let A := op J⁻¹
  have hinv (y : E) : op J (A y) = y := by
    unfold A
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp mom.posDef.isUnit), map_one]
    rfl
  have hCLT := mom.inverse_information_clt s
  have hlim := hCLT.continuous_comp (Face.continuous_project v (A v))
  exact Face.perturbed_projection (Face.matrixInformation mom.posDef)
    A hinv (inverse_information_pos mom.posDef hv) (x := rootNError m.estimate t)
    (z := normalizedScore s f) (boundedInProbability_of_limit hlim) hvi hr

/-- A fitted score with a relative linearization error and the halfspace
variational inequality gives both the limit law and exact contact frequency. -/
theorem score_bound_limit (s : IIDSample P ν) (mom : ScoreMoments ν f J)
    (m : EstimatorSequence Ω E) {t : E} (hcons : Consistent P m.estimate t)
    {g : ℕ → Ω → E}
    (hr : ∀ ε > (0 : ℝ), Tendsto (fun n ↦ P {ω |
      ¬ ‖g n ω - (normalizedScore s f n ω - op J (rootNError m.estimate t n ω))‖ ≤
        ε * ‖rootNError m.estimate t n ω‖}) atTop (𝓝 0))
    (v : E) (hv : v ≠ 0)
    (hvi : Tendsto (fun n ↦ P {ω | ¬ (0 ≤ ⟪v, rootNError m.estimate t n ω⟫ ∧
      ∀ y : E, 0 ≤ ⟪v, y⟫ → ⟪g n ω, y - rootNError m.estimate t n ω⟫ ≤ 0)}) atTop (𝓝 0)) :
    OneBoundLimit P m.estimate t v J := by
  have hCLT := mom.inverse_information_clt s
  obtain ⟨herr, a, he, hgood⟩ := score_bound_approx s mom m hr v hv hvi
  exact oneBoundLimit_of_approx (a := a) mom.posDef hv m hcons hCLT herr he hgood

/-- The relative remainder at a score root gives an absolute error tending
to zero in probability after multiplication by the inverse information. -/
theorem score_interior_approx (s : IIDSample P ν) (mom : ScoreMoments ν f J)
    (m : EstimatorSequence Ω E) {t : E} {g : ℕ → Ω → E}
    (hr : ∀ ε > (0 : ℝ), Tendsto (fun n ↦ P {ω |
      ¬ ‖g n ω - (normalizedScore s f n ω - op J (rootNError m.estimate t n ω))‖ ≤
        ε * ‖rootNError m.estimate t n ω‖}) atTop (𝓝 0))
    (hg : Tendsto (fun n ↦ P {ω | g n ω ≠ 0}) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ rootNError m.estimate t n ω -
      op J⁻¹ (normalizedScore s f n ω)) atTop (fun _ ↦ 0) := by
  let A := op J⁻¹
  let x := rootNError m.estimate t
  let z := normalizedScore s f
  have hinv (y : E) : A (op J y) = y := by
    unfold A
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.nonsing_inv_mul J ((Matrix.isUnit_iff_isUnit_det _).mp mom.posDef.isUnit), map_one]
    rfl
  apply Face.relative_tendsto (boundedInProbability_of_limit (mom.inverse_information_clt s))
  intro δ hδ
  let c := δ / (1 + δ)
  have hc : 0 < c := by unfold c; positivity
  have he := hg.add (hr (c / (‖A‖ + 1)) (by positivity))
  rw [zero_add] at he
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds he
    (Eventually.of_forall fun _ ↦ bot_le)
  refine Eventually.of_forall fun n ↦ le_trans (measure_mono ?_) (measure_union_le _ _)
  intro ω hbad
  by_contra hfail
  obtain ⟨hg', hr'⟩ := not_or.mp hfail
  have hz : g n ω = 0 := not_not.mp hg'
  have hrem : ‖g n ω - (z n ω - op J (x n ω))‖ ≤ c / (‖A‖ + 1) * ‖x n ω‖ :=
    not_not.mp hr'
  rw [hz, zero_sub, neg_sub] at hrem
  have hu : ‖x n ω - A (z n ω)‖ ≤ c * ‖x n ω‖ := by
    calc
      _ = ‖A (op J (x n ω) - z n ω)‖ := by rw [map_sub, hinv]
      _ ≤ ‖A‖ * ‖op J (x n ω) - z n ω‖ := A.le_opNorm _
      _ ≤ (‖A‖ + 1) * (c / (‖A‖ + 1) * ‖x n ω‖) :=
        mul_le_mul (le_add_of_nonneg_right one_pos.le) hrem (norm_nonneg _) (by positivity)
      _ = _ := by rw [← mul_assoc, mul_div_cancel₀ _ (by positivity)]
  have htri := norm_add_le (x n ω - A (z n ω)) (A (z n ω))
  rw [sub_add_cancel] at htri
  have hl := hu.trans (mul_le_mul_of_nonneg_left htri hc.le)
  rw [show c = δ / (1 + δ) from rfl, div_mul_eq_mul_div] at hl
  have hh := (le_div_iff₀ (by positivity : 0 < 1 + δ)).mp hl
  apply hbad
  change ‖x n ω - A (z n ω)‖ ≤ δ * ‖A (z n ω)‖
  linarith

/-- The interior score root has inverse-information Gaussian fluctuations. -/
theorem score_interior_limit (s : IIDSample P ν) (mom : ScoreMoments ν f J)
    (m : EstimatorSequence Ω E) {t : E} (_hcons : Consistent P m.estimate t)
    {g : ℕ → Ω → E}
    (hr : ∀ ε > (0 : ℝ), Tendsto (fun n ↦ P {ω |
      ¬ ‖g n ω - (normalizedScore s f n ω - op J (rootNError m.estimate t n ω))‖ ≤
        ε * ‖rootNError m.estimate t n ω‖}) atTop (𝓝 0))
    (hg : Tendsto (fun n ↦ P {ω | g n ω ≠ 0}) atTop (𝓝 0)) :
    Efficient P m.estimate t J := by
  have hx (n : ℕ) : AEMeasurable (rootNError m.estimate t n) P :=
    (((m.measurable_estimate n).sub_const t).const_smul (Real.sqrt (n : ℝ))).aemeasurable
  exact ⟨mom.posDef, limit_of_sub_tendstoInMeasure (mom.inverse_information_clt s) hx
    (score_interior_approx s mom m hr hg)⟩

end Asymptotics
end
