module

public import Asymptotics.Families.EdgeSDRate
public import Asymptotics.Families.EdgeContactProbability

set_option linter.style.header false

/-! # A nondegenerate rate and exact recovery of the broad width

The Poisson decision puts strictly positive mass on both zero and
positive narrow width. Either broad-width scaling therefore gives a
nonconstant limit when chosen at the stated shape. The exact mass
at the true broad width also converges.

## Deviations

All rates are pointwise at fixed shape and oriented unit broad width.
The theorem gives the limiting contact probability through the
Poisson optimizer, without a closed formula for that probability.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L : ℝ → ℝ → ℝ} {φ : ℝ → ℝ} {c q v : ℝ} {ν : Measure ℝ}
    {s : IIDSample P ν} {D A r : ℕ → Ω → ℝ} {a : (ℕ → ℝ) → Option (ℝ × ℝ)}

theorem RestrictedFit.sd_contact (fit : RestrictedFit s (L v) φ c (sdSet q) D A r)
    (hm : EdgeMarginal s c D A a)
    (ht : TendstoInDistribution (fun n ω ↦ sdRate q n * (exp (r n ω / sqrt n) - 1))
      atTop (fun w ↦ sdShift q (edgeWidth (a w))) (fun _ ↦ P) spacingLaw) :
    Tendsto (fun n : ℕ ↦ P {ω | exp (r n ω / sqrt n) = 1}) atTop
      (𝓝 (spacingLaw {w | edgeWidth (a w) = 0})) := by
  apply tendsto_order.mpr
  constructor
  · intro b hb
    have hl := ENNReal.Tendsto.sub hm.2 fit.exact (Or.inr (by simp))
    rw [tsub_zero] at hl
    filter_upwards [hl.eventually (lt_mem_nhds hb)] with n hn
    apply lt_of_lt_of_le hn
    apply tsub_le_iff_right.mpr
    refine (measure_mono ?_).trans (measure_union_le _ _)
    intro ω hz
    apply or_iff_not_imp_right.mpr
    intro hgood
    have he : SDQuad q (A n ω / n) (exp (r n ω / sqrt n)) := (not_not.mp hgood).2.1
    change A n ω = 0 at hz
    simp only [SDQuad, hz, zero_div, mul_zero, zero_mul, add_zero, zero_pow (by decide : 2 ≠ 0)]
      at he
    change exp (r n ω / sqrt n) = 1
    nlinarith [exp_pos (r n ω / sqrt n)]
  · intro b hb
    let Z := fun w ↦ sdShift q (edgeWidth (a w))
    let X := fun n ω ↦ sdRate q n * (exp (r n ω / sqrt n) - 1)
    have he : (spacingLaw.map Z) {0} = spacingLaw {w | edgeWidth (a w) = 0} := by
      rw [Measure.map_apply_of_aemeasurable ht.aemeasurable_limit (measurableSet_singleton _)]
      exact congrArg spacingLaw (Set.ext fun w ↦ sdShift_zero q _)
    have hlim := ProbabilityMeasure.limsup_measure_closed_le_of_tendsto ht.tendsto
      (isClosed_singleton (x := (0 : ℝ)))
    have hg := eventually_lt_of_limsup_lt (hlim.trans_lt (he.trans_lt hb))
      (show atTop.IsBoundedUnder (· ≤ ·) (fun n ↦ (P.map (X n)) {0}) from
        ⟨⊤, Eventually.of_forall fun _ ↦ le_top⟩)
    filter_upwards [hg] with n hn
    change (P.map (X n)) {0} < b at hn
    rw [Measure.map_apply_of_aemeasurable (ht.forall_aemeasurable n)
      (measurableSet_singleton _)] at hn
    refine lt_of_le_of_lt (measure_mono ?_) hn
    intro ω hw
    change exp (r n ω / sqrt n) = 1 at hw
    simp [hw]

theorem SDFitLaw.sharp (law : SDFitLaw s (L v) φ c q) (h : Family L c v) :
    ∃ a : (ℕ → ℝ) → Option (ℝ × ℝ), Measurable a ∧
      (∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w)) ∧
      0 < spacingLaw {w | sdShift q (edgeWidth (a w)) = 0} ∧
      spacingLaw {w | sdShift q (edgeWidth (a w)) = 0} < 1 ∧
      ∀ D A r, RestrictedFit s (L v) φ c (sdSet q) D A r →
        TendstoInDistribution (fun n ω ↦ sdRate q n * (exp (r n ω / sqrt n) - 1))
          atTop (fun w ↦ sdShift q (edgeWidth (a w))) (fun _ ↦ P) spacingLaw ∧
        Tendsto (fun n : ℕ ↦ P {ω | exp (r n ω / sqrt n) = 1}) atTop
          (𝓝 (spacingLaw {w | edgeWidth (a w) = 0})) := by
  obtain ⟨a, ha, hw, _, hu⟩ := law.2.2
  have hm := hw.mono fun _ hi ↦ hi.1
  obtain ⟨hp, hp'⟩ := h.contact_probability ha hm
  simp only [sdShift_zero]
  refine ⟨a, ha, hm, hp, hp', ?_⟩
  intro D A r fit
  obtain ⟨hedge, ht⟩ := hu D A r fit
  have hlim := sd_rate_limit ht
  exact ⟨hlim, fit.sd_contact hedge hlim⟩

end Asymptotics.ThinEdge
