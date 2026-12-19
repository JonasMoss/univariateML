module

public import Asymptotics.Face.ExactSelection
public import Asymptotics.Face.BoundProbability
public import Asymptotics.Face.Likelihood

set_option linter.style.header false

/-! # Exact face selection from an inward step at the winner

A uniform quadratic experiment alone does not distinguish a zero depth
from a small positive depth. At a positive-depth winner it suffices to
bound the cost of one further inward step by a constant times the squared
step. In particular a bound on curvature in this direction can replace
a stochastic expansion of the fitted derivative.

## Deviations

The local winner must be tight. The step comparison is required for
each fixed sufficiently small step on the local scale, with a common
quadratic constant. The limiting efficient score must have no atom at zero.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal
namespace Asymptotics.Face.ExactSelection

variable {E : Type*} [NormedAddCommGroup E] [InnerProductSpace ℝ E]
  {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {A : ℕ → Ω → E → ℝ} {D : ℕ → Set E} {U m : ℕ → Ω → E}
  {J : E →L[ℝ] E} {v w : E}

theorem step_difference (H : Information J) (hw : J w = v) (z h : E) (t : ℝ) :
    criterion J z (h + t • w) - criterion J z h =
      t * (⟪v, h⟫ - ⟪z, w⟫) + t ^ 2 * ⟪v, w⟫ / 2 := by
  rw [criterion_sub H,add_sub_cancel_left,map_smul,hw,real_inner_smul_left,
    real_inner_smul_right,real_inner_smul_right,inner_sub_left,H.symmetric h w,hw]
  ring

/-- The sign is forced by the two function values alone. -/
theorem step_decide {x s d j C t ε : ℝ} (hx : 0 ≤ x) (hj : 0 < j) (ht : 0 < t)
    (hc : C * t ≤ ε / 2) (hd : j * t ≤ ε) (hs : ε < |s|)
    (hl : 0 ≤ d) (hu : 0 < x → d ≤ C * t ^ 2)
    (he : |d - (t * (x - s) + t ^ 2 * j / 2)| < t * ε / 2) :
    x = 0 ↔ s ≤ 0 := by
  obtain ⟨h₁,h₂⟩ := abs_lt.mp he
  constructor
  · rintro rfl
    by_contra! h
    rw [abs_of_pos h] at hs
    nlinarith only [hl,h₂,mul_lt_mul_of_pos_left hs ht,mul_le_mul_of_nonneg_left hd ht.le]
  intro h
  rw [abs_of_nonpos h] at hs
  by_contra hn
  have hxp := hx.lt_of_ne (Ne.symm hn)
  nlinarith only [h₁,hu hxp,mul_lt_mul_of_pos_left hs ht,
    mul_le_mul_of_nonneg_left hc ht.le,mul_pos ht hxp,mul_pos (sq_pos_of_pos ht) hj]

private theorem trial_error (he : UniformExpansion P D A J U) (hb : BoundedInProbability P m)
    (a : E) {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, m i.1 i.2 + a ∈ D i.1 →
      |A i.1 i.2 (m i.1 i.2 + a) - criterion J (U i.1 i.2) (m i.1 i.2 + a)| < ε := by
  rw [highProbability_iff]
  refine tendsto_order.mpr ⟨fun _ h ↦ .of_forall fun _ ↦ h.trans_le bot_le,?_⟩
  intro η hη
  have hhalf := ENNReal.half_pos hη.ne'
  obtain ⟨R,_,hR⟩ := hb _ hhalf
  filter_upwards [hR,(he (R + ‖a‖) ε hε).eventually (gt_mem_nhds hhalf)] with n hn he'
  refine lt_of_le_of_lt ((measure_mono ?_).trans (measure_union_le _ _))
    ((ENNReal.add_lt_add hn he').trans_eq (ENNReal.add_halves η))
  intro ω hω
  by_cases hh : R < ‖m n ω‖
  · exact Or.inl hh
  obtain ⟨hd,ht⟩ := not_imp.mp hω
  exact Or.inr ⟨_,hd,(norm_add_le _ _).trans (add_le_add_left (le_of_not_gt hh) _),
    le_of_not_gt ht⟩

/-- No derivative expansion at a random trial is assumed. The upper
cost condition applies only when the fit has positive depth. -/
theorem step_bridge [IsProbabilityMeasure P]
    (H : Information J) (hw : J w = v) (hj : 0 < ⟪v, w⟫)
    (he : UniformExpansion P D A J U) (hb : BoundedInProbability P m)
    {ν : Measure ℝ} [IsProbabilityMeasure ν]
    (hs : TendstoInDistribution (fun n ω ↦ ⟪U n ω, w⟫) atTop id (fun _ ↦ P) ν)
    (h0 : ν {0} = 0) {C : ℝ} (hC : 0 < C)
    (hc : ∀ t ∈ Ioc (0 : ℝ) 1, ∀ᶠ i in highProbability P,
      let h := m i.1 i.2
      let d := A i.1 i.2 (h + t • w) - A i.1 i.2 h
      h ∈ D i.1 ∧ h + t • w ∈ D i.1 ∧ 0 ≤ ⟪v, h⟫ ∧ 0 ≤ d ∧
        (0 < ⟪v, h⟫ → d ≤ C * t ^ 2)) :
    ∀ᶠ i in highProbability P, ⟪v, m i.1 i.2⟫ = 0 ↔ ⟪U i.1 i.2, w⟫ ≤ 0 := by
  apply highProbability_iff.mpr
  apply sign_bridge hs h0 (B := fun n ↦ {ω | ⟪v, m n ω⟫ = 0})
  intro ε hε
  let t := min 1 (min (ε / 2 / C) (ε / ⟪v, w⟫))
  have ht : 0 < t := by unfold t; positivity
  have h₁ : C * t ≤ ε / 2 := by
    rw [mul_comm]
    exact (le_div_iff₀ hC).mp ((min_le_right _ _).trans (min_le_left _ _))
  have h₂ : ⟪v, w⟫ * t ≤ ε := by
    rw [mul_comm]
    exact (le_div_iff₀ hj).mp ((min_le_right _ _).trans (min_le_right _ _))
  have hε' : 0 < t * ε / 4 := by positivity
  have ha := trial_error he hb 0 hε'
  simp only [add_zero] at ha
  have hg := (hc t ⟨ht,min_le_left _ _⟩).and (ha.and (trial_error he hb (t • w) hε'))
  refine ⟨fun n ↦ {ω | ε < |⟪U n ω, w⟫| → (⟪v, m n ω⟫ = 0 ↔ ⟪U n ω, w⟫ ≤ 0)},
    ?_,fun _ _ h ↦ h⟩
  refine ((highProbability_iff (P := P) (Q := fun i ↦ ε < |⟪U i.1 i.2, w⟫| →
    (⟪v, m i.1 i.2⟫ = 0 ↔ ⟪U i.1 i.2, w⟫ ≤ 0))).mp ?_)
  filter_upwards [hg] with i h haway
  obtain ⟨⟨hm,hm',hx,hl,hu⟩,h₃,h₄⟩ := h
  refine step_decide hx hj ht h₁ h₂ haway hl hu ?_
  rw [← step_difference H hw]
  exact abs_lt.mpr ⟨by linarith [(abs_lt.mp (h₃ hm)).2,(abs_lt.mp (h₄ hm')).1],
    by linarith [(abs_lt.mp (h₃ hm)).1,(abs_lt.mp (h₄ hm')).2]⟩

end Asymptotics.Face.ExactSelection
end
