module

public import Asymptotics.Face.BoundGeometry
public import Asymptotics.Basic.Limit

set_option linter.style.header false

/-!
# A perturbed score at a single active constraint

The variational inequality identifies the fitted vector exactly as the
projection of an adjusted unconstrained step. Its relative error can be
absorbed by the Lipschitz estimate. The same adjustment decides exact
contact, even at sample sizes where a tiny positive depth would give
almost the same objective value.

## Deviations

The input is a relative gradient expansion and a variational inequality
on events of probability tending to one. No measurability is required
of the gradient at the optimizer. The normal must be nonzero.
-/

public section
open Set Filter Topology MeasureTheory RealInnerProductSpace
open scoped ENNReal

namespace Asymptotics.Face
variable {Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  [NormedAddCommGroup E] [InnerProductSpace ℝ E]

omit [InnerProductSpace ℝ E] in
private theorem absorb {x b f : ℕ → Ω → E}
    (hb : BoundedInProbability P b)
    (h : ∀ c > (0 : ℝ), Tendsto (fun n ↦ P {ω | ¬ (‖f n ω‖ ≤ c * ‖x n ω‖ ∧
      ‖x n ω - b n ω‖ ≤ c * ‖x n ω‖)}) atTop (𝓝 0)) :
    TendstoInMeasure P f atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  apply tendsto_order.2
  refine ⟨fun _ hq ↦ Eventually.of_forall fun _ ↦ hq.trans_le bot_le, ?_⟩
  intro η hη
  have hη' : 0 < η / 2 := ENNReal.div_pos_iff.mpr ⟨hη.ne', by simp⟩
  obtain ⟨R,hR,ht⟩ := hb _ hη'
  let c := min (1/2 : ℝ) (ε / (2 * R + 1))
  have hc : 0 < c := by unfold c; positivity
  filter_upwards [ht, (h c hc).eventually (Iio_mem_nhds hη')] with n hn he
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add hn he).trans_le (ENNReal.add_halves η).le)
  intro ω hw
  by_contra hm
  simp only [mem_union, mem_ofPred_eq, not_or, not_lt, not_not] at hm
  have htri := norm_add_le (x n ω - b n ω) (b n ω)
  rw [sub_add_cancel] at htri
  have hc' : c ≤ 1 / 2 := min_le_left _ _
  have hx : ‖x n ω‖ ≤ 2 * R := by
    linarith [hm.1, hm.2.2, mul_le_mul_of_nonneg_right hc' (norm_nonneg (x n ω))]
  have ht' : c * (2 * R + 1) ≤ ε :=
    (le_div_iff₀ (by positivity : 0 < 2 * R + 1)).mp (min_le_right _ _)
  have hf := (hm.2.1.trans_lt (mul_lt_mul_of_pos_left (hx.trans_lt (lt_add_one _)) hc)).trans_le ht'
  exact hf.not_ge (by simpa using hw)

/-- The same vanishing perturbation accounts for the projected error
and the distinction between positive and zero depth. -/
theorem perturbed_projection [FiniteDimensional ℝ E] {J : E →L[ℝ] E}
    (H : Information J) (A : E →L[ℝ] E) (hinv : ∀ y, J (A y) = y)
    {v : E} (hd : 0 < ⟪v, A v⟫) {x z g : ℕ → Ω → E}
    (hb : BoundedInProbability P (fun n ω ↦ project v (A v) (A (z n ω))))
    (hvi : Tendsto (fun n ↦ P {ω | ¬ (0 ≤ ⟪v,x n ω⟫ ∧
      ∀ y : E, 0 ≤ ⟪v,y⟫ → ⟪g n ω, y - x n ω⟫ ≤ 0)}) atTop (𝓝 0))
    (hr : ∀ ε > (0 : ℝ), Tendsto (fun n ↦ P {ω |
      ¬ ‖g n ω - (z n ω - J (x n ω))‖ ≤ ε * ‖x n ω‖}) atTop (𝓝 0)) :
    let b := fun n ω ↦ A (z n ω)
    let u := fun n ω ↦ project v (A v) (b n ω)
    TendstoInMeasure P (fun n ω ↦ x n ω - u n ω) atTop (fun _ ↦ 0) ∧
      ∃ a : ℕ → Ω → E, TendstoInMeasure P (fun n ω ↦ a n ω - b n ω) atTop (fun _ ↦ 0) ∧
        Tendsto (fun n ↦ P {ω | ¬ (⟪v,x n ω⟫ = 0 ↔ ⟪v,a n ω⟫ ≤ 0)}) atTop (𝓝 0) := by
  intro b u
  let r := fun n ω ↦ g n ω - (z n ω - J (x n ω))
  let a := fun n ω ↦ b n ω + A (r n ω)
  have he : Tendsto (fun n ↦ P {ω | x n ω ≠ project v (A v) (a n ω)}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hvi
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono fun ω hne hok ↦ hne ?_
    apply project_optimal H (hinv v) hd hok.1
    have hEq : J (a n ω) - J (x n ω) = g n ω := by
      unfold a b r
      rw [map_add, hinv, hinv]
      abel
    rw [hEq]
    exact hok.2
  obtain ⟨C,hC,hLip⟩ := project_lipschitz v (A v)
  have hsmall (c : ℝ) (hc : 0 < c) : Tendsto (fun n ↦ P {ω | ¬
      (‖a n ω - b n ω‖ ≤ c * ‖x n ω‖ ∧ ‖x n ω - u n ω‖ ≤ c * ‖x n ω‖)}) atTop (𝓝 0) := by
    let K := (C + 1) * (‖A‖ + 1)
    have hK : 0 < K := by unfold K; positivity
    have ht := he.add (hr (c / K) (by positivity))
    rw [zero_add] at ht
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ le_trans (measure_mono ?_) (measure_union_le _ _)
    intro ω hω
    by_contra hx
    obtain ⟨h1,h2⟩ := not_or.mp hx
    have heq : x n ω = project v (A v) (a n ω) := not_not.mp h1
    have hrem : ‖r n ω‖ ≤ c / K * ‖x n ω‖ := not_not.mp h2
    have hbase : ‖a n ω - b n ω‖ ≤ ‖A‖ * ‖r n ω‖ := by
      unfold a
      rw [add_sub_cancel_left]
      exact A.le_opNorm _
    have htot : K * ‖r n ω‖ ≤ c * ‖x n ω‖ := by
      simpa only [← mul_assoc, mul_div_cancel₀ _ hK.ne'] using
        mul_le_mul_of_nonneg_left hrem hK.le
    apply hω
    constructor
    · have hle : ‖A‖ ≤ K := by unfold K; nlinarith [norm_nonneg A]
      exact hbase.trans ((mul_le_mul_of_nonneg_right hle (norm_nonneg _)).trans htot)
    · calc
        _ = ‖project v (A v) (a n ω) - project v (A v) (b n ω)‖ := by rw [heq]
        _ ≤ C * ‖a n ω - b n ω‖ := hLip _ _
        _ ≤ C * (‖A‖ * ‖r n ω‖) := mul_le_mul_of_nonneg_left hbase hC.le
        _ ≤ K * ‖r n ω‖ := by
          rw [← mul_assoc]
          exact mul_le_mul_of_nonneg_right (by unfold K; nlinarith [norm_nonneg A]) (norm_nonneg _)
        _ ≤ _ := htot
  refine ⟨absorb (x := x) hb ?_, a, absorb (x := x) hb hsmall, ?_⟩
  · intro c hc
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hsmall c hc)
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono fun ω hn h ↦ hn ⟨h.2,h.2⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds he
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono fun ω hn h ↦ hn ?_
    rw [h, project_depth hd, max_eq_left_iff]

end Asymptotics.Face
end
