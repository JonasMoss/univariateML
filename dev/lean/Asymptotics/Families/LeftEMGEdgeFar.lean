module

public import Asymptotics.Families.LeftEMGEdgeConfine
public import Asymptotics.Families.LeftEMGEdgeFull
import Mathlib.Tactic.FinCases

set_option linter.style.header false

/-!
# Entry into the translated exponential fitting region

The strict upper bound on shifted location cuts out an open set of
finite parameters containing every retained exponential point when
the smoothing width is set to zero. Uniform exclusion on its complement
then gives a single event for all distant competitors.

## Deviations

The result bounds the outer probability of a failure of the strict
comparison. No measurable choice of a distant maximizer is used.
-/

public section

open Filter Topology Set MeasureTheory ProbabilityTheory
namespace Asymptotics.LeftEMGEdgeConfine
open EMGRegular LeftEMGEdgeSample LeftEMGEdgeTruth LeftEMGEdgeFull

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem far_loss {e c : ℝ} (hc : 0 < c) (s : IIDSample P (translated e c)) :
    Tendsto (fun n ↦ P {ω | ¬ FarLoss e c (fun i : Fin n ↦ s.obs i.val ω)}) atTop (𝓝 0) := by
  let D := {p : Parameter | p 0 + p 2 * p 1 ^ 2 < e + 1 / (40 * c)}
  have hD : IsOpen D := isOpen_lt (by fun_prop) continuous_const
  let U := compactify '' D
  have hU : IsOpen U := compactify_isOpenEmbedding.isOpenMap D hD
  have h0 (m r : ℝ) (hm : m ≤ e) (_hr : 0 < r) : ![(m : EReal), 0, (r : EReal)] ∈ U := by
    let p : Parameter := WithLp.toLp 2 ![m, 0, r]
    refine ⟨p, ?_, ?_⟩
    · change m + r * (0 : ℝ) ^ 2 < e + 1 / (40 * c)
      simpa using hm.trans_lt (lt_add_of_pos_right e (by positivity : 0 < 1 / (40 * c)))
    · funext i
      fin_cases i <;> rfl
  obtain ⟨δ, hδ, G, hG, hg⟩ := excludes_outside hc s hU h0
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hG (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  intro ω hω hgood
  apply hω
  intro p hp hfar
  have hout : compactify p ∉ U := by
    rintro ⟨q, hq, he⟩
    have he' := compactify_isOpenEmbedding.injective he
    exact hfar.not_ge (le_of_lt (he' ▸ hq : p 0 + p 2 * p 1 ^ 2 < e + 1 / (40 * c)))
  have hgap := hg n ω hgood (some p) ⟨p, hp, rfl, hout⟩
  simp only [meanGap, empiricalMean, compare, truthLog, smul_eq_mul,
    ← Fin.sum_univ_eq_sum_range] at hgap
  by_contra! h
  linarith only [hδ, hgap, mul_le_mul_of_nonneg_left h (inv_nonneg.mpr (Nat.cast_nonneg n))]

#print axioms far_loss

end Asymptotics.LeftEMGEdgeConfine

end
