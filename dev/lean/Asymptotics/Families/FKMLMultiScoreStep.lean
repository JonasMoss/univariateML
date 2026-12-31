module

public import Asymptotics.Families.FKMLMultiScoreCore
public import Asymptotics.Families.FKMLMultiChartRemainder
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Compact likelihood expansion in the mixed endpoint chart

## Deviations
Issue #114. The two charts correspond to location held or free.
The upper bound on the fractional endpoint penalty depends on the
chosen compact probability interval.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem multi_step_core_closed (k : Bool) (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {d ε : ℝ} (hd : 0 < d) (he : 0 < ε) :
    ∃ t > (0 : ℝ), t ≤ d ∧ ∃ r > (0 : ℝ), r ≤ 1 / 4 ∧ ∃ K > (0 : ℝ),
      ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ (m : ℝ) (v : V), |m| ≤ r → ‖v‖ ≤ r →
        (k = true → q.2.1 * v 0 = v 1) →
        |(∑ i ∈ Finset.range n, (core t).indicator
          (FKMLRegular.residual q (multiStep k q.2.1 m (v 0) (v 1) (v 2))) (s.obs i w)) +
          n * multiInfo q.2.1 q.2.2 v / 2| ≤ n * (K * m ^ 2 + ε * ‖v‖ ^ 2) := by
  obtain ⟨t, hp, htd, r, hpos, K, hK, hc⟩ := multi_core_closed s hq ht hr hd (half_pos he)
  let δ := min (1 / 4) (min (r / 80) (√(ε / (3136 * K))))
  have hδ : δ ≤ 1 / 4 := min_le_left _ _
  refine ⟨t, hp, htd, δ, by unfold δ; positivity, hδ, 8 * K, by positivity, ?_⟩
  filter_upwards [hc] with w hw
  filter_upwards [hw] with n hn m v hm hv hk
  have hd' : 80 * δ ≤ r := by
    have h : δ ≤ r / 80 := (min_le_right _ _).trans (min_le_left _ _)
    linarith
  refine (hn v _ ((multiStep_norm_closed k ht hδ hm hv hk).trans hd')).trans
    (mul_le_mul_of_nonneg_left ?_ (Nat.cast_nonneg n))
  have hs := multiStep_sub_closed k ht (hm.trans hδ) (hv.trans hδ) hk
  have hsq := pow_le_pow_left₀ (norm_nonneg _) hs 2
  have hu : ‖v‖ ≤ √(ε / (3136 * K)) :=
    hv.trans ((min_le_right _ _).trans (min_le_right _ _))
  have hl := pow_le_pow_left₀ (norm_nonneg _) hu 2
  rw [sq_sqrt (by positivity), le_div_iff₀ (by positivity)] at hl
  linarith only [mul_le_mul_of_nonneg_left hsq hK.le,
    mul_le_mul_of_nonneg_left (sq_nonneg (2 * |m| - 28 * ‖v‖ ^ 2)) hK.le,
    mul_le_mul_of_nonneg_left (sq_abs m).le hK.le, mul_le_mul_of_nonneg_right hl (sq_nonneg ‖v‖)]

theorem multi_step_core (k : Bool) (s : IIDSample P unitLaw) (hq : q ∈ domain)
    (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {d ε : ℝ} (hd : 0 < d) (he : 0 < ε) :
    ∃ t > (0 : ℝ), t ≤ d ∧ ∃ r > (0 : ℝ), r ≤ 1 / 4 ∧ ∃ K > (0 : ℝ),
      ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ (m : ℝ) (v : V), |m| ≤ r → ‖v‖ ≤ r →
        (k = true → q.2.1 * v 0 = v 1) →
        |(∑ i ∈ Finset.range n, (core t).indicator
          (FKMLRegular.residual q (multiStep k q.2.1 m (v 0) (v 1) (v 2))) (s.obs i w)) +
          n * multiInfo q.2.1 q.2.2 v / 2| ≤ n * (K * m ^ 2 + ε * ‖v‖ ^ 2) :=
  multi_step_core_closed k s hq ⟨ht.1.le, ht.2⟩ hr hd he

end Asymptotics.FKMLMixed
