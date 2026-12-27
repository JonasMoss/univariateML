module

public import Asymptotics.Families.FKMLRegularWindow
import all Asymptotics.Families.FKMLRegularWindow
import all Asymptotics.Families.FKMLGlobalUSC
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Support of local alternatives at a slow FKML endpoint

## Deviations
Issue #114. Only the right shape is required to be strictly below one
half. The simultaneous support guarantee for the whole sample requires
separate left feasibility if the left endpoint is allowed to move.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLRegular

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {q : Chart}

/-- In every bounded root-n window the slow end eventually imposes
no further restriction on trials that already clear the other end. -/
theorem slow_end_windows (s : IIDSample P unitLaw) (hs : 0 < q.1.2)
    (hb : q.2.2 < 1 / 2) :
    ∀ᵐ ω ∂P, ∀ R : ℝ, ∀ᶠ n : ℕ in atTop, ∀ h : ScoreSpace, ‖h‖ ≤ R / sqrt (n : ℝ) →
      move q h ∈ domain → ∀ i < n, (move q h).2.1 ≤ 0 ∨
        (move q h).1.1 - physical q (s.obs i ω) < (move q h).1.2 / (move q h).2.1 →
      ∃ u ∈ Ioo (0 : ℝ) 1, physical (move q h) u = physical q (s.obs i ω) := by
  have hmax (k : ℕ) := maximum_small s ((guard_measurable _).comp reflection.measurable)
    ((guard_memLp hb).comp_measurePreserving reflection)
    (inv_pos.mpr (show 0 < (k : ℝ) + 1 by positivity))
  filter_upwards [sample_interior s, ae_all_iff.mpr hmax] with ω hw hw' R
  obtain ⟨k, hk⟩ := exists_nat_gt R
  filter_upwards [eventually_gt_atTop (0 : ℕ), hw' k] with n hn hmax' h hh hq i hi hl
  let p := s.obs i ω
  have hp : p ∈ Ioo (0 : ℝ) 1 := hw i
  have hp' : 1 - p ∈ Ioo (0 : ℝ) 1 := ⟨sub_pos.mpr hp.2, sub_lt_self _ hp.1⟩
  have hr : ‖h‖ * guardSize q.2.2 (1 - p) < 1 := product_small
    (show 0 < (k : ℝ) + 1 by positivity) hn
    (hh.trans (div_le_div_of_nonneg_right (by linarith) (sqrt_nonneg _))) (hmax' i hi)
  have hc (j : Fin 4) : -‖h‖ ≤ h j ∧ h j ≤ ‖h‖ := abs_le.mp (PiLp.norm_apply_le h j)
  apply interior_witness hq hl
  have he := feasible_end (a := q.2.2) (d := tail q.2.2 (1 - p) - tail q.2.1 p + -h 0)
    hp' (by linarith [tail_pos_local q.2.1 hp]) (neg_le.mp (hc 0).1) (hc 1).1 (hc 3).2
    hq.2.2.2 hr (norm_nonneg h)
  refine he.imp_right fun hh' ↦ ?_
  change physical q p - (q.1.1 + q.1.2 * h 0) < q.1.2 * exp (h 1) / (q.2.2 + h 3)
  rw [mul_div_assoc]
  unfold physical
  linarith only [mul_lt_mul_of_pos_left hh' hs]

/-- Holding location, scale and the left shape at truth makes left
feasibility automatic, even when the left shape exceeds one half. -/
theorem all_slow_windows (s : IIDSample P unitLaw) (hs : 0 < q.1.2)
    (hb : q.2.2 < 1 / 2) :
    ∀ᵐ ω ∂P, ∀ R : ℝ, ∀ᶠ n : ℕ in atTop, ∀ h : ScoreSpace,
      h 0 = 0 → h 1 = 0 → h 2 = 0 → ‖h‖ ≤ R / sqrt (n : ℝ) →
      move q h ∈ domain → ∀ i < n, 0 < density (physical q (s.obs i ω)) (move q h) := by
  filter_upwards [sample_interior s, slow_end_windows s hs hb] with ω hw hwin R
  filter_upwards [hwin R] with n hn h hm hl hx hh hq i hi
  suffices hL : (move q h).2.1 ≤ 0 ∨
      (move q h).1.1 - physical q (s.obs i ω) < (move q h).1.2 / (move q h).2.1 by
    obtain ⟨u, hu, he⟩ := hn h hh hq i hi hL
    rw [← he, density_on hq hu]
    exact weight_pos hq hu
  let p := s.obs i ω
  have hp : p ∈ Ioo (0 : ℝ) 1 := hw i
  have hp' : 1 - p ∈ Ioo (0 : ℝ) 1 := ⟨sub_pos.mpr hp.2, sub_lt_self _ hp.1⟩
  have he := feasible_end (a := q.2.1) (r := 0) (d := tail q.2.1 p - tail q.2.2 (1 - p) + h 0)
    hp (by linarith [tail_pos_local q.2.2 hp']) hm.le (by simpa only [neg_zero] using hl.ge)
    hx.le hq.2.1.2 (by simp) le_rfl
  refine he.imp_right fun hh' ↦ ?_
  change q.1.1 + q.1.2 * h 0 - physical q p < q.1.2 * exp (h 1) / (q.2.1 + h 2)
  rw [mul_div_assoc]
  unfold physical
  linarith only [mul_lt_mul_of_pos_left hh' hs]

end Asymptotics.FKMLRegular
