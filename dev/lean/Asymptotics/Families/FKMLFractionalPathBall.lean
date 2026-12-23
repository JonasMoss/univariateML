module

public import Asymptotics.Families.FKMLFractionalMLE
import Mathlib.Tactic
set_option linter.style.header false

/-!
# A common fractional neighborhood

## Deviations
The radius and exponent are existential.
-/

@[expose] public section
open Filter Set Topology
namespace Asymptotics.FKMLFractional.Path

theorem ball {t r : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    ∃ η ∈ Ioo (0 : ℝ) 1, ∃ ε : ℝ, 0 < ε ∧ ∀ q ∈ Metric.ball (truth t r) ε,
      q.2.1 ∈ Ioo (1 / 2 : ℝ) 1 ∧ q.2.2 ∈ Ioo (1 / 2 : ℝ) 1 ∧
      η ≤ 1 / q.2.1 - 1 ∧ spanUnits t r q ∈ Icc (1 : ℝ) 4 ∧
      ‖q - truth t r‖ ≤ 1 / 64 := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  obtain ⟨η, hη, hη'⟩ := exists_between (sub_pos.mpr (exponent ht).1)
  refine ⟨η, ⟨hη, by linarith [(exponent ht).2]⟩, ?_⟩
  have hL : spanUnits t r (truth t r) ∈ Ioo (1 : ℝ) 4 := by
    simp only [spanUnits, truth, add_zero, mul_zero]
    have := (div_lt_iff₀ hr0).mpr (show t < 3 * r by linarith [ht.2, hr.1])
    constructor <;> linarith [div_pos ht0 hr0]
  have ha : Continuous (fun q : Chart ↦ q.2.1) := by fun_prop
  have hb : Continuous (fun q : Chart ↦ q.2.2) := by fun_prop
  have hc : Continuous (spanUnits t r) := by unfold spanUnits; fun_prop
  have hd : ContinuousAt (fun q : Chart ↦ 1 / q.2.1 - 1) (truth t r) :=
    (continuousAt_const.div ha.continuousAt ht0.ne').sub continuousAt_const
  apply Metric.eventually_nhds_iff.mp
  filter_upwards [ha.continuousAt.eventually (Ioo_mem_nhds ht.1 ht.2),
    hb.continuousAt.eventually (Ioo_mem_nhds hr.1 hr.2),
    hd.eventually (le_mem_nhds hη'), hc.continuousAt.eventually (Ioo_mem_nhds hL.1 hL.2),
    Metric.ball_mem_nhds (truth t r) (by norm_num : (0 : ℝ) < 1 / 64)]
    with q h1 h2 h3 h4 h5
  exact ⟨h1, h2, h3, Ioo_subset_Icc_self h4, by simpa [dist_eq_norm] using
    (Metric.mem_ball.mp h5).le⟩

end Asymptotics.FKMLFractional.Path
