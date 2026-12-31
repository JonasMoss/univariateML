module

public import Asymptotics.Families.FKMLTransitionPath
import all Asymptotics.Edge.CriticalExpansion
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Comparing the two log-distance penalties, issue #142 -/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.FKMLGlobal Asymptotics.Endpoint
open Asymptotics.FKMLDouble (loss loss_lower)
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo c 1)
    {n : ℕ} {w : Ω} {z : Chart} {p : Coordinates}

private theorem right_loss (u : IIDSample P (gapLaw t c)) (hn : 0 < n) (w : Ω) (k : ℝ) :
    (n:ℝ)^t*k*FKMLMixed.residualAt u n w 0 - objective t c u n w ((n:ℝ)^t*k) =
      (1/t-1)*(∑ j ∈ Finset.range n, loss (u.obs j w) k) := by
  have hp : 0 < (n:ℝ)^t := by positivity
  unfold FKMLMixed.residualAt Edge.score objective Edge.Window.sampleLog
    Edge.Window.sampleDistance Edge.Window.logMark loss
  simp only [rate,add_zero,mul_inv,mul_div_mul_left _ _ hp.ne',div_eq_mul_inv k,
    Finset.sum_sub_distrib,← Finset.mul_sum]
  field_simp
  ring

theorem trial_gaps_pos (hn : 1 < n) {C : Submodule ℝ V} (hp : p ∈ feasible s C t n w)
    (he : z.1 = (fixedChart t n p).1) :
    (∀ j < n, 0 < (leftGaps s c t).obs j w + z.1.1) ∧
    (∀ j < n, 0 < (rightGaps s c t).obs j w + z.1.2) := by
  rw [he]
  constructor
  · intro j hj
    have ha := FKMLDouble.rate_pos hn
    rw [← mul_pos_iff_of_pos_left ha,mul_add]
    simp only [fixedChart,mul_div_cancel₀ _ ha.ne']
    exact hp.1.1 j hj
  intro j hj
  have ha : 0 < (n:ℝ)^t := by positivity
  rw [← mul_pos_iff_of_pos_left ha,mul_add]
  simp only [fixedChart,mul_div_cancel₀ _ ha.ne']
  have h := hp.1.2 j hj
  rwa [rate] at h

include ht in
theorem penalty_bound (hn : 1 < n) {C : Submodule ℝ V} (hp : p ∈ feasible s C t n w)
    (he : z.1 = (fixedChart t n p).1) :
    (1/t-1)*pairPenalty s t n w z ≤ endCost s t n w p.1.1 p.1.2 := by
  let g := leftGaps s c t
  let h := z.1.1
  let k := z.1.2
  have hx : criticalRate n*h = p.1.1 := by
    rw [show h = p.1.1/criticalRate n from congrArg Prod.fst he,
      mul_div_cancel₀ _ (FKMLDouble.rate_pos hn).ne']
  have hy : (n:ℝ)^t*k = p.1.2 := by
    rw [show k = p.1.2/(n:ℝ)^t from congrArg Prod.snd he,mul_div_cancel₀ _ (by positivity)]
  have hh : criticalRate n*h * reference g n w - FKMLCritical.gain g n w (criticalRate n*h) =
      ∑ j ∈ Finset.range n, loss (g.obs j w) h := by
    unfold FKMLCritical.gain FKMLCritical.contrast Edge.Gaussian.logRemainder loss
    simp only [mul_div_mul_left _ _ (FKMLDouble.rate_pos hn).ne',Finset.sum_sub_distrib]
    ring
  have hk := right_loss (rightGaps s c t) (by omega : 0 < n) w k
  rw [hx] at hh
  rw [hy] at hk
  have hl : 0 ≤ ∑ j ∈ Finset.range n, loss (g.obs j w) h := by
    apply Finset.sum_nonneg
    intro j hj
    have hg : 0 < g.obs j w :=
      (gap_inside half_mem.1 (show 0 < t by linarith [ht.1]) (inside_mem _)).1
    have hu : 0 < g.obs j w+h := (trial_gaps_pos s hn hp he).1 j (Finset.mem_range.mp hj)
    exact nonneg_of_mul_nonneg_right ((sq_nonneg _).trans (loss_lower hg hu)) (by norm_num)
  have hb : 1/t-1 ≤ 1 := by
    have ht0 : 0 < t := by linarith [ht.1]
    rw [sub_le_iff_le_add,div_le_iff₀ ht0]; linarith [ht.1]
  unfold pairPenalty endCost fixedValue
  dsimp only [g,h,k] at *
  linarith only [hh,hk,mul_le_mul_of_nonneg_right hb hl]

end Asymptotics.FKMLTransition
