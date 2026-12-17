module

public import Asymptotics.Families.NIGNormalWin
public import Asymptotics.Families.NIGNormalStraightInverse
import all Asymptotics.Families.NIGIGAttain
import Mathlib.Tactic

set_option linter.style.header false

/-! # Global optimality of a compact chart maximum

On any fixed root-n ball of physical moment coordinates, straightening
places every trial in a fixed ball of the scaled chart. A maximum on the
latter ball dominates all ordinary trials once it dominates all trials
within the prescribed positive tolerance of the supremum.

## Deviations

The finite-data argument requires at least four distinct observations.
Window continuity and localization of near maximizers are hypotheses.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGNormalFit
open NIGNormalDecision NIGBoundaryNormalInformation
open NIGDistinctEscape (nigLog)

theorem closedLog_coords {p : Param} (hp : p ∈ feasible) (x : ℝ) :
    closedLog (coords p) x = nigLog x p := by
  rw [closedLog, ite_eq_right (coords_pos hp).ne', actual_eq hp]

theorem cone_smul {m : Mask} {v : V} (hv : v ∈ cone m) {a : ℝ} (ha : 0 ≤ a) :
    a • v ∈ cone m := by
  refine ⟨?_,mul_nonneg ha hv.2⟩
  have ht := hv.1
  cases m with
  | free => trivial
  | location k =>
    change a * v 2 = k * (a * v 3)
    rw [show v 2 = k * v 3 from ht, mul_left_comm]
  | both k =>
    change a * v 2 = k * (a * v 3) ∧ a * v 0 = k * (a * v 1) - k^3 * (a * v 3)
    rw [ht.1,ht.2]
    constructor <;> ring

theorem rescale_trials (m : Mask) {R : ℝ} (hR : 0 < R) :
    ∃ B > (0 : ℝ), ∀ᶠ n : ℕ in atTop, ∀ p ∈ trials m, ‖√(n : ℝ) • coords p‖ ≤ R →
      ∃ v : V, ‖v‖ ≤ B ∧ v ∈ cone m ∧ chart m ((√(n : ℝ))⁻¹ • v) = coords p := by
  obtain ⟨L,hL,hl⟩ := straighten m
  obtain ⟨δ,hd,hw⟩ := Metric.mem_nhds_iff.mp hl
  have hr : Tendsto (fun n : ℕ ↦ R * (√(n : ℝ))⁻¹) atTop (𝓝 0) := by
    simpa using ((Real.tendsto_sqrt_atTop.comp
      (tendsto_natCast_atTop_atTop (R := ℝ))).inv_tendsto_atTop.const_mul R)
  refine ⟨L*R, mul_pos hL hR, ?_⟩
  filter_upwards [hr.eventually (gt_mem_nhds hd), eventually_gt_atTop 0] with n hδ hn p hp hb
  have hs : 0 < √(n : ℝ) := by positivity
  rw [norm_smul, norm_of_nonneg hs.le] at hb
  have hh : coords p ∈ Metric.ball (0 : V) δ := by
    rw [Metric.mem_ball, dist_zero_right]
    apply lt_of_le_of_lt _ hδ
    rw [← div_eq_mul_inv, le_div_iff₀ hs, mul_comm]
    exact hb
  obtain ⟨v,hv,he,hb'⟩ := hw hh p hp rfl
  refine ⟨√(n:ℝ) • v, ?_, ?_, ?_⟩
  · rw [norm_smul, norm_of_nonneg hs.le]
    calc
      _ ≤ √(n:ℝ) * (L * ‖coords p‖) := mul_le_mul_of_nonneg_left hb' hs.le
      _ = L * (√(n:ℝ) * ‖coords p‖) := mul_left_comm _ _ _
      _ ≤ _ := mul_le_mul_of_nonneg_left hb hL.le
  · exact cone_smul hv hs.le
  · rw [inv_smul_smul₀ hs.ne', he]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem value_eq (m : Mask) (s : IIDSample P (gaussianReal 0 1)) (n : ℕ) (ω : Ω) (v : V) :
    value m s n ω v =
      (∑ i : Fin n, closedLog (chart m ((√(n:ℝ))⁻¹ • v)) (data s n ω i)) -
      ∑ i : Fin n, truth (data s n ω i) := by
  rw [← Finset.sum_sub_distrib]
  exact (Fin.sum_univ_eq_sum_range
    (fun j ↦ closedLog (chart m ((√(n:ℝ))⁻¹ • v)) (s.obs j ω) - truth (s.obs j ω)) n).symm

theorem compact_max (m : Mask) (s : IIDSample P (gaussianReal 0 1))
    {n : ℕ} {ω : Ω} (hn : 4 ≤ n) (hi : Function.Injective (data s n ω))
    {B : ℝ} (hB : 0 < B)
    (hc : ContinuousOn (value m s n ω) {v : V | ‖v‖ ≤ B ∧ 0 ≤ v 3})
    (hl : ∀ p, Close m s n ω p →
      ∃ v : V, ‖v‖ ≤ B ∧ 0 ≤ v 3 ∧ chart m ((√(n : ℝ))⁻¹ • v) = coords p) :
    ∃ v : V, ‖v‖ ≤ B ∧ 0 ≤ v 3 ∧ ∀ q ∈ trials m,
      finLogLikelihood nigLog (data s n ω) q ≤
        ∑ i, closedLog (chart m ((√(n : ℝ))⁻¹ • v)) (data s n ω i) := by
  let K := {v : V | ‖v‖ ≤ B ∧ 0 ≤ v 3}
  have hk : IsCompact K := by
    have he : K = Metric.closedBall (0 : V) B ∩ {v : V | 0 ≤ v 3} := by
      ext v
      simp [K, Metric.mem_closedBall]
    rw [he]
    exact (isCompact_closedBall _ _).inter_right
      (isClosed_le continuous_const (by fun_prop : Continuous fun v : V ↦ v 3))
  have hk0 : K.Nonempty := ⟨0, by simp [K,hB.le]⟩
  obtain ⟨v,hv,hmax⟩ := hk.exists_isMaxOn hk0 hc
  refine ⟨v,hv.1,hv.2,?_⟩
  have hb : BddAbove (finLogLikelihood nigLog (data s n ω) '' trials m) :=
    (NIGIGApprox.log_bounded hn hi).mono (image_mono fun _ hp ↦ hp.1)
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr (by omega)
  apply NIGIGApprox.near_upper hb (inv_pos.mpr hn')
  intro p hp he
  have hclose : Close m s n ω p := by
    refine ⟨hp, fun q hq ↦ ?_⟩
    rw [sampleLogLikelihood_eq_fin, sampleLogLikelihood_eq_fin]
    exact he q hq
  obtain ⟨w,hw,hw3,hw'⟩ := hl p hclose
  have hh : value m s n ω w ≤ value m s n ω v := hmax (show w ∈ K from ⟨hw,hw3⟩)
  rw [value_eq, value_eq, sub_le_sub_iff_right, hw'] at hh
  simpa only [closedLog_coords hp.1, finLogLikelihood] using hh

end Asymptotics.NIGNormalFit
