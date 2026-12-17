module

public import Asymptotics.Families.NIGNormalCompactMax
public import Asymptotics.Families.NIGNormalWindow
import Mathlib.Tactic

set_option linter.style.header false

/-! # Localization of all NIG winners at Gaussian truth

A supported boundary optimum is a limit of ordinary near maximizers.
The bounded chart image is compact, so the same tangent representation
covers both ordinary and boundary winners. Comparison with every local
chart trial then follows by continuity from the ordinary trials.

## Deviations

The hypothesis localizes all ordinary near maximizers. The competitor
radius is arbitrary and need not equal the radius bounding the winners.
-/

@[expose] public section
open Set Real Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGNormalFit
open NIGNormalDecision NIGBoundaryNormalInformation
open NIGDistinctEscape (nigLog)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {m : Mask} {n : ℕ} {u : V}

private theorem total_limit (m : Mask) {y : Fin n → ℝ}
    (hv : 0 < 1 + u 1) (hb : 0 ≤ u 3)
    (hx : ∀ i, 0 < 1 + u 2 * ((y i - u 0) / sqrt (1 + u 1))) :
    Tendsto (fun v ↦ ∑ i, closedLog v (y i)) (𝓝[coords '' trials m] u)
      (𝓝 (∑ i, closedLog u (y i))) := by
  apply tendsto_finsetSum
  intro i _
  apply (closedLog_continuous hv hb (hx i)).mono
  rintro _ ⟨p,hp,rfl⟩
  exact (coords_pos hp.1).le

private theorem win_close {s : IIDSample P (gaussianReal 0 1)} {ω : Ω}
    (hn : 0 < n) (hw : Win m (data s n ω) u) :
    u ∈ closure (coords '' {p | Close m s n ω p}) ∧
    ∀ q ∈ trials m, finLogLikelihood nigLog (data s n ω) q ≤
      ∑ i, closedLog u (data s n ω i) := by
  rcases hw with ⟨p,hp,rfl,hw⟩ | ⟨hu,hb,hv,hx,hw⟩
  · refine ⟨subset_closure ⟨p,⟨hp,?_⟩,rfl⟩,?_⟩
    · intro q hq
      rw [sampleLogLikelihood_eq_fin,sampleLogLikelihood_eq_fin]
      exact (hw q hq).trans (le_add_of_nonneg_right (by positivity))
    · simpa only [closedLog_coords hp.1,finLogLikelihood] using hw
  have := mem_closure_iff_nhdsWithin_neBot.mp hu
  have hmax : ∀ q ∈ trials m, finLogLikelihood nigLog (data s n ω) q ≤
      ∑ i, closedLog u (data s n ω i) := by
    simpa only [closedLog,hb,ite_true] using hw
  refine ⟨?_,hmax⟩
  have ht := total_limit m hv hb.ge hx
  apply mem_closure_of_tendsto (tendsto_id.mono_left
    (nhdsWithin_le_nhds : 𝓝[coords '' trials m] u ≤ 𝓝 u))
  filter_upwards [self_mem_nhdsWithin,ht.eventually
    (lt_mem_nhds (sub_lt_self _ (by positivity : 0 < (n : ℝ)⁻¹)))] with v h hv
  obtain ⟨p,hp,rfl⟩ := h
  refine ⟨p,⟨hp,?_⟩,rfl⟩
  intro q hq
  rw [sampleLogLikelihood_eq_fin,sampleLogLikelihood_eq_fin]
  apply (hmax q hq).trans
  simpa only [closedLog_coords hp.1,finLogLikelihood,data] using
    (sub_lt_iff_lt_add.mp hv).le

private theorem compact_chart (m : Mask) (L : ℝ) :
    ∀ᶠ n : ℕ in atTop, IsClosed
      ((fun v ↦ chart m ((√(n : ℝ))⁻¹ • v)) '' (Metric.closedBall (0 : V) L ∩ cone m)) := by
  have hc : IsClosed (cone m) := by
    have h : IsClosed {v : V | tangent m v} := by
      cases m with
      | free => simp [tangent]
      | location k => exact isClosed_eq (by fun_prop) (by fun_prop)
      | both k =>
        simp only [tangent,Set.ofPred_and]
        exact IsClosed.inter (isClosed_eq (by fun_prop) (by fun_prop))
          (isClosed_eq (by fun_prop) (by fun_prop))
    exact h.inter (isClosed_le continuous_const (by fun_prop : Continuous fun v : V ↦ v 3))
  obtain ⟨δ,hδ,hd⟩ := Metric.eventually_nhds_iff.mp
    ((chart_smooth m).eventually (by norm_num))
  have ht : Tendsto (fun n : ℕ ↦ (√(n : ℝ))⁻¹ * L) atTop (𝓝 0) := by
    simpa using ((Real.tendsto_sqrt_atTop.comp
      (tendsto_natCast_atTop_atTop (R := ℝ))).inv_tendsto_atTop.mul_const L)
  filter_upwards [ht.eventually_lt_const hδ] with n hn
  refine (((isCompact_closedBall _ _).inter_right hc).image_of_continuousOn ?_).isClosed
  intro v hv
  have hv' : ‖v‖ ≤ L := by simpa only [Metric.mem_closedBall,dist_zero_right] using hv.1
  have hd' : dist ((√(n : ℝ))⁻¹ • v) 0 < δ := by
    rw [dist_zero_right,norm_smul,norm_of_nonneg (by positivity : 0 ≤ (√(n : ℝ))⁻¹)]
    exact (mul_le_mul_of_nonneg_left hv' (by positivity)).trans_lt hn
  exact ((hd hd').continuousAt.comp
    (show ContinuousAt (fun z : V ↦ (√(n : ℝ))⁻¹ • z) v by fun_prop)).continuousWithinAt

/-- Every winning moment vector has a bounded tangent representative
and dominates all local competitors, including those of zero shape. -/
theorem witness (m : Mask) (s : IIDSample P (gaussianReal 0 1)) {R : ℝ} (hR : 0 < R) :
    ∃ L > (0 : ℝ), ∀ Q > (0 : ℝ), ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop,
      (∀ p, Close m s n ω p → ‖√(n : ℝ) • coords p‖ ≤ R) →
      ∀ u, Win m (data s n ω) u → ∃ v ∈ cone m, ‖v‖ ≤ L ∧
        chart m ((√(n : ℝ))⁻¹ • v) = u ∧
        ∀ w : V, ‖w‖ ≤ Q → 0 ≤ w 3 → value m s n ω w ≤ value m s n ω v := by
  obtain ⟨L,hL,hl⟩ := rescale_trials m hR
  refine ⟨L,hL,?_⟩
  intro Q hQ
  filter_upwards [window m s hQ] with ω hw
  filter_upwards [hw,hl,compact_chart m L,eventually_gt_atTop 0] with n hw hl hc hn hb u hu
  obtain ⟨hu,hmax⟩ := win_close hn hu
  have hs : coords '' {p | Close m s n ω p} ⊆
      (fun v ↦ chart m ((√(n : ℝ))⁻¹ • v)) '' (Metric.closedBall (0 : V) L ∩ cone m) := by
    rintro _ ⟨p,hp,rfl⟩
    obtain ⟨v,hv,hc,he⟩ := hl p hp.1 (hb p hp)
    exact ⟨v,⟨by simpa only [Metric.mem_closedBall,dist_zero_right] using hv,hc⟩,he⟩
  obtain ⟨v,⟨hv,hc⟩,he⟩ := hc.closure_subset_iff.mpr hs hu
  refine ⟨v,hc,by simpa only [Metric.mem_closedBall,dist_zero_right] using hv,he,?_⟩
  change chart m ((√(n : ℝ))⁻¹ • v) = u at he
  intro w hwQ hw3
  rw [value_eq,value_eq,sub_le_sub_iff_right,he]
  let z := chart m ((√(n : ℝ))⁻¹ • w)
  obtain ⟨hz,hv,hx,_⟩ := hw.2 w hwQ hw3
  have hz3 : 0 ≤ z 3 := by
    unfold z
    rw [chart_shape,PiLp.smul_apply,smul_eq_mul]
    exact mul_nonneg (by positivity) hw3
  have := mem_closure_iff_nhdsWithin_neBot.mp hz
  apply le_of_tendsto (total_limit m (u := z) (y := data s n ω) hv hz3 (fun i ↦ hx i i.isLt))
  filter_upwards [self_mem_nhdsWithin] with v hv
  obtain ⟨p,hp,rfl⟩ := hv
  simpa only [closedLog_coords hp.1,finLogLikelihood] using hmax p hp

end Asymptotics.NIGNormalFit
