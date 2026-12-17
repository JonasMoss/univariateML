module

public import Asymptotics.Families.NIGNormalCompactMax
public import Asymptotics.Families.NIGNormalWindow
import Mathlib.Tactic
import Mathlib.Topology.Sequences

set_option linter.style.header false

/-! # Approaching supported boundary scores with ordinary trials

An upper bound on the ordinary log likelihood passes to every supported
point of the closed moment chart. In particular every compatible mask
can approximate standard normal truth on every finite sample.

## Deviations

Positive variance and strict support are required at the limiting point.
The comparison with truth uses no probabilistic regularity of the data.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGNormalFit
open NIGNormalDecision NIGBoundaryNormalInformation NIGBoundaryNormalSeam
open NIGDistinctEscape (nigLog)

theorem zero_mem (m : Mask) : (0 : V) ∈ closure (coords '' trials m) := by
  let e : V := WithLp.toLp 2 ![0,0,0,1]
  have ht : Tendsto (fun t : ℝ ↦ t • e) (𝓝[>] 0) (𝓝 (0 : V)) := by
    simpa using (show Tendsto (fun t : ℝ ↦ t • e) (𝓝[>] 0) (𝓝 ((0 : ℝ) • e)) from
      (continuous_id.smul continuous_const).continuousAt.tendsto.mono_left nhdsWithin_le_nhds)
  have hl := (chart_smooth m).continuousAt.tendsto.comp ht
  rw [chart_zero] at hl
  apply mem_closure_of_tendsto hl
  filter_upwards [ht.eventually (accessible m), self_mem_nhdsWithin] with t ha ht
  exact ha (show 0 < t * 1 by simpa using (show 0 < t from ht))

theorem closed_le {m : Mask} {n : ℕ} (y : Fin n → ℝ) {u : V}
    (hu : u ∈ closure (coords '' trials m)) (hv : 0 < 1 + u 1) (hb : 0 ≤ u 3)
    (hs : ∀ i, 0 < 1 + u 2 * ((y i - u 0) / sqrt (1 + u 1)))
    {b : ℝ} (h : ∀ p ∈ trials m, finLogLikelihood nigLog y p ≤ b) :
    ∑ i, closedLog u (y i) ≤ b := by
  obtain ⟨v, hm, hl⟩ := mem_closure_iff_seq_limit.mp hu
  have hr : Tendsto v atTop (𝓝[{u : V | 0 ≤ u 3}] u) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨hl, Eventually.of_forall fun k ↦ ?_⟩
    obtain ⟨p,hp,hp'⟩ := hm k
    rw [← hp']
    exact (coords_pos hp.1).le
  have ht : Tendsto (fun k ↦ ∑ i, closedLog (v k) (y i)) atTop
      (𝓝 (∑ i, closedLog u (y i))) :=
    tendsto_finsetSum _ fun i _ ↦ (closedLog_continuous hv hb (hs i)).tendsto.comp hr
  apply le_of_tendsto ht
  refine Eventually.of_forall fun k ↦ ?_
  obtain ⟨p,hp,hp'⟩ := hm k
  rw [← hp']
  simpa only [closedLog_coords hp.1, finLogLikelihood] using h p hp

theorem closedLog_zero (x : ℝ) : closedLog 0 x = truth x := by
  norm_num [closedLog,proxy,smoothSecond,smoothLog,D,truth]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem close_truth_of_pos {m : Mask} {s : IIDSample P (gaussianReal 0 1)}
    {n : ℕ} (hn : 0 < n) {ω : Ω} {p : Param} (hp : Close m s n ω p) :
    (∑ j ∈ Finset.range n, truth (s.obs j ω)) ≤ sampleLogLikelihood s nigLog n ω p + 1 := by
  have h : ∀ q ∈ trials m, finLogLikelihood nigLog (data s n ω) q ≤
      sampleLogLikelihood s nigLog n ω p + (n : ℝ)⁻¹ := by
    intro q hq
    have hc := hp.2 q hq
    rw [sampleLogLikelihood_eq_fin] at hc
    exact hc
  have hc := closed_le _ (zero_mem m) (by simp) (by simp) (by simp) h
  simp only [closedLog_zero] at hc
  rw [← Fin.sum_univ_eq_sum_range (fun j ↦ truth (s.obs j ω)) n]
  exact hc.trans (add_le_add_right (inv_le_one_of_one_le₀
    (show (1 : ℝ) ≤ n by exact_mod_cast hn)) _)

theorem close_truth (m : Mask) (s : IIDSample P (gaussianReal 0 1)) :
    ∀ᵐ ω ∂P, ∀ᶠ n : ℕ in atTop, ∀ p, Close m s n ω p →
      (∑ j ∈ Finset.range n, truth (s.obs j ω)) ≤ sampleLogLikelihood s nigLog n ω p + 1 :=
  ae_of_all _ fun _ ↦ (eventually_gt_atTop 0).mono fun _ hn _ hp ↦ close_truth_of_pos hn hp

end Asymptotics.NIGNormalFit
