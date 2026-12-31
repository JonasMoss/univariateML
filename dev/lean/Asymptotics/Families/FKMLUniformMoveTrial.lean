module

public import Asymptotics.Families.FKMLUniformMove
import all Asymptotics.Families.FKMLUniformPositive
import all Asymptotics.Families.FKMLUniformRates
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Free FKML trials at moving endpoints

A root-n shape trial at the true endpoints can move to within n⁻²
of each sample extreme at asymptotically negligible loss.

## Deviations
The fixed-endpoint shape gain limit is a hypothesis. The result applies
along all paths with converging scaled spacings and edge moments.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.Threshold
namespace Asymptotics.FKMLGlobal.Uniform.Cone.Move

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {m S : ℝ}
  (y : IIDSample P (Strong.law (param m S))) {w : Ω}
  {f : Bool → Bool} {n : ℕ} {q p : Chart} {N : ℕ → ℕ} {e : ℝ × ℝ}

private theorem beat (hq : q ∈ freeDomain f)
    (hm : IsMaxOn (extendedTotal y logE n w) (freeDomain f) q)
    (hp : p ∈ freeDomain f) (hf : Positive y n w p) :
    relative y n w p ≤ relative y n w q := by
  have he : extendedTotal y logE n w = fun z ↦ ∑ i : Fin n, logE (y.obs i w) z := by
    funext z
    exact (Fin.sum_univ_eq_sum_range (fun i ↦ logE (y.obs i w) z) n).symm
  rw [he, max_log_iff (show freeDomain f ⊆ domain from inter_subset_left) hq] at hm
  have hle := isMaxOn_iff.mp hm _ hp
  have ht := Finset.prod_pos (s := Finset.univ) fun i _ ↦ hf i
  exact sub_le_sub_right (add_le_add_left (log_le_log ht hle) _) _

theorem edge_moments (hs : 0 < S) :
    ∀ᵐ w ∂P, ∃ M, Tendsto (fun n ↦ empiricalMean y (moment m S) n w) atTop (𝓝 M) :=
  moment_limit y hs

theorem span_width_limit (hn : Tendsto N atTop atTop)
    (he : Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e)) :
    Tendsto (fun j ↦ spanWidth y (N j) w) atTop (𝓝 (2 * S)) := by
  have hN : Tendsto (fun j ↦ (N j : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hn
  refine unscale (B := e.1 + e.2) hN ((he.fst_nhds.add he.snd_nhds).congr fun j ↦ ?_)
  simp only [spacing, spanWidth]
  ring

def shiftL (n : ℕ) (w : Ω) := m - cleared y false n w
def shiftR (n : ℕ) (w : Ω) := m + cleared y true n w

private theorem clear_width (hs : 0 < S) (hn : Tendsto N atTop atTop)
    (he : Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e)) :
    Tendsto (fun j ↦ widthGain S (N j) (shiftR y (N j) w - shiftL y (N j) w) -
      widthGain S (N j) (spanWidth y (N j) w)) atTop (𝓝 0) := by
  have h := (cleared_limit y hn he false).add (cleared_limit y hn he true)
  have hd := width_limit (S := S) (D := fun j ↦ shiftR y (N j) w - shiftL y (N j) w)
    (e := e.1 + e.2) hs hn (h.congr fun j ↦ by unfold shiftR shiftL; ring)
  simpa only [sub_self] using! hd.sub (span_limit y hs hn he)

private theorem clear_motion (hs : 0 < S) (hn : Tendsto N atTop atTop)
    (he : Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e)) :
    ∃ K > 0, ∀ᶠ j in atTop, let n := N j
      shiftL y n w < shiftR y n w ∧ shiftR y n w - shiftL y n w ≤ 4 * S ∧
      1 ≤ 2 * (2 * S) * (n : ℝ) ^ 2 ∧
      motion m S (shiftL y n w) (shiftR y n w) / (2 * S) ≤ K / n / 4 := by
  have hN : Tendsto (fun j ↦ (N j : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hn
  have hl := cleared_limit y hn he false
  have hr := cleared_limit y hn he true
  have hw : Tendsto (fun j ↦ shiftR y (N j) w - shiftL y (N j) w) atTop (𝓝 (2 * S)) := by
    have h := (unscale hN hl).add (unscale hN hr)
    rw [← two_mul] at h
    exact h.congr fun j ↦ by unfold shiftR shiftL; ring
  have hD := (((hl.abs.add hr.abs).div_const (2 * S)).mul_const 4)
  let k := (|e.1| + |e.2|) / (2 * S) * 4
  have hk : k < k + 1 := by linarith
  have hc := ((tendsto_pow_atTop (show 2 ≠ 0 by norm_num)).comp hN).const_mul_atTop
    (show 0 < 2 * (2 * S) by positivity)
  refine ⟨k + 1, by unfold k; positivity, ?_⟩
  filter_upwards [hw.eventually (lt_mem_nhds (show 0 < 2 * S by positivity)),
    hw.eventually (gt_mem_nhds (show 2 * S < 4 * S by linarith)),
    hc.eventually (eventually_ge_atTop 1), hD.eventually (gt_mem_nhds hk),
    hN.eventually (eventually_gt_atTop 0)] with j h1 h2 h3 h4 h5
  refine ⟨sub_pos.mp h1, h2.le, h3, ?_⟩
  rw [le_div_iff₀ (by norm_num : (0 : ℝ) < 4), le_div_iff₀ h5]
  refine le_trans ?_ h4.le
  simp only [motion, shiftL, shiftR, sub_sub_sub_cancel_left, add_sub_add_left_eq_sub,
    abs_mul, abs_of_pos h5, abs_sub_comm (cleared y true (N j) w) S]
  exact le_of_eq (by ring)

/-- A trial at the fixed endpoints transfers to the actual global maximizer.
All hypotheses concern the input path, the trial shape and the fixed-endpoint
gain. No endpoint rate is assumed for the fitted parameters. -/
theorem lower_path (hs : 0 < S) (hn : Tendsto N atTop atTop)
    (he : Tendsto (fun j ↦ spacing y (N j) w) atTop (𝓝 e))
    {M v g : ℝ} {C : ℕ → Pair} {Q : ℕ → Chart}
    (hx : ∀ i, y.obs i w ∈ Ioo (m - S) (m + S))
    (hm : Tendsto (fun j ↦ empiricalMean y (moment m S) (N j) w) atTop (𝓝 M))
    (hc : ∀ᶠ j in atTop, C j ∈ feasible f)
    (hv : Tendsto (fun j ↦ √(N j : ℝ) * (C j false + C j true)) atTop (𝓝 v))
    (hg : Tendsto (fun j ↦ shapeGain y (N j) w (m - S) (m + S) (C j)) atTop (𝓝 g))
    (hq : ∀ᶠ j in atTop, Q j ∈ freeDomain f ∧
      IsMaxOn (extendedTotal y logE (N j) w) (freeDomain f) (Q j)) :
    ∃ B : ℕ → ℝ, Tendsto B atTop (𝓝 g) ∧
      ∀ᶠ j in atTop, B j ≤ relative y (N j) w (Q j) := by
  have hN : Tendsto (fun j ↦ (N j : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hn
  have h0 := hn.eventually (eventually_gt_atTop 0)
  have hs0 : Tendsto (fun j ↦ C j false + C j true) atTop (𝓝 0) := by
    refine (hv.div_atTop (tendsto_sqrt_atTop.comp hN)).congr' ?_
    filter_upwards [h0] with j hj
    exact mul_div_cancel_left₀ _ (by positivity)
  obtain ⟨K, hK, ht⟩ := clear_motion y hs hn he
  have hE := (hv.mul ((factor_limit (mul_pos (by norm_num : (0 : ℝ) < 2) hs) hK).comp hN)).mul hm
  have hB := (hg.sub hE).add (clear_width y hs hn he)
  rw [mul_zero, zero_mul, sub_zero, add_zero] at hB
  refine ⟨_, hB, ?_⟩
  filter_upwards [hc, ht, h0, hq, hs0.eventually (gt_mem_nhds zero_lt_one)] with
    j hj hh hn' hfit hc'
  obtain ⟨hl, hu, hC, hd⟩ := hh
  have h1 := (hj false).1
  have h2 := (hj true).1
  obtain ⟨hp, hL⟩ := sample_lower y (C := C j) (w := w) ⟨h1, by linarith⟩ ⟨h2, by linarith⟩
    hs hl hu hn' hK hC hd hx (by
      intro i
      have h := (radius_spec y false m hn' w).1 i
      simp only [orient, Bool.false_eq_true, ite_false] at h
      unfold shiftL cleared
      linarith) (by
      intro i
      have h := (radius_spec y true m hn' w).1 i
      simp only [orient, ite_true] at h
      unfold shiftR cleared
      linarith)
  refine le_trans ?_ (beat y hfit.1 hfit.2 (chart_mem hl hj) hp)
  rw [split_gain y hp]
  apply add_le_add_left
  simp only [Function.comp_apply]
  rw [show √(N j : ℝ) * (C j false + C j true) *
      (√(N j : ℝ) * lossFactor (2 * S) K (N j)) =
      (N j : ℝ) * (C j false + C j true) * lossFactor (2 * S) K (N j) by
    rw [mul_mul_mul_comm, mul_self_sqrt (by positivity)]
    ring]
  linarith

end Asymptotics.FKMLGlobal.Uniform.Cone.Move
