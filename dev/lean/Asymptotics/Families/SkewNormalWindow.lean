module

public import Asymptotics.Families.LeftEMGEdgeWindow
public import Asymptotics.Families.SkewNormalRace
public import Asymptotics.Families.SkewNormalBulk
import Mathlib.Analysis.Complex.ExponentialBounds

set_option linter.style.header false

/-! # The skew-normal smoothing window at a half-normal edge

Subtract the profiled hard fit and use the sample minimum as origin.
A linear bound on the profiled gain and an upper bound on early gaps
confine every competitive smooth fit. An affine lower bound on all gaps
controls the moving penalty sum. This gives the same limit experiment
as for a Gaussian-smoothed exponential edge.

## Deviations

This is a pathwise statement along subsequences on which the empirical
moments converge. It treats the displacement chart up to n/40. Entering
the chart and transferring laws to the original sample are separate.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.SkewLSGaussian

namespace Asymptotics.SkewNormalWindow

open LeftEMGEdgeRace LeftEMGEdgeWindow LeftEMGEdgePenalty
open Twopiece4GedRaceConvergence Twopiece4GedPathLaw

private theorem cutoff : (11 / 10 : ℝ) * (6 / 5) < 2 * loss 0 := by
  rw [loss_zero]
  linarith only [log_two_gt_d9]

/-- A sufficient criterion for a Gaussian selection profile to have the
universal smoothing limit along any diverging sequence of sample sizes.
Here `G` is the bulk gain and `Y` consists of the gaps above the minimum. -/
theorem smoothing_window {x : ℕ → ℝ} {N : ℕ → ℕ} (hN : Tendsto N atTop atTop)
    {f : ℕ → Point → ℝ} {G : ℕ → ℝ → ℝ} {Y : ℕ → ℕ → ℝ}
    (hf : ∀ᶠ j in atTop, f j 0 = 0 ∧ ContinuousOn (f j) smooth ∧
      ∀ p ∈ smooth, f j p = G j p.1 - (loss (-p.1 / p.2) +
        ∑ i ∈ Finset.range (N j - 1), loss ((Y j i - p.1) / p.2)))
    (hG : ∀ᶠ j in atTop, ∀ d ≤ (N j : ℝ) / 40, G j d ≤ 11 / 10 * max d 0)
    (hg : ∀ (u : ℕ → ℕ), Tendsto u atTop atTop → ∀ (d : ℕ → ℝ) (D : ℝ),
      Tendsto d atTop (𝓝 D) → Tendsto (fun i ↦ G (u i) (d i)) atTop (𝓝 D))
    (hy : ∀ i, Tendsto (fun j ↦ Y j i) atTop (𝓝 (gap x i)))
    {a A B : ℝ} (ha : 0 < a) (hA : 0 ≤ A)
    (hl : ∀ᶠ j in atTop, ∀ i < N j - 1, a * i - B ≤ Y j i)
    (hu : ∀ᶠ j in atTop, ∀ i < N j / 16, Y j i ≤ A + 6 / 5 * i) :
    ∃ K, SmoothingWinner.Window (0 : Point) (chart ∘ N) f smooth (limit x) K ∧
      ∀ᶠ j in atTop, K ⊆ chart (N j) ∧ ContinuousOn (f j) K := by
  obtain ⟨J, M, _, hwin⟩ := SmoothingGap.convex_window loss_pos loss_antitone
    cdf_strictLogConcave.concaveOn.neg hA (by norm_num) (by norm_num) cutoff
  obtain ⟨ε, hε, hgap⟩ := loss_gap (by norm_num : (0 : ℝ) < 11 / 10)
    (by norm_num : (0 : ℝ) < 11 / 10)
  let K := Icc (0 : ℝ) M ×ˢ Icc ε M
  have hpos : K ⊆ smooth := fun _ hp ↦ hε.trans_le hp.2.1
  have hchart (d : ℝ) : ∀ᶠ j in atTop, d ≤ (N j : ℝ) / 40 := by
    filter_upwards [(tendsto_natCast_atTop_atTop.comp hN).eventually
      (eventually_ge_atTop (40 * d))] with j hj
    change 40 * d ≤ (N j : ℝ) at hj
    linarith
  have hmove (u : ℕ → ℕ) (hv : Tendsto u atTop atTop) (z : ℕ → Point)
      (p : Point) (hp : 0 < p.2) (hz : Tendsto z atTop (𝓝 p)) :
      Tendsto (fun i ↦ f (u i) (z i)) atTop (𝓝 (limit x p)) := by
    have hd := hz.fst_nhds
    have ht := hz.snd_nhds
    have hP := loss_kernel.tendsto_sum ha (Y := fun i ↦ Y (u i)) (B := B)
      ((tendsto_sub_atTop_nat 1).comp (hN.comp hv)) (fun i ↦ (hy i).comp hv)
      (hv.eventually hl) hd ht hp
    have hL := loss_continuous.continuousAt.tendsto.comp (hd.neg.div ht hp.ne')
    rw [limit, ite_eq_left hp, criterion, sub_sub]
    apply ((hg u hv _ _ hd).sub (hL.add hP)).congr'
    filter_upwards [ht.eventually (lt_mem_nhds hp), hv.eventually hf] with i hi h
    exact (h.2.2 (z i) hi).symm
  refine ⟨K, ⟨isCompact_Icc.prod isCompact_Icc, hpos, by simp [smooth],
    by simp [limit], ?_, ?_, ?_⟩, ?_⟩
  · filter_upwards [hf, hG, hu, hN.eventually (eventually_ge_atTop (16 * J + 48))]
      with j hj hb he hn
    refine ⟨hj.1, ?_⟩
    intro p hp hc
    have ht := hp.1
    rw [hj.2.2 p ht, sub_nonneg] at hc
    have hs : 0 ≤ ∑ i ∈ Finset.range (N j - 1), loss ((Y j i - p.1) / p.2) :=
      Finset.sum_nonneg fun i _ ↦ loss_nonneg _
    have hg' := hb p.1 hp.2
    have hp0 : 0 ≤ p.1 := by
      by_contra! h
      rw [max_eq_right h.le] at hg'
      linarith only [hc, hs, hg', loss_pos (-p.1 / p.2)]
    rw [max_eq_left hp0] at hg'
    have hcut : 2 * p.1 ≤ 6 / 5 * ((N j / 16 : ℕ) : ℝ) := by
      have hnn : (2 : ℝ) * N j ≤ 48 * ((N j / 16 : ℕ) : ℝ) := by
        exact_mod_cast (show 2 * N j ≤ 48 * (N j / 16) by omega)
      have hle : p.1 ≤ (N j : ℝ) / 40 := hp.2
      linarith only [hle, hnn]
    obtain ⟨_, hM, hT⟩ := hwin (by omega : J ≤ N j / 16) ht hcut he (by
      intro k hk
      have hk' := Finset.range_subset_range.mpr (show k ≤ N j - 1 by omega)
      refine (Finset.sum_le_sum_of_subset_of_nonneg hk' (fun i _ _ ↦ loss_nonneg _)).trans ?_
      exact (le_add_of_nonneg_left (loss_nonneg _)).trans (hc.trans hg'))
    refine ⟨⟨hp0, hM⟩, ?_, hT⟩
    by_contra! h
    have hlt := hgap (R := 0) ht h le_rfl le_rfl hg' (by positivity)
      (le_add_of_nonneg_right hs)
    linarith only [hc, hlt]
  · intro p hp
    exact ⟨(hchart p.1).mono fun _ h ↦ ⟨hp, h⟩,
      hmove id tendsto_id _ p hp tendsto_const_nhds⟩
  · intro u hv z p hp hz
    exact hmove u hv z p (hpos hp) hz
  · filter_upwards [hchart M, hf] with j hM hj
    exact ⟨fun _ hp ↦ ⟨hpos hp, hp.1.2.trans hM⟩, hj.2.1.mono hpos⟩

open SkewNormalRace SkewNormalChart HalfNormalSelectionRate SkewNormalBulk

theorem low_scaled_limit {b : ℝ} (hb : 0 < b) {x : ℕ → ℝ} (hx : ∀ i, 0 < x i) :
    Tendsto (fun n : ℕ ↦ (n : ℝ) * c b * low n (obs b n x)) atTop (𝓝 (x 0)) := by
  apply (min_limit hb hx).congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  rw [low, dite_eq_left hn, obs_min hb hn hx]

theorem low_limit {b : ℝ} (hb : 0 < b) {x : ℕ → ℝ} (hx : ∀ i, 0 < x i) :
    Tendsto (fun n : ℕ ↦ low n (obs b n x)) atTop (𝓝 0) := by
  have hN := (tendsto_natCast_atTop_atTop (R := ℝ)).atTop_mul_const (c_pos hb)
  apply ((low_scaled_limit hb hx).div_atTop hN).congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  exact mul_div_cancel_left₀ _ (mul_pos (Nat.cast_pos.mpr hn) (c_pos hb)).ne'

/-- Once the two empirical moments converge, no further conditions on
the bulk of the ordered sample are needed for this argmax comparison. -/
theorem window {b : ℝ} (hb : 0 < b) :
    ∀ᵐ x ∂stdExpSpace,
      Tendsto (fun n ↦ avg n (obs b n x)) atTop (𝓝 (HalfNormalProfileRate.m (sqrt 2*b))) →
      Tendsto (fun n ↦ sq n (obs b n x)) atTop (𝓝 (b^2)) →
      ∃ K, SmoothingWinner.Window (0 : Point) chart (fun n ↦ objective b n (obs b n x))
        smooth (limit x) K ∧
        ∀ᶠ n in atTop, K ⊆ chart n ∧ ContinuousOn (objective b n (obs b n x)) K := by
  filter_upwards [raw_positive, tail_good, race_upper_ae] with x hx hg hu
  intro ha hs
  obtain ⟨A, hA, hu⟩ := hu
  obtain ⟨B, hl⟩ := depth_lower hb hx hg
  have hm := low_limit hb hx
  refine smoothing_window (N := id) (Y := fun n ↦ depth b n x) tendsto_id ?_
    (gain_bound hb hm ha hs) ?_ (depth_limit hb hx) (B := B)
    (by norm_num : (0 : ℝ) < 1/4) hA (.of_forall hl) ?_
  · filter_upwards [eventually_gt_atTop 0] with n hn
    refine ⟨by simp [objective], objective_cont hb _ _, ?_⟩
    intro p hp
    rw [objective, ite_eq_left (show 0 < p.2 from hp)]
    simp only [low, dite_eq_left hn, penalty_split hb hn hx, id_eq]
  · intro u hv d D hd
    exact gain_limit hb hv (hm.comp hv) (ha.comp hv) (hs.comp hv) hd
  · refine .of_forall fun n i hi ↦ ?_
    change i < n / 16 at hi
    exact (depth_upper hb hx (by omega : i + 1 < n)).trans (hu n i hi)

end Asymptotics.SkewNormalWindow
