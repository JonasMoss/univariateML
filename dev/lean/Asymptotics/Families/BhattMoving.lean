module

public import Asymptotics.Families.BhattMass
public import Asymptotics.Families.BhattExperiment

set_option linter.style.header false

/-! # Moving trials for the Bhattacharjee uniform experiment

The change in interval normalisation gives a linear limiting drift.
The nearest endpoint contributes an infinite series of Gaussian losses,
and the opposite endpoint contributes a vanishing error in the sum.

## Deviations

The moving trial result requires a positive limiting width. The hard
trial is assigned its exact relative log likelihood of zero separately.
-/

@[expose] public section
open Real Set Filter Topology

namespace Asymptotics.BhattMoving
open BhattRace BhattDepth BhattExperiment LeftEMGEdgeRace
open BhattMass (mass)

noncomputable def sample (held : Bool) (w : Path) (n : ℕ) (p : Point) :=
  if 0 < p.2 then
    drift n (hard held w n) (total p.1) + ∑ i ∈ Finset.range n,
      log (mass n (depth n i w.2) (offset held w n p (w.1 i))
        (offset held w n p (!w.1 i)) p.2)
  else 0

theorem drift_le {n : ℕ} {b d : ℝ} (hb : b < (n : ℝ)) (hd : b + d < (n : ℝ)) :
    drift n b d ≤ n * d / (n - b - d) := by
  have hD := sub_pos.mpr hb
  have hF : 0 < (n : ℝ) - b - d := by linarith
  have h : 0 < 1 - d / (n - b) := sub_pos.mpr ((div_lt_one hD).mpr (by linarith))
  have hl := log_le_sub_one_of_pos (inv_pos.mpr h)
  rw [log_inv, show (1 - d / (n - b))⁻¹ - 1 = d / (n - b - d) by
    rw [show 1 - d / (n - b) = (n - b - d) / (n - b) by field_simp, inv_div]
    field_simp
    ring] at hl
  rw [drift, mul_div_assoc, neg_mul, ← mul_neg]
  exact mul_le_mul_of_nonneg_left hl (Nat.cast_nonneg _)

theorem le_drift {n : ℕ} {b d : ℝ} (hb : b < (n : ℝ)) (hd : b + d < (n : ℝ)) :
    n * d / (n - b) ≤ drift n b d := by
  have h := log_le_sub_one_of_pos
    (sub_pos.mpr ((div_lt_one (sub_pos.mpr hb)).mpr (show d < n - b by linarith)))
  rw [drift, mul_div_assoc, neg_mul, ← mul_neg]
  exact mul_le_mul_of_nonneg_left (by linarith) (Nat.cast_nonneg _)

private theorem ratio_limit {u : ℕ → ℕ} {b d : ℕ → ℝ} {B D : ℝ}
    (hu : Tendsto u atTop atTop) (hb : Tendsto b atTop (𝓝 B)) (hd : Tendsto d atTop (𝓝 D)) :
    Tendsto (fun j ↦ u j * d j / (u j - b j)) atTop (𝓝 D) := by
  have hn := (tendsto_natCast_atTop_atTop (R := ℝ)).comp hu
  have h := hd.div ((hb.div_atTop hn).const_sub 1) (by norm_num)
  rw [sub_zero, div_one] at h
  refine h.congr' ?_
  filter_upwards [hu.eventually (eventually_gt_atTop 0)] with j hj
  simp only [Function.comp_apply, Pi.div_apply]
  rw [show 1 - b j / u j = (u j - b j) / (u j : ℝ) by field_simp,
    div_div_eq_mul_div, mul_comm]

theorem drift_limit {u : ℕ → ℕ} {b d : ℕ → ℝ} {B D : ℝ}
    (hu : Tendsto u atTop atTop) (hb : Tendsto b atTop (𝓝 B)) (hd : Tendsto d atTop (𝓝 D)) :
    Tendsto (fun j ↦ drift (u j) (b j) (d j)) atTop (𝓝 D) := by
  have hn := (tendsto_natCast_atTop_atTop (R := ℝ)).comp hu
  have h : ∀ᶠ j in atTop, b j < u j ∧ b j + d j < u j := by
    filter_upwards [hb.eventually (gt_mem_nhds (lt_add_one B)),
      (hb.add hd).eventually (gt_mem_nhds (lt_add_one (B + D))),
      hn.eventually (eventually_ge_atTop (B + 1)),
      hn.eventually (eventually_ge_atTop (B + D + 1))] with j h1 h2 h3 h4
    exact ⟨h1.trans_le h3, h2.trans_le h4⟩
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' (ratio_limit hu hb hd)
    (ratio_limit hu (hb.add hd) hd) (h.mono fun j hj ↦ le_drift hj.1 hj.2) ?_
  filter_upwards [h] with j hj
  rw [← sub_sub]
  exact drift_le hj.1 hj.2

theorem continuousOn_chart {w : Path} (held : Bool) {n : ℕ} (hn : 0 < n)
    (hb : hard held w n < n) : ContinuousOn (sample held w n) (chart held w n) := by
  intro p hp
  have ht := hp.1.1
  have htot : hard held w n + total p.1 < n := by
    linarith [hp.2, show (0 : ℝ) < n by exact_mod_cast hn]
  have hpos : 0 < 1 - total p.1 / (n - hard held w n) :=
    sub_pos.mpr ((div_lt_one (sub_pos.mpr hb)).mpr (by linarith))
  have ho (b : Bool) : ContinuousAt (fun q : Point ↦ offset held w n q b) p := by
    cases b <;> simp only [offset, side, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  have hm (i : ℕ) : 0 < mass n (depth n i w.2) (offset held w n p (w.1 i))
      (offset held w n p (!w.1 i)) p.2 := by
    apply BhattMass.pos ht
    unfold hard total at htot
    unfold offset side
    cases w.1 i <;> simp <;> linarith
  apply ContinuousAt.continuousWithinAt
  unfold sample
  apply ContinuousAt.congr_of_eventuallyEq _ (f := fun q : Point ↦
    drift n (hard held w n) (total q.1) + ∑ i ∈ Finset.range n,
      log (mass n (depth n i w.2) (offset held w n q (w.1 i))
        (offset held w n q (!w.1 i)) q.2))
  · filter_upwards [continuous_snd.continuousAt.eventually (lt_mem_nhds ht)] with q hq
    exact ite_eq_left hq
  refine ContinuousAt.add ?_ (tendsto_finsetSum _ fun i _ ↦ ?_)
  · unfold drift
    refine ContinuousAt.mul continuousAt_const (ContinuousAt.log ?_ hpos.ne')
    unfold total
    fun_prop
  refine ContinuousAt.log ?_ (hm i).ne'
  unfold mass
  have hc := UnivariateML.SkewLSGaussian.cdf_continuous
  refine ContinuousAt.sub (ContinuousAt.add (hc.continuousAt.comp ?_)
    (hc.continuousAt.comp ?_)) continuousAt_const
  · exact (continuousAt_const.sub (ho _)).div continuousAt_snd ht.ne'
  · exact (continuousAt_const.sub (ho _)).div continuousAt_snd ht.ne'

/-- Every moving trial with limiting width strictly above zero has
the pathwise limiting log likelihood, even along a subsequence. -/
theorem moving {w : Path} (hw : Good w) (held : Bool) {u : ℕ → ℕ}
    (hu : Tendsto u atTop atTop) {z : ℕ → Point} {p : Point} (hp : 0 < p.2)
    (hz : Tendsto z atTop (𝓝 p)) :
    Tendsto (fun j ↦ sample held w (u j) (z j)) atTop (𝓝 (limit held w p)) := by
  let a (b : Bool) := base held w b + side p.1 b
  have ho (b : Bool) : Tendsto (fun j ↦ offset held w (u j) (z j) b) atTop (𝓝 (a b)) := by
    refine ((start_limit hw held b).comp hu).add ?_
    cases b
    · exact hz.fst_nhds.snd_nhds
    · exact hz.fst_nhds.fst_nhds
  let B := max 0 (max (a true) (a false)) + 1
  have hB : 0 < B := by unfold B; positivity
  have hcap : ∀ᶠ j in atTop, ∀ b : Bool, offset held w (u j) (z j) b ≤ B := by
    have h (b : Bool) : a b < B := by
      apply lt_add_of_le_of_pos _ zero_lt_one
      cases b
      · exact le_max_of_le_right (le_max_right _ _)
      · exact le_max_of_le_right (le_max_left _ _)
    filter_upwards [(ho true).eventually (ge_mem_nhds (h true)),
      (ho false).eventually (ge_mem_nhds (h false))] with j h1 h2 b
    cases b
    · exact h2
    · exact h1
  obtain ⟨C, _, hl, _⟩ := BhattDepth.lower hw.2
  let Y (j i : ℕ) := depth (u j) i w.2 - offset held w (u j) (z j) (w.1 i)
  let E (i : ℕ) := gap held w i - side p.1 (w.1 i)
  have hY (i : ℕ) : Tendsto (fun j ↦ Y j i) atTop (𝓝 (E i)) := by
    unfold E gap
    rw [sub_sub]
    exact ((depth_limit hw.2 i).comp hu).sub (ho (w.1 i))
  have hlow : ∀ᶠ j in atTop, ∀ i < u j, 1 / 10 * (i : ℝ) - (C + B) ≤ Y j i := by
    filter_upwards [hcap] with j hj i hi
    unfold Y
    linarith only [hl (u j) i hi, hj (w.1 i)]
  have hs := LeftEMGEdgePenalty.loss_kernel.tendsto_sum (by norm_num : (0 : ℝ) < 1 / 10)
    (Y := Y) (E := E) hu hY hlow (tendsto_const_nhds (x := (0 : ℝ))) hz.snd_nhds hp
  simp only [sub_zero] at hs
  have hres := BhattMass.signed (z := fun j i ↦ depth (u j) i w.2)
    (L := fun j i ↦ offset held w (u j) (z j) (w.1 i))
    (R := fun j i ↦ offset held w (u j) (z j) (!w.1 i)) hu hp hz.snd_nhds hB (by
      filter_upwards [hcap] with j hj i hi
      exact ⟨⟨(depth_pos hw.2 hi).le, (depth_lt hi).le⟩, hj _, hj _⟩)
  have hD := drift_limit hu (((start_limit hw held true).add
    (start_limit hw held false)).comp hu) (hz.fst_nhds.fst_nhds.add hz.fst_nhds.snd_nhds)
  have hEnd := hD.add (hres.sub hs)
  rw [zero_sub, ← sub_eq_add_neg] at hEnd
  rw [limit, ite_eq_left hp]
  refine hEnd.congr' ?_
  filter_upwards [hz.snd_nhds.eventually (lt_mem_nhds hp)] with j hj
  rw [sample, ite_eq_left (show 0 < (z j).2 from hj)]
  simp only [Finset.sum_add_distrib, Y, add_sub_cancel_right,
    Function.comp_apply, hard, total]

end Asymptotics.BhattMoving
