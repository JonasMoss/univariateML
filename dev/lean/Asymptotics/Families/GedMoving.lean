module

public import Asymptotics.Families.BhattExperiment
public import Asymptotics.Families.Rate2EndpointCriterion
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Analysis.Normed.Group.Tannery

set_option linter.style.header false

/-! # Moving endpoint powers for GED and SGED under a uniform truth

The same marked radial race works for either endpoint. Each rank labelled
for the chosen side approaches an arrival there. For the opposite label,
its distance tends to infinity on the endpoint scale. The positive part
in the physical likelihood allows either kind of point to cross the join.

## Deviations

The results are pathwise on the full-measure set of the uniform coupling.
They address the endpoint penalty alone, before the likelihood normalizer
or maximization. Positive temperatures and width fractions may vary.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GedMoving
open BhattRace BhattDepth BhattExperiment Rate2EndpointCriterion

noncomputable def mark (w : Path) (b : Bool) (n i : ℕ) :=
  if w.1 i = b then depth n i w.2 else (n : ℝ) - depth n i w.2

noncomputable def sample (w : Path) (b : Bool) (n : ℕ) (a d t : ℝ) :=
  ∑ i ∈ Finset.range n, edgePower n a d t (mark w b n i)

noncomputable def term (w : Path) (b : Bool) (D p : ℝ) (i : ℕ) :=
  if w.1 i = b then exp (-(arrival w.2 i + D) / p) else 0

noncomputable def limit (w : Path) (b : Bool) (D p : ℝ) :=
  ∑' i, term w b D p i

theorem exp_kernel : SmoothingPenalty.Kernel (fun z ↦ exp (-z)) := by
  exact ⟨by fun_prop, fun _ ↦ (exp_pos _).le, fun _ _ h ↦ exp_le_exp.mpr (neg_le_neg h),
    integrableOn_exp_neg_Ioi 0⟩

variable {w : Path} {b : Bool} {n i : ℕ} {u : ℕ → ℕ} {a d t : ℕ → ℝ} {A D T : ℝ}

theorem depth_le_mark (w : Path) (b : Bool) (hi : i < n) :
    depth n i w.2 ≤ mark w b n i := by
  unfold mark
  split
  · exact le_rfl
  · linarith only [depth_lt (x := w.2) hi]

theorem first_le_mark (hw : Good w) (b : Bool) (hn : BhattSigns.first w.1 b < n) (hi : i < n) :
    start false w n b ≤ mark w b n i := by
  change depth n (BhattSigns.first w.1 b) w.2 ≤ _
  unfold mark
  split
  · next h => exact depth_mono hw.2 (BhattSigns.first_le h) hi
  · linarith only [depth_lt (x := w.2) hi, depth_lt (x := w.2) hn]

theorem first_mark (hw : Good w) (n : ℕ) (b : Bool) :
    mark w b n (BhattSigns.first w.1 b) = start false w n b := by
  rw [mark, ite_eq_left (BhattSigns.first_sign hw.1 b)]
  rfl

theorem power_nonneg (n : ℕ) (a d t y : ℝ) : 0 ≤ edgePower n a d t y :=
  rpow_nonneg (le_max_right _ _) _

theorem power_le {a t : ℝ} (hn : 0 < n) (ha : 0 < a) (ht : 0 < t) (d y : ℝ) :
    edgePower n a d t y ≤ exp (-((y + d) / (a * t))) := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hb : max (1 - (y + d) / (n * a)) 0 ≤ exp (-((y + d) / (n * a))) :=
    max_le (by linarith only [add_one_le_exp (-((y + d) / (n * a)))]) (exp_pos _).le
  apply (rpow_le_rpow (le_max_right _ _) hb (div_pos hn' ht).le).trans_eq
  rw [← exp_mul]
  congr 1
  field_simp

theorem summable (hw : Good w) (b : Bool) (D : ℝ) {p : ℝ} (hp : 0 < p) :
    Summable (term w b D p) := by
  obtain ⟨C, _, _, hl⟩ := lower hw.2
  have hl' (i : ℕ) : 1 / 10 * (i : ℝ) - C ≤ arrival w.2 i := by linarith only [hl i]
  apply (exp_kernel.summable (by norm_num : (0 : ℝ) < 1 / 10) hl' (-D) hp).of_norm_bounded
  intro i
  rw [term]
  split
  · simp only [Real.norm_of_nonneg (exp_pos _).le, sub_neg_eq_add, neg_div]
    exact le_rfl
  · rw [norm_zero]
    exact (exp_pos _).le

theorem sample_tendsto (w : Path) (b : Bool) (hu : Tendsto u atTop atTop)
    {f : ℕ → ℝ} {v : ℕ → ℝ} (hv : Summable v) (hv0 : ∀ i, 0 ≤ v i)
    (hbound : ∀ᶠ j in atTop, ∀ i < u j,
      edgePower (u j) (a j) (d j) (t j) (mark w b (u j) i) ≤ v i)
    (hf : ∀ i, Tendsto (fun j ↦ edgePower (u j) (a j) (d j) (t j)
      (mark w b (u j) i)) atTop (𝓝 (f i))) :
    Tendsto (fun j ↦ sample w b (u j) (a j) (d j) (t j)) atTop (𝓝 (∑' i, f i)) := by
  let g (j i : ℕ) :=
    if i < u j then edgePower (u j) (a j) (d j) (t j) (mark w b (u j) i) else 0
  have hg (i : ℕ) : Tendsto (fun j ↦ g j i) atTop (𝓝 (f i)) := by
    apply (hf i).congr'
    filter_upwards [hu.eventually (eventually_gt_atTop i)] with j hj
    exact (ite_eq_left hj).symm
  have hb : ∀ᶠ j in atTop, ∀ i, ‖g j i‖ ≤ v i := by
    filter_upwards [hbound] with j hj i
    unfold g
    split
    · next hi => rw [Real.norm_of_nonneg (power_nonneg _ _ _ _ _)]; exact hj i hi
    · rw [norm_zero]; exact hv0 i
  apply (tendsto_tsum_of_dominated_convergence hv hg hb).congr
  intro j
  rw [tsum_eq_sum (s := Finset.range (u j))]
  · exact Finset.sum_congr rfl fun i hi ↦ ite_eq_left (Finset.mem_range.mp hi)
  · exact fun i hi ↦ ite_eq_right (mt Finset.mem_range.mpr hi)

theorem opposite (h : w.1 i ≠ b) (hu : Tendsto u atTop atTop)
    (ha : Tendsto a atTop (𝓝 A)) (hd : Tendsto d atTop (𝓝 D))
    (ht : Tendsto t atTop (𝓝 T)) (hA : 0 < A) (hT : 0 < T) :
    Tendsto (fun j ↦ edgePower (u j) (a j) (d j) (t j) (mark w b (u j) i)) atTop (𝓝 0) := by
  have hn : Tendsto (fun j ↦ (u j : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hu
  have hy := tendsto_atTop_add_const_right atTop (D - 1) (hn.atTop_div_const two_pos)
  have hr : 0 < A * T + 1 := by positivity
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (tendsto_exp_neg_atTop_nhds_zero.comp (hy.atTop_div_const hr))
    (Eventually.of_forall fun j ↦ power_nonneg _ _ _ _ _) ?_
  filter_upwards [hu.eventually (eventually_gt_atTop i), ha.eventually (lt_mem_nhds hA),
    ht.eventually (lt_mem_nhds hT), hd.eventually (lt_mem_nhds (sub_one_lt D)),
    (ha.mul ht).eventually (gt_mem_nhds (lt_add_one (A*T))),
    hy.eventually (eventually_ge_atTop 0)] with j hj ha' ht' hd' hp' hy'
  apply (power_le (by omega : 0 < u j) ha' ht' _ _).trans
  refine exp_le_exp.mpr (neg_le_neg ?_)
  apply (div_le_div_of_nonneg_left hy' (mul_pos ha' ht') hp'.le).trans
  apply div_le_div_of_nonneg_right _ (mul_pos ha' ht').le
  rw [mark, ite_eq_right h]
  change (u j : ℝ) / 2 + (D - 1) ≤ _
  linarith only [depth_lt (x := w.2) hj, hd']

/-- All ranks contribute in the limit. Observations from the other side
may cross the sample join but have vanishing total contribution. -/
theorem moving (hw : Good w) (b : Bool) (hu : Tendsto u atTop atTop)
    (ha : Tendsto a atTop (𝓝 A)) (hd : Tendsto d atTop (𝓝 D))
    (ht : Tendsto t atTop (𝓝 T)) (hA : 0 < A) (hT : 0 < T) :
    Tendsto (fun j ↦ sample w b (u j) (a j) (d j) (t j)) atTop (𝓝 (limit w b D (A*T))) := by
  obtain ⟨C, _, hl, _⟩ := lower hw.2
  obtain ⟨v,hv,hv0,hb⟩ := exp_kernel.envelope (by norm_num : (0 : ℝ) < 1/10)
    C hd.neg (ha.mul ht) (mul_pos hA hT)
  refine sample_tendsto w b hu (f := term w b D (A*T)) hv hv0 ?_ ?_
  · filter_upwards [hu.eventually (eventually_gt_atTop 0), ha.eventually (lt_mem_nhds hA),
      ht.eventually (lt_mem_nhds hT), hb] with j hj ha' ht' hb' i hi
    apply (power_le hj ha' ht' _ _).trans
    have hh := hb' i (mark w b (u j) i)
      (by linarith only [hl (u j) i hi, depth_le_mark w b hi])
    simpa only [sub_neg_eq_add, Real.norm_of_nonneg (exp_pos _).le] using hh
  · intro i
    rw [term]
    split
    · next hi =>
      simp only [mark, ite_eq_left hi]
      exact power_filter (tendsto_natCast_atTop_atTop.comp hu)
        (((depth_limit hw.2 i).comp hu).add hd) ha ht hA hT
    · next hi => exact opposite hi hu ha hd ht hA hT


/-- The clearance of the nearest observation, in units of the edge temperature. -/
noncomputable def clearance (w : Path) (b : Bool) (n : ℕ) (a d t : ℝ) :=
  (start false w n b + d) / (a * t)

theorem mark_gap (hw : Good w) (b : Bool) (hi : i ≠ BhattSigns.first w.1 b)
    (hu : Tendsto u atTop atTop) (hp : Tendsto (fun j ↦ a j * t j) atTop (𝓝[>] 0)) :
    Tendsto (fun j ↦ (mark w b (u j) i - start false w (u j) b) /
      (a j * t j)) atTop atTop := by
  have hs := (start_limit hw false b).comp hu
  have hinv := tendsto_inv_nhdsGT_zero.comp hp
  by_cases hb : w.1 i = b
  · have h : 0 < arrival w.2 i - base false w b :=
      sub_pos.mpr (arrival_strictMono hw.2 ((BhattSigns.first_le hb).lt_of_ne (Ne.symm hi)))
    simpa only [mark, ite_eq_left hb, Function.comp_def, div_eq_mul_inv] using
      (((depth_limit hw.2 i).comp hu).sub hs).pos_mul_atTop h hinv
  · have hn : Tendsto (fun j ↦ (u j : ℝ)) atTop atTop := tendsto_natCast_atTop_atTop.comp hu
    apply tendsto_atTop_mono' _ _ hinv
    filter_upwards [(hn.atTop_div_const two_pos).eventually
      (eventually_ge_atTop (base false w b + 2)), hs.eventually
      (gt_mem_nhds (lt_add_one _)), hu.eventually (eventually_gt_atTop i),
      hp.eventually self_mem_nhdsWithin] with j hj hs' hi' hp'
    change base false w b + 1 > start false w (u j) b at hs'
    change base false w b + 2 ≤ (u j : ℝ) / 2 at hj
    change 0 < a j * t j at hp'
    change (a j * t j)⁻¹ ≤ _
    rw [mark, ite_eq_right hb, ← one_div]
    apply div_le_div_of_nonneg_right _ hp'.le
    linarith only [depth_lt (x := w.2) hi', hs', hj]

/-- At vanishing edge temperature, only the nearest observation can
contribute if the clearance stays bounded below. -/
theorem zero_edge (hw : Good w) (b : Bool) (hu : Tendsto u atTop atTop)
    (hpos : ∀ᶠ j in atTop, 0 < a j ∧ 0 < t j)
    (hp : Tendsto (fun j ↦ a j * t j) atTop (𝓝 0)) {B L : ℝ}
    (hc : ∀ᶠ j in atTop, B ≤ clearance w b (u j) (a j) (d j) (t j))
    (hf : Tendsto (fun j ↦ edgePower (u j) (a j) (d j) (t j)
      (start false w (u j) b)) atTop (𝓝 L)) :
    Tendsto (fun j ↦ sample w b (u j) (a j) (d j) (t j)) atTop (𝓝 L) := by
  let k := BhattSigns.first w.1 b
  have he : (∑' i : ℕ, if i = k then L else 0) = L := by simp
  obtain ⟨C, _, hl, _⟩ := lower hw.2
  obtain ⟨v,hv,hv0,hv'⟩ := exp_kernel.envelope (by norm_num : (0 : ℝ) < 1/10)
    C (((start_limit hw false b).comp hu).sub_const B) tendsto_const_nhds one_pos
  rw [← he]
  refine sample_tendsto w b hu hv hv0 ?_ ?_
  · filter_upwards [hu.eventually (eventually_gt_atTop k), hpos,
      hp.eventually (gt_mem_nhds zero_lt_one), hc, hv'] with j hj ha hp' hc' hb i hi
    apply (power_le (by omega : 0 < u j) ha.1 ha.2 _ _).trans
    have hh := hb i (mark w b (u j) i)
      (by linarith only [hl (u j) i hi, depth_le_mark w b hi])
    simp only [Real.norm_of_nonneg (exp_pos _).le, Function.comp_apply, div_one] at hh
    apply le_trans _ hh
    apply exp_le_exp.mpr
    apply neg_le_neg
    have hm := first_le_mark hw b hj hi
    have h := div_le_div_of_nonneg_left (sub_nonneg.mpr hm) (mul_pos ha.1 ha.2) hp'.le
    rw [div_one] at h
    unfold clearance at hc'
    convert add_le_add h hc' using 1 <;> ring
  · intro i
    split
    · next hi =>
      subst i
      simpa only [k, first_mark hw] using hf
    · next hi =>
      have hp' : Tendsto (fun j ↦ a j * t j) atTop (𝓝[>] 0) := tendsto_nhdsWithin_iff.mpr ⟨hp,
        (hpos.mono fun _ h ↦ mul_pos h.1 h.2)⟩
      have hz := tendsto_exp_neg_atTop_nhds_zero.comp
        (tendsto_atTop_add_const_right atTop B (mark_gap hw b hi hu hp'))
      refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hz
        (Eventually.of_forall fun j ↦ power_nonneg _ _ _ _ _) ?_
      filter_upwards [hu.eventually (eventually_gt_atTop 0), hpos, hc] with j hj ha hc'
      apply (power_le hj ha.1 ha.2 _ _).trans
      apply exp_le_exp.mpr
      apply neg_le_neg
      apply le_trans (add_le_add le_rfl hc')
      unfold clearance
      exact le_of_eq (by ring)

/-- Strict clearance on the scale of the shrinking temperature makes
the whole side's penalty vanish, including at a recovered contact. -/
theorem clear (hw : Good w) (b : Bool) (hu : Tendsto u atTop atTop)
    (hpos : ∀ᶠ j in atTop, 0 < a j ∧ 0 < t j)
    (hp : Tendsto (fun j ↦ a j * t j) atTop (𝓝 0))
    (hc : Tendsto (fun j ↦ clearance w b (u j) (a j) (d j) (t j)) atTop atTop) :
    Tendsto (fun j ↦ sample w b (u j) (a j) (d j) (t j)) atTop (𝓝 0) := by
  apply zero_edge hw b hu hpos hp (hc.eventually (eventually_ge_atTop 0))
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    (tendsto_exp_neg_atTop_nhds_zero.comp hc) (Eventually.of_forall
      fun j ↦ power_nonneg _ _ _ _ _) ?_
  filter_upwards [hu.eventually (eventually_gt_atTop 0), hpos] with j hj ha
  exact power_le hj ha.1 ha.2 _ _

/-- A contact within a bounded multiple of the shrinking edge temperature
costs an exponential penalty. In particular an exact contact costs one. -/
theorem contact (hw : Good w) (b : Bool) (hu : Tendsto u atTop atTop)
    (hpos : ∀ᶠ j in atTop, 0 < a j ∧ 0 < t j)
    (hp : Tendsto (fun j ↦ a j * t j) atTop (𝓝 0))
    (hν : Tendsto (fun j ↦ (u j : ℝ) / t j) atTop atTop) {z : ℝ}
    (hc : Tendsto (fun j ↦ clearance w b (u j) (a j) (d j) (t j)) atTop (𝓝 z)) :
    Tendsto (fun j ↦ sample w b (u j) (a j) (d j) (t j)) atTop (𝓝 (exp (-z))) := by
  apply zero_edge hw b hu hpos hp (hc.eventually (le_mem_nhds (sub_one_lt z)))
  have h := power_filter hν hc tendsto_const_nhds tendsto_const_nhds one_pos one_pos
  simp only [mul_one, div_one] at h
  apply h.congr'
  filter_upwards [hu.eventually (eventually_gt_atTop 0), hpos] with j hj ha
  have hn : 0 < (u j : ℝ) := Nat.cast_pos.mpr hj
  simp only [clearance, edgePower]
  rw [show (start false w (u j) b + d j) / (a j * t j) / (u j / t j) =
      (start false w (u j) b + d j) / (u j * a j) by field_simp [ha.1.ne', ha.2.ne']]

/-- Inward contact violations diverging in temperature units force
unbounded loss, even when the raw violation is shrinking. -/
theorem violation (hw : Good w) (b : Bool) (hu : Tendsto u atTop atTop)
    (hpos : ∀ᶠ j in atTop, 0 < a j ∧ 0 < t j ∧ t j ≤ u j)
    (hc : Tendsto (fun j ↦ clearance w b (u j) (a j) (d j) (t j)) atTop atBot) :
    Tendsto (fun j ↦ sample w b (u j) (a j) (d j) (t j)) atTop atTop := by
  apply tendsto_atTop_mono' _ _ (tendsto_neg_atBot_atTop.comp hc)
  filter_upwards [hu.eventually (eventually_gt_atTop (BhattSigns.first w.1 b)), hpos,
    hc.eventually (eventually_lt_atBot 0)] with j hj ha hc'
  have hn : 0 < (u j : ℝ) := Nat.cast_pos.mpr (by omega)
  have hs := (div_lt_iff₀ (mul_pos ha.1 ha.2.1)).mp hc'
  rw [zero_mul] at hs
  have h := Rate2PhysicalTail.hard_edge_violation hn ha.1 ha.2.1 ha.2.2 (neg_pos.mpr hs)
  refine le_trans ?_ (Finset.single_le_sum (f := fun i ↦ edgePower (u j) (a j)
    (d j) (t j) (mark w b (u j) i)) (fun _ _ ↦ power_nonneg _ _ _ _ _) (Finset.mem_range.mpr hj))
  rw [first_mark hw]
  simp only [neg_div, ← sub_eq_add_neg] at h
  change -((start false w (u j) b + d j) / (a j * t j)) ≤ _
  exact le_trans (by linarith only : _ ≤ 1 - (start false w (u j) b + d j) / (a j * t j)) h

end Asymptotics.GedMoving
