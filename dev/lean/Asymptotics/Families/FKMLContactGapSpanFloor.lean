module

public import Asymptotics.Families.FKMLContactGapFractionalRoot
public import Asymptotics.Families.FKMLContactFreeTight
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Lower bounds for the gaps at a fitted FKML span, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.Edge Asymptotics.Endpoint
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)
    {t : ℝ} {Y : ℕ → Ω → ℝ}

private theorem away {D : ℕ × Ω → Prop}
    (h : ∀ a > (0:ℝ), ∀ᶠ i in highProbability P,
      (∀ j < i.1, a ≤ (i.1:ℝ)*(1-s.obs j i.2)) → D i) :
    ∀ᶠ i in highProbability P, D i := by
  rw [highProbability_iff]
  refine tendsto_order.2 ⟨fun _ hq ↦ Eventually.of_forall fun _ ↦ hq.trans_le bot_le, ?_⟩
  intro η hη
  have hη' := ENNReal.half_pos hη.ne'
  have hh : Tendsto ENNReal.ofReal (𝓝[>] (0:ℝ)) (𝓝 0) := by
    simpa using ENNReal.continuous_ofReal.continuousWithinAt
      (x:=(0:ℝ)) (s:=Ioi 0) |>.tendsto
  obtain ⟨a,ha,hsmall⟩ := ((show ∀ᶠ a : ℝ in 𝓝[>] 0, 0 < a from self_mem_nhdsWithin).and (hh.eventually (Iio_mem_nhds hη'))).exists
  have ha' : 0 < a := ha
  filter_upwards [eventually_gt_atTop (0:ℕ),
    (highProbability_iff.mp (h a ha')).eventually (Iio_mem_nhds hη')] with n hn he
  let A := Ioi (1-a/n)
  have hn' : 0 < (n:ℝ) := Nat.cast_pos.mpr hn
  have hb : P (⋃ j ∈ Finset.range n, s.obs j ⁻¹' A) ≤ ENNReal.ofReal a := by
    have hj (j : ℕ) : P (s.obs j ⁻¹' A) ≤ ENNReal.ofReal (a/n) := by
      rw [← Measure.map_apply_of_aemeasurable (s.law j).aemeasurable measurableSet_Ioi,
        (s.law j).map_eq,unitLaw,Measure.restrict_apply measurableSet_Ioi]
      refine (measure_mono (s:=A ∩ Ioo 0 1) (t:=Ioo (1-a/n) 1) fun _ hx ↦ ⟨hx.1,hx.2.2⟩).trans_eq ?_
      rw [volume_Ioo,sub_sub_cancel]
    apply (measure_biUnion_finset_le _ _).trans
    apply (Finset.sum_le_sum fun j _ ↦ hj j).trans_eq
    rw [Finset.sum_const,Finset.card_range,nsmul_eq_mul,← ENNReal.ofReal_natCast,
      ← ENNReal.ofReal_mul hn'.le,mul_div_cancel₀ _ hn'.ne']
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add (hb.trans_lt hsmall) he).trans_le (ENNReal.add_halves η).le)
  intro w hw
  by_cases hu : ∀ j < n, a ≤ (n:ℝ)*(1-s.obs j w)
  · exact Or.inr fun hd ↦ hw (hd hu)
  push Not at hu
  obtain ⟨j,hj,hj'⟩ := hu
  refine Or.inl (mem_iUnion₂.mpr ⟨j,Finset.mem_range.mpr hj,?_⟩)
  change 1-a/n < s.obs j w
  linarith [(lt_div_iff₀ hn').mpr (show (1-s.obs j w)*n < a by linarith)]

private theorem small_floor (ht : t ∈ Ico (1/2:ℝ) 1) {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ n : ℕ in atTop, profileRate t n * (n:ℝ)^(-2:ℝ) ≤ ε := by
  filter_upwards [(profileRate_sublinear ht).eventually (ge_mem_nhds hε),
    profileRate_pos t,eventually_gt_atTop (0:ℕ)] with n hh hr hn
  apply le_trans _ hh
  rw [div_eq_mul_inv,← Real.rpow_neg_one]
  exact mul_le_mul_of_nonneg_left
    (rpow_le_rpow_of_exponent_le (by exact_mod_cast hn) (by norm_num)) hr.le

variable [IsProbabilityMeasure P]
local notation "c" => (1/2:ℝ)

theorem critical_floor (h : BoundedInProbability P (fun n w ↦ criticalRate n*Y n w)) :
    ∀ᶠ i in highProbability P, ∀ j < i.1,
      (i.1:ℝ)^(-2:ℝ) ≤ gap c 1 (1-s.obs j i.2)+Y i.1 i.2 := by
  apply highProbability_of_bounded h
  intro R hR
  have hw := FKMLCritical.window (rightGaps s 1 c) (by constructor <;> norm_num)
    (show 0 < R+1 by positivity) one_pos
  have hi : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ FKMLRegular.sample_interior s)
  filter_upwards [hw,hi,highProbability_atTop P
    (small_floor (t:=c) (by constructor <;> norm_num) one_pos),
    highProbability_atTop P (criticalRate_atTop.eventually (eventually_gt_atTop 0))]
    with i hw' hp hs hr hb j hj
  rw [profileRate,ite_eq_left rfl] at hs
  rw [norm_eq_abs] at hb
  have hx := (hw' (-(R+1)) (by rw [abs_neg,abs_of_pos (by positivity)])).1 j hj
  simp only [rightGaps,inside,ite_eq_left (hp j)] at hx
  apply le_of_mul_le_mul_left _ hr
  rw [mul_add]
  linarith [(abs_le.mp hb).1]

private theorem root_bound {n : ℕ} {x : ℕ → ℝ} {z d A M C : ℝ}
    (hd : 0 < d) (hA : 0 < A) (hM : 0 < M)
    (hx : ∀ j < n, d ≤ x j) (hz : ∀ j < n, 0 < x j+z)
    (hs : A*(∑ i ∈ Finset.range n, (x i+z)⁻¹) - C = 0)
    (hm : |A*(∑ i ∈ Finset.range n, (x i)⁻¹) - C| ≤ M)
    (j : ℕ) (hj : j < n) : (d⁻¹+M/A)⁻¹ ≤ x j+z := by
  have hx' := hd.trans_le (hx j hj)
  rw [inv_le_comm₀ (by positivity) (hz j hj)]
  rcases le_total 0 z with hz'|hz'
  · exact (inv_anti₀ hd ((hx j hj).trans (le_add_of_nonneg_right hz'))).trans
      (le_add_of_nonneg_right (by positivity))
  have hh := Finset.single_le_sum (f:=fun i ↦ (x i+z)⁻¹-(x i)⁻¹)
    (fun i hi ↦ sub_nonneg.mpr (inv_anti₀ (hz i (Finset.mem_range.mp hi))
      (add_le_of_nonpos_right hz'))) (Finset.mem_range.mpr hj)
  rw [Finset.sum_sub_distrib] at hh
  have hle : (x j+z)⁻¹-(x j)⁻¹ ≤ M/A := by
    rw [le_div_iff₀ hA]
    linarith only [mul_le_mul_of_nonneg_left hh hA.le,hs,(abs_le.mp hm).1]
  linarith only [hle,inv_anti₀ hd (hx j hj)]

theorem empirical_floor (ht : t ∈ Ioo (1/2:ℝ) 1)
    (h : Tendsto (fun i ↦ (i.1:ℝ)^t*Y i.1 i.2-empiricalRoot s t i.1 i.2)
      (highProbability P) (𝓝 0)) :
    ∀ᶠ i in highProbability P, ∀ j < i.1,
      (i.1:ℝ)^(-2:ℝ) ≤ gap t 1 (1-s.obs j i.2)+Y i.1 i.2 := by
  have ht₀ : 0 < t := by linarith [ht.1]
  have ht' : t ∈ Ico (1/2:ℝ) 1 := ⟨ht.1.le,ht.2⟩
  have hA := sub_pos.mpr ((one_lt_div ht₀).mpr ht.2)
  apply highProbability_of_bounded (raw_tight s ht')
  intro M hM
  apply away s
  intro a ha
  let d := a^t
  have hd : 0 < d := rpow_pos_of_pos ha _
  let ε := (d⁻¹+M/(1/t-1))⁻¹/2
  have hε : 0 < ε := by unfold ε; positivity
  have hi : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (Eventually.of_forall fun _ ↦ FKMLRegular.sample_interior s)
  rw [empiricalRoot_eq s ht] at h
  filter_upwards [hi,highProbability_atTop P (eventually_gt_atTop 0),
    highProbability_atTop P (small_floor ht' hε),
    h.eventually (lt_mem_nhds (neg_lt_zero.mpr hε))] with i hu hn hs he hx hb j hj
  rw [profileRate,ite_eq_right ht.1.ne'] at hs
  rw [norm_eq_abs,profileRate,ite_eq_right ht.1.ne'] at hb
  let g := rightGaps s 1 t
  let r := (i.1:ℝ)^t
  have hr : 0 < r := rpow_pos_of_pos (Nat.cast_pos.mpr hn) _
  have hg (k) : g.obs k i.2 = gap t 1 (1-s.obs k i.2) := by
    simp only [g,rightGaps,inside,ite_eq_left (hu k)]
  have hmin (k) (hk : k < i.1) : d ≤ r*g.obs k i.2 := by
    have hpos := sub_pos.mpr (hu k).2
    have hv := rpow_le_rpow ha.le (hx k hk) ht₀.le
    rw [mul_rpow (Nat.cast_nonneg _) hpos.le] at hv
    rw [hg]
    exact hv.trans (mul_le_mul_of_nonneg_left
      (power_le_gap ht₀ ⟨by norm_num,le_rfl⟩ ⟨hpos.le,sub_lt_self _ (hu k).1⟩) hr.le)
  obtain ⟨hf,hz⟩ := poleFit_spec ⟨ht₀,ht.2⟩ (by constructor <;> norm_num) g hn i.2
  rw [rate] at hf hz
  have hscore := score_identity g hn i.2 0 (p:=fun j ↦ 1-s.obs j i.2) hg
  rw [rate,zero_div] at hscore
  unfold rawPole at hb
  rw [← hscore] at hb
  unfold Edge.score at hb hz
  simp only [add_zero] at hb
  have hb' := root_bound hd hA hM hmin hf hz hb j hj
  change (d⁻¹+M/(1/t-1))⁻¹ ≤ r*g.obs j i.2+fractionalFit s ht i.1 i.2 at hb'
  have hd' : 2*ε ≤ r*g.obs j i.2+fractionalFit s ht i.1 i.2 := by unfold ε; linarith only [hb']
  apply le_of_mul_le_mul_left _ hr
  rw [mul_add,← hg]
  linarith only [hs,he,hd']

end Asymptotics.FKMLContact
