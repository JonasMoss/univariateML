module

public import Asymptotics.Families.FKMLContactReflect
public import Asymptotics.Families.FKMLContactGap
import all Asymptotics.Families.FKMLGlobalUSC
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-! # Exact location maximization at a single contact

Issue #142. With both shapes and scale held, the density strictly decreases
away from the left contact. The maximizing shift equals the minimum gap.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Threshold
namespace Asymptotics.FKMLContact

def locationOnly : Free := ⟨true,false,false,false⟩

def shifted (r d : ℝ) : Chart := ((1+d,1),1,r)

variable {r d e x u : ℝ} (hr : r ∈ Ico (-1:ℝ) 1)

include hr in
theorem shifted_mem (d : ℝ) : shifted r d ∈ holds r locationOnly :=
  ⟨⟨one_pos,⟨by norm_num [shifted],le_rfl⟩,hr.1,hr.2.le⟩,
    by simp [locationOnly],fun _ ↦ rfl,fun _ ↦ rfl,fun _ ↦ rfl⟩

theorem shifted_physical (r d u : ℝ) :
    physical (shifted r d) u = d + gap 1 r u := by
  rw [← true_gap one_pos]
  simp [physical,shifted,trueParam]
  ring

theorem shifted_lt (hu : u ∈ Ioo (0:ℝ) 1) :
    d < physical (shifted r d) u := by
  have h := tail_pos_local r (show 1-u ∈ Ioo (0:ℝ) 1 from
    ⟨sub_pos.mpr hu.2,sub_lt_self _ hu.1⟩)
  simp only [physical,shifted,tail_linear]
  linarith [hu.1]

include hr in
theorem shifted_support (hx : 0 < density x (shifted r d)) : d ≤ x := by
  by_contra! he
  unfold density at hx
  split at hx
  · rename_i h
    obtain ⟨u,hu,rfl⟩ := h
    exact (shifted_lt hu).not_ge he.le
  have hh := hr.2.ne
  simp [contact,shifted,hh,he.ne] at hx

include hr in
theorem shifted_quantile (hu : u ∈ Ioo (0:ℝ) 1) (hd : 0 ≤ d) (hx : d ≤ gap 1 r u) :
    0 < density (gap 1 r u) (shifted r d) := by
  rcases hx.eq_or_lt with h|h
  · rw [← h,contact_eq (shifted_mem hr d).1 (Or.inl ⟨rfl,by simp [shifted]⟩)]
    norm_num [shifted]
  have hc : ContinuousOn (physical (shifted r d)) (Icc 0 u) := by
    intro v hv
    have H := physical_ext (q:=shifted r d) (u:=v) (.inr one_pos)
      (.inl (sub_pos.mpr (hv.2.trans_lt hu.2)))
    exact (H.comp (f:=fun z ↦ (shifted r d,z)) (by fun_prop)).continuousWithinAt
  have he : physical (shifted r d) 0 = d := by simp [physical,shifted,tail]
  obtain ⟨v,hv,hv'⟩ := intermediate_value_Icc hu.1.le hc
    (show gap 1 r u ∈ Icc _ _ from ⟨he.le.trans hx,by rw [shifted_physical]; linarith⟩)
  have hv0 : 0 < v := hv.1.lt_of_ne (by rintro rfl; linarith)
  rw [← hv',density_on (shifted_mem hr d).1 ⟨hv0,hv.2.trans_lt hu.2⟩]
  exact weight_pos (shifted_mem hr d).1 ⟨hv0,hv.2.trans_lt hu.2⟩

include hr in
theorem shifted_strict (hd : d < e) (hx : 0 < density x (shifted r d))
    (hy : 0 < density x (shifted r e)) :
    density x (shifted r d) < density x (shifted r e) := by
  have repr {a : ℝ} (ha : a < x) (h : 0 < density x (shifted r a)) :
      ∃ u ∈ Ioo (0:ℝ) 1, physical (shifted r a) u = x := by
    by_contra hh
    rw [density,dite_eq_right hh] at h
    simp [contact,shifted,hr.2.ne,ha.ne'] at h
  have he := shifted_support hr hy
  obtain ⟨p,hp,hpx⟩ := repr (hd.trans_le he) hx
  have hD := density_on (shifted_mem hr d).1 hp
  rw [hpx] at hD
  rw [hD]
  rcases he.eq_or_lt with h|h
  · rw [contact_eq (shifted_mem hr e).1 (Or.inl ⟨rfl,by simp [shifted,h]⟩)]
    simp only [weight,shifted,sub_self,rpow_zero,one_mul,mul_one]
    apply inv_strictAnti₀ (by norm_num)
    linarith [one_lt_rpow_of_pos_of_lt_one_of_neg (sub_pos.mpr hp.2)
      (sub_lt_self 1 hp.1) (sub_neg.mpr hr.2)]
  obtain ⟨q,hq,hqx⟩ := repr h hy
  have hpq : q < p := by
    apply (physical_strictMono (shifted_mem hr d).1).lt_iff_lt hq hp |>.mp
    rw [shifted_physical,hpx]
    rw [shifted_physical] at hqx
    linarith
  rw [← hqx,density_on (shifted_mem hr e).1 hq]
  simp only [weight,shifted,sub_self,rpow_zero,one_mul]
  apply inv_strictAnti₀ (by have := sub_pos.mpr hq.2; positivity)
  exact add_lt_add_right (rpow_lt_rpow_of_neg (sub_pos.mpr hp.2)
    (sub_lt_sub_left hpq 1) (sub_neg.mpr hr.2)) _

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)
  {Q : ℕ → Ω → Chart}

include hr in
theorem location_exact {n : ℕ} (hn : 0 < n) (w : Ω) {q : Chart}
    (hq : q ∈ holds r locationOnly) (hm : IsMaxOn (logTotal s r n w) (holds r locationOnly) q) :
    q.1.1 - 1 = sampleMin (leftGaps s 1 r) n w := by
  let g := leftGaps s 1 r
  let d := q.1.1 - 1
  let m := sampleMin g n w
  have hne := Finset.nonempty_range_iff.mpr hn.ne'
  have hmin : m = (Finset.range n).inf' hne (fun i ↦ g.obs i w) :=
    dite_eq_left hne
  have he : q = shifted r d := by
    simp [Prod.ext_iff,shifted,d,hq.2.2.1 rfl,hq.2.2.2.1 rfl,hq.2.2.2.2 rfl]
  have hpos : 0 ≤ m := by
    rw [hmin,Finset.le_inf'_iff]
    intro i _
    have hu := shifted_lt (r:=r) (d:=0) (inside_mem (s.obs i w))
    rw [shifted_physical,zero_add] at hu
    exact hu.le
  have hs : ∀ i < n, 0 < density (g.obs i w) (shifted r m) := by
    intro j hj
    apply shifted_quantile hr (inside_mem _) hpos
    rw [hmin]
    exact Finset.inf'_le (fun i ↦ g.obs i w) (Finset.mem_range.mpr hj)
  have hle : extendedTotal g logE n w (shifted r m) ≤ extendedTotal g logE n w (shifted r d) :=
    he ▸ (show extendedTotal g logE n w (shifted r m) ≤ extendedTotal g logE n w q from
      hm (shifted_mem hr m))
  rw [FKMLRegular.total_real g n w _ hs] at hle
  have hd := FKMLRegular.total_positive g n w (shifted_mem hr d).1
    (ne_bot_of_gt ((EReal.bot_lt_coe _).trans_le hle))
  have hu : d ≤ m := by
    rw [hmin,Finset.le_inf'_iff]
    exact fun i hi ↦ shifted_support hr (hd i (Finset.mem_range.mp hi))
  refine hu.eq_of_not_lt fun h ↦ ?_
  rw [FKMLRegular.total_real g n w _ hd,EReal.coe_le_coe_iff] at hle
  apply hle.not_gt
  apply Finset.sum_lt_sum_of_nonempty hne
  intro j hj
  have hj' := Finset.mem_range.mp hj
  exact log_lt_log (hd j hj') (shifted_strict hr h (hd j hj') (hs j hj'))

variable [IsProbabilityMeasure P]

include hr in
theorem location_limit (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s r locationOnly Q) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)*((Q n w).1.1-1))
      atTop id (fun _ ↦ P) (expMeasure (1/2)) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have hl := gap_limit s ⟨hr.1,hr.2.le⟩
  have ha (n : ℕ) : AEMeasurable (fun w ↦ (n:ℝ)*((Q n w).1.1-1)) P :=
    aemeasurable_const.mul ((hm n).fst.fst.sub aemeasurable_const)
  refine limit_of_sub_tendstoInMeasure hl ha ?_
  apply tendstoInMeasure_of_tendsto_ae
  · intro n
    exact ((ha n).sub (hl.forall_aemeasurable n)).aestronglyMeasurable
  filter_upwards [h] with w hw
  apply tendsto_const_nhds.congr'
  filter_upwards [eventually_ge_atTop 3] with n hn
  simp only [location_exact hr s (by omega : 0 < n) w (hw n hn).1 (hw n hn).2,sub_self]

include hr in
theorem right_location_limit (hm : ∀ n, AEMeasurable (Q n) P) (h : RightFit s r locationOnly Q) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution (fun (n : ℕ) w ↦ (n:ℝ)*(1-(Q n w).1.1))
      atTop id (fun _ ↦ P) (expMeasure (1/2)) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  refine (location_limit hr (orientedRight s) (FKMLTransition.reflected_measurable hm)
    ((right_iff s).mp h)).congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [FKMLTransition.reflected,FKMLTransition.reflectChart]
  ring

end Asymptotics.FKMLContact
