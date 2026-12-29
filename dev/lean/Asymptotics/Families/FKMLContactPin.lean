module

public import Asymptotics.Families.FKMLContactReflect
public import Asymptotics.Families.FKMLContactGap
import all Asymptotics.Families.FKMLGlobalUSC
import all Asymptotics.Families.FKMLRegularGlobal
import Mathlib.Tactic

set_option linter.style.header false

/-! # Profiling location when the fitted contact shape is one

Issue #142. The other fitted shape and the scale can vary with the sample.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Threshold
namespace Asymptotics.FKMLContact

def locationOnly : Free := ⟨true,false,false,false⟩

def shifted (r d : ℝ) : Chart := ((1+d,1),1,r)

section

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

end

def anchored (b σ d : ℝ) : Chart := ((σ+d,σ),1,b)

variable {b σ d x : ℝ} (hb : b ∈ Ico (-1:ℝ) 1) (hs : 0 < σ)

include hb hs in
theorem anchored_mem (d : ℝ) : anchored b σ d ∈ domain :=
  ⟨hs,⟨by norm_num [anchored],le_rfl⟩,hb.1,hb.2.le⟩

theorem anchored_physical (b σ d u : ℝ) :
    physical (anchored b σ d) u = d + σ * gap 1 b u := by
  rw [← true_gap one_pos]
  simp [physical,anchored,trueParam]
  ring

include hb hs in
theorem anchored_support (hx : 0 < density x (anchored b σ d)) : d ≤ x := by
  unfold density at hx
  split at hx
  · rename_i h
    obtain ⟨p,hp,rfl⟩ := h
    have hu := shifted_lt (r:=b) (d:=0) hp
    rw [shifted_physical,zero_add] at hu
    rw [anchored_physical]
    exact le_add_of_nonneg_right (mul_pos hs hu).le
  by_contra! he
  simp [contact,anchored,hb.2.ne,he.ne] at hx

include hb hs in
theorem anchored_improve {e : ℝ} (h : d < e) (he : e ≤ x)
    (hx : 0 < density x (anchored b σ d)) :
    density x (anchored b σ d) < density x (anchored b σ e) := by
  have hi : ∃ u ∈ Ioo (0:ℝ) 1, physical (anchored b σ d) u = x := by
    by_contra hn
    rw [density,dite_eq_right hn] at hx
    simp [contact,anchored,hb.2.ne,(h.trans_le he).ne'] at hx
  obtain ⟨u,hu,rfl⟩ := hi
  rw [density_on (anchored_mem hb hs d) hu]
  rcases he.eq_or_lt with he|he
  · rw [contact_eq (anchored_mem hb hs e) (Or.inl ⟨rfl,by simp [anchored,he]⟩)]
    simp only [weight,anchored,sub_self,rpow_zero]
    apply inv_strictAnti₀ (by positivity)
    rw [mul_comm 2]
    apply mul_lt_mul_of_pos_left _ hs
    linarith [one_lt_rpow_of_pos_of_lt_one_of_neg (sub_pos.mpr hu.2)
      (sub_lt_self 1 hu.1) (sub_neg.mpr hb.2)]
  have hc : ContinuousOn (physical (anchored b σ e)) (Icc 0 u) := by
    intro v hv
    have H := physical_ext (q:=anchored b σ e) (u:=v) (.inr one_pos)
      (.inl (sub_pos.mpr (hv.2.trans_lt hu.2)))
    exact (H.comp (f:=fun z ↦ (anchored b σ e,z)) (by fun_prop)).continuousWithinAt
  have hz : physical (anchored b σ e) 0 = e := by simp [physical,anchored,tail]
  have hlt : physical (anchored b σ d) u < physical (anchored b σ e) u := by
    rw [anchored_physical,anchored_physical]; linarith
  obtain ⟨v,hv,hv'⟩ := intermediate_value_Icc hu.1.le hc
    (show physical (anchored b σ d) u ∈ Icc _ _ from ⟨hz.le.trans he.le,hlt.le⟩)
  have hv0 := hv.1.lt_of_ne (by rintro rfl; linarith)
  have hvu := hv.2.lt_of_ne (by rintro rfl; linarith)
  rw [← hv',density_on (anchored_mem hb hs e) ⟨hv0,hvu.trans hu.2⟩]
  simp only [weight,anchored,sub_self,rpow_zero]
  apply inv_strictAnti₀ (by have := sub_pos.mpr (hvu.trans hu.2); positivity)
  exact mul_lt_mul_of_pos_left (add_lt_add_right (rpow_lt_rpow_of_neg
    (sub_pos.mpr hu.2) (sub_lt_sub_left hvu 1) (sub_neg.mpr hb.2)) _) hs

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)
    {r : ℝ} (hr : r ∈ Icc (-1:ℝ) 1) {f : Free} {n : ℕ} {w : Ω} {q : Chart}

include hr in
theorem fit_positive (hq : q ∈ holds r f) (hm : IsMaxOn (logTotal s r n w) (holds r f) q) :
    ∀ j < n, 0 < density ((leftGaps s 1 r).obs j w) q := by
  let g := leftGaps s 1 r
  have hd := (truth_mem hr f).1
  have hp : ∀ i < n, 0 < density (g.obs i w) (trueParam 1 r) := by
    intro i _
    change 0 < density (gap 1 r (inside (s.obs i w))) _
    rw [← true_gap one_pos,density_on hd (inside_mem _)]
    exact weight_pos hd (inside_mem _)
  have he : extendedTotal g logE n w (trueParam 1 r) ≤ extendedTotal g logE n w q :=
    hm (truth_mem hr f)
  rw [FKMLRegular.total_real g n w _ hp] at he
  exact FKMLRegular.total_positive g n w hq.1 (ne_bot_of_gt ((EReal.bot_lt_coe _).trans_le he))

include hr in
theorem pin_location (hn : 0 < n) (hl : f.loc = true) (hq : q ∈ holds r f)
    (hm : IsMaxOn (logTotal s r n w) (holds r f) q) (ha : q.2.1 = 1) (hb' : q.2.2 < 1) :
    q.1.1-q.1.2 = sampleMin (leftGaps s 1 r) n w := by
  let g := leftGaps s 1 r
  let d := q.1.1-q.1.2
  let m := sampleMin g n w
  have hb : q.2.2 ∈ Ico (-1:ℝ) 1 := ⟨hq.1.2.2.1,hb'⟩
  have hs := hq.1.1
  have hne := Finset.nonempty_range_iff.mpr hn.ne'
  have hmin : m = (Finset.range n).inf' hne (fun i ↦ g.obs i w) := dite_eq_left hne
  have he : anchored q.2.2 q.1.2 d = q := by simp [anchored,d,Prod.ext_iff,ha]
  have hp := fit_positive s hr hq hm
  have hle (j) (hj : j < n) : m ≤ g.obs j w := by
    rw [hmin]
    exact Finset.inf'_le (fun i ↦ g.obs i w) (Finset.mem_range.mpr hj)
  have hu : d ≤ m := by
    rw [hmin,Finset.le_inf'_iff]
    intro i hi
    apply anchored_support hb hs
    rw [he]
    exact hp i (Finset.mem_range.mp hi)
  refine hu.eq_of_not_lt fun h ↦ ?_
  let z := anchored q.2.2 q.1.2 m
  have hz : z ∈ holds r f := ⟨anchored_mem hb hs m,by simp [hl],
    hq.2.2.1,fun _ ↦ rfl,hq.2.2.2.2⟩
  have hi (j) (hj : j < n) : density (g.obs j w) q < density (g.obs j w) z := by
    have H := anchored_improve hb hs h (hle j hj) (by rw [he]; exact hp j hj)
    rwa [he] at H
  have H : extendedTotal g logE n w z ≤ extendedTotal g logE n w q := hm hz
  rw [FKMLRegular.total_real g n w _ (fun j hj ↦ (hp j hj).trans (hi j hj)),
    FKMLRegular.total_real g n w _ hp,EReal.coe_le_coe_iff] at H
  apply H.not_gt
  apply Finset.sum_lt_sum_of_nonempty hne
  intro j hj
  exact log_lt_log (hp j (Finset.mem_range.mp hj)) (hi j (Finset.mem_range.mp hj))

end Asymptotics.FKMLContact
