module

public import Asymptotics.Families.FKMLContactSliceMax
public import Asymptotics.Families.FKMLContactGapProfile
public import Asymptotics.Families.FKMLContactFreeCenter
import Mathlib.Tactic

set_option linter.style.header false

/-! # One-dimensional profiles for location or scale with a free contact

The physical opposite shift H is the same before and after imposing
clearance. The upper bound on the shape gives a half-line for H.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

def pairMask (L : Bool) : Free := ⟨L,!L,true,false⟩

def shift (t : ℝ) (q : Chart) := t*(q.1.1-1)+(q.1.2-1)

def allowed (L : Bool) (t e H : ℝ) : Prop := if L then t*e ≤ H else H ≤ -e

variable {L : Bool} {t e H : ℝ} {q : Chart}

theorem path_recovers (ht : 0 < t) (hq : q ∈ holds t (pairMask L)) (ha : 0 < q.2.1)
    (he : edge q = e) :
    allowed L t e (shift t q) ∧ path L t e (shift t q) = q := by
  have hs := hq.1.1
  have hb := hq.2.2.2.2 rfl
  have hd : q.1.1-e = q.1.2/q.2.1 := by rw [← he,edge]; ring
  have hle : q.1.2 ≤ q.1.1-e := by
    rw [hd,le_div_iff₀ ha]
    exact mul_le_of_le_one_right hs.le hq.1.2.1.2
  have hid : q.1.2/(q.1.1-e) = q.2.1 := by
    rw [hd,div_div_eq_mul_div,mul_div_cancel_left₀ _ hs.ne']
  cases L with
  | true =>
    have hσ := hq.2.2.1 rfl
    have hm : 1+shift t q/t = q.1.1 := by unfold shift; rw [hσ]; field_simp; ring
    refine ⟨?_,?_⟩
    · simp only [allowed,↓reduceIte,shift,hσ,sub_self,add_zero]
      exact mul_le_mul_of_nonneg_left (by linarith) ht.le
    · simp only [path,↓reduceIte,hm,Prod.ext_iff]
      exact ⟨⟨trivial,hσ.symm⟩,by rw [← hσ]; exact hid,hb.symm⟩
  | false =>
    have hμ := hq.2.1 rfl
    have hσ : 1+shift t q = q.1.2 := by unfold shift; rw [hμ]; ring
    refine ⟨?_,?_⟩
    · change shift t q ≤ -e
      linarith
    · simp only [path,Bool.false_eq_true,↓reduceIte,hσ,Prod.ext_iff]
      exact ⟨⟨hμ.symm,trivial⟩,by rw [← hμ]; exact hid,hb.symm⟩

theorem path_holds (ht : t ∈ Ioo (0:ℝ) 1) (hH : -1 < H) (hc : allowed L t e H) :
    path L t e H ∈ holds t (pairMask L) ∧ 0 < (path L t e H).2.1 := by
  let μ := if L then 1+H/t else 1
  let σ := if L then 1 else 1+H
  have hs : 0 < σ := by unfold σ; split <;> linarith
  have hd : σ ≤ μ-e := by
    unfold μ σ
    cases L with
    | false => change H ≤ -e at hc; change 1+H ≤ 1-e; linarith
    | true =>
      change t*e ≤ H at hc
      change 1 ≤ 1+H/t-e
      linarith [(le_div_iff₀ ht.1).mpr (by rwa [mul_comm] : e*t ≤ H)]
  have ha := div_pos hs (hs.trans_le hd)
  refine ⟨⟨⟨hs,⟨by change -1 ≤ σ/(μ-e); linarith,(div_le_one (hs.trans_le hd)).mpr hd⟩,
    by change -1 ≤ t; linarith [ht.1],ht.2.le⟩,?_,?_,by simp [pairMask],fun _ ↦ rfl⟩,ha⟩
  all_goals cases L <;> simp [pairMask,path]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} (s : IIDSample P unitLaw)
    {n : ℕ} {w : Ω}

def fixedEdge (t : ℝ) (n : ℕ) (w : Ω) := sampleMin (leftGaps s 1 t) n w - margin n

def feasible (L : Bool) (t : ℝ) (n : ℕ) (w : Ω) (H : ℝ) :=
  -1 < H ∧ allowed L t (fixedEdge s t n w) H ∧
    ∀ j < n, t*((leftGaps s 1 t).obs j w-1) < 1+H

def profileTotal (L : Bool) (t : ℝ) (n : ℕ) (w : Ω) (H : ℝ) :=
  realTotal s t n w (path L t (fixedEdge s t n w) H)

theorem path_sample (ht : t ∈ Ioo (0:ℝ) 1) (hn : 0 < n) (hh : feasible s L t n w H) :
    let y := path L t (fixedEdge s t n w) H
    viable s t n w y ∧ ∃ v : ℕ → ℝ, (∀ j < n, v j ∈ Ioo (0:ℝ) 1 ∧
      physical y (v j) = (leftGaps s 1 t).obs j w) ∧
      HasDerivAt (profileTotal s L t n w)
        ((∑ j ∈ Finset.range n, profiled L t y.2.1 (v j))/y.1.2) H := by
  intro y
  obtain ⟨hq,ha⟩ := path_holds ht hh.1 hh.2.1
  have hs (j : ℕ) (hj : j < n) : fixedEdge s t n w < (leftGaps s 1 t).obs j w := by
    apply lt_of_lt_of_le (sub_lt_self _ (margin_mem hn).1)
    rw [sampleMin,dite_eq_left (Finset.nonempty_range_iff.mpr hn.ne')]
    exact Finset.inf'_le _ (Finset.mem_range.mpr hj)
  have h (j : ℕ) (hj : j < n) := path_deriv ht hq.1 ha (hs j hj) (hh.2.2 j hj)
  choose! v hv hv' hp hd using h
  refine ⟨hp,v,fun j hj ↦ ⟨hv j hj,hv' j hj⟩,?_⟩
  rw [Finset.sum_div]
  exact HasDerivAt.fun_sum (fun j hj ↦ hd j (Finset.mem_range.mp hj))

variable [IsProbabilityMeasure P] {Q : ℕ → Ω → Chart}

theorem profile_max (ht : t ∈ Ioo (0:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t (pairMask L) Q) :
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let H := shift t (Q n w)
      feasible s L t n w H ∧
        ∀ K, feasible s L t n w K →
          profileTotal s L t n w K ≤ profileTotal s L t n w H + marginCost n := by
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have hu : (pairMask L).loc = true ∨ (pairMask L).scale = true := by
    cases L <;> simp [pairMask]
  have hc := highProbability_tendsto (tendstoInMeasure_of_tendsto_ae
    (fun n ↦ (hm n).aestronglyMeasurable) (fit_tendsto s ⟨ht'.1,ht.2.le⟩ h))
  have hH : Tendsto (fun i ↦ shift t (Q i.1 i.2)) (highProbability P) (𝓝 0) := by
    have h' := (show Continuous (shift t) by unfold shift; fun_prop).continuousAt.tendsto.comp hc
    simpa [Function.comp_def,shift,trueParam] using h'
  filter_upwards [slice_max s ht' hm h rfl hu,highProbability_atTop P (eventually_gt_atTop 0),
    hH.eventually (lt_mem_nhds (by norm_num : (-1:ℝ)<0))] with i hi hn hH'
  intro n w H
  let y := slice s t n w (Q n w)
  obtain ⟨hy,hv,ha,he,hopt⟩ := hi
  have hy' : 0 < y.2.1 := lt_of_lt_of_le (by norm_num : (0:ℝ)<1/2) ha
  obtain ⟨hc',hrec⟩ := path_recovers ht.1 hy hy' he
  change path L t (fixedEdge s t n w) H = y at hrec
  refine ⟨⟨hH',hc',?_⟩,?_⟩
  · intro j hj
    have hb : y.2.2 = t := hy.2.2.2.2 rfl
    have hs : side y.1.2 y.2.2 ((leftGaps s 1 t).obs j w-y.1.1) :=
      ((density_pos_iff hy.1).mp (hv j hj)).2
    rw [hb] at hs
    change t*((leftGaps s 1 t).obs j w-1) < 1+shift t y
    rcases hs with h0|h1|h2
    · exact (ht.1.not_ge h0).elim
    · unfold shift
      linarith [(lt_div_iff₀ ht.1).mp h1]
    exact (ht.2.ne h2.2).elim
  intro K hk
  unfold profileTotal
  rw [hrec]
  exact hopt _ (path_holds ht hk.1 hk.2.1).1 (path_sample s ht hn hk).1

end Asymptotics.FKMLContact
