module

public import Asymptotics.Families.FKMLContactGapTripleFit
public import Asymptotics.Families.FKMLJointScore
import all Asymptotics.Families.FKMLContactLocScale
import all Asymptotics.Families.FKMLRegularGlobal
import Asymptotics.Families.FKMLFastDerivative
import Mathlib.Tactic

set_option linter.style.header false

/-! # Stationarity with scale and both FKML endpoints free at a contact, issue #142 -/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

def tripleShift (t : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  t*sampleMin (leftGaps s 1 t) n w + t*(Q n w).1.2*(1+1/(Q n w).2.2) - (1+t)

theorem component_contact {b p : ℝ} (hb : 0 < b) (hp : p ∈ Ioc (0:ℝ) 1) :
    FKMLJoint.component b 1 p = leftScore b 1 p + anchoredScore b (1-p)/(b*(1+b)) := by
  have hv : velocity b p = 1 / b ^ 2 + p ^ b * log p / b - p ^ b / b ^ 2 := by
    rcases hp.2.eq_or_lt with he|he
    · simp [he,velocity]
    exact FKMLMixed.fast_velocity hb ⟨hp.1,he⟩
  have hs : FKMLFractionalDensity.score b 1 p = contribution b 1 p / b := by
    simp [FKMLFractionalDensity.score,contribution,div_eq_mul_inv]
    ring
  rw [FKMLJoint.component,hs,leftScore,hv,anchoredScore,scaleScore,quantile]
  simp only [locationScore,sub_sub_cancel,show contribution 1 b (1-p) = 0 by simp [contribution],
    FKMLJoint.numerator,tail,ite_eq_right hb.ne',ite_eq_right one_ne_zero,rpow_one,
    div_one,displacement,add_comm b 1]
  simp only [div_eq_mul_inv,mul_inv]
  field_simp
  ring

private theorem triple_scale_stationary {n : ℕ} {w : Ω} {q : Chart} {v : ℕ → ℝ}
    (hq : q ∈ holds t locScaleOpposite)
    (hm : IsMaxOn (logTotal s t n w) (holds t locScaleOpposite) q)
    (hv : ∀ j < n, v j ∈ Ico (0:ℝ) 1 ∧ physical q (v j) = (leftGaps s 1 t).obs j w) :
    ∑ j ∈ Finset.range n, anchoredScore q.2.2 (v j) = 0 := by
  let g := leftGaps s 1 t
  let r := t
  have ha := hq.2.2.2.1 rfl
  have hd (j) (hj : j ∈ Finset.range n) :=
    curve_log hq.1 ha (hv j (Finset.mem_range.mp hj)).1
  have he : ∀ᶠ t in 𝓝 0, ∀ j < n, 0 < density (g.obs j w) (move q (curve t)) := by
    filter_upwards [(eventually_all_finset (Finset.range n)).mpr fun j hj ↦ (hd j hj).1]
      with t ht j hj
    rw [← (hv j hj).2]
    exact ht j (Finset.mem_range.mpr hj)
  have hf (t : ℝ) (ht : ∀ j < n, 0 < density (g.obs j w) (move q (curve t))) :
      logTotal s r n w (move q (curve t)) =
        ((∑ j ∈ Finset.range n, logAt q (v j) (curve t) : ℝ) : EReal) := by
    rw [logTotal,total_real _ _ _ _ ht]
    congr 1
    refine Finset.sum_congr rfl fun j hj ↦ ?_
    rw [logAt,(hv j (Finset.mem_range.mp hj)).2]
  have hz := hf 0 he.self_of_nhds
  rw [show move q (curve 0) = q by rw [curve_zero,move_zero]] at hz
  have hmax : IsLocalMax (fun t ↦ ∑ j ∈ Finset.range n, logAt q (v j) (curve t)) 0 := by
    filter_upwards [he] with t ht
    have hm' : move q (curve t) ∈ holds r locScaleOpposite := by
      rw [curve_move]
      exact ⟨⟨mul_pos hq.1.1 (exp_pos t),hq.1.2⟩,by simp [locScaleOpposite],by simp [locScaleOpposite],
        fun _ ↦ ha,by simp [locScaleOpposite]⟩
    have h := isMaxOn_iff.mp hm _ hm'
    rwa [hf t ht,hz,EReal.coe_le_coe_iff] at h
  have h := hmax.hasDerivAt_eq_zero (HasDerivAt.fun_sum (u:=Finset.range n) fun j hj ↦ (hd j hj).2)
  simpa only [ha,anchoredScore] using h

open Asymptotics.FKMLMixed

variable [IsProbabilityMeasure P]

theorem triple_sample (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locScaleOpposite Q) :
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let m := sampleMin (leftGaps s 1 t) n w
      let b := (Q n w).2.2
      let σ := (Q n w).1.2
      let p := fun j ↦ (fromSide s true).obs j w
      0 < n ∧ 0 ≤ m ∧ b ∈ Ioo (0:ℝ) 1 ∧ 0 < σ ∧ (Q n w).1.1 - σ = m ∧
      (∀ j, (rightGaps s 1 t).obs j w = gap t 1 (p j)) ∧
      (∀ j < n, p j ∈ Ioo (0:ℝ) 1) ∧
      ∃ v : ℕ → ℝ, (∀ j < n, v j ∈ Ioc (0:ℝ) 1 ∧
        gap t 1 (p j) + tripleShift s t Q n w = t*σ/b * gap b 1 (v j)) ∧
      (∑ j ∈ Finset.range n, leftScore b 1 (v j)) = 0 ∧
      (∑ j ∈ Finset.range n, anchoredScore b (1-v j)) = 0 ∧
      (∑ j ∈ Finset.range n, FKMLJoint.component b 1 (v j)) = 0 := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith,ht.2⟩
  have hb : Consistent P (fun n w ↦ (Q n w).2.2) t := by
    apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (hm n).snd.snd.aestronglyMeasurable)
    filter_upwards [fit_tendsto s ⟨hr.1,hr.2.le⟩ h] with w hw
    exact hw.snd_nhds.snd_nhds
  have hf : ∀ᶠ i in highProbability P, 0 < i.1 ∧
      Q i.1 i.2 ∈ holds t locScaleOpposite ∧
      IsMaxOn (logTotal s t i.1 i.2) (holds t locScaleOpposite) (Q i.1 i.2) ∧
      ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h,sample_interior s] with w hw hu
    exact ⟨by omega,(hw n hn).1,(hw n hn).2,hu⟩
  filter_upwards [hf,(highProbability_tendsto hb).eventually (Ioo_mem_nhds ht0 ht.2)] with i hi hi'
  obtain ⟨hn,hq,hmax,hp⟩ := hi
  let n := i.1
  let w := i.2
  let q := Q n w
  let m := sampleMin (leftGaps s 1 t) n w
  let b := q.2.2
  let p := fun j ↦ (fromSide s true).obs j w
  have hr' : t ∈ Icc (-1:ℝ) 1 := ⟨hr.1,hr.2.le⟩
  have ha : q.2.1 = 1 := hq.2.2.2.1 rfl
  have hb0 : 0 < b := hi'.1
  obtain ⟨u,hu,hz⟩ := opposite_stationary s hr' rfl ha hq hmax ⟨by linarith,hi'.2⟩
  have hs := triple_scale_stationary s hq hmax hu
  have hpin : q.1.1-q.1.2 = m := pin_location s hr' hn rfl hq hmax ha hi'.2
  have he' : anchored b q.1.2 m = q := by
    rw [← hpin]
    simp [anchored,Prod.ext_iff,ha,b]
  have hg (j : ℕ) : (rightGaps s 1 t).obs j w = gap t 1 (p j) := by
    simp only [p,w,rightGaps,inside,ite_eq_left (hp j),fromSide_obs s true hp j,mark,↓reduceIte]
  have hv (j) (hj : j < n) :
      1-u j ∈ Ioc (0:ℝ) 1 ∧ gap t 1 (p j) + tripleShift s t Q n w =
        t*q.1.2/b * gap b 1 (1-u j) := by
    obtain ⟨hj',he⟩ := hu j hj
    refine ⟨⟨sub_pos.mpr hj'.2,sub_le_self _ hj'.1⟩,?_⟩
    change physical q (u j) = gap 1 t (inside (s.obs j w)) at he
    rw [← he',anchored_physical,inside,ite_eq_left (hp j)] at he
    have h₁ := contact_gap_complement ht0 (p j)
    have h₂ := contact_gap_complement hb0 (1-u j)
    rw [show 1-p j = s.obs j w by
      simp only [p,w,fromSide_obs s true hp j,mark,↓reduceIte,sub_sub_cancel]] at h₁
    rw [sub_sub_cancel] at h₂
    change gap t 1 (p j) + (t*m+t*q.1.2*(1+1/b)-(1+t)) = t*q.1.2/b*gap b 1 (1-u j)
    field_simp
    linear_combination b*h₁ - t*q.1.2*h₂ + t*b*he
  refine ⟨hn,loc_scale_min_nonneg s hr hn,hi',hq.1.1,hpin,hg,?_,fun j ↦ 1-u j,hv,hz,?_,?_⟩
  · intro j _
    change (fromSide s true).obs j i.2 ∈ Ioo (0:ℝ) 1
    rw [fromSide_obs s true hp]
    exact mark_mem true (hp j)
  · simpa only [sub_sub_cancel] using hs
  change (∑ j ∈ Finset.range n, FKMLJoint.component b 1 (1-u j)) = 0
  rw [Finset.sum_congr (s₂:=Finset.range n) rfl (fun j hj ↦
    component_contact hb0 (hv j (Finset.mem_range.mp hj)).1)]
  simp only [sub_sub_cancel,Finset.sum_add_distrib,← Finset.sum_div]
  change (∑ j ∈ Finset.range n, leftScore b 1 (1-u j)) +
    (∑ j ∈ Finset.range n, anchoredScore b (u j))/(b*(1+b)) = 0
  rw [show (∑ j ∈ Finset.range n, leftScore b 1 (1-u j)) = 0 from hz,
    show (∑ j ∈ Finset.range n, anchoredScore b (u j)) = 0 from hs]
  simp

end Asymptotics.FKMLContact
