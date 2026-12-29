module

public import Asymptotics.Families.FKMLContactLocScaleFractional
public import Asymptotics.Families.FKMLContactLocScaleBracket
public import Asymptotics.Families.FKMLContactFractionalSlope
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Profiled FKML scale equation in fractional gap coordinates

Issue #142. Reflect each fitted quantile into the fractional endpoint.
Ties at the contact become unit quantiles and still give positive gaps.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLMixed
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo (1/2:ℝ) 1) {Q : ℕ → Ω → Chart}

include ht in
theorem loc_scale_fractional_sample (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t locScale Q)
    {k : ℝ} (hk : k ∈ Ioc (0:ℝ) (1/2)) :
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let m := sampleMin (leftGaps s 1 t) n w
      let σ := (Q n w).1.2
      let H := t*m+(1+t)*(σ-1)
      let p := fun j ↦ (fromSide s true).obs j w
      0 < n ∧ 0 ≤ m ∧ 0 < σ ∧ |σ-1| ≤ k/2 ∧
      locScaleShift s t Q n w ∈ FKMLJoint.region t 1 (rightGaps s 1 t) n w ∧
      (∀ j, (rightGaps s 1 t).obs j w = gap t 1 (p j)) ∧
      (∀ j < n, p j ∈ Ioo (0:ℝ) 1) ∧
      ∃ v : ℕ → ℝ, (∀ j < n, v j ∈ Ioc (0:ℝ) 1 ∧ gap t 1 (p j) + H = σ * gap t 1 (v j)) ∧
      ∑ j ∈ Finset.range n, anchoredScore t (1-v j)/(1+t) = 0 := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith,ht.2⟩
  have hσ : Consistent P (fun n w ↦ (Q n w).1.2) 1 := by
    apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (hm n).fst.snd.aestronglyMeasurable)
    filter_upwards [fit_tendsto s ⟨hr.1,hr.2.le⟩ h] with w hw
    exact hw.fst_nhds.snd_nhds
  have hf : ∀ᶠ i in highProbability P, 0 < i.1 ∧
      Q i.1 i.2 ∈ holds t locScale ∧
      IsMaxOn (logTotal s t i.1 i.2) (holds t locScale) (Q i.1 i.2) ∧
      ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h,sample_interior s] with w hw hu
    exact ⟨by omega,(hw n hn).1,(hw n hn).2,hu⟩
  filter_upwards [hf,Metric.tendsto_nhds.mp (highProbability_tendsto hσ) (k/2)
    (half_pos hk.1)] with i hi hs
  obtain ⟨hn,hq,hmax,hp⟩ := hi
  let n := i.1
  let w := i.2
  let q := Q n w
  let m := sampleMin (leftGaps s 1 t) n w
  let H := t*m+(1+t)*(q.1.2-1)
  let p := fun j ↦ (fromSide s true).obs j w
  obtain ⟨hm',u,hu,hz⟩ := loc_scale_stationary s hr hn hq hmax
  have ha : anchored t q.1.2 m = q := by
    change q.1.1-q.1.2 = m at hm'
    rw [← hm']
    simp [anchored,Prod.ext_iff,q,n,w,hq.2.2.2.1 rfl,hq.2.2.2.2 rfl]
  have hg (j : ℕ) : (rightGaps s 1 t).obs j w = gap t 1 (p j) := by
    simp only [p,w,rightGaps,inside,ite_eq_left (hp j),fromSide_obs s true hp j,mark,↓reduceIte]
  have hv (j : ℕ) (hj : j < n) :
      1-u j ∈ Ioc (0:ℝ) 1 ∧ gap t 1 (p j) + H = q.1.2 * gap t 1 (1-u j) := by
    obtain ⟨hj',he⟩ := hu j hj
    refine ⟨⟨sub_pos.mpr hj'.2,sub_le_self _ hj'.1⟩,?_⟩
    change FKMLGlobal.physical q (u j) = gap 1 t (inside (s.obs j w)) at he
    rw [← ha,anchored_physical,inside,ite_eq_left (hp j)] at he
    have h₁ := contact_gap_complement ht0 (p j)
    have h₂ := contact_gap_complement ht0 (1-u j)
    rw [show 1-p j = s.obs j w by
      simp only [p,w,fromSide_obs s true hp j,mark,↓reduceIte,sub_sub_cancel]] at h₁
    rw [sub_sub_cancel] at h₂
    unfold H
    linear_combination h₁ - q.1.2*h₂ + t*he
  rw [Real.dist_eq] at hs
  refine ⟨hn,loc_scale_min_nonneg s hr hn,hq.1.1,hs.le,?_,hg,?_,fun j ↦ 1-u j,hv,?_⟩
  · intro j hj
    change 0 < Edge.scale 1 (1/t) n * (rightGaps s 1 t).obs j w + (n:ℝ)^t * H
    rw [rate,hg,← mul_add,(hv j hj).2,opposite_contact_gap]
    have hj' := (hv j hj).1.1
    exact mul_pos (rpow_pos_of_pos (Nat.cast_pos.mpr hn) _)
      (mul_pos hq.1.1 (add_pos (rpow_pos_of_pos hj' _) (mul_pos ht0 hj')))
  · intro j _
    change p j ∈ Ioo (0:ℝ) 1
    rw [show p j = mark true (s.obs j w) from fromSide_obs s true hp j]
    exact mark_mem true (hp j)
  simp only [sub_sub_cancel,← Finset.sum_div,anchoredScore,hz,zero_div]

end Asymptotics.FKMLContact
