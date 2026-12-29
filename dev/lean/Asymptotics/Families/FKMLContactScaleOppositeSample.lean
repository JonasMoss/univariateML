module

public import Asymptotics.Families.FKMLContactScaleOpposite
import Mathlib.Tactic

set_option linter.style.header false

/-! # FKML scale and opposite shape when the contact pins the scale

Issue #142. With location fixed, only the scale ratio enters the
opposite endpoint shift. Contact observations have fitted probability zero.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

def scaleOppositeShift (t : ℝ) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  t * (1-sampleMin (leftGaps s 1 t) n w) / (Q n w).2.2 - 1

open Asymptotics.FKMLMixed

variable [IsProbabilityMeasure P]

theorem scale_opposite_sample (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t scaleOpposite Q)
    (hpin : ∀ᶠ i in highProbability P, 1-(Q i.1 i.2).1.2 = sampleMin (leftGaps s 1 t) i.1 i.2) :
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let m := sampleMin (leftGaps s 1 t) n w
      let b := (Q n w).2.2
      let p := fun j ↦ (fromSide s true).obs j w
      0 < n ∧ 0 ≤ m ∧ 0 < 1-m ∧ b ∈ Ioo (0:ℝ) 1 ∧ Q n w = ((1,1-m),1,b) ∧
      (∀ j, (rightGaps s 1 t).obs j w = gap t 1 (p j)) ∧
      (∀ j < n, p j ∈ Ioo (0:ℝ) 1) ∧
      ∃ v : ℕ → ℝ, (∀ j < n, v j ∈ Ioc (0:ℝ) 1 ∧
        gap t 1 (p j) + scaleOppositeShift s t Q n w = t/b * (1-m) * gap b 1 (v j)) ∧
      ∑ j ∈ Finset.range n, leftScore b 1 (v j) = 0 := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith,ht.2⟩
  have hb : Consistent P (fun n w ↦ (Q n w).2.2) t := by
    apply tendstoInMeasure_of_tendsto_ae (fun n ↦ (hm n).snd.snd.aestronglyMeasurable)
    filter_upwards [fit_tendsto s ⟨hr.1,hr.2.le⟩ h] with w hw
    exact hw.snd_nhds.snd_nhds
  have hf : ∀ᶠ i in highProbability P, 0 < i.1 ∧
      Q i.1 i.2 ∈ holds t scaleOpposite ∧
      IsMaxOn (logTotal s t i.1 i.2) (holds t scaleOpposite) (Q i.1 i.2) ∧
      ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h,sample_interior s] with w hw hu
    exact ⟨by omega,(hw n hn).1,(hw n hn).2,hu⟩
  filter_upwards [hf,(highProbability_tendsto hb).eventually (Ioo_mem_nhds ht0 ht.2),hpin] with i hi hi' hpin'
  obtain ⟨hn,hq,hmax,hp⟩ := hi
  let n := i.1
  let w := i.2
  let q := Q n w
  let m := sampleMin (leftGaps s 1 t) n w
  let b := q.2.2
  let p := fun j ↦ (fromSide s true).obs j w
  obtain ⟨u,hu,hz⟩ := scale_opposite_stationary s hr hq hmax ⟨by linarith [hi'.1],hi'.2⟩
  have hs : q.1.2 = 1-m := by
    change 1-q.1.2 = m at hpin'
    linarith
  have ha : q = ((1,1-m),1,b) :=
    Prod.ext (Prod.ext (hq.2.1 rfl) hs) (Prod.ext (hq.2.2.2.1 rfl) rfl)
  have hg (j : ℕ) : (rightGaps s 1 t).obs j w = gap t 1 (p j) := by
    simp only [p,w,rightGaps,inside,ite_eq_left (hp j),fromSide_obs s true hp j,mark,↓reduceIte]
  refine ⟨hn,loc_scale_min_nonneg s hr hn,hs ▸ hq.1.1,hi',ha,hg,?_,fun j ↦ 1-u j,?_,hz⟩
  · intro j _
    change (fromSide s true).obs j i.2 ∈ Ioo (0:ℝ) 1
    rw [fromSide_obs s true hp]
    exact mark_mem true (hp j)
  intro j hj
  obtain ⟨hj',he⟩ := hu j hj
  refine ⟨⟨sub_pos.mpr hj'.2,sub_le_self _ hj'.1⟩,?_⟩
  change physical q (u j) = gap 1 t (inside (s.obs j w)) at he
  have he' : q = anchored b (1-m) m := by simpa [anchored] using ha
  rw [he',anchored_physical,inside,ite_eq_left (hp j)] at he
  have h₁ := contact_gap_complement ht0 (p j)
  have hb0 : 0 < b := hi'.1
  have h₂ := contact_gap_complement hb0 (1-u j)
  rw [show 1-p j = s.obs j w by
    simp only [p,w,fromSide_obs s true hp j,mark,↓reduceIte,sub_sub_cancel]] at h₁
  rw [sub_sub_cancel] at h₂
  change gap t 1 (p j) + (t*(1-m)/b-1) = t/b*(1-m)*gap b 1 (1-u j)
  field_simp
  linear_combination b*h₁ - t*(1-m)*h₂ + t*b*he

end Asymptotics.FKMLContact
