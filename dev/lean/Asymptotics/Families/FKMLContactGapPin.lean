module

public import Asymptotics.Families.FKMLContactScaleOppositePin
public import Asymptotics.Families.FKMLContactScale
import Mathlib.Tactic

set_option linter.style.header false

/-! # Conditional endpoint pinning with a free FKML contact shape, issue #142 -/

public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart} {f : Free}

/-- Retain the original fit whenever its contact shape is one. -/
theorem complete_held (ht : t ∈ Ico (-1:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hf : f.fast = true) :
    ∃ M : ℕ → Ω → Chart, (∀ n, AEMeasurable (M n) P) ∧
      GlobalFit s t {f with fast := false} M ∧
      ∀ n w, (Q n w).2.1 = 1 → M n w = Q n w := by
  classical
  let g : Free := {f with fast := false}
  obtain ⟨m,hfit,_⟩ := exists_fit s ⟨ht.1,ht.2.le⟩ g
  let M := fun n w ↦ if (Q n w).2.1 = 1 then Q n w else m.estimate n w
  refine ⟨M,?_,?_,fun n w he ↦ ite_eq_left he⟩
  · intro n
    have hz : Measurable (fun w ↦ if ((hm n).mk (Q n) w).2.1 = 1 then
        (hm n).mk (Q n) w else m.estimate n w) :=
      Measurable.ite (measurableSet_eq_fun (hm n).measurable_mk.snd.fst measurable_const)
        (hm n).measurable_mk (m.measurable_estimate n)
    apply hz.aemeasurable.congr
    filter_upwards [(hm n).ae_eq_mk] with w hw
    simp only [M,hw]
  filter_upwards [h,hfit] with w hw hw' n hn
  unfold M
  split
  · rename_i he
    obtain ⟨hq,hmax⟩ := hw n hn
    refine ⟨⟨hq.1,hq.2.1,hq.2.2.1,fun _ ↦ he,hq.2.2.2.2⟩,?_⟩
    apply isMaxOn_iff.mpr
    intro z hz
    exact isMaxOn_iff.mp hmax z ⟨hz.1,hz.2.1,hz.2.2.1,by simp [hf],hz.2.2.2.2⟩
  exact hw' n hn

theorem conditional_pin (ht : t ∈ Ico (-1:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hf : f.fast = true) (hu : f.loc = true ∨ f.scale = true) :
    ∀ᶠ i in highProbability P, (Q i.1 i.2).2.1 = 1 →
      (Q i.1 i.2).1.1-(Q i.1 i.2).1.2 = sampleMin (leftGaps s 1 t) i.1 i.2 := by
  have hfit : ∀ᶠ i in highProbability P, 0 < i.1 ∧ Q i.1 i.2 ∈ holds t f ∧
      IsMaxOn (logTotal s t i.1 i.2) (holds t f) (Q i.1 i.2) := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h] with w hw
    exact ⟨by omega,hw n hn⟩
  cases hl : f.loc with
  | true =>
    have hc := highProbability_tendsto (tendstoInMeasure_of_tendsto_ae
      (fun n ↦ (hm n).aestronglyMeasurable) (fit_tendsto s ⟨ht.1,ht.2.le⟩ h))
    have hb : Tendsto (fun i ↦ (Q i.1 i.2).2.2) (highProbability P) (𝓝 t) :=
      hc.snd_nhds.snd_nhds
    filter_upwards [hfit,hb.eventually_lt_const ht.2] with i hi hb' ha
    exact pin_location s ⟨ht.1,ht.2.le⟩ hi.1 hl hi.2.1 hi.2.2 ha hb'
  | false =>
    have hs : f.scale = true := hu.resolve_left (by simp [hl])
    obtain ⟨M,hM,hg,he⟩ := complete_held s ht hm h hf
    have hp : ∀ᶠ i in highProbability P, 1-(M i.1 i.2).1.2 = sampleMin (leftGaps s 1 t) i.1 i.2 := by
      cases hb : f.slow with
      | true =>
        rw [show {f with fast := false} = scaleOpposite by simp [hl,hs,hb,scaleOpposite]] at hg
        exact scale_opposite_pin s ht hM hg
      | false =>
        rw [show {f with fast := false} = scaleOnly by simp [hl,hs,hb,scaleOnly]] at hg
        exact scale_pinned s ht hM hg
    filter_upwards [hfit,hp] with i hi hp' ha
    rw [hi.2.1.2.1 hl,← he i.1 i.2 ha]
    exact hp'

end Asymptotics.FKMLContact
