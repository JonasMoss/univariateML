module

public import Asymptotics.Families.FKMLContactScaleOppositeSample
public import Asymptotics.Families.FKMLContactRegularScaleUpper
public import Asymptotics.Families.FKMLContactScaleCore
public import Asymptotics.Families.FKMLContactDirection
public import Asymptotics.Families.FKMLContactGapScaleOpposite
public import Asymptotics.Families.FKMLContactOppositeResidual
import Mathlib.Tactic

set_option linter.style.header false

/-! # Scale profiling when the opposite FKML shape is free

Issue #142. In the interior the score would vanish in every allowed
direction. A direction with uniformly bounded upper score has negative
empirical mean, leaving the contact constraint active.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

theorem scale_opposite_pin (ht : t ∈ Ico (-1:ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t scaleOpposite Q) :
    ∀ᶠ i in highProbability P, 1-(Q i.1 i.2).1.2 = sampleMin (leftGaps s 1 t) i.1 i.2 := by
  obtain ⟨c,M,hc,hM⟩ := scale_opposite_upper ht
  obtain ⟨d,hd,hneg⟩ := direction_negative ht s c M
  have hlim := highProbability_tendsto (tendstoInMeasure_of_tendsto_ae
    (fun n ↦ (hm n).aestronglyMeasurable) (fit_tendsto s ⟨ht.1,ht.2.le⟩ h))
  have hb : Tendsto (fun i ↦ (Q i.1 i.2).2.2) (highProbability P) (𝓝 t) :=
    hlim.snd_nhds.snd_nhds
  have hface : ∀ᶠ b in 𝓝 t, b = -1 → c = 0 := by
    rcases ht.1.eq_or_lt with he|he
    · exact Eventually.of_forall fun _ _ ↦ hc he.symm
    filter_upwards [lt_mem_nhds he] with b h' he'
    exact (h'.ne he'.symm).elim
  have hf : ∀ᶠ i in highProbability P, 0 < i.1 ∧ Q i.1 i.2 ∈ holds t scaleOpposite ∧
      IsMaxOn (logTotal s t i.1 i.2) (holds t scaleOpposite) (Q i.1 i.2) ∧
      ∀ j < i.1, s.obs j i.2 ∈ Ioo (0:ℝ) 1 := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h,sample_interior s] with w hw hu
    exact ⟨by omega,(hw n hn).1,(hw n hn).2,fun j _ ↦ hu j⟩
  filter_upwards [hf,hneg,hb.eventually hM,hb.eventually hface,hb.eventually (gt_mem_nhds ht.2),
    hlim.eventually (fitted_score_core ht hd (directionScore c) (fun _ ↦ direction_cont c t))]
    with i hi hn hu ha hb' hcore
  obtain ⟨hn',hq,hmax,hp⟩ := hi
  rcases scale_opposite_dichotomy s ht hn' hp hq hmax hb' with he|⟨v,hv,hz⟩
  · exact he
  apply False.elim ((hz c ha).not_lt (hn _ v ?_))
  intro j hj
  obtain ⟨hj',he⟩ := hv j hj
  exact ⟨hu _ hj',fun hd' ↦ hcore _ hd' _ hj' hq.1 he⟩

theorem scale_opposite_relative (ht : t ∈ Ico (1/2:ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t scaleOpposite Q) :
    RelativePole s t (scaleOppositeShift s t Q) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith,ht.2⟩
  have hp := scale_opposite_pin s hr hm h
  have hc := highProbability_tendsto (tendstoInMeasure_of_tendsto_ae
    (fun n ↦ (hm n).aestronglyMeasurable) (fit_tendsto s ⟨hr.1,hr.2.le⟩ h))
  have hb : Tendsto (fun i ↦ (Q i.1 i.2).2.2) (highProbability P) (𝓝 t) := hc.snd_nhds.snd_nhds
  have hs : Tendsto (fun i ↦ (Q i.1 i.2).1.2) (highProbability P) (𝓝 1) := hc.fst_nhds.snd_nhds
  have hmin := (hs.const_sub 1).congr' hp
  rw [sub_self] at hmin
  refine profile_relative s ht Q (fun b m ↦ t*(1-m)/b-1) (fun b m ↦ t/b*(1-m))
    hb hmin ?_ (fun _ hk ↦ scale_opposite_drift ht hk) ?_
  · simpa only [sub_zero,mul_one,div_self ht0.ne',sub_self,Pi.div_apply] using
      (((hmin.const_sub 1).const_mul t).div hb ht0.ne').sub_const 1
  filter_upwards [scale_opposite_sample s ht hm h hp] with i hi
  obtain ⟨hn,hm0,hs',hb',_,hg,hp',hv⟩ := hi
  exact ⟨hn,hm0,hb'.1,mul_pos (div_pos ht0 hb'.1) hs',hg,hp',hv⟩

end Asymptotics.FKMLContact
