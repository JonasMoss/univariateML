module

public import Asymptotics.Families.FKMLContactWindow
public import Asymptotics.Families.FKMLContactGapSupport
import Mathlib.Tactic

set_option linter.style.header false

/-! # Outward localization of the contact endpoint, issue #142 -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.AffinityWindow Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ico (-1:ℝ) 1) {Q : ℕ → Ω → Chart} {f : Free}

include ht in
theorem endpoint_window (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q) :
    ∃ K > (0:ℝ), ∀ᶠ i in highProbability P,
      -((Q i.1 i.2).1.1-(Q i.1 i.2).1.2/(Q i.1 i.2).2.1) ≤ K*logWindow i.1 ^ 2 := by
  obtain ⟨B,hB,hwnd⟩ := fit_window s ht hm h
  obtain ⟨r,hr,c,hc,ha⟩ := support_deficit ht
  obtain ⟨R,hR,k,hk⟩ := strip_bound ht
  let d := min (min r R) (1/2)
  have hd : 0 < d := by unfold d; positivity
  let p := trueParam 1 t
  let S := domain ∩ Metric.ball p d
  have ht' : t ∈ Icc (-1:ℝ) 1 := ⟨ht.1,ht.2.le⟩
  have hp := truth_mem ht' f
  let u := observed s hp.1
  have hsub : S ⊆ domain ∩ Metric.ball p R := fun q hq ↦
    ⟨hq.1,Metric.ball_subset_ball ((min_le_left _ _).trans (min_le_right r R)) hq.2⟩
  obtain ⟨K,hK,hout⟩ := net_endpoint (k:=k) (S:=S) u hd (Subset.refl S)
    ⟨hp.1,Metric.mem_ball_self hd⟩ hc hB
    (fun _ hq ↦ Strip.density_bound hq.1 (near_scale
      (Metric.ball_subset_ball (min_le_right _ _) hq.2)).1)
    (fun _ hq ↦ ratio_measurable hp.1 hq.1) (fun _ hq ↦ ratio_integrable hp.1 hq.1)
    ((ha B hB).mono fun n hn z hz ↦ hn z ⟨hz.1,Metric.ball_subset_ball
      ((min_le_left _ _).trans (min_le_left r R)) hz.2⟩)
    (hk.mono fun n hn q hq z hz ↦ hn q (hsub hq) z (hsub hz)) (sample_floor u ht)
  have hg : ∀ᶠ i in highProbability P, ¬ ∃ z ∈ S, ‖z-p‖ ≤ B*logWindow i.1 ∧
      K*logWindow i.1 ^ 2 ≤ -(z.1.1-z.1.2/z.2.1) ∧
      extendedTotal u logE i.1 i.2 p ≤ extendedTotal u logE i.1 i.2 z := by
    simpa only [highProbability_iff,not_not,ofPred_mem_eq] using hout
  refine ⟨K,hK,highProbability_of_ae_imp (hg.and hwnd) ?_ ?_⟩
  · intro n
    exact nullMeasurableSet_le ((hm n).fst.fst.sub
      ((hm n).fst.snd.div (hm n).snd.fst)).neg (aemeasurable_const (b:=K*logWindow n ^ 2))
  filter_upwards [fit_tendsto s ht' h,h,sample_interior s] with w hw hf hu
  filter_upwards [hw.eventually (Metric.ball_mem_nhds p hd),eventually_ge_atTop 3]
    with n hn hn' hno
  obtain ⟨hq,hmax⟩ := hf n hn'
  refine le_of_not_gt fun hgt ↦ hno.1 ⟨Q n w,⟨hq.1,hn⟩,hno.2,hgt.le,?_⟩
  change extendedTotal (observed s hp.1) logE n w p ≤ extendedTotal (observed s hp.1) logE n w (Q n w)
  rw [observed_eq s hp.1 hu]
  exact hmax hp

end Asymptotics.FKMLContact
