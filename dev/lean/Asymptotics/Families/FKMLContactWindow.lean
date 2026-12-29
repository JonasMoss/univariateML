module

public import Asymptotics.Families.FKMLContactStrip
public import Asymptotics.Families.FKMLContactGapAffinity
public import Asymptotics.Families.FKMLContactGapFloor
public import Asymptotics.Families.FKMLContactNetEndpoint
public import Asymptotics.Basic.RelativeArgmax
import Mathlib.Tactic

set_option linter.style.header false

/-! # A common likelihood window at a contact, issue #142

The ball is independent of the coordinate holds. Consistency places
the fit in that ball and the net excludes distant points within it.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.AffinityWindow Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ico (-1:ℝ) 1) {Q : ℕ → Ω → Chart} {f : Free}

theorem near_scale {q : Chart} (h : q ∈ Metric.ball (trueParam 1 t) (1/2)) :
    1/2 ≤ q.1.2 ∧ q.1.2 ≤ 2 ∧ 1/2 ≤ q.2.1 := by
  simp only [Metric.mem_ball,dist_eq_norm,Prod.norm_def,Prod.fst_sub,Prod.snd_sub,trueParam,
    norm_eq_abs,max_lt_iff,abs_lt] at h
  exact ⟨by linarith,by linarith,by linarith⟩

include ht in
theorem fit_window (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t f Q) :
    ∃ B > (0:ℝ), ∀ᶠ i in highProbability P,
      ‖Q i.1 i.2-trueParam 1 t‖ ≤ B*logWindow i.1 := by
  obtain ⟨c,hc,ha⟩ := affinity_deficit ht
  obtain ⟨r,hr,hA⟩ := Metric.eventually_nhds_iff.mp ha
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
  obtain ⟨B,hB,hout⟩ := net_localize (k:=k) (S:=S) u hd (Subset.refl S)
    ⟨hp.1,Metric.mem_ball_self hd⟩ hc
    (fun _ hq ↦ Strip.density_bound hq.1 (near_scale
      (Metric.ball_subset_ball (min_le_right _ _) hq.2)).1)
    (fun _ hq ↦ ratio_measurable hp.1 hq.1) (fun _ hq ↦ ratio_integrable hp.1 hq.1)
    (fun _ hq ↦ hA ((Metric.mem_ball.mp hq.2).trans_le
      ((min_le_left _ _).trans (min_le_left r R))) hq.1)
    (hk.mono fun n hn q hq z hz ↦ hn q (hsub hq) z (hsub hz)) (sample_floor u ht)
  have hg : ∀ᶠ i in highProbability P, i.2 ∉ Outside u density p S (B*logWindow i.1) i.1 := by
    simpa only [highProbability_iff,not_not,ofPred_mem_eq] using hout
  refine ⟨B,hB,highProbability_of_ae_imp hg ?_ ?_⟩
  · intro n
    exact nullMeasurableSet_le ((hm n).sub aemeasurable_const).norm (aemeasurable_const (b:=B*logWindow n))
  filter_upwards [fit_tendsto s ht' h,h,sample_interior s] with w hw hf hu
  filter_upwards [hw.eventually (Metric.ball_mem_nhds p hd),eventually_ge_atTop 3]
    with n hn hn' hno
  obtain ⟨hq,hmax⟩ := hf n hn'
  refine le_of_not_gt fun hgt ↦ hno ⟨Q n w,⟨hq.1,hn⟩,hgt.le,?_⟩
  change extendedTotal (observed s hp.1) logE n w p ≤ extendedTotal (observed s hp.1) logE n w (Q n w)+1
  rw [observed_eq s hp.1 hu]
  exact (hmax hp).trans (le_add_of_nonneg_right zero_le_one)

end Asymptotics.FKMLContact
