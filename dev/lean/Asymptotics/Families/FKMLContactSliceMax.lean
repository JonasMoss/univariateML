module

public import Asymptotics.Families.FKMLContactFreeSlice
public import Asymptotics.Families.FKMLContactGapTrialFit
public import Asymptotics.Families.FKMLContactFreeRate
public import Asymptotics.Families.FKMLContactLeftTrialCost
import Mathlib.Tactic

set_option linter.style.header false

/-! # Approximate global maximization at fixed clearance, issues #142 and #164

## Deviations
One contact and at least one free physical coordinate. The upper comparison
also allows the contact shape to be held.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart}

theorem moving_rate (ht : t ∈ Ico (-1:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hu : f.loc = true ∨ f.scale = true) :
    ∀ᶠ i in highProbability P,
      sampleMin (leftGaps s 1 t) i.1 i.2 - edge (Q i.1 i.2) ∈ Icc 0 (margin i.1) := by
  cases hf : f.fast with
  | true => exact free_rate s ht hm h hf hu
  | false =>
    have hfit : ∀ᶠ i in highProbability P, 0 < i.1 ∧ Q i.1 i.2 ∈ holds t f ∧
        IsMaxOn (logTotal s t i.1 i.2) (holds t f) (Q i.1 i.2) := by
      apply highProbability_of_ae
      filter_upwards [eventually_ge_atTop 3] with n hn
      filter_upwards [h] with w hw
      exact ⟨by omega,hw n hn⟩
    have hp : ∀ᶠ i in highProbability P,
        (Q i.1 i.2).1.1-(Q i.1 i.2).1.2 = sampleMin (leftGaps s 1 t) i.1 i.2 := by
      cases hl : f.loc with
      | true =>
        have hc := highProbability_tendsto (tendstoInMeasure_of_tendsto_ae
          (fun n ↦ (hm n).aestronglyMeasurable) (fit_tendsto s ⟨ht.1,ht.2.le⟩ h))
        have hb : Tendsto (fun i ↦ (Q i.1 i.2).2.2) (highProbability P) (𝓝 t) :=
          hc.snd_nhds.snd_nhds
        filter_upwards [hfit,hb.eventually_lt_const ht.2] with i hi hb'
        exact pin_location s ⟨ht.1,ht.2.le⟩ hi.1 hl hi.2.1 hi.2.2 (hi.2.1.2.2.2.1 hf) hb'
      | false =>
        have hs : f.scale = true := hu.resolve_left (by simp [hl])
        have hh : ∀ᶠ i in highProbability P,
            1-(Q i.1 i.2).1.2 = sampleMin (leftGaps s 1 t) i.1 i.2 := by
          cases hb : f.slow with
          | true =>
            rw [show f = scaleOpposite by cases f; simp_all [scaleOpposite]] at h
            exact scale_opposite_pin s ht hm h
          | false =>
            rw [show f = scaleOnly by cases f; simp_all [scaleOnly]] at h
            exact scale_pinned s ht hm h
        filter_upwards [hfit,hh] with i hi hi'
        rw [hi.2.1.2.1 hl,hi']
    filter_upwards [hfit,hp] with i hi he
    simp [edge,hi.2.1.2.2.2.1 hf,he,(margin_mem hi.1).1.le]

/-- The retreated point need only obey the other holds. Every competitor
must still respect the original contact-shape hold. -/
theorem slice_upper (ht : t ∈ Ico (-1:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hu : f.loc = true ∨ f.scale = true) :
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let y := slice s t n w (Q n w)
      y ∈ holds t {f with fast := true} ∧ viable s t n w y ∧ 1/2 ≤ y.2.1 ∧
        edge y = sampleMin (leftGaps s 1 t) n w - margin n ∧
        ∀ z ∈ holds t f, viable s t n w z →
          realTotal s t n w z ≤ realTotal s t n w y + marginCost n := by
  have ht' : t ∈ Icc (-1:ℝ) 1 := ⟨ht.1,ht.2.le⟩
  have hc := highProbability_tendsto (tendstoInMeasure_of_tendsto_ae
    (fun n ↦ (hm n).aestronglyMeasurable) (fit_tendsto s ht' h))
  have hfit : ∀ᶠ i in highProbability P, 0 < i.1 ∧ (∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1) ∧
      Q i.1 i.2 ∈ holds t f ∧ IsMaxOn (logTotal s t i.1 i.2) (holds t f) (Q i.1 i.2) := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h,sample_interior s] with w hw hp
    exact ⟨by omega,hp,hw n hn⟩
  have hb : Tendsto (fun i ↦ (Q i.1 i.2).2.2) (highProbability P) (𝓝 t) :=
    hc.snd_nhds.snd_nhds
  filter_upwards [moving_rate s ht hm h hu,hfit,hc.eventually (Metric.ball_mem_nhds _
    (by norm_num : (0:ℝ)<1/4)),hb.eventually (gt_mem_nhds ht.2),
    highProbability_atTop P (margin_small.eventually (ge_mem_nhds
      (by norm_num : (0:ℝ)<1/4)))] with i hr hfit hnear hb' hsmall
  intro n w y
  let q := Q n w
  let m := sampleMin (leftGaps s 1 t) n w
  let l := m-edge q
  obtain ⟨hn,hp,hq,hmax⟩ := hfit
  have hs : 1/2 ≤ q.1.2 ∧ q.1.2 ≤ 2 ∧ 3/4 ≤ q.2.1 := by
    change dist q (trueParam 1 t) < 1/4 at hnear
    simp only [dist_eq_norm,Prod.norm_def,Prod.fst_sub,Prod.snd_sub,trueParam,
      norm_eq_abs,max_lt_iff,abs_lt] at hnear
    exact ⟨by linarith,by linarith,by linarith⟩
  have ha : 0 < q.2.1 := by linarith [hs.2.2]
  obtain ⟨hl,hd,he,heq,hobs⟩ := trial_fit s ht hn hp hq hmax ⟨ha,hq.1.2.1.2⟩ hb'
  have hld : l ≤ margin n := hr.2
  have hd' : q.1.2 ≤ q.1.1-m+margin n :=
    hd.trans (add_le_add_right hld _)
  have hbq : q.2.2 ∈ Ico (-1:ℝ) 1 := ⟨hq.1.2.2.1,hb'⟩
  have hs' : 0 < q.1.2 := hq.1.1
  have hupper : q.1.1-m+margin n ≤ 2*q.1.2 := by
    have hm' : q.1.1-q.1.2/q.2.1 ≤ m := sub_nonneg.mp hl
    have hdiv : q.1.2/q.2.1 ≤ 4/3*q.1.2 := by
      rw [div_le_iff₀ ha]
      nlinarith [mul_le_mul_of_nonneg_right hs.2.2 hs'.le]
    change margin n ≤ 1/4 at hsmall
    linarith [hs.1]
  refine ⟨⟨trial_domain hs' hbq hd',hq.2.1,hq.2.2.1,by simp,hq.2.2.2.2⟩,
    fun j hj ↦ (trial_interval hs' hbq hd hl (hobs j hj).1 (hobs j hj).2 he).1 _ hld,
    (le_div_iff₀ (hs'.trans_le hd')).mpr (by linarith),?_,?_⟩
  · change q.1.1-q.1.2/(q.1.2/(q.1.1-m+margin n)) = m-margin n
    rw [div_div_eq_mul_div,mul_div_cancel_left₀ _ hs'.ne']
    ring
  intro z hz hv
  apply (real_max s ht hq hmax hz hv).trans
  have hbound (j : ℕ) (hj : j ∈ Finset.range n) := trial_cost hs' hbq hd hl
    (hobs j (Finset.mem_range.mp hj)).1 (hobs j (Finset.mem_range.mp hj)).2 he
    hs.1 hs.2.1 (margin_mem hn) hld hupper
  have hh := Finset.sum_le_sum hbound
  rw [heq,Finset.sum_add_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul] at hh
  exact hh

theorem slice_max (ht : t ∈ Ico (-1:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hf : f.fast = true) (hu : f.loc = true ∨ f.scale = true) :
    ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let y := slice s t n w (Q n w)
      y ∈ holds t f ∧ viable s t n w y ∧ 1/2 ≤ y.2.1 ∧
        edge y = sampleMin (leftGaps s 1 t) n w - margin n ∧
        ∀ z ∈ holds t f, viable s t n w z →
          realTotal s t n w z ≤ realTotal s t n w y + marginCost n := by
  have he : {f with fast := true} = f := by cases f; simp_all
  simpa only [he] using slice_upper s ht hm h hu

end Asymptotics.FKMLContact
