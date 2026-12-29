module

public import Asymptotics.Families.FKMLContactFreeFullPath
import Mathlib.Tactic

set_option linter.style.header false

/-! # Approximate maximization with all four FKML coordinates free, issue #142

The sliced fit fixes both endpoints. Its two shapes nearly maximize
the likelihood over every positive shape pair with those endpoints
and an interior opposite shape.
-/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart}

theorem full_fit (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t fullMask Q) :
    ∃ B > (0:ℝ), ∀ᶠ i in highProbability P,
      let n := i.1
      let w := i.2
      let H := bothShift t (Q n w)
      let a := spanShape s t Q n w
      let b := (Q n w).2.2
      a ∈ Icc (1/2:ℝ) 1 ∧ b ∈ Ioo (1/3:ℝ) 1 ∧ 1-a ≤ B*logWindow n ∧
        |b-t| ≤ B*logWindow n ∧ |H| ≤ B*logWindow n ∧ openAt s t n w H ∧
        ∀ x ∈ Ioc (0:ℝ) 1, ∀ y ∈ Ioo (0:ℝ) 1,
          fullTotal s t n w H x y ≤ fullTotal s t n w H a b + marginCost n := by
  have ht₀ : 0 < t := by linarith [ht.1]
  have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith,ht.2⟩
  obtain ⟨A,hA,hboth⟩ := both_fit s ht hm h rfl rfl (.inl rfl)
  obtain ⟨B,hB,hw⟩ := fit_window s ht' hm h
  have hsmall := (logWindow_tendsto.const_mul B).eventually_lt_const
    (show B*0 < min (t-1/3) (1-t) by
      rw [mul_zero]
      exact lt_min (by linarith [ht.1]) (sub_pos.mpr ht.2))
  have hp : ∀ᶠ i in highProbability P, ∀ j, s.obs j i.2 ∈ Ioo (0:ℝ) 1 :=
    highProbability_of_ae (.of_forall fun _ ↦ sample_interior s)
  refine ⟨A+B,by positivity,?_⟩
  filter_upwards [hboth,hw,hp,slice_max s ht' hm h rfl (.inl rfl),
    highProbability_atTop P hsmall,highProbability_atTop P (eventually_gt_atTop 0)]
    with i hfit hq hp' hslice hs hn n w H a b
  obtain ⟨ha,ha',_,hH,ho,_,_,hmax⟩ := hfit
  change ‖Q n w-trueParam 1 t‖ ≤ B*logWindow n at hq
  have hb : |b-t| ≤ B*logWindow n :=
    (norm_snd_le _).trans ((norm_snd_le (Q n w-trueParam 1 t)).trans hq)
  have hb' : b ∈ Ioo (1/3:ℝ) 1 := by
    have h' := lt_min_iff.mp (hb.trans_lt hs)
    exact ⟨by linarith [(abs_lt.mp h'.1).1],by linarith [(abs_lt.mp h'.2).2]⟩
  change 1-a ≤ A*logWindow n at ha'
  change |H| ≤ A*logWindow n at hH
  have hW : 0 ≤ logWindow n := sqrt_nonneg _
  have hAW := mul_nonneg hA.le hW
  have hBW := mul_nonneg hB.le hW
  refine ⟨ha,hb',by linarith,by linarith,by linarith,ho,?_⟩
  intro x hx y hy
  let e := fixedEdge s t n w
  let q := slice s t n w (Q n w)
  have hqa : 0 < q.2.1 := lt_of_lt_of_le (by norm_num : (0:ℝ) < 1/2) ha.1
  have hqb : 0 < q.2.2 := lt_trans (by norm_num : (0:ℝ) < 1/3) hb'.1
  have he : edge q = e := hslice.2.2.2.1
  have hr := fullScale_recovers ht₀ hqa hqb
  rw [he] at hr
  change fullScale t (fixedEdge s t n w) H a b = (Q n w).1.2 at hr
  have hl : 0 < 1+(1+H)/t-e := full_span_pos s ht₀ hn hp' ho
  have hfar := full_farShape ht₀ hl hx.1 hy.1
  unfold fullTotal
  rw [hr]
  exact hmax x hx _ (fullScale_pos hl hx.1 hy.1) H ho (by rw [hfar]; exact hy)
    (by simp [fullMask]) (by simp [fullMask])

end Asymptotics.FKMLContact
