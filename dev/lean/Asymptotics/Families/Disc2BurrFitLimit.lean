module

public import Asymptotics.Families.Disc2BurrMarkedFit
import Mathlib.Tactic

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.Disc2BurrFitLimit
open Disc2BurrGlobalRate Disc2BurrBulk Disc2BurrWindowFit Disc2BurrWindowLimit
open Disc2BurrCompact Disc2BurrArgmaxUnique Disc2BurrMarkedFit
open Disc2BurrCompactJoint (jointLaw target)
open Disc2BurrJointRace (firstMark)
open LeftGammaJointRace (unitBulk unitBulk_eq)
open Twopiece4GedPathLaw (headTail)
open Twopiece4UniformSoftmin (offset)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

noncomputable def fitStat (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (n : ℕ) (w : Ω) : (ℝ×ℝ)×ℝ :=
  (((n:ℝ)*a*(m.estimate n w).2.2,(n:ℝ)*a*(m.estimate n w).2.1),unitBulk s n w)

theorem fitStat_meas (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (n : ℕ) : AEMeasurable (fitStat s m n) P := by
  have h := m.measurable_estimate n
  exact (((h.snd.snd.const_mul ((n:ℝ)*a)).prodMk (h.snd.fst.const_mul ((n:ℝ)*a))).aemeasurable).prodMk
    ((LeftGammaJointRace.markBulk_meas n).comp_aemeasurable (LeftGammaRace.marks_measurable s n))

theorem window_eq {R : ℝ} (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (n : ℕ) (w : Ω) (h : candidate s m n w∈Disc2BurrUnique.domain R) :
    report R (windowRaw R s m n w)=fitStat s m n w := by
  have he : window R s m n w = ⟨rechart (candidate s m n w),rechart_mem h⟩ := by simp [window,h]
  have hc := unchart_rechart h
  have h1 : Disc2BurrCompact.decode (rechart (candidate s m n w)).1=(candidate s m n w).1 := congrArg Prod.fst hc
  unfold report windowRaw fitStat
  rw [he]
  change (((candidate s m n w).2,Disc2BurrCompact.decode (rechart (candidate s m n w)).1+firstMark n (LeftGammaRace.marks s n w)),unitBulk s n w)=_
  rw [h1]
  simp [candidate,physical]
  change _-firstMark n (LeftGammaRace.marks s n w)+firstMark n (LeftGammaRace.marks s n w)=_
  ring

/-- Actual fit lies in every sufficiently large compact window, with
arbitrarily high probability, by the physical rate and width gap. -/
theorem window_membership (ha : 0<a) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    ∀ η>0,∃ r>0,∀ R≥r,∀ᶠ n in atTop,
      P {w | candidate s m n w∉Disc2BurrUnique.domain R ∨
        R<‖(n:ℝ)*a*(m.estimate n w).2.2‖}<η := by
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  have ht := width_tight ha s m hf
  obtain ⟨M,hM,hMt⟩ := ht (η/2) hη2
  let r := max 1 (a*M)
  have hr : 0<r := one_pos.trans_le (le_max_left _ _)
  have hA := rate_consistent ha s m hf
  have hAn := tendstoInMeasure_iff_norm.mp hA a ha
  let H (n : ℕ) := {w | fitEvent s m n w ∧ ‖(m.estimate n w).1-a‖<a}
  have hH : Tendsto (fun n ↦ P (H n)ᶜ) atTop (𝓝 0) := by
    have he : H = fun n ↦ {w | fitEvent s m n w}∩{w | ‖(m.estimate n w).1-a‖<a} := rfl
    rw [he]
    apply GenGammaFreePowerConfine.failure_inter hf
    simpa only [compl_setOf,not_lt] using hAn
  refine ⟨r,hr,?_⟩
  intro R hR
  filter_upwards [eventually_gt_atTop (0:ℕ),hMt,hH.eventually (Iio_mem_nhds hη2)] with n hn htail hHn
  let S := {w | M<‖(n:ℝ)*(m.estimate n w).2.2‖}
  have hsub : {w | candidate s m n w∉Disc2BurrUnique.domain R ∨
      R<‖(n:ℝ)*a*(m.estimate n w).2.2‖}⊆S∪(H n)ᶜ := by
    intro w hw
    by_contra H'
    simp only [mem_union,mem_compl_iff,not_or,not_not] at H'
    have hgood := H'.2
    let p := m.estimate n w
    let d : Fin n→ℝ := fun i ↦ s.obs i w
    have hp := hgood.1.1
    have hfit := hgood.1.2
    have hnR : (0:ℝ)<n := by exact_mod_cast hn
    have hA : p.1≤2*a := by
      have H := hgood.2
      change ‖p.1-a‖<a at H
      rw [Real.norm_eq_abs] at H
      linarith [(abs_lt.mp H).2]
    have hwidth : (n:ℝ)*p.2.2≤M := by
      have H : ‖(n:ℝ)*p.2.2‖≤M := le_of_not_gt H'.1
      exact (le_abs_self _).trans (by simpa only [Real.norm_eq_abs] using H)
    have hwR : (n:ℝ)*a*p.2.2≤R := by
      have H := mul_le_mul_of_nonneg_left hwidth ha.le
      nlinarith only [H,(le_max_right 1 (a*M)).trans hR]
    have hmem := physical_mem hn ha d hp hA hfit hwR
    have hnorm : ‖(n:ℝ)*a*p.2.2‖≤R := by
      rw [Real.norm_eq_abs,abs_of_nonneg (mul_nonneg (mul_nonneg hnR.le ha.le) hp.2.1)]
      exact hwR
    rcases hw with h|h
    · exact h hmem
    · exact not_lt_of_ge hnorm h
  calc
    _≤P (S∪(H n)ᶜ) := measure_mono hsub
    _≤P S+P (H n)ᶜ := measure_union_le _ _
    _<η/2+η/2 := ENNReal.add_lt_add htail hHn
    _=η := ENNReal.add_halves _

/-- Uniform tightness of the Poisson window maximizers, derived from
finite global optimizer tightness and the actual window limit.
This avoids a second, independent stochastic width-tail calculation. -/
theorem limit_windows_tight (ha : 0<a) (s : IIDSample P (expMeasure a)) (m : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {w | ¬fitEvent s m n w}) atTop (𝓝 0)) :
    ∀ η>0,∃ r>0,∀ R≥r,∀ hR : 0<R,
      stdExpSpace {x | r<(selector R (Disc2BurrCriterion.poissonPath R hR x)).val.2}≤η := by
  intro η hη
  obtain ⟨r,hr,hb⟩ := window_membership ha s m hf η hη
  refine ⟨r,hr,?_⟩
  intro R hR hR'
  have h := (window_raw_limit ha s m hf hR').continuous_comp
    (continuous_subtype_val.snd.comp continuous_fst.fst)
  have hopen : IsOpen (Ioi r) := isOpen_Ioi
  have H := ProbabilityMeasure.le_liminf_measure_open_of_tendsto h.tendsto hopen
  -- use the same tightness bound at the smaller radius r, even when
  -- the fitted window has radius R.
  have hsample : ∀ᶠ n in atTop,
      (P.map (fun w ↦ (window R s m n w).val.2)) (Ioi r)≤η := by
    filter_upwards [hb r le_rfl] with n hn
    have hm : AEMeasurable (fun w ↦ (window R s m n w).val.2) P := measurable_subtype_coe.snd.comp_aemeasurable (window_meas R s m n)
    rw [Measure.map_apply_of_aemeasurable hm measurableSet_Ioi]
    refine (measure_mono (t:={w | candidate s m n w∉Disc2BurrUnique.domain r ∨
      r<‖(n:ℝ)*a*(m.estimate n w).2.2‖}) ?_).trans hn.le
    intro w hw
    by_contra H'
    simp only [mem_setOf_eq,not_or,not_not,not_lt] at H'
    have hmem : candidate s m n w∈Disc2BurrUnique.domain R := by
      rcases H'.1 with hh|hh
      · exact Or.inl hh
      · exact Or.inr ⟨hh.1,hh.2.1,hh.2.2.trans hR⟩
    have hw' : window R s m n w=⟨rechart (candidate s m n w),rechart_mem hmem⟩ := by simp [window,hmem]
    change r<(window R s m n w).val.2 at hw
    rw [hw'] at hw
    change r<(n:ℝ)*a*(m.estimate n w).2.2 at hw
    exact (not_lt_of_ge (H'.2)) (hw.trans_le (le_abs_self _))
  have hlim : liminf (fun n ↦ (P.map (fun w ↦ (window R s m n w).val.2)) (Ioi r)) atTop≤η :=
    liminf_le_of_frequently_le hsample.frequently
  have hM : Measurable (fun x ↦ (selector R (Disc2BurrCriterion.poissonPath R hR' x)).val.2) :=
    measurable_subtype_coe.snd.comp ((selector_meas R).comp (Disc2BurrCriterion.poissonPath_meas R hR'))
  have he : (jointLaw.map (fun z : (ℕ→ℝ)×ℝ ↦ (selector R (Disc2BurrCriterion.poissonPath R hR' z.1)).val.2)) (Ioi r)=
      stdExpSpace {x | r<(selector R (Disc2BurrCriterion.poissonPath R hR' x)).val.2} := by
    rw [show (fun z : (ℕ→ℝ)×ℝ ↦ (selector R (Disc2BurrCriterion.poissonPath R hR' z.1)).val.2)=
      (fun x ↦ (selector R (Disc2BurrCriterion.poissonPath R hR' x)).val.2) ∘ Prod.fst by rfl,
      ← Measure.map_map hM measurable_fst,Disc2BurrCompactJoint.jointLaw]
    simp only [Measure.map_fst_prod,measure_univ,one_smul]
    rw [Measure.map_apply hM measurableSet_Ioi]
    rfl
  rw [← he]
  exact H.trans hlim

#print axioms limit_windows_tight
end Asymptotics.Disc2BurrFitLimit
end
