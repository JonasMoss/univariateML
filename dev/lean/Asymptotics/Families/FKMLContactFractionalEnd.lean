module

public import Asymptotics.Families.FKMLContactCriticalEnd
public import Asymptotics.Families.FKMLContactShapeFractional
public import Asymptotics.Families.FKMLContactFractionalFit
import all Asymptotics.Families.FKMLContactGapFractionalRoot
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A single empirical root for FKML fractional contact fits

Strict decrease of the pole score relates an accurate fit to the exact
empirical root. Every correct mask has the same projected endpoint
limit as at criticality, with the root replacing the normal score.

## Deviations
Left contact and opposite shape strictly between one half and one.
This step controls horizontal displacement only.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLRegular Asymptotics.FKMLGlobal
open Asymptotics.Face Asymptotics.Threshold Asymptotics.Endpoint
open Asymptotics.FKMLJoint (Pair)
namespace Asymptotics.FKMLContact

open Asymptotics.FKMLContact.Vector (active anchor witness witness_bound)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f : Free} {Q : ℕ → Ω → Chart} {L : Filter (ℕ × Ω)}

attribute [local instance] poissonLaw_probability

theorem accurate_close (ht : t ∈ Ioo (1 / 2 : ℝ) 1) {Y : ℕ → Ω → ℝ}
    (ha : ∀ ε > (0 : ℝ), ∀ᶠ i in highProbability P,
      Accurate (rightGaps s 1 t) i.1 i.2 (Y i.1 i.2) ε) :
    Tendsto (fun i ↦ Y i.1 i.2 - empiricalRoot s t i.1 i.2) (highProbability P) (𝓝 0) := by
  have ht₀ : 0 < t := by linarith [ht.1]
  have hα := sub_pos.mpr ((one_lt_div ht₀).mpr ht.2)
  rw [Metric.tendsto_nhds]
  intro δ hδ
  apply highProbability_of_bounded (empirical_tight s ht)
  intro B hB
  let ε := (1/t-1)*δ/(B*(B+δ))
  rw [empiricalRoot_eq s ht]
  filter_upwards [ha ε (by unfold ε; positivity),
    highProbability_atTop P (eventually_gt_atTop (0:ℕ))] with i hi hn hb
  let g := rightGaps s 1 t
  let z := fractionalFit s ht i.1 i.2
  let y := Y i.1 i.2
  let r := (i.1:ℝ)^t
  let D := Edge.score (gapLaw t 1) (1/t) r i.1 (fun k ↦ g.obs k i.2)
  have hf : 0 < i.1 := hn
  obtain ⟨hz,hs⟩ := poleFit_spec ⟨ht₀,ht.2⟩ (by constructor <;> norm_num) g hf i.2
  unfold Accurate at hi
  rw [rate] at hi hz hs
  change D z = 0 at hs
  have hy : |D y| < ε := hi.2
  obtain ⟨j,hj,he⟩ := Finset.exists_mem_eq_inf'
    (Finset.nonempty_range_iff.mpr hf.ne') (fun j ↦ g.obs j i.2)
  have hmin : r*g.obs j i.2 + z ≤ B := by
    rw [← he]
    have hh : r*sampleMin g i.1 i.2 + z ≤ B := (le_abs_self _).trans hb
    rw [sampleMin,dite_eq_left (Finset.nonempty_range_iff.mpr hf.ne')] at hh
    exact hh
  rw [Real.dist_eq,sub_zero]
  by_contra! hd
  have hl : ε*|y-z| ≤ (z-y)*D y := by
    rw [← sub_zero (D y),← hs]
    unfold D Edge.score
    rw [sub_sub_sub_cancel_right,← mul_sub]
    exact score_drift hα hz hi.1 (Finset.mem_range.mp hj) hmin hδ hd
  refine (not_lt.mpr hl) ((le_abs_self _).trans_lt ?_)
  rw [abs_mul,abs_sub_comm,mul_comm]
  exact mul_lt_mul_of_pos_right hy (hδ.trans_le hd)

private theorem fractional_clipped {a : Bool} (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t (pairMask a) Q) (hl : L ≤ highProbability P) {u : ℝ}
    (hu : Tendsto (fun i ↦ empiricalRoot s t i.1 i.2) L (𝓝 u)) :
    Tendsto (fun i ↦ scaledEnd t Q i.1 i.2) L (𝓝 (gainEnd (pairMask a) u)) := by
  have ht' : t ∈ Ico (1/2:ℝ) 1 := ⟨ht.1.le,ht.2⟩
  refine clipped_end s ht' h hl hu
    (boundedInProbability_of_limit ((empirical_joint s ht).continuous_comp continuous_fst)) ?_
  intro ε hε
  apply highProbability_of_bounded (empirical_tight s ht)
  intro B hB
  have htight := boundedInProbability_of_limit
    ((empirical_joint s ht).continuous_comp continuous_snd)
  have hd := half_pos hε
  obtain ⟨b,hb,hdrift⟩ := empirical_drift s ht hd hB
  have hh := profile_close s ht' hm h (Z:=empiricalRoot s t) htight hd hb
  filter_upwards [hh,hdrift] with i hi hroot hbound
  simp only [profileRate,ite_eq_right ht.1.ne',two_mul,add_halves] at hi ⊢
  exact hi hroot.1 (hroot.2 ((le_abs_self _).trans hbound))

private theorem fractional_physical (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t locScale Q) (hl : L ≤ highProbability P) {m u : ℝ}
    (hg : Tendsto (fun i ↦ spacing s t i.1 i.2) L (𝓝 m))
    (hu : Tendsto (fun i ↦ empiricalRoot s t i.1 i.2) L (𝓝 u)) :
    Tendsto (fun i ↦ scaledEnd t Q i.1 i.2) L (𝓝 u) := by
  have ht' : t ∈ Ico (1/2:ℝ) 1 := ⟨ht.1.le,ht.2⟩
  apply triple_end s ht' hm h rfl hl hg
  refine (add_error ((accurate_close s ht (Y:=locScaleShift s t Q)
    (loc_scale_accurate s ht hm h)).mono_left hl) hu).congr' ?_
  filter_upwards [(in_mask s h).filter_mono hl] with i hi
  rw [profileRate,ite_eq_right ht.1.ne',locScaleShift,tripleShift,hi.2.2.2.2 rfl]
  have ht₀ : 0 < t := by linarith [ht.1]
  field_simp
  ring

private theorem fractional_held (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t oppositeOnly Q) (hl : L ≤ highProbability P) {u : ℝ}
    (hu : Tendsto (fun i ↦ empiricalRoot s t i.1 i.2) L (𝓝 u)) :
    Tendsto (fun i ↦ scaledEnd t Q i.1 i.2) L (𝓝 u) := by
  have hh := add_error ((accurate_close s ht (Y:=FKMLMixed.scaledShift true (trueParam 1 t) Q)
    (fractional_opposite_accurate s ht hm h)).mono_left hl) hu
  refine hh.congr fun i ↦ ?_
  rw [FKMLMixed.scaledShift,shift_identity (by linarith [ht.1]),scaledEnd,profileRate,
    ite_eq_right ht.1.ne']
  rfl

theorem fractional_end_limit (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hl : L ≤ highProbability P) {m u : ℝ}
    (hg : Tendsto (fun i ↦ spacing s t i.1 i.2) L (𝓝 m))
    (hu : Tendsto (fun i ↦ empiricalRoot s t i.1 i.2) L (𝓝 u)) :
    Tendsto (fun i ↦ scaledEnd t Q i.1 i.2) L (𝓝 (gainEnd f u)) := by
  have ht' : t ∈ Ico (1/2:ℝ) 1 := ⟨ht.1.le,ht.2⟩
  refine gain_end_cases s ht' hm h hl u hg ?_ ?_ ?_ ?_ ?_ ?_ ?_ ?_
  · exact fun ho ↦ fractional_held s ht hm ho hl hu
  · exact fun _ hp ↦ fractional_clipped s ht hm hp hl hu
  · intro hr
    simp only [profileRate,ite_eq_right ht.1.ne']
    exact add_error ((accurate_close s ht (Y:=fun n w ↦ (n:ℝ)^t*oppositeShift s t Q n w)
      (fractional_of_relative s ht (opposite_pole s ht' hm hr))).mono_left hl) hu
  · intro hs
    simp only [profileRate,ite_eq_right ht.1.ne']
    exact add_error ((accurate_close s ht (Y:=fun n w ↦ (n:ℝ)^t*scaleOppositeShift s t Q n w)
      (fractional_of_relative s ht (scale_opposite_relative s ht' hm hs))).mono_left hl) hu
  · exact fun hd ↦ fractional_physical s ht hm hd hl hg hu
  · intro hv
    simp only [profileRate,ite_eq_right ht.1.ne']
    exact add_error ((span_fractional_close s ht hm hv).mono_left hl) hu
  · intro hy
    simp only [profileRate,ite_eq_right ht.1.ne']
    exact add_error ((accurate_close s ht (Y:=fun n w ↦ (n:ℝ)^t*tripleShift s t Q n w)
      (Fast.fractional_accurate s ht hm hy (Fast.equation s ht' hm hy))).mono_left hl) hu
  intro g hb ha ho hf
  simp only [scaledEnd,profileRate,ite_eq_right ht.1.ne']
  exact add_error ((both_fractional_close s ht hm hb ha ho hf).mono_left hl) hu

end Asymptotics.FKMLContact
