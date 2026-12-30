module

public import Asymptotics.Families.FKMLContactGainLimit
public import Asymptotics.Families.FKMLContactFreeTight
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Pinned physical coordinates in FKML contact likelihoods

The contact gap is negligible at the opposite endpoint rate. If the
contact shape cannot move, the location and scale therefore agree to
this order. A held location or scale converts this into an explicit
bound on the opposite displacement.

## Deviations
Left contact and a critical or fractional opposite shape, in canonical
units. The filter localizes the first contact spacing.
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

omit [IsProbabilityMeasure P] in
theorem in_mask (h : GlobalFit s t f Q) :
    ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ holds t f := by
  apply highProbability_of_ae
  filter_upwards [eventually_ge_atTop 3] with n hn
  filter_upwards [h] with w hw
  exact (hw n hn).1

theorem fit_converges (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hl : L ≤ highProbability P) :
    Tendsto (fun i ↦ Q i.1 i.2) L (𝓝 ((1,1),1,t)) := by
  exact (highProbability_tendsto (tendstoInMeasure_of_tendsto_ae
    (fun n ↦ (hm n).aestronglyMeasurable)
    (fit_tendsto s ⟨by linarith [ht.1],ht.2.le⟩ h))).mono_left hl

omit [IsProbabilityMeasure P] in
theorem min_negligible (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hl : L ≤ highProbability P)
    {m : ℝ} (hg : Tendsto (fun i ↦ spacing s t i.1 i.2) L (𝓝 m)) :
    Tendsto (fun i ↦ profileRate t i.1*sampleMin (leftGaps s 1 t) i.1 i.2) L (𝓝 0) := by
  have hh := ((profileRate_sublinear ht).comp (size_top hl)).mul hg
  rw [zero_mul] at hh
  refine hh.congr' ?_
  filter_upwards [(size_top hl).eventually (eventually_gt_atTop 0)] with i hi
  simp only [Function.comp_apply, spacing, ← mul_assoc,
    div_mul_cancel₀ _ (by positivity : (i.1:ℝ) ≠ 0)]

theorem pinned_diff (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hl : L ≤ highProbability P)
    {m : ℝ} (hg : Tendsto (fun i ↦ spacing s t i.1 i.2) L (𝓝 m))
    (hf : f.fast = false ∨ active f = false) :
    Tendsto (fun i ↦ profileRate t i.1*((Q i.1 i.2).1.1-(Q i.1 i.2).1.2)) L (𝓝 0) := by
  by_cases hu : active f = true
  · have ha := hf.resolve_right (by simp [hu])
    have ht' : t ∈ Ico (-1:ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
    have hpin := moving_rate s ht' hm h (by simpa [active] using hu)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
      (min_negligible s ht hl hg)
    · filter_upwards [(in_mask s h).filter_mono hl,hpin.filter_mono hl,
        (fixed_nonneg s ht').filter_mono hl, (size_top hl).eventually (profileRate_pos t)]
        with i hi hp he hr
      apply mul_nonneg hr.le
      have hh := hp.2
      rw [edge, hi.2.2.2.1 ha, div_one] at hh
      unfold fixedEdge at he
      linarith
    filter_upwards [(in_mask s h).filter_mono hl,hpin.filter_mono hl,
      (size_top hl).eventually (profileRate_pos t)] with i hi hp hr
    apply mul_le_mul_of_nonneg_left _ hr.le
    have hh := hp.1
    rw [edge, hi.2.2.2.1 ha, div_one] at hh
    exact sub_nonneg.mp hh
  obtain ⟨hloc,hscale⟩ : f.loc = false ∧ f.scale = false := by simpa [active] using hu
  refine tendsto_const_nhds.congr' ?_
  filter_upwards [(in_mask s h).filter_mono hl] with i hi
  simp [hi.2.1 hloc, hi.2.2.1 hscale]

omit [IsProbabilityMeasure P] in
theorem held_shift (ht : 0 < t) {q : Chart} (hq : q ∈ holds t f)
    (hb : f.slow = false) (hu : f.loc = false ∨ f.scale = false) :
    bothShift t q = (if f.loc then t else -1)*(q.1.1-q.1.2) := by
  unfold bothShift
  rw [hq.2.2.2.2 hb]
  cases hm : f.loc
  · rw [hq.2.1 hm]
    simp only [Bool.false_eq_true, ↓reduceIte]
    field_simp
    ring
  rw [hq.2.2.1 (hu.resolve_left (by simp [hm]))]
  simp only [↓reduceIte]
  field_simp
  ring

theorem pinned_end (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hl : L ≤ highProbability P)
    {m : ℝ} (hg : Tendsto (fun i ↦ spacing s t i.1 i.2) L (𝓝 m))
    (hf : f.fast = false ∨ active f = false) (hb : f.slow = false)
    (hu : f.loc = false ∨ f.scale = false) :
    Tendsto (fun i ↦ scaledEnd t Q i.1 i.2) L (𝓝 0) := by
  have hh := (pinned_diff s ht hm h hl hg hf).const_mul (if f.loc then t else -1)
  rw [mul_zero] at hh
  refine hh.congr' ?_
  filter_upwards [(in_mask s h).filter_mono hl] with i hi
  rw [scaledEnd,held_shift (by linarith [ht.1]) hi hb hu,mul_left_comm]

theorem root_diff (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hl : L ≤ highProbability P)
    {m z : ℝ} (hg : Tendsto (fun i ↦ spacing s t i.1 i.2) L (𝓝 m))
    (hz : Tendsto (fun i ↦ scaledEnd t Q i.1 i.2) L (𝓝 z))
    (hf : f.fast = false ∨ active f = false ∨
      (f.slow = false ∧ (f.loc = false ∨ f.scale = false))) :
    Tendsto (fun i ↦ √(i.1:ℝ)*((Q i.1 i.2).1.1-(Q i.1 i.2).1.2)) L (𝓝 0) := by
  by_cases hd : f.fast = false ∨ active f = false
  · exact slower (X:=fun n w ↦ (Q n w).1.1-(Q n w).1.2) ht hl (pinned_diff s ht hm h hl hg hd)
  obtain ⟨hb,hu⟩ := show f.slow = false ∧ (f.loc = false ∨ f.scale = false) from by tauto
  have ht₀ : 0 < t := by linarith [ht.1]
  have hc : (if f.loc then t else -1) ≠ 0 := by split <;> linarith
  have hh := (slower (X:=fun n w ↦ bothShift t (Q n w)) ht hl hz).div_const
    (if f.loc then t else -1)
  rw [zero_div] at hh
  refine hh.congr' ?_
  filter_upwards [(in_mask s h).filter_mono hl] with i hi
  rw [held_shift ht₀ hi hb hu, mul_left_comm, mul_div_cancel_left₀ _ hc]

theorem root_left_zero (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hl : L ≤ highProbability P)
    {m z : ℝ} (hg : Tendsto (fun i ↦ spacing s t i.1 i.2) L (𝓝 m))
    (hz : Tendsto (fun i ↦ scaledEnd t Q i.1 i.2) L (𝓝 z))
    (hf : f.fast = false ∨ active f = false ∨
      (f.slow = false ∧ (f.loc = false ∨ f.scale = false))) :
    Tendsto (fun i ↦ (scaledShapes s t f Q i.1 i.2).1) L (𝓝 0) := by
  let e := fun i : ℕ × Ω ↦ anchor s t f i.1 i.2
  have hd := root_diff s ht hm h hl hg hz hf
  have he := edge_slow s ht f hl
  have he' : Tendsto e L (𝓝 0) := by
    apply unscale (r:=fun i ↦ √(i.1:ℝ)) (A:=0) (sqrt_top hl)
    simp only [sub_zero]
    exact he
  have hd' := (fit_converges s ht hm h hl).fst_nhds.fst_nhds.sub he'
  have hh := (he.sub hd).div hd' (by norm_num)
  rw [sub_self, zero_div] at hh
  refine hh.congr' ?_
  filter_upwards [(witness_bound s ⟨by linarith [ht.1],ht.2⟩ hm h).filter_mono hl,
    hd'.eventually_ne (by norm_num : (1:ℝ)-0 ≠ 0)] with i hi hi'
  obtain ⟨_,_,ha,hE,hq,_⟩ := hi
  let y := witness s t f i.1 i.2 (Q i.1 i.2)
  change (y.2.1) ≥ 1/2 at ha
  change y.1.1-y.1.2/y.2.1 = e i at hE
  rw [show (Q i.1 i.2).1 = y.1 from hq.symm] at hi'
  have ha' : y.2.1 ≠ 0 := by linarith
  have hE' : (y.1.1-e i)*y.2.1 = y.1.2 := (eq_div_iff ha').mp (by linarith)
  change (_ - √(i.1:ℝ)*(_-_))/(_ - e i) = √(i.1:ℝ)*(y.2.1-1)
  rw [show (Q i.1 i.2).1 = y.1 from hq.symm, div_eq_iff hi']
  change √(i.1:ℝ)*e i - _ = _
  linear_combination -√(i.1:ℝ) * hE'

theorem root_right_zero (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hl : L ≤ highProbability P)
    {m z : ℝ} (hg : Tendsto (fun i ↦ spacing s t i.1 i.2) L (𝓝 m))
    (hz : Tendsto (fun i ↦ scaledEnd t Q i.1 i.2) L (𝓝 z))
    (hf : f.slow = false ∨ ((f.fast = false ∨ active f = false) ∧
      (f.loc = false ∨ f.scale = false))) :
    Tendsto (fun i ↦ (scaledShapes s t f Q i.1 i.2).2) L (𝓝 0) := by
  rcases hf with hb|⟨hd,hu⟩
  · refine tendsto_const_nhds.congr' ?_
    filter_upwards [(in_mask s h).filter_mono hl] with i hi
    simp [scaledShapes,hi.2.2.2.2 hb]
  have hr := root_diff s ht hm h hl hg hz (by tauto)
  have hb := (fit_converges s ht hm h hl).snd_nhds.snd_nhds
  have hH := slower (X:=fun n w ↦ bothShift t (Q n w)) ht hl hz
  have hC : Tendsto (fun i ↦ if f.loc then t*(Q i.1 i.2).2.2 else -t) L
      (𝓝 (if f.loc then t*t else -t)) := by
    split
    · exact hb.const_mul _
    exact tendsto_const_nhds
  have hh := (hC.mul hr).sub (hb.mul hH)
  rw [mul_zero,mul_zero,sub_self] at hh
  refine hh.congr' ?_
  filter_upwards [(in_mask s h).filter_mono hl, hb.eventually_ne
    (by linarith [ht.1] : t ≠ 0)] with i hi hb'
  simp only [scaledShapes,bothShift]
  split
  · rename_i hl'
    rw [hi.2.2.1 (hu.resolve_left (by simp [hl']))]
    field_simp
    ring
  · rename_i hl'
    rw [hi.2.1 (by simpa using hl')]
    field_simp
    ring

end Asymptotics.FKMLContact
