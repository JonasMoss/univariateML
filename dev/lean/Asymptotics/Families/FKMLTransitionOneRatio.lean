module

public import Asymptotics.Families.FKMLTransitionOneTrack
import all Asymptotics.Families.FKMLTransitionCompetitive
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint laws of the physical parameter error and the likelihood ratio, issue #142 -/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLTransition

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} (ht : t ∈ Ioo c 1)
    {Q : ℕ → Ω → Chart}

namespace Single
variable (k : Single)

def endpointReport (p : Peaks) := ((k.peakData p).1,2*(k.peakData p).2)

include ht in
theorem endpoint_limit (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t k.mask Q) :
    TendstoInDistribution (fun n w ↦ (k.observedRoot t Q n w,(totalRatio s t Q n w).2)) atTop
      (k.endpointReport ∘ bothReport t) (fun _ ↦ P) (experiment t) := by
  have hc : Continuous k.endpointReport := by
    unfold endpointReport peakData
    split <;> fun_prop
  refine limit_of_sub_tendstoInMeasure ((both_limit s ht).continuous_comp hc) ?_ ?_
  · intro n
    have hm' := total_measurable s ht hm h n
    refine AEMeasurable.prodMk ?_ hm'.snd
    unfold observedRoot active
    split
    · exact hm'.fst.fst.fst
    exact hm'.fst.fst.snd
  rw [tendstoInMeasure_iff_norm]
  intro δ hd
  have he : ∀ᶠ i in highProbability P,
      ‖(k.observedRoot t Q i.1 i.2,(totalRatio s t Q i.1 i.2).2) -
        k.endpointReport (both s ht i.1 i.2)‖ < δ := by
    filter_upwards [k.track_one s ht hm h hd,k.compare_one s ht hm h hd] with i hx hy
    rw [Prod.norm_def,max_lt_iff]
    exact ⟨hx,hy.2.2⟩
  simpa only [sub_zero,not_lt,Function.comp_apply] using highProbability_iff.mp he

def error (t : ℝ) (n : ℕ) (q : Chart) : Single → ℝ
  | location => (n:ℝ)^t * (q.1.1-1)
  | scale => (n:ℝ)^t * (q.1.2-c)
  | fractional => (n:ℝ)^t * (q.2.2-t)
  | critical => criticalRate n * (q.2.1-c)

def factor (t : ℝ) (q : Chart) : Single → ℝ
  | location => c/t
  | scale => c
  | fractional => -q.2.2
  | critical => -q.2.1

include ht in
theorem error_eq {q : Chart} (n : ℕ) (hq : q ∈ holds t k.mask)
    (ha : 0 < q.2.1) (hb : 0 < q.2.2) :
    error t n q k = k.active (physicalCoords t n q).1 * factor t q k := by
  have ht0 : 0 < t := by linarith [ht.1]
  obtain ⟨_,hl,hs,hf,hg⟩ := hq
  cases k <;> simp [mask] at hl hs hf hg <;>
    simp [error,active,slow,physicalCoords,toChart,factor, *] <;> field_simp <;> ring

def jointReport (t : ℝ) (z : Input) :=
  let r := k.endpointReport (bothReport t z)
  (r.1 * factor t (trueParam c t) k,r.2)

include ht in
theorem ratio_limit (hm : ∀ n, AEMeasurable (Q n) P) (h : GlobalFit s t k.mask Q) :
    TendstoInDistribution (fun n w ↦ (error t n (Q n w) k,(totalRatio s t Q n w).2)) atTop
      (k.jointReport t) (fun _ ↦ P) (experiment t) := by
  have hc := fit_consistent s ht hm h
  have hl := (k.endpoint_limit s ht hm h).continuous_comp_prodMk_of_tendstoInMeasure_const
    (show Continuous (fun x : (ℝ × ℝ) × Chart ↦ (x.1.1 * factor t x.2 k,x.1.2)) by
      cases k <;> simp only [factor] <;> fun_prop) hc hm
  refine limit_of_sub_tendstoInMeasure hl ?_ ?_
  · intro n
    have he : Continuous (fun q ↦ error t n q k) := by cases k <;> simp only [error] <;> fun_prop
    exact (he.measurable.comp_aemeasurable (hm n)).prodMk (total_measurable s ht hm h n).snd
  rw [tendstoInMeasure_iff_norm]
  intro δ hd
  have ha : ∀ᶠ i in highProbability P, Q i.1 i.2 ∈ holds t k.mask := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [h] with w hw using (hw n hn).1
  have hp : ∀ᶠ q in 𝓝 (trueParam c t), 0 < q.2.1 ∧ 0 < q.2.2 :=
    ((isOpen_lt continuous_const continuous_snd.fst).inter
      (isOpen_lt continuous_const continuous_snd.snd)).mem_nhds
        ⟨by norm_num [trueParam],by change 0 < t; linarith [ht.1]⟩
  have he : ∀ᶠ i in highProbability P,
      ‖(error t i.1 (Q i.1 i.2) k,(totalRatio s t Q i.1 i.2).2) -
        (k.observedRoot t Q i.1 i.2 * factor t (Q i.1 i.2) k,(totalRatio s t Q i.1 i.2).2)‖ < δ := by
    filter_upwards [ha,(highProbability_tendsto hc).eventually hp] with i hi hi'
    rw [k.error_eq ht i.1 hi hi'.1 hi'.2,observedRoot,sub_self,norm_zero]
    exact hd
  simpa only [sub_zero,not_lt,Function.comp_apply] using highProbability_iff.mp he

def rightError (t : ℝ) (n : ℕ) (q : Chart) : Single → ℝ
  | location => (n:ℝ)^t * (q.1.1-1)
  | scale => (n:ℝ)^t * (q.1.2-c)
  | fractional => (n:ℝ)^t * (q.2.1-t)
  | critical => criticalRate n * (q.2.2-c)

def reverseReport (p : ℝ × ℝ) : Single → ℝ × ℝ
  | location => (-p.1,p.2)
  | _ => p

include ht in
theorem right_ratio_limit (hm : ∀ n, AEMeasurable (Q n) P) (h : RightFit s t k.mask Q) :
    TendstoInDistribution (fun n w ↦ (rightError t n (Q n w) k,(rightTotalRatio s t Q n w).2))
      atTop (fun z ↦ reverseReport (k.jointReport t z) k) (fun _ ↦ P) (experiment t) := by
  have hl := k.ratio_limit (orientedRight s) ht (reflected_measurable hm) ((right_iff s).mp h)
  have hc : Continuous (fun p ↦ reverseReport p k) := by
    cases k <;> simp only [reverseReport] <;> fun_prop
  refine (hl.continuous_comp hc).congr (fun n ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  filter_upwards [right_total_eq s ht h n] with w hw
  simp only [Function.comp_apply,hw,reflected]
  cases k <;> simp [error,rightError,reverseReport,reflectChart]
  ring

/-- Explicit limits in the physical units of the standardized experiment. -/
theorem reports (t : ℝ) (z : Input) :
    let u := peak (1/t) z.1
    let g := z.2.1
    location.jointReport t z = (c/t*u.1,2*u.2) ∧
    scale.jointReport t z = (c*u.1,2*u.2) ∧
    fractional.jointReport t z = (-t*u.1,2*u.2) ∧
    critical.jointReport t z = (-c*g,g^2) := by
  simp [jointReport,endpointReport,peakData,slow,factor,bothReport,trueParam,mul_comm]
  ring

end Single
end Asymptotics.FKMLTransition
