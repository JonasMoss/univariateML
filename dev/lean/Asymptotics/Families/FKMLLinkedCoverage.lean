module

public import Asymptotics.Families.FKMLLinkedEqual
public import Asymptotics.Families.FKMLLinkedLR
public import Asymptotics.Families.FKMLCrossCoverage
import all Asymptotics.Families.FKMLProfileCoverage
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Inversion with a single free physical coordinate in fractional FKML

The law of the lost endpoint gain uses the same two paths as the full fit.
At a rate tie this retains their linked maximum. In every case adding the
independent two-dimensional Gaussian contribution removes all atoms.

## Deviations
Both shapes are specified and in (1/2,1). The results concern coverage
at each fixed truth in left-gap coordinates. There is no uniform limit
through a rate tie and no claim of connected confidence sets.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.Endpoint Asymptotics.FKMLHeld
open Asymptotics.FKMLProfile Asymptotics.Inference
namespace Asymptotics.FKMLLinked

attribute [local instance] poissonLaw_probability

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {loc : Bool} {Q T : ℕ → Ω → Chart}

def pathsLaw (t r : ℝ) : Measure Paths :=
  (poissonLaw (1/t)).prod (poissonLaw (1/r))

instance pathsProbability (t r : ℝ) : IsProbabilityMeasure (pathsLaw t r) := by
  unfold pathsLaw
  infer_instance

def lost (loc : Bool) (t r : ℝ) (z : Paths) : ℝ :=
  if t = r then
    (peak (1/t) z.1).2 + (peak (1/t) z.2).2 - gain (1/t) (ratio loc t t) z
  else if r < t then (peak (1/r) z.2).2 else (peak (1/t) z.1).2

private theorem lost_meas (loc : Bool) (ht : t ∈ Frac) (hr : r ∈ Frac) :
    AEMeasurable (lost loc t r) (pathsLaw t r) := by
  have left : AEMeasurable (fun z : Paths ↦ (peak (1/t) z.1).2) (pathsLaw t r) :=
    (FKMLFractional.peak_measurable (exponent ht).1 (exponent ht).2).snd.comp_quasiMeasurePreserving
      Measure.quasiMeasurePreserving_fst
  have right : AEMeasurable (fun z : Paths ↦ (peak (1/r) z.2).2) (pathsLaw t r) :=
    (FKMLFractional.peak_measurable (exponent hr).1 (exponent hr).2).snd.comp_quasiMeasurePreserving
      Measure.quasiMeasurePreserving_snd
  unfold lost
  by_cases he : t = r
  · subst r
    simp only [↓reduceIte]
    exact (left.add right).sub
      (peak_measurable (exponent ht).1 (exponent ht).2 (ratio_ne ht ht loc)).snd
  by_cases h : r < t
  · simpa only [he, h, ↓reduceIte] using right
  · simpa only [he, h, ↓reduceIte] using left

def reference (loc : Bool) (t r : ℝ) : Measure ℝ :=
  (((pathsLaw t r).map (lost loc t r)).prod (chiSquareLaw 2)).map FKMLCross.combine

private theorem combine_meas : Measurable FKMLCross.combine := by
  unfold FKMLCross.combine
  fun_prop

theorem reference_probability (loc : Bool) (ht : t ∈ Frac) (hr : r ∈ Frac) :
    IsProbabilityMeasure (reference loc t r) := by
  have : IsProbabilityMeasure ((pathsLaw t r).map (lost loc t r)) :=
    (Measure.isProbabilityMeasure_map_iff (lost_meas loc ht hr)).mpr inferInstance
  exact (Measure.isProbabilityMeasure_map_iff combine_meas.aemeasurable).mpr inferInstance

theorem reference_atomless (loc : Bool) (t r x : ℝ) : reference loc t r {x} = 0 := by
  unfold reference
  rw [Measure.map_apply combine_meas (measurableSet_singleton _),
    Measure.prod_apply (combine_meas (measurableSet_singleton _))]
  have he (y : ℝ) : Prod.mk y ⁻¹' (FKMLCross.combine ⁻¹' {x}) = {x - 2*y} := by
    ext z
    simp [FKMLCross.combine, eq_sub_iff_add_eq]
  simp_rw [he, chi_atomless (show 0 < 2 by decide)]
  exact lintegral_zero

def limit (loc : Bool) (t r : ℝ) (z : Experiment) :=
  2 * (quadratic t r z.2.2 + lost loc t r (z.1,z.2.1))

theorem reference_eq (loc : Bool) (ht : t ∈ Frac) (hr : r ∈ Frac) :
    (experimentLaw t r).map (limit loc t r) = reference loc t r := by
  have hm : Measurable (FKMLProfile.loss t r 0) := by
    unfold FKMLProfile.loss FKMLProfile.project quadratic
    fun_prop
  have hG := loss_law ht hr 0
  rw [ite_eq_left rfl] at hG
  let g := Prod.map (lost loc t r) (FKMLProfile.loss t r 0)
  let f : Experiment → Paths × V := MeasurableEquiv.prodAssoc.symm
  have hf : Measurable f := MeasurableEquiv.prodAssoc.symm.measurable
  have he : (experimentLaw t r).map f =
      (pathsLaw t r).prod (multivariateGaussian 0 (info t r)⁻¹) :=
    (measurePreserving_prodAssoc (poissonLaw (1/t)) (poissonLaw (1/r))
      (multivariateGaussian 0 (info t r)⁻¹)).symm.map_eq
  have hg : AEMeasurable g ((experimentLaw t r).map f) := by
    rw [he]
    exact AEMeasurable.prodMk
      ((lost_meas loc ht hr).comp_quasiMeasurePreserving Measure.quasiMeasurePreserving_fst)
      (hm.comp measurable_snd).aemeasurable
  have hg' := hg.comp_aemeasurable hf.aemeasurable
  unfold reference
  rw [← hG, Measure.map_prod_map_of_aemeasurable _ _ (lost_meas loc ht hr) hm.aemeasurable,
    ← he, AEMeasurable.map_map_of_aemeasurable hg hf.aemeasurable,
    AEMeasurable.map_map_of_aemeasurable combine_meas.aemeasurable hg']
  congr 1
  funext z
  simp [limit, FKMLCross.combine, g, f, MeasurableEquiv.prodAssoc,
    FKMLProfile.loss, FKMLProfile.project, project_fixed]
  ring

theorem calibrated (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Maximizes (leftGaps s t r) Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hf : Held s t r (restricted loc t r) T) :
    letI := reference_probability loc ht hr
    TendstoInDistribution (statistic s t r Q T) atTop id (fun _ ↦ P) (reference loc t r) := by
  let := reference_probability loc ht hr
  have hlim : TendstoInDistribution (statistic s t r Q T) atTop
      (limit loc t r) (fun _ ↦ P) (experimentLaw t r) := by
    by_cases he : t = r
    · subst r
      unfold limit
      simpa only [lost, ↓reduceIte, loss] using equal_profile s ht hm h hn hf
    have hne := profile s ht hr he hm h hn hf
    have eq : limit loc t r = FKMLCross.lrLimit t r (decide (r < t)) (decide (t < r)) := by
      funext z
      rcases lt_or_gt_of_ne he with hl|hl <;>
        simp [limit, lost, he, hl, hl.not_gt, FKMLCross.lrLimit, FKMLCross.keep]
    rw [eq]
    exact hne
  refine ⟨hlim.forall_aemeasurable,aemeasurable_id,?_⟩
  simpa only [Measure.map_id,reference_eq loc ht hr] using hlim.tendsto

def criticalValue (loc : Bool) (t r p : ℝ) : ℝ := by
  classical
  exact if h : t ∈ Frac ∧ r ∈ Frac then
    quantile ⟨reference loc t r, reference_probability loc h.1 h.2⟩ p else 0

/-- The first coordinate specifies the held physical coefficient, the two
remaining coordinates specify the shapes. True means location is free. -/
def atValue (loc : Bool) (v : ℝ × Pair) : Set Chart :=
  {q | q.2 = v.2 ∧ if loc then q.1.2 = v.1 else q.1.1 = v.1}

def target (loc : Bool) (t r : ℝ) : ℝ × Pair :=
  ((if loc then t else 1), t, r)

theorem at_truth (loc : Bool) (t r : ℝ) :
    atValue loc (target loc t r) = restricted loc t r := by
  cases loc <;> rfl

def confidenceSet {ν : Measure ℝ} (sample : IIDSample P ν) (loc : Bool) (p : ℝ)
    (n : ℕ) (w : Ω) : Set (ℝ × Pair) :=
  {v | (v.2.1 ∈ Frac ∧ v.2.2 ∈ Frac) ∧ ∃ q ∈ domain, q ∈ atValue loc v ∧ ∀ y ∈ domain,
    extendedTotal sample logE n w y ≤
      extendedTotal sample logE n w q + ↑(criticalValue loc v.2.1 v.2.2 p / 2)}

theorem accept_iff (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {T : ℕ → Ω → Chart} (h : Maximizes (leftGaps s t r) Q)
    (hf : Held s t r (restricted loc t r) T) (p : ℝ) :
    ∀ᶠ i in highProbability P, target loc t r ∈
      confidenceSet (leftGaps s t r) loc p i.1 i.2 ↔
      statistic s t r Q T i.1 i.2 ≤ criticalValue loc t r p := by
  let c := criticalValue loc t r p
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have htq := toChart_true ht0 hr0
  have hmem := mem_of_mem_nhds (localSet_mem ht hr)
  filter_upwards [h,hf,gain_eq_global s ht hr h,
    FKMLHeld.restricted_gain_eq s ht hr (mem loc t r) hf] with i hu hv ha hb
  have he : extendedTotal (leftGaps s t r) logE i.1 i.2 (Q i.1 i.2) ≤
      extendedTotal (leftGaps s t r) logE i.1 i.2 (T i.1 i.2) + ↑(c / 2) ↔
      statistic s t r Q T i.1 i.2 ≤ c := by
    rw [ha,hb,chart_sum s ht0 hr0 (htq.symm ▸ hmem) (by rw [htq]),
      ← EReal.coe_add,← EReal.coe_add,← EReal.coe_add,EReal.coe_le_coe_iff]
    unfold statistic
    constructor <;> intro hle <;> linarith only [hle]
  rw [← he]
  simp only [confidenceSet,at_truth,mem_ofPred_eq]
  simp only [target,ht,hr,true_and]
  constructor
  · rintro ⟨q,hq,hc,hall⟩
    exact (hall _ hu.1).trans (add_le_add_left (hv.2 (show q ∈ domain ∩
      restricted loc t r from ⟨hq,hc⟩)) _)
  · intro hle
    exact ⟨_,hv.1.1,hv.1.2,fun _ hy ↦ (hu.2 hy).trans hle⟩

theorem coverage (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (loc : Bool) {p : ℝ} (hp : 0 < p) (hp1 : p < 1) :
    Tendsto (fun n ↦ P.real {w | target loc t r ∈
      confidenceSet (leftGaps s t r) loc p n w}) atTop (𝓝 p) := by
  obtain ⟨m,_,hu,_⟩ := exists_global_mle s ht hr
  obtain ⟨f,hf⟩ := FKMLHeld.selection s ht hr (closed loc t r) (mem loc t r)
  have hv : Held s t r (restricted loc t r) f.estimate := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [hf] with w hw using hw n hn
  let c := criticalValue loc t r p
  let := reference_probability loc ht hr
  have hl := calibrated s ht hr (fun n ↦ (m.measurable_estimate n).aemeasurable) hu
    (fun n ↦ (f.measurable_estimate n).aemeasurable) hv
  refine transfer (B := fun n ↦ {w | statistic s t r m.estimate f.estimate n w ≤ c})
    (accept_iff s ht hr hu hv p) ?_
  let L : ProbabilityMeasure ℝ := ⟨reference loc t r,inferInstance⟩
  have hc : (reference loc t r).real (Iic c) = p := by
    have he := cdf_quantile L hp hp1 (continuous_cdf_of_atomless L (reference_atomless loc t r))
    rw [cdf_eq_real] at he
    unfold c criticalValue
    rw [dite_eq_left (And.intro ht hr)]
    exact he
  have hu' : TendstoInMeasure P (fun (_ : ℕ) (_ : Ω) ↦ c) atTop (fun _ ↦ c) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  have hb := moving_upper hl hu' (fun _ ↦ aemeasurable_const) (reference_atomless loc t r c)
  exact hc ▸ hb

theorem coverage_event (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (loc : Bool) (p : ℝ) {n : ℕ} (hn : 3 ≤ n) :
    NullMeasurableSet {w | target loc t r ∈
      confidenceSet (leftGaps s t r) loc p n w} P := by
  obtain ⟨m,hm,_,_⟩ := exists_global_mle s ht hr
  obtain ⟨f,hf⟩ := FKMLHeld.selection s ht hr (closed loc t r) (mem loc t r)
  let c := criticalValue loc t r p
  have ha := total_measurable (leftGaps s t r) n (m.measurable_estimate n)
    (hm.mono fun _ h ↦ (h n hn).1)
  have hb := total_measurable (leftGaps s t r) n (f.measurable_estimate n)
    (hf.mono fun _ h ↦ (h n hn).1.1)
  refine (nullMeasurableSet_le ha (hb.add_const (↑(c / 2) : EReal))).congr ?_
  filter_upwards [hm,hf] with w hw hw'
  obtain ⟨hu,hm'⟩ := hw n hn
  obtain ⟨hv,hf'⟩ := hw' n hn
  simp only [confidenceSet,at_truth,mem_ofPred_eq]
  simp only [target,ht,hr,true_and]
  constructor
  · intro h
    exact ⟨_,hv.1,hv.2,fun _ hy ↦ (hm' hy).trans h⟩
  · rintro ⟨q,hq,hc,hall⟩
    exact (hall _ hu).trans (add_le_add_left (hf' (show q ∈ domain ∩
      restricted loc t r from ⟨hq,hc⟩)) _)

end Asymptotics.FKMLLinked
