module

public import Asymptotics.Families.FKMLCrossFit
public import Asymptotics.Families.FKMLHeldCoverage
import all Asymptotics.Families.FKMLProfileCoverage
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Inverting the six FKML likelihood ratios with one shape held

With both physical parameters known the reference law depends only on the
held shape. Its Poisson term is independent of the chi-square term, so the
reference law has no atoms. A single physical hold uses just chi-square.

## Deviations
Coverage is pointwise for fractional truth. Only fractional candidates
for the held shape are considered. The confidence set is a set of physical
parameter pairs and held shape values, ignoring any free physical coordinate.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.Endpoint Asymptotics.FKMLHeld
open Asymptotics.FKMLProfile Asymptotics.Inference
namespace Asymptotics.FKMLCross

attribute [local instance] poissonLaw_probability

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {k : Hold} {l : Bool} {Q : ℕ → Ω → Chart}

def combine (x : Pair) := x.2 + 2 * x.1

private theorem combine_meas : Measurable combine := by unfold combine; fun_prop

def extra (a : ℝ) := (poissonLaw (1/a)).map (fun z ↦ (peak (1/a) z).2)

private theorem extra_meas (ht : t ∈ Frac) :
    AEMeasurable (fun z ↦ (peak (1/t) z).2) (poissonLaw (1/t)) :=
  (peak_measurable (exponent ht).1 (exponent ht).2).snd

def reference (k : Hold) (a : ℝ) : Measure ℝ :=
  match k with
  | .joint => ((extra a).prod (chiSquareLaw 2)).map combine
  | _ => chiSquareLaw 2

theorem reference_probability (k : Hold) (ht : t ∈ Frac) :
    IsProbabilityMeasure (reference k t) := by
  have : IsProbabilityMeasure (extra t) :=
    (Measure.isProbabilityMeasure_map_iff (extra_meas ht)).mpr inferInstance
  cases k
  · exact inferInstanceAs (IsProbabilityMeasure (chiSquareLaw 2))
  · exact inferInstanceAs (IsProbabilityMeasure (chiSquareLaw 2))
  · simp only [reference]
    exact (Measure.isProbabilityMeasure_map_iff combine_meas.aemeasurable).mpr inferInstance

theorem reference_atomless (k : Hold) (a x : ℝ) : reference k a {x} = 0 := by
  have h := chi_atomless (show 0 < 2 by decide)
  cases k
  · exact h x
  · exact h x
  · simp only [reference]
    rw [Measure.map_apply combine_meas (measurableSet_singleton _),
      Measure.prod_apply (combine_meas (measurableSet_singleton _))]
    have he (y : ℝ) : Prod.mk y ⁻¹' (combine ⁻¹' {x}) = {x - 2*y} := by
      ext z
      simp [combine,eq_sub_iff_add_eq]
    simp_rw [he,h]
    exact lintegral_zero

private theorem proj_law (ht : t ∈ Frac) (hr : r ∈ Frac) {a : ℝ} (ha : a ∈ Frac)
    {f : Experiment → PoissonSpace × V} (hf : Measurable f)
    (h : (experimentLaw t r).map f =
      (poissonLaw (1 / a)).prod (multivariateGaussian 0 (info t r)⁻¹)) :
    (experimentLaw t r).map (fun z ↦ 2 * (quadratic t r (f z).2 + (peak (1/a) (f z).1).2)) =
      reference .joint a := by
  have hm : Measurable (loss t r 0) := by unfold loss FKMLProfile.project quadratic; fun_prop
  have hG := loss_law ht hr 0
  rw [ite_eq_left rfl] at hG
  let g := Prod.map (fun z ↦ (peak (1/a) z).2) (loss t r 0)
  have hg : AEMeasurable g ((experimentLaw t r).map f) := by
    rw [h]
    exact ((extra_meas ha).comp_quasiMeasurePreserving Measure.quasiMeasurePreserving_fst).prodMk
      (hm.comp measurable_snd).aemeasurable
  have hg' := hg.comp_aemeasurable hf.aemeasurable
  simp only [reference,extra]
  rw [← hG,Measure.map_prod_map_of_aemeasurable _ _ (extra_meas ha) hm.aemeasurable,
    ← h,AEMeasurable.map_map_of_aemeasurable hg hf.aemeasurable,
    AEMeasurable.map_map_of_aemeasurable combine_meas.aemeasurable hg']
  congr 1
  funext z
  simp [combine,g,loss,FKMLProfile.project,project_fixed]
  ring

theorem reference_eq (ht : t ∈ Frac) (hr : r ∈ Frac) (k : Hold) (l : Bool) :
    (experimentLaw t r).map (lrLimit t r (mobile k l) (mobile k (!l))) =
      reference k (if l then r else t) := by
  cases k
  · exact both_law ht hr
  · exact both_law ht hr
  cases l
  · have he := proj_law ht hr ht (f := Prod.map id Prod.snd)
      (measurable_id.prodMap measurable_snd) (by
        rw [experimentLaw, ← Measure.map_prod_map _ _ measurable_id measurable_snd,
          Measure.map_id,Measure.map_snd_prod,measure_univ,one_smul])
    unfold lrLimit
    simpa [mobile,keep] using he
  · have he := proj_law ht hr hr (f := Prod.snd) measurable_snd (by
        rw [experimentLaw,Measure.map_snd_prod,measure_univ,one_smul])
    unfold lrLimit
    simpa [mobile,keep] using he

def cutoff (k : Hold) (a p : ℝ) : ℝ := by
  classical
  exact if ha : a ∈ Frac then quantile ⟨reference k a,reference_probability k ha⟩ p else 0

def atValue (k : Hold) (l : Bool) (z : Pair × ℝ) : Set Chart :=
  k.atValue z.1 ∩ {q | if l then q.2.2 = z.2 else q.2.1 = z.2}

theorem at_truth (k : Hold) (l : Bool) (t r : ℝ) :
    atValue k l ((1,t),if l then r else t) = model k l t r := by
  unfold atValue model
  rw [Hold.at_truth]
  cases l <;> rfl

def confidenceSet {ν : Measure ℝ} (sample : IIDSample P ν) (k : Hold) (l : Bool) (p : ℝ)
    (n : ℕ) (w : Ω) : Set (Pair × ℝ) :=
  {z | z.2 ∈ Frac ∧ ∃ q ∈ domain, q ∈ atValue k l z ∧ ∀ y ∈ domain,
    extendedTotal sample logE n w y ≤
      extendedTotal sample logE n w q + ↑(cutoff k z.2 p / 2)}

private theorem held_shape (ht : t ∈ Frac) (hr : r ∈ Frac) (l : Bool) :
    (if l then r else t) ∈ Frac := by cases l <;> assumption

theorem accept_iff (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    {T : ℕ → Ω → Chart} (h : Maximizes (leftGaps s t r) Q)
    (hf : Held s t r (model k l t r) T) (p : ℝ) :
    ∀ᶠ i in highProbability P, ((1,t),if l then r else t) ∈
      confidenceSet (leftGaps s t r) k l p i.1 i.2 ↔
      statistic s t r Q T i.1 i.2 ≤ cutoff k (if l then r else t) p := by
  let c := cutoff k (if l then r else t) p
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have htq := toChart_true ht0 hr0
  have hmem := mem_of_mem_nhds (localSet_mem ht hr)
  filter_upwards [h,hf,gain_eq_global s ht hr h,
    FKMLHeld.restricted_gain_eq s ht hr (mem k l t r) hf] with i hu hv ha hb
  have he : extendedTotal (leftGaps s t r) logE i.1 i.2 (Q i.1 i.2) ≤
      extendedTotal (leftGaps s t r) logE i.1 i.2 (T i.1 i.2) + ↑(c / 2) ↔
      statistic s t r Q T i.1 i.2 ≤ c := by
    rw [ha,hb,chart_sum s ht0 hr0 (htq.symm ▸ hmem) (by rw [htq]),
      ← EReal.coe_add,← EReal.coe_add,← EReal.coe_add,EReal.coe_le_coe_iff]
    unfold statistic
    constructor <;> intro hle <;> linarith only [hle]
  rw [← he]
  simp only [confidenceSet,at_truth,mem_ofPred_eq,held_shape ht hr l,true_and]
  constructor
  · rintro ⟨q,hq,hc,hall⟩
    exact (hall _ hu.1).trans (add_le_add_left (hv.2 (show q ∈ domain ∩
      model k l t r from ⟨hq,hc⟩)) _)
  · intro hle
    exact ⟨_,hv.1.1,hv.1.2,fun _ hy ↦ (hu.2 hy).trans hle⟩

theorem coverage (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (k : Hold) (l : Bool) {p : ℝ} (hp : 0 < p) (hp1 : p < 1) :
    Tendsto (fun n ↦ P.real {w | ((1,t),if l then r else t) ∈
      confidenceSet (leftGaps s t r) k l p n w}) atTop (𝓝 p) := by
  obtain ⟨m,_,hu,_⟩ := exists_global_mle s ht hr
  obtain ⟨f,hf⟩ := FKMLHeld.selection s ht hr (closed k l t r) (mem k l t r)
  have hv : Held s t r (model k l t r) f.estimate := by
    apply highProbability_of_ae
    filter_upwards [eventually_ge_atTop 3] with n hn
    filter_upwards [hf] with w hw using hw n hn
  let a := if l then r else t
  let c := cutoff k a p
  have ha : a ∈ Frac := held_shape ht hr l
  let := reference_probability k ha
  have hlim := profile s ht hr (fun n ↦ (m.measurable_estimate n).aemeasurable) hu
    (fun n ↦ (f.measurable_estimate n).aemeasurable) hv
  have hl : TendstoInDistribution (statistic s t r m.estimate f.estimate)
      atTop id (fun _ ↦ P) (reference k a) := by
    refine ⟨hlim.forall_aemeasurable,aemeasurable_id,?_⟩
    simpa only [Measure.map_id,reference_eq ht hr k l] using hlim.tendsto
  refine transfer (B := fun n ↦ {w | statistic s t r m.estimate f.estimate n w ≤ c})
    (accept_iff s ht hr hu hv p) ?_
  let L : ProbabilityMeasure ℝ := ⟨reference k a,inferInstance⟩
  have hc : (reference k a).real (Iic c) = p := by
    have he := cdf_quantile L hp hp1 (continuous_cdf_of_atomless L (reference_atomless k a))
    rw [cdf_eq_real] at he
    unfold c cutoff
    rw [dite_eq_left ha]
    exact he
  have hu' : TendstoInMeasure P (fun (_ : ℕ) (_ : Ω) ↦ c) atTop (fun _ ↦ c) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  have hb := moving_upper hl hu' (fun _ ↦ aemeasurable_const) (reference_atomless k a c)
  exact hc ▸ hb

theorem coverage_event (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (k : Hold) (l : Bool) (p : ℝ) {n : ℕ} (hn : 3 ≤ n) :
    NullMeasurableSet {w | ((1,t),if l then r else t) ∈
      confidenceSet (leftGaps s t r) k l p n w} P := by
  obtain ⟨m,hm,_,_⟩ := exists_global_mle s ht hr
  obtain ⟨f,hf⟩ := FKMLHeld.selection s ht hr (closed k l t r) (mem k l t r)
  let c := cutoff k (if l then r else t) p
  have ha := total_measurable (leftGaps s t r) n (m.measurable_estimate n)
    (hm.mono fun _ h ↦ (h n hn).1)
  have hb := total_measurable (leftGaps s t r) n (f.measurable_estimate n)
    (hf.mono fun _ h ↦ (h n hn).1.1)
  refine (nullMeasurableSet_le ha (hb.add_const (↑(c / 2) : EReal))).congr ?_
  filter_upwards [hm,hf] with w hw hw'
  obtain ⟨hu,hm'⟩ := hw n hn
  obtain ⟨hv,hf'⟩ := hw' n hn
  simp only [confidenceSet,at_truth,mem_ofPred_eq,held_shape ht hr l,true_and]
  constructor
  · intro h
    exact ⟨_,hv.1,hv.2,fun _ hy ↦ (hm' hy).trans h⟩
  · rintro ⟨q,hq,hc,hall⟩
    exact (hall _ hu).trans (add_le_add_left (hf' (show q ∈ domain ∩
      model k l t r from ⟨hq,hc⟩)) _)

end Asymptotics.FKMLCross
