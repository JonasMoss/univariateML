module

public import Asymptotics.Basic.SelectionPriority
public import Asymptotics.Families.ParetoIVAttainment
public import Asymptotics.Families.ParetoIVDecision
public import Asymptotics.Families.ParetoIVFree
public import Asymptotics.Families.ParetoIVPhysical
public import Asymptotics.Families.ParetoIVSharp
public import Asymptotics.Families.ParetoIVWeibull
import all Asymptotics.Threshold.ParetoPower

set_option linter.style.header false

/-! # Exact decisions on the original shifted Pareto observations

Two measurable optimizers can prefer opposite branches of the closure.
Apply the same joint law to each. Agreement in limiting probability
then proves existence probabilities for both types of maximum and
rules out a persistent tie.

## Deviations

The two branches are the ordinary Pareto IV family and the sharp
Pareto limit at a free scale. All probabilities are pointwise at a
shifted Pareto truth with threshold known.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.ParetoIVSelection
open ParetoIVSharp ParetoIVFree
open ParetoIVAttainment (win preferred exists_prefer)
open Disc2BurrGlobalRate (fitEvent)
open Disc2BurrGlobalLimit (globalRel)
open Disc2BurrCompactJoint (jointLaw)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {μ s a : ℝ}

noncomputable def observations (sample : IIDSample P (law μ s a)) (n : ℕ) (ω : Ω) :
    Fin n → ℝ := fun i ↦ sample.obs i.val ω

noncomputable def sharpProbability := stdExpSpace {x | globalRel x = 0}

def sharpMLE (μ s : ℝ) {n : ℕ} (x : Fin n → ℝ) : Prop :=
  ∃ p, wins (data μ s x) p ∧ p.2.2 = 0

def global (μ s : ℝ) {n : ℕ} (x : Fin n → ℝ) (p : Burr.Chart) : Prop :=
  wins (data μ s x) p

theorem exists_global (hs : 0 < s) (ha : 0 < a) (sample : IIDSample P (law μ s a)) :
    ∃ e : EstimatorSequence Ω Burr.Chart, Tendsto
      (fun n ↦ P {ω | ¬ global μ s (observations sample n ω) (e.estimate n ω)}) atTop (𝓝 0) :=
  ParetoIVAttainment.exists_global ha (logs hs sample)

/-- The endpoint coordinate is log fitted scale minus log true scale.
The width is reciprocal power. The rate is the product of the two shapes. -/
theorem joint (hs : 0 < s) (ha : 0 < a) (sample : IIDSample P (law μ s a))
    (e : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {ω | ¬ global μ s (observations sample n ω) (e.estimate n ω)})
      atTop (𝓝 0)) :
    TendstoInDistribution (ParetoIVPhysical.output a e) atTop (ParetoIVPhysical.result a)
      (fun _ ↦ P) jointLaw :=
  ParetoIVPhysical.joint ha (logs hs sample) e hf

omit [IsProbabilityMeasure P] in
theorem optimal_value (hs : 0 < s) (ha : 0 < a) (sample : IIDSample P (law μ s a))
    (e : EstimatorSequence Ω Burr.Chart)
    (hf : Tendsto (fun n ↦ P {ω | ¬ global μ s (observations sample n ω) (e.estimate n ω)})
      atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬ (let x := observations sample n ω
      let p := e.estimate n ω
      IsLUB (logLik μ x '' ordinary)
        (Disc2BurrGlobalRate.value (data μ s x) p - ∑ i, Real.log (x i - μ)) ∧
      (0 < p.2.2 → physical s p ∈ ordinary ∧ IsMaxOn (logLik μ x) ordinary (physical s p)))})
      atTop (𝓝 0) := by
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hf
    (fun _ ↦ bot_le) (fun n ↦ measure_mono_ae ?_)
  filter_upwards [strict_support hs ha sample] with ω hw hbad hg
  have hx : ∀ i, μ < observations sample n ω i :=
    fun i ↦ sub_pos.mp (hs.trans (hw i.val))
  exact hbad ⟨supremum hs hx hg, realize hs hx hg⟩

private def good (y : IIDSample P (expMeasure a)) (hard : Bool)
    (e : EstimatorSequence Ω Burr.Chart) (n : ℕ) : Set Ω :=
  {ω | fitEvent y e n ω ∧
    ((∃ q, win (fun i : Fin n ↦ y.obs i.val ω) q ∧ preferred hard q) ↔
      preferred hard (e.estimate n ω))}

private theorem probability (ha : 0 < a) (y : IIDSample P (expMeasure a))
    (hard : Bool) (e : EstimatorSequence Ω Burr.Chart)
    (he : Tendsto (fun n ↦ P (good y hard e n)ᶜ) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | (e.estimate n ω).2.2 = 0}) atTop (𝓝 sharpProbability) := by
  apply ParetoIVDecision.selection ha y e
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds he (fun _ ↦ bot_le)
    (fun n ↦ measure_mono fun _ h hg ↦ h hg.1)

/-- Existence of a sharp fit, ordinary attainment and simultaneous attainment. -/
theorem probabilities (hs : 0 < s) (ha : 0 < a) (sample : IIDSample P (law μ s a)) :
    Tendsto (fun n ↦ P {ω | sharpMLE μ s (observations sample n ω)})
      atTop (𝓝 sharpProbability) ∧
    Tendsto (fun n ↦ P {ω | finiteMLE μ (observations sample n ω)})
      atTop (𝓝 (1 - sharpProbability)) ∧
    Tendsto (fun n ↦ P {ω | sharpMLE μ s (observations sample n ω) ∧
      finiteMLE μ (observations sample n ω)}) atTop (𝓝 0) := by
  let y := logs hs sample
  obtain ⟨e,he⟩ := exists_prefer true ha y
  obtain ⟨f,hf⟩ := exists_prefer false ha y
  let G (n : ℕ) := good y true e n ∩ good y false f n ∩ {ω | ∀ i, s < sample.obs i ω - μ}
  have hG : Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) := by
    have h := he.add hf
    rw [zero_add] at h
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h (fun _ ↦ bot_le)
    intro n
    refine (measure_mono_ae ?_).trans (measure_union_le _ _)
    filter_upwards [strict_support hs ha sample] with ω hw hbad
    exact or_iff_not_imp_left.mpr fun hn hn' ↦ hbad ⟨⟨not_not.mp hn,hn'⟩,hw⟩
  apply SelectionPriority.limits (A := fun n ↦ {ω | (e.estimate n ω).2.2 = 0})
    (B := fun n ↦ {ω | (f.estimate n ω).2.2 = 0})
    (H := fun n ↦ {ω | sharpMLE μ s (observations sample n ω)})
    (F := fun n ↦ {ω | finiteMLE μ (observations sample n ω)})
    (fun n ↦ measurableSet_eq_fun (e.measurable_estimate n).snd.snd measurable_const)
    (fun n ↦ measurableSet_eq_fun (f.measurable_estimate n).snd.snd measurable_const)
    (probability ha y true e he) (probability ha y false f hf) hG
  rintro n ω ⟨⟨h₁,h₂⟩,hx⟩
  refine ⟨h₁.2,?_,fun hz ↦ h₁.2.mp ⟨_,h₂.1,hz⟩⟩
  change finiteMLE μ (observations sample n ω) ↔ (f.estimate n ω).2.2 ≠ 0
  rw [finite_iff (x := observations sample n ω) hs (fun i ↦ sub_pos.mp (hs.trans (hx i.val)))]
  exact h₂.2.trans ⟨fun h ↦ ne_of_gt h,fun h ↦ lt_of_le_of_ne h₂.1.1.2.1 (Ne.symm h)⟩

/-- The support endpoint, as opposed to the held threshold, is
exactly the sample minimum on the sharp branch. -/
theorem contact {n : ℕ} (hn : 0 < n) (hs : 0 < s) {x : Fin n → ℝ} (hx : ∀ i, μ < x i)
    {p : Burr.Chart} (hg : global μ s x p) (hz : p.2.2 = 0) :
    μ + s * Real.exp p.2.1 = Twopiece4GedProfilePath.first hn x := by
  obtain ⟨i,hi⟩ := Twopiece4GedProfilePath.first_witness hn x
  have hm : ∀ j, data μ s x i ≤ data μ s x j := by
    intro j
    apply Real.log_le_log (div_pos (sub_pos.mpr (hx i)) hs)
    apply div_le_div_of_nonneg_right _ hs.le
    exact sub_le_sub (hi.ge.trans (Twopiece4GedProfilePath.first_le hn x j)) le_rfl
  rw [Disc2BurrGlobalRate.sharp_endpoint hn _ hg.1 hz hg.2,
    Twopiece4GedProfilePath.first_eq hn _ hm, hi, data,
    Real.exp_log (div_pos (sub_pos.mpr (hx i)) hs)]
  field_simp
  ring

/-- A measurable rule giving priority to ordinary attainment and
strictly excluding the other escape, with probability tending to one. -/
theorem closed (hs : 0 < s) (ha : 0 < a) (sample : IIDSample P (law μ s a)) :
    ∃ e : EstimatorSequence Ω Burr.Chart,
      Tendsto (fun n ↦ P {ω | ¬ (let x := observations sample n ω
        let p := e.estimate n ω
        let d := data μ s x
        global μ s x p ∧ (finiteMLE μ x ↔ 0 < p.2.2) ∧
        (∀ c : ℝ, 0 < c → ∀ m : ℝ,
          (∑ i, Disc2BurrHighExclusion.extendedLog (d i) (0,c,m)) <
            Disc2BurrGlobalRate.value d p))}) atTop (𝓝 0) ∧
      TendstoInDistribution (ParetoIVPhysical.output a e) atTop (ParetoIVPhysical.result a)
        (fun _ ↦ P) jointLaw := by
  let y := logs hs sample
  obtain ⟨e,he⟩ := exists_prefer false ha y
  refine ⟨e,?_,joint hs ha sample e ?_⟩
  · have ht := he.add (ParetoIVWeibull.excluded ha y)
    rw [zero_add] at ht
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht
      (fun _ ↦ bot_le) (fun n ↦ (measure_mono_ae ?_).trans (measure_union_le _ _))
    filter_upwards [strict_support hs ha sample] with ω hx hb
    apply or_iff_not_imp_left.mpr
    intro hn hh
    obtain ⟨hg,hf⟩ := not_not.mp hn
    have hpos : ∀ i, μ < observations sample n ω i :=
      fun i ↦ sub_pos.mp (hs.trans (hx i.val))
    exact hb ⟨hg, (finite_iff hs hpos).trans hf, hh _ hg⟩
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds he
      (fun _ ↦ bot_le) (fun n ↦ measure_mono fun _ h hg ↦ h hg.1)

end Asymptotics.ParetoIVSelection
