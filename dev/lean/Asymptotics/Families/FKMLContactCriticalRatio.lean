module

public import Asymptotics.Families.FKMLContactCriticalEnd
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Physical FKML likelihood ratios at a contact and a critical endpoint

The two maximizers use the same spacing, critical reference and
Gaussian shape score. Each mask clips the critical reference before
evaluation. Subtraction therefore preserves both the common spacing
cancellation and the one-sided dependence.

## Deviations
One shape equals one and the other equals one half. Both orientations
and all correct masks, including the fixed truth, are allowed. The
order of subtraction is unrestricted minus restricted for nested fits.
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

open Asymptotics.FKMLUnits
open Asymptotics.FKMLMixed (orient MultiFit)
open Asymptotics.FKMLJoint (V info)
open Asymptotics.FKMLCritical (reference)
local notation "c" => (1/2:ℝ)

def criticalValue (f : Free) (x : ℝ × ℝ × Pair) :=
  let z := gainEnd f x.2.1
  asymptoticValue c f x.1 (z*x.2.1-z^2/2) x.2.2 (gainShapes c f x.2.2)

theorem continuous_criticalValue (f : Free) : Continuous (criticalValue f) := by
  have hc := continuous_gainEnd f
  have hs := continuous_gainShapes c f
  unfold criticalValue asymptoticValue Both.gain Both.fisher FKMLJoint.project
  split <;> fun_prop

def criticalReport (f : Free) (v : ℝ × ℝ × V) :=
  criticalValue f (v.1,v.2.1,v.2.2 0,v.2.2 1)

theorem critical_gain_control (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s c f Q) {G : ℕ → Ω → ℝ} (hG : ∀ n, AEMeasurable (G n) P)
    (heq : ∀ᵐ w ∂P, ∀ᶠ n in atTop, G n w = gapGain s c Q n w)
    {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, |G i.1 i.2 -
      criticalValue f (spacing s c i.1 i.2, reference (rightGaps s 1 c) i.1 i.2,
        normalizedScore s (FKMLJoint.score 1 c) i.1 i.2)| < ε := by
  have ht : c ∈ Ico c 1 := ⟨le_rfl,by norm_num⟩
  have hraw := critical_both_raw s
  have hc := continuous_criticalValue f
  have hd : ∀ᶠ i in highProbability P, |gapGain s c Q i.1 i.2 -
      criticalValue f (spacing s c i.1 i.2, reference (rightGaps s 1 c) i.1 i.2,
        normalizedScore s (FKMLJoint.score 1 c) i.1 i.2)| < ε := by
    apply localize (boundedInProbability_of_limit hraw)
    intro F hl x hx
    have hg := hx.fst_nhds
    have hu := hx.snd_nhds.fst_nhds
    have hZ := hx.snd_nhds.snd_nhds
    have hz := critical_end_limit s hm h hl hg hu
    have hp := critical_pole_limit s hl hz hu
    have ha := gain_shapes_limit s ht hm h hl hg hz hZ
    have hlim := limit_of_fit s ht hm h hl hg hz hp hZ ha
    have hh := hlim.sub ((hc.tendsto x).comp hx)
    change Tendsto _ F (𝓝 (criticalValue f x - criticalValue f x)) at hh
    rw [sub_self] at hh
    simpa only [Real.dist_eq,Function.comp_apply,sub_zero] using
      Metric.tendsto_nhds.mp hh _ hε
  refine highProbability_of_ae_imp hd ?_ ?_
  · intro n
    have hh := hc.measurable.comp_aemeasurable (hraw.forall_aemeasurable n)
    exact nullMeasurableSet_lt ((hG n).sub hh).norm aemeasurable_const
  filter_upwards [heq] with w hw
  filter_upwards [hw] with n hn
  simp only [hn,imp_self]

variable {g : Free} {T : ℕ → Ω → Chart} {q : Chart}

theorem critical_physical_gain (d : Bool) (hq : q ∈ domain) (ha : (orient d q).2.1 = 1)
    (ht : (orient d q).2.2 = c) (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hq d f Q)
    {ε : ℝ} (hε : 0 < ε) :
    let u := sideSample s d
    ∀ᶠ i in highProbability P, |sampleGain s q Q i.1 i.2 -
      criticalValue f (spacing u c i.1 i.2, reference (rightGaps u 1 c) i.1 i.2,
        normalizedScore u (FKMLJoint.score 1 c) i.1 i.2)| < ε := by
  obtain ⟨M,hM,hfit,he⟩ := contact_choice s d hq ha (by rw [ht]; constructor <;> norm_num) hm h
  rw [ht] at hfit he
  exact critical_gain_control (sideSample s d) hM hfit (sampleGain_measurable s q hm) he hε

theorem critical_joint_gains (d : Bool) (hq : q ∈ domain) (ha : (orient d q).2.1 = 1)
    (ht : (orient d q).2.2 = c) (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d f Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hg : MultiFit s hq d g T) :
    TendstoInDistribution (fun n w ↦ (sampleGain s q Q n w,sampleGain s q T n w)) atTop
      (fun v ↦ (criticalReport f v,criticalReport g v)) (fun _ ↦ P)
      (contactLaw.prod ((gaussianReal 0 1).prod (multivariateGaussian 0 (info 1 c)))) := by
  have H := (critical_both_raw (sideSample s d)).continuous_comp
    ((continuous_criticalValue f).prodMk (continuous_criticalValue g))
  refine fkml_pair_limit (A:=sampleGain s q Q) (B:=sampleGain s q T) H
    (sampleGain_measurable s q hm) (sampleGain_measurable s q hn) ?_ ?_
  · exact fun _ he ↦ critical_physical_gain s d hq ha ht hm hf he
  · exact fun _ he ↦ critical_physical_gain s d hq ha ht hn hg he

theorem critical_ratio_law (d : Bool) (hq : q ∈ domain) (ha : (orient d q).2.1 = 1)
    (ht : (orient d q).2.2 = c) (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d f Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hg : MultiFit s hq d g T) :
    TendstoInDistribution (fun n w ↦ 2*(sampleGain s q Q n w-sampleGain s q T n w)) atTop
      (fun v ↦ 2*(criticalReport f v-criticalReport g v)) (fun _ ↦ P)
      (contactLaw.prod ((gaussianReal 0 1).prod (multivariateGaussian 0 (info 1 c)))) := by
  have h := (critical_joint_gains s d hq ha ht hm hf hn hg).continuous_comp
    (show Continuous (fun z : ℝ × ℝ ↦ 2*(z.1-z.2)) by fun_prop)
  exact h

end Asymptotics.FKMLContact
