module

public import Asymptotics.Families.FKMLContactPeakJoint
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Physical FKML ratios at a contact and a fractional endpoint

The empirical Poisson peak and the Gaussian projection are evaluated
on the same observations for the two masks. The spacing cancels in
the contrast precisely when their endpoint activity agrees.

## Deviations
One shape is one and the other is strictly between one half and
one. Both orientations and all correct masks are covered. For a
nested test take the less constrained fit first.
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

open Asymptotics.FKMLMixed (orient MultiFit)
open Asymptotics.FKMLUnits
open Asymptotics.FKMLJoint (info)

attribute [local instance] poissonLaw_probability

theorem fractional_gain_control (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) {G : ℕ → Ω → ℝ} (hG : ∀ n, AEMeasurable (G n) P)
    (heq : ∀ᵐ w ∂P, ∀ᶠ n in atTop, G n w = gapGain s t Q n w) {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, |G i.1 i.2 - fractionalValue t f (peakData s ht i.1 i.2)| < ε := by
  have ht' : t ∈ Ico (1/2:ℝ) 1 := ⟨ht.1.le,ht.2⟩
  have hraw := peak_data_limit s ht
  have hd : ∀ᶠ i in highProbability P, |gapGain s t Q i.1 i.2 -
      fractionalValue t f (peakData s ht i.1 i.2)| < ε := by
    apply root_away s ht
    intro a ha
    apply localize (boundedInProbability_of_limit hraw)
    intro F hl x hx
    have hu : Tendsto (fun i ↦ empiricalRoot s t i.1 i.2) F (𝓝 x.1.1) := by
      rw [empiricalRoot_eq s ht]
      exact hx.fst_nhds.fst_nhds
    by_cases hn : x.1.1 = 0
    · rw [hn] at hu
      filter_upwards [hu.abs.eventually_lt_const (by rwa [abs_zero] : |(0:ℝ)| < a)]
        with i hi hlo
      exact (hi.not_ge hlo).elim
    have hg := hx.snd_nhds.fst_nhds
    have hZ := hx.snd_nhds.snd_nhds
    have hz := fractional_end_limit s ht hm h hl hg hu
    have hp := add_error ((fractional_height s ht hm h).mono_left hl)
      (picked_limit f hx.fst_nhds hn)
    have ha' := gain_shapes_limit s ht' hm h hl hg hz hZ
    have hlim := limit_of_fit s ht' hm h hl hg hz hp hZ ha'
    have hh := hlim.sub (fractionalValue_limit t f hx hn)
    change Tendsto _ F (𝓝 (fractionalValue t f x - fractionalValue t f x)) at hh
    rw [sub_self] at hh
    filter_upwards [Metric.tendsto_nhds.mp hh _ hε] with i hi _
    simpa only [Real.dist_eq,sub_zero] using hi
  refine highProbability_of_ae_imp hd ?_ ?_
  · intro n
    have hh := (measurable_fractionalValue t f).comp_aemeasurable (hraw.forall_aemeasurable n)
    exact nullMeasurableSet_lt ((hG n).sub hh).norm aemeasurable_const
  filter_upwards [heq] with w hw
  filter_upwards [hw] with n hn
  simp only [hn,imp_self]

variable {g : Free} {T : ℕ → Ω → Chart} {q : Chart}

theorem fractional_physical_gain (d : Bool) (hq : q ∈ domain) (ha : (orient d q).2.1 = 1)
    (ht : (orient d q).2.2 ∈ Ioo (1 / 2 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hq d f Q) {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, |sampleGain s q Q i.1 i.2 -
      fractionalValue (orient d q).2.2 f (peakData (sideSample s d) ht i.1 i.2)| < ε := by
  obtain ⟨M,hM,hfit,he⟩ := contact_choice s d hq ha ⟨by linarith [ht.1],ht.2⟩ hm h
  exact fractional_gain_control (sideSample s d) ht hM hfit (sampleGain_measurable s q hm) he hε

theorem fractional_joint_gains (d : Bool) (hq : q ∈ domain) (ha : (orient d q).2.1 = 1)
    (ht : (orient d q).2.2 ∈ Ioo (1 / 2 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d f Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hg : MultiFit s hq d g T) :
    let b := (orient d q).2.2
    TendstoInDistribution (fun n w ↦ (sampleGain s q Q n w,sampleGain s q T n w)) atTop
      (fun v ↦ (fractionalReport b f v,fractionalReport b g v)) (fun _ ↦ P)
      ((poissonLaw (1/b)).prod (contactLaw.prod (multivariateGaussian 0 (info 1 b)))) := by
  refine fkml_pair_limit (A:=sampleGain s q Q) (B:=sampleGain s q T)
    (peak_joint_values (sideSample s d) ht f g)
    (sampleGain_measurable s q hm) (sampleGain_measurable s q hn) ?_ ?_
  · exact fun _ he ↦ fractional_physical_gain s d hq ha ht hm hf he
  · exact fun _ he ↦ fractional_physical_gain s d hq ha ht hn hg he

theorem fractional_ratio_law (d : Bool) (hq : q ∈ domain) (ha : (orient d q).2.1 = 1)
    (ht : (orient d q).2.2 ∈ Ioo (1 / 2 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d f Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hg : MultiFit s hq d g T) :
    let b := (orient d q).2.2
    TendstoInDistribution (fun n w ↦ 2*(sampleGain s q Q n w-sampleGain s q T n w)) atTop
      (fun v ↦ 2*(fractionalReport b f v-fractionalReport b g v)) (fun _ ↦ P)
      ((poissonLaw (1/b)).prod (contactLaw.prod (multivariateGaussian 0 (info 1 b)))) := by
  have hh := (fractional_joint_gains s d hq ha ht hm hf hn hg).continuous_comp
    (show Continuous (fun z : ℝ × ℝ ↦ 2*(z.1-z.2)) by fun_prop)
  exact hh

end Asymptotics.FKMLContact
