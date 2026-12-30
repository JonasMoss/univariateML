module

public import Asymptotics.Families.FKMLMixedGainPath
public import Asymptotics.Families.FKMLDoubleRatio
import all Asymptotics.Families.FKMLMixedHeldPole
import Asymptotics.Families.FKMLMixedLocation
import Asymptotics.Families.FKMLPivotPeak
import all Asymptotics.Edge.Poisson
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Mixed FKML likelihood gains and coupled ratios

One location-only fit supplies a joint peak and central score on the
original observations. The high-probability bound for each restriction
uses this same fit. The two limiting projections therefore retain the
dependence needed to take a difference of gains.

## Deviations
Fixed truth, one fractional shape strictly below one and the other
strictly below one half, including minus one. Correct holds. The real
log totals are evaluated at measurable eventual global choices.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {q : Chart} {Q T B : ℕ → Ω → Chart} {f g : Free}

theorem gain_control (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d f Q)
    (hB : PivotBase s hq false B)
    (hp : PeakLaw (gaps s d q) (scaledShift d q B) (central s d q))
    (ha : ∀ᶠ i in highProbability P, Accurate (gaps s d q) i.1 i.2 (scaledShift d q B i.1 i.2) 1)
    {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, |sampleGain s q Q i.1 i.2 -
      gainValue ht hr f (peakData s d q B i.1 i.2)| < ε := by
  let a := gaps s d q
  let t := (orient d q).2.1
  have hr' := (orient_domain d hq).2.2
  have ho : Continuous (optimizer ht hr f) :=
    (argmax_lipschitz (cone_closed _ _ _) (cone_convex _ _ _) (cone_zero _ _ _)
      (matrixInformation (moments ht hr).posDef)).continuous
  unfold PeakLaw at hp
  have hx := hp.continuous_comp (continuous_id.prodMk (ho.comp continuous_snd))
  apply highProbability_of_bounded (boundedInProbability_of_limit hx)
  intro R hR
  apply highProbability_of_bounded (truth_tight ht hr' a)
  intro L hL
  apply highProbability_of_bounded (min_tight ht hr' a)
  intro J hJ
  obtain ⟨η, hη, hpath⟩ := gain_path s d hq ht hr hf hB hR hL hJ hε
  have hs := (remainder_small ht hr (fromSide s d)).abs.eventually
    (ge_mem_nhds (show |(0:ℝ)| < η by simpa))
  refine highProbability_of_ae_imp (ha.and hs) ?_ ?_
  · intro n
    have hmin := (Threshold.aemeasurable_sampleMin a n).const_mul ((n : ℝ)^t)
    have hobs (i) := (a.law i).aemeasurable
    have hme : AEMeasurable (fun w ↦ ‖residualAt a n w 0‖) P := by
      unfold residualAt Edge.score
      fun_prop
    have hv := (gain_continuous ht hr f).measurable.comp_aemeasurable
      (hp.forall_aemeasurable n)
    simp only [imp_iff_not_or, ofPred_or]
    apply (nullMeasurableSet_le hmin.norm aemeasurable_const).compl.union
    apply (nullMeasurableSet_le hme aemeasurable_const).compl.union
    apply (nullMeasurableSet_le (hx.forall_aemeasurable n).norm aemeasurable_const).compl.union
    exact nullMeasurableSet_lt ((sampleGain_measurable s q hm n).sub hv).norm aemeasurable_const
  filter_upwards [hpath] with w hw
  filter_upwards [hw] with n hn hg hmin hscore hpair
  exact hn hg.1 hg.2 hmin hscore ((norm_fst_le _).trans hpair) ((norm_snd_le _).trans hpair)

def limitGain {t r : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))
    (f : Free) (u : PoissonSpace × V) :=
  gainValue ht hr f (FKMLJoint.peak (1/t) u.1, u.2)

theorem joint_gains (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d f Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hg : MultiFit s hq d g T) :
    TendstoInDistribution (fun n w ↦ (sampleGain s q Q n w, sampleGain s q T n w)) atTop
      (fun u ↦ (limitGain ht hr f u, limitGain ht hr g u)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) := by
  obtain ⟨B, hB, hp, ha⟩ := pivot_reference s d false hq ht hr
  have hj := hp
  unfold PeakLaw at hj
  have h := hj.continuous_comp ((gain_continuous ht hr f).prodMk (gain_continuous ht hr g))
  refine fkml_pair_limit (A := sampleGain s q Q) (B := sampleGain s q T) h
    (sampleGain_measurable s q hm) (sampleGain_measurable s q hn) ?_ ?_
  · exact fun _ he ↦ gain_control s d hq ht hr hm hf hB hp ha he
  · exact fun _ he ↦ gain_control s d hq ht hr hn hg hB hp ha he

theorem ratio_law (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d f Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hg : MultiFit s hq d g T) :
    TendstoInDistribution (fun n w ↦ 2 * (sampleGain s q Q n w - sampleGain s q T n w)) atTop
      (fun u ↦ 2 * (limitGain ht hr f u - limitGain ht hr g u)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) := by
  have h := (joint_gains s d hq ht hr hm hf hn hg).continuous_comp
    (show Continuous (fun x : ℝ × ℝ ↦ 2 * (x.1 - x.2)) by fun_prop)
  exact h

end Asymptotics.FKMLMixed
