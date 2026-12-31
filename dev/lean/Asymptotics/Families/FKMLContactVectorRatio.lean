module

public import Asymptotics.Families.FKMLContactVectorGainControl
public import Asymptotics.Families.FKMLDoubleRatio
import all Asymptotics.Families.FKMLContactLocationGain
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Coupled physical FKML gains for one contact and arbitrary holds

The same extreme spacing and three-dimensional score enter both
projections. In particular the exponential contributions cancel in
the contrast whenever both fits allow the endpoint to move.

## Deviations
One contact, regular opposite shape including minus one. Both choices are
measurable and maximize almost surely eventually under correct holds.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.FKMLUnits Asymptotics.Threshold Asymptotics.Face
open Asymptotics.FKMLMixed (orient MultiFit)
open Asymptotics.FKMLTransition (reflectChart)
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P unitLaw) {t : ℝ} {f g : Free} {Q T : ℕ → Ω → Chart} {q : Chart}

def sideSample (d : Bool) := if d then orientedRight s else s

theorem contact_choice (d : Bool) (hq : q ∈ domain) (ha : (orient d q).2.1 = 1)
    (ht : (orient d q).2.2 ∈ Ico (-1 : ℝ) 1)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d f Q) :
    ∃ M : ℕ → Ω → Chart, (∀ n, AEMeasurable (M n) P) ∧
      GlobalFit (sideSample s d) (orient d q).2.2 f M ∧
      ∀ᵐ w ∂P, ∀ᶠ n in atTop, sampleGain s q Q n w =
        gapGain (sideSample s d) (orient d q).2.2 M n w := by
  obtain ⟨⟨μ, σ⟩, a, b⟩ := q
  cases d with
  | false =>
    change a = 1 at ha
    subst a
    obtain ⟨M, hM, hfit, he⟩ := contact_left s hm hf
    refine ⟨M, hM, hfit, physical_gain s false hq ht ?_ hf s
      (Eventually.of_forall fun _ _ ↦ rfl) hfit he⟩
    exact standard_self 1 hq
  | true =>
    change b = 1 at ha
    subst b
    change a ∈ Ico (-1 : ℝ) 1 at ht
    obtain ⟨M, hM, hfit, he⟩ := contact_right s hm hf
    have h := (right_iff s).mp hfit
    refine ⟨_, FKMLTransition.reflected_measurable hM, h,
      physical_gain s true hq ht ?_ hf (orientedRight s) ?_ h ?_⟩
    · simp [aligned, standard_self 1 hq, reflectChart, trueParam]
      norm_num
    · filter_upwards [sample_interior s] with w hw i
      change 1 - inside (s.obs i w) = 1 - s.obs i w
      rw [inside, ite_eq_left (hw i)]
    filter_upwards [he] with w hw
    filter_upwards [hw] with n hn
    unfold FKMLTransition.reflected
    rw [hn]
    rfl

namespace Vector

theorem physical_control (d : Bool) (hq : q ∈ domain) (ha : (orient d q).2.1 = 1)
    (ht : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2))
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d f Q) {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, |sampleGain s q Q i.1 i.2 -
      gainValue (orient d q).2.2 f (spacing (sideSample s d) (orient d q).2.2 i.1 i.2,
        normalizedScore (sideSample s d) (scores (orient d q).2.2) i.1 i.2)| < ε := by
  obtain ⟨M, hM, hfit, he⟩ := contact_choice s d hq ha ⟨ht.1, by linarith [ht.2]⟩ hm hf
  exact gain_control (sideSample s d) ht hM hfit (sampleGain_measurable s q hm) he hε

theorem joint_gains (d : Bool) (hq : q ∈ domain) (ha : (orient d q).2.1 = 1)
    (ht : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2))
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d f Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hg : MultiFit s hq d g T) :
    TendstoInDistribution (fun n w ↦ (sampleGain s q Q n w, sampleGain s q T n w)) atTop
      (fun u ↦ (gainValue (orient d q).2.2 f u, gainValue (orient d q).2.2 g u))
      (fun _ ↦ P) (contactLaw.prod (multivariateGaussian 0 (info (orient d q).2.2))) := by
  have H := (joint_limit ht (sideSample s d)).continuous_comp
    ((gain_continuous ht f).prodMk (gain_continuous ht g))
  refine fkml_pair_limit (A := sampleGain s q Q) (B := sampleGain s q T) H
    (sampleGain_measurable s q hm) (sampleGain_measurable s q hn) ?_ ?_
  · exact fun _ he ↦ physical_control s d hq ha ht hm hf he
  · exact fun _ he ↦ physical_control s d hq ha ht hn hg he

theorem ratio_law (d : Bool) (hq : q ∈ domain) (ha : (orient d q).2.1 = 1)
    (ht : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2))
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d f Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hg : MultiFit s hq d g T) :
    TendstoInDistribution (fun n w ↦ 2 * (sampleGain s q Q n w - sampleGain s q T n w)) atTop
      (fun u ↦ 2 * (gainValue (orient d q).2.2 f u - gainValue (orient d q).2.2 g u))
      (fun _ ↦ P) (contactLaw.prod (multivariateGaussian 0 (info (orient d q).2.2))) := by
  have H := (joint_gains s d hq ha ht hm hf hn hg).continuous_comp
    (show Continuous (fun z : ℝ × ℝ ↦ 2 * (z.1 - z.2)) by fun_prop)
  exact H

/-- If both fits can move the endpoint, or neither can, the spacing cancels. -/
theorem same_activity_ratio (hact : active f = active g) (d : Bool) (hq : q ∈ domain) (ha : (orient d q).2.1 = 1)
    (ht : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2))
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d f Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hg : MultiFit s hq d g T) :
    TendstoInDistribution (fun n w ↦ 2 * (sampleGain s q Q n w - sampleGain s q T n w)) atTop
      (fun u ↦ 2 * (cost (orient d q).2.2 u.2 (optimum (orient d q).2.2 g u.2) -
        cost (orient d q).2.2 u.2 (optimum (orient d q).2.2 f u.2)))
      (fun _ ↦ P) (contactLaw.prod (multivariateGaussian 0 (info (orient d q).2.2))) := by
  have H := (joint_gains s d hq ha ht hm hf hn hg).continuous_comp
    (show Continuous (fun z : ℝ × ℝ ↦ 2 * (z.1 - z.2)) by fun_prop)
  refine H.congr (fun n ↦ ae_of_all _ fun w ↦ rfl) (ae_of_all _ fun u ↦ ?_)
  simp [gainValue, hact]

end Vector
end Asymptotics.FKMLContact
