module

public import Asymptotics.Families.FKMLMixedGainFit
public import Asymptotics.Families.FKMLCriticalGain
public import Asymptotics.Families.FKMLCriticalHeld
public import Asymptotics.Families.FKMLCriticalJoint
import all Asymptotics.Families.FKMLCriticalMulti
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Likelihood expansion for every critical–regular FKML fit

Tightness of the fitted coordinates localizes the relative bound. The
critical score window gives clearance simultaneously for every bounded
displacement, so no inverse-probability choice enters the limiting law.

## Deviations
Fixed truth, one shape exactly one half, the other in [-1, 1/2).
The global choices are measurable and all holds are correct.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLMixed
open Asymptotics.Face Asymptotics.Endpoint
open Asymptotics.FKMLRegular (sampleGain sampleGain_measurable)
namespace Asymptotics.FKMLCritical

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {q : Chart} {Q : ℕ → Ω → Chart}

def scorePair (s : IIDSample P unitLaw) (d : Bool) (q : Chart) (n : ℕ) (w : Ω) :=
  (reference (leftGaps (fromSide s d) (1/2) (orient d q).2.2) n w, central s d q n w)

def fitPair (d : Bool) (q : Chart) (Q : ℕ → Ω → Chart) (n : ℕ) (w : Ω) :=
  (displacement d q Q n w, multiError d false q Q n w)

def evaluate (z : Chart) (Y X : ℝ × V) :=
  X.1 * Y.1 - X.1 ^ 2 / 2 - slowCost z Y.2 X.2

theorem evaluate_continuous (z : Chart) :
    Continuous (fun x : (ℝ × V) × (ℝ × V) ↦ evaluate z x.1 x.2) := by
  unfold evaluate slowCost criterion
  fun_prop

theorem scorePair_limit (s : IIDSample P unitLaw) (d : Bool)
    (ht : (orient d q).2.1 = 1/2) (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2)) :
    TendstoInDistribution (scorePair s d q) atTop id (fun _ ↦ P)
      ((gaussianReal 0 1).prod (multivariateGaussian 0 (info (1/2) (orient d q).2.2))) := by
  unfold scorePair central
  rw [ht]
  exact joint_score (fromSide s d) hr

set_option maxHeartbeats 800000 in
theorem fitted_expansion (s : IIDSample P unitLaw) (d : Bool) (f : Free) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1/2) (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2))
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d f Q) :
    TendstoInMeasure P (fun n w ↦ sampleGain s q Q n w -
      evaluate (orient d q) (scorePair s d q n w) (fitPair d q Q n w)) atTop (fun _ ↦ 0) := by
  let z := orient d q
  let S := fromSide s d
  let g := leftGaps S (1/2) z.2.2
  have ht' : z.2.1 ∈ Ico (1/2 : ℝ) 1 := by unfold z; rw [ht]; constructor <;> norm_num
  have hr' := (orient_domain d hq).2.2
  have hx := regime_limit s d f hq ht hr hm hf
  have hy := scorePair_limit s d ht hr
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  suffices ∀ᶠ i in highProbability P, ‖sampleGain s q Q i.1 i.2 -
      evaluate z (scorePair s d q i.1 i.2) (fitPair d q Q i.1 i.2)‖ < δ by
    simpa only [not_lt, sub_zero] using highProbability_iff.mp this
  apply highProbability_of_bounded (boundedInProbability_of_limit hx)
  intro R hR
  apply highProbability_of_bounded (residual_tight hr S)
  intro B hB
  have hgood := (separation S hr' hR one_pos).and
    (window g hr' hR (show 0 < δ/2/4 by positivity))
  refine highProbability_of_ae_imp hgood ?_ ?_
  · intro n
    have hu : AEMeasurable (scaledSum S (remainder (1/2) z.2.2) (1/2) n) P := by
      have h (i : ℕ) := (measurable_remainder (1/2) z.2.2).comp_aemeasurable
        (S.law i).aemeasurable
      exact (Finset.aemeasurable_fun_sum (Finset.range n) fun i _ ↦ h i).div_const _
    have hv := (evaluate_continuous z).measurable.comp_aemeasurable
      ((hy.forall_aemeasurable n).prodMk (hx.forall_aemeasurable n))
    simp only [imp_iff_not_or, ofPred_or]
    exact (nullMeasurableSet_le hu.norm aemeasurable_const).compl.union
      ((nullMeasurableSet_le (hx.forall_aemeasurable n).norm aemeasurable_const).compl.union
        (nullMeasurableSet_lt ((sampleGain_measurable s q hm n).sub hv).norm aemeasurable_const))
  let ε := δ/4 / R^2
  have hε : 0 < ε := by unfold ε; positivity
  obtain ⟨K, hK, hfit⟩ := fitted_shift_gain s d f hq ht' hr hf
    (show 0 < R+1 by positivity) hε
  filter_upwards [hfit, shift_expansion S hr hR hB (show 0 < δ/2 by positivity)] with w hw hs
  filter_upwards [hw, hs, reference_rates (R:=R) hK (show 0 < δ/2 by positivity) one_pos]
    with n hn hstep hrate hg hD hX
  let m := shift z (orient d (Q n w))
  let X := multiError d false q Q n w
  have hm' : |criticalRate n * m| ≤ R := (norm_fst_le _).trans hX
  have hx' : ‖X‖ ≤ R := (norm_snd_le _).trans hX
  have hb := hrate m hm'
  have hmr : |(n:ℝ)^z.2.1 * m| ≤ R+1 := by
    rw [show z.2.1 = 1/2 from ht]
    exact hb.1.trans (by linarith)
  have hgap := (hg.1 m hm').1
  rw [← ht] at hgap
  obtain ⟨u, hu, he⟩ := hn hmr (hx'.trans (by linarith)) hgap
  rw [ht] at hu he
  have hu' := hstep hD m hm' (hg.2 _ hm').2 u hu
  have hsmall : ε * ‖X‖ ^ 2 ≤ δ/4 :=
    (mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (norm_nonneg _) hx' 2) hε.le).trans
      (div_mul_cancel₀ _ (by positivity)).le
  have hh : |sampleGain s q Q n w - logChange (1/2) z.2.2 n (fun i ↦ S.obs i w) u +
      slowCost z (central s d q n w) X| ≤ δ/2 := by
    exact he.trans (by linarith only [hsmall, hb.2.2.2])
  change |sampleGain s q Q n w - (criticalRate n*m * reference g n w -
    (criticalRate n*m)^2 / 2 - slowCost z (central s d q n w) X)| < δ
  change |logChange (1/2) z.2.2 n (fun i ↦ S.obs i w) u -
    (criticalRate n*m * reference g n w - (criticalRate n*m)^2/2)| < δ/2 at hu'
  rw [abs_le] at hh
  rw [abs_lt] at hu' ⊢
  constructor <;> linarith only [hh, hu']

end Asymptotics.FKMLCritical
