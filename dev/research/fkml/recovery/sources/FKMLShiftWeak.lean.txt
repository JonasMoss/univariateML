module

public import Asymptotics.Families.FKMLShiftBridge
import all Asymptotics.Families.FKMLMixedHeldPole
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Weak limit from the FKML location and slow-shape comparison

## Deviations
Issue #114. This transfer takes the bounded-window comparison with a
reference with a joint endpoint and score limit as a hypothesis. It retains the projected
Gaussian limit at the lower shape constraint.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.FKMLRegular Asymptotics.Endpoint
namespace Asymptotics.FKMLMixed

attribute [local instance] poissonLaw_probability

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {q : Chart} {Q B : ℕ → Ω → Chart}

/-- The endpoint and slow-shape limits are independent in either orientation. -/
theorem weak_of_peak_close (s : IIDSample P unitLaw) (d : Bool)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P)
    (hp : PeakLaw (gaps s d q) (scaledShift d q B) (central s d q))
    (hc : CloseLS s d q Q B) :
    TendstoInDistribution (fun n w ↦ (scaledShift d q Q n w, slowError d q Q n w)) atTop
      (fun z : PoissonSpace × V ↦ (poissonRoot (1 / (orient d q).2.1) z.1,
        slowProjection (orient d q).2.1 (orient d q).2.2 (z.2 2))) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) := by
  unfold PeakLaw at hp
  let x := orient d q
  have hπ : Continuous (slowProjection x.2.1 x.2.2) := by
    unfold slowProjection
    by_cases h : x.2.2 = -1 <;> simp only [h, ↓reduceIte] <;> fun_prop
  have ha := PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2
  have hj : TendstoInDistribution (fun n w ↦ (scaledShift d q B n w, targetLS s d q n w)) atTop
      (fun z : PoissonSpace × V ↦ (poissonRoot (1 / x.2.1) z.1,
        slowProjection x.2.1 x.2.2 (z.2 2))) (fun _ ↦ P)
      ((poissonLaw (1 / x.2.1)).prod (multivariateGaussian 0 (info x.2.1 x.2.2))) :=
    hp.continuous_comp (continuous_fst.fst.prodMk (hπ.comp (ha.comp continuous_snd)))
  have hQ (n : ℕ) : AEMeasurable (fun w ↦ (scaledShift d q Q n w, slowError d q Q n w)) P := by
    refine (shift_measurable d q hm n).prodMk ?_
    unfold slowError
    cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  refine limit_of_sub_tendstoInMeasure hj hQ ?_
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  let F (n : ℕ) (w : Ω) := (scaledShift d q Q n w, slowError d q Q n w) -
    (scaledShift d q B n w, targetLS s d q n w)
  suffices ∀ᶠ i in highProbability P, ‖F i.1 i.2‖ < ε by
    simpa only [sub_zero, not_lt] using highProbability_iff.mp this
  have hmin : BoundedInProbability P (minLS s d q) :=
    min_tight ht ⟨hr.1, by linarith [hr.2]⟩ (gaps s d q)
  apply highProbability_of_bounded hmin
  intro R hR
  apply highProbability_of_bounded (boundedInProbability_of_limit
    (hj.continuous_comp continuous_snd))
  intro T hT
  apply highProbability_of_bounded (boundedInProbability_of_limit
    (hj.continuous_comp continuous_fst))
  intro S hS
  refine highProbability_of_ae_imp (Eventually.of_forall (fun _ ↦ True.intro)) ?_ ?_
  · intro n
    have hb := hj.forall_aemeasurable n
    have hm' := (Threshold.aemeasurable_sampleMin (gaps s d q) n).const_mul ((n : ℝ) ^ x.2.1)
    simp only [imp_iff_not_or, ofPred_or]
    apply (nullMeasurableSet_le hb.fst.norm aemeasurable_const).compl.union
    apply (nullMeasurableSet_le hb.snd.norm aemeasurable_const).compl.union
    apply (nullMeasurableSet_le hm'.norm aemeasurable_const).compl.union
    exact nullMeasurableSet_lt ((hQ n).sub hb).norm aemeasurable_const
  filter_upwards [hc (S + T + R) (by positivity) ε hε] with w hw
  filter_upwards [hw] with n hn _ hs ht' hr'
  simp only [Function.comp_apply, Real.norm_eq_abs] at hs ht' hr'
  unfold F
  rw [Prod.mk_sub_mk, Prod.norm_def, max_lt_iff, Real.norm_eq_abs, Real.norm_eq_abs]
  exact hn (hs.trans (by linarith)) (ht'.trans (by linarith)) (hr'.trans (by linarith))

/-- The endpoint and slow-shape limits are independent in either orientation. -/
theorem weak_of_close (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hm : ∀ n, AEMeasurable (Q n) P) (hmB : ∀ n, AEMeasurable (B n) P)
    (hfB : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) B)
    (hc : CloseLS s d q Q B) :
    TendstoInDistribution (fun n w ↦ (scaledShift d q Q n w, slowError d q Q n w)) atTop
      (fun z : PoissonSpace × V ↦ (poissonRoot (1 / (orient d q).2.1) z.1,
        slowProjection (orient d q).2.1 (orient d q).2.2 (z.2 2))) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (multivariateGaussian 0 (info (orient d q).2.1 (orient d q).2.2))) := by
  exact weak_of_peak_close s d ht hr hm (location_peak s d hq ht hr hmB hfB) hc

end Asymptotics.FKMLMixed
