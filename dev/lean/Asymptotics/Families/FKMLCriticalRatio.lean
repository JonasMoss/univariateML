module

public import Asymptotics.Families.FKMLCriticalGainFit
public import Asymptotics.Families.FKMLDoubleRatio
import Asymptotics.Families.FKMLMultiSum
import Asymptotics.Families.FKMLMultiPath
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Coupled critical–regular FKML likelihood ratios

Both fits are functions of the same endpoint and ordinary score in the
limit. If the endpoint is fixed, its gain is zero. Otherwise the same
standard normal supplies the half-square for both active fits.

## Deviations
Fixed truth with correct holds. The regular part uses cone projections,
including when the slow shape is minus one. No universal chi-square
claim is made.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLMixed
open Asymptotics.Face Asymptotics.Endpoint
open Asymptotics.FKMLRegular (sampleGain sampleGain_measurable)
namespace Asymptotics.FKMLCritical

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {q : Chart} {Q T : ℕ → Ω → Chart} {r : ℝ} {f g : Free}

def response (hr : r ∈ Ico (-1 : ℝ) (1/2)) (f : Free) (u : ℝ × V) :=
  (if f.active then u.1 else 0, project hr f u.2)

theorem response_continuous (hr : r ∈ Ico (-1 : ℝ) (1/2)) (f : Free) :
    Continuous (response hr f) := by
  have h : Continuous (fun u : ℝ × V ↦ if f.active then u.1 else 0) := by
    cases f.active <;> simp <;> fun_prop
  exact h.prodMk ((project_continuous hr f).comp continuous_snd)

def gainValue (hr : r ∈ Ico (-1 : ℝ) (1/2)) (f : Free) (u : ℝ × V) :=
  (if f.active then u.1 ^ 2 / 2 else 0) - cost r u.2 (project hr f u.2)

theorem evaluate_response (ht : q.2.1 = 1/2) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1/2))
    (f : Free) (u : ℝ × V) :
    evaluate q u (response hr f u) = gainValue hr f u := by
  unfold evaluate response gainValue slowCost cost
  rw [ht]
  cases f.active <;> simp
  ring

theorem fit_control (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1/2) (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2))
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d f Q) :
    TendstoInMeasure P (fun n w ↦ fitPair d q Q n w - response hr f (scorePair s d q n w))
      atTop (fun _ ↦ 0) := by
  cases hl : f.loc with
  | false => exact (held_limit_and_score s d f hq ht hr hl hm hf).2
  | true =>
    have ht' : (orient d q).2.1 ∈ Ico (1/2 : ℝ) 1 := by rw [ht]; constructor <;> norm_num
    have hz := orient_domain d hq
    have hb := multi_bound_closed false (fromSide s d) hz ht' hr (.inl rfl)
      (fun c hc ↦ multi_left false hz ht' hr c hc (multi_path false hz ht' hr c hc))
    simpa only [fitPair, response, scorePair, Free.active, hl, Bool.true_or, ite_true,
      Bool.not_true] using (joint_of_bound_and_score s d f hq ht hr hl hm hf hb).2

omit [IsProbabilityMeasure P] in
private theorem close {E : Type*} [NormedAddCommGroup E] {X Y : ℕ → Ω → E}
    (h : TendstoInMeasure P (fun n w ↦ X n w - Y n w) atTop (fun _ ↦ 0))
    {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ i in highProbability P, ‖X i.1 i.2 - Y i.1 i.2‖ < ε := by
  simpa only [highProbability_iff, not_lt, sub_zero] using tendstoInMeasure_iff_norm.mp h ε hε

theorem joint_fits (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1/2) (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2))
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d f Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hg : MultiFit s hq d g T) :
    TendstoInDistribution (fun n w ↦ (scorePair s d q n w, fitPair d q Q n w, fitPair d q T n w))
      atTop (fun u ↦ (u, response hr f u, response hr g u)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (multivariateGaussian 0 (info (1/2) (orient d q).2.2))) := by
  have hy := scorePair_limit s d ht hr
  have hc := hy.continuous_comp
    (continuous_id.prodMk ((response_continuous hr f).prodMk (response_continuous hr g)))
  have hx := regime_limit s d f hq ht hr hm hf
  have hz := regime_limit s d g hq ht hr hn hg
  refine limit_of_sub_tendstoInMeasure hc (fun n ↦ (hy.forall_aemeasurable n).prodMk
    ((hx.forall_aemeasurable n).prodMk (hz.forall_aemeasurable n))) ?_
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  have hu := close (fit_control s d hq ht hr hm hf) hε
  have hv := close (fit_control s d hq ht hr hn hg) hε
  suffices ∀ᶠ i in highProbability P,
      ‖(scorePair s d q i.1 i.2, fitPair d q Q i.1 i.2, fitPair d q T i.1 i.2) -
        (scorePair s d q i.1 i.2, response hr f (scorePair s d q i.1 i.2),
          response hr g (scorePair s d q i.1 i.2))‖ < ε by
    simpa only [not_lt, sub_zero, Function.comp_apply, id_eq] using highProbability_iff.mp this
  filter_upwards [hu, hv] with i hi hj
  rw [Prod.mk_sub_mk, sub_self, Prod.norm_def, norm_zero, max_lt_iff, Prod.mk_sub_mk,
    Prod.norm_def, max_lt_iff]
  exact ⟨hε, hi, hj⟩


theorem joint_gains (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1/2) (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2))
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d f Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hg : MultiFit s hq d g T) :
    TendstoInDistribution (fun n w ↦ (sampleGain s q Q n w, sampleGain s q T n w)) atTop
      (fun u ↦ (gainValue hr f u, gainValue hr g u)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (multivariateGaussian 0 (info (1/2) (orient d q).2.2))) := by
  let F := fun y : (ℝ × V) × (ℝ × V) × (ℝ × V) ↦
    (evaluate (orient d q) y.1 y.2.1, evaluate (orient d q) y.1 y.2.2)
  have hc : Continuous F :=
    ((evaluate_continuous (orient d q)).comp
      (continuous_fst.prodMk (continuous_snd.fst))).prodMk
      ((evaluate_continuous (orient d q)).comp (continuous_fst.prodMk (continuous_snd.snd)))
  have h := (joint_fits s d hq ht hr hm hf hn hg).continuous_comp hc
  have hE : F ∘ (fun u ↦ (u, response hr f u, response hr g u)) =
      (fun u ↦ (gainValue hr f u, gainValue hr g u)) := by
    funext u
    simp only [F, Function.comp_apply, evaluate_response ht hr]
  rw [hE] at h
  refine fkml_pair_limit (A := sampleGain s q Q) (B := sampleGain s q T) h
    (sampleGain_measurable s q hm) (sampleGain_measurable s q hn) ?_ ?_
  · exact fun _ he ↦ close (fitted_expansion s d f hq ht hr hm hf) he
  · exact fun _ he ↦ close (fitted_expansion s d g hq ht hr hn hg) he

theorem ratio_law (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 = 1/2) (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1/2))
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : MultiFit s hq d f Q)
    (hn : ∀ n, AEMeasurable (T n) P) (hg : MultiFit s hq d g T) :
    TendstoInDistribution (fun n w ↦ 2 * (sampleGain s q Q n w - sampleGain s q T n w)) atTop
      (fun u ↦ 2 * (gainValue hr f u - gainValue hr g u)) (fun _ ↦ P)
      ((gaussianReal 0 1).prod (multivariateGaussian 0 (info (1/2) (orient d q).2.2))) := by
  have h := (joint_gains s d hq ht hr hm hf hn hg).continuous_comp
    (show Continuous (fun x : ℝ × ℝ ↦ 2 * (x.1 - x.2)) by fun_prop)
  exact h

end Asymptotics.FKMLCritical
