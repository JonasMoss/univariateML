module

public import Asymptotics.Families.FKMLCanonical
public import Asymptotics.Families.FKMLTransitionGlobal
public import Asymptotics.Families.FKMLTransitionRight
public import Asymptotics.Families.FKMLTransitionCandidate
public import Asymptotics.Families.FKMLDoubleLocalization
import Mathlib.Tactic

set_option linter.style.header false

/-! # Physical CC and CF estimator laws

Issue #142. Use the original sample and an arbitrary measurable eventual
global choice. The reports are in the same gap and shape units as the
canonical experiments. No measurable selection appears in the conclusions.

## Deviations
For CF take the estimator marginal of the canonical ratio laws. An arbitrary
sequence need not give a likelihood in the domain at early sample sizes.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
open Asymptotics.FKMLMixed (MultiFit)
open Asymptotics.FKMLJoint (shapeShift vec)
namespace Asymptotics.FKMLUnits

local notation "c" => (1/2 : ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {m σ t : ℝ} {f : FKMLMixed.Free} {Q : ℕ → Ω → Chart}

open FKMLDouble in
theorem double_limit {hp : ((m, σ), c, c) ∈ domain}
    (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hp false f Q) :
    TendstoInDistribution (statistic s (standardized c ((m, σ), c, c) Q)) atTop
      (FKMLDouble.report f) (fun _ ↦ P) law := by
  refine (double s hm h).law (A := statistic s) (global_mle s f)
    (statistic_measurable s _ (measurable_standardized _ _ hm)) ?_
  intro M n w he
  simp only [statistic,he]

open FKMLTransition

omit [IsProbabilityMeasure P] in
theorem measurable_coords (t : ℝ) (hm : ∀ n, AEMeasurable (Q n) P) (n : ℕ) :
    AEMeasurable (fun w ↦ physicalCoords t n (Q n w)) P := by
  have hx := (measurable_toChart c t).comp_aemeasurable (hm n)
  have hv : Continuous (shapeShift c t n) := by unfold shapeShift vec; fun_prop
  exact ((aemeasurable_const.mul hx.fst.fst).prodMk (aemeasurable_const.mul hx.fst.snd)).prodMk
    (hv.measurable.comp_aemeasurable (hm n))

theorem transition_limit {hp : ((m, σ), c, t) ∈ domain} (ht : t ∈ Ioo c 1)
    (hf : FKMLDouble.twoFree f) (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hp true f Q) :
    TendstoInDistribution (fun n w ↦ physicalCoords t n (standardized c ((m, σ), c, t) Q n w))
      atTop (fun z : Input ↦ (project ht (shapes t f) (bothReport t z)).1)
      (fun _ ↦ P) (experiment t) :=
  (transition s hm h).limit (fun n _ ↦ physicalCoords t n)
    (measurable_coords t (measurable_standardized _ _ hm))
    (fun _ hM hfit ↦ FKMLTransition.global_mle s ht hf hM hfit)

theorem transition_right_limit {hp : ((m, σ), t, c) ∈ domain} (ht : t ∈ Ioo c 1)
    (hf : FKMLDouble.twoFree f) (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hp false f Q) :
    TendstoInDistribution (fun n w ↦ physicalCoords t n
      (reflectChart (standardized c ((m, σ), t, c) Q n w))) atTop
      (fun z : Input ↦ (project ht (shapes t f) (bothReport t z)).1)
      (fun _ ↦ P) (experiment t) :=
  (transition_right s hm h).limit (fun n _ q ↦ physicalCoords t n (reflectChart q))
    (measurable_coords t (reflected_measurable (measurable_standardized _ _ hm)))
    (fun _ hM hfit ↦ right_global_mle s ht hf hM hfit)

theorem single_limit {hp : ((m, σ), c, t) ∈ domain} (ht : t ∈ Ioo c 1)
    (k : Single) (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hp true k.mask Q) :
    TendstoInDistribution (fun n w ↦ Single.error t n (standardized c ((m, σ), c, t) Q n w) k)
      atTop (fun z ↦ (k.jointReport t z).1) (fun _ ↦ P) (experiment t) := by
  refine (transition s hm h).limit (fun n _ q ↦ Single.error t n q k) ?_
    (fun _ hM hfit ↦ (k.ratio_limit s ht hM hfit).continuous_comp continuous_fst)
  intro n
  have hc : Continuous (fun q ↦ Single.error t n q k) := by
    cases k <;> simp only [Single.error] <;> fun_prop
  exact hc.measurable.comp_aemeasurable (measurable_standardized _ _ hm n)

theorem single_right_limit {hp : ((m, σ), t, c) ∈ domain} (ht : t ∈ Ioo c 1)
    (k : Single) (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hp false k.mask Q) :
    TendstoInDistribution (fun n w ↦ Single.rightError t n (standardized c ((m, σ), t, c) Q n w) k)
      atTop (fun z ↦ (Single.reverseReport (k.jointReport t z) k).1)
      (fun _ ↦ P) (experiment t) := by
  refine (transition_right s hm h).limit (fun n _ q ↦ Single.rightError t n q k) ?_
    (fun _ hM hfit ↦ (k.right_ratio_limit s ht hM hfit).continuous_comp continuous_fst)
  intro n
  have hc : Continuous (fun q ↦ Single.rightError t n q k) := by
    cases k <;> simp only [Single.rightError] <;> fun_prop
  exact hc.measurable.comp_aemeasurable (measurable_standardized _ _ hm n)

/-- Multiplier taking the canonical CF singleton back to the data units. -/
def singleFactor (σ : ℝ) : Single → ℝ
  | .location | .scale => σ / c
  | _ => 1

def singleError (mirror : Bool) (m σ t : ℝ) (n : ℕ) (q : Chart) : Single → ℝ
  | .location => (n:ℝ)^t * (q.1.1-m)
  | .scale => (n:ℝ)^t * (q.1.2-σ)
  | .fractional => (n:ℝ)^t * ((if mirror then q.2.1 else q.2.2)-t)
  | .critical => Endpoint.criticalRate n * ((if mirror then q.2.2 else q.2.1)-c)

theorem single_physical {hp : ((m, σ), c, t) ∈ domain} (ht : t ∈ Ioo c 1)
    (k : Single) (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hp true k.mask Q) :
    TendstoInDistribution (fun n w ↦ singleError false m σ t n (Q n w) k) atTop
      (fun z ↦ singleFactor σ k * (k.jointReport t z).1) (fun _ ↦ P) (experiment t) := by
  have hs : 0 < σ := hp.1
  refine ((single_limit s ht k hm h).continuous_comp
    (show Continuous (fun x : ℝ ↦ singleFactor σ k * x) by fun_prop)).congr
    (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  cases k <;>
    simp [singleFactor,singleError,Single.error,standardized,standard,units,change] <;>
    field_simp

theorem single_right_physical {hp : ((m, σ), t, c) ∈ domain} (ht : t ∈ Ioo c 1)
    (k : Single) (hm : ∀ n, AEMeasurable (Q n) P) (h : MultiFit s hp false k.mask Q) :
    TendstoInDistribution (fun n w ↦ singleError true m σ t n (Q n w) k) atTop
      (fun z ↦ singleFactor σ k * (Single.reverseReport (k.jointReport t z) k).1)
      (fun _ ↦ P) (experiment t) := by
  have hs : 0 < σ := hp.1
  refine ((single_right_limit s ht k hm h).continuous_comp
    (show Continuous (fun x : ℝ ↦ singleFactor σ k * x) by fun_prop)).congr
    (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  cases k <;>
    simp [singleFactor,singleError,Single.rightError,standardized,standard,units,change] <;>
    field_simp

end Asymptotics.FKMLUnits
