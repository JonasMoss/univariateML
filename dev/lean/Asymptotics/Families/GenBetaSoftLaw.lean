module

public import Asymptotics.Families.GenBetaSoftTransfer
public import Asymptotics.Families.GenBetaSoftTransition

set_option linter.style.header false

/-! # Generalized beta at a power law ending below the held endpoint

For any measurable global choice, the transition location and fitted
width have a common Poisson limit. The root-n rate error has an
independent Gaussian limit. The exact sharp decision is retained.

## Deviations

The log distances have a fixed positive shift. The reported location
is the transition log q / a for a finite fit and the fitted lower
support point for a sharp fit. No uniqueness assumption is imposed.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaSoft
noncomputable section

open ProbabilityTheory Face LeftGammaRace
open scoped ENNReal
variable {n : ℕ} {r c : ℝ} {x : Fin n → ℝ} {v : ℝ × ℝ} {q : ℝ}

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {s : IIDSample P (expMeasure r)} {m : EstimatorSequence Ω (ℝ × ℝ)}
  {Q : EstimatorSequence Ω ℝ}

open LeftGammaClosure LeftGammaJointRace Twopiece4GedGlobalPoisson Twopiece4GedPathLaw

abbrev Report := ((ℝ × ℝ) × ℝ) × ℝ

def report (s : IIDSample P (expMeasure r)) (c : ℝ)
    (m : EstimatorSequence Ω (ℝ × ℝ)) (Q : EstimatorSequence Ω ℝ) (n : ℕ) (ω : Ω) : Report :=
  ((((m.estimate n ω).2, scaled s c m Q n ω),
    rootNError (fun n w ↦ (m.estimate n w).1) r n ω), hardBranch (m.estimate n ω).2)

def limit (r : ℝ) (z : Z × ℝ) : Report :=
  (((globalShape z.1, -(globalTuple z.1).2), -r * z.2), hardBranch (globalShape z.1))

theorem Global.joint (hw : Global s c m Q) (hr : 0 < r) (hc : 0 < c) :
    TendstoInDistribution (report s c m Q) atTop (limit r) (fun _ ↦ P) jointLaw := by
  let reflect (z : Report) : Report := (((z.1.1.1, -z.1.1.2), z.1.2), z.2)
  have h := (selected_joint_limit hr s m (hw.approx hr hc) (hw.bulk hr hc)
    (hw.gap hr hc (preliminary hr hc s))).continuous_comp (show Continuous reflect by
      unfold reflect; fun_prop)
  apply limit_of_sub_tendstoInMeasure h
  · intro n
    have hm := m.measurable_estimate n
    have hh : Measurable (fun t : ℝ ↦ hardBranch t) :=
      Measurable.ite (measurableSet_eq_fun measurable_id measurable_const)
        measurable_const measurable_const
    exact ((hm.snd.aemeasurable.prodMk (scaled_measurable s c m Q n)).prodMk
      ((hm.fst.sub_const r).const_mul _).aemeasurable).prodMk (hh.comp hm.snd).aemeasurable
  · have he := hw.transition_small hr hc
    rw [tendstoInMeasure_iff_norm] at he ⊢
    intro ε hε
    simpa [Function.comp_def, report, reflect, Prod.norm_def, sub_neg_eq_add] using he ε hε

end
end Asymptotics.GenBetaSoft
end
