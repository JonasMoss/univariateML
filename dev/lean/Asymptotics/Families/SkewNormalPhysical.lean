module

public import Asymptotics.Families.SkewNormalEntry
public import Asymptotics.Families.SkewNormalReport
public import Asymptotics.Families.SkewNormalProfile

set_option linter.style.header false

/-! # Measurable physical reports for a global skew-normal fit

The input to the continuous limiting transformation consists of the
experimental coordinates, the hard decision, the first depth, the
log likelihood gain and the empirical moments. On the localization
event the transformation recovers the actual physical report exactly.

## Deviations

Off the localization event the report uses total real division and
logarithms. Exact recovery is asserted on the localization event only.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.SkewNormalPhysical
open HalfNormalSelectionConfine HalfNormalSelectionRate HalfNormalSelectionWidth
open HalfStudentNormalConfine (Q)
open SkewNormalChart SkewNormalProfile SkewNormalEntry SkewNormalReport

noncomputable def raw (b : ℝ) (n : ℕ) (y : Fin n → ℝ) (q : V) : Raw :=
  (((point b n y q, if q 2 = 1 then 1 else 0),
    (n*c b*low n y, log (likelihood y q) - log (likelihood y (hard n y))),
    (avg n y, (sqrt n)⁻¹)), sqrt n*(sq n y - b^2))

private theorem gain_measurable (n : ℕ) :
    Measurable (fun z : (Fin n → ℝ) × V ↦
      log (likelihood z.1 z.2) - log (likelihood z.1 (hard n z.1))) := by
  have h : Measurable (fun z : (Fin n → ℝ) × V ↦ (z.1, hard n z.1)) :=
    measurable_fst.prodMk ((hard_measurable n).comp measurable_fst)
  exact (likelihood_measurable (n := n)).log.sub ((likelihood_measurable.comp h).log)

theorem raw_measurable (b : ℝ) (n : ℕ) :
    Measurable (Function.uncurry (raw b n)) := by
  have hl := (low_cont n).measurable
  have ha := (avg_cont n).measurable
  have hu := (sq_cont n).measurable
  have hh : Measurable (fun z : (Fin n → ℝ) × V ↦ if z.2 2 = 1 then (1 : ℝ) else 0) :=
    Measurable.ite (measurableSet_eq_fun (by fun_prop) measurable_const)
      measurable_const measurable_const
  unfold Function.uncurry raw
  refine ((Measurable.prodMk ?_ hh).prodMk
    ((Measurable.prodMk ?_ (gain_measurable n)).prodMk ?_)).prodMk ?_
  · unfold point transition
    fun_prop
  all_goals fun_prop

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {b : ℝ}

noncomputable def output (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (n : ℕ) (ω : Ω) :=
  let y := data s n ω
  let q := m.estimate n ω
  physical b n (low n y) (sq n y) (log (likelihood y q) - log (likelihood y (hard n y)))
    (if q 2 = 1 then 1 else 0) q

theorem output_measurable (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V) (n : ℕ) :
    AEMeasurable (output s m n) P := by
  let F (z : (Fin n → ℝ) × V) :=
    physical b n (low n z.1) (sq n z.1)
      (log (likelihood z.1 z.2) - log (likelihood z.1 (hard n z.1)))
      (if z.2 2 = 1 then 1 else 0) z.2
  have hF : Measurable F := by
    have hl := (low_cont n).measurable
    have hu := (sq_cont n).measurable
    have hg := gain_measurable n
    have hh : Measurable (fun z : (Fin n → ℝ) × V ↦ if z.2 2 = 1 then (1 : ℝ) else 0) :=
      Measurable.ite (measurableSet_eq_fun (by fun_prop) measurable_const)
        measurable_const measurable_const
    unfold F physical transition
    fun_prop
  exact hF.comp_aemeasurable ((data_measurable s n).prodMk
    (m.measurable_estimate n).aemeasurable)

theorem finish_output [IsProbabilityMeasure P] (hb : 0 < b) (s : IIDSample P (Q b))
    (m : EstimatorSequence Ω V)
    {n : ℕ} {ω : Ω} (hg : good s m n ω) :
    finish b (raw b n (data s n ω) (m.estimate n ω)) = output s m n ω := by
  obtain ⟨hn, hx, hf, hs, _, hv, _⟩ := hg
  apply finish_eq hb hn hf.1 hs hv
  rw [avg_eq, sq_eq]
  exact profile_eq s hn ω hx hf hs

end Asymptotics.SkewNormalPhysical
