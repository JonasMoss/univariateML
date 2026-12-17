module

public import Asymptotics.Families.GedTransferCoupling
public import Asymptotics.Families.GedPhysicalScore
public import Asymptotics.Families.GedLocalRace
import TauCeti.Analysis.SpecialFunctions.Gamma.Basic

set_option linter.style.header false

/-! # Observable GED fit and limiting coordinates

The report contains the errors in reported mean and standard deviation,
the reciprocal shape, each multiplied by the sample size, the gains over
the shortest compatible uniform cover and over the true uniform law, and
the exact uniform indicator. Its limit reads the same coordinates from
the winning trial on the marked Poisson path.

## Deviations

The support is the unit interval. Invalid parameter values are totalized
only for measurability. Their values do not enter the chart identity.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GedTransfer
open BhattRace BhattExperiment GedMovingGain Twopiece3SgedUniformChart
open GedPhysical (Param breadth)
open GedLocal (start_measurable)
open GedMovingSelection (summary outcome)

abbrev Summary := (Point × ℝ) × ℝ × (ℝ × ℝ)
abbrev Report := (ℝ × ℝ × ℝ) × (ℝ × ℝ) × ℝ

noncomputable def report (r : ℝ) (held : Bool) (n : ℕ) (x : Fin n → ℝ) (q : Param) :
    Report :=
  let sd := breadth q * sqrt (varianceExt q.2 r)
  let v := GedPhysical.score r x q
  ((n * (q.1.1 - 1/2), n * (sd - 1 / sqrt 12), n * q.2),
    (v + n * log (BhattCover.length held (1/2) x), v), if q.2 = 0 then 1 else 0)

noncomputable def readout (y : Summary) (v : ℝ) : Report :=
  ((y.2.2.1, y.2.2.2, y.1.1.2), (y.1.2, y.1.2 + v), y.2.1)

variable {r : ℝ} {held : Bool} {n : ℕ} {w : Path} {p : Point}

noncomputable def target (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1) (w : Path) : Report :=
  readout (outcome r held w (GedWinner.winner (fraction r) held (fraction_pos hr) w))
    (base held w true + base held w false)

theorem readout_continuous : Continuous (Function.uncurry readout) := by
  unfold Function.uncurry readout
  fun_prop

theorem target_measurable (held : Bool) (hr : r ∈ Ioo (0 : ℝ) 1) :
    Measurable (target held hr) := by
  have hw := GedWinner.measurable_winner (fraction r) held (fraction_pos hr)
  have hv := GedWinner.measurable_value (fraction r) held (fraction_pos hr)
  have hl := BhattSelector.base_measurable held true
  have hr' := BhattSelector.base_measurable held false
  refine readout_continuous.measurable.comp (Measurable.prodMk ?_ (hl.add hr'))
  exact (hw.prodMk hv).prodMk ((Measurable.ite (measurableSet_eq_fun hw measurable_const)
    measurable_const measurable_const).prodMk
    ((((hl.add hw.fst.fst).sub (hr'.add hw.fst.snd)).div_const 2).prodMk
      (((hl.add hw.fst.fst).add (hr'.add hw.fst.snd)).neg.div_const (sqrt 12))))

private theorem half_meas : Measurable halfExt := by
  unfold halfExt
  exact (measurable_Gamma.comp (by fun_prop)).div
    (measurable_const.mul (measurable_Gamma.comp (by fun_prop)))

private theorem variance_meas (r : ℝ) : Measurable fun t ↦ varianceExt t r := by
  have hh := half_meas
  have hs : Measurable secondExt := by
    unfold secondExt
    exact (measurable_Gamma.comp (by fun_prop)).div
      (measurable_const.mul (measurable_Gamma.comp (by fun_prop)))
  unfold varianceExt
  fun_prop

theorem report_measurable (r : ℝ) (held : Bool) (n : ℕ) :
    Measurable (Function.uncurry (report r held n)) := by
  have hh := half_meas
  have hb : Measurable breadth := by unfold breadth; fun_prop
  have hv := variance_meas r
  have hs := GedPhysical.score_measurable r n
  have hl := BhattCover.length_measurable held (1/2) n
  unfold Function.uncurry report
  refine Measurable.prodMk (Measurable.prodMk (by fun_prop)
    (Measurable.prodMk ?_ (by fun_prop))) (Measurable.prodMk
    ((hs.add (measurable_const.mul (hl.comp measurable_fst).log)).prodMk hs)
    (Measurable.ite (measurableSet_eq_fun measurable_snd.snd measurable_const)
      measurable_const measurable_const))
  exact measurable_const.mul (((hb.comp measurable_snd).mul
    (hv.comp measurable_snd.snd).sqrt).sub measurable_const)

theorem report_perm (r : ℝ) (held : Bool) (σ : Equiv.Perm (Fin n))
    (x : Fin n → ℝ) (q : Param) :
    report r held n (x ∘ σ) q = report r held n x q := by
  simp only [report, GedPhysical.score_perm, BhattCover.length_perm]

theorem report_eq (r : ℝ) (held : Bool) (w : Path) (hn : 0 < n)
    (hb : hardValue held w n = -(n : ℝ) * log (BhattCover.length held (1 / 2) (row w n)))
    (hp : p ∈ insert 0 (GedMovingSelection.finite r held w n)) :
    report r held n (row w n) (physical held w n p) =
      readout (summary r held w n p) (hardValue held w n) := by
  have ht : 0 ≤ p.2 := by
    rcases hp with rfl | hp
    · exact le_rfl
    exact hp.1.1.le
  have hh : p.2 = 0 ↔ p = 0 := by
    rcases hp with rfl | hp
    · simp
    exact iff_of_false hp.1.1.ne'
      (fun h ↦ hp.1.1.ne' (congrArg Prod.snd h))
  have hn' := (Nat.cast_pos.mpr hn : 0 < (n : ℝ))
  simp only [report, physical_score r held w hn p hp, readout, summary, GedMovingSelection.report,
    GedMovingSelection.sd, breadth_eq r held w hn, mean_eq r held w hn ht,
    show (physical held w n p).2 = p.2 / n from rfl, hb]
  simp [div_eq_zero_iff, hn.ne', hh, mul_div_cancel₀ _ hn'.ne']

theorem anchor_measurable (held b : Bool) :
    Measurable (fun w : Path ↦ anchor held w.1 b) := by
  cases held
  · exact (BhattSigns.first_measurable b).comp measurable_fst
  · exact measurable_const

theorem chart_measurable (held : Bool) (n : ℕ) :
    Measurable (fun z : Path × Param ↦ chart held z.1 n z.2) := by
  have hl := start_measurable held n true
  have hr := start_measurable held n false
  unfold chart
  refine Measurable.ite (measurableSet_lt measurable_const measurable_snd.snd)
    (Measurable.prodMk (Measurable.prodMk ?_ ?_) (by fun_prop)) measurable_const
  · exact Measurable.sub (by fun_prop) (hl.comp measurable_fst)
  · exact Measurable.sub (by fun_prop) (hr.comp measurable_fst)

end Asymptotics.GedTransfer
