module

public import Asymptotics.Basic.MovingCoupling
public import Asymptotics.Families.SkewTHalfAgreement
public import Asymptotics.Families.SkewTHalfBulkLaw
public import Asymptotics.Families.SkewTHalfCoupling
public import Asymptotics.Families.SkewTHalfIndependence
public import Asymptotics.Families.SkewTHalfJoint
public import Asymptotics.Families.SkewTHalfReported

set_option linter.style.header false

/-! # The skew-t smoothing decision on an iid sample

The spacing comparison applies to any measurable choice that maximizes
the inclusive likelihood with probability tending to one. Conditional
sampling preserves this choice even when it depends on observation order.
The score limit has product law with the entire edge report.

## Deviations

Here the gain uses the fitted nuisance parameters in both likelihoods.
The Gaussian coordinates are scores evaluated at truth. This result does
not assert a limit for the fitted scale or inverse degrees of freedom.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewTHalfLaw
open TwoPieceStudentRegular (V)
open HalfStudentFiniteTruth (Q)
open SkewTHalfAgreement SkewTHalfAttainment SkewTHalfCoupling SkewTHalfMoments
open SkewTHalfQuantile SkewTHalfRace SkewTHalfReported SkewTHalfWin
open SkewTHalfUnique (winner)
open SkewTHalfLocalization (win)

abbrev Vec := EuclideanSpace ℝ (Fin 2)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
variable {b t : ℝ}

noncomputable def statistic (b t : ℝ) (n : ℕ) (y : Fin n → ℝ) (q : V) : Report × Vec :=
  (report (c b t) n y q, finNormalizedScore (score b t) y)

theorem measurable_statistic (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (n : ℕ) :
    Measurable (Function.uncurry (statistic b t n)) := by
  have h := (scoreMoments hb ht).measurable_score
  refine (measurable_report _ _).prodMk ?_
  unfold finNormalizedScore
  fun_prop

theorem statistic_perm (b t : ℝ) {n : ℕ} (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) (q : V) :
    statistic b t n (y ∘ σ) q = statistic b t n y q :=
  Prod.ext (report_perm _ σ y q)
    (congrArg ((sqrt n)⁻¹ • ·) (Equiv.sum_comp σ (fun i ↦ score b t (y i))))

theorem coupled_limit (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    {s : IIDSample P (Q b t)} {m : EstimatorSequence Ω V} {W : ℕ → Z → V}
    (hW : Coupled s m W)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    TendstoInMeasure R (fun n z ↦ report (c b t) n (obs b t n z.1) (W n z))
      atTop (fun z ↦ target ht z.1) := by
  let Y (n : ℕ) (z : Z) := report (c b t) n (obs b t n z.1) (W n z)
  have hY (n : ℕ) : Measurable (Y n) := (measurable_report (c b t) n).comp
    (((obs_measurable hb ht n).comp measurable_fst).prodMk (hW.meas n))
  have hc := hW.consistent hb ht (global_consistent hb ht s m hf)
  have he := hW.win hb ht (whp_win hb ht s m hf)
  unfold Consistent at hc
  refine MovingCoupling.in_measure hc he (fun n ↦ (hY n).aestronglyMeasurable) ?_
  have hfst : MeasurePreserving Prod.fst R stdExpSpace := measurePreserving_fst
  filter_upwards [hfst.quasiMeasurePreserving.ae (agreement hb ht),
    hfst.quasiMeasurePreserving.ae (SkewTHalfBulkLaw.good_ae hb ht)] with z hz hg
  exact fun N hN hq hw ↦ hz N hN (hg.subseq hN) _ hq hw

noncomputable abbrev limitLaw (b t : ℝ) :=
  stdExpSpace.prod (multivariateGaussian 0 (info b t))

theorem joint (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    TendstoInDistribution (fun n ω ↦ statistic b t n (data s n ω) (m.estimate n ω))
      atTop (fun z ↦ (target ht z.1, z.2)) (fun _ ↦ P) (limitLaw b t) := by
  obtain ⟨W,hW⟩ := couple hb ht s m
  have h := SkewTHalfJoint.joint_prod
    (A := fun n z ↦ report (c b t) n (obs b t n z.1) (W n z)) hb ht (measurable_target ht)
    (fun n ↦ ((measurable_report (c b t) n).comp
      (((obs_measurable hb ht n).comp measurable_fst).prodMk (hW.meas n))).aemeasurable)
    (coupled_limit hb ht hW hf)
  refine ⟨fun n ↦ (measurable_statistic hb ht n).comp_aemeasurable
    ((aemeasurable_data s n).prodMk (m.measurable_estimate n).aemeasurable),
    h.aemeasurable_limit, h.tendsto.congr fun n ↦ Subtype.ext ?_⟩
  exact hW.map_eq (f := statistic b t n) hb ht (measurable_statistic hb ht n) (statistic_perm b t)

/-- The sign of the compact slant is reversed for a left half. -/
theorem translated (right : Bool) (e : ℝ) (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (translatedLaw right e b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ translatedFit right e s n ω (m.estimate n ω)})
      atTop (𝓝 0)) :
    TendstoInDistribution (fun n ω ↦ statistic b t n (data (inwardSample right e s) n ω)
      (inwardParam right e (m.estimate n ω))) atTop
      (fun z ↦ (target ht z.1, z.2)) (fun _ ↦ P) (limitLaw b t) ∧
    Tendsto (fun n ↦ P {ω | inwardParam right e (m.estimate n ω) 2 = 1}) atTop
      (𝓝 (stdExpSpace {x | winner ht x = 0})) := by
  have h := joint hb ht (inwardSample right e s) (inwardEstimator right e m)
    (tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hf
      (Eventually.of_forall fun _ ↦ bot_le)
      (Eventually.of_forall fun n ↦ measure_mono
        (fun ω hbad hgood ↦ hbad (global_fit_inward right e s n ω hgood))))
  exact ⟨h, SkewTHalfIndependence.selection ht
    (fun n ω ↦ inwardParam right e (m.estimate n ω) 2 = 1)
    (h.continuous_comp continuous_fst.snd.snd.snd)⟩

end Asymptotics.SkewTHalfLaw
end
