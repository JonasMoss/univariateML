module

public import Asymptotics.Basic.MovingCoupling
public import Asymptotics.Families.SkewTHalfBulkLaw
public import Asymptotics.Families.SkewTHalfHard
public import Asymptotics.Families.SkewTHalfPair
public import Asymptotics.Families.SkewTHalfRegret

set_option linter.style.header false

/-! # Negligible gain from reoptimizing the hard half-Student fit

Couple the global and hard estimators jointly with the ordered sample.
Consistency holds in measure for the pair. On every path along which
both estimates converge and the global estimator wins, the hard regret
vanishes. Transporting the row laws back preserves this comparison for
arbitrary measurable tie choices.

## Deviations

The global choice must maximize with probability tending to one. The
hard choice is assumed to maximize almost surely for n ≥ 3. More generally
the argument bounds any consistent admissible competitor.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.SkewTHalfRegretLaw

open TwoPieceStudentRegular (V)
open HalfSkewStudentConfine (D truth)
open HalfStudentFiniteTruth (Q)
open SkewTHalfCoupling SkewTHalfAttainment SkewTHalfWin SkewTHalfHard
open SkewTHalfRace (obs obs_measurable)
open SkewTHalfLocalization (win)
open SkewTHalfRegret

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {b t : ℝ}

private theorem pair_consistent {W U : ℕ → Z → V} {p : V}
    (hW : Consistent R W p) (hU : Consistent R U p) :
    TendstoInMeasure R (fun n z ↦ (W n z, U n z)) atTop (fun _ ↦ (p,p)) := by
  intro ε hε
  have h := (hW ε hε).add (hU ε hε)
  rw [add_zero] at h
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds h (fun _ ↦ bot_le)
  intro n
  refine le_trans ?_ (measure_union_le _ _)
  apply measure_mono
  intro z hz
  simpa only [mem_ofPred_eq, Prod.edist_eq, le_max_iff, mem_union] using hz

private theorem mem_domain {s : IIDSample P (Q b t)} {r : EstimatorSequence Ω V}
    {U : ℕ → Z → V} (hU : Coupled s r U) (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (hr : ∀ᶠ n in atTop, ∀ᵐ ω ∂P, r.estimate n ω ∈ D) :
    ∀ᵐ z ∂R, ∀ᶠ n in atTop, U n z ∈ D := by
  have hc (i : Fin 4) : Measurable (fun p : V ↦ p i) :=
    (PiLp.continuous_apply 2 _ i).measurable
  have hD : MeasurableSet D := (measurableSet_lt measurable_const (hc 1)).inter
    ((measurableSet_Icc.preimage (hc 2)).inter (measurableSet_Icc.preimage (hc 3)))
  obtain ⟨N, hN⟩ := eventually_atTop.mp hr
  have h (n : ℕ) : ∀ᵐ z ∂R, N ≤ n → U n z ∈ D := by
    by_cases hn : N ≤ n
    · suffices h : ∀ᵐ z ∂R, U n z ∈ D from h.mono fun _ hz _ ↦ hz
      apply ae_iff.mpr
      exact (hU.measure_eq hb ht (n := n) (A := fun _ p ↦ p ∉ D)
        (hD.compl.preimage measurable_snd) (fun _ _ _ ↦ Iff.rfl)).trans (ae_iff.mp (hN n hn))
    exact ae_of_all _ fun _ h ↦ (hn h).elim
  exact (ae_all_iff.mpr h).mono fun _ hz ↦ eventually_atTop.mpr ⟨N, hz⟩

private theorem measurable_coupled (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    {n : ℕ} {w u : Z → V} (hw : Measurable w) (hu : Measurable u) :
    Measurable (fun z : Z ↦ regret n (obs b t n z.1) (w z) (u z)) := by
  have hobs : Measurable (fun z : Z ↦ obs b t n z.1) :=
    (obs_measurable hb ht n).comp measurable_fst
  have h := (measurable_regret n).comp (hobs.prodMk (hw.prodMk hu))
  exact h

variable [IsProbabilityMeasure P]

private theorem coupled (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0))
    (r : EstimatorSequence Ω V) (hc : Consistent P r.estimate (truth b t))
    (hr : ∀ᶠ n in atTop, ∀ᵐ ω ∂P, r.estimate n ω ∈ D)
    {W U : ℕ → Z → V} (hW : Coupled s m W) (hU : Coupled s r U) :
    TendstoInMeasure R (fun n z ↦ regret n (obs b t n z.1) (W n z) (U n z))
      atTop (fun _ ↦ 0) := by
  let Y (n : ℕ) (z : Z) := regret n (obs b t n z.1) (W n z) (U n z)
  have hY (n : ℕ) : Measurable (Y n) := measurable_coupled hb ht (n := n) (hW.meas n) (hU.meas n)
  refine MovingCoupling.in_measure
    (pair_consistent (hW.consistent hb ht (global_consistent hb ht s m hf))
      (hU.consistent hb ht hc))
    (hW.win hb ht (whp_win hb ht s m hf)) (fun n ↦ (hY n).aestronglyMeasurable) ?_
  have hfst := (measurePreserving_fst (μ := stdExpSpace)
    (ν := (volume : Measure unitInterval))).quasiMeasurePreserving
  filter_upwards [hfst.ae (regret_limit hb ht), hfst.ae (SkewTHalfBulkLaw.good_ae hb ht),
    mem_domain hU hb ht hr] with z hz hg hd
  intro N hN hwu hw
  exact hz N hN (hg.subseq hN) _ hwu.fst_nhds hw _ hwu.snd_nhds (hN.eventually hd)

theorem competitor (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0))
    (r : EstimatorSequence Ω V) (hc : Consistent P r.estimate (truth b t))
    (hr : ∀ᶠ n in atTop, ∀ᵐ ω ∂P, r.estimate n ω ∈ D) :
    TendstoInMeasure P (fun n ω ↦ regret n (data s n ω) (m.estimate n ω) (r.estimate n ω))
      atTop (fun _ ↦ 0) := by
  obtain ⟨W,U,hW,hU,he⟩ := SkewTHalfPair.pair hb ht s m r
  let Y (n : ℕ) (z : Z) := regret n (obs b t n z.1) (W n z) (U n z)
  have hY (n : ℕ) : Measurable (Y n) := measurable_coupled hb ht (n := n) (hW.meas n) (hU.meas n)
  have hconv : TendstoInMeasure R Y atTop (fun _ ↦ 0) := coupled hb ht s m hf r hc hr hW hU
  intro ε hε
  refine (hconv ε hε).congr fun n ↦ ?_
  let A (ω : Ω) := regret n (data s n ω) (m.estimate n ω) (r.estimate n ω)
  have hA : AEMeasurable A P := by
    have h := (measurable_regret n).comp_aemeasurable ((aemeasurable_data s n).prodMk
      ((m.measurable_estimate n).prodMk (r.measurable_estimate n)).aemeasurable)
    exact h
  have hid : IdentDistrib (Y n) A R P :=
    ⟨(hY n).aemeasurable, hA, he (n := n) (f := fun y p ↦ regret n y p.1 p.2)
      (measurable_regret n) (fun σ y p ↦ regret_perm σ y p.1 p.2)⟩
  exact hid.measure_mem_eq (s := {x : ℝ | ε ≤ edist x 0})
    (measurableSet_le measurable_const (measurable_id.edist measurable_const))

theorem vanishes (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0))
    (r : EstimatorSequence Ω V)
    (hr : ∀ n, 3 ≤ n → ∀ᵐ ω ∂P, hardFit s n ω (r.estimate n ω)) :
    TendstoInMeasure P (fun n ω ↦ regret n (data s n ω) (m.estimate n ω) (r.estimate n ω))
      atTop (fun _ ↦ 0) :=
  competitor hb ht s m hf r (hard_consistent hb ht s r hr)
    ((eventually_ge_atTop 3).mono fun n hn ↦ (hr n hn).mono fun _ h ↦ h.1)

end Asymptotics.SkewTHalfRegretLaw
