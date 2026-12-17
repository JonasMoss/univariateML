module

public import Asymptotics.Basic.MovingCoupling
public import Asymptotics.Families.SkewTHalfBulkLaw
public import Asymptotics.Families.SkewTHalfCoupling
public import Asymptotics.Families.SkewTHalfRegret

set_option linter.style.header false

/-! # Transferring the cost of fixing inverse degrees of freedom

Compare the hard log likelihood at a fitted scale before and after
fixing the inverse degrees of freedom at the truth. Divide the positive
improvement by the displacement in root-sample-size units. The cost is
zero when the coordinate is already exact.

## Deviations

The pathwise bound on the normalized cost is a hypothesis. The transfer
requires a measurable choice which maximizes the inclusive likelihood
with probability tending to one.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.SkewTHalfPin

open TwoPieceStudentRegular (V)
open HalfSkewStudentConfine (D truth)
open HalfStudentFiniteTruth (Q)
open SkewTHalfAttainment SkewTHalfCoupling SkewTHalfWin SkewTHalfRegret
open SkewTHalfBulk (Good)
open SkewTHalfLocalization (win)
open SkewTHalfRace (obs obs_measurable)

variable {b t : ℝ}

noncomputable def pin (t : ℝ) (q : V) : V := WithLp.toLp 2 ![q 0, q 1, q 2, t]

noncomputable def cost (t : ℝ) (n : ℕ) (y : Fin n → ℝ) (q : V) :=
  max 0 (hardLog n y (pin t q) - hardLog n y q) / (sqrt n * |q 3 - t|)

theorem pin_mem (ht : t ∈ Icc (0 : ℝ) 1) {q : V} (hq : q ∈ D) : pin t q ∈ D :=
  ⟨hq.1, hq.2.1, ht⟩

theorem pin_continuous (t : ℝ) : Continuous (pin t) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  have hc (j : Fin 4) : Continuous (fun q : V ↦ q j) := PiLp.continuous_apply 2 _ j
  fin_cases i
  · exact hc 0
  · exact hc 1
  · exact hc 2
  · exact continuous_const

theorem cost_perm (t : ℝ) {n : ℕ} (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) (q : V) :
    cost t n (y ∘ σ) q = cost t n y q := by
  simp only [cost, hardLog_perm]

theorem measurable_cost (t : ℝ) (n : ℕ) : Measurable (Function.uncurry (cost t n)) := by
  have hp := (pin_continuous t).measurable
  have hg : Measurable (fun z : (Fin n → ℝ) × V ↦ (z.1, z.2, pin t z.2)) :=
    measurable_fst.prodMk (measurable_snd.prodMk (hp.comp measurable_snd))
  have hden : Measurable (fun z : (Fin n → ℝ) × V ↦ sqrt n * |z.2 3 - t|) := by fun_prop
  have h := ((measurable_regret n).comp hg).div hden
  exact h

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem transfer (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0))
    (h : ∀ᵐ x ∂stdExpSpace, ∀ N : ℕ → ℕ, Tendsto N atTop atTop →
      Good b t (N := N) (fun j ↦ obs b t (N j) x) → ∀ q : ℕ → V,
      Tendsto q atTop (𝓝 (truth b t)) → (∀ᶠ j in atTop, win (obs b t (N j) x) (q j)) →
      Tendsto (fun j ↦ cost t (N j) (obs b t (N j) x) (q j)) atTop (𝓝 0)) :
    TendstoInMeasure P (fun n ω ↦ cost t n (data s n ω) (m.estimate n ω)) atTop
      (fun _ ↦ 0) := by
  obtain ⟨W, hW⟩ := couple hb ht s m
  let Y (n : ℕ) (z : Z) := cost t n (obs b t n z.1) (W n z)
  have hY (n : ℕ) : Measurable (Y n) := by
    have hobs : Measurable (fun z : Z ↦ obs b t n z.1) :=
      (obs_measurable hb ht n).comp measurable_fst
    have hm := (measurable_cost t n).comp (hobs.prodMk (hW.meas n))
    exact hm
  have hc := hW.consistent hb ht (global_consistent hb ht s m hf)
  have he := hW.win hb ht (whp_win hb ht s m hf)
  unfold Consistent at hc
  have hconv : TendstoInMeasure R Y atTop (fun _ ↦ 0) := by
    refine MovingCoupling.in_measure hc he (fun n ↦ (hY n).aestronglyMeasurable) ?_
    have hfst : MeasurePreserving Prod.fst R stdExpSpace := measurePreserving_fst
    filter_upwards [hfst.quasiMeasurePreserving.ae h,
      hfst.quasiMeasurePreserving.ae (SkewTHalfBulkLaw.good_ae hb ht)] with z hz hg
    exact fun N hN hq hw ↦ hz N hN (hg.subseq hN) _ hq hw
  intro ε hε
  refine (hconv ε hε).congr fun n ↦ ?_
  exact hW.measure_eq hb ht (n := n) (A := fun y q ↦ ε ≤ edist (cost t n y q) 0)
    (measurableSet_le measurable_const ((measurable_cost t n).edist measurable_const))
    (fun σ y q ↦ by rw [cost_perm])

end Asymptotics.SkewTHalfPin
