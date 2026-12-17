module

public import Asymptotics.Basic.ConditionalCoupling
public import Asymptotics.Families.SkewTHalfWin
import TauCeti.Data.Fin.Tuple.OrderStatistic

set_option linter.style.header false

/-! # Coupling arbitrary skew-t maximizers to the exponential race

Sorting the data removes the sample order from the first coordinate.
One independent uniform draw then reproduces the conditional law of the
chosen estimate given the sorted sample. This preserves every symmetric
statistic of the data jointly with the estimate, even when the estimator
depends on the observation order.

## Deviations

The coupling preserves each row law separately. It does not reproduce
dependence between estimates from different sample sizes.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewTHalfCoupling
open HalfSkewStudentConfine (truth density)
open HalfStudentFiniteTruth (Q)
open TwoPieceStudentRegular (V)
open SkewTHalfRace (obs obs_measurable iid_law)
open SkewTHalfLocalization (win)
open SkewTHalfWin (data aemeasurable_data)

abbrev Z := (ℕ → ℝ) × unitInterval
noncomputable abbrev R : Measure Z := stdExpSpace.prod volume

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {b t : ℝ} {n : ℕ}

noncomputable def sorted (y : Fin n → ℝ) := y ∘ Tuple.sort y

theorem sorted_measurable (n : ℕ) : Measurable (sorted (n := n)) :=
  Measurable.of_eval fun i ↦ by
    rw [show (fun y : Fin n → ℝ ↦ sorted y i) = TauCeti.orderStatistic i from
      funext fun y ↦ (TauCeti.orderStatistic_def i y).symm]
    exact TauCeti.measurable_orderStatistic i

section General
variable {B : Type*} [MeasurableSpace B]

structure Coupled (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω B)
    (W : ℕ → Z → B) : Prop where
  meas : ∀ n, Measurable (W n)
  law : ∀ n, R.map (fun z ↦ (sorted (obs b t n z.1), W n z)) =
    P.map (fun ω ↦ (sorted (data s n ω), m.estimate n ω))


theorem couple [IsProbabilityMeasure P] [StandardBorelSpace B] [Nonempty B]
    (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω B) :
    ∃ W, Coupled s m W := by
  have h (n : ℕ) := ConditionalCoupling.couple
    ((sorted_measurable n).comp_aemeasurable (aemeasurable_data s n))
    (m.measurable_estimate n).aemeasurable
    ((sorted_measurable n).comp (obs_measurable hb ht n))
    (iid_law hb ht s (sorted_measurable n) (fun _ _ ↦ Tuple.comp_perm_comp_sort_eq_comp_sort))
  choose W hm he using h
  exact ⟨W, hm, he⟩

variable {s : IIDSample P (Q b t)} {m : EstimatorSequence Ω B} {W : ℕ → Z → B}

theorem Coupled.map_eq (h : Coupled s m W) (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    {E : Type*} [MeasurableSpace E] {n : ℕ} {f : (Fin n → ℝ) → B → E}
    (hm : Measurable (Function.uncurry f))
    (hp : ∀ (σ : Equiv.Perm (Fin n)) y q, f (y ∘ σ) q = f y q) :
    R.map (fun z ↦ f (obs b t n z.1) (W n z)) =
      P.map (fun ω ↦ f (data s n ω) (m.estimate n ω)) := by
  have h1 : Measurable (fun z : Z ↦ (sorted (obs b t n z.1), W n z)) :=
    ((sorted_measurable n).comp ((obs_measurable hb ht n).comp measurable_fst)).prodMk (h.meas n)
  have h2 : AEMeasurable (fun ω ↦ (sorted (data s n ω), m.estimate n ω)) P :=
    ((sorted_measurable n).comp_aemeasurable (aemeasurable_data s n)).prodMk
      (m.measurable_estimate n).aemeasurable
  have he := congrArg (Measure.map (Function.uncurry f)) (h.law n)
  rw [Measure.map_map hm h1, AEMeasurable.map_map_of_aemeasurable hm.aemeasurable h2] at he
  have hs (y : Fin n → ℝ) (q : B) : f (sorted y) q = f y q := hp (Tuple.sort y) y q
  simpa only [Function.comp_def, Function.uncurry, hs] using he

theorem Coupled.measure_eq (h : Coupled s m W) (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    {n : ℕ} {A : (Fin n → ℝ) → B → Prop}
    (hm : MeasurableSet {z : (Fin n → ℝ) × B | A z.1 z.2})
    (hp : ∀ (σ : Equiv.Perm (Fin n)) y q, A (y ∘ σ) q ↔ A y q) :
    R {z | A (obs b t n z.1) (W n z)} = P {ω | A (data s n ω) (m.estimate n ω)} := by
  have h1 : Measurable (fun z : Z ↦ (sorted (obs b t n z.1), W n z)) :=
    ((sorted_measurable n).comp ((obs_measurable hb ht n).comp measurable_fst)).prodMk (h.meas n)
  have h2 : AEMeasurable (fun ω ↦ (sorted (data s n ω), m.estimate n ω)) P :=
    ((sorted_measurable n).comp_aemeasurable (aemeasurable_data s n)).prodMk
      (m.measurable_estimate n).aemeasurable
  have he := congrArg (fun μ ↦ μ {z : (Fin n → ℝ) × B | A z.1 z.2}) (h.law n)
  rw [Measure.map_apply h1 hm, Measure.map_apply_of_aemeasurable h2 hm] at he
  simpa only [preimage, mem_ofPred_eq, sorted, hp] using he

end General

variable {s : IIDSample P (Q b t)} {m : EstimatorSequence Ω V} {W : ℕ → Z → V}

theorem Coupled.consistent (h : Coupled s m W) (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (hm : Consistent P m.estimate (truth b t)) : Consistent R W (truth b t) := by
  intro ε hε
  refine (hm ε hε).congr fun n ↦ ?_
  exact (h.measure_eq hb ht (n := n) (A := fun _ q ↦ ε ≤ edist q (truth b t))
    (measurableSet_le measurable_const (measurable_snd.edist measurable_const))
    (fun _ _ _ ↦ Iff.rfl)).symm

theorem win_perm (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) (q : V) :
    win (y ∘ σ) q ↔ win y q := by
  have he (p : V) : (∏ i, density ((y ∘ σ) i) p) = ∏ i, density (y i) p :=
    Equiv.prod_comp σ (fun i ↦ density (y i) p)
  simp only [win, he]

theorem Coupled.win (h : Coupled s m W) (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (hf : Tendsto (fun n ↦ P {ω | ¬ win (data s n ω) (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ R {z | ¬ win (obs b t n z.1) (W n z)}) atTop (𝓝 0) := by
  refine hf.congr fun n ↦ ?_
  exact (h.measure_eq hb ht (n := n) (A := fun y q ↦ ¬ SkewTHalfLocalization.win y q)
    (SkewTHalfAttainment.win_measurable n).compl (fun σ y q ↦ not_congr (win_perm σ y q))).symm

end Asymptotics.SkewTHalfCoupling
