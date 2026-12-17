module

public import Asymptotics.Families.NIGCauchyFit
public import Asymptotics.Families.NIGCauchyDraw
public import Asymptotics.Basic.ConditionalCoupling
import TauCeti.Data.Fin.Tuple.OrderStatistic
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint transport of data and fitted parameters at the Cauchy apex

A single auxiliary uniform random variable couples both estimates
conditionally on the sorted sample. Every measurable statistic invariant
under permutations of the sample retains its law jointly with both fits.

## Deviations

The coupling preserves the law at each sample size. It permits measurable
choices among ties that need not be invariant under permutation.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGCauchy
open Face (highProbability highProbability_iff)
open NIGDistinctEscape (nigLog)

abbrev Z := BhattRace.Path × unitInterval
noncomputable abbrev R : Measure Z := BhattRace.law.prod volume

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {n : ℕ}

noncomputable def data (s : IIDSample P (cauchyMeasure 0 1)) (n : ℕ) (ω : Ω) : Fin n → ℝ :=
  fun i ↦ s.obs i.val ω

theorem aemeasurable_data (s : IIDSample P (cauchyMeasure 0 1)) (n : ℕ) :
    AEMeasurable (data s n) P :=
  AEMeasurable.of_eval fun i : Fin n ↦ (s.law i.val).aemeasurable

noncomputable def sorted (y : Fin n → ℝ) := y ∘ Tuple.sort y

theorem sorted_measurable (n : ℕ) : Measurable (sorted (n := n)) :=
  Measurable.of_eval fun i ↦ by
    rw [show (fun y : Fin n → ℝ ↦ sorted y i) = TauCeti.orderStatistic i from
      funext fun y ↦ (TauCeti.orderStatistic_def i y).symm]
    exact TauCeti.measurable_orderStatistic i

section General
variable {B : Type*} [MeasurableSpace B]

structure Coupled (s : IIDSample P (cauchyMeasure 0 1)) (m : ℕ → Ω → B)
    (W : ℕ → Z → B) : Prop where
  meas : ∀ n, Measurable (W n)
  original : ∀ n, Measurable (m n)
  law : ∀ n, R.map (fun z ↦ (sorted (obs n z.1), W n z)) =
    P.map (fun ω ↦ (sorted (data s n ω), m n ω))

variable {s : IIDSample P (cauchyMeasure 0 1)} {m : ℕ → Ω → B} {W : ℕ → Z → B}

theorem Coupled.map_eq (h : Coupled s m W)
    {E : Type*} [MeasurableSpace E] {f : (Fin n → ℝ) → B → E}
    (hm : Measurable (Function.uncurry f))
    (hp : ∀ (σ : Equiv.Perm (Fin n)) y q, f (y ∘ σ) q = f y q) :
    R.map (fun z ↦ f (obs n z.1) (W n z)) =
      P.map (fun ω ↦ f (data s n ω) (m n ω)) := by
  have h1 : Measurable (fun z : Z ↦ (sorted (obs n z.1), W n z)) :=
    ((sorted_measurable n).comp ((obs_measurable n).comp measurable_fst)).prodMk (h.meas n)
  have h2 : AEMeasurable (fun ω ↦ (sorted (data s n ω), m n ω)) P :=
    ((sorted_measurable n).comp_aemeasurable (aemeasurable_data s n)).prodMk
      (h.original n).aemeasurable
  have he := congrArg (Measure.map (Function.uncurry f)) (h.law n)
  rw [Measure.map_map hm h1, AEMeasurable.map_map_of_aemeasurable hm.aemeasurable h2] at he
  have hs (y : Fin n → ℝ) (q : B) : f (sorted y) q = f y q := hp (Tuple.sort y) y q
  simpa only [Function.comp_def, Function.uncurry, hs] using he

theorem Coupled.measure_eq (h : Coupled s m W)
    {A : (Fin n → ℝ) → B → Prop}
    (hm : MeasurableSet {z : (Fin n → ℝ) × B | A z.1 z.2})
    (hp : ∀ (σ : Equiv.Perm (Fin n)) y q, A (y ∘ σ) q ↔ A y q) :
    R {z | A (obs n z.1) (W n z)} = P {ω | A (data s n ω) (m n ω)} := by
  have h1 : Measurable (fun z : Z ↦ (sorted (obs n z.1), W n z)) :=
    ((sorted_measurable n).comp ((obs_measurable n).comp measurable_fst)).prodMk (h.meas n)
  have h2 : AEMeasurable (fun ω ↦ (sorted (data s n ω), m n ω)) P :=
    ((sorted_measurable n).comp_aemeasurable (aemeasurable_data s n)).prodMk
      (h.original n).aemeasurable
  have he := congrArg (fun μ ↦ μ {z : (Fin n → ℝ) × B | A z.1 z.2}) (h.law n)
  rw [Measure.map_apply h1 hm, Measure.map_apply_of_aemeasurable h2 hm] at he
  simpa only [preimage, mem_ofPred_eq, sorted, hp] using he

theorem Coupled.transfer (h : Coupled s m W) {A : ∀ n, (Fin n → ℝ) → B → Prop}
    (hm : ∀ n, MeasurableSet {z : (Fin n → ℝ) × B | A n z.1 z.2})
    (hp : ∀ n (σ : Equiv.Perm (Fin n)) y q, A n (y ∘ σ) q ↔ A n y q)
    (hf : ∀ᶠ i in highProbability P, A i.1 (data s i.1 i.2) (m i.1 i.2)) :
    ∀ᶠ i in highProbability R, A i.1 (obs i.1 i.2.1) (W i.1 i.2) := by
  rw [highProbability_iff] at hf ⊢
  refine hf.congr fun n ↦ ?_
  exact (h.measure_eq (n := n) (A := fun y q ↦ ¬ A n y q)
    (hm n).compl (fun σ y q ↦ not_congr (hp n σ y q))).symm

theorem Coupled.tendsto [PseudoMetricSpace B] [OpensMeasurableSpace B]
    (h : Coupled s m W) {q : B}
    (ht : Tendsto (fun i : ℕ × Ω ↦ m i.1 i.2) (highProbability P) (𝓝 q)) :
    Tendsto (fun i : ℕ × Z ↦ W i.1 i.2) (highProbability R) (𝓝 q) := by
  apply Metric.tendsto_nhds.mpr
  intro ε hε
  exact h.transfer (A := fun _ _ v ↦ dist v q < ε)
    (fun _ ↦ measurableSet_lt
      ((continuous_id.dist (continuous_const (y := q))).measurable.comp measurable_snd)
      measurable_const)
    (fun _ _ _ _ ↦ Iff.rfl) (Metric.tendsto_nhds.mp ht ε hε)

end General

def Win (y : Fin n → ℝ) (U : Submodule ℝ V) (held apex : Bool) (q : Param) : Prop :=
  q ∈ feasibleSet U held apex ∧
    IsMaxOn (fun r ↦ ∑ i, nigLog (y i) r) (feasibleSet U held apex) q

theorem win_perm (U : Submodule ℝ V) (held apex : Bool) (σ : Equiv.Perm (Fin n))
    (y : Fin n → ℝ) (q : Param) :
    Win (y ∘ σ) U held apex q ↔ Win y U held apex q := by
  have he (r : Param) : (∑ i, nigLog ((y ∘ σ) i) r) = ∑ i, nigLog (y i) r :=
    Equiv.sum_comp σ (fun i ↦ nigLog (y i) r)
  simp only [Win, he]

theorem win_data (s : IIDSample P (cauchyMeasure 0 1)) (n : ℕ) (ω : Ω)
    (U : Submodule ℝ V) (held apex : Bool) (q : Param) :
    Win (data s n ω) U held apex q ↔ Wins s U held apex n ω q := by
  have he (r : Param) : (∑ i, nigLog (data s n ω i) r) = sampleLogLikelihood s nigLog n ω r :=
    Fin.sum_univ_eq_sum_range (fun i ↦ nigLog (s.obs i ω) r) n
  simp only [Win, Wins, he]

end Asymptotics.NIGCauchy
