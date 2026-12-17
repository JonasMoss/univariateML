module

public import Asymptotics.Basic.ConditionalCoupling
public import Asymptotics.Families.BhattRace
public import Asymptotics.Families.BhattWin
import TauCeti.Data.Fin.Tuple.OrderStatistic

set_option linter.style.header false

/-! # Joint transfer of a Bhattacharjee fit to the marked race

Conditional sampling given the sorted observations preserves every
symmetric sample statistic jointly with the chosen estimator. In
particular, global optimality and the lower width bound used to enter
the local chart transfer together, even if ties depend on sample order.

## Deviations

The joint law is preserved separately for each sample size. The
construction makes no assertion about dependence between different
sample sizes.
-/

@[expose] public section
open Set Filter Topology MeasureTheory
namespace Asymptotics.BhattCoupling
open Bhatt (Param)
open BhattClosed (density win win_measurable)
open BhattRace (Path law obs obs_measurable iid_law)
open Threshold (uniformLaw)

abbrev Z := Path × unitInterval
noncomputable abbrev R : Measure Z := law.prod volume

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {m a : ℝ} {n : ℕ}

noncomputable def data (s : IIDSample P (uniformLaw (m - a) (m + a))) (n : ℕ) (ω : Ω) :
    Fin n → ℝ := fun i ↦ s.obs i.val ω

theorem aemeasurable_data (s : IIDSample P (uniformLaw (m - a) (m + a))) (n : ℕ) :
    AEMeasurable (data s n) P :=
  AEMeasurable.of_eval fun i : Fin n ↦ (s.law i.val).aemeasurable

noncomputable def sorted (y : Fin n → ℝ) := y ∘ Tuple.sort y

theorem sorted_measurable (n : ℕ) : Measurable (sorted (n := n)) :=
  Measurable.of_eval fun i ↦ by
    rw [show (fun y : Fin n → ℝ ↦ sorted y i) = TauCeti.orderStatistic i from
      funext fun y ↦ (TauCeti.orderStatistic_def i y).symm]
    exact TauCeti.measurable_orderStatistic i

structure Coupled (s : IIDSample P (uniformLaw (m - a) (m + a))) (e : EstimatorSequence Ω Param)
    (W : ℕ → Z → Param) : Prop where
  meas : ∀ n, Measurable (W n)
  joint : ∀ n, R.map (fun z ↦ (sorted (obs m a n z.1), W n z)) =
    P.map (fun ω ↦ (sorted (data s n ω), e.estimate n ω))

theorem couple [IsProbabilityMeasure P] (ha : 0 < a)
    (s : IIDSample P (uniformLaw (m - a) (m + a))) (e : EstimatorSequence Ω Param) :
    ∃ W, Coupled s e W := by
  have he (n : ℕ) : P.map (sorted ∘ data s n) = law.map (sorted ∘ obs m a n) := by
    rcases n.eq_zero_or_pos with rfl | hn
    · rw [show sorted ∘ data s 0 = fun _ ↦ (0 : Fin 0 → ℝ) from Subsingleton.elim _ _,
        show sorted ∘ obs m a 0 = fun _ ↦ (0 : Fin 0 → ℝ) from Subsingleton.elim _ _]
      simp [Measure.map_const]
    exact iid_law ha s hn (sorted_measurable n) (fun _ _ ↦ Tuple.comp_perm_comp_sort_eq_comp_sort)
  have h (n : ℕ) := ConditionalCoupling.couple
    ((sorted_measurable n).comp_aemeasurable (aemeasurable_data s n))
    (e.measurable_estimate n).aemeasurable
    ((sorted_measurable n).comp (obs_measurable m a n)) (he n)
  choose W hm hw using h
  exact ⟨W,hm,hw⟩

variable {s : IIDSample P (uniformLaw (m - a) (m + a))} {e : EstimatorSequence Ω Param}
  {W : ℕ → Z → Param}

private theorem Coupled.left (h : Coupled s e W) (n : ℕ) :
    Measurable (fun z : Z ↦ (sorted (obs m a n z.1), W n z)) :=
  ((sorted_measurable n).comp ((obs_measurable m a n).comp measurable_fst)).prodMk (h.meas n)

private theorem right (s : IIDSample P (uniformLaw (m - a) (m + a))) (e : EstimatorSequence Ω Param)
    (n : ℕ) : AEMeasurable (fun ω ↦ (sorted (data s n ω), e.estimate n ω)) P :=
  ((sorted_measurable n).comp_aemeasurable (aemeasurable_data s n)).prodMk
    (e.measurable_estimate n).aemeasurable

theorem Coupled.map_eq (h : Coupled s e W) {E : Type*} [MeasurableSpace E]
    {f : (Fin n → ℝ) → Param → E} (hm : Measurable (Function.uncurry f))
    (hp : ∀ (σ : Equiv.Perm (Fin n)) y q, f (y ∘ σ) q = f y q) :
    R.map (fun z ↦ f (obs m a n z.1) (W n z)) =
      P.map (fun ω ↦ f (data s n ω) (e.estimate n ω)) := by
  have he := congrArg (Measure.map (Function.uncurry f)) (h.joint n)
  rw [Measure.map_map hm (h.left n),
    AEMeasurable.map_map_of_aemeasurable hm.aemeasurable (right s e n)] at he
  have hs (y : Fin n → ℝ) (q : Param) : f (sorted y) q = f y q := hp (Tuple.sort y) y q
  simpa only [Function.comp_def, Function.uncurry, hs] using he

theorem Coupled.estimate_law (h : Coupled s e W) (n : ℕ) :
    R.map (W n) = P.map (e.estimate n) :=
  h.map_eq (n := n) (f := fun _ q ↦ q) measurable_snd (fun _ _ _ ↦ rfl)

theorem Coupled.measure_eq (h : Coupled s e W) {A : (Fin n → ℝ) → Param → Prop}
    (hm : MeasurableSet {z : (Fin n → ℝ) × Param | A z.1 z.2})
    (hp : ∀ (σ : Equiv.Perm (Fin n)) y q, A (y ∘ σ) q ↔ A y q) :
    R {z | A (obs m a n z.1) (W n z)} = P {ω | A (data s n ω) (e.estimate n ω)} := by
  have he := congrArg (fun μ ↦ μ {z : (Fin n → ℝ) × Param | A z.1 z.2}) (h.joint n)
  rw [Measure.map_apply (h.left n) hm, Measure.map_apply_of_aemeasurable (right s e n) hm] at he
  simpa only [preimage, mem_ofPred_eq, sorted, hp] using he

theorem win_perm (held : Bool) (m : ℝ) (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) (q : Param) :
    win held m (y ∘ σ) q ↔ win held m y q := by
  have he (p : Param) : (∏ i, density ((y ∘ σ) i) p) = ∏ i, density (y i) p :=
    Equiv.prod_comp σ (fun i ↦ density (y i) p)
  simp only [win, he]

theorem Coupled.entry (h : Coupled s e W) (held : Bool)
    (hf : Tendsto (fun n ↦ P {ω | ¬ (win held m (data s n ω) (e.estimate n ω) ∧
      a * (1 - 1 / 4096) < (e.estimate n ω).1)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ R {z | ¬ (win held m (obs m a n z.1) (W n z) ∧
      a * (1 - 1 / 4096) < (W n z).1)}) atTop (𝓝 0) := by
  refine hf.congr fun n ↦ ?_
  exact (h.measure_eq (n := n) (A := fun y q ↦ ¬ (win held m y q ∧ a * (1 - 1 / 4096) < q.1))
    ((win_measurable held m n).inter (measurableSet_lt measurable_const measurable_snd.fst)).compl
    (fun σ y q ↦ not_congr (and_congr_left' (win_perm held m σ y q)))).symm

theorem Coupled.win (h : Coupled s e W) (held : Bool)
    (hf : Tendsto (fun n ↦ P {ω | ¬ win held m (data s n ω) (e.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ R {z | ¬ win held m (obs m a n z.1) (W n z)}) atTop (𝓝 0) := by
  refine hf.congr fun n ↦ ?_
  exact (h.measure_eq (n := n) (A := fun y q ↦ ¬ BhattClosed.win held m y q)
    (win_measurable held m n).compl (fun σ y q ↦ not_congr (win_perm held m σ y q))).symm

end Asymptotics.BhattCoupling
end
