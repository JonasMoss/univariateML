module

public import Asymptotics.Families.GedTransferCoupling
public import Asymptotics.Families.SgedFreeChart
import TauCeti.Data.Fin.Tuple.OrderStatistic

set_option linter.style.header false

/-! # Transport of arbitrary estimators to the marked uniform race

Condition on the sorted data to draw the estimator on the race. All
measurable permutation-invariant statistics of the observations retain
their joint law with this draw. This includes reports and optimization
events for the closed free-skew SGED chart, even for a randomized or
order-dependent choice among maximizers.

## Deviations

The theorem uses a nonempty standard Borel estimator space and the
unit uniform sampling law. Only the individual row laws are preserved.
-/

@[expose] public section
open Set Filter MeasureTheory
namespace Asymptotics.SgedFree
open BhattRace (Path law obs obs_measurable iid_law)
open BhattCoupling (Z R sorted sorted_measurable)
open Threshold (uniformLaw)
open GedTransfer (data aemeasurable_data)

noncomputable def row (w : Path) (n : ℕ) := obs (1/2) (1/2) n w

variable {Ω α : Type*} [MeasurableSpace Ω] [MeasurableSpace α] {P : Measure Ω} {n : ℕ}

structure Coupled (s : IIDSample P (uniformLaw 0 1)) (e : EstimatorSequence Ω α)
    (W : ℕ → Z → α) : Prop where
  meas : ∀ n, Measurable (W n)
  joint : ∀ n, R.map (fun z ↦ (sorted (row z.1 n), W n z)) =
    P.map (fun ω ↦ (sorted (data s n ω), e.estimate n ω))

theorem couple [IsProbabilityMeasure P] [StandardBorelSpace α] [Nonempty α]
    (s : IIDSample P (uniformLaw 0 1)) (e : EstimatorSequence Ω α) :
    ∃ W, Coupled s e W := by
  let s' : IIDSample P (uniformLaw (1/2 - 1/2) (1/2 + 1/2)) :=
    ⟨s.obs, s.independent, fun i ↦ by norm_num; exact s.law i⟩
  have he (n : ℕ) : P.map (sorted ∘ data s n) = law.map (sorted ∘ obs (1/2) (1/2) n) := by
    rcases n.eq_zero_or_pos with rfl | hn
    · rw [show sorted ∘ data s 0 = fun _ ↦ (0 : Fin 0 → ℝ) from Subsingleton.elim _ _,
        show sorted ∘ obs (1/2) (1/2) 0 = fun _ ↦ (0 : Fin 0 → ℝ) from Subsingleton.elim _ _]
      simp [Measure.map_const]
    exact iid_law (by norm_num : (0 : ℝ) < 1/2) s' hn (sorted_measurable n)
      (fun _ _ ↦ Tuple.comp_perm_comp_sort_eq_comp_sort)
  have h (n : ℕ) := ConditionalCoupling.couple
    ((sorted_measurable n).comp_aemeasurable (aemeasurable_data s n))
    (e.measurable_estimate n).aemeasurable
    ((sorted_measurable n).comp (obs_measurable (1/2) (1/2) n)) (he n)
  choose W hm hw using h
  exact ⟨W,hm,hw⟩

variable {s : IIDSample P (uniformLaw 0 1)} {e : EstimatorSequence Ω α} {W : ℕ → Z → α}

private theorem Coupled.race (h : Coupled s e W) (n : ℕ) :
    Measurable (fun z : Z ↦ (sorted (row z.1 n), W n z)) :=
    ((sorted_measurable n).comp ((obs_measurable _ _ n).comp measurable_fst)).prodMk (h.meas n)

private theorem original (s : IIDSample P (uniformLaw 0 1)) (e : EstimatorSequence Ω α)
    (n : ℕ) :
    AEMeasurable (fun ω ↦ (sorted (data s n ω), e.estimate n ω)) P :=
    ((sorted_measurable n).comp_aemeasurable (aemeasurable_data s n)).prodMk
      (e.measurable_estimate n).aemeasurable

theorem Coupled.map_eq (h : Coupled s e W) {E : Type*} [MeasurableSpace E]
    {f : (Fin n → ℝ) → α → E} (hm : Measurable (Function.uncurry f))
    (hp : ∀ (σ : Equiv.Perm (Fin n)) y q, f (y ∘ σ) q = f y q) :
    R.map (fun z ↦ f (row z.1 n) (W n z)) =
      P.map (fun ω ↦ f (data s n ω) (e.estimate n ω)) := by
  have he := congrArg (Measure.map (Function.uncurry f)) (h.joint n)
  rw [Measure.map_map hm (h.race n),
    AEMeasurable.map_map_of_aemeasurable hm.aemeasurable (original s e n)] at he
  have hs (y : Fin n → ℝ) (q : α) : f (sorted y) q = f y q := hp (Tuple.sort y) y q
  simpa only [Function.comp_def, Function.uncurry, hs] using he

theorem Coupled.measure_eq (h : Coupled s e W) {A : (Fin n → ℝ) → α → Prop}
    (hm : MeasurableSet {z : (Fin n → ℝ) × α | A z.1 z.2})
    (hp : ∀ (σ : Equiv.Perm (Fin n)) y q, A (y ∘ σ) q ↔ A y q) :
    R {z | A (row z.1 n) (W n z)} = P {ω | A (data s n ω) (e.estimate n ω)} := by
  have he := congrArg (fun μ ↦ μ {z : (Fin n → ℝ) × α | A z.1 z.2}) (h.joint n)
  rw [Measure.map_apply (h.race n) hm,
    Measure.map_apply_of_aemeasurable (original s e n) hm] at he
  simpa only [preimage, mem_ofPred_eq, sorted, hp] using he

/-- Transfer convergence on the marked coupling to weak convergence on
the original sample space for any symmetric measurable report. -/
theorem Coupled.joint_limit [IsProbabilityMeasure P] (h : Coupled s e W)
    {E : Type*} [PseudoEMetricSpace E] [MeasurableSpace E] [BorelSpace E]
    (f : (n : ℕ) → (Fin n → ℝ) → α → E) (g : Path → E)
    (hm : ∀ n, Measurable (Function.uncurry (f n)))
    (hp : ∀ {n : ℕ} (σ : Equiv.Perm (Fin n)) y q, f n (y ∘ σ) q = f n y q)
    (hg : Measurable g)
    (hc : TendstoInMeasure R (fun n z ↦ f n (row z.1 n) (W n z)) atTop (fun z ↦ g z.1)) :
    TendstoInDistribution (fun n ω ↦ f n (data s n ω) (e.estimate n ω)) atTop g
      (fun _ ↦ P) law := by
  have hd := hc.tendstoInDistribution fun n ↦
    ((hm n).comp (((obs_measurable (1/2) (1/2) n).comp measurable_fst).prodMk
      (h.meas n))).aemeasurable
  have hfst : MeasurePreserving Prod.fst R law := measurePreserving_fst
  have he : R.map (fun z ↦ g z.1) = law.map g := by
    rw [← hfst.map_eq, Measure.map_map hg measurable_fst]
    rfl
  refine ⟨fun n ↦ (hm n).comp_aemeasurable
    ((aemeasurable_data s n).prodMk (e.measurable_estimate n).aemeasurable),
    hg.aemeasurable, ?_⟩
  have ht := hd.tendsto
  have hl := (Measure.isProbabilityMeasure_map_iff hd.aemeasurable_limit).mpr inferInstance
  have hr := (Measure.isProbabilityMeasure_map_iff (μ := law) hg.aemeasurable).mpr inferInstance
  rw [show (⟨_, hl⟩ : ProbabilityMeasure E) = ⟨_, hr⟩ from Subtype.ext he] at ht
  exact ht.congr fun n ↦ Subtype.ext (h.map_eq (f := f n) (hm n) hp)

end Asymptotics.SgedFree
