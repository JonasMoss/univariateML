module

public import Asymptotics.Families.GedTransferChart
public import Asymptotics.Families.BhattCoupling

set_option linter.style.header false

/-! # Coupling any unit-uniform sample and a physical GED fit

Regroup the three real parameters to reuse the marked-race coupling.
Its conditional draw preserves every order-invariant sample statistic
jointly with an arbitrary measured estimator, including on ties.

## Deviations

Each row has the prescribed joint law separately. No dependence between
rows is assumed for the transported estimators.
-/

@[expose] public section
open Set Filter Topology MeasureTheory
namespace Asymptotics.GedTransfer
open GedPhysical (Param)
open BhattRace (Path law)
open BhattCoupling (Z R)
open Threshold (uniformLaw)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {n : ℕ}

noncomputable def data (s : IIDSample P (uniformLaw 0 1)) (n : ℕ) (ω : Ω) :
    Fin n → ℝ := fun i ↦ s.obs i.val ω

theorem aemeasurable_data (s : IIDSample P (uniformLaw 0 1)) (n : ℕ) :
    AEMeasurable (data s n) P :=
  AEMeasurable.of_eval fun i : Fin n ↦ (s.law i.val).aemeasurable

private noncomputable def recenter (s : IIDSample P (uniformLaw 0 1)) :
    IIDSample P (uniformLaw (1/2 - 1/2) (1/2 + 1/2)) :=
  ⟨s.obs, s.independent, by rw [sub_self,show (1 : ℝ)/2 + 1/2 = 1 by norm_num]; exact s.law⟩

private def pack (e : EstimatorSequence Ω Param) : EstimatorSequence Ω Bhatt.Param :=
  ⟨fun n ω ↦ ((e.estimate n ω).1.1, (e.estimate n ω).1.2, (e.estimate n ω).2),
    fun n ↦ (e.measurable_estimate n).fst.fst.prodMk
      ((e.measurable_estimate n).fst.snd.prodMk (e.measurable_estimate n).snd)⟩

private def unpack (q : Bhatt.Param) : Param := ((q.1,q.2.1),q.2.2)

private theorem measurable_unpack : Measurable unpack := by unfold unpack; fun_prop

structure Coupled (s : IIDSample P (uniformLaw 0 1)) (e : EstimatorSequence Ω Param)
    (W : ℕ → Z → Param) : Prop where
  meas : ∀ n, Measurable (W n)
  map_eq : ∀ {n : ℕ} {E : Type} [MeasurableSpace E] {f : (Fin n → ℝ) → Param → E},
    Measurable (Function.uncurry f) →
    (∀ (σ : Equiv.Perm (Fin n)) y q, f (y ∘ σ) q = f y q) →
    R.map (fun z ↦ f (row z.1 n) (W n z)) =
      P.map (fun ω ↦ f (data s n ω) (e.estimate n ω))
  measure_eq : ∀ {n : ℕ} {A : (Fin n → ℝ) → Param → Prop},
    MeasurableSet {z : (Fin n → ℝ) × Param | A z.1 z.2} →
    (∀ (σ : Equiv.Perm (Fin n)) y q, A (y ∘ σ) q ↔ A y q) →
    R {z | A (row z.1 n) (W n z)} = P {ω | A (data s n ω) (e.estimate n ω)}

theorem couple [IsProbabilityMeasure P] (s : IIDSample P (uniformLaw 0 1))
    (e : EstimatorSequence Ω Param) : ∃ W, Coupled s e W := by
  obtain ⟨W,hW⟩ := BhattCoupling.couple (by norm_num : (0 : ℝ) < 1/2) (recenter s) (pack e)
  refine ⟨fun n z ↦ unpack (W n z), fun n ↦ measurable_unpack.comp (hW.meas n), ?_, ?_⟩
  · intro n E _ f hm hp
    exact hW.map_eq (f := fun y q ↦ f y (unpack q))
      (hm.comp (measurable_fst.prodMk (measurable_unpack.comp measurable_snd)))
      (fun σ y q ↦ hp σ y (unpack q))
  · intro n A hm hp
    exact hW.measure_eq (A := fun y q ↦ A y (unpack q))
      (hm.preimage (measurable_fst.prodMk (measurable_unpack.comp measurable_snd)))
      (fun σ y q ↦ hp σ y (unpack q))

end Asymptotics.GedTransfer
