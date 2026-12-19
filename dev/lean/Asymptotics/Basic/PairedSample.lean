module

public import Asymptotics.Basic.Model
public import Asymptotics.Basic.LindebergReplace

public import Mathlib.Probability.Independence.InfinitePi

set_option linter.style.header false

/-! # A common product space for comparison of iid sums

Taking independent copies of the paired observations puts two iid
samples on the same space. The left sample has the same law as any
given iid sample, including samples with only a.e. measurable observations.

## Deviations

The comparison uses the product coupling. No coupling is required
on the space carrying the original data.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.LindebergReplace
noncomputable section


variable {Ω X Y : Type*} [MeasurableSpace Ω] [MeasurableSpace X] [MeasurableSpace Y]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} {μ : Measure Y}

theorem sample_law (s : IIDSample P ν) [IsProbabilityMeasure ν] :
    HasLaw (fun w i ↦ s.obs i w) (Measure.infinitePi fun _ : ℕ ↦ ν) P := by
  have hm : AEMeasurable (fun w i ↦ s.obs i w) P :=
    aemeasurable_pi_iff.mpr fun i ↦ (s.law i).aemeasurable
  refine ⟨hm, ?_⟩
  rw [(iIndepFun_iff_map_fun_eq_infinitePi_map₀ (X := s.obs) hm).mp s.independent]
  exact congrArg (fun m : ℕ → Measure X ↦ Measure.infinitePi m) (funext fun i ↦ (s.law i).map_eq)

variable (ν : Measure X) (μ : Measure Y) [IsProbabilityMeasure ν] [IsProbabilityMeasure μ]

abbrev pairs := Measure.infinitePi (fun _ : ℕ ↦ ν.prod μ)

def leftSample : IIDSample (pairs ν μ) ν where
  obs i w := (w i).1
  independent := iIndepFun_infinitePi (X := fun _ ↦ Prod.fst) (fun _ ↦ measurable_fst)
  law i := by
    have h : HasLaw Prod.fst ν (ν.prod μ) :=
      ⟨measurable_fst.aemeasurable, by simp [Measure.map_fst_prod]⟩
    exact h.comp (P := pairs ν μ) (X := fun w : ℕ → X × Y ↦ w i)
      ⟨(measurable_pi_apply i).aemeasurable,
        Measure.infinitePi_map_eval _ i⟩

def rightSample : IIDSample (pairs ν μ) μ where
  obs i w := (w i).2
  independent := iIndepFun_infinitePi (X := fun _ ↦ Prod.snd) (fun _ ↦ measurable_snd)
  law i := by
    have h : HasLaw Prod.snd μ (ν.prod μ) :=
      ⟨measurable_snd.aemeasurable, by simp [Measure.map_snd_prod]⟩
    exact h.comp (P := pairs ν μ) (X := fun w : ℕ → X × Y ↦ w i)
      ⟨(measurable_pi_apply i).aemeasurable,
        Measure.infinitePi_map_eval _ i⟩

variable {ν μ}

theorem event_transfer (s : IIDSample P ν) {A : Set (ℕ → X)} (ha : MeasurableSet A)
    (μ : Measure Y) [IsProbabilityMeasure μ] :
    (pairs ν μ).real {w | (fun i ↦ (w i).1) ∈ A} = P.real {w | (fun i ↦ s.obs i w) ∈ A} := by
  exact ((sample_law (leftSample ν μ)).measureReal_eq (p := fun x ↦ x ∈ A) ha).trans
    ((sample_law s).measureReal_eq (p := fun x ↦ x ∈ A) ha).symm

theorem paired_independent {J : Type*} (n : ℕ) {μ : Measure (J → ℝ)}
    [IsProbabilityMeasure μ] {f : X → J → ℝ} (hf : Measurable f) :
    iIndepFun (fun (i : Fin n) (w : ℕ → X × (J → ℝ)) ↦ (f (w i).1, (w i).2)) (pairs ν μ) := by
  have hi := iIndepFun_infinitePi (P := fun _ : ℕ ↦ ν.prod μ)
    (X := fun _ p ↦ (f p.1, p.2)) fun _ ↦ (hf.comp measurable_fst).prodMk measurable_snd
  exact hi.precomp Fin.val_injective

end
end Asymptotics.LindebergReplace
end
