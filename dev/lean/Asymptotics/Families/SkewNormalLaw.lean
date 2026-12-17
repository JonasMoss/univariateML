module

public import Asymptotics.Families.SkewNormalAgreement
public import Asymptotics.Families.SkewNormalJoint
public import Asymptotics.Families.SkewNormalEntry

set_option linter.style.header false

/-! # Joint chart law and agreement on unordered samples

The reference rule is symmetric. Only the event that two maximizing
reports disagree is transported back to the actual observations.
The final estimator can therefore use an arbitrary measurable tie rule.

## Deviations

This module uses a local chart centered at the sample minimum. Global
entry and physical reporting are applied in the unrestricted theorem.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewNormalLaw
open HalfStudentNormalConfine (Q)
open SkewNormalAgreement SkewNormalChart SkewNormalEntry SkewNormalSelection
open SkewNormalJoint SkewNormalRace Twopiece4GedPathLaw

variable {b : ℝ}

noncomputable def reference (b : ℝ) (n : ℕ) (y : Fin n → ℝ) :=
  (statistic b n y, sqrt n * (sq n y - b^2))

noncomputable def target (b : ℝ) (p : (ℕ → ℝ) × ℝ) := (edge b p.1, p.2)

theorem reference_measurable (hb : 0 < b) (n : ℕ) : Measurable (reference b n) :=
  (statistic_measurable hb n).prodMk
    (measurable_const.mul ((sq_cont n).measurable.sub measurable_const))

theorem reference_perm (hb : 0 < b) (n : ℕ) (σ : Equiv.Perm (Fin n)) (y : Fin n → ℝ) :
    reference b n (y ∘ σ) = reference b n y := by
  simp only [reference, statistic_perm hb, sq_perm]

theorem race_law (hb : 0 < b) :
    TendstoInDistribution (fun n ↦ reference b n ∘ obs b n) atTop (target b)
      (fun _ ↦ stdExpSpace) (stdExpSpace.prod (gaussianReal 0 (2*b^4).toNNReal)) := by
  refine joint_moving hb (edge_measurable b)
    (A := fun n ↦ statistic b n ∘ obs b n)
    (fun n ↦ ((statistic_measurable hb n).comp (obs_measurable hb n)).aemeasurable) ?_
  filter_upwards [agreement hb, first_ae hb, square_ae hb] with x hw ha hu
  exact (hw ha hu).1

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem iid_law_of_reference (hb : 0 < b) (s : IIDSample P (Q b)) :
    TendstoInDistribution (fun n ↦ reference b n ∘ data s n) atTop (target b)
      (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 (2*b^4).toNNReal)) := by
  have h := race_law hb
  refine ⟨fun n ↦ (reference_measurable hb n).comp_aemeasurable (data_measurable s n),
    h.aemeasurable_limit, h.tendsto.congr fun n ↦ ?_⟩
  exact Subtype.ext (iid_law hb s (reference_measurable hb n) (reference_perm hb n)).symm

theorem diameter (hb : 0 < b) (s : IIDSample P (Q b)) {ε : ℝ} (he : 0 < ε) :
    Tendsto (fun n ↦ P {ω | data s n ω ∈ bad b ε n}) atTop (𝓝 0) := by
  have h : ∀ᵐ x ∂stdExpSpace, ∀ᶠ n in atTop, obs b n x ∉ bad b ε n := by
    filter_upwards [agreement hb, first_ae hb, square_ae hb] with x hw ha hu
    exact (hw ha hu).2 ε he
  refine (tendsto_measure_compl_of_ae_eventually
    (fun n ↦ ((obs_measurable hb n) (bad_measurable hb ε n)).compl) h).congr ?_
  intro n
  let f := (bad b ε n).indicator (fun _ ↦ (1 : ℝ))
  have hf : Measurable f := measurable_const.indicator (bad_measurable hb ε n)
  have hi : IdentDistrib (f ∘ data s n) (f ∘ obs b n) P stdExpSpace := by
    refine ⟨hf.comp_aemeasurable (data_measurable s n),
      (hf.comp (obs_measurable hb n)).aemeasurable, iid_law hb s hf ?_⟩
    intro σ y
    by_cases hy : y ∈ bad b ε n
    · simp [f, hy, (bad_perm hb ε σ y).mpr hy]
    · simp [f, hy, mt (bad_perm hb ε σ y).mp hy]
  have hh := hi.measure_mem_eq (measurableSet_singleton (1 : ℝ))
  simpa [f, indicator, preimage, mem_compl_iff] using hh.symm

end Asymptotics.SkewNormalLaw
