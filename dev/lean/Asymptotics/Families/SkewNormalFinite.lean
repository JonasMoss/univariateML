module

public import Asymptotics.Families.SkewNormalGlobal

set_option linter.style.header false

/-! # Probability of an ordinary finite-slant skew-normal MLE

A measurable rule preferring finite slants turns existence of any
finite maximizer into a statement about an estimator. This matters
when the two branches tie. The probability of selecting the opposite
hard face tends to zero by consistency.

## Deviations

The limiting probability is expressed through the spacing winner.
No numerical bound for this probability is asserted.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewNormalGlobal
open HalfNormalSelectionConfine (V D I density interior_subset)
open HalfNormalSelectionRate HalfNormalSelectionReported
open HalfStudentNormalConfine (Q)
open HalfHeldCrossingRate (translatedLaw)
open SkewNormalEntry SkewNormalAttainment
open Twopiece4GedPathLaw LeftEMGEdgeWinner

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {b : ℝ}

theorem finite_probability (hb : 0 < b) (s : IIDSample P (Q b)) :
    Tendsto (fun n ↦ P {ω | ∃ q ∈ I, globalFit s n ω q}) atTop
      (𝓝 (1 - stdExpSpace {x | winner x = 0})) := by
  obtain ⟨m, hm⟩ := exists_prefer_finite s
  have hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_ge_atTop 2] with n hn
    exact (ae_iff.mp ((hm n hn).mono fun _ h ↦ h.1)).symm
  let A (n : ℕ) := {ω | m.estimate n ω 2 = 1}
  have hA (n : ℕ) : MeasurableSet (A n) :=
    measurableSet_eq_fun (((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2).measurable).comp
      (m.measurable_estimate n)) measurable_const
  have hU : Tendsto (fun n ↦ P (A n)ᶜ) atTop (𝓝 (1 - stdExpSpace {x | winner x = 0})) := by
    simp_rw [prob_compl_eq_one_sub (hA _)]
    exact ENNReal.Tendsto.sub tendsto_const_nhds (selection hb s m hf) (Or.inr (measure_ne_top _ _))
  have hL := ENNReal.Tendsto.sub hU (entry hb s m hf) (Or.inr (by simp))
  rw [tsub_zero] at hL
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' hL hU ?_ ?_
  · filter_upwards [eventually_ge_atTop 2] with n hn
    apply tsub_le_iff_right.mpr
    refine (measure_mono_ae ?_).trans (measure_union_le _ _)
    filter_upwards [hm n hn] with ω hω h
    by_cases hg : good s m n ω
    · obtain ⟨_,_,hq,hs,_⟩ := hg
      exact Or.inl (hω.2.mpr ⟨hq.1.1, by linarith, lt_of_le_of_ne hq.1.2.2 h⟩)
    exact Or.inr hg
  · filter_upwards [eventually_ge_atTop 2] with n hn
    apply measure_mono_ae
    filter_upwards [hm n hn] with ω hω h
    exact (hω.2.mp h).2.2.ne

/-- Existence uses only finite slants on both sides of the comparison. -/
def finiteMLE {n : ℕ} (y : Fin n → ℝ) : Prop :=
  ∃ q ∈ I, IsMaxOn (fun p ↦ ∏ i, density (y i) p) I q

theorem finite_iff {n : ℕ} (y : Fin n → ℝ) :
    finiteMLE y ↔ ∃ q ∈ I, IsMaxOn (fun p ↦ ∏ i, density (y i) p) D q := by
  constructor
  · rintro ⟨q,hq,hm⟩
    refine ⟨q,hq,fun p hp ↦ ?_⟩
    have ht := tendsto_finsetProd (Finset.univ : Finset (Fin n))
      (fun i _ ↦ HalfNormalSelectionConfine.density_approach hp (y i))
    apply le_of_tendsto ht
    filter_upwards [self_mem_nhdsWithin, nhdsWithin_le_nhds
      (gt_mem_nhds (show (0 : ℝ) < 1 by norm_num))] with e he he'
    exact hm (HalfNormalSelectionConfine.approach_mem hp ⟨he, he'⟩)
  · rintro ⟨q,hq,hm⟩
    exact ⟨q,hq,fun _ hp ↦ hm (interior_subset hp)⟩

theorem finite_translated (right : Bool) (e : ℝ) (hb : 0 < b)
    (s : IIDSample P (translatedLaw right e 2 (sqrt 2 * b))) :
    Tendsto (fun n ↦ P {ω | finiteMLE (fun i : Fin n ↦ s.obs i.val ω)})
      atTop (𝓝 (1 - stdExpSpace {x | winner x = 0})) := by
  let t : IIDSample P (Q b) := HalfNormalMLE.inwardSample right e (sqrt 2 * b) s
  refine (finite_probability hb t).congr fun n ↦ ?_
  apply congrArg P
  ext ω
  simp only [mem_ofPred_eq, finite_iff]
  have hf (q : V) (hq : q ∈ I) : translatedFit right e s n ω q ↔
      IsMaxOn (fun p ↦ ∏ i : Fin n, density (s.obs i.val ω) p) D q := by
    have he (p : V) : (∏ i : Fin n, density (s.obs i.val ω) p) =
        ∏ i ∈ Finset.range n, density (s.obs i ω) p :=
      Fin.prod_univ_eq_prod_range (fun i ↦ density (s.obs i ω) p) n
    simp only [translatedFit, isMaxOn_iff, he, interior_subset hq, true_and]
  constructor
  · rintro ⟨q,hq,hm⟩
    have ho : outwardParam right e q ∈ I := by
      cases right
      · refine ⟨hq.1, ?_⟩
        change -(1:ℝ) < -(q 2) ∧ -(q 2) < 1
        constructor <;> linarith [hq.2.1, hq.2.2]
      exact hq
    exact ⟨_,ho,(hf _ ho).mp (global_fit_outward right e s n ω hm)⟩
  · rintro ⟨q,hq,hm⟩
    have hi : inwardParam right e q ∈ I := by
      cases right
      · refine ⟨hq.1, ?_⟩
        change -(1:ℝ) < -(q 2) ∧ -(q 2) < 1
        constructor <;> linarith [hq.2.1, hq.2.2]
      exact hq
    exact ⟨_,hi,global_fit_inward right e s n ω ((hf _ hq).mpr hm)⟩

#print axioms finite_translated

end Asymptotics.SkewNormalGlobal
