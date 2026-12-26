module

public import Asymptotics.Families.FKMLStrong

set_option linter.style.header false

/-!
# Measurable global FKML fits under closed restrictions

## Deviations
The restriction contains the fixed truth. The selector maximizes almost
surely from the third observation, with no uniqueness assumption.
-/

public section
open Set MeasureTheory Filter Topology Asymptotics.FKMLFractional
namespace Asymptotics.FKMLGlobal.Strong

theorem selection {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : Chart} (hp : p ∈ domain) (sample : IIDSample P (law p))
    {S : Set Chart} (hc : IsClosed S) (ht : p ∈ S) :
    ∃ m : EstimatorSequence Ω Chart, ∀ᵐ w ∂P,
      (∀ n ≥ 3, m.estimate n w ∈ domain ∩ S ∧
        IsMaxOn (extendedTotal sample logE n w) (domain ∩ S) (m.estimate n w)) ∧
      Tendsto (fun n ↦ m.estimate n w) atTop (𝓝 p) := by
  have hne : (domain ∩ S).Nonempty := ⟨p,hp,ht⟩
  have hs : domain ∩ S ⊆ domain := inter_subset_left
  let := (domain_locallyClosed.inter hc.isLocallyClosed).locallyCompactSpace
  have hσ : IsSigmaCompact (domain ∩ S) := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  choose a ha hmax using exists_measurable_product_argmax_when_attained hσ hne
    (fun _ hq ↦ density_nonneg (hs hq)) (density_usc.mono fun _ h ↦ ⟨h.1,hs h.2⟩)
  let obs (i : ℕ) := (sample.law i).aemeasurable.mk (sample.obs i)
  have hm (i : ℕ) : Measurable (obs i) := (sample.law i).aemeasurable.measurable_mk
  let u (n : ℕ) (w : Ω) := a n (fun i ↦ obs i w)
  refine ⟨⟨u,fun n ↦ (ha n).comp (Measurable.of_eval fun i : Fin n ↦ hm i)⟩,?_⟩
  have he : ∀ᵐ w ∂P, ∀ i, sample.obs i w = obs i w :=
    ae_all_iff.mpr fun i ↦ (sample.law i).aemeasurable.ae_eq_mk
  filter_upwards [he,attained hp sample,consistent hp sample] with w hw hd hcon
  have hf (n : ℕ) (hn : 3 ≤ n) : u n w ∈ domain ∩ S ∧
      IsMaxOn (extendedTotal sample logE n w) (domain ∩ S) (u n w) := by
    let x : Fin n → ℝ := fun i ↦ obs i w
    have hl : extendedTotal sample logE n w = fun q ↦ ∑ i, logE (x i) q := by
      funext q
      simp only [extendedTotal,hw]
      exact (Fin.sum_univ_eq_sum_range (fun i ↦ logE (obs i w) q) n).symm
    obtain ⟨z,hz,hmax'⟩ := hd n hn S hc ht
    rw [hl] at hmax' ⊢
    exact ⟨(hmax n x).1,(max_log_iff hs (hmax n x).1 x).mpr
      ((hmax n x).2 ⟨z,hz,(max_log_iff hs hz x).mp hmax'⟩)⟩
  refine ⟨hf,hcon (fun n ↦ u n w) (fun _ ↦ 0) tendsto_const_nhds ?_⟩
  filter_upwards [eventually_ge_atTop 3] with n hn
  refine ⟨(hf n hn).1.1,?_⟩
  simpa using (isMaxOn_iff.mp (hf n hn).2 p ⟨hp,ht⟩)

end Asymptotics.FKMLGlobal.Strong
