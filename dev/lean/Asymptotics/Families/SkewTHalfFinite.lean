module

public import Asymptotics.Families.SkewTHalfLaw
import all Asymptotics.Families.SkewTHalfAttainment

set_option linter.style.header false

/-! # Attainment with finite slant and finite degrees of freedom

At finite true degrees of freedom consistency removes the infinite-df
boundary and the opposite hard slant. A measurable tie-breaking rule
that prefers ordinary maximizers detects their existence. The probability
limit is the chance of a smooth winner in the spacing comparison.

## Deviations

The probability limit covers the two half-t orientations, including
true degrees of freedom one. At half-normal truth the inverse-df coordinate
has a separate boundary decision. The finite-sample equivalences below
still apply there.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewTHalfFinite

open HalfSkewStudentConfine SkewTHalfAttainment SkewTHalfReported
open TwoPieceStudentRegular (V)
open SkewTHalfUnique (winner)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {b t : ℝ}

/-- Both the candidate and all comparison points have finite slant and
finite degrees of freedom, with degrees of freedom at least one. -/
def finiteMLE {n : ℕ} (y : Fin n → ℝ) : Prop :=
  ∃ q ∈ finiteChart, IsMaxOn (fun p ↦ ∏ i, density (y i) p) finiteChart q

/-- The two domains have exactly the same likelihood upper bounds, even
when the supremum is infinite. -/
theorem upper_bounds_eq {n : ℕ} (y : Fin n → ℝ) :
    upperBounds ((fun p ↦ ∏ i, density (y i) p) '' finiteChart) =
      upperBounds ((fun p ↦ ∏ i, density (y i) p) '' D) := by
  ext a
  constructor
  · rintro h _ ⟨q, hq, rfl⟩
    have ht := tendsto_finsetProd (Finset.univ : Finset (Fin n))
      (fun i _ ↦ density_approach hq (y i))
    apply le_of_tendsto ht
    filter_upwards [self_mem_nhdsWithin, nhdsWithin_le_nhds
      (gt_mem_nhds (show (0 : ℝ) < 1 by norm_num))] with e he he'
    exact interior_bound y h (approach_mem hq ⟨he, he'⟩)
  · exact fun h _ hv ↦ h (image_mono finite_subset hv)

theorem finite_iff {n : ℕ} (y : Fin n → ℝ) :
    finiteMLE y ↔ ∃ q ∈ finiteChart, IsMaxOn (fun p ↦ ∏ i, density (y i) p) D q := by
  constructor
  · rintro ⟨q, hq, hm⟩
    have hb : (∏ i, density (y i) q) ∈
        upperBounds ((fun p ↦ ∏ i, density (y i) p) '' finiteChart) := by
      rintro _ ⟨v, hv, rfl⟩
      exact hm hv
    rw [upper_bounds_eq] at hb
    exact ⟨q, hq, isMaxOn_iff.mpr fun v hv ↦ hb ⟨v, hv, rfl⟩⟩
  · rintro ⟨q, hq, hm⟩
    exact ⟨q, hq, isMaxOn_iff.mpr fun _ hp ↦ hm (finite_subset hp)⟩

theorem translated_iff (right : Bool) (e : ℝ)
    (s : IIDSample P (translatedLaw right e b t)) (n : ℕ) (ω : Ω) :
    finiteMLE (fun i : Fin n ↦ s.obs i.val ω) ↔
      ∃ q ∈ finiteChart, translatedFit right e s n ω q := by
  have he (p : V) : (∏ i : Fin n, density (s.obs i.val ω) p) =
      ∏ i ∈ Finset.range n, density (s.obs i ω) p :=
    Fin.prod_univ_eq_prod_range (fun i ↦ density (s.obs i ω) p) n
  rw [finite_iff]
  simp only [translatedFit, isMaxOn_iff, he]
  exact ⟨fun ⟨q, hq, hm⟩ ↦ ⟨q, hq, finite_subset hq, hm⟩,
    fun ⟨q, hq, _, hm⟩ ↦ ⟨q, hq, hm⟩⟩

theorem finite_inward (right : Bool) (e : ℝ) {q : V} (hq : q ∈ D) :
    q ∈ finiteChart ↔ |inwardParam right e q 2| < 1 ∧ 0 < q 3 := by
  have he : |inwardParam right e q 2| = |q 2| := by
    cases right <;> simp [inwardParam]
  rw [he, abs_lt]
  exact ⟨fun h ↦ ⟨h.1.2.1, h.2⟩, fun h ↦ ⟨⟨hq.1, h.1, hq.2.2⟩, h.2⟩⟩

variable [IsProbabilityMeasure P]

theorem finite_translated (right : Bool) (e : ℝ) (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (hpos : 0 < t) (s : IIDSample P (translatedLaw right e b t)) :
    Tendsto (fun n ↦ P {ω | finiteMLE (fun i : Fin n ↦ s.obs i.val ω)})
      atTop (𝓝 (1 - stdExpSpace {x | winner ht x = 0})) := by
  obtain ⟨m, hm⟩ := exists_translated_prefer_finite right e s
  have hf : Tendsto (fun n ↦ P {ω | ¬ translatedFit right e s n ω (m.estimate n ω)})
      atTop (𝓝 0) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_ge_atTop 3] with n hn
    exact (ae_iff.mp ((hm n hn).mono fun _ h ↦ h.1)).symm
  let q := (inwardEstimator right e m).estimate
  have hc (i : Fin 4) : Continuous (fun v : V ↦ v i) := PiLp.continuous_apply 2 _ i
  have hs := (hc 2).continuousAt.eventually
    (lt_mem_nhds (show 0 < (truth b t) 2 by norm_num [truth]))
  have ht' := (hc 3).continuousAt.eventually
    (lt_mem_nhds (show 0 < (truth b t) 3 from hpos))
  obtain ⟨r, hr, hball⟩ := Metric.mem_nhds_iff.mp (hs.and ht')
  have hcons := translated_consistent right e hb ht s m hf
  rw [Consistent, tendstoInMeasure_iff_dist] at hcons
  let A (n : ℕ) := {ω | q n ω 2 = 1}
  have hA (n : ℕ) : MeasurableSet (A n) :=
    measurableSet_eq_fun ((hc 2).measurable.comp
      ((inwardEstimator right e m).measurable_estimate n)) measurable_const
  have hU : Tendsto (fun n ↦ P (A n)ᶜ) atTop
      (𝓝 (1 - stdExpSpace {x | winner ht x = 0})) := by
    simp_rw [prob_compl_eq_one_sub (hA _)]
    exact ENNReal.Tendsto.sub tendsto_const_nhds
      (SkewTHalfLaw.translated right e hb ht s m hf).2 (Or.inr (measure_ne_top _ _))
  have hL := ENNReal.Tendsto.sub hU (hcons r hr) (Or.inr (by simp))
  rw [tsub_zero] at hL
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' hL hU ?_ ?_
  · filter_upwards [eventually_ge_atTop 3] with n hn
    apply tsub_le_iff_right.mpr
    refine (measure_mono_ae ?_).trans (measure_union_le _ _)
    filter_upwards [hm n hn] with ω hω h
    by_cases hd : r ≤ dist (q n ω) (truth b t)
    · exact Or.inr hd
    obtain ⟨hsl, hdf⟩ := hball (Metric.mem_ball.mpr (not_le.mp hd))
    have hv : q n ω 2 ≤ 1 := (inward_mem right e hω.1.1).2.1.2
    apply Or.inl
    apply (translated_iff right e s n ω).mpr
    apply hω.2.mpr
    apply (finite_inward right e hω.1.1).mpr
    change |q n ω 2| < 1 ∧ 0 < q n ω 3
    rw [abs_of_pos hsl]
    exact ⟨lt_of_le_of_ne hv h, hdf⟩
  · filter_upwards [eventually_ge_atTop 3] with n hn
    apply measure_mono_ae
    filter_upwards [hm n hn] with ω hω h
    have hi := hω.2.mp ((translated_iff right e s n ω).mp h)
    exact (abs_lt.mp ((finite_inward right e hω.1.1).mp hi).1).2.ne

#print axioms finite_translated

end Asymptotics.SkewTHalfFinite
end
