module

public import Asymptotics.Families.TukeyWideAttain
import all Asymptotics.Families.TukeyBoundedCap

set_option linter.style.header false

/-!
# A common measurable Tukey lambda fit on the closed shape domain

At shape one the density jumps at the two endpoints, with the upper value
included. The moving support and the peak bound give joint upper
semicontinuity there. This yields a single data-only rule on each fixed
locally closed fitting set.

## Deviations

The rule gives a maximizer whenever a maximum exists. On samples without
attainment it returns a feasible point. It does not detect such samples,
or establish uniqueness.
-/

public section

open Filter Topology MeasureTheory Set

namespace Asymptotics.TukeyLambdaRegular

/-- Joint upper semicontinuity includes the uniform law and its endpoints. -/
theorem wide_density_usc :
    UpperSemicontinuousOn (fun z : ℝ × V ↦ density z.1 z.2) (univ ×ˢ wideDomain) := by
  intro z hz b hb
  have hj (i : Fin 3) : Continuous (fun w : ℝ × V ↦ w.2 i) :=
    (PiLp.continuous_apply 2 _ i).comp continuous_snd
  rcases hz.2.2.eq_or_lt with h1 | h1
  · by_cases hx : |z.1 - z.2 0| ≤ z.2 1
    · have he : density z.1 z.2 = 1 / (2 * z.2 1) := by simp [density, h1, hx]
      have hc : ContinuousAt (fun w : ℝ × V ↦ 1 / (2 * w.2 1)) z :=
        continuousAt_const.div (continuousAt_const.mul (hj 1).continuousAt)
          (mul_ne_zero (by norm_num) hz.2.1.ne')
      have hu := hc.continuousWithinAt (s := univ ×ˢ wideDomain) |>.tendsto.eventually
        (gt_mem_nhds (lt_of_eq_of_lt he.symm hb))
      filter_upwards [hu, self_mem_nhdsWithin] with v hv hvK
      exact (wide_fitted_density_peak hvK.2 _).trans_lt hv
    · have h0 : 0 < b := (density_nonneg_wide hz.2 _).trans_lt hb
      have hpos : 0 < z.2 2 := by rw [h1]; exact one_pos
      have hs : z.2 1 / z.2 2 < |z.1 - z.2 0| := by
        rw [h1, div_one]
        exact lt_of_not_ge hx
      have hu : ∀ᶠ v in 𝓝 z, v.2 1 / v.2 2 < |v.1 - v.2 0| :=
        ((hj 1).continuousAt.div (hj 2).continuousAt hpos.ne').eventually_lt
          (continuous_fst.sub (hj 0)).abs.continuousAt hs
      have hv : ∀ᶠ v in 𝓝 z, 0 < v.2 2 := (hj 2).continuousAt.eventually (lt_mem_nhds hpos)
      filter_upwards [hu.filter_mono nhdsWithin_le_nhds, hv.filter_mono nhdsWithin_le_nhds,
        self_mem_nhdsWithin] with v hvU hvP hvK
      exact lt_of_eq_of_lt (positive_shape_off_support
        ⟨hvK.2.1, (by norm_num : (-1 : ℝ) ≤ 0).trans hvP.le, hvK.2.2⟩ hvP hvU) h0
  · obtain ⟨c, hz2, hc⟩ := exists_between h1
    have hu : univ ×ˢ boundedCap c ∈ 𝓝[univ ×ˢ wideDomain] z := by
      have hv : ∀ᶠ v in 𝓝 z, v.2 2 < c := (hj 2).continuousAt.eventually (gt_mem_nhds hz2)
      filter_upwards [hv.filter_mono nhdsWithin_le_nhds, self_mem_nhdsWithin] with v hvC hvK
      exact ⟨trivial, hvK.2, hvC.le⟩
    exact ((boundedCap_density_joint hc z ⟨trivial, hz.2, hz2.le⟩).mono_of_mem_nhdsWithin hu)
      |>.tendsto.eventually (gt_mem_nhds hb)

variable {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

/-- A continuous chart is enough. In particular the shape cap can be active. -/
theorem wide_chart_rule {f : F → V} {D : Set F}
    (hf : ContinuousOn f D) (hD : MapsTo f D wideDomain)
    (hc : IsLocallyClosed D) (hne : D.Nonempty) (n : ℕ) :
    ∃ a : (Fin n → ℝ) → F, Measurable a ∧ ∀ x, a x ∈ D ∧
      ((∃ q ∈ D, IsMaxOn (fun z ↦ ∑ i, logE (x i) (f z)) D q) →
        IsMaxOn (fun z ↦ ∑ i, logE (x i) (f z)) D (a x)) := by
  let := hc.locallyCompactSpace
  have hσ : IsSigmaCompact D := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  apply exists_measurable_argmax_when_attained
    («F» := fun x : Fin n → ℝ ↦ fun z ↦ ∑ i, logE (x i) (f z)) hσ hne
  intro K hK _ _
  apply usc_extended_total_of_usc (L := fun x z ↦ logE x (f z))
    (g := fun z ↦ density z.1 (f z.2))
  · exact wide_density_usc.comp
      (continuous_fst.continuousOn.prodMk (hf.comp continuous_snd.continuousOn
        (show MapsTo Prod.snd ((univ : Set ℝ) ×ˢ K) D from fun _ hz ↦ hK hz.2)))
      (fun _ hz ↦ ⟨trivial, hD (hK hz.2)⟩)
  · exact fun _ _ hz ↦ density_nonneg_wide (hD (hK hz)) _
  · intro x z hz
    simp only [logE, ENNReal.log_ofReal, show density x (f z) ≤ 0 ↔ density x (f z) = 0 from
      ⟨fun h ↦ le_antisymm h (density_nonneg_wide (hD (hK hz)) x), Eq.le⟩]

theorem wide_rule {S : Set V} (hS : S ⊆ wideDomain) (hc : IsLocallyClosed S)
    (hne : S.Nonempty) (n : ℕ) :
    ∃ a : (Fin n → ℝ) → V, Measurable a ∧ ∀ x, a x ∈ S ∧
      ((∃ q ∈ S, IsMaxOn (fun z ↦ ∑ i, logE (x i) z) S q) →
        IsMaxOn (fun z ↦ ∑ i, logE (x i) z) S (a x)) :=
  wide_chart_rule (f := id) continuousOn_id hS hc hne n

theorem wide_slice_rule (p : V) (e : Fin k ↪ Fin 3) {S : Set V}
    (hS : S ⊆ wideDomain) (hc : IsLocallyClosed S) (hne : (slice e p ⁻¹' S).Nonempty) (n : ℕ) :
    ∃ a : (Fin n → ℝ) → F, Measurable a ∧ ∀ x, a x ∈ slice e p ⁻¹' S ∧
      ((∃ q ∈ slice e p ⁻¹' S,
          IsMaxOn (fun z ↦ ∑ i, logE (x i) (slice e p z)) (slice e p ⁻¹' S) q) →
        IsMaxOn (fun z ↦ ∑ i, logE (x i) (slice e p z)) (slice e p ⁻¹' S) (a x)) := by
  have hf : Continuous (slice e p) :=
    (Held.chart_isometry _ (Held.includeCoordinates_isometry e) _ _).continuous
  exact wide_chart_rule hf.continuousOn (fun _ hz ↦ hS hz) (hc.preimage hf) hne n

end Asymptotics.TukeyLambdaRegular
end
