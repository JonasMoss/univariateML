module

public import Asymptotics.Confine.LocalDensity
public import Asymptotics.Families.TukeyBoundedCap
public import Asymptotics.Families.TukeyLambdaHeld
import all Asymptotics.Families.TukeyBoundedCap

set_option linter.style.header false

/-!
# Global Tukey lambda attainment and consistency from likelihood separation

Joint upper semicontinuity on the closed shape domain gives measurable
attainment even at uniform truth. An isometric chart restricts comparison
to the actual slice, including cases without a lower shape bound.

## Deviations

The results assume separation outside each ball on the fitted slice. The
selector is local to a fixed truth and globally exact with probability
tending to one. Consistency of near fits does not assert a rate or uniqueness.
-/

public section

open Filter Topology MeasureTheory Set

namespace Asymptotics.TukeyLambdaRegular

open Frechet (ExtendedMaximizes ExtendedNearMaximizes)

theorem wideDomain_locallyClosed : IsLocallyClosed wideDomain :=
  (isOpen_lt (continuous_const (y := (0 : ℝ)))
    (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1)).isLocallyClosed.inter
    (isClosed_le (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2)
      (continuous_const (y := (1 : ℝ)))).isLocallyClosed

theorem fitDomain_locallyClosed : IsLocallyClosed fitDomain :=
  (isOpen_lt (continuous_const (y := (0 : ℝ)))
    (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 1)).isLocallyClosed.inter
    ((isClosed_Icc (a := (-1 : ℝ)) (b := 1)).preimage
      (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) 2)).isLocallyClosed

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

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {k : ℕ}

local notation "F" => EuclideanSpace ℝ (Fin k)

theorem wide_chart_usc {f : F → V} {D K : Set F}
    (hf : ContinuousOn f D) (hD : MapsTo f D wideDomain)
    (hK : K ⊆ D) (n : ℕ) :
    UpperSemicontinuousOn
      (fun z : (Fin n → ℝ) × F ↦ ∑ i, logE (z.1 i) (f z.2)) (univ ×ˢ K) := by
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

/-- An arbitrary isometric chart through the truth. The exterior comparison
is only needed on the intersection of the chart image and the fitted set. -/
theorem wide_chart_attainment {p : V} (s : IIDSample P (law p))
    {S : Set V} (hS : S ⊆ wideDomain) (hp : p ∈ S) (hc : IsLocallyClosed S)
    {f : F → V} (hf : Isometry f) {t : F} (ht : f t = p)
    (hgap : ∀ r > 0, ∃ δ > 0, Excludes P
      (extendedMeanGap s (fun x ↦ Real.log (density x p)) logE)
      ((S ∩ range f) \ Metric.ball p r) δ) :
    (∃ m, ExtendedMaximizes s (fun x z ↦ logE x (f z)) (f ⁻¹' S) m) ∧
      ∀ m slack, TendstoInMeasure P slack atTop (fun _ ↦ 0) →
        ExtendedNearMaximizes s (fun x z ↦ logE x (f z)) (f ⁻¹' S) m slack →
        Consistent P m.estimate t := by
  let L := fun x z ↦ logE x (f z)
  let T := fun x ↦ Real.log (density x p)
  have hT : ∀ᵐ x ∂law p, L x t = (T x : EReal) := by
    filter_upwards [fitted_density_positive_ae (hS hp)] with x hx
    dsimp [L, T]
    rw [ht, logE, ite_eq_right hx.ne']
  have htf : t ∈ f ⁻¹' S := by rwa [mem_preimage, ht]
  have hg : ∀ r > 0, ∃ δ > 0, Excludes P (extendedMeanGap s T L)
      ((f ⁻¹' S) \ Metric.ball t r) δ := by
    intro r hr
    obtain ⟨δ, hd, G, hG, h⟩ := hgap r hr
    refine ⟨δ, hd, G, hG, fun n ω hw z hz ↦ h n ω hw (f z) ⟨⟨hz.1, z, rfl⟩, ?_⟩⟩
    rw [Metric.mem_ball, ← ht, hf.dist_eq]
    exact hz.2
  constructor
  · apply Excludes.exists_exact_of_local_usc htf (hc.preimage hf.continuous)
      hT hg (R := univ) univ_mem
    intro K hK _ n
    exact wide_chart_usc (D := f ⁻¹' S) hf.continuous.continuousOn
      (fun _ hz ↦ hS hz) (hK.trans inter_subset_left) n
  · intro m slack hs hm
    exact Excludes.consistent_near (m := m) htf hT hg hs hm

theorem wide_attainment {p : V} (s : IIDSample P (law p))
    {S : Set V} (hS : S ⊆ wideDomain) (hp : p ∈ S) (hc : IsLocallyClosed S)
    (hgap : ∀ r > 0, ∃ δ > 0, Excludes P
      (extendedMeanGap s (fun x ↦ Real.log (density x p)) logE) (S \ Metric.ball p r) δ) :
    (∃ m, ExtendedMaximizes s logE S m) ∧
      ∀ m slack, TendstoInMeasure P slack atTop (fun _ ↦ 0) →
        ExtendedNearMaximizes s logE S m slack → Consistent P m.estimate p :=
  wide_chart_attainment s hS hp hc (f := id) isometry_id (t := p) rfl
    (by simpa using hgap)

/-- Held coordinates in the order used for the reported coefficient vector. -/
theorem wide_slice_attainment {p : V} (s : IIDSample P (law p))
    {S : Set V} (hS : S ⊆ wideDomain) (hp : p ∈ S) (hc : IsLocallyClosed S)
    (e : Fin k ↪ Fin 3)
    (hgap : ∀ r > 0, ∃ δ > 0, Excludes P
      (extendedMeanGap s (fun x ↦ Real.log (density x p)) logE)
      ((S ∩ range (slice e p)) \ Metric.ball p r) δ) :
    (∃ m, ExtendedMaximizes s (fun x z ↦ logE x (slice e p z)) (slice e p ⁻¹' S) m) ∧
      ∀ m slack, TendstoInMeasure P slack atTop (fun _ ↦ 0) →
        ExtendedNearMaximizes s (fun x z ↦ logE x (slice e p z)) (slice e p ⁻¹' S) m slack →
        Consistent P m.estimate (Held.freeTruth e p) :=
  wide_chart_attainment s hS hp hc (f := slice e p)
    (Held.chart_isometry _ (Held.includeCoordinates_isometry e) _ _)
    (by simp [slice, Held.chart]) hgap

end Asymptotics.TukeyLambdaRegular
end
