module

public import Asymptotics.Confine.LocalDensity
public import Asymptotics.Families.TukeyBoundedCap
public import Asymptotics.Families.TukeyLambdaHeld
import all Asymptotics.Families.TukeyBoundedCap

set_option linter.style.header false

/-!
# Global Tukey lambda attainment and consistency from likelihood separation

The comparison region can extend to the uniform distribution and arbitrarily
negative shape. Only the local compact set used for measurable selection
needs a cap strictly below one. An isometric chart restricts the comparison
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

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {k : ℕ}

local notation "F" => EuclideanSpace ℝ (Fin k)

/-- An arbitrary isometric chart through the truth. The exterior comparison
is only needed on the intersection of the chart image and the fitted set. -/
theorem wide_chart_attainment {p : V} (hl : p 2 < 1) (s : IIDSample P (law p))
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
    filter_upwards [boundedCap_density_positive_ae hl
      (show p ∈ boundedCap (p 2) from ⟨hS hp, le_rfl⟩)] with x hx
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
  · obtain ⟨c, hpc, hc1⟩ := exists_between hl
    let R := {z | f z 2 < c}
    have hR : R ∈ 𝓝 t :=
      (isOpen_lt ((PiLp.continuous_apply 2 _ 2).comp hf.continuous)
        continuous_const).mem_nhds (by change f t 2 < c; rwa [ht])
    have hex := Excludes.exists_exact_of_local_density htf (hc.preimage hf.continuous)
      hT hg hR (g := fun w ↦ density w.1 (f w.2))
    apply hex
    · exact (boundedCap_density_joint hc1).comp
        (continuous_fst.prodMk (hf.continuous.comp continuous_snd)).continuousOn
        (fun _ hz ↦ ⟨trivial, hS hz.2.1, le_of_lt hz.2.2⟩)
    · intro x z hz
      change logE x (f z) = ENNReal.log (ENNReal.ofReal (density x (f z)))
      simp only [logE, ENNReal.log_ofReal, show density x (f z) ≤ 0 ↔ density x (f z) = 0 from
        ⟨fun h ↦ le_antisymm h (density_nonneg_wide (hS hz.1) x), Eq.le⟩]
  · intro m slack hs hm
    exact Excludes.consistent_near (m := m) htf hT hg hs hm

theorem wide_attainment {p : V} (hl : p 2 < 1) (s : IIDSample P (law p))
    {S : Set V} (hS : S ⊆ wideDomain) (hp : p ∈ S) (hc : IsLocallyClosed S)
    (hgap : ∀ r > 0, ∃ δ > 0, Excludes P
      (extendedMeanGap s (fun x ↦ Real.log (density x p)) logE) (S \ Metric.ball p r) δ) :
    (∃ m, ExtendedMaximizes s logE S m) ∧
      ∀ m slack, TendstoInMeasure P slack atTop (fun _ ↦ 0) →
        ExtendedNearMaximizes s logE S m slack → Consistent P m.estimate p :=
  wide_chart_attainment hl s hS hp hc (f := id) isometry_id (t := p) rfl
    (by simpa using hgap)

/-- Held coordinates in the order used for the reported coefficient vector. -/
theorem wide_slice_attainment {p : V} (hl : p 2 < 1) (s : IIDSample P (law p))
    {S : Set V} (hS : S ⊆ wideDomain) (hp : p ∈ S) (hc : IsLocallyClosed S)
    (e : Fin k ↪ Fin 3)
    (hgap : ∀ r > 0, ∃ δ > 0, Excludes P
      (extendedMeanGap s (fun x ↦ Real.log (density x p)) logE)
      ((S ∩ range (slice e p)) \ Metric.ball p r) δ) :
    (∃ m, ExtendedMaximizes s (fun x z ↦ logE x (slice e p z)) (slice e p ⁻¹' S) m) ∧
      ∀ m slack, TendstoInMeasure P slack atTop (fun _ ↦ 0) →
        ExtendedNearMaximizes s (fun x z ↦ logE x (slice e p z)) (slice e p ⁻¹' S) m slack →
        Consistent P m.estimate (Held.freeTruth e p) :=
  wide_chart_attainment hl s hS hp hc (f := slice e p)
    (Held.chart_isometry _ (Held.includeCoordinates_isometry e) _ _)
    (by simp [slice, Held.chart]) hgap

end Asymptotics.TukeyLambdaRegular
end
