module

public import Asymptotics.Confine.Slice
public import Asymptotics.Families.GenBetaFixedPhysical
public import Asymptotics.Families.GenBetaFixedAffinity
public import Asymptotics.Families.GenBetaFixedEmpirical

set_option linter.style.header false

/-!
# Global generalized beta fits on a fixed interval

The full three-shape likelihood separates the regular truth uniformly
from the complement of every neighborhood. Restriction to a coordinate
slice gives a measurable maximum with probability tending to one and
the information limit for all near maxima on the original data.

## Deviations

The upper shape differs from one at truth. Trial parameters may include
the nonidentifiable ridge. The endpoint is known. Total log likelihood
loss tends to zero in probability. Attainment concerns positive finite
parameters at a fixed truth, with no assertion about face estimators.
-/

@[expose] public section
open Set Filter Topology MeasureTheory Real
namespace Asymptotics.GenBetaFixed

open GenBetaPowerLocal Held

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

theorem joint_continuity :
    ContinuousOn (fun w : ℝ × V ↦ logDensity w.1 w.2) (univ ×ˢ positiveDomain) := by
  have h (i : Fin 3) := ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i).comp
    (continuous_snd (X := ℝ) (Y := V))).continuousOn (s := univ ×ˢ positiveDomain)
  have hB := continuousOn_logBeta.comp continuous_snd.continuousOn
    (show MapsTo Prod.snd ((univ : Set ℝ) ×ˢ positiveDomain) positiveDomain from fun _ hw ↦ hw.2)
  have ha := (h 0).log (fun _ hw ↦ hw.2.1.ne')
  have hb : Continuous (fun w : ℝ × V ↦ Kumar.base (w.2 0) w.1) := by
    unfold Kumar.base
    fun_prop
  have hf := hb.continuousOn.log (s := univ ×ˢ positiveDomain)
    (fun w hw ↦ (Kumar.base_pos hw.2.1 w.1).ne')
  exact (((ha.sub hB).sub (((h 0).mul (h 1)).mul
    (continuous_exp.comp continuous_fst).continuousOn)).add
      (((h 2).sub continuousOn_const).mul hf)).add continuous_fst.continuousOn

noncomputable def embed (p : V) (e : Fin k ↪ Fin 3) : F → V :=
  chart (includeCoordinates e) p (freeTruth e p)

theorem embed_truth (p : V) (e : Fin k ↪ Fin 3) : embed p e (freeTruth e p) = p := by
  simp [embed, chart]

theorem embed_isometry (p : V) (e : Fin k ↪ Fin 3) : Isometry (embed p e) :=
  chart_isometry _ (includeCoordinates_isometry e) _ _

/-- Includes candidates on the singular ridge and on either side of it. -/
theorem separates (hp : p ∈ domain) (s : IIDSample P (law p)) {U : Set V} (hU : U ∈ 𝓝 p) :
    ∃ δ > 0, Excludes P (meanGap s logDensity p) (positiveDomain \ U) δ := by
  obtain ⟨η, hη, hgap⟩ := affinity_gap hp hU
  exact excludes hp.1 s sdiff_subset hη (fun v hv ↦ hgap v hv.1 hv.2)

theorem global_limit (hp : p ∈ domain) (s : IIDSample P (law p)) (e : Fin k ↪ Fin 3) :
    let L := fun y z ↦ logDensity y (embed p e z)
    let D := embed p e ⁻¹' positiveDomain
    (∃ m, MaximizesInProbability s L D m) ∧
    ∀ m, FiniteNear.NearMaximizes s L D m →
      Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e) := by
  obtain ⟨K, hK, ht, hD⟩ := exists_compact_subset isOpen_domain hp
  have hgap := separates hp s (mem_interior_iff_mem_nhds.mp ht)
  have hsub : domain ⊆ positiveDomain := inter_subset_left
  obtain ⟨hex, C, hC, hCD, hb, hr⟩ := FiniteSlice.restrict_within s isOpen_domain hp hsub
    (joint_continuity.mono (prod_mono_right hsub)) (embed_isometry p e) (embed_truth p e)
    ⟨K, hK, hD, interior_subset ht, hgap⟩
  refine ⟨hex, fun m hm ↦ ?_⟩
  have h := CompactSlice.compact_slice_limit hp s e hC hCD hb m (hr m hm)
  exact ⟨h.1, h.2.1⟩

/-- Free coordinates follow the supplied order in (power, lower shape, upper shape).
The held endpoint is exp(-t). -/
theorem physical_limit (hp : p ∈ domain) (t : ℝ) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (GenBetaEndpointGlobal.scaleLaw t p)) :
    let L := physicalLog t (embed p e)
    let D := embed p e ⁻¹' positiveDomain
    (∃ m, MaximizesInProbability s L D m) ∧
    ∀ m, FiniteNear.NearMaximizes s L D m →
      Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e) := by
  intro L D
  obtain ⟨v, hv⟩ := lift_physical t p (embed p e) s
  obtain ⟨⟨m, hm⟩, hlim⟩ := global_limit hp v e
  exact ⟨⟨m, (hv D m).1.mpr hm⟩, fun a ha ↦ hlim a ((hv D a).2.mp ha)⟩

end Asymptotics.GenBetaFixed
end
