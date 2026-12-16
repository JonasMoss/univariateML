module

public import Asymptotics.Families.GenBetaFixedGlobal
public import Asymptotics.Families.GenBetaConditionalHeldLower

set_option linter.style.header false

/-!
# Fixed scale and lower shape, including the unit upper shape

The power and upper shape are identifiable even when the full model
has a ridge. Confinement with the lower shape held supplies a compact
comparison set for the two-coordinate local theorem.

## Deviations

The lower shape and scale are known. The two free coordinates are
power and upper shape in that order. Maximization is required on events
of probability tending to one, allowing o_P(1) total log likelihood loss.
-/

public section
open Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaFixed.HeldLower

open GenBetaPowerLocal.HeldLower
local notation "U" => EuclideanSpace ℝ (Fin 2)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {b : ℝ} {p : U}

theorem isometry_embed (b : ℝ) : Isometry (GenBetaPowerLocal.HeldLower.embed b) := by
  apply isometry_iff_dist_eq.mpr
  intro u v
  rw [embed_eq, embed_eq, dist_add_left]
  exact (Held.includeCoordinates_isometry inc).dist_eq u v

theorem continuous_log (hb : 0 < b) :
    ContinuousOn (fun w : ℝ × U ↦ L b w.1 w.2) (univ ×ˢ domain) :=
  joint_continuity.comp
    (continuous_fst.prodMk ((continuous_embed b).comp continuous_snd)).continuousOn
    (fun _ hw ↦ ⟨mem_univ _, embed_mem hb hw.2⟩)

theorem confines (hb : 0 < b) (hp : p ∈ domain) (s : IIDSample P (law b p)) :
    ∃ K, IsCompact K ∧ K ⊆ domain ∧ p ∈ K ∧
      ∃ δ > 0, Excludes P (meanGap s (L b) p) (domain \ K) δ := by
  obtain ⟨K,hK,hD,ht,hg⟩ := GenBetaConditionalHeldLower.confines_held_lower_positive
    (embed_mem hb hp) s
  refine ⟨GenBetaPowerLocal.HeldLower.embed b ⁻¹' K,
    (isometry_embed b).isClosedEmbedding.isCompact_preimage hK, ?_, ht, 1, one_pos, ?_⟩
  · intro u hu
    have h := hD hu
    exact ⟨h.1, h.2.2⟩
  obtain ⟨G,hG,h⟩ := hg
  exact ⟨G, hG, fun n ω hw u hu ↦ h n ω hw _ ⟨embed_mem hb hu.1, rfl, hu.2⟩⟩

theorem global_limit (hb : 0 < b) (hp : p ∈ domain) (s : IIDSample P (law b p)) :
    (∃ m, MaximizesInProbability s (L b) domain m) ∧
    ∀ m, FiniteNear.NearMaximizes s (L b) domain m →
      Consistent P m.estimate p ∧ Efficient P m.estimate p (information b p) := by
  obtain ⟨hex,K,hK,hD,ht,hr⟩ := FiniteSlice.restrict s isOpen_domain hp
    (continuous_log hb) (isometry_id (α := U)) (show id p = p from rfl) (confines hb hp s)
  refine ⟨hex, fun m hm ↦ ?_⟩
  have h := compact_limit hb hp s hK hD ht m (hr m hm)
  exact ⟨h.1, h.2.1⟩

/-- The fixed lower shape is b. The physical upper endpoint is exp(-t). -/
theorem physical_limit (hb : 0 < b) (hp : p ∈ domain) (t : ℝ)
    (s : IIDSample P (GenBetaEndpointGlobal.scaleLaw t (GenBetaPowerLocal.HeldLower.embed b p))) :
    let l := physicalLog t (GenBetaPowerLocal.HeldLower.embed b)
    (∃ m, MaximizesInProbability s l domain m) ∧
    ∀ m, FiniteNear.NearMaximizes s l domain m →
      Consistent P m.estimate p ∧ Efficient P m.estimate p (information b p) := by
  obtain ⟨v,hv⟩ := lift_physical t _ (GenBetaPowerLocal.HeldLower.embed b) s
  obtain ⟨⟨m, hm⟩, hlim⟩ := global_limit hb hp v
  exact ⟨⟨m, (hv domain m).1.mpr hm⟩, fun a ha ↦ hlim a ((hv domain a).2.mp ha)⟩

end Asymptotics.GenBetaFixed.HeldLower
end
