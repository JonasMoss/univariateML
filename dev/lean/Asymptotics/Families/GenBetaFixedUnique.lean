module

public import Asymptotics.Families.GenBetaFixedHeld
public import Asymptotics.Held.StrictConcavity

set_option linter.style.header false

/-!
# Uniqueness on the fixed interval

For a held lower shape, compact separation and confinement work even
at unit upper shape. For a regular full truth we can instead restrict
the global gap directly.

## Deviations

The result concerns exact global maxima on both sample scales,
with probability tending to one at a fixed regular truth.
-/

public section
open Set Filter Topology MeasureTheory Real
namespace Asymptotics.GenBetaFixed

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

namespace HeldLower
open GenBetaPowerLocal.HeldLower
open GenBetaPowerLocal (law_isProbabilityMeasure continuousOn_leftUpper continuousOn_rightUpper
  integrable_obs continuous_logDensity logDensity left_density_bounds right_density_bounds tailRate)
local notation "U" => EuclideanSpace ℝ (Fin 2)
variable {b : ℝ} {p : U}

theorem compact_gap (hb : 0 < b) (hp : p ∈ domain) (s : IIDSample P (law b p))
    {K A : Set U} (hK : IsCompact K) (hKD : K ⊆ domain) (_ht : p ∈ K)
    (hA : IsCompact A) (hAK : A ⊆ K) (htA : p ∉ A) :
    ∃ δ > 0, Excludes P (meanGap s (L b) p) A δ := by
  let : IsProbabilityMeasure (law b p) := law_isProbabilityMeasure (embed_mem hb hp)
  have hJ := hK.image (continuous_embed b)
  have hJD : GenBetaPowerLocal.HeldLower.embed b '' K ⊆ GenBetaPowerLocal.positiveDomain :=
    image_subset_iff.mpr (fun _ hu ↦ embed_mem hb (hKD hu))
  obtain ⟨M,hM⟩ := hJ.bddAbove_image (continuousOn_leftUpper.mono hJD)
  obtain ⟨N,hN⟩ := hJ.bddAbove_image (continuousOn_rightUpper.mono hJD)
  let g := fun z ↦ max M N + |z|
  have gi : Integrable g (law b p) :=
    (integrable_const _).add (integrable_obs (embed_mem hb hp)).abs
  refine compact_excludes_of_continuous s hA hAK htA
    (continuous_logDensity _).measurable (integrable_logDensity hb hp hp)
    (fun u _ ↦ (continuous_logDensity _).measurable)
    (fun u hu ↦ integrable_logDensity hb hp (hKD hu))
    (fun z u hu ↦ ((regularDensity hb).derivative_log u (hKD hu) z).continuousAt.continuousWithinAt)
    (fun _ _ ↦ ⟨univ,g,isOpen_univ,mem_univ _,gi,ae_of_all _ fun z u hu ↦ ?_⟩)
    (fun u hu hne ↦ expected_gap hb hp (hKD hu) hne)
  change logDensity z (GenBetaPowerLocal.HeldLower.embed b u) ≤ g z
  have hu' := embed_mem hb (hKD hu.1)
  by_cases hz : z ≤ 0
  · have h := (left_density_bounds hu' hz).2
    dsimp [g]
    linarith [hM (mem_image_of_mem _ (mem_image_of_mem _ hu.1)), le_max_left M N, abs_nonneg z,
      mul_nonpos_of_nonneg_of_nonpos hu'.2.2.le hz]
  · have h := (right_density_bounds hu' (le_of_not_ge hz)).2
    dsimp [g]
    have hr : 0 < tailRate (GenBetaPowerLocal.HeldLower.embed b u) * exp z :=
      mul_pos (mul_pos hu'.1 hu'.2.1) (exp_pos z)
    linarith [hN (mem_image_of_mem _ (mem_image_of_mem _ hu.1)), le_max_right M N,
      le_abs_self z, hr]

theorem global_unique (hb : 0 < b) (hp : p ∈ domain) (s : IIDSample P (law b p)) :
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ domain ∧
      IsMaxOn (sampleLogLikelihood s (L b) n ω) domain q}) atTop (𝓝 0) := by
  let : IsProbabilityMeasure (law b p) := law_isProbabilityMeasure (embed_mem hb hp)
  let R := regularDensity hb
  exact (LocalDensity.localLikelihood R hp).global_unique (LocalDensity.scoreMoments R hp).posDef
    (LocalDensity.mean_hessian R hp) s Subset.rfl (global_limit hb hp s).1
    (fun _ hε ↦ LocalLikelihood.gap_of_compact s (confines hb hp s) (compact_gap hb hp s)
      (Metric.ball_mem_nhds p hε))

end HeldLower

open GenBetaPowerLocal Held

theorem global_unique {p : V} (hp : p ∈ domain) (s : IIDSample P (law p))
    {k : ℕ} (e : Fin k ↪ Fin 3) :
    let L := fun y z ↦ logDensity y (embed p e z)
    let D := embed p e ⁻¹' positiveDomain
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ D ∧
      IsMaxOn (sampleLogLikelihood s L n ω) D q}) atTop (𝓝 0) := by
  let := law_isProbabilityMeasure hp.1
  exact (localLikelihood hp).global_unique_restrict (scoreMoments hp).posDef (mean_hessian hp)
    s (includeCoordinates e) (includeCoordinates_isometry e) (freeTruth e p)
    (D := positiveDomain) inter_subset_left (global_limit hp s e).1 (separates hp s)

omit [IsProbabilityMeasure P] in
private theorem transfer_unique {p : V} (t : ℝ) {k : ℕ}
    (φ : EuclideanSpace ℝ (Fin k) → V) (D : Set (EuclideanSpace ℝ (Fin k)))
    (s : IIDSample P (GenBetaEndpointGlobal.scaleLaw t p))
    (h : ∀ v : IIDSample P (law p), Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ D ∧
      IsMaxOn (sampleLogLikelihood v (fun y z ↦ logDensity y (φ z)) n ω) D q}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ D ∧
      IsMaxOn (sampleLogLikelihood s (physicalLog t φ) n ω) D q}) atTop (𝓝 0) := by
  have hf : Measurable (fun y : ℝ ↦ exp (-(t + exp y))) := by fun_prop
  have hg : Measurable (fun x : ℝ ↦ log (-log x - t)) := by fun_prop
  obtain ⟨v,hv⟩ := IIDSample.lift_map (ν := law p) hf hg (by intro y; simp) rfl s
  apply (h v).congr'
  refine Eventually.of_forall fun n ↦ measure_congr ?_
  filter_upwards [hv] with ω hw
  simp only [IsMaxOn, IsMaxFilter, eventually_principal, sampleLogLikelihood, ← hw,
    physicalLog_eq, Finset.sum_add_distrib, add_le_add_iff_right]

theorem physical_unique {p : V} (hp : p ∈ domain) (t : ℝ) {k : ℕ} (e : Fin k ↪ Fin 3)
    (s : IIDSample P (GenBetaEndpointGlobal.scaleLaw t p)) :
    let D := embed p e ⁻¹' positiveDomain
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ D ∧
      IsMaxOn (sampleLogLikelihood s (physicalLog t (embed p e)) n ω) D q}) atTop (𝓝 0) :=
  transfer_unique t (embed p e) _ s (fun v ↦ global_unique hp v e)

theorem HeldLower.physical_unique {b : ℝ} (hb : 0 < b) {p : EuclideanSpace ℝ (Fin 2)}
    (hp : p ∈ GenBetaPowerLocal.HeldLower.domain) (t : ℝ)
    (s : IIDSample P (GenBetaEndpointGlobal.scaleLaw t (GenBetaPowerLocal.HeldLower.embed b p))) :
    let D := GenBetaPowerLocal.HeldLower.domain
    let L := physicalLog t (GenBetaPowerLocal.HeldLower.embed b)
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ D ∧
      IsMaxOn (sampleLogLikelihood s L n ω) D q}) atTop (𝓝 0) :=
  transfer_unique t (GenBetaPowerLocal.HeldLower.embed b) _ s (HeldLower.global_unique hb hp)

end Asymptotics.GenBetaFixed
end
