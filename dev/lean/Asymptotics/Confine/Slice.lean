module

public import Asymptotics.Confine.Restriction
public import Asymptotics.Families.LocalRootCommon
import all Asymptotics.Families.FiniteNear

set_option linter.style.header false

/-!
# Restricting a finite likelihood gap to a coordinate slice

An isometry has compact preimages of compact sets. A gap against the
truth therefore transfers to every such slice through truth. The compact
set may lie in a smaller open regular region than the full fitting domain.
This permits singular competitors when proving regular limit laws.

## Deviations

The likelihood is real valued and jointly continuous on the regular
region. The input is a simultaneous gap in average log likelihood.
Existence is in probability and the near fit loses o_P(1) in total.
-/

public section
open Filter Topology MeasureTheory Set
namespace Asymptotics.FiniteSlice

variable {Ω X Θ : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} {ν : Measure X} {k : ℕ}


private theorem coe_total (s : IIDSample P ν) (L : X → EuclideanSpace ℝ (Fin k) → ℝ)
    (n : ℕ) (ω : Ω) (z : EuclideanSpace ℝ (Fin k)) :
    extendedTotal s (fun x q ↦ (L x q : EReal)) n ω z =
      (sampleLogLikelihood s L n ω z : EReal) :=
  (map_sum Real.toERealAddHom (fun i ↦ L (s.obs i ω) z) (Finset.range n)).symm

private theorem gap (s : IIDSample P ν) {L : X → Θ → ℝ} {φ : EuclideanSpace ℝ (Fin k) → Θ}
    {t : EuclideanSpace ℝ (Fin k)} {D : Set Θ}
    {K : Set (EuclideanSpace ℝ (Fin k))} {δ : ℝ} (ht : t ∈ K)
    (he : Excludes P (meanGap s L (φ t)) (φ '' ((φ ⁻¹' D) \ K)) δ) :
    ExteriorGap P (extendedTotal s (fun x q ↦ (L x (φ q) : EReal))) (φ ⁻¹' D) K δ := by
  obtain ⟨G, hG, g⟩ := he
  refine ⟨fun n ↦ if 0 < n then G n else ∅, ?_, ?_⟩
  · apply hG.congr'
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    rw [ite_eq_left hn]
  intro n ω hw z hz
  change ω ∈ (if 0 < n then G n else ∅) at hw
  split_ifs at hw with hn
  swap
  · exact False.elim hw
  have h := g n ω hw _ (mem_image_of_mem φ hz)
  unfold meanGap empiricalMean at h
  rw [smul_eq_mul, smul_eq_mul, ← mul_sub, lt_inv_mul_iff₀ (by positivity : 0 < (n : ℝ))] at h
  refine ⟨t, ht, ?_⟩
  exact (by
    rw [coe_total s (fun x q ↦ L x (φ q)), coe_total s (fun x q ↦ L x (φ q)),
      ← EReal.coe_add, EReal.coe_lt_coe_iff, add_comm]
    exact lt_sub_iff_add_lt.mp h)

private theorem transfer [TopologicalSpace X] [SecondCountableTopology X]
    [OpensMeasurableSpace X] (s : IIDSample P ν) {L : X → EuclideanSpace ℝ (Fin k) → ℝ}
    {S K : Set (EuclideanSpace ℝ (Fin k))} {δ : ℝ}
    (hc : ContinuousOn (fun x : X × EuclideanSpace ℝ (Fin k) ↦ L x.1 x.2) (univ ×ˢ K))
    (hK : IsCompact K) (hne : K.Nonempty) (hKS : K ⊆ S) (hd : 0 < δ)
    (hg : ExteriorGap P (extendedTotal s (fun x z ↦ (L x z : EReal))) S K δ) :
    (∃ m, MaximizesInProbability s L S m) ∧ ∀ m,
      FiniteNear.NearMaximizes s L S m → FiniteNear.NearMaximizes s L K m := by
  constructor
  · obtain ⟨m, hm⟩ := hg.exists_exact_density s hd.le hKS hK hne
      (Real.continuous_exp.comp_continuousOn hc) (by
        intro x z
        change _ = ENNReal.log (ENNReal.ofReal (Real.exp (L x z)))
        rw [ENNReal.log_ofReal, ite_eq_right (not_le.mpr (Real.exp_pos _)), Real.log_exp])
    refine ⟨m, ?_⟩
    simpa only [ExactMaximum, MaximizesInProbability, isMaxOn_iff, coe_total,
      EReal.coe_le_coe_iff] using hm
  intro m hm ε hε
  have hr : Tendsto (fun n : ℕ ↦ P { _ω : Ω | (n : ℝ) * δ < ε}) atTop (𝓝 0) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [(tendsto_natCast_atTop_atTop.atTop_mul_const hd).eventually
      (eventually_ge_atTop ε)] with n hn
    simp [not_lt.mpr hn]
  have hn : NearMaximum P (extendedTotal s (fun x z ↦ (L x z : EReal))) S m
      (fun _ _ ↦ ε) := by
    simpa only [NearMaximum, coe_total, ← EReal.coe_add, EReal.coe_le_coe_iff] using hm ε hε
  simpa only [NearMaximum, coe_total, ← EReal.coe_add, EReal.coe_le_coe_iff] using
    hg.restrict_near hKS hr hn

variable [IsProbabilityMeasure P] [TopologicalSpace X] [SecondCountableTopology X]
  [OpensMeasurableSpace X]
  [MetricSpace Θ] (s : IIDSample P ν) {D R : Set Θ} {p : Θ}
  {L : X → Θ → ℝ} {φ : EuclideanSpace ℝ (Fin k) → Θ} {t : EuclideanSpace ℝ (Fin k)}

theorem restrict_within (hR : IsOpen R) (hp : p ∈ R) (hRD : R ⊆ D)
    (hc : ContinuousOn (fun x : X × Θ ↦ L x.1 x.2) (univ ×ˢ R))
    (hi : Isometry φ) (ht : φ t = p)
    (hgap : ∃ K, IsCompact K ∧ K ⊆ R ∧ p ∈ K ∧
      ∃ δ > 0, Excludes P (meanGap s L p) (D \ K) δ) :
    (∃ m, MaximizesInProbability s (fun x z ↦ L x (φ z)) (φ ⁻¹' D) m) ∧
      ∃ K, IsCompact K ∧ K ⊆ φ ⁻¹' R ∧ t ∈ interior K ∧ ∀ m,
        FiniteNear.NearMaximizes s (fun x z ↦ L x (φ z)) (φ ⁻¹' D) m →
        FiniteNear.NearMaximizes s (fun x z ↦ L x (φ z)) K m := by
  rw [← ht] at hp hgap
  obtain ⟨K, hK, hKR, _, δ, hd, he⟩ := hgap
  obtain ⟨B, hB, htB, hBR⟩ := exists_compact_subset (hR.preimage hi.continuous)
    (show t ∈ φ ⁻¹' R from hp)
  let C := (φ ⁻¹' K) ∪ B
  have hC : IsCompact C := (hi.isClosedEmbedding.isCompact_preimage hK).union hB
  have hCR : C ⊆ φ ⁻¹' R := union_subset (preimage_mono hKR) hBR
  have htC : t ∈ interior C := interior_mono subset_union_right htB
  have hg := gap s (t := t) (L := L) (φ := φ) (D := D) (δ := δ) (interior_subset htC)
    (he.mono (by
      rintro _ ⟨z, hz, rfl⟩
      exact ⟨hz.1, fun h ↦ hz.2 (Or.inl h)⟩) le_rfl)
  have hcont : ContinuousOn (fun x : X × EuclideanSpace ℝ (Fin k) ↦ L x.1 (φ x.2))
      (univ ×ˢ C) :=
    hc.comp (continuous_fst.prodMk (hi.continuous.comp continuous_snd)).continuousOn
      (fun _ hw ↦ ⟨mem_univ _, hCR hw.2⟩)
  obtain ⟨hm, hn⟩ := transfer s (L := fun x z ↦ L x (φ z)) hcont hC ⟨_, interior_subset htC⟩
    (hCR.trans (preimage_mono hRD)) hd hg
  exact ⟨hm, C, hC, hCR, htC, hn⟩

theorem restrict (hD : IsOpen D) (hp : p ∈ D)
    (hc : ContinuousOn (fun x : X × Θ ↦ L x.1 x.2) (univ ×ˢ D))
    (hi : Isometry φ) (ht : φ t = p)
    (hgap : ∃ K, IsCompact K ∧ K ⊆ D ∧ p ∈ K ∧
      ∃ δ > 0, Excludes P (meanGap s L p) (D \ K) δ) :
    (∃ m, MaximizesInProbability s (fun x z ↦ L x (φ z)) (φ ⁻¹' D) m) ∧
      ∃ K, IsCompact K ∧ K ⊆ φ ⁻¹' D ∧ t ∈ interior K ∧ ∀ m,
        FiniteNear.NearMaximizes s (fun x z ↦ L x (φ z)) (φ ⁻¹' D) m →
        FiniteNear.NearMaximizes s (fun x z ↦ L x (φ z)) K m :=
  restrict_within s hD hp Subset.rfl hc hi ht hgap

end Asymptotics.FiniteSlice
end
