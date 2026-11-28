module

public import UnivariateML.Generic.AE3WeightedChart
public import Mathlib.Topology.Constructions.SumProd

set_option linter.style.header false

/-! Comparing sample derivatives across disjoint open candidate charts. -/

@[expose] public section

open Set Filter MeasureTheory Topology

namespace UnivariateML.AE8Heights

variable {P Q E Y : Type*} [TopologicalSpace P] [TopologicalSpace Q]
  [TopologicalSpace E] [TopologicalSpace Y]

private def combined (S : Set (P × E)) (T : Set (Q × E)) : Set ((P ⊕ Q) × E) :=
  (Homeomorph.sumProdDistrib (X := P) (Y := Q) (Z := E)) ⁻¹'
    (Sum.inl '' S ∪ Sum.inr '' T)

private theorem continuousOn_combined {S : Set (P × E)} {T : Set (Q × E)}
    (hS : IsOpen S) (hT : IsOpen T) {f : P × E → Y} {g : Q × E → Y}
    (hf : ContinuousOn f S) (hg : ContinuousOn g T) :
    ContinuousOn (fun z : (P ⊕ Q) × E ↦ z.1.elim (fun p ↦ f (p, z.2))
      (fun q ↦ g (q, z.2))) (combined S T) := by
  let e : ((P ⊕ Q) × E) ≃ₜ (P × E) ⊕ (Q × E) := Homeomorph.sumProdDistrib
  have hc : ContinuousOn (Sum.elim f g) (Sum.inl '' S ∪ Sum.inr '' T) := by
    rintro _ (⟨z, hz, rfl⟩ | ⟨z, hz, rfl⟩)
    · apply ContinuousAt.continuousWithinAt
      apply IsOpenEmbedding.inl.continuousAt_iff.mp
      exact hf.continuousAt (hS.mem_nhds hz)
    · apply ContinuousAt.continuousWithinAt
      apply IsOpenEmbedding.inr.continuousAt_iff.mp
      exact hg.continuousAt (hT.mem_nhds hz)
  have hcomp : ContinuousOn (Sum.elim f g ∘ e) (combined S T) :=
    hc.comp e.continuous.continuousOn (fun _ hz ↦ hz)
  convert hcomp using 1
  funext z
  rcases z with ⟨p | q, x⟩ <;> rfl

private theorem sumLocallyCompact [LocallyCompactSpace P] [LocallyCompactSpace Q] :
    LocallyCompactSpace (P ⊕ Q) := by
  constructor
  rintro (p | q) U hU
  · rw [nhds_inl, mem_map] at hU
    obtain ⟨K, hK, hKU, hc⟩ := local_compact_nhds hU
    exact ⟨Sum.inl '' K, by rw [nhds_inl]; exact image_mem_map hK, image_subset_iff.mpr hKU,
      hc.image continuous_inl⟩
  · rw [nhds_inr, mem_map] at hU
    obtain ⟨K, hK, hKU, hc⟩ := local_compact_nhds hU
    exact ⟨Sum.inr '' K, by rw [nhds_inr]; exact image_mem_map hK, image_subset_iff.mpr hKU,
      hc.image continuous_inr⟩

/-- Weighted winners from two disjoint scalar charts cannot tie almost
everywhere wherever their scores disagree at an observed level. -/
theorem ae_weighted_cross [LocallyCompactSpace P] [SecondCountableTopology P]
    [LocallyCompactSpace Q] [SecondCountableTopology Q] {n : ℕ}
    {S : Set (P × ℝ)} {T : Set (Q × ℝ)} (hS : IsOpen S) (hT : IsOpen T)
    {f d : P × ℝ → ℝ} {g s : Q × ℝ → ℝ}
    (hf : ContinuousOn f S) (hd : ContinuousOn d S)
    (hg : ContinuousOn g T) (hs : ContinuousOn s T)
    (hfd : ∀ p t, (p, t) ∈ S → HasDerivAt (fun v ↦ f (p, v)) (d (p, t)) t)
    (hgs : ∀ q t, (q, t) ∈ T → HasDerivAt (fun v ↦ g (q, v)) (s (q, t)) t)
    (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (good : (Fin n → ℝ) → Prop)
    (hsep : ∀ x, good x → ∀ p q, (∀ i, (p, x i) ∈ S ∧ (q, x i) ∈ T) →
      ∃ i, d (p, x i) ≠ s (q, x i)) :
    ∀ᵐ x : Fin n → ℝ ∂volume, good x → ∀ p q,
      UniqueAE.Winner (AE3WeightedChart.domain S)
        (AE3WeightedChart.likelihood f (fun _ ↦ 0) w) x p →
      UniqueAE.Winner (AE3WeightedChart.domain T)
        (AE3WeightedChart.likelihood g (fun _ ↦ 0) w) x q →
      AE3WeightedChart.likelihood f (fun _ ↦ 0) w p x ≠
        AE3WeightedChart.likelihood g (fun _ ↦ 0) w q x := by
  let U := combined S T
  let F (z : (P ⊕ Q) × ℝ) := z.1.elim (fun p ↦ f (p, z.2)) (fun q ↦ g (q, z.2))
  let D (z : (P ⊕ Q) × ℝ) := z.1.elim (fun p ↦ d (p, z.2)) (fun q ↦ s (q, z.2))
  have hu : IsOpen U := ((isOpenMap_inl _ hS).union (isOpenMap_inr _ hT)).preimage
    Homeomorph.sumProdDistrib.continuous
  have hl (p : P) (t : ℝ) : (Sum.inl p, t) ∈ U ↔ (p, t) ∈ S := by
    change Sum.inl (p, t) ∈ (Sum.inl '' S ∪ Sum.inr '' T) ↔ _
    simp
  have hr (q : Q) (t : ℝ) : (Sum.inr q, t) ∈ U ↔ (q, t) ∈ T := by
    change Sum.inr (q, t) ∈ (Sum.inl '' S ∪ Sum.inr '' T) ↔ _
    simp
  have hder (p) (t : ℝ) (hp : (p, t) ∈ U) : HasDerivAt (fun v ↦ F (p, v)) (D (p, t)) t := by
    rcases p with p | q
    · exact hfd p t ((hl p t).1 hp)
    · exact hgs q t ((hr q t).1 hp)
  let _ : LocallyCompactSpace (P ⊕ Q) := sumLocallyCompact
  have hae := AE3WeightedChart.ae_winning_class (c := fun _ ↦ 0) hu
    (continuousOn_combined hS hT hf hg) (continuousOn_combined hS hT hd hs)
    continuousOn_const hder w hw Sum.isLeft good (by
      filter_upwards [] with x hx a b ha hb he
      rcases a with p | q <;> rcases b with p' | q'
      · rfl
      · obtain ⟨i, hi⟩ := hsep x hx p q' (fun i ↦ ⟨(hl p _).1 (ha.1 i), (hr q' _).1 (hb.1 i)⟩)
        exact (hi (he i)).elim
      · obtain ⟨i, hi⟩ := hsep x hx p' q (fun i ↦ ⟨(hl p' _).1 (hb.1 i), (hr q _).1 (ha.1 i)⟩)
        exact (hi (he i).symm).elim
      · rfl)
  filter_upwards [hae] with x hx hxgood p q hp hq he
  have hleft : UniqueAE.Winner (AE3WeightedChart.domain U)
      (AE3WeightedChart.likelihood F (fun _ ↦ 0) w) x (Sum.inl p) := by
    refine ⟨fun i ↦ (hl p _).2 (hp.1 i), ?_⟩
    rintro (p' | q') h
    · exact hp.2 p' (fun i ↦ (hl p' _).1 (h i))
    · exact (hq.2 q' (fun i ↦ (hr q' _).1 (h i))).trans_eq he.symm
  have hright : UniqueAE.Winner (AE3WeightedChart.domain U)
      (AE3WeightedChart.likelihood F (fun _ ↦ 0) w) x (Sum.inr q) := by
    refine ⟨fun i ↦ (hr q _).2 (hq.1 i), ?_⟩
    rintro (p' | q') h
    · exact (hp.2 p' (fun i ↦ (hl p' _).1 (h i))).trans_eq he
    · exact hq.2 q' (fun i ↦ (hr q' _).1 (h i))
  exact Bool.noConfusion (hx hxgood (Sum.inl p) (Sum.inr q) hleft hright)

end UnivariateML.AE8Heights

end
