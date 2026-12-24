module

public import Asymptotics.Confine.Basic

set_option linter.style.header false

/-! # Compact confinement under restriction and reparametrization

## Deviations

The comparison concerns empirical gaps on a common probability space.
It applies to all competitive fits and makes no attainment assumption.
-/

public section
open Set MeasureTheory
namespace Asymptotics

variable {Ω Θ Φ : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {C : ℕ → Ω → Θ → ℝ} {B : ℕ → Ω → Φ → ℝ} {D : Set Θ} {E : Set Φ}

/-- Preserve the same events and the same margin under one-sided gap comparison. -/
theorem Excludes.pullback {S : Set Φ} {δ : ℝ} (h : Excludes P B S δ)
    (f : Θ → Φ) (hf : MapsTo f D S) (hle : ∀ n w q, q ∈ D → B n w (f q) ≤ C n w q) :
    Excludes P C D δ := by
  obtain ⟨G,hG,hb⟩ := h
  exact ⟨G,hG,fun n w hw q hq ↦ (hb n w hw _ (hf hq)).trans_le (hle n w q hq)⟩

variable [TopologicalSpace Θ] [TopologicalSpace Φ]

/-- The child need only cover the relevant preimage by a compact set inside
its own domain. The parent may have competitors outside the child's image. -/
theorem compact_confinement_pullback (f : Θ → Φ) (hf : MapsTo f D E)
    (hcover : ∀ K, IsCompact K → K ⊆ E → ∃ A, IsCompact A ∧ A ⊆ D ∧ D ∩ f ⁻¹' K ⊆ A)
    (hle : ∀ n w q, q ∈ D → B n w (f q) ≤ C n w q)
    (h : ∃ K, IsCompact K ∧ K ⊆ E ∧ ∃ δ > 0, Excludes P B (E \ K) δ) :
    ∃ A, IsCompact A ∧ A ⊆ D ∧ ∃ δ > 0, Excludes P C (D \ A) δ := by
  obtain ⟨K,hK,hE,d,hd,hb⟩ := h
  obtain ⟨A,hA,hD,ha⟩ := hcover K hK hE
  exact ⟨A,hA,hD,d,hd,hb.pullback f (fun _ hq ↦ ⟨hf hq.1,fun hx ↦ hq.2 (ha ⟨hq.1,hx⟩)⟩)
    (fun n w q hq ↦ hle n w q hq.1)⟩

/-- A continuous left inverse on the fitted domains supplies the compact cover. -/
theorem compact_confinement_of_leftInvOn (f : Θ → Φ) (g : Φ → Θ) (hf : MapsTo f D E)
    (hg : MapsTo g E D) (hc : ContinuousOn g E) (hi : LeftInvOn g f D)
    (hle : ∀ n w q, q ∈ D → B n w (f q) ≤ C n w q)
    (h : ∃ K, IsCompact K ∧ K ⊆ E ∧ ∃ δ > 0, Excludes P B (E \ K) δ) :
    ∃ A, IsCompact A ∧ A ⊆ D ∧ ∃ δ > 0, Excludes P C (D \ A) δ := by
  refine compact_confinement_pullback f hf ?_ hle h
  exact fun K hK hE ↦ ⟨g '' K,hK.image_of_continuousOn (hc.mono hE),
    (hg.mono_left hE).image_subset,fun q hq ↦ ⟨f q,hq.2,hi hq.1⟩⟩

/-- Only the fiber over the truth needs identification for compact separation. -/
theorem compact_separation_pullback {A : Set Θ} {p : Θ} (f : Θ → Φ)
    (hA : IsCompact A) (hc : ContinuousOn f A) (hf : MapsTo f A E)
    (hne : p ∉ A) (hi : ∀ q ∈ A, f q = f p → q = p)
    (hle : ∀ n w q, q ∈ A → B n w (f q) ≤ C n w q)
    (h : ∀ {K}, IsCompact K → K ⊆ E → f p ∉ K → ∃ δ > 0, Excludes P B K δ) :
    ∃ δ > 0, Excludes P C A δ := by
  have hn : f p ∉ f '' A := by
    rintro ⟨q,hq,he⟩
    exact hne (hi q hq he ▸ hq)
  obtain ⟨d,hd,hb⟩ := h (hA.image_of_continuousOn hc) hf.image_subset hn
  exact ⟨d,hd,hb.pullback f (mapsTo_image _ _) hle⟩

/-- A continuous report turns compact separation into the annular gap
used by both unrestricted and held consistency theorems. -/
theorem excludes_away_of_compact {F : Type*} [PseudoMetricSpace F] {K : Set Θ} {p : Θ}
    (hK : IsCompact K) {r : Θ → F} (hr : Continuous r)
    (h : ∀ {A}, IsCompact A → A ⊆ K → p ∉ A → ∃ δ > 0, Excludes P C A δ)
    (ε : ℝ) (hε : 0 < ε) :
    ∃ δ > 0, Excludes P C (K ∩ {q | ε ≤ dist (r q) (r p)}) δ :=
  h (hK.inter_right (isClosed_le continuous_const (hr.dist continuous_const)))
    inter_subset_left (fun hp ↦ hε.not_ge (by simpa using hp.2))

end Asymptotics
end
