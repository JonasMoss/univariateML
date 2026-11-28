module

public import UnivariateML.Family.RBEMG
public import UnivariateML.Family.LocScaleEMG

@[expose] public section

open Set Filter Topology
open UnivariateML.SkewLSEMG

namespace UnivariateML.J2EMG

/-- Atlas: emg, mu held, criterion and failure. Join the RMS and compatible
exponential comparison to both limit paths, with a separate zero-residual
collapse branch. -/
theorem held_location_joined {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (m : ℝ) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let L := fun p : ℝ × ℝ ↦ ∏ j, density p.1 m p.2 (x j)
    let N := normalTrace x m (Normal.sd x m)
    let E := if ∀ j, m ≤ x j then
      exponentialTrace x (Exponential.rate (fun j ↦ x j - m)) m else 0
    ((∀ j, x j = m) ∧ Tendsto (fun s : ℝ ↦ L (s⁻¹,s)) (𝓝[>] 0) atTop ∧
      ¬ ∃ p ∈ D, IsMaxOn L D p) ∨
    ((∃ j, x j ≠ m) ∧
      Tendsto (fun r : ℝ ↦ L (r,Normal.sd x m)) atTop (𝓝 N) ∧
      (∃ r > 0, Tendsto (fun s : ℝ ↦ L (r,s)) (𝓝[>] 0) (𝓝 E)) ∧
      ((∃ p ∈ D, IsMaxOn L D p) ↔ ∃ p ∈ D, max N E ≤ L p) ∧
      ((¬ ∃ p ∈ D, IsMaxOn L D p) ↔ (∀ p ∈ D, L p < max N E) ∧
        IsLUB (L '' D) (max N E))) := by
  intro D L N E
  by_cases hx : ∃ j, x j ≠ m
  · right
    have hs := ((Normal.heldMean hn hx (Normal.sd x m)).mpr rfl).1
    obtain ⟨r,hr,he⟩ := (LocScaleEMG.held_location_exponential_value hn x hx).1
    refine ⟨hx, (LocScaleEMG.held_location_scale_rate_ends hn x hs (μ := m)).2, ⟨r,hr,?_⟩,
      (LocScaleEMG.held_location_rms_criterion hn x m).trans (and_iff_right hx),
      LocScaleEMG.held_location_face_supremum hn x m hx⟩
    change exponentialTrace x r m = E at he
    rw [← he]
    exact (LocScaleEMG.held_rate_location_scale_ends hn x hr).1
  · left
    have heq : ∀ j, x j = m := fun j ↦ not_ne_iff.mp (fun h ↦ hx ⟨j,h⟩)
    have hlim : Tendsto (fun s : ℝ ↦ L (s⁻¹,s)) (𝓝[>] 0) atTop := by
      simpa only [L,heq] using (constant_sample_unbounded hn m)
    exact ⟨heq,hlim,(RBEMG.held_location_failure hn x m).mpr (Or.inl ⟨heq,hlim⟩)⟩

end UnivariateML.J2EMG

end
