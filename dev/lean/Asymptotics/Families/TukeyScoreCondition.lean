module

public import Asymptotics.Families.TukeySeamInformation
import Mathlib.Analysis.Calculus.LocalExtr.Basic

set_option linter.style.header false

/-! # Variational score condition for the Tukey lambda likelihood

For any convex fitting set the total score at a maximum has nonpositive
inner product with every feasible displacement. This includes held
coordinates and a binding lower shape constraint.

## Deviations

The fitted shape must be strictly below one, and every observation must
belong to the open support at the fitted parameter. The condition is
necessary and does not assert that a stationary fit is a maximum.
-/

public section

open Real Set Filter Topology
open scoped InnerProductSpace

namespace Asymptotics.TukeyLambdaRegular.Seam

theorem score_condition {n : ℕ} (x : Fin n → ℝ) {D : Set V} (hc : Convex ℝ D)
    {q : V} (hq : q ∈ D) (hs : 0 < q 1) (hl : q 2 < 1)
    (hx : ∀ i, ∃ u ∈ Ioo (0 : ℝ) 1, physical q u = x i)
    (hm : IsMaxOn (fun z ↦ ∑ i, logE (x i) z) D q) :
    ∀ z ∈ D, ⟪∑ i, gradient q (x i), z - q⟫_ℝ ≤ 0 := by
  let L := fun z ↦ ∑ i, log (density (x i) z)
  have hd : HasFDerivAt L (innerSL ℝ (∑ i, gradient q (x i))) q := by
    rw [map_sum]
    apply HasFDerivAt.fun_sum (A := fun i z ↦ log (density (x i) z))
    intro i _
    obtain ⟨u, hu, he⟩ := hx i
    rw [← he]
    exact log_fderiv_physical hs hl hu
  have hp : ∀ᶠ z in 𝓝 q, ∀ i, 0 < density (x i) z := by
    refine eventually_all.mpr fun i ↦ ?_
    obtain ⟨u, hu, he⟩ := hx i
    rw [← he]
    have ht : Tendsto (fun z ↦ (z, physical q u)) (𝓝 q) (𝓝 (q, physical q u)) :=
      tendsto_id.prodMk_nhds tendsto_const_nhds
    exact (ht.eventually (eventually_log_eq hs hl hu)).mono fun _ h ↦ h.1
  have he : ∀ᶠ z in 𝓝 q, (∑ i, logE (x i) z) = (L z : EReal) := by
    filter_upwards [hp] with z hz
    refine (Finset.sum_congr rfl (fun i _ ↦ ?_)).trans
      (map_sum Real.toERealAddHom (fun i ↦ log (density (x i) z)) Finset.univ).symm
    exact ite_eq_right (hz i).ne'
  have hloc : IsLocalMaxOn L D q := by
    filter_upwards [mem_nhdsWithin_of_mem_nhds he, self_mem_nhdsWithin] with z hz hzD
    have h : (∑ i, logE (x i) z) ≤ ∑ i, logE (x i) q := hm hzD
    rwa [hz, he.self_of_nhds, EReal.coe_le_coe_iff] at h
  intro z hz
  exact hloc.hasFDerivWithinAt_nonpos hd.hasFDerivWithinAt
    (sub_mem_posTangentConeAt_of_segment_subset (hc.segment_subset hq hz))

end Asymptotics.TukeyLambdaRegular.Seam
end
