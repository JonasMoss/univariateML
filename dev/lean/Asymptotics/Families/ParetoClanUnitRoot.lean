module

public import Asymptotics.Families.ParetoClanConditionalUnitMLE

set_option linter.style.header false
@[expose] public section
open Set Filter Topology
namespace Asymptotics.ParetoClanUnitRoot

/-- A positive-likelihood local maximizer must have strictly superunit
edge exponent. This is a necessary condition even if nuisance coordinates
are free: fixing the nuisance at a joint local maximizer preserves local
maximality along the threshold line. -/
theorem exponent_gt_one {n : ℕ} (hn : 0 < n) {s γ p q μ m : ℝ}
    (hs : 0 < s) (hγ : 0 < γ) (hp : 0 < p) (hq : 0 < q)
    (x : Fin n → ℝ) (hm : ∀ i, m ≤ x i) (hμ : μ < m)
    (hmax : IsLocalMax (fun t ↦ ∏ i, ParetoClanMoving.density t s γ p q (x i)) μ) :
    1 < p * γ := by
  by_contra! ha
  have hmono := ParetoClanEdge.likelihood_strictMono hn hs hγ hp hq ha x hm
  have hN : ∀ᶠ t in 𝓝 μ, t < m ∧
      (∏ i, ParetoClanMoving.density t s γ p q (x i)) ≤
      ∏ i, ParetoClanMoving.density μ s γ p q (x i) :=
    (show ∀ᶠ t in 𝓝 μ, t < m from Iio_mem_nhds hμ).and hmax
  obtain ⟨ε,hε,hball⟩ := Metric.mem_nhds_iff.mp hN
  let t := μ + ε / 2
  have ht : t ∈ Metric.ball μ ε := by
    rw [Metric.mem_ball, Real.dist_eq]
    dsimp [t]
    rw [show μ + ε / 2 - μ = ε / 2 by ring, abs_of_pos (by positivity)]
    linarith
  obtain ⟨htm,hle⟩ := hball ht
  exact (not_lt_of_ge hle) (hmono hμ htm (by dsimp [t]; linarith))

end Asymptotics.ParetoClanUnitRoot
