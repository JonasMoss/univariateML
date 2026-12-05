module

public import Asymptotics.Endpoint.GPDHeldThreshold

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.Endpoint.GPDJoint

/-- The all-free fitted model has infinite supremum at every nonempty
sample, independently of the true shape. In particular neither the
critical nor the Poisson endpoint MLE limit exists in this regime. -/
theorem freeThreshold_unbounded {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    ∀ L : ℝ, ∃ m σ ξ,
      σ ∈ UnivariateML.GPD.scaleDomain (fun i ↦ x i-m) ξ ∧
      -1 ≤ ξ ∧ L < UnivariateML.GPD.logLik (fun i ↦ x i-m) σ ξ := by
  intro L
  classical
  obtain ⟨j,_,hj⟩ := Finset.exists_min_image Finset.univ x
    ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  have hy (i : Fin n) : 0 ≤ x i-x j := sub_nonneg.mpr (hj i (Finset.mem_univ i))
  have hp := UnivariateML.LocScaleGPD.held_threshold_tie_path hn
    (fun i ↦ x i-x j) hy (j:=j) (sub_self _)
  obtain ⟨t,ht⟩ := (hp.2.eventually_gt_atTop L).exists
  refine ⟨x j, Real.exp (-t), 2*n, hp.1 t, ?_, ht⟩
  have hnR : (0:ℝ) ≤ n := by positivity
  linarith

end Asymptotics.Endpoint.GPDJoint
end
