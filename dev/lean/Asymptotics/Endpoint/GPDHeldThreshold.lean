module
public import Asymptotics.Endpoint.GPDJoint
public import UnivariateML.Family.LocScaleGPD
set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.Endpoint.GPDJoint

/-- The free-threshold model has no global finite-log maximizer on the
fitted shape domain: positive shape competitors alone suffice. -/
theorem freeThreshold_no_max {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    ¬ ∃ m σ ξ, σ ∈ UnivariateML.GPD.scaleDomain (fun i ↦ x i-m) ξ ∧ -1 ≤ ξ ∧
      ∀ q t κ, t ∈ UnivariateML.GPD.scaleDomain (fun i ↦ x i-q) κ → -1 ≤ κ →
        UnivariateML.GPD.logLik (fun i ↦ x i-q) t κ ≤
          UnivariateML.GPD.logLik (fun i ↦ x i-m) σ ξ := by
  rintro ⟨m,σ,ξ,hd,hξ,hm⟩
  classical
  obtain ⟨j,_,hj⟩ := Finset.exists_min_image Finset.univ x
    ⟨⟨0,hn⟩,Finset.mem_univ _⟩
  have hy (i : Fin n) : 0 ≤ x i-x j := sub_nonneg.mpr (hj i (Finset.mem_univ i))
  have hp := UnivariateML.LocScaleGPD.held_threshold_tie_path hn (fun i ↦ x i-x j) hy (j:=j) (sub_self _)
  obtain ⟨t,ht⟩ := (hp.2.eventually_gt_atTop (UnivariateML.GPD.logLik (fun i ↦ x i-m) σ ξ)).exists
  exact ht.not_ge (hm (x j) (Real.exp (-t)) (2*n) (hp.1 t) (by
    have hnR : (0:ℝ) ≤ n := by positivity
    linarith))

/-- With scale held, the translated product is bounded uniformly in shape
and threshold, including the uniform member. -/
theorem heldScale_likelihood_bound {n : ℕ} (x : Fin n → ℝ)
    {σ : ℝ} (hs : 0 < σ) (μ ξ : ℝ) :
    (∏ i, density (x i-μ) σ ξ) ≤ (σ⁻¹)^n := by
  simpa using Finset.prod_le_prod₀ (fun i (_ : i ∈ Finset.univ) ↦ density_nonneg (x i-μ) σ ξ)
    (fun i _ ↦ density_le_inv_scale (x := x i-μ) (ξ := ξ) hs)

/-- Moving the threshold to a sample minimum cannot decrease the product. -/
theorem threshold_min_dominates {n : ℕ} (x : Fin n → ℝ) {μ M σ ξ : ℝ}
    (hs : 0 < σ) (hξ : -1 ≤ ξ) (hm : μ ≤ M) (hM : ∀ i, M ≤ x i) :
    (∏ i, density (x i-μ) σ ξ) ≤ ∏ i, density (x i-M) σ ξ := by
  exact Finset.prod_le_prod₀ (fun i _ ↦ density_nonneg _ _ _)
    (fun i _ ↦ density_antitone_nonneg hs hξ (sub_nonneg.mpr (hM i)) (by linarith))

end Asymptotics.Endpoint.GPDJoint
end
