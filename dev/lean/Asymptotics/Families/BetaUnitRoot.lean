module

public import Asymptotics.Families.GenBetaUnitConditional
public import Asymptotics.Families.GenBetaConditionalJointTransfer
public import Asymptotics.Families.NSBetaConditionalJointFit

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.BetaUnitRoot

theorem not_localMax_of_strictMono {f : ℝ → ℝ} {μ m : ℝ}
    (hmono : StrictMonoOn f (Iio m)) (hμ : μ < m) : ¬ IsLocalMax f μ := by
  intro hmax
  have hN : ∀ᶠ t in 𝓝 μ, t < m ∧ f t ≤ f μ :=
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

theorem genBeta_exponent_gt_one {n : ℕ} (hn : 0 < n)
    {p : GenBetaPowerLocal.V} (hp : p ∈ GenBetaPowerLocal.positiveDomain)
    (x : Fin n → ℝ) {μ m : ℝ} (hm : ∀ i, m ≤ x i) (hμ : μ < m)
    (hmax : IsLocalMax (fun t ↦ ∏ i, GenBetaMoving.density t p (x i)) μ) :
    1 < p 2 := by
  by_contra! ha
  exact not_localMax_of_strictMono (GenBetaEdge.likelihood_strictMono hn hp ha x hm) hμ hmax

theorem nsBeta_exponent_gt_one {n : ℕ} (hn : 0 < n) {a b U μ m : ℝ}
    (hb : 0 < b) (x : Fin n → ℝ) (hm : ∀ i, m ≤ x i) (hU : ∀ i, x i < U)
    (hμ : μ < m)
    (hmax : IsLocalMax (fun t ↦ ∏ i, NSBetaEdge.leftDensity a b U (x i) t) μ) :
    1 < a := by
  by_contra! ha
  exact not_localMax_of_strictMono (NSBetaEdge.leftLikelihood_strictMono hn ha hb x hm hU) hμ hmax

/-- At unit upper shape, the physical truth has an exact power/lower-shape
alias; both free coordinates cannot be identified in the deleted fit. -/
theorem genBeta_unit_alias {p : GenBetaPowerLocal.V}
    (hp : p ∈ GenBetaPowerLocal.positiveDomain) (hu : p 2 = 1)
    {a : ℝ} (ha : 0 < a) (hne : a ≠ p 0) :
    ∃ q ∈ GenBetaPowerLocal.positiveDomain, q ≠ p ∧ q 2 = 1 ∧
      GenBetaMoving.physicalLaw 0 q = GenBetaMoving.physicalLaw 0 p := by
  let q : GenBetaPowerLocal.V := WithLp.toLp 2 ![a, p 0 * p 1 / a, 1]
  have hq : q ∈ GenBetaPowerLocal.positiveDomain := by
    change 0 < a ∧ 0 < p 0 * p 1 / a ∧ 0 < (1:ℝ)
    exact ⟨ha, div_pos (mul_pos hp.1 hp.2.1) ha, zero_lt_one⟩
  refine ⟨q,hq,?_,rfl,?_⟩
  · intro he
    exact hne (congrArg (fun z : GenBetaPowerLocal.V ↦ z 0) he)
  · rw [GenBetaUnitConditional.unit_distanceLaw hq rfl, GenBetaUnitConditional.unit_distanceLaw hp hu]
    congr 1
    change a * (p 0 * p 1 / a) = p 0 * p 1
    field_simp

end Asymptotics.BetaUnitRoot
