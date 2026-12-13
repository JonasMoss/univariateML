module

public import UnivariateML.Family.MC3FellerPareto
public import UnivariateML.Generic.AnalyticCriticalValues
public import UnivariateML.Generic.ComponentCover

set_option linter.style.header false

/-!
# Feller–Pareto stationary component heights with held threshold

## Deviations

This proves constancy on every component, including at and below the
greatest escaping height, and gives the component comparison criterion.
The stationary heights form an at most countable set. Finiteness of the
set of components is still open in Lean. The final reduction requires a
power bound and local covers in the two-coordinate chart.
-/

@[expose] public section

namespace UnivariateML.FellerParetoComponents

open Set GB4Failure GB4FellerPareto AnalyticCriticalValues

variable {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (threshold : ℝ)
  (hx : ∀ i, threshold < x i)

noncomputable def stationary : Set Param :=
  {z ∈ Domain | fderiv ℝ (physicalObjective x threshold) z = 0}

include hn hx

private theorem analytic_stationary :
    stationary x threshold ⊆ critical (physicalObjective x threshold) := by
  intro z hz
  refine ⟨?_,hz.2⟩
  rw [show physicalObjective x threshold = fun w ↦
    objective (logExcess x threshold) w - jacobian x threshold from funext (physical_chart hx)]
  exact (MC3FellerPareto.objective_analytic hn _ hz.1).sub analyticAt_const

/-- All stationary heights, without a lower cutoff, form an at most countable set. -/
theorem countable_heights :
    (physicalObjective x threshold '' stationary x threshold).Countable :=
  (AnalyticCriticalValues.countable _).mono (image_mono (analytic_stationary hn x threshold hx))

/-- Even singular components carry just one value of the physical objective. -/
theorem component_height {z : Param} (hz : z ∈ stationary x threshold) :
    physicalObjective x threshold '' connectedComponentIn (stationary x threshold) z =
      {physicalObjective x threshold z} := by
  refine Set.eq_singleton_iff_unique_mem.mpr ⟨mem_image_of_mem _ (mem_connectedComponentIn hz),?_⟩
  rintro _ ⟨w,hw,rfl⟩
  exact AnalyticCriticalValues.constant isPreconnected_connectedComponentIn
    ((connectedComponentIn_subset _ _).trans (analytic_stationary hn x threshold hx))
    hw (mem_connectedComponentIn hz)

/-- A component tied at the greatest escaping height suffices for attainment. -/
theorem min_component_criterion :
    let F := physicalObjective x threshold
    let S := stationary x threshold
    ((∀ i, x i = x ⟨0, hn⟩) → ∀ c, ∃ z ∈ Domain, c < F z) ∧
    ((∃ i j, x i ≠ x j) → ∃ B, GB4Criterion.GreatestFaceHeight
      (logExcess x threshold) (B + jacobian x threshold) ∧
      ((∃ z ∈ Domain, IsMaxOn F Domain z) ↔
        ∃ z ∈ S, ∃ v ≥ B, F '' connectedComponentIn S z = {v})) := by
  intro F S
  obtain ⟨hc,h⟩ := min_criterion hn x threshold hx
  refine ⟨hc,fun hn' ↦ ?_⟩
  obtain ⟨B,hB,hiff⟩ := h hn'
  refine ⟨B,hB,hiff.trans ⟨?_,?_⟩⟩
  · rintro ⟨z,hz,hs,hv⟩
    exact ⟨z,⟨hz,hs⟩,_,hv,component_height hn x threshold hx ⟨hz,hs⟩⟩
  · rintro ⟨z,hz,v,hv,he⟩
    have hmem : F z ∈ F '' connectedComponentIn S z :=
      mem_image_of_mem _ (mem_connectedComponentIn hz)
    rw [he,mem_singleton_iff] at hmem
    exact ⟨z,hz.1,hz.2,hv.trans hmem.ge⟩

omit hn hx

/-- Power and the lower beta shape as a fraction of total shape. -/
noncomputable def coordinates (z : Param) : ℝ × ℝ :=
  (z.2.1, z.2.2.1 / (z.2.2.1 + z.2.2.2))

open scoped Topology

/-- It suffices to bound the power and give finitely many connected
pieces locally over each point of the closed rectangle, edges included.
The finite parameters themselves need not lie in a compact set. -/
theorem finite_of_local_pieces (A : ℝ)
    (ha : ∀ z ∈ stationary x threshold, z.2.1 ≤ A)
    (hl : let K := Icc (0 : ℝ) A ×ˢ Icc (0 : ℝ) 1
          ∀ y ∈ K, ∃ U ∈ 𝓝[K] y, ComponentCover.pieces (stationary x threshold) coordinates U) :
    (connectedComponentIn (stationary x threshold) '' stationary x threshold).Finite := by
  apply ComponentCover.finite_components (isCompact_Icc.prod isCompact_Icc) _ hl
  intro z hz
  have hp : 0 < z.2.2.1 := hz.1.2.2.1
  have hq : 0 < z.2.2.2 := hz.1.2.2.2
  exact ⟨⟨le_of_lt hz.1.2.1,ha z hz⟩,div_nonneg hp.le (add_pos hp hq).le,
    (div_le_one (add_pos hp hq)).mpr (le_add_of_nonneg_right hq.le)⟩

end UnivariateML.FellerParetoComponents
