module

public import UnivariateML.Family.FellerParetoChartCover
public import UnivariateML.Generic.ComplexifyPair
public import UnivariateML.Generic.InteriorCover
public import UnivariateML.Generic.RealSections
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Finitely many stationary components for Feller–Pareto with held threshold

The local covers use the same planar theorem at ordinary points and at
the three singular charts. No height cutoff or simplicity condition is used.

## Deviations

The two analytic facts about the reciprocal digamma gap are explicit
arguments here. The separate Stirling build supplies both proofs and
exports the criterion without those arguments.
-/

@[expose] public section

namespace UnivariateML.FellerParetoChart
open Filter Topology Metric Set GB4FellerPareto FellerParetoComponents

theorem RealGerm.covered {r : ℕ} {c : ℝ} {f : Point → ℝ} (hr : 0 < r)
    (h : RealGerm r c f) :
    ∀ᶠ R : ℝ in 𝓝[>] 0, ∀ᶠ ε : ℝ in 𝓝[>] 0,
      PlanarCover.Covered {z : Point | z.1 ∈ Ioo 0 ε ∧ z.2 ∈ ball c R ∧ f z = 0} := by
  obtain ⟨H, hH, hh⟩ := h
  exact PlanarCover.sector hr hH hh

theorem interior_pieces {n : ℕ} (y : Fin n → ℝ) (hn : 0 < n) (hy : ∃ i j, y i ≠ y j)
    {z : Point} (hz : z ∈ zeros y) :
    ∃ W ∈ 𝓝 z, ComponentCover.pieces (zeros y) id W := by
  refine PlanarCover.interior (analytic_F y hn hy hz.1 hz.2.1) ?_ ?_
  · filter_upwards [prod_mem_nhds (Ioi_mem_nhds hz.1) (Ioo_mem_nhds hz.2.1.1 hz.2.1.2)]
      with p hp
    exact ⟨fun h ↦ h.2.2, fun h ↦ ⟨hp.1, hp.2, h⟩⟩
  · intro g hg
    exact RealGerm.covered one_pos (RealGerm.analytic ComplexifyPair.extend one_pos hg)

/-- Finite component bound for every nonconstant positive-excess sample. -/
theorem finite_of_stirling (he : DigammaExpansion.EvenBound)
    (hd : ∀ s : ℂ, s⁻¹ ∈ Complex.slitPlane → DifferentiableAt ℂ DigammaExpansion.U s)
    {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ} {threshold : ℝ}
    (hx : ∀ i, threshold < x i) (hneq : ∃ i j, x i ≠ x j) :
    (connectedComponentIn (stationary x threshold) '' stationary x threshold).Finite := by
  apply finite_of_zeros hn hx hneq
  intro y Y z _ hz
  have hy : ∃ i j, y i ≠ y j := nonconstant_logExcess hx hneq
  rcases hz with h | ⟨ha, hm | hm⟩ | ⟨ha, hm, _⟩
  · exact interior_pieces y hn hy h
  · rw [show z = (z.1, 0) from Prod.ext rfl hm]
    exact left_pieces RealGerm.covered y ha (left_germ ComplexifyPair.extend he hd y hn hy ha)
  · rw [show z = (z.1, 1) from Prod.ext rfl hm]
    exact right_pieces RealGerm.covered y ha (right_germ ComplexifyPair.extend he hd y hn hy ha)
  · rw [show z = (0, 1 / 2) from Prod.ext ha hm]
    exact normal_pieces RealGerm.covered y (normal_germ ComplexifyPair.extend he hd y hn hy)

end UnivariateML.FellerParetoChart
