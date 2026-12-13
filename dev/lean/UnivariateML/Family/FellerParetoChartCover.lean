module

public import UnivariateML.Family.FellerParetoChartGerm
public import UnivariateML.Generic.PlanarCover
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Local covers at the singular Feller–Pareto charts

A sufficiently small rectangle with one open side on the singular edge
maps into the physical strip. On each edge the inverse coordinates send
all zeros in a neighborhood back into the rectangle.

## Deviations

The argument takes the finite cover theorem for real sector germs
as an input. Only the coordinate changes and the restriction to the
open strip are used here.
-/

@[expose] public section

namespace UnivariateML.FellerParetoChart

open Set Filter Topology Metric PlanarCover

variable (hcov : ∀ {r : ℕ} {c : ℝ} {f : Point → ℝ}, 0 < r → RealGerm r c f →
    ∀ᶠ R : ℝ in 𝓝[>] 0, ∀ᶠ ε : ℝ in 𝓝[>] 0,
      Covered {z : Point | z.1 ∈ Ioo 0 ε ∧ z.2 ∈ ball c R ∧ f z = 0})

include hcov

private lemma small_box {r : ℕ} {c : ℝ} {f : Point → ℝ} (hr : 0 < r) (hc : 0 < c)
    (h : RealGerm r c f) :
    ∃ R ε : ℝ, 0 < R ∧ R < c ∧ 0 < ε ∧ ε < 1 ∧
      Covered {z : Point | z.1 ∈ Ioo 0 ε ∧ z.2 ∈ ball c R ∧ f z = 0} := by
  have hc' : ∀ᶠ R : ℝ in 𝓝[>] 0, R < c := (gt_mem_nhds hc).filter_mono nhdsWithin_le_nhds
  have he : ∀ᶠ ε : ℝ in 𝓝[>] 0, ε < 1 := (gt_mem_nhds one_pos).filter_mono nhdsWithin_le_nhds
  have hp : ∀ᶠ x : ℝ in 𝓝[>] 0, 0 < x := self_mem_nhdsWithin
  obtain ⟨R, hR, hRc, h'⟩ := (hp.and (hc'.and (hcov hr h))).exists
  obtain ⟨ε, hε, hε', h''⟩ := (hp.and (he.and h')).exists
  exact ⟨R, ε, hR, hRc, hε, hε', h''⟩

variable {n : ℕ} (y : Fin n → ℝ) {a : ℝ}

/-- Use (m,a) at the left edge. -/
theorem left_pieces (ha : 0 < a) (h : RealGerm 1 a (fun z ↦ F y (z.2, z.1))) :
    ∃ W ∈ 𝓝 ((a, 0) : Point), ComponentCover.pieces (zeros y) id W := by
  obtain ⟨R, ε, hR, hRa, hε, hε', hs⟩ := small_box hcov one_pos ha h
  refine ⟨ball a R ×ˢ Iio ε, prod_mem_nhds (ball_mem_nhds _ hR) (Iio_mem_nhds hε),
    (hs.image continuous_swap).pieces ?_ ?_⟩
  · rintro _ ⟨⟨m, b⟩, ⟨⟨hm, hm'⟩, hb, hf⟩, rfl⟩
    have hb' : b ∈ Ioo (a - R) (a + R) := Real.ball_eq_Ioo a R ▸ hb
    exact ⟨(sub_pos.mpr hRa).trans hb'.1, ⟨hm, hm'.trans hε'⟩, hf⟩
  · rintro ⟨b, m⟩ ⟨⟨_, ⟨hm, _⟩, hf⟩, hb, hm'⟩
    exact ⟨(m, b), ⟨⟨hm, hm'⟩, hb, hf⟩, rfl⟩

/-- Use (1-m,a) at the right edge. -/
theorem right_pieces (ha : 0 < a) (h : RealGerm 1 a (fun z ↦ F y (z.2, 1 - z.1))) :
    ∃ W ∈ 𝓝 ((a, 1) : Point), ComponentCover.pieces (zeros y) id W := by
  obtain ⟨R, ε, hR, hRa, hε, hε', hs⟩ := small_box hcov one_pos ha h
  have hc : Continuous (fun z : Point ↦ (z.2, 1 - z.1)) := by fun_prop
  refine ⟨ball a R ×ˢ Ioi (1 - ε), prod_mem_nhds (ball_mem_nhds _ hR)
    (Ioi_mem_nhds (sub_lt_self _ hε)), (hs.image hc).pieces ?_ ?_⟩
  · rintro _ ⟨⟨m, b⟩, ⟨⟨hm, hm'⟩, hb, hf⟩, rfl⟩
    have hb' : b ∈ Ioo (a - R) (a + R) := Real.ball_eq_Ioo a R ▸ hb
    exact ⟨(sub_pos.mpr hRa).trans hb'.1, ⟨sub_pos.mpr (hm'.trans hε'), sub_lt_self _ hm⟩, hf⟩
  · rintro ⟨b, m⟩ ⟨⟨_, ⟨_, hm⟩, hf⟩, hb, hm'⟩
    refine ⟨(1 - m, b), ⟨⟨sub_pos.mpr hm, sub_lt_comm.mp hm'⟩, hb, ?_⟩, ?_⟩
    · simpa using hf
    · simp

/-- Use (a,m) at the central zero-power limit. -/
theorem normal_pieces (h : RealGerm 2 (1 / 2) (F y)) :
    ∃ W ∈ 𝓝 ((0, 1 / 2) : Point), ComponentCover.pieces (zeros y) id W := by
  obtain ⟨R, ε, hR, hRc, hε, _, hs⟩ := small_box hcov (by decide) (by norm_num) h
  refine ⟨Iio ε ×ˢ ball (1 / 2) R, prod_mem_nhds (Iio_mem_nhds hε) (ball_mem_nhds _ hR),
    hs.pieces ?_ ?_⟩
  · rintro ⟨b, m⟩ ⟨⟨hb, _⟩, hm, hf⟩
    have hm' : m ∈ Ioo (1 / 2 - R) (1 / 2 + R) := Real.ball_eq_Ioo _ R ▸ hm
    exact ⟨hb, ⟨(sub_pos.mpr hRc).trans hm'.1, hm'.2.trans (by linarith)⟩, hf⟩
  · rintro _ ⟨⟨hb, _, hf⟩, hb', hm⟩
    exact ⟨⟨hb, hb'⟩, hm, hf⟩

end UnivariateML.FellerParetoChart
