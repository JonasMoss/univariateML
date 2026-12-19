module

public import Mathlib.Analysis.Convex.Slope
public import Mathlib.Topology.Instances.Real.Lemmas

set_option linter.style.header false

/-! # Pointwise recovery of concave log densities

If every open interval eventually contains a point of agreement to any fixed
tolerance, concavity controls the value at every fixed point. Two witnesses
bracket the point and a third controls the upper bound by a secant.

## Deviations

This deterministic result assumes a continuous real-valued target on the
whole line. The candidate supports may vary and need only be convex.
-/

@[expose] public section
open Set Filter Topology
namespace Asymptotics.LogConcaveFit

theorem pointwise {f : ℝ → ℝ} (hf : Continuous f) {g : ℕ → ℝ → ℝ} {D : ℕ → Set ℝ}
    (hc : ∀ n, ConcaveOn ℝ (D n) (g n))
    (h : ∀ a b : ℝ, a < b → ∀ ε : ℝ, 0 < ε → ∀ᶠ n in atTop,
      ∃ z ∈ Ioo a b, z ∈ D n ∧ |g n z - f z| < ε) (y : ℝ) :
    (∀ᶠ n in atTop, y ∈ D n) ∧ Tendsto (fun n => g n y) atTop (𝓝 (f y)) := by
  suffices hε : ∀ ε : ℝ, 0 < ε → ∀ᶠ n in atTop, y ∈ D n ∧ dist (g n y) (f y) < ε from
    ⟨(hε 1 one_pos).mono fun _ hn ↦ hn.1,
      Metric.tendsto_nhds.mpr fun ε he ↦ (hε ε he).mono fun _ hn ↦ hn.2⟩
  intro ε he
  have he8 : 0 < ε/8 := by linarith
  obtain ⟨δ, hd, hδ⟩ := Metric.continuousAt_iff.mp (hf.continuousAt (x := y)) (ε/8) he8
  filter_upwards [h (y-δ) y (by linarith) _ he8, h y (y+δ/4) (by linarith) _ he8,
    h (y+δ/2) (y+δ) (by linarith) _ he8] with n hl hr hs
  obtain ⟨l, ⟨hll, hly⟩, hlD, hl⟩ := hl
  obtain ⟨r, ⟨hyr, hrr⟩, hrD, hr⟩ := hr
  obtain ⟨s, ⟨hsl, hss⟩, hsD, hs⟩ := hs
  have hy : y ∈ segment ℝ l r := by
    rw [segment_eq_Icc (hly.trans hyr).le]
    exact ⟨hly.le, hyr.le⟩
  have hyD := (hc n).1.segment_subset hlD hrD hy
  have near (z : ℝ) (hz : |g n z - f z| < ε/8) (hz' : |z-y| < δ) :
      f y - ε/4 < g n z ∧ g n z < f y + ε/4 := by
    have hzy := hδ (show dist z y < δ by rwa [Real.dist_eq])
    rw [Real.dist_eq, abs_lt] at hzy
    rw [abs_lt] at hz
    constructor <;> linarith
  have hl' := near l hl (by rw [abs_lt]; constructor <;> linarith)
  have hr' := near r hr (by rw [abs_lt]; constructor <;> linarith)
  have hs' := near s hs (by rw [abs_lt]; constructor <;> linarith)
  refine ⟨hyD, ?_⟩
  rw [Real.dist_eq, abs_lt]
  constructor
  · have hlo := (lt_min hl'.1 hr'.1).trans_le ((hc n).ge_on_segment hlD hrD hy)
    linarith
  · have hrs : r < s := by linarith
    have hsec := (div_le_div_iff₀ (sub_pos.mpr hrs) (sub_pos.mpr hyr)).mp
      ((hc n).slope_anti_adjacent hyD hsD hyr hrs)
    have h1 := mul_lt_mul_of_pos_right (show -(ε/2) < g n s - g n r by linarith)
      (sub_pos.mpr hyr)
    have h2 := mul_le_mul_of_nonpos_left (show r-y ≤ s-r by linarith)
      (show -(ε/2) ≤ 0 by linarith)
    have h3 := lt_of_mul_lt_mul_right (h2.trans_lt (h1.trans_le hsec)) (sub_pos.mpr hrs).le
    linarith

end Asymptotics.LogConcaveFit
