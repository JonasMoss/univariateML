module

public import Asymptotics.Basic.Model
import Mathlib.Analysis.Normed.Lp.PiLp

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.LocalRootSupport

/-- A real log density cannot represent a competitor density on an event of
positive true probability on which that competitor density vanishes. This
is an obstruction even to an almost-everywhere, rather than pointwise, log
representation. -/
theorem no_finite_log {X : Type*} [MeasurableSpace X] {ν : Measure X}
    {f : X → ℝ} {A : Set X} (hA : ν A ≠ 0) (hz : ∀ x ∈ A, f x = 0) :
    ¬ ∃ L : X → ℝ, ∀ᵐ x ∂ν, Real.exp (L x) = f x := by
  rintro ⟨L,hL⟩
  apply hA
  have hh : ∀ᵐ x ∂ν, x ∉ A := by
    filter_upwards [hL] with x hx
    intro ha
    exact (Real.exp_pos (L x)).ne' (hx.trans (hz x ha))
  have he : {x | x ∉ A}ᶜ = A := by ext x; simp
  rw [← he]
  exact mem_ae_iff.mp hh

variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)

/-- Every neighbourhood in the free-coordinate topology contains a point
on the increasing side of any coordinate. -/
theorem exists_increasing {K : Set V} {p : V} (hp : p ∈ interior K) (i : Fin d) :
    ∃ q ∈ K, p i < q i := by
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (mem_interior_iff_mem_nhds.mp hp)
  let q := p + EuclideanSpace.single i (r/2)
  refine ⟨q,hsub ?_,?_⟩
  · rw [Metric.mem_ball,dist_eq_norm]
    change ‖p + EuclideanSpace.single i (r/2) - p‖ < r
    rw [add_sub_cancel_left,PiLp.norm_single,Real.norm_of_nonneg (by positivity)]
    linarith
  · change p i < p i + (EuclideanSpace.single i (r/2)) i
    simp
    linarith

theorem exists_decreasing {K : Set V} {p : V} (hp : p ∈ interior K) (i : Fin d) :
    ∃ q ∈ K, q i < p i := by
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (mem_interior_iff_mem_nhds.mp hp)
  let q := p + EuclideanSpace.single i (-(r/2))
  refine ⟨q,hsub ?_,?_⟩
  · rw [Metric.mem_ball,dist_eq_norm]
    change ‖p + EuclideanSpace.single i (-(r/2)) - p‖ < r
    rw [add_sub_cancel_left,PiLp.norm_single,Real.norm_eq_abs,abs_neg,abs_of_nonneg (by positivity)]
    linarith
  · change p i + (EuclideanSpace.single i (-(r/2))) i < p i
    simp
    linarith

/-- For an estimated lower endpoint, a fixed two-sided compact neighbourhood
of a continuous positive-support truth cannot provide finite log densities
on the whole neighbourhood. -/
theorem no_common_lower_log {ν : Measure ℝ} {K : Set V} {p : V}
    (hp : p ∈ interior K) (i : Fin d) {f : ℝ → V → ℝ}
    (hpos : ∀ t > p i, ν (Ioo (p i) t) ≠ 0)
    (hz : ∀ q ∈ K, ∀ x < q i, f x q = 0) :
    ¬ ∃ L : ℝ → V → ℝ, ∀ q ∈ K, ∀ᵐ x ∂ν, Real.exp (L x q) = f x q := by
  rintro ⟨L,hL⟩
  obtain ⟨q,hq,hqp⟩ := exists_increasing hp i
  exact no_finite_log (hpos _ hqp) (fun x hx ↦ hz q hq x hx.2) ⟨fun x ↦ L x q,hL q hq⟩

/-- The same obstruction for an estimated upper endpoint. -/
theorem no_common_upper_log {ν : Measure ℝ} {K : Set V} {p : V}
    (hp : p ∈ interior K) (i : Fin d) {f : ℝ → V → ℝ}
    (hpos : ∀ t < p i, ν (Ioo t (p i)) ≠ 0)
    (hz : ∀ q ∈ K, ∀ x > q i, f x q = 0) :
    ¬ ∃ L : ℝ → V → ℝ, ∀ q ∈ K, ∀ᵐ x ∂ν, Real.exp (L x q) = f x q := by
  rintro ⟨L,hL⟩
  obtain ⟨q,hq,hqp⟩ := exists_decreasing hp i
  exact no_finite_log (hpos _ hqp) (fun x hx ↦ hz q hq x hx.1) ⟨fun x ↦ L x q,hL q hq⟩

end Asymptotics.LocalRootSupport
end
