module

public import Asymptotics.Families.GEVPositiveBound
public import Asymptotics.Families.FrechetBoundSelection
public import Asymptotics.Families.FrechetBoundLimit

set_option linter.style.header false

/-!
# Global uniqueness for GEV fits at positive true shape

A simultaneous gap excludes every competing nonpositive shape. All
remaining global optima come from the unique optimum on the corresponding
Fréchet plane. The plane can encode a fixed reported coordinate.

## Deviations

Uniqueness and existence hold with probability tending to one at a
fixed positive true shape through shape one. Observations are reflected
as in the positive GEV representation. Holds must agree with truth.
-/

public section

open Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.Frechet

open Asymptotics.GEVRegular

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : EuclideanSpace ℝ (Fin 3)} {d : ℕ}

local notation "F" => EuclideanSpace ℝ (Fin d)

/-- Transfer uniqueness through a chart covering the positive-shape competitors. -/
theorem gev_positive_unique_transfer (hp : p ∈ vectorDomain)
    (s : IIDSample P (law (physicalV p))) (A : F →L[ℝ] V) (ha : Isometry A)
    (g : F → V) (hg : Function.Injective g)
    (hplane : ∀ q ∈ vectorDomain, gevReport q ∈ range g ↔ q ∈ range (Held.chart A p 0))
    (hex : ∃ m, ExtendedMaximizes s (fun x z ↦ gevVectorLog x (g z))
      (g ⁻¹' gevVectorDomain) m) :
    Tendsto (fun n ↦ P {w | ¬ ∃! a, a ∈ g ⁻¹' gevVectorDomain ∧
      IsMaxOn (fun x ↦ ∑ i ∈ Finset.range n, gevVectorLog (s.obs i w) (g x))
        (g ⁻¹' gevVectorDomain) a}) atTop (𝓝 0) := by
  let f := Held.chart A p 0
  let D := g ⁻¹' gevVectorDomain
  let K := f ⁻¹' vectorDomain
  let L (n : ℕ) (w : Ω) (x : F) := ∑ i ∈ Finset.range n, gevVectorLog (s.obs i w) (g x)
  let R (n : ℕ) (w : Ω) (x : F) := ∑ i ∈ Finset.range n, VLogE (s.obs i w) (f x)
  obtain ⟨z, hz⟩ := (hplane p hp).mpr ⟨0, by simp [Held.chart]⟩
  have hzd : z ∈ D := by
    change g z ∈ gevVectorDomain
    rw [hz]
    exact gevReport_mem hp
  obtain ⟨G, hG, hpos⟩ := gev_positive_competitors hp s
  obtain ⟨m, hm⟩ := hex
  have ht : ∀ᶠ nw in Face.highProbability P, nw.2 ∈ G nw.1 := by
    rw [Face.highProbability_iff]
    exact hG
  have hm' : ∀ᶠ nw in Face.highProbability P, m.estimate nw.1 nw.2 ∈ D ∧
      IsMaxOn (L nw.1 nw.2) D (m.estimate nw.1 nw.2) := by
    rw [Face.highProbability_iff]
    exact hm
  have hu : ∀ᶠ nw in Face.highProbability P, ∃! a, a ∈ K ∧ IsMaxOn (R nw.1 nw.2) K a := by
    rw [Face.highProbability_iff]
    exact slice_unique hp s A ha 0
  apply (Face.highProbability_iff (P := P)
    (Q := fun nw ↦ ∃! a, a ∈ D ∧ IsMaxOn (L nw.1 nw.2) D a)).mp
  filter_upwards [ht, hm', hu] with nw hw hmw huniq
  obtain ⟨n, w⟩ := nw
  obtain ⟨a, _, hua⟩ := huniq
  have he (x : F) (hx : x ∈ D ∧ IsMaxOn (L n w) D x) : g x = gevReport (f a) := by
    have hxD : g x ∈ gevVectorDomain := hx.1
    have hξ := hpos n w hw (g x) hxD (by rw [← hz]; exact hx.2 hzd)
    have hmem := gevBack_mem hxD hξ
    have heq := gevReport_back hxD hξ
    obtain ⟨v, hv⟩ := (hplane _ hmem).mp (by rw [heq]; exact ⟨_, rfl⟩)
    change f v = _ at hv
    have hvK : f v ∈ vectorDomain := by rwa [hv]
    have hmax : IsMaxOn (R n w) K v := by
      intro y hy
      have hyK : f y ∈ vectorDomain := hy
      obtain ⟨q, hq⟩ := (hplane _ hyK).mpr ⟨y, rfl⟩
      have hqD : q ∈ D := by
        change g q ∈ gevVectorDomain
        rw [hq]
        exact gevReport_mem hyK
      have hcomp : L n w q ≤ L n w x := hx.2 hqD
      unfold L at hcomp
      rw [hq, ← heq, ← hv] at hcomp
      simp_rw [gevVectorLog_report hyK, gevVectorLog_report hvK] at hcomp
      exact hcomp
    have hva : v = a := hua v ⟨hvK, hmax⟩
    rw [← hva, hv, heq]
  exact ⟨m.estimate n w, hmw, fun x hx ↦ hg ((he x hx).trans (he _ hmw).symm)⟩

/-- Unique all-free optimum with probability tending to one. -/
theorem gev_positive_unique (hp : p ∈ vectorDomain) (s : IIDSample P (law (physicalV p))) :
    Tendsto (fun n ↦ P {w | ¬ ∃! a, a ∈ gevVectorDomain ∧
      IsMaxOn (fun x ↦ ∑ i ∈ Finset.range n, gevVectorLog (s.obs i w) x)
        gevVectorDomain a}) atTop (𝓝 0) := by
  refine gev_positive_unique_transfer hp s (ContinuousLinearMap.id ℝ V) isometry_id
    id Function.injective_id ?_ (gev_fit_exists hp s)
  intro q _
  exact ⟨fun _ ↦ ⟨q - p, by simp [Held.chart]⟩, fun _ ↦ ⟨_, rfl⟩⟩

/-- Unique optimum for any one reported coordinate held at truth. -/
theorem gev_positive_held_unique (hp : p ∈ vectorDomain) (s : IIDSample P (law (physicalV p)))
    (e : Fin 2 ↪ Fin 3) :
    let g := Held.chart (Held.includeCoordinates e) (gevReport p) (Held.freeTruth e (gevReport p))
    Tendsto (fun n ↦ P {w | ¬ ∃! a, a ∈ g ⁻¹' gevVectorDomain ∧
      IsMaxOn (fun x ↦ ∑ i ∈ Finset.range n, gevVectorLog (s.obs i w) (g x))
        (g ⁻¹' gevVectorDomain) a}) atTop (𝓝 0) := by
  intro g
  obtain ⟨A, ha, hr⟩ := exists_slice_basis e _ (gevJacobian_isUnit hp)
  refine gev_positive_unique_transfer hp s A ha g
    (Held.chart_isometry _ (Held.includeCoordinates_isometry e) _ _).injective ?_
    (gev_slice_fit_exists hp s _ (Held.includeCoordinates_isometry e) _)
  intro q hq
  rw [show range g = _ from Held.chart_range e (gevReport p),
    slice_basis_chart (gevJacobian_isUnit hp) hr]
  exact forall_congr' (fun i ↦ forall_congr' (fun _ ↦ gevReport_level_iff hp hq i))

end Asymptotics.Frechet

end
