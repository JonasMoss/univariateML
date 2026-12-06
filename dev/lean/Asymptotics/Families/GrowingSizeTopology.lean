module

public import Asymptotics.Families.DiscreteGrowingSizeFace
public import Mathlib.Topology.Order.IntermediateValue
public import Mathlib.Topology.Connected.Basic
public import Mathlib.Analysis.Convex.Topology
public import Mathlib.Analysis.Normed.Module.Basic
import all Asymptotics.Families.DiscreteGrowingSizeFace

set_option linter.style.header false

/-! # Topological obstruction at the two growing-size lattice faces

This is stronger than nonconvexity in the original coordinate. No
connected neighborhood of the face can contain a positive inverse
size while preserving a continuous inverse-size coordinate.
-/
@[expose] public section

open Set Topology

namespace Asymptotics.DiscreteGrowingSizeFace

theorem missing_between_zero {t : ℝ} (ht : 0<t) :
    ∃ x∈Ioo 0 t, x∉inverseSize := by
  obtain ⟨n,hn⟩ := exists_nat_gt (max 1 t⁻¹)
  have hn0 : (0:ℝ)<n := by linarith [(le_max_left (1:ℝ) t⁻¹).trans_lt hn]
  have hnt : (n:ℝ)⁻¹<t := (inv_lt_comm₀ hn0 ht).mpr ((le_max_right _ _).trans_lt hn)
  let a : ℝ := (n:ℝ)⁻¹
  let b : ℝ := ((n+1:ℕ):ℝ)⁻¹
  have ha : 0<a := inv_pos.mpr hn0
  have hb : 0<b := by dsimp [b]; positivity
  have hba : b<a := by
    dsimp [a,b]
    apply inv_strictAnti₀ hn0
    push_cast
    linarith
  refine ⟨(a+b)/2,⟨by linarith,by change a<t at hnt; linarith⟩,?_⟩
  intro h
  have hl : b<(a+b)/2 := by linarith
  have hu : (a+b)/2<a := by linarith
  rcases h with he|⟨j,hj,he⟩
  · linarith
  · have hj0 : (0:ℝ)<j := by exact_mod_cast hj
    rcases le_or_gt j n with hjn|hjn
    · have hc : (j:ℝ)≤n := by exact_mod_cast hjn
      have h := inv_anti₀ hj0 hc
      dsimp [a] at hu
      rw [he] at hu
      linarith
    · have hc : ((n+1:ℕ):ℝ)≤j := by exact_mod_cast (show n+1≤j by omega)
      have h := inv_anti₀ (show (0:ℝ)<((n+1:ℕ):ℝ) by positivity) hc
      dsimp [b] at hl
      rw [he] at hl
      linarith

theorem connected_obstruction {S : Set ℝ} (hS : S⊆inverseSize)
    (h0 : 0∈S) {t : ℝ} (ht : 0<t) (htS : t∈S) :
    ¬ IsPreconnected S := by
  intro hc
  obtain ⟨x,hx,hnot⟩ := missing_between_zero ht
  exact hnot (hS (hc.ordConnected.out h0 htS ⟨hx.1.le,hx.2.le⟩))

/-- An arbitrary change of coordinates cannot make a genuine collar
containing both the growing-size limit and finite sizes connected,
provided the inverse size remains a continuous coordinate. -/
theorem no_connected_chart {E : Type*} [TopologicalSpace E]
    {D : Set E} (hc : IsPreconnected D) {f : E→ℝ} (hf : ContinuousOn f D)
    (hD : MapsTo f D inverseSize) {x y : E} (hx : x∈D) (hy : y∈D)
    (hx0 : f x=0) (hypos : 0<f y) : False := by
  have hS : f '' D⊆inverseSize := by
    rintro _ ⟨z,hz,rfl⟩
    exact hD hz
  exact connected_obstruction hS ⟨x,hx,hx0⟩ hypos ⟨y,hy,rfl⟩ (hc.image f hf)

/-- In particular, no convex half-space collar with a continuous chart
to the original size coordinate can contain a finite size and the face. -/
theorem no_convex_chart {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {D : Set E} (hc : Convex ℝ D) {f : E→ℝ} (hf : ContinuousOn f D)
    (hD : MapsTo f D inverseSize) {x y : E} (hx : x∈D) (hy : y∈D)
    (hx0 : f x=0) (hypos : 0<f y) : False :=
  no_connected_chart hc.isPreconnected hf hD hx hy hx0 hypos

end Asymptotics.DiscreteGrowingSizeFace
end
