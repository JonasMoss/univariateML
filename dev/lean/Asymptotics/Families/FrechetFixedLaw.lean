module

public import Asymptotics.Families.FrechetFixedWindow
public import Asymptotics.Families.FrechetFixedChart

set_option linter.style.header false

/-!
# Global Fréchet fits with arbitrary positive held shape

The window maximizer lies strictly inside its window with probability
tending to one. It is then a feasible local maximum of the actual
extended likelihood. The profile comparison makes this maximum global
and unique, which transfers the window law to every exact fit.

## Deviations

The sample law is fixed. Existence and uniqueness hold with probability
tending to one. The measurable witness may depend on the truth. The
conclusion applies to exact fits with vanishing failure probability.
-/

@[expose] public section

open Set Filter Topology MeasureTheory

namespace Asymptotics.Frechet

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {d : ℕ}

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "U" => EuclideanSpace ℝ (Fin d)

/-- Attainment, uniqueness and the efficient limit of exact maximizing sequences. -/
def ExtendedRegular {ν : Measure ℝ} (s : IIDSample P ν) (L : ℝ → U → EReal) (D : Set U)
    (t : U) (I : Matrix (Fin d) (Fin d) ℝ) : Prop :=
  (∃ m, ExtendedMaximizes s L D m) ∧
  Tendsto (fun n ↦ P {w | ¬ ∃! a, a ∈ D ∧
    IsMaxOn (fun x ↦ ∑ i ∈ Finset.range n, L (s.obs i w) x) D a}) atTop (𝓝 0) ∧
  ∀ m, ExtendedMaximizes s L D m → Consistent P m.estimate t ∧ Efficient P m.estimate t I

/-- Full fit domain in the free coordinates, with the principal information block. -/
def FixedShapeLaw (p : V) (s : IIDSample P (law (physicalV p))) (e : Fin d ↪ Fin 3) : Prop :=
  let t := Held.freeTruth e p
  let f := Held.chart (Held.includeCoordinates e) p t
  ExtendedRegular s (fun x z ↦ VLogE x (f z)) (f ⁻¹' vectorAmbient) t
    ((information (p 0) (p 2)).submatrix e e)

theorem fixed_shape_law {p : V} (hp : p ∈ vectorAmbient) (s : IIDSample P (law (physicalV p)))
    (e : Fin d ↪ Fin 3) (he : FixedShapeChart e) : FixedShapeLaw p s e := by
  let A := Held.includeCoordinates e
  let t := Held.freeTruth e p
  let f := Held.chart A p t
  let D := f ⁻¹' vectorAmbient
  let L := fun n w x ↦ ∑ i ∈ Finset.range n, VLogE (s.obs i w) (f x)
  let good := fun n w a ↦ a ∈ D ∧ IsMaxOn (L n w) D a
  have ha : Isometry A := Held.includeCoordinates_isometry e
  have hf := Held.chart_isometry A ha p t
  have hft : f t = p := by simp [f, Held.chart]
  obtain ⟨m, hm⟩ := window_fit_exists hp s A ha t
  have hlim := (window_fit_limit hp s A ha t m hm).2
  have huniq : ∀ᶠ nw in Face.highProbability P,
      good nw.1 nw.2 (m.estimate nw.1 nw.2) ∧
      ∀ a, good nw.1 nw.2 a → a = m.estimate nw.1 nw.2 := by
    unfold AsymptoticallyNormal at hlim
    unfold WindowFit at hm
    filter_upwards [hm, inside_window (boundedInProbability_of_limit hlim),
      fixed_agreement hp s, Face.highProbability_atTop P (eventually_gt_atTop (0 : ℕ))]
      with nw h hw hwin hn
    obtain ⟨n, w⟩ := nw
    let a := m.estimate n w
    have hs : 0 < Real.sqrt (n : ℝ) := Real.sqrt_pos.mpr (Nat.cast_pos.mpr hn)
    have hi : a ∈ Metric.ball t (window n) := by
      rw [Metric.mem_ball, dist_eq_norm]
      change ‖Real.sqrt (n : ℝ) • (a - t)‖ < Real.sqrt (n : ℝ) * window n at hw
      rw [norm_smul, Real.norm_of_nonneg hs.le] at hw
      exact (mul_lt_mul_iff_right₀ hs).mp hw
    have mem (x : U) (hx : x ∈ Metric.closedBall t (window n)) :
        f x ∈ Metric.closedBall p (window n) := by
      rw [Metric.mem_closedBall, ← hft, hf.dist_eq]
      exact hx
    obtain ⟨had, hobs, heq⟩ := hwin (f a) (mem a h.1)
    have hloc : IsLocalMax (L n w) a := by
      filter_upwards [Metric.isOpen_ball.mem_nhds hi] with x hx
      have hx' := Metric.ball_subset_closedBall hx
      change (∑ i ∈ Finset.range n, VLogE (s.obs i w) (f x)) ≤
        ∑ i ∈ Finset.range n, VLogE (s.obs i w) (f a)
      rw [(hwin (f x) (mem x hx')).2.2, heq]
      exact EReal.coe_le_coe_iff.mpr (h.2 hx')
    have hstrict : ∀ z ∈ D, z ≠ a → L n w z < L n w a :=
      he hp hn (fun i ↦ s.obs i w) a had hobs hloc
    refine ⟨⟨had, isMaxOn_iff.mpr ?_⟩, ?_⟩
    · intro z hz
      by_cases hza : z = a
      · exact le_of_eq (congrArg (L n w) hza)
      · exact (hstrict z hz hza).le
    · intro z hz
      exact by_contra fun hza ↦ (hstrict z hz.1 hza).not_ge (hz.2 had)
  refine ⟨⟨m, huniq.mono fun _ h ↦ h.1⟩, ?_, ?_⟩
  · have hu : ∀ᶠ nw in Face.highProbability P, ∃! a, good nw.1 nw.2 a :=
      huniq.mono fun _ h ↦ ⟨_, h.1, h.2⟩
    exact Face.highProbability_iff.mp hu
  · intro m' hfit
    have hgood : ∀ᶠ nw in Face.highProbability P, good nw.1 nw.2 (m'.estimate nw.1 nw.2) := hfit
    have hm' : WindowFit (p := p) s A t m' := by
      unfold WindowFit at hm ⊢
      filter_upwards [hm, hgood, huniq] with nw h hg hu
      rw [hu.2 _ hg]
      exact h
    have h := window_fit_limit hp s A ha t m' hm'
    unfold A at h
    rw [Held.includeCoordinates_information] at h
    exact ⟨consistent_of_rootN_limit h.2, h⟩

/-- Location and scale free, shape held anywhere in the positive half-line. -/
theorem fixed_joint_law {p : V} (hp : p ∈ vectorAmbient) (s : IIDSample P (law (physicalV p))) :
    FixedShapeLaw p s freeLocationScale :=
  fixed_shape_law hp s _ fixedShapeChart_joint

/-- Location free with positive shape and scale both held. -/
theorem fixed_threshold_law {p : V} (hp : p ∈ vectorAmbient)
    (s : IIDSample P (law (physicalV p))) : FixedShapeLaw p s freeLocation :=
  fixed_shape_law hp s _ fixedShapeChart_single

end Asymptotics.Frechet

end
