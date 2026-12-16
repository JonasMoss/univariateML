module

public import Asymptotics.Families.EdgeDensity
public import Mathlib.Topology.ContinuousMap.Compact

set_option linter.style.header false

/-!
# Continuous crossing marks with moving join, width and shape

A single observation contributes a continuous function of the trial
coordinates. Beyond a common cap on the joins this entire function is zero
whenever the loss vanishes at zero.

## Deviations

The trial width and shape stay strictly positive. The cutoff assertion
requires a positive observation scale and a uniform cap on the join.
-/

@[expose] public section

open Set

namespace Asymptotics.ThinEdge

variable {T : Type*} [MetricSpace T] {L : ℝ → ℝ → ℝ}
  {D A u : T → ℝ}

noncomputable def crossingMark (c : ℝ)
    (hL : ContinuousOn (Function.uncurry L) (Ioi (0 : ℝ) ×ˢ Ici (0 : ℝ)))
    (hD : Continuous D) (hA : Continuous A) (hu : Continuous u)
    (ha : ∀ t, 0 < A t) (hv : ∀ t, 0 < u t) (x : ℝ) : C(T, ℝ) where
  toFun t := L (u t) (max ((D t - c * x) / A t) 0)
  continuous_toFun := hL.comp_continuous
    (hu.prodMk (((hD.sub continuous_const).div hA (fun t ↦ (ha t).ne')).max continuous_const))
    (fun t ↦ ⟨hv t, le_max_right _ _⟩)

theorem crossingMark_cont (c : ℝ)
    (hL : ContinuousOn (Function.uncurry L) (Ioi (0 : ℝ) ×ˢ Ici (0 : ℝ)))
    (hD : Continuous D) (hA : Continuous A) (hu : Continuous u)
    (ha : ∀ t, 0 < A t) (hv : ∀ t, 0 < u t) :
    Continuous (crossingMark c hL hD hA hu ha hv) := by
  apply ContinuousMap.continuous_of_continuous_uncurry
  have hd : Continuous (fun z : ℝ × T ↦ max ((D z.2 - c * z.1) / A z.2) 0) :=
    (((hD.comp continuous_snd).sub (continuous_const.mul continuous_fst)).div
      (hA.comp continuous_snd) (fun z ↦ (ha z.2).ne')).max continuous_const
  exact hL.comp_continuous ((hu.comp continuous_snd).prodMk hd)
    (fun z ↦ ⟨hv z.2, le_max_right _ _⟩)

theorem crossingMark_zero {c : ℝ}
    (hL : ContinuousOn (Function.uncurry L) (Ioi (0 : ℝ) ×ˢ Ici (0 : ℝ)))
    (hD : Continuous D) (hA : Continuous A) (hu : Continuous u)
    (ha : ∀ t, 0 < A t) (hv : ∀ t, 0 < u t)
    {R : ℝ} (hc : 0 < c) (h0 : ∀ v : ℝ, 0 < v → L v 0 = 0)
    (hcap : ∀ t, D t ≤ c * R) {x : ℝ} (hx : R < x) :
    crossingMark c hL hD hA hu ha hv x = 0 := by
  ext t
  have htx := (hcap t).trans (mul_le_mul_of_nonneg_left hx.le hc.le)
  change L (u t) (max ((D t - c * x) / A t) 0) = 0
  rw [max_eq_right (div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr htx) (ha t).le), h0 _ (hv t)]

end Asymptotics.ThinEdge

end
