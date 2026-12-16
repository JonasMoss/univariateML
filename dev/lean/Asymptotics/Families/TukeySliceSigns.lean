module

public import Asymptotics.Families.TukeyStrongFits

set_option linter.style.header false

/-! # Score conditions in Tukey free coordinates

Inside the lower shape cutoff the score projected to the fitting
slice vanishes. At a truth on the cutoff the scaled displacement
and the projected score solve the half-space variational inequality.

## Deviations

These are deterministic consequences of the smooth window and
global maximization. No limit law is asserted here.
-/

@[expose] public section

open Set
open scoped InnerProductSpace
namespace Asymptotics.TukeyLambdaRegular.Seam

variable {k n : ℕ} {e : Fin k ↪ Fin 3} {p : V} {data : Fin n → ℝ} {r a b : ℝ}

local notation "E" => EuclideanSpace ℝ (Fin k)

variable {z : EuclideanSpace ℝ (Fin k)}

theorem SmoothWindow.interior_score
    (hw : SmoothWindow p (trialDomain e ∩ range (slice e p)) r data)
    (hp : p ∈ trialDomain e)
    (hm : Maximizer (trialDomain e ∩ range (slice e p)) data (slice e p z))
    (_hb : 0 ≤ b) (hint : 0 ∈ range e → 2 ∈ range e → -1 < (slice e p z) 2) :
    (Held.includeCoordinates e).adjoint
      (b • ∑ i, gradient (slice e p z) (data i)) = 0 := by
  ext j
  rw [Held.includeCoordinates_adjoint_apply,PiLp.smul_apply,smul_eq_mul,PiLp.zero_apply]
  rcases hw.slice_sign hp hm (e j) (mem_range_self j) with h | ⟨hj,hmu,hl,_⟩
  · rw [h,mul_zero]
  · exact ((hint hmu ⟨j,hj⟩).ne hl.symm).elim

theorem SmoothWindow.bound_score
    (hw : SmoothWindow p (trialDomain e ∩ range (slice e p)) r data)
    (hp : p ∈ trialDomain e)
    (hm : Maximizer (trialDomain e ∩ range (slice e p)) data (slice e p z))
    (hb : 0 ≤ b) (ha : 0 ≤ a) (hmu : 0 ∈ range e) (hl : p 2 = -1)
    (j : Fin k) (hj : e j = 2) :
    0 ≤ ⟪EuclideanSpace.single j (1 : ℝ), a • (z - Held.freeTruth e p)⟫_ℝ ∧
      ∀ y : E, 0 ≤ ⟪EuclideanSpace.single j (1 : ℝ), y⟫_ℝ →
        ⟪(Held.includeCoordinates e).adjoint
          (b • ∑ i, gradient (slice e p z) (data i)), y - a • (z - Held.freeTruth e p)⟫_ℝ ≤ 0 := by
  let g := (Held.includeCoordinates e).adjoint
    (b • ∑ i, gradient (slice e p z) (data i))
  let x := a • (z - Held.freeTruth e p)
  have hx : x j = a * ((slice e p z) 2 - p 2) := by
    rw [← hj,slice,Held.chart_free]
    rfl
  have hfit : slice e p z ∈ fitDomain := by
    have hshape : (2 : Fin 3) ∈ range e := ⟨j,hj⟩
    simpa [trialDomain,hmu,hshape] using hm.1.1
  have hgj : g = EuclideanSpace.single j (g j) := by
    ext i
    by_cases h : i = j
    · simp [h]
    rw [show EuclideanSpace.single j (g j) i = 0 by simp [EuclideanSpace.single,h]]
    unfold g
    rw [Held.includeCoordinates_adjoint_apply,PiLp.smul_apply,smul_eq_mul]
    rcases hw.slice_sign hp hm (e i) (mem_range_self i) with hi | hi
    · rw [hi,mul_zero]
    · exact (h (e.injective (hi.1.trans hj.symm))).elim
  constructor
  · have hpos : 0 ≤ x j := by
      rw [hx,hl]
      exact mul_nonneg ha (sub_nonneg.mpr hfit.2.1)
    simpa [EuclideanSpace.inner_single_left,x] using hpos
  intro y hy
  have hy' : 0 ≤ y j := by simpa [EuclideanSpace.inner_single_left] using hy
  change ⟪g, y - x⟫_ℝ ≤ 0
  rw [hgj,EuclideanSpace.inner_single_left,PiLp.sub_apply]
  have hcoord : g j = b * (∑ i, gradient (slice e p z) (data i)) 2 := by
    unfold g
    rw [Held.includeCoordinates_adjoint_apply,hj,PiLp.smul_apply,smul_eq_mul]
  rcases hw.slice_sign hp hm 2 ⟨j,hj⟩ with hzero | ⟨_,_,hbound,hsign⟩
  · simp [hcoord,hzero]
  · rw [hx,hbound,hl,sub_self,mul_zero,sub_zero,hcoord]
    simpa [mul_comm] using
      mul_nonpos_of_nonpos_of_nonneg (mul_nonpos_of_nonneg_of_nonpos hb hsign) hy'

end Asymptotics.TukeyLambdaRegular.Seam
