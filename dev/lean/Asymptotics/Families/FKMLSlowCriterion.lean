module

public import Asymptotics.Families.FKMLMixedHeld
public import Asymptotics.Families.FKMLSlowBasic
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The mixed FKML likelihood criterion along the slow shape axis

## Deviations
Issue #114. When scale is fixed, the slice retains only the slow
shape increment. The fast endpoint is oriented to the left.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLRegular Asymptotics.FKMLFractional
namespace Asymptotics.FKMLMixed

variable {a b : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem slow_variance (ht : a ∈ Ioo (1 / 2 : ℝ) 1) (hr : b ∈ Ico (-1 : ℝ) (1 / 2)) :
    (∫ p, rightScore a b p ^ 2 ∂unitLaw) = info a b 2 2 := by
  have h := (moments ht hr).centered (EuclideanSpace.single 2 1)
  simp [EuclideanSpace.inner_single_right, score] at h
  simp [info, scoreCovariance, covariance, h, score, sq]

theorem slow_entry (a b : ℝ) :
    let e : V := EuclideanSpace.single 2 1
    ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) (info a b) e, e⟫ = info a b 2 2 := by
  simp only [EuclideanSpace.inner_single_right, conj_trivial, one_mul]
  change (Matrix.toEuclideanCLM (𝕜 := ℝ) (info a b) (EuclideanSpace.single 2 1)).ofLp 2 = _
  simp [Matrix.ofLp_toEuclideanCLM, PiLp.ofLp_single, Matrix.col_apply]

theorem slow_criterion (s : IIDSample P unitLaw) (x y : Chart)
    (ht : x.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : x.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (f : Free) (hf : f.scale = false) {n : ℕ} (hn : 0 < n) (w : Ω) :
    let h := y.2.2 - x.2.2
    let v := slice f x y n
    ‖v‖ ^ 2 = n * h ^ 2 ∧
      Face.criterion (Matrix.toEuclideanCLM (𝕜 := ℝ) (info x.2.1 x.2.2))
        (normalizedScore s (score x.2.1 x.2.2) n w) v =
      n * (∫ p, rightScore x.2.1 x.2.2 p ^ 2 ∂unitLaw) * h ^ 2 / 2 -
        ∑ i ∈ Finset.range n, ⟪scoreVector x.2.1 x.2.2 (s.obs i w), h • slowAxis⟫ := by
  intro h v
  let e : V := EuclideanSpace.single 2 1
  have hv : v = (√(n : ℝ) * h) • e := by
    ext i
    fin_cases i <;> simp [v, e, h, slice, hf]
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  rw [hv]
  constructor
  · simp [norm_smul, e, mul_pow, sq_sqrt hn'.le]
  rw [Face.criterion, map_smul, real_inner_smul_left, real_inner_smul_right, ← mul_assoc,
    ← sq, mul_pow, sq_sqrt hn'.le, slow_entry, slow_variance ht hr]
  congr 1
  · ring
  rw [normalizedScore, real_inner_smul_left, real_inner_smul_right, ← mul_assoc,
    inv_mul_cancel_left₀ (sqrt_pos.mpr hn').ne', sum_inner, Finset.mul_sum]
  apply Finset.sum_congr rfl
  intro i _
  simp [real_inner_smul_right, e, slow_inner, score,
    EuclideanSpace.inner_single_right]

end Asymptotics.FKMLMixed
