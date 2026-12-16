module

public import Asymptotics.Families.BroadJoint
public import Asymptotics.Families.BroadPowerCenter
public import Asymptotics.Families.BroadStudentCenter

set_option linter.style.header false

/-! # Identifying the two coordinates of the broad likelihood gradient

The derivative of the log normalizer centers the raw shape score.
The scale coordinate is unchanged when shape becomes free. The resulting
gradient is the vector whose moments feed the mixed Gaussian limit.

## Deviations

These are pointwise derivatives on the positive half-line. Bounds
for the Hessian and the second information identity are separate.
-/

public section

open MeasureTheory Real RealInnerProductSpace
namespace Asymptotics.ThinEdge

variable {v x : ℝ} {μ : Measure ℝ} {A f g : ℝ → ℝ} {φ : ℝ → ℝ → ℝ}

theorem joint_gradient (hx : 0 < x)
    (ha : HasDerivAt A (-(∫ y, g y ∂μ)) v)
    (hs : HasDerivAt (scaleLog (φ v) x) (f x) 0)
    (hg : HasDerivAt (fun w ↦ -φ w x) (g x) v)
    (hd : DifferentiableAt ℝ (jointLog A φ x) (jointPoint v).truth) :
    HasFDerivAt (jointLog A φ x) (innerSL ℝ (jointScore μ f g x)) (jointPoint v).truth := by
  let p := (jointPoint v).truth
  let z := (InnerProductSpace.toDual ℝ JointParam).symm (fderiv ℝ (jointLog A φ x) p)
  have hz : HasFDerivAt (jointLog A φ x) (innerSL ℝ z) p := by
    change HasFDerivAt _ (InnerProductSpace.toDual ℝ JointParam z) _
    rw [show InnerProductSpace.toDual ℝ JointParam z = fderiv ℝ (jointLog A φ x) p from
      (InnerProductSpace.toDual ℝ JointParam).apply_symm_apply _]
    exact hd.hasFDerivAt
  have hline (i : Fin 2) :
      HasDerivAt (fun t : ℝ ↦ jointLog A φ x (p + t • EuclideanSpace.single i 1)) (z i) 0 := by
    have h := hz.hasLineDerivAt (EuclideanSpace.single i 1)
    simpa [HasLineDerivAt, EuclideanSpace.inner_single_right] using h
  have he : z = jointScore μ f g x := by
    ext i
    fin_cases i
    · have h := hline 0
      have heq : (fun t : ℝ ↦ jointLog A φ x (p + t • EuclideanSpace.single 0 1)) =
          (fun t ↦ A v + scaleLog (φ v) x t) := by
        ext t
        simp [jointLog, p, jointPoint, max_eq_left hx.le, scaleLog]
        ring
      rw [heq] at h
      exact h.unique (hs.const_add _)
    · have h := hline 1
      have heq : (fun t : ℝ ↦ jointLog A φ x (p + t • EuclideanSpace.single 1 1)) =
          (fun t ↦ A (v + t) + -φ (v + t) x) := by
        ext t
        simp [jointLog, p, jointPoint, max_eq_left hx.le, sub_eq_add_neg]
      rw [heq] at h
      have h0 := ha.add hg
      rw [← add_zero v] at h0
      have hsum := h0.comp 0 ((hasDerivAt_id' (0 : ℝ)).const_add v)
      change z 1 = g x - ∫ y, g y ∂μ
      simpa only [mul_one, neg_add_eq_sub] using h.unique hsum
  rw [← he]
  exact hz

theorem power_gradient (hv : 0 < v) (hx : 0 < x) :
    let ν := halfLaw (power (powerScale v) v) (powerScale v)
    HasFDerivAt (jointLog (fun u ↦ log (powerScale u)) powPhi x)
      (innerSL ℝ (jointScore ν (fun y ↦ powScore v y 0) (powShape v) x))
      (jointPoint v).truth := by
  refine joint_gradient hx (power_center hv) ((power_scale hv).score x hx 0)
    (powShape_deriv v hx) ?_
  have h₀ := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ) 0).differentiableAt
    (x := (jointPoint v).truth)
  have h₁ := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ) 1).differentiableAt
    (x := (jointPoint v).truth)
  change DifferentiableAt ℝ (fun q : JointParam ↦ q 0) (jointPoint v).truth at h₀
  change DifferentiableAt ℝ (fun q : JointParam ↦ q 1) (jointPoint v).truth at h₁
  refine (((power_center hv).differentiableAt.comp _ h₁).sub h₀).sub ?_
  unfold powPhi
  fun_prop (disch := positivity)

theorem student_gradient (hv : 0 < v) (hx : 0 < x) :
    let ν := halfLaw (student (studentScale v) v) (studentScale v)
    HasFDerivAt (jointLog (fun u ↦ log (studentScale u)) stuPhi x)
      (innerSL ℝ (jointScore ν (fun y ↦ stuScore v y 0) (stuShape v) x))
      (jointPoint v).truth := by
  refine joint_gradient hx (student_center hv) ((student_scale hv).score x hx 0)
    (stuShape_deriv hv x) ?_
  have h₀ := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ) 0).differentiableAt
    (x := (jointPoint v).truth)
  have h₁ := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ) 1).differentiableAt
    (x := (jointPoint v).truth)
  change DifferentiableAt ℝ (fun q : JointParam ↦ q 0) (jointPoint v).truth at h₀
  change DifferentiableAt ℝ (fun q : JointParam ↦ q 1) (jointPoint v).truth at h₁
  refine (((student_center hv).differentiableAt.comp _ h₁).sub h₀).sub ?_
  have hv' : 0 < (jointPoint v).truth 1 := hv
  unfold stuPhi
  fun_prop (disch := positivity)

end Asymptotics.ThinEdge
