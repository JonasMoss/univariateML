module

public import Asymptotics.Families.BroadRegular
public import Asymptotics.Families.BroadFamilies
public import Asymptotics.Families.BroadPowerWeight
public import Asymptotics.Families.BroadStudentWeight
public import Asymptotics.Families.BroadKernelSmooth
public import Asymptotics.Families.BroadPowerBound
public import Asymptotics.Families.BroadStudentBound

set_option linter.style.header false

/-! # Joint scale and shape expansions for the two broad half laws

The kernel bounds give all local likelihood and domination data for the
information identity. Thus the score covariance supplies the quadratic
coefficient in the same coordinates as the linear term. The clipped
join expansion remains uniform when scale and shape vary together.

## Deviations

The estimand here is the broad log likelihood at a local trial. The
crossing penalties and the normalization cost of a positive thin width
are separate terms. There are no holds on the reported moments.
-/

@[expose] public section

open MeasureTheory Real Filter Topology RealInnerProductSpace

namespace Asymptotics.ThinEdge
open JointCalculus

local notation "E" => JointParam
local notation "op" => Matrix.toEuclideanCLM (n := Fin 2) (𝕜 := ℝ)

variable {v : ℝ}

theorem power_regular (hv : 0 < v) :
    KernelRegular v (fun u ↦ log (powerScale u)) powPhi (fun x ↦ 1 + x ^ (3 * v)) := by
  refine ⟨hv, power_log_smooth, fun {_} hq {_} hx ↦ power_kernel_smooth hq hx,
    power_kernel_zero, by fun_prop, ?_, power_kernel_bound hv, power_weight hv⟩
  intro x hx
  exact le_add_of_nonneg_right (by positivity)

theorem student_regular (hv : 0 < v) :
    KernelRegular v (fun u ↦ log (studentScale u)) stuPhi (fun x ↦ 1 + log (1 + x ^ 2)) := by
  refine ⟨hv, student_log_smooth, fun {_} hq {_} hx ↦ student_kernel_smooth hq hx,
    student_kernel_zero, by fun_prop, ?_, student_kernel_bound hv, student_weight hv⟩
  intro x _
  exact le_add_of_nonneg_right (log_nonneg (le_add_of_nonneg_right (sq_nonneg x)))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {N W L : ℝ → ℝ} {φ : ℝ → ℝ → ℝ} {c : ℝ} {f : ℝ → E}
  {J : E →L[ℝ] E}

theorem KernelRegular.expansion (h : KernelRegular v N φ W)
    (s : IIDSample P (halfLaw L c)) (hs : ShiftExpansion s φ v c)
    (hc : 0 < c) (hL : Continuous L) (hd : ∀ x, halfDensity L c x = c * exp (-φ v x))
    (hg : ∀ {x}, 0 < x → HasFDerivAt (jointLog N φ x) (innerSL ℝ (f x))
      (jointPoint v).truth)
    (hm : ∀ {S H}, JointLoss (halfLaw L c) v N φ S H → JointDomination v N φ S H →
      (∫ x, H x (jointPoint v).truth ∂halfLaw L c) = -J) :
    JointExpansion s N φ v c f J := by
  obtain ⟨hl⟩ := h.data hc hL hd
  have he := joint_expansion s hs hl (hm hl h.domination)
  have heq {x : ℝ} (hx : 0 < x) :
      score (jointLog N φ x) (jointPoint v).truth = f x := by
    unfold score
    rw [(hg hx).fderiv]
    exact (InnerProductSpace.toDual ℝ E).symm_apply_apply _
  filter_upwards [he, sample_pos s] with ω hw hx
  intro ε hε
  obtain ⟨δ, hδ, hnear⟩ := hw ε hε
  refine ⟨δ, hδ, ?_⟩
  filter_upwards [hnear] with n hn d q hd hq
  simpa only [heq (hx _)] using hn d q hd hq

theorem power_joint_expansion (hv : 0 < v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) :
    let μ := halfLaw (power (powerScale v) v) (powerScale v)
    let f := jointScore μ (fun x ↦ powScore v x 0) (powShape v)
    JointExpansion s (fun u ↦ log (powerScale u)) powPhi v (powerScale v)
      f (op (scoreCovariance μ f)) :=
  (power_regular hv).expansion s (power_shift hv s) (powerScale_pos hv)
    (power_family hv).cont (power_density (powerScale_pos hv) v)
    (power_gradient hv) (power_mean_hessian hv)

theorem student_joint_expansion (hv : 0 < v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v))) :
    let μ := halfLaw (student (studentScale v) v) (studentScale v)
    let f := jointScore μ (fun x ↦ stuScore v x 0) (stuShape v)
    JointExpansion s (fun u ↦ log (studentScale u)) stuPhi v (studentScale v)
      f (op (scoreCovariance μ f)) :=
  (student_regular hv).expansion s (student_shift hv s) (studentScale_pos hv)
    (student_family hv).cont (student_density (studentScale_pos hv) v)
    (student_gradient hv) (student_mean_hessian hv)

end Asymptotics.ThinEdge
