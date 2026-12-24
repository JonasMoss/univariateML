import Asymptotics.Families.HuberExpectation
import Asymptotics.Families.TwoPieceNormalExpectation
import Asymptotics.Local.FirstOrder
import Asymptotics.Intrinsic.RawOscillation

/-! # Root density probe

## Deviations

This checks the raw oscillation input only. The law-valued graph and
conversion back to reported coordinates are separate obligations.
-/
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.LocalScore.Model
variable {d : ℕ} (H : Model d)
local notation "V" => EuclideanSpace ℝ (Fin d)

noncomputable def root (p : V) (x : ℝ) := exp ((2:ℝ)⁻¹ * H.logDensity x p)

noncomputable def differential (p : V) (x : ℝ) : V →L[ℝ] ℝ :=
  H.root p x • ((2:ℝ)⁻¹ • innerSL ℝ (H.gradient x p))

noncomputable def errorRoot (p y : V) (x : ℝ) :=
  H.root (p+y) x - H.root p x - H.differential p x y

theorem oscillation {p : V} (hp : p ∈ H.domain) :
    ∃ R : V → Lp ℝ 2 (volume : Measure ℝ),
      Intrinsic.RawOscillation volume (H.errorRoot p) R := by
  classical
  obtain ⟨r,hr,hsub,B,hB,hE,_⟩ := H.local_score_envelopes hp
  obtain ⟨C,a,hC,ha,hD⟩ := H.density_bound (isCompact_closedBall p r) hsub
  let W (x : ℝ) := √(C * exp (-a * |x|)) * (B * (1+|x|)^2)
  have hw : MemLp W 2 volume := by
    apply (memLp_two_iff_integrable_sq (show Continuous W by unfold W; fun_prop).aestronglyMeasurable).mpr
    convert (H.tail ha).const_mul (C * B^2) using 1
    funext x
    unfold W
    rw [mul_pow,Real.sq_sqrt (by positivity)]
    ring
  have mem (y : V) (hy : ‖y‖ ≤ r) : p+y ∈ Metric.closedBall p r := by
    simpa [Metric.mem_closedBall,dist_eq_norm] using hy
  have bd (x : ℝ) (q : V) (hq : q ∈ Metric.closedBall p r) :
      ‖H.differential q x‖ ≤ W x * (2:ℝ)⁻¹ := by
    have hs : H.root q x ≤ √(C * exp (-a * |x|)) := by
      apply Real.le_sqrt_of_sq_le
      unfold root
      rw [sq,← exp_add,show (2:ℝ)⁻¹ * H.logDensity x q + 2⁻¹ * H.logDensity x q =
        H.logDensity x q by ring]
      exact hD x q hq
    unfold differential
    rw [norm_smul,norm_smul,innerSL_apply_norm,Real.norm_of_nonneg (show 0 ≤ H.root q x from (exp_pos _).le),
      Real.norm_of_nonneg (by norm_num : (0:ℝ) ≤ 2⁻¹)]
    exact (mul_le_mul hs (mul_le_mul_of_nonneg_left (hE x q hq) (by norm_num))
      (by positivity) (by positivity)).trans (le_of_eq (by unfold W; ring))
  let G (y : V) (x : ℝ) := H.differential (p+y) x - H.differential p x
  have hg (x : ℝ) (y : V) (hy : ‖y‖ ≤ r) :
      HasFDerivAt (fun z ↦ H.errorRoot p z x) (G y x) y ∧ ‖G y x‖ ≤ W x := by
    constructor
    · have ht : HasFDerivAt (fun z ↦ p + z) (ContinuousLinearMap.id ℝ V) y :=
        (hasFDerivAt_id y).const_add p
      have he := (((H.log_deriv x (hsub (mem y hy))).comp y ht).const_smul ((2:ℝ)⁻¹)).exp
      exact (he.sub_const (H.root p x)).sub (H.differential p x).hasFDerivAt
    · exact (norm_sub_le _ _).trans ((add_le_add (bd x _ (mem y hy))
        (bd x _ (Metric.mem_closedBall_self hr.le))).trans (le_of_eq (by ring)))
  have hl (y : V) (hy : ‖y‖ ≤ r) : MemLp (H.errorRoot p y) 2 volume := by
    apply (hw.mul_const ‖y‖).mono'
    · have hc := H.gradient_continuous p
      have ht := H.logDensity_continuous p
      have hu := H.logDensity_continuous (p+y)
      apply Continuous.aestronglyMeasurable
      change Continuous (fun x ↦ H.errorRoot p y x)
      simp only [errorRoot,root,differential,smul_apply,innerSL_apply_apply]
      fun_prop
    filter_upwards [] with x
    have he := (convex_closedBall (0:V) r).norm_image_sub_le_of_norm_hasFDerivWithin_le
      (f := fun y ↦ H.errorRoot p y x) (f' := fun y ↦ G y x)
      (fun z hz ↦ (hg x z (by simpa [Metric.mem_closedBall] using hz)).1.hasFDerivWithinAt)
      (fun z hz ↦ (hg x z (by simpa [Metric.mem_closedBall] using hz)).2)
      (Metric.mem_closedBall_self hr.le) (show y ∈ Metric.closedBall (0:V) r by
        simpa [Metric.mem_closedBall] using hy)
    simpa [errorRoot] using he
  let R (y : V) : Lp ℝ 2 (volume : Measure ℝ) :=
    if h : ‖y‖ ≤ r then (hl y h).toLp _ else 0
  refine ⟨R,Intrinsic.LipschitzRemainder.rawOscillation
    (Intrinsic.LipschitzRemainder.of_derivative hr ?_ hw ?_ G ?_)⟩
  · intro y hy
    simp only [R,dite_eq_left hy]
    exact (hl y hy).coeFn_toLp
  · exact Eventually.of_forall fun x ↦ by simp [errorRoot]
  · exact Eventually.of_forall fun x ↦ ⟨by simp [G],hg x⟩

end Asymptotics.LocalScore.Model
#print axioms Asymptotics.LocalScore.Model.oscillation

namespace Asymptotics.HuberRegular
theorem root_oscillation {p : V} (hp : p ∈ domain) :
    ∃ R : V → Lp ℝ 2 (volume : Measure ℝ),
      Intrinsic.RawOscillation volume (firstOrder.errorRoot p) R :=
  firstOrder.oscillation hp
#print axioms root_oscillation
end Asymptotics.HuberRegular

namespace Asymptotics.TwoPieceNormalRegular
theorem root_oscillation {p : V} (hp : p ∈ domain) :
    ∃ R : V → Lp ℝ 2 (volume : Measure ℝ),
      Intrinsic.RawOscillation volume (firstOrder.errorRoot p) R :=
  firstOrder.oscillation hp
#print axioms root_oscillation
end Asymptotics.TwoPieceNormalRegular
