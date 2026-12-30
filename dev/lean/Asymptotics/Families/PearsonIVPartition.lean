module

public import Asymptotics.Families.PearsonIVModel
public import Asymptotics.Basic.DominatedScore
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Analysis.InnerProductSpace.LinearMap
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Two continuous derivatives of the Pearson IV normalizer

The first and second parameter derivatives under the integral sign are
obtained by multiplying the kernel by the linear shape statistic and its
tensor square. A slightly smaller proper power absorbs log factors.

## Deviations

All bounds are local around a proper power. No uniform estimate up to
the integrability threshold is claimed.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

def tailLog (x : ℝ) := log (1 + x^2)

theorem tailLog_nonneg (x : ℝ) : 0 ≤ tailLog x :=
  log_nonneg (le_add_of_nonneg_right (sq_nonneg _))

theorem tail_envelope {a b : ℝ} (ha : 1 / 2 < a) (hab : a < b)
    (K : ℝ) (hK : 0 ≤ K) :
    ∃ W : ℝ → ℝ, Integrable W volume ∧ ∀ x,
      exp (K - b * tailLog x) * (1 + (K + tailLog x)^2 + K) ≤ W x := by
  let C := 1 + 2*K^2 + K + 2*(2/(b-a)^2)
  refine ⟨fun x ↦ (exp K * C) * kernel a 0 x, (kernel_integrable ha 0).const_mul _, ?_⟩
  intro x
  let z := tailLog x
  have hz : 0 ≤ z := tailLog_nonneg x
  have hp := mul_nonneg (sub_pos.mpr hab).le hz
  have he : z^2 ≤ 2/(b-a)^2 * exp ((b-a)*z) := by
    rw [div_mul_eq_mul_div, le_div_iff₀ (sq_pos_of_pos (sub_pos.mpr hab))]
    have h := Real.pow_div_factorial_le_exp _ hp 2
    norm_num at h
    linarith
  have hb : 1 + (K+z)^2 + K ≤ C * exp ((b-a)*z) := by
    have h := mul_le_mul_of_nonneg_left (Real.one_le_exp hp)
      (show 0 ≤ 1 + 2*K^2 + K by positivity)
    unfold C
    linarith [sq_nonneg (K-z)]
  refine (mul_le_mul_of_nonneg_left hb (exp_pos _).le).trans_eq ?_
  have hk : kernel a 0 x = exp (-a*z) := by
    unfold kernel tilt
    dsimp [z, tailLog]
    ring_nf
  dsimp only
  rw [hk]
  calc
    _ = C * exp (K - b*z + (b-a)*z) := by rw [exp_add]; dsimp [z]; ring
    _ = _ := by rw [show K - b*z + (b-a)*z = K + -a*z by ring, exp_add]; ring

private def T (x : ℝ) : V →L[ℝ] ℝ :=
  (-tailLog x) • EuclideanSpace.proj 2 - arctan x • EuclideanSpace.proj 3

private theorem T_cont : Continuous T := by
  unfold T tailLog
  fun_prop (disch := intro x; positivity)

private theorem T_le (x : ℝ) : ‖T x‖ ≤ π/2 + tailLog x := by
  apply ContinuousLinearMap.opNorm_le_bound _ (add_nonneg (by positivity) (tailLog_nonneg x))
  intro v
  change ‖-tailLog x * v 2 - arctan x * v 3‖ ≤ _
  apply (norm_sub_le _ _).trans
  rw [norm_mul, norm_mul, norm_neg, Real.norm_of_nonneg (tailLog_nonneg _), add_comm (π/2),
    add_mul]
  exact add_le_add (mul_le_mul_of_nonneg_left (PiLp.norm_apply_le _ _) (tailLog_nonneg _))
    (mul_le_mul ((Real.norm_eq_abs _).trans_le (abs_lt.mpr (arctan_mem_Ioo x)).le)
      (PiLp.norm_apply_le _ _) (norm_nonneg _) (by positivity))

private def f (p : V) (x : ℝ) := exp (T x p)

private def g (p : V) (x : ℝ) := f p x • T x

private def h (p : V) (x : ℝ) := f p x • (T x).smulRight (T x)

private theorem hg (x : ℝ) (p : V) : HasFDerivAt (fun q ↦ f q x) (g p x) p :=
  (T x).hasFDerivAt.exp

private theorem hh (x : ℝ) (p : V) : HasFDerivAt (fun q ↦ g q x) (h p x) p := by
  refine ((hg x p).smul_const (T x)).congr_fderiv ?_
  ext v w
  simp [g, h, ContinuousLinearMap.smulRight_apply, smul_smul]

private theorem hg_meas (p : V) : Continuous (g p) :=
  (kernel_continuous (p 2) (p 3)).smul T_cont

private theorem hh_meas (p : V) : Continuous (h p) :=
  (kernel_continuous (p 2) (p 3)).smul
    (((ContinuousLinearMap.smulRightL ℝ V (V →L[ℝ] ℝ)).continuous.comp T_cont).clm_apply T_cont)

theorem partition_smooth {p : V} (hp : 1 / 2 < p 2) :
    ContDiffAt ℝ 2 (fun q : V ↦ normalizer (q 2) (q 3)) p := by
  obtain ⟨a, ha, hap⟩ := exists_between hp
  obtain ⟨b, hab, hbp⟩ := exists_between hap
  let K := π/2 + π/2 * (|p 3|+1)
  let U := {q : V | b < q 2 ∧ |q 3| < |p 3|+1}
  have ho : IsOpen U := (isOpen_lt continuous_const (EuclideanSpace.proj 2).continuous).inter
    (isOpen_lt (EuclideanSpace.proj 3).continuous.abs continuous_const)
  have hu : U ∈ 𝓝 p := ho.mem_nhds ⟨hbp,by linarith⟩
  have hk : 0 ≤ K := by unfold K; positivity
  obtain ⟨W, hW, hw⟩ := tail_envelope ha hab K hk
  have hb (q) (hq : q ∈ U) (x : ℝ) :
      ‖g q x‖ ≤ W x ∧ ‖h q x‖ ≤ W x := by
    have h1 : ‖f q x‖ ≤ exp (K - b * tailLog x) := by
      rw [f, Real.norm_of_nonneg (exp_pos _).le, Real.exp_le_exp]
      change -tailLog x * q 2 - arctan x * q 3 ≤ _
      unfold K
      linarith [mul_le_mul_of_nonneg_right hq.1.le (tailLog_nonneg x),
        mul_le_mul_of_nonneg_left hq.2.le (by positivity : 0 ≤ π/2),
        (neg_le_abs _).trans (arctan_mul_bound x (q 3)), Real.pi_pos]
    have h2 : ‖T x‖ ≤ K + tailLog x := (T_le x).trans
      (add_le_add_left (le_add_of_nonneg_right (by positivity)) _)
    have h3 := pow_le_pow_left₀ (norm_nonneg _) h2 2
    unfold g h
    rw [norm_smul, norm_smul, ContinuousLinearMap.norm_smulRight_apply]
    constructor <;> refine (mul_le_mul h1 ?_ (by positivity) (exp_pos _).le).trans (hw x)
    · nlinarith [sq_nonneg (‖T x‖ - 1)]
    · nlinarith
  have hgi (q) (hq : q ∈ U) : Integrable (g q) volume :=
    hW.mono' (hg_meas q).aestronglyMeasurable (ae_of_all _ fun x ↦ (hb q hq x).1)
  have hf (q) : AEStronglyMeasurable (f q) volume :=
    (kernel_continuous (q 2) (q 3)).aestronglyMeasurable
  refine (contDiffAt_succ_iff_hasFDerivAt (n := 1)).mpr
    ⟨fun q ↦ ∫ x, g q x, ⟨U, hu, fun q hq ↦ ?_⟩, contDiffAt_one_iff.mpr
      ⟨fun q ↦ ∫ x, h q x, U, hu, ?_, fun q hq ↦ ?_⟩⟩
  · exact hasFDerivAt_integral_of_dominated_of_fderiv_le (F := f) (F' := g) (μ := volume)
      (ho.mem_nhds hq) (.of_forall hf)
      (kernel_integrable (ha.trans (hab.trans hq.1)) (q 3))
      (hg_meas q).aestronglyMeasurable (ae_of_all _ fun x r hr ↦ (hb r hr x).1)
      hW (ae_of_all _ fun x r _ ↦ hg x r)
  · exact continuousOn_of_dominated (F := h)
      (fun q _ ↦ (hh_meas q).aestronglyMeasurable)
      (fun q hq ↦ ae_of_all _ fun x ↦ (hb q hq x).2) hW
      (ae_of_all _ fun x ↦ (continuous_iff_continuousAt.mpr fun q ↦
        (hg x q).continuousAt.smul continuousAt_const).continuousOn)
  · exact hasFDerivAt_integral_of_dominated_of_fderiv_le (F := g) (F' := h) (μ := volume)
      (ho.mem_nhds hq) (.of_forall fun r ↦ (hg_meas r).aestronglyMeasurable)
      (hgi q hq) (hh_meas q).aestronglyMeasurable
      (ae_of_all _ fun x r hr ↦ (hb r hr x).2) hW (ae_of_all _ fun x r _ ↦ hh x r)

end
end Asymptotics.PearsonIV.Mixed
end
