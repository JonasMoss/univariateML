module

public import Asymptotics.Families.TukeyJointPole
import all Asymptotics.Families.TukeySeamLikelihood
import all Asymptotics.Families.TukeyShapeCurvature
import all Asymptotics.Families.TukeyMovingShape
import all Asymptotics.Families.TukeyFixedEndpointShape
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyFractionalResidual
import Mathlib.Analysis.Calculus.FDeriv.Symmetric
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.InnerProductSpace.Calculus
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint Tukey log density in shape and standardized observation

The Hessian in the observation direction has a negative inverse-square
term. Symmetry identifies both mixed entries from the spatial derivative
of the shape score. Completing a square retains a uniform negative pole.

## Deviations

All derivatives are taken strictly inside the fitted support.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.TukeyLambdaRegular.Joint
open MovingShape

noncomputable def core (z : ℝ × ℝ) := log (density z.2 (subuniformParam z.1))
noncomputable def H := fderiv ℝ (fderiv ℝ core)

variable {s x : ℝ}

theorem smooth (hs : 0 < s) (h1 : s < 1) (hx : x ∈ Ioo (0 : ℝ) 2) :
    ContDiffAt ℝ 2 core (s,x) := by
  obtain ⟨u,hu,he⟩ := (show x ∈ physical (subuniformParam s) '' Ioo 0 1 by
    rwa [subuniformParam_image hs])
  have h := Seam.log_joint_analytic (p := subuniformParam s) hs h1 hu
  rw [he] at h
  have ha : ContDiffAt ℝ 2 (fun z : ℝ × ℝ ↦ subuniformParam z.1) (s,x) := by
    apply contDiffAt_euclidean.mpr
    intro i
    fin_cases i
    · exact contDiffAt_const
    · exact contDiffAt_fst
    · exact contDiffAt_fst
  exact h.contDiffAt.comp (s,x) (f := fun z : ℝ × ℝ ↦ (subuniformParam z.1,z.2))
    (g := fun z : V × ℝ ↦ log (density z.2 z.1)) (ha.prodMk contDiffAt_snd)

theorem grad_diff (hs : 0 < s) (h1 : s < 1) (hx : x ∈ Ioo (0 : ℝ) 2) :
    DifferentiableAt ℝ (fderiv ℝ core) (s,x) :=
  ((smooth hs h1 hx).fderiv_right (show 1+1 ≤ 2 by norm_num)).differentiableAt (by norm_num)

theorem H_cont (hs : 0 < s) (h1 : s < 1) (hx : x ∈ Ioo (0 : ℝ) 2) :
    ContinuousAt H (s,x) :=
  (((smooth hs h1 hx).fderiv_right (show 1+1 ≤ 2 by norm_num)).fderiv_right
    (show 0+1 ≤ 1 by norm_num)).continuousAt

private theorem fst_eq (hs : 0 < s) (h1 : s < 1) (hx : x ∈ Ioo (0 : ℝ) 2) :
    fderiv ℝ core (s,x) (1,0) = score s x := by
  have h := (((smooth hs h1 hx).differentiableAt (by norm_num)).hasFDerivAt.comp_hasDerivAt s
    ((hasDerivAt_id' s).prodMk (hasDerivAt_const s x)))
  exact h.unique (MovingShape.log_deriv hs h1 hx)

private theorem snd_eq (hs : 0 < s) (h1 : s < 1) (hx : x ∈ Ioo (0 : ℝ) 2) :
    fderiv ℝ core (s,x) (0,1) = subuniformPhysicalScore s hs x := by
  rw [subuniformPhysicalScore_eq hs h1 hx]
  exact (((smooth hs h1 hx).differentiableAt (by norm_num)).hasFDerivAt.comp_hasDerivAt x
    ((hasDerivAt_const x s).prodMk (hasDerivAt_id' x))).deriv.symm

private theorem entry {t : ℝ} {f : ℝ → ℝ × ℝ} {v : ℝ × ℝ}
    (hf : HasDerivAt f v t) (hs : 0 < (f t).1) (h1 : (f t).1 < 1)
    (hx : (f t).2 ∈ Ioo (0 : ℝ) 2) (w : ℝ × ℝ) :
    HasDerivAt (fun u ↦ fderiv ℝ core (f u) w) (H (f t) v w) t := by
  have h : DifferentiableAt ℝ (fderiv ℝ core) (f t) := grad_diff hs h1 hx
  have hd := (h.hasFDerivAt.comp_hasDerivAt t hf).clm_apply (hasDerivAt_const t w)
  rw [map_zero,add_zero] at hd
  exact hd

theorem pure (hs : 0 < s) (h1 : s < 1) (hx : x ∈ Ioo (0 : ℝ) 2) :
    H (s,x) (1,0) (1,0) = hess s x := by
  apply (entry ((hasDerivAt_id' s).prodMk (hasDerivAt_const s x)) hs h1 hx _).unique
  apply (score_deriv hs hx).congr_of_eventuallyEq
  filter_upwards [Ioo_mem_nhds hs h1] with t ht using fst_eq ht.1 ht.2 hx

theorem mixed (hs : 0 < s) (h1 : s < 1) (hx : x ∈ Ioo (0 : ℝ) 2) :
    H (s,x) (0,1) (1,0) = deriv (physicalFixedEndpointShapeScore s hs) x := by
  apply (entry ((hasDerivAt_const x s).prodMk (hasDerivAt_id' x)) hs h1 hx _).unique
  apply (physical_shape_differentiable hs hx).hasDerivAt.congr_of_eventuallyEq
  filter_upwards [Ioo_mem_nhds hx.1 hx.2] with y hy using
    (fst_eq hs h1 hy).trans (score_eq hs hy)

theorem spatial {r : ℝ} (hs : 0 < s) (hsr : s ≤ r) (hr : r < 1)
    (hx : x ∈ Ioo (0 : ℝ) 2) :
    H (s,x) (0,1) (0,1) ≤ -((1-r)/8) / nearestEdge x ^ 2 := by
  have h1 := hsr.trans_lt hr
  obtain ⟨hu,he⟩ := subuniform_quantile_inverse hs hx
  have h := pole hs hsr hr hu
  rw [he] at h
  apply le_trans (le_of_eq _) h
  apply (entry ((hasDerivAt_const x s).prodMk (hasDerivAt_id' x)) hs h1 hx _).unique
  apply (subuniformPhysicalScore_deriv hs hx).congr_of_eventuallyEq
  filter_upwards [Ioo_mem_nhds hx.1 hx.2] with y hy using snd_eq hs h1 hy

theorem expand (hs : 0 < s) (h1 : s < 1) (hx : x ∈ Ioo (0 : ℝ) 2) (a b : ℝ) :
    H (s,x) (a,b) (a,b) = hess s x * a^2 +
      2 * deriv (physicalFixedEndpointShapeScore s hs) x * a * b +
      H (s,x) (0,1) (0,1) * b^2 := by
  have he : (a,b) = a • ((1,0) : ℝ × ℝ) + b • ((0,1) : ℝ × ℝ) := by ext <;> simp
  have hsy : H (s,x) (1,0) (0,1) = H (s,x) (0,1) (1,0) :=
    (smooth hs h1 hx).isSymmSndFDerivAt (by simp) _ _
  rw [he]
  simp only [map_add,map_smul, add_apply,smul_apply,
    smul_eq_mul,hsy,pure hs h1 hx,mixed hs h1 hx]
  ring

private theorem absorb {k B M F G D d a b : ℝ} (hk : 0 < k) (hd : 0 < d)
    (hF : F ≤ M) (hG : |d * G| ≤ B) (hD : D ≤ -(2 * k) / d ^ 2) :
    F*a^2 + 2*G*a*b + D*b^2 ≤ (M+B^2/k)*a^2 - k*(b/d)^2 := by
  have h : 2*G*a*b ≤ B^2/k*a^2 + k*(b/d)^2 := by
    have h0 := mul_le_mul_of_nonneg_right (pow_le_pow_left₀ (abs_nonneg _) hG 2)
      (sq_nonneg a)
    rw [sq_abs] at h0
    have h1 := mul_le_mul_of_nonneg_right h0 (sq_nonneg d)
    have h2 := sq_nonneg (k*b-d^2*G*a)
    field_simp
    linarith only [h1,h2]
  have hD' : D*b^2 ≤ -(2*k)*(b/d)^2 := by
    apply (mul_le_mul_of_nonneg_right hD (sq_nonneg b)).trans_eq
    ring
  linarith only [h,hD',mul_le_mul_of_nonneg_right hF (sq_nonneg a)]

/-- One bound on every shape in a compact interval and every observation,
without a clearance condition. -/
theorem uniform_pole {p r : ℝ} (hp : 0 < p) (hr : r < 1) :
    ∃ C > 0, ∃ k > 0, ∀ t ∈ Icc p r, ∀ y ∈ Ioo (0 : ℝ) 2, ∀ a b : ℝ,
      H (t,y) (a,b) (a,b) ≤ C*a^2 - k*(b/nearestEdge y)^2 := by
  obtain ⟨M,hM,hm⟩ := hess_bound hp hr
  obtain ⟨B,hB,hb⟩ := uniform_shape_envelope hp hr
  let k := (1-r)/16
  have hk : 0 < k := by unfold k; linarith
  refine ⟨M+B^2/k,by positivity,k,hk,?_⟩
  intro t ht y hy a b
  have ht0 := hp.trans_le ht.1
  rw [expand ht0 (ht.2.trans_lt hr) hy]
  apply absorb hk (show 0 < nearestEdge y from lt_min hy.1 (sub_pos.mpr hy.2)) (hm _ ht _ hy).1
  · exact (le_add_of_nonneg_left (abs_nonneg _)).trans (hb _ ht ht0 y hy)
  rw [show 2*k = (1-r)/8 by unfold k; ring]
  exact spatial ht0 ht.2 hr hy

end Asymptotics.TukeyLambdaRegular.Joint
