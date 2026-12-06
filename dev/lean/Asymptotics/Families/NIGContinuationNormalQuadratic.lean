module

public import Asymptotics.Families.NIGContinuationJet
public import Asymptotics.Families.NIGContinuationNormalJointScore
public import Asymptotics.Face.StudentT
import all Asymptotics.Face.StudentT
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Real Filter Topology Asymptotics MeasureTheory ProbabilityTheory
open Asymptotics.NIGContinuationJet Asymptotics.NIGContinuationNormalJointScore
open Asymptotics.NIGBoundaryNormalSeam Asymptotics.NIGBoundaryNormalInformation
namespace Asymptotics.NIGContinuationNormalQuadratic

/-- Joint second-order log-likelihood coefficient in standardized
(c,v,A,B) displacements, including nuisance-shape cross terms. -/
noncomputable def quadratic (m v a b x : ℝ) :=
  -m^2/2-m*v*x-v^2*x^2/2+v^2/4
  -(m+v*x/2)*(a*3*(x^2-1)/2+b*(4*x^3-12*x)/8)
  +a^2*(3*x^2/4-x^4/2)
  +a*b*(3*x^3/2-3*x^5/8-3*x/8)
  +b^2*(3*x^4/8-x^6/16-3*x^2/16-3/16)

/-- A genuine two-derivative calculation for the full normal seam,
not an assumption of the expected Hessian identity. -/
theorem smooth_joint_jet (m v a b x : ℝ) :
    Jet (fun s ↦ smoothJoint m v a b s x)
      (-log (2*π)/2-x^2/2) (projection m v a b x) (2*quadratic m v a b x) := by
  let V (s : ℝ) := 1+v*s
  let A (s : ℝ) := a*s
  let B (s : ℝ) := b*s
  let Y (s : ℝ) := (x-m*s)/sqrt (V s)
  let y1 := -m-v*x/2
  let y2 := m*v+3*v^2*x/4
  have jV : Jet V 1 v 0 := by
    convert add (const 1) (mul (const v) identity) using 1 <;> norm_num [V] <;> ring
  have jA : Jet A 0 a 0 := by
    convert mul (const a) identity using 1 <;> norm_num [A] <;> ring
  have jB : Jet B 0 b 0 := by
    convert mul (const b) identity using 1 <;> norm_num [B] <;> ring
  have jY : Jet Y x y1 y2 := by
    have H := mul (sub (const x) (mul (const m) identity))
      (inv (sqrt jV (by norm_num)) (by norm_num))
    convert H using 1
    · funext s
      simp [Y,V,div_eq_mul_inv]
    all_goals norm_num [y1,y2] <;> ring
  let d1 := 2*a*x+b*x^2
  let d2 := 4*a*y1+2*a^2*x^2+4*b*x*y1
  have jD : Jet (fun s ↦ D (A s) (B s) (Y s)) 1 d1 d2 := by
    have H := add (mul (add (const 1) (mul jA jY)) (add (const 1) (mul jA jY)))
      (mul jB (mul jY jY))
    convert H using 1
    · funext s
      simp [D,pow_two]
    all_goals norm_num [d1,d2] <;> ring
  have jS := sqrt jD (by norm_num)
  have jDen := add (add jS (const 1)) (mul jA jY)
  have jR := mul (mul jY jY) (inv jDen (by norm_num))
  have jBes := mul (mul (const (3/8)) jB) (inv jS (by norm_num))
  have jBes2 := mul (mul (const (3/16)) (mul jB jB)) (inv jD (by norm_num))
  have jlogD := log jD (by norm_num)
  have jlogV := log jV (by norm_num)
  have H := sub (sub (add (sub (sub (const (-Real.log (2*π)/2))
    (mul (const (3/4)) jlogD)) jR) jBes) jBes2) (mul (const (1/2)) jlogV)
  convert H using 1
  · funext s
    unfold smoothJoint smoothSecond smoothLog
    simp only [A,B,Y,V]
    ring
  all_goals norm_num [projection,quadratic,d1,d2,y1,y2] <;> ring

/-- Joint pointwise second-order expansion, valid along all smooth-chart
rays. The NIG-specific Bessel error is separately uniform in the sample. -/
theorem smooth_joint_expansion (m v a b x : ℝ) :
    (fun s ↦ smoothJoint m v a b s x-(-log (2*π)/2-x^2/2)-
      projection m v a b x*s-quadratic m v a b x*s^2)
      =o[𝓝 (0:ℝ)] (fun s ↦ s^2) := by
  have H := expansion (smooth_joint_jet m v a b x)
  convert H using 1
  funext s
  ring

private noncomputable def quadPoly (m v a b : ℝ) : Polynomial ℝ :=
  Polynomial.monomial 0 (-m^2/2+v^2/4+3*m*a/2-3*b^2/16)+
  Polynomial.monomial 1 (-m*v+3*v*a/4+3*m*b/2-3*a*b/8)+
  Polynomial.monomial 2 (-v^2/2-3*m*a/2+3*v*b/4+3*a^2/4-3*b^2/16)+
  Polynomial.monomial 3 (-3*v*a/4-m*b/2+3*a*b/2)+
  Polynomial.monomial 4 (-v*b/4-a^2/2+3*b^2/8)+
  Polynomial.monomial 5 (-3*a*b/8)+Polynomial.monomial 6 (-b^2/16)

private theorem quadratic_eval (m v a b x : ℝ) :
    (quadPoly m v a b).eval x=quadratic m v a b x := by
  simp [quadPoly,quadratic]
  ring

theorem quadratic_integrable (m v a b : ℝ) :
    Integrable (quadratic m v a b) (gaussianReal 0 1) := by
  rw [show quadratic m v a b = fun x ↦ (quadPoly m v a b).eval x from
    funext fun x ↦ (quadratic_eval m v a b x).symm]
  exact Asymptotics.Face.StudentT.gaussian_poly_integrable _

/-- The full joint mean Hessian identity at the normal apex. This
averages the checked second-order coefficient, not a guessed Fisher
matrix or a formal density expansion. -/
theorem quadratic_mean (m v a b : ℝ) :
    (∫ x,quadratic m v a b x ∂gaussianReal 0 1)=
      -(m^2+v^2/2+3*a^2/2+3*b^2/8)/2 := by
  simp_rw [←quadratic_eval]
  change Asymptotics.Face.StudentT.Epoly (quadPoly m v a b)=_
  simp only [quadPoly,Asymptotics.Face.StudentT.Epoly_add,Asymptotics.Face.StudentT.Epoly_monomial]
  norm_num [Asymptotics.Face.StudentT.normalMgfFactor]
  ring

/-- Pointwise quadratic expansion for the actual normal-face density
on each strictly inward ray, including joint physical mean and variance. -/
theorem actual_joint_expansion (m v a b x : ℝ) (hb : 0<b) :
    (fun s ↦
      log (UnivariateML.NIGCollapse.density (alpha (a*s) (b*s)) (beta (a*s) (b*s))
        (delta (a*s) (b*s)) (y (a*s) (b*s) ((x-m*s)/sqrt (1+v*s))))-
      log (1+v*s)/2-(-log (2*π)/2-x^2/2)-
      projection m v a b x*s-quadratic m v a b x*s^2)
      =o[𝓝[>] (0:ℝ)] (fun s ↦ s^2) := by
  let F (s : ℝ) := log (UnivariateML.NIGCollapse.density (alpha (a*s) (b*s))
    (beta (a*s) (b*s)) (delta (a*s) (b*s))
    (y (a*s) (b*s) ((x-m*s)/sqrt (1+v*s))))-log (1+v*s)/2
  have hS := (smooth_joint_expansion m v a b x).mono (show 𝓝[>] (0:ℝ) ≤ 𝓝 0 from nhdsWithin_le_nhds)
  have hs : Tendsto (fun s : ℝ ↦ s) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have hT : Tendsto (fun s : ℝ ↦ T (a*s) (b*s)) (𝓝[>] 0) (𝓝 0) := by
    unfold T
    simpa using ((hs.const_mul a).pow 2).add (hs.const_mul b)
  have hsmall : ∀ᶠ s in 𝓝[>] (0:ℝ), T (a*s) (b*s)≤1 :=
    hT.eventually (Iic_mem_nhds (by norm_num))
  have hdiff : (fun s ↦ F s-smoothJoint m v a b s x) =o[𝓝[>] (0:ℝ)] (fun s ↦ s^2) := by
    apply (isLittleO_iff_tendsto' (by
      filter_upwards [self_mem_nhdsWithin] with s hs h
      exact ((pow_ne_zero 2 (show 0<s from hs).ne') h).elim)).2
    have hz : Tendsto (fun s : ℝ ↦ s*(a^2*s+b)^3) (𝓝[>] 0) (𝓝 0) := by
      have H := hs.mul (((hs.const_mul (a^2)).const_add b).pow 3)
      simpa [add_comm] using H
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (by simpa using hz.neg) hz
    · filter_upwards [self_mem_nhdsWithin,hsmall] with s hs hT
      have hsp : 0<s := hs
      have H := log_density_cubic (a:=a*s) (b:=b*s)
        (x:=(x-m*s)/sqrt (1+v*s)) (mul_pos hb hsp) hT
      have hE : F s-smoothJoint m v a b s x=
          log (UnivariateML.NIGCollapse.density (alpha (a*s) (b*s)) (beta (a*s) (b*s))
            (delta (a*s) (b*s)) (y (a*s) (b*s) ((x-m*s)/sqrt (1+v*s))))-
          smoothSecond (a*s) (b*s) ((x-m*s)/sqrt (1+v*s)) := by
        unfold F smoothJoint
        ring
      change -(s*(a^2*s+b)^3)≤(F s-smoothJoint m v a b s x)/s^2
      apply (le_div_iff₀ (pow_pos hsp 2)).mpr
      rw [hE]
      have he : (T (a*s) (b*s))^3=s^3*(a^2*s+b)^3 := by unfold T; ring
      rw [he] at H
      nlinarith only [(abs_le.mp H).1]
    · filter_upwards [self_mem_nhdsWithin,hsmall] with s hs hT
      have hsp : 0<s := hs
      have H := log_density_cubic (a:=a*s) (b:=b*s)
        (x:=(x-m*s)/sqrt (1+v*s)) (mul_pos hb hsp) hT
      have hE : F s-smoothJoint m v a b s x=
          log (UnivariateML.NIGCollapse.density (alpha (a*s) (b*s)) (beta (a*s) (b*s))
            (delta (a*s) (b*s)) (y (a*s) (b*s) ((x-m*s)/sqrt (1+v*s))))-
          smoothSecond (a*s) (b*s) ((x-m*s)/sqrt (1+v*s)) := by
        unfold F smoothJoint
        ring
      change (F s-smoothJoint m v a b s x)/s^2≤s*(a^2*s+b)^3
      apply (div_le_iff₀ (pow_pos hsp 2)).mpr
      rw [hE]
      have he : (T (a*s) (b*s))^3=s^3*(a^2*s+b)^3 := by unfold T; ring
      rw [he] at H
      nlinarith only [(abs_le.mp H).2]
  have H := hdiff.add hS
  convert H using 1
  funext s
  unfold F
  ring

#print axioms actual_joint_expansion
#print axioms quadratic_mean
#print axioms smooth_joint_jet
#print axioms smooth_joint_expansion
end Asymptotics.NIGContinuationNormalQuadratic
end
