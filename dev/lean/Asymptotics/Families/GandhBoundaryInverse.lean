module

public import Asymptotics.Families.GandhTailInformation
import Mathlib.Analysis.Calculus.ContDiff.Operations
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import all Asymptotics.Families.GandhTailModel
import Mathlib.Analysis.Calculus.FDeriv.OfCompLeft
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

/-!
# Differentiation on feasible Tukey parameter sets

The derivatives are taken within the set of coefficients for which
the observation is in support. This includes a nonnegative tail,
including zero, with no assumption of fixed support.

## Deviations

The derivative formulas are used on segments where the observation
remains strictly inside the support.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport

open Asymptotics.GandhTail

namespace Asymptotics.GandhBoundary

noncomputable section

variable {p q u v : E} {g x z : ℝ}

def feasible (g x : ℝ) := {u : E | pack u ∈ D ∧ x ∈ range (Q g (pack u))}

theorem jpos (g z : ℝ) (hu : pack u ∈ D) : 0 < J g (u 2) z :=
  add_pos_of_pos_of_nonneg (exp_pos _) (mul_nonneg hu.2 ((Gandh.regular g).monoP _))

theorem dz_within (hu : u ∈ feasible g x) :
    HasFDerivWithinAt (Z g x) (dZ g (Z g x u) u) (feasible g x) u := by
  let z := Z g x u
  let A := ContinuousLinearMap.fst ℝ E ℝ
  let C := ContinuousLinearMap.snd ℝ E ℝ
  let F := fun r : E × ℝ ↦ (r.1,Q g (pack r.1) r.2)
  let G := fun v : E ↦ (v,Z g x v)
  have hc : ContinuousWithinAt G (feasible g x) u := by
    have ht : ContinuousWithinAt (Z g x) (feasible g x) u :=
      (joint_inv hu.1 hu.2).comp (x := u) (f := fun v : E ↦ (x,pack v))
        ((continuous_const.prodMk cont_pack).continuousWithinAt) (fun _ h ↦ ⟨trivial,h.1⟩)
    exact continuousWithinAt_id.prodMk ht
  have h0 := ((pr 0).comp A).hasFDerivAt (x := G u)
  have h1 := ((pr 1).comp A).hasFDerivAt (x := G u)
  have h2 := ((pr 2).comp A).hasFDerivAt (x := G u)
  have hz := C.hasFDerivAt (x := G u)
  have hB := (Gandh.deriv_B g z).comp_hasFDerivAt (G u) hz
  have hL := (Gandh.deriv_L g z).comp_hasFDerivAt (G u) hz
  have hf := (A.hasFDerivAt (x := G u)).prodMk
    (h0.add ((h1.mul ((h2.mul hL).exp)).mul hB))
  let R : E × ℝ →L[ℝ] E × ℝ := A.prod ((dZ g z u).comp A +
    (jac (Gandh.shape g) (u 1) (u 2) z)⁻¹ • C)
  have he : F ∘ G =ᶠ[𝓝[feasible g x] u] (fun v ↦ (v,x)) := by
    filter_upwards [self_mem_nhdsWithin] with v hv
    exact Prod.ext rfl (eval_inv hv.2)
  have hD := HasFDerivWithinAt.of_comp_of_leftInverse (f := F) (f'symm := R)
    (t := univ) (by rw [nhdsWithin_univ]; exact hc) hf.hasFDerivWithinAt
    ((hasFDerivAt_id u).prodMk (hasFDerivAt_const x u)).hasFDerivWithinAt he
  have hs : 0 < u 1 := hu.1.1
  have hj := jpos g z hu.1
  have l := hD (by
    rintro ⟨v,a⟩
    refine Prod.ext rfl ?_
    simp only [R,ContinuousLinearMap.prod_apply,add_apply,
      ContinuousLinearMap.comp_apply,smul_apply,smul_eq_mul,dZ_apply]
    rw [show jac (Gandh.shape g) (u 1) (u 2) z = u 1 * exp (u 2 * (z^2/2)) * J g (u 2) z from rfl]
    simp [A,C,G,pr,Gandh.shape,z,exp_neg]
    dsimp only [z] at hj
    field_simp
    unfold J B
    simp only [Gandh.shape]
    ring) hu
  have h := C.hasFDerivAt.comp_hasFDerivWithinAt u l
  refine h.congr_fderiv ?_
  ext v
  simp [R,A,C,z]

theorem ell_feasible (hu : u ∈ feasible g x) :
    ell g x u = -((Z g x u)^2/2) - log (u 1) - u 2 * ((Z g x u)^2/2) -
      log (J g (u 2) (Z g x u)) := by
  have hs : 0 < u 1 := hu.1.1
  have h : GandhTail.pdf g x (pack u) =
      exp (score (Gandh.shape g) (u 1) (u 2) (Z g x u)) := by
    rw [GandhTail.pdf,ite_eq_left hu.2]
    rfl
  rw [ell,h,log_exp,score,show jac (Gandh.shape g) (u 1) (u 2) (Z g x u) =
    u 1 * exp (u 2 * ((Z g x u)^2/2)) * J g (u 2) (Z g x u) from rfl,
    log_mul (mul_pos hs (exp_pos _)).ne' (jpos _ _ hu.1).ne',
    log_mul hs.ne' (exp_pos _).ne',log_exp]
  ring

theorem ell_within (hu : u ∈ feasible g x) :
    HasFDerivWithinAt (ell g x) (innerSL ℝ (grad g x u)) (feasible g x) u := by
  rw [dual_grad]
  have h1 := (pr 1).hasFDerivAt.hasFDerivWithinAt (s := feasible g x) (x := u)
  have h2 := (pr 2).hasFDerivAt.hasFDerivWithinAt (s := feasible g x) (x := u)
  have hz := dz_within hu
  have hb := (Gandh.deriv_B g (Z g x u)).comp_hasFDerivWithinAt u hz
  have hl := (Gandh.deriv_L g (Z g x u)).comp_hasFDerivWithinAt u hz
  have hg := ((hasFDerivAt_const g u).hasFDerivWithinAt.mul hz).exp
  have hj := hg.add (h2.mul (hz.mul hb))
  have h := ((hl.neg.sub (h1.log hu.1.1.ne')).sub
    (h2.mul hl)).sub (hj.log (jpos g _ hu.1).ne')
  refine (h.congr_fderiv ?_).congr (fun _ h ↦ ell_feasible h) (ell_feasible hu)
  · ext v
    simp [du,GandhTail.slope,directH,jz,pr,Gandh.shape,J,B]
    ring



def S (g : ℝ) (w : E × ℝ) : E :=
  (InnerProductSpace.toDual ℝ E).symm (du g w.2 w.1)

def T (g : ℝ) (w : E × ℝ) : E →L[ℝ] E :=
  (fderiv ℝ (S g) w).comp ((ContinuousLinearMap.id ℝ E).prod (dZ g w.2 w.1))

theorem base_smooth (g : ℝ) : ContDiff ℝ 1 (B g) := by
  unfold B Gandh.shape
  change ContDiff ℝ 1 (Gandh.base g)
  by_cases h : g = 0
  · rw [h,show Gandh.base 0 = id by ext; simp [Gandh.base]]
    exact contDiff_id
  · have he : Gandh.base g = fun y ↦ (exp (g*y)-1)/g := by
      funext y
      simp [Gandh.base,h]
    rw [he]
    fun_prop

theorem coord_smooth (i : Fin 3) :
    ContDiff ℝ 1 (fun w : E × ℝ ↦ w.1 i) :=
  (pr i).contDiff.comp contDiff_fst

theorem j_smooth (g : ℝ) : ContDiff ℝ 1 (fun w : E × ℝ ↦ J g (w.1 2) w.2) := by
  have ht := coord_smooth 2
  have hb := base_smooth g
  unfold J
  fun_prop

theorem dz_smooth (hu : pack u ∈ D) (g z : ℝ) :
    ContDiffAt ℝ 1 (fun w : E × ℝ ↦ dZ g w.2 w.1) (u,z) := by
  have ht := (coord_smooth 2).contDiffAt (x := (u,z))
  have hb := ((base_smooth g).comp (show ContDiff ℝ 1 (Prod.snd : E × ℝ → ℝ) from
    contDiff_snd)).contDiffAt (x := (u,z))
  have hj := (j_smooth g).contDiffAt.inv (x := (u,z)) (jpos g z hu).ne'
  have hs := (coord_smooth 1).contDiffAt.inv (x := (u,z)) (show 0 < u 1 from hu.1).ne'
  have hy : ContDiffAt ℝ 1 Prod.snd (u,z) := contDiffAt_snd
  have hl := (hy.pow 2).div_const 2
  exact hj.neg.smul (((((ht.mul hl).neg.exp.mul hs).smul contDiffAt_const).add
    ((hb.mul hs).smul contDiffAt_const)).add ((hl.mul hb).smul contDiffAt_const))

theorem S_smooth (hu : pack u ∈ D) (g z : ℝ) : ContDiffAt ℝ 1 (S g) (u,z) := by
  have ht := (coord_smooth 2).contDiffAt (x := (u,z))
  have hb := ((base_smooth g).comp (contDiff_snd (E := E) (F := ℝ))).contDiffAt (x := (u,z))
  have hj := (j_smooth g).contDiffAt.inv (x := (u,z)) (jpos g z hu).ne'
  have hs := (coord_smooth 1).contDiffAt.inv (x := (u,z)) (show 0 < u 1 from hu.1).ne'
  have hy : ContDiffAt ℝ 1 Prod.snd (u,z) := contDiffAt_snd
  have hl := (hy.pow 2).div_const 2
  have hz := dz_smooth hu g z
  apply (InnerProductSpace.toDual ℝ E).symm.toContinuousLinearEquiv.contDiff.contDiffAt.comp
    (f := fun w : E × ℝ ↦ du g w.2 w.1) (u,z)
  have he := ((contDiffAt_const (c := g)).mul hy).exp
  have hjz := ((contDiffAt_const (c := g)).mul he).add (ht.mul (hb.add (hy.mul he)))
  have h₁ := ((((contDiffAt_const (c := (1:ℝ))).add ht).mul hy).add (hjz.mul hj)).neg
  have h₂ := (hl.add ((hy.mul hb).mul hj)).neg
  exact (((h₁.smul hz).add (hs.neg.smul contDiffAt_const)).add (h₂.smul contDiffAt_const))

theorem T_cont (hu : pack u ∈ D) (g z : ℝ) : ContinuousAt (T g) (u,z) :=
  ((S_smooth hu g z).continuousAt_fderiv (by norm_num)).clm_comp
    ((ContinuousLinearMap.prodL (𝕜 := ℝ) (E := E) (F := E) (G := ℝ) ℝ).continuousAt.comp
      (f := fun w : E × ℝ ↦ (ContinuousLinearMap.id ℝ E,dZ g w.2 w.1)) (x := (u,z))
      (continuousAt_const.prodMk (dz_smooth hu g z).continuousAt))

theorem grad_within (hu : u ∈ feasible g x) :
    HasFDerivWithinAt (grad g x) (T g (u,Z g x u)) (feasible g x) u := by
  have he := ((S_smooth hu.1 g (Z g x u)).differentiableAt (by norm_num)).hasFDerivAt
  exact he.comp_hasFDerivWithinAt u
    ((hasFDerivAt_id u).hasFDerivWithinAt.prodMk (dz_within hu))

theorem T_interior (hu : u ∈ O) (g x : ℝ) : H g x u = T g (u,Z g x u) := by
  have he := ((S_smooth (pack_mem hu) g (Z g x u)).differentiableAt
    (by norm_num)).hasFDerivAt
  exact (he.comp u ((hasFDerivAt_id u).prodMk (deriv_Z hu g x))).fderiv

theorem S_at (hu : pack u ∈ D) (g z : ℝ) : grad g (Q g (pack u) z) u = S g (u,z) := by
  rw [grad,Z,inv_eval hu]
  rfl

theorem T_at (hu : u ∈ O) (g z : ℝ) : H g (Q g (pack u) z) u = T g (u,z) := by
  rw [T_interior hu,Z,inv_eval (pack_mem hu)]

end
end Asymptotics.GandhBoundary
end
