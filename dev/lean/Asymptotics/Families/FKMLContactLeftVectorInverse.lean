module

public import Asymptotics.Families.FKMLRegularLikelihood
import all Asymptotics.Families.FKMLRegularLikelihood
import all Asymptotics.Families.FKMLGlobalUSC
import Mathlib.Tactic

set_option linter.style.header false

/-! # An analytic inverse for the FKML probability ratio near contact, issue #142

Write the fitted probability as p times a ratio near one. After dividing
the quantile equation by p, the term p raised to the shape increment is
analytic in a separate coordinate representing that increment times log p.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLContact.Vector

abbrev Box := (EuclideanSpace ℝ (Fin 3) × ℝ) × ℝ

def factor (b u : ℝ) :=
  dslope Real.log 1 (1-u) * dslope Real.exp 0 (log (1-u)*b)

theorem factor_zero (b : ℝ) : factor b 0 = 1 := by
  simp [factor,dslope_same,Real.deriv_log,Real.deriv_exp]

theorem factor_eq (b : ℝ) {u : ℝ} (hu : u < 1) : u*factor b u = tail b (1-u) := by
  rw [factor,tail_eq _ (sub_pos.mpr hu),← mul_assoc]
  congr 1
  by_cases h : u = 0
  · simp [h]
  rw [dslope_of_ne _ (by intro he; apply h; linarith),slope_def_field,log_one,sub_zero]
  rw [show 1-u-1 = -u by ring]
  field_simp

private theorem factor_analytic {E : Type*} [NormedAddCommGroup E] [NormedSpace ℝ E]
    {f g : E → ℝ} {x : E} (hf : AnalyticAt ℝ f x) (hg : AnalyticAt ℝ g x)
    (hx : g x = 0) : AnalyticAt ℝ (fun y ↦ factor (f y) (g y)) x := by
  have hr : AnalyticAt ℝ (fun y ↦ 1-g y) x := analyticAt_const.sub hg
  have hl := analyticAt_log (show 0 < 1-g x by simp [hx])
  exact ((hl.dslope 1).comp (x:=x) (f:=fun y ↦ 1-g y) hr).mul ((analyticAt_rexp.dslope 0).comp ((hl.comp (x:=x) (f:=fun y ↦ 1-g y) hr).mul hf))

def ratioEq (t : ℝ) (z : Box) (y : ℝ) :=
  (1+z.1.1 0)*(exp z.1.2 * (1+y)^(1+z.1.1 1)/(1+z.1.1 1) +
    (1+y)*factor (t+z.1.1 2) (z.2*(1+y))) - (1+factor t z.2)

private theorem ratio_zero (t y : ℝ) : ratioEq t 0 y = 2*y := by
  simp [ratioEq,factor_zero]
  ring

local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)

theorem box_coord (i : Fin 3) : AnalyticAt ℝ (fun z : Box ↦ z.1.1 i) 0 :=
  ((pr i).analyticAt _).comp (x := 0) (analyticAt_fst.comp analyticAt_fst)

private theorem ratio_analytic (t : ℝ) :
    AnalyticAt ℝ (fun z : Box × ℝ ↦ ratioEq t z.1 z.2) (0,0) := by
  have hc (i : Fin 3) : AnalyticAt ℝ (fun z : Box × ℝ ↦ z.1.1.1 i) (0,0) :=
    (box_coord i).comp (x:=((0:Box),(0:ℝ))) (f:=Prod.fst) analyticAt_fst
  have hw : AnalyticAt ℝ (fun z : Box × ℝ ↦ z.1.1.2) (0,0) :=
    analyticAt_snd.comp (analyticAt_fst.comp analyticAt_fst)
  have hp : AnalyticAt ℝ (fun z : Box × ℝ ↦ z.1.2) (0,0) := analyticAt_snd.comp analyticAt_fst
  have hy : AnalyticAt ℝ (fun z : Box × ℝ ↦ 1+z.2) (0,0) := analyticAt_const.add analyticAt_snd
  have ha : AnalyticAt ℝ (fun z : Box × ℝ ↦ 1+z.1.1.1 1) (0,0) :=
    analyticAt_const.add (hc 1)
  exact ((analyticAt_const.add (hc 0)).mul
    (((hw.rexp'.mul (pow_analytic hy ha (by norm_num))).div ha (by simp)).add
      (hy.mul (factor_analytic (analyticAt_const.add (hc 2)) (hp.mul hy) (by simp))))).sub
    (analyticAt_const.add (factor_analytic analyticAt_const hp rfl))

open ContinuousLinearMap in
theorem ratio_inverse (t : ℝ) :
    ∃ G : Box → ℝ, AnalyticAt ℝ G 0 ∧ G 0 = 0 ∧ ∀ᶠ z in 𝓝 (0:Box), ratioEq t z (G z) = 0 := by
  let a : Box × ℝ := (0,0)
  let Q := fun z : Box × ℝ ↦ ratioEq t z.1 z.2
  let F := fun z : Box × ℝ ↦ (z.1,Q z)
  have hQ : AnalyticAt ℝ Q a := ratio_analytic t
  have hF : AnalyticAt ℝ F a := analyticAt_fst.prod hQ
  let A := (fst ℝ Box ℝ).prod (fderiv ℝ Q a)
  have hFA : HasStrictFDerivAt F A a := (fst ℝ Box ℝ).hasStrictFDerivAt.prodMk
    hQ.hasStrictFDerivAt
  have hc : 0 < fderiv ℝ Q a (0,1) := by
    have hpath : HasDerivAt (fun u : ℝ ↦ ((0:Box),u)) (0,1) 0 :=
      (hasDerivAt_const _ _).prodMk (hasDerivAt_id _)
    have hd : HasDerivAt (fun y : ℝ ↦ 2*y) (fderiv ℝ Q a (0,1)) 0 := by
      simpa [Function.comp_def,Q,ratio_zero] using
        hQ.differentiableAt.hasFDerivAt.comp_hasDerivAt 0 hpath
    rw [hd.unique ((hasDerivAt_id' (0:ℝ)).const_mul 2)]
    norm_num
  have hinj : A.ker = ⊥ := by
    apply LinearMap.ker_eq_bot'.mpr
    intro z hz
    change (z.1, fderiv ℝ Q a z) = (0, 0) at hz
    have h₁ : z.1 = 0 := congrArg Prod.fst hz
    have h₂ : fderiv ℝ Q a z = 0 := congrArg Prod.snd hz
    have hz' : z = z.2 • ((0, 1) : Box × ℝ) := by ext <;> simp [h₁]
    rw [hz', map_smul, smul_eq_mul] at h₂
    exact Prod.ext h₁ ((mul_eq_zero.mp h₂).resolve_right hc.ne')
  have hsurj : A.range = ⊤ :=
    LinearMap.range_eq_top.mpr (LinearMap.injective_iff_surjective.mp
      (LinearMap.ker_eq_bot.mp hinj))
  let e := ContinuousLinearEquiv.ofBijective A hinj hsurj
  have he : HasStrictFDerivAt F (e : _ →L[ℝ] _) a := by
    simpa only [e, ContinuousLinearEquiv.coe_ofBijective] using hFA
  let R := he.toOpenPartialHomeomorph F
  have ha : a ∈ R.source := he.mem_toOpenPartialHomeomorph_source
  have hR : AnalyticAt ℝ R.symm (F a) := R.analyticAt_symm' ha hF he.hasFDerivAt.fderiv
  let j : Box → Box × ℝ := fun z ↦ (z,0)
  have hj : AnalyticAt ℝ j 0 := analyticAt_id.prod analyticAt_const
  have heq : j 0 = F a := by simp [j,F,a,Q,ratio_zero]
  rw [← heq] at hR
  let G := fun z ↦ (R.symm (j z)).2
  have hg : AnalyticAt ℝ G 0 := analyticAt_snd.comp (hR.comp (x:=0) (f:=j) hj)
  have hz : G 0 = 0 := congrArg Prod.snd (show R.symm (j 0) = a by rw [heq]; exact R.left_inv ha)
  refine ⟨G,hg,hz,?_⟩
  have hr : j 0 ∈ R.target := heq.symm ▸ R.mapsTo ha
  filter_upwards [hj.continuousAt.eventually (R.open_target.mem_nhds hr)] with z hh
  have hEq : F (R.symm (j z)) = j z := R.right_inv hh
  have h₁ : (R.symm (j z)).1 = z := congrArg Prod.fst hEq
  have h₂ : ratioEq t ((R.symm (j z)).1) (G z) = 0 := congrArg Prod.snd hEq
  rwa [h₁] at h₂

end Asymptotics.FKMLContact.Vector
