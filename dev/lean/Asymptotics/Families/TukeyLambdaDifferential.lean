module

public import Asymptotics.Families.TukeyLambdaBase
import all UnivariateML.Family.AE10TukeyLambda
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.InnerProductSpace.Calculus

set_option linter.style.header false

/-! # Implicit differentiation of the whole-line Tukey quantile -/
@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal InnerProductSpace
namespace Asymptotics.TukeyLambdaRegular

open UnivariateML.TLHeldScale (Q)
open UnivariateML.AE10TukeyLambda (interiorCDF interiorLogDensity)

noncomputable def probCoord (x : ℝ) (p : V) := interiorCDF (p 2,(x-p 0)/p 1)
noncomputable def jac (l u : ℝ) := u^(l-1)+(1-u)^(l-1)
noncomputable def jacU (l u : ℝ) := (l-1)*(u^(l-2)-(1-u)^(l-2))
noncomputable def jacL (l u : ℝ) := u^(l-1)*log u+(1-u)^(l-1)*log (1-u)
noncomputable def quantL (l u : ℝ) :=
  (u^l*log u-(1-u)^l*log (1-u)-Q l u)/l

theorem jac_pos {l u : ℝ} (hu : u∈Ioo (0:ℝ) 1) : 0<jac l u :=
  add_pos (rpow_pos_of_pos hu.1 _) (rpow_pos_of_pos (sub_pos.mpr hu.2) _)

theorem probCoord_fields {p : V} (hp : p∈domain) (x : ℝ) :
    probCoord x p∈Ioo 0 1 ∧ Q (p 2) (probCoord x p)=(x-p 0)/p 1 := by
  obtain ⟨u,hu,he⟩ := UnivariateML.TLHeldScale.nonpositive_quantile_surjective hp.2.2.le ((x-p 0)/p 1)
  have h : probCoord x p=u := UnivariateML.AE10TukeyLambda.interiorCDF_eq hu he
  rw [h]
  exact ⟨hu,he⟩

local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ)

theorem probCoord_analytic {p : V} (hp : p∈domain) (x : ℝ) :
    AnalyticAt ℝ (probCoord x) p := by
  obtain ⟨u,hu,he⟩ := UnivariateML.TLHeldScale.nonpositive_quantile_surjective hp.2.2.le ((x-p 0)/p 1)
  have h := UnivariateML.AE10TukeyLambda.analytic_CDF (l:=p 2) hu
  have he' : UnivariateML.AE4TukeyLambda.quantileExtended (p 2) u=(x-p 0)/p 1 := he
  rw [he'] at h
  have hj (i : Fin 3) : AnalyticAt ℝ (fun q : V ↦ q i) p := (pr i).analyticAt _
  have ha : AnalyticAt ℝ (fun q : V ↦ (q 2,(x-q 0)/q 1)) p := (hj 2).prod ((analyticAt_const.sub (hj 0)).div (hj 1) hp.1.ne')
  exact h.comp (f := fun q : V ↦ (q 2,(x-q 0)/q 1)) (x:=p) ha

theorem quantile_shape_deriv {l u : ℝ} (hl : l≠0) (hu : u∈Ioo (0:ℝ) 1) :
    HasDerivAt (fun v ↦ Q v u) (quantL l u) l := by
  have h := (((hasDerivAt_id l).const_rpow hu.1).sub
    ((hasDerivAt_id l).const_rpow (sub_pos.mpr hu.2))).div (hasDerivAt_id l) hl
  have he : (fun v ↦ (u^v-(1-u)^v)/v) =ᶠ[𝓝 l] fun v ↦ Q v u := by
    filter_upwards [eventually_ne_nhds hl] with v hv
    simp [Q,hv,UnivariateML.LocScaleTukeyLambda.quantile]
  apply (h.congr_of_eventuallyEq he.symm).congr_deriv
  simp [quantL,Q,hl,UnivariateML.LocScaleTukeyLambda.quantile]
  field_simp [hl] <;> ring

/-- Directional derivative of the quantile as a function of its two inputs. -/
theorem quantile_fderiv {l u : ℝ} (hl : l≠0) (hu : u∈Ioo (0:ℝ) 1) (v : ℝ×ℝ) :
    fderiv ℝ (fun w : ℝ×ℝ ↦ Q w.1 w.2) (l,u) v = quantL l u*v.1+jac l u*v.2 := by
  have hA : AnalyticAt ℝ (fun w : ℝ×ℝ ↦ Q w.1 w.2) (l,u) :=
    UnivariateML.AE4TukeyLambda.quantileExtended_analytic l u hu
  let D := fderiv ℝ (fun w : ℝ×ℝ ↦ Q w.1 w.2) (l,u)
  have hd : HasFDerivAt (fun w : ℝ×ℝ ↦ Q w.1 w.2) D (l,u) := hA.differentiableAt.hasFDerivAt
  have h₁ : D (1,0)=quantL l u := by
    have hpath : HasDerivAt (fun z : ℝ ↦ (z,u)) ((1,0):ℝ×ℝ) l :=
      (hasDerivAt_id l).prodMk (hasDerivAt_const l u)
    have hh : HasDerivAt (fun z ↦ Q z u) (D (1,0)) l :=
      hd.comp_hasDerivAt_of_eq l hpath rfl
    exact hh.unique (quantile_shape_deriv hl hu)
  have h₂ : D (0,1)=jac l u := by
    have hpath : HasDerivAt (fun z : ℝ ↦ (l,z)) ((0,1):ℝ×ℝ) u :=
      (hasDerivAt_const u l).prodMk (hasDerivAt_id u)
    exact (hA.differentiableAt.hasFDerivAt.comp_hasDerivAt u hpath).unique
      (UnivariateML.AE10TukeyLambda.quantile_deriv hu)
  change D v=_
  rw [show v=v.1 • ((1,0):ℝ×ℝ)+v.2 • ((0,1):ℝ×ℝ) by ext <;> simp,
    map_add,map_smul,map_smul,h₁,h₂]
  simp [smul_eq_mul]
  ring

/-- Implicit derivative in the reported coordinates. -/
theorem probCoord_fderiv {p : V} (hp : p∈domain) (x : ℝ) (v : V) :
    fderiv ℝ (probCoord x) p v =
      (-v 0/p 1 - (x-p 0)/p 1^2*v 1 - quantL (p 2) (probCoord x p)*v 2) /
        jac (p 2) (probCoord x p) := by
  let u := probCoord x p
  have hu : u∈Ioo 0 1 := (probCoord_fields hp x).1
  have hA : AnalyticAt ℝ (fun w : ℝ×ℝ ↦ Q w.1 w.2) (p 2,u) :=
    UnivariateML.AE4TukeyLambda.quantileExtended_analytic _ _ hu
  have hB := (pr 2).hasFDerivAt.prodMk (probCoord_analytic hp x).differentiableAt.hasFDerivAt
  have hC := hA.differentiableAt.hasFDerivAt.comp p hB
  have he : (fun q : V ↦ Q (q 2) (probCoord x q)) =ᶠ[𝓝 p] fun q ↦ (x-q 0)/q 1 := by
    filter_upwards [domain_open.mem_nhds hp] with q hq
    exact (probCoord_fields hq x).2
  let path (t : ℝ) := p+t • v
  have hpath : HasDerivAt path v 0 := by
    simpa [path,one_smul] using ((hasDerivAt_id (0:ℝ)).smul_const v).const_add p
  have hzero : path 0=p := by simp [path]
  have hC' : HasFDerivAt (fun q : V ↦ (x-q 0)/q 1)
      (fderiv ℝ (fun w : ℝ×ℝ ↦ Q w.1 w.2) (p 2,u) ∘L
        ((pr 2).prod (fderiv ℝ (probCoord x) p))) (path 0) := by
    rw [hzero]
    exact hC.congr_of_eventuallyEq he.symm
  have h0 := ((pr 0).hasFDerivAt (x:=path 0)).comp_hasDerivAt 0 hpath
  have h1 := ((pr 1).hasFDerivAt (x:=path 0)).comp_hasDerivAt 0 hpath
  have hD := (h0.const_sub x).div h1 (by simp only [Function.comp_apply,hzero]; exact hp.1.ne')
  have hEq := (hC'.comp_hasDerivAt 0 hpath).unique hD
  simp only [Function.comp_apply,hzero] at hEq
  change fderiv ℝ (fun w : ℝ×ℝ ↦ Q w.1 w.2) (p 2,u)
    (v 2,fderiv ℝ (probCoord x) p v) =
      ((-(v 0))*p 1-(x-p 0)*v 1)/(p 1)^2 at hEq
  rw [quantile_fderiv hp.2.2.ne hu] at hEq
  apply (eq_div_iff (jac_pos hu).ne').mpr
  change fderiv ℝ (probCoord x) p v*jac (p 2) u=_
  field_simp [hp.1.ne'] at hEq ⊢
  nlinarith only [hEq]

theorem log_fderiv_apply {p : V} (hp : p∈domain) (x : ℝ) (v : V) :
    fderiv ℝ (logDensity x) p v =
      -v 1/p 1 -
        (jacL (p 2) (probCoord x p)*v 2+
          jacU (p 2) (probCoord x p)*fderiv ℝ (probCoord x) p v) /
          jac (p 2) (probCoord x p) := by
  let path (t : ℝ) := p+t • v
  have hpath : HasDerivAt path v 0 := by
    simpa [path,one_smul] using ((hasDerivAt_id (0:ℝ)).smul_const v).const_add p
  have hzero : path 0=p := by simp [path]
  let u := probCoord x p
  have hu : u∈Ioo 0 1 := (probCoord_fields hp x).1
  have hp' : path 0∈domain := hzero.symm ▸ hp
  have hU : HasDerivAt (fun t ↦ probCoord x (path t))
      (fderiv ℝ (probCoord x) p v) 0 := by
    have hd : HasFDerivAt (probCoord x) (fderiv ℝ (probCoord x) p) (path 0) := by
      rw [hzero]
      exact (probCoord_analytic hp x).differentiableAt.hasFDerivAt
    exact hd.comp_hasDerivAt 0 hpath
  have hL : HasDerivAt (fun t ↦ path t 2-1) (v 2) 0 :=
    (((pr 2).hasFDerivAt (x:=path 0)).comp_hasDerivAt 0 hpath).sub_const 1
  have h1 : HasDerivAt (fun t ↦ path t 1) (v 1) 0 :=
    ((pr 1).hasFDerivAt (x:=path 0)).comp_hasDerivAt 0 hpath
  have hu' : 0<probCoord x (path 0) := by rw [hzero]; exact hu.1
  have hv' : 0<1-probCoord x (path 0) := by rw [hzero]; exact sub_pos.mpr hu.2
  have hJ := (hU.rpow hL hu').add ((hU.const_sub 1).rpow hL hv')
  have hJ' : HasDerivAt (fun t ↦ jac (path t 2) (probCoord x (path t)))
      (jacL (p 2) u*v 2+jacU (p 2) u*fderiv ℝ (probCoord x) p v) 0 := by
    apply hJ.congr_deriv
    simp only [hzero,jacL,jacU,u]
    ring
  have hlog := (h1.log (by rw [hzero]; exact hp.1.ne')).neg.sub
    (hJ'.log (by rw [hzero]; exact (jac_pos hu).ne'))
  have hh : HasDerivAt (fun t ↦ logDensity x (path t))
      (fderiv ℝ (logDensity x) p v) 0 := by
    have hd : HasFDerivAt (logDensity x) (fderiv ℝ (logDensity x) p) (path 0) := by
      rw [hzero]
      exact (log_analytic hp x).differentiableAt.hasFDerivAt
    exact hd.comp_hasDerivAt 0 hpath
  have heq := hh.unique hlog
  simpa [hzero,u,neg_div] using heq

noncomputable def scoreCoord (x : ℝ) (p : V) (i : Fin 3) : ℝ :=
  let u := probCoord x p
  let J := jac (p 2) u
  let U := jacU (p 2) u
  let L := jacL (p 2) u
  ![U/(p 1*J^2), -1/p 1+U*(x-p 0)/(p 1^2*J^2),
      -L/J+U*quantL (p 2) u/J^2] i

noncomputable def gradient (x : ℝ) (p : V) : V := WithLp.toLp 2 (scoreCoord x p)

theorem log_deriv {p : V} (hp : p∈domain) (x : ℝ) :
    HasFDerivAt (logDensity x) (innerSL ℝ (gradient x p)) p := by
  apply (log_analytic hp x).differentiableAt.hasFDerivAt.congr_fderiv
  ext v
  rw [log_fderiv_apply hp,probCoord_fderiv hp]
  have hJ := jac_pos (l:=p 2) (probCoord_fields hp x).1
  simp [innerSL_apply_apply,gradient,PiLp.inner_apply,Fin.sum_univ_three,scoreCoord]
  field_simp [hJ.ne',hp.1.ne']
  ring

end Asymptotics.TukeyLambdaRegular
