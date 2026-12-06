module

public import Asymptotics.Families.LeftPGWInformation
import Mathlib.MeasureTheory.Integral.IntegralEqImproper

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace Matrix
namespace Asymptotics.LeftPGWMeanHessian
open LeftPGWHessian LeftPGWInformation
open PGW (e inner_e)
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "ν" => PGWGompertzFaceConfine.law (1,1,0)
local notation "R1" => InnerProductSpace.rankOne ℝ
@[fun_prop] theorem rankOne_continuousAt {X : Type*} [TopologicalSpace X] {p : X}
    {f g : X→V} (hf : ContinuousAt f p) (hg : ContinuousAt g p) :
    ContinuousAt (fun x ↦ R1 (f x) (g x)) p :=
  ((InnerProductSpace.rankOne ℝ).continuous.continuousAt.comp hf).clm_apply hg

theorem hessian_continuousOn (y : ℝ) : ContinuousOn (hessian y) domain := by
  intro p hp
  have hx := x_nonneg hp y
  have hq := Binet.logQuot_analytic (show -1<x y p by linarith)
  have h1 : ContinuousAt (deriv Binet.logQuot) (x y p) := hq.deriv.continuousAt
  have h2 : ContinuousAt (deriv (deriv Binet.logQuot)) (x y p) := hq.deriv.deriv.continuousAt
  have h0 : ContinuousAt Binet.logQuot (x y p) := hq.continuousAt
  have hX : Continuous (x y) := by unfold x t z; fun_prop
  have hQ : ContinuousAt (fun p ↦ Binet.logQuot (x y p)) p := h0.comp hX.continuousAt
  have hQ1 : ContinuousAt (fun p ↦ deriv Binet.logQuot (x y p)) p := h1.comp hX.continuousAt
  have hQ2 : ContinuousAt (fun p ↦ deriv (deriv Binet.logQuot) (x y p)) p := h2.comp hX.continuousAt
  have hden : 1+x y p≠0 := by linarith
  apply ContinuousAt.continuousWithinAt
  unfold hessian Hgrad HessH haa hab hbb hd he H
  have hT : Continuous (t y) := by unfold t z; fun_prop
  have hT' : ContinuousAt (t y) p := hT.continuousAt
  have hX' : ContinuousAt (x y) p := hX.continuousAt
  have hcoord (i : Fin 3) : ContinuousAt (fun p : V ↦ p i) p := (PiLp.continuous_apply 2 _ i).continuousAt
  have hden2 : (1+x y p)^2≠0 := pow_ne_zero 2 hden
  have hE (v : V) : Continuous (fun _ : V ↦ v) := continuous_const
  have hb := hp.1.ne'
  fun_prop (disch := assumption)

theorem hessian_continuous_y {p : V} (hp : p∈domain) :
    Continuous (fun y ↦ hessian y p) := by
  apply continuous_iff_continuousAt.mpr
  intro y
  have hx := x_nonneg hp y
  have hq := Binet.logQuot_analytic (show -1<x y p by linarith)
  have hX : Continuous (fun y ↦ x y p) := by unfold x t z; fun_prop
  have hQ : ContinuousAt (fun y ↦ Binet.logQuot (x y p)) y := hq.continuousAt.comp (f:=fun y ↦ x y p) hX.continuousAt
  have hQ1 : ContinuousAt (fun y ↦ deriv Binet.logQuot (x y p)) y := hq.deriv.continuousAt.comp (f:=fun y ↦ x y p) hX.continuousAt
  have hQ2 : ContinuousAt (fun y ↦ deriv (deriv Binet.logQuot) (x y p)) y := hq.deriv.deriv.continuousAt.comp (f:=fun y ↦ x y p) hX.continuousAt
  have hden : 1+x y p≠0 := by linarith
  unfold hessian Hgrad HessH haa hab hbb hd he H
  have hT : Continuous (fun y ↦ t y p) := by unfold t z; fun_prop
  have hT' : ContinuousAt (fun y ↦ t y p) y := hT.continuousAt
  have hX' : ContinuousAt (fun y ↦ x y p) y := hX.continuousAt
  have hden2 : (1+x y p)^2≠0 := pow_ne_zero 2 hden
  have hZ : Continuous zDir := by unfold zDir; fun_prop
  fun_prop (disch := assumption)

theorem hessian_integrable : Integrable (fun y ↦ hessian y truth) ν :=
  envelope_integrable.mono' (hessian_continuous_y truth_mem).aestronglyMeasurable
    (ae_of_all _ fun y ↦ envelope_bound y truth_mem (by norm_num [truth]) (by norm_num [truth])
      (by norm_num [truth]) (by norm_num [truth]))

theorem projection_integrable (v : V) :
    Integrable (fun y ↦ ⟪hessian y truth v,v⟫_ℝ) ν :=
  (innerSL ℝ v).integrable_comp ((ContinuousLinearMap.apply ℝ V v).integrable_comp hessian_integrable)
    |>.congr (ae_of_all _ fun y ↦ by change ⟪v,hessian y truth v⟫_ℝ=⟪hessian y truth v,v⟫_ℝ; exact real_inner_comm _ _)

theorem mean_quadratic_identity (v : V) :
    (∫ y,⟪hessian y truth v,v⟫_ℝ ∂ν) =
      -⟪Matrix.toEuclideanCLM (𝕜:=ℝ) information v,v⟫_ℝ := by
  let S (y : ℝ) := ⟪score y truth,v⟫_ℝ
  let D (y : ℝ) := ⟪hessian y truth v,v⟫_ℝ+S y^2
  have hSi : Integrable (fun y ↦ S y^2) ν :=
    (memLp_two_iff_integrable_sq (projection_memLp v).aestronglyMeasurable).mp (projection_memLp v)
  have hi : Integrable D ν := (projection_integrable v).add hSi
  have hdens : ν=volume.withDensity (fun y ↦ ENNReal.ofReal (LeftPGWScore.f y)) := by
    unfold PGWGompertzFaceConfine.law
    simp_rw [LeftPGWScore.standard_log,LeftPGWScore.f]
  have hfm : Measurable LeftPGWScore.f := by unfold LeftPGWScore.f; fun_prop
  have hfpos (y : ℝ) : 0≤LeftPGWScore.f y := by unfold LeftPGWScore.f; positivity
  have hvol : Integrable (fun y ↦ LeftPGWScore.f y*D y) := by
    rw [hdens,integrable_withDensity_iff_integrable_smul' hfm.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hi
    simpa only [ENNReal.toReal_ofReal (hfpos _),smul_eq_mul] using hi
  have hzero : (∫ y,D y ∂ν)=0 := by
    rw [hdens,integral_withDensity_eq_integral_toReal_smul hfm.ennreal_ofReal
      (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
    simp only [ENNReal.toReal_ofReal (hfpos _),smul_eq_mul]
    obtain ⟨hb,ht⟩ := transport2_tails v
    rw [integral_of_hasDerivAt_of_tendsto (second_density_transport v) hvol hb ht,sub_self]
  have h2 : (∫ y,S y^2 ∂ν)=⟪Matrix.toEuclideanCLM (𝕜:=ℝ) information v,v⟫_ℝ := by
    rw [← score_variance v]
    change (∫ y,S y^2 ∂ν)=Var[S;ν]
    rw [variance_eq_integral (projection_memLp v).aemeasurable]
    simp only [S,projection_centered v,sub_zero]
  unfold D at hzero
  rw [integral_add (projection_integrable v) hSi,h2] at hzero
  linarith

theorem hessian_symm (y : ℝ) (p u v : V) :
    ⟪hessian y p u,v⟫_ℝ=⟪hessian y p v,u⟫_ℝ := by
  simp only [hessian,HessH,ContinuousLinearMap.add_apply,ContinuousLinearMap.sub_apply,
    ContinuousLinearMap.smul_apply,InnerProductSpace.rankOne_apply,inner_add_left,inner_sub_left,
    real_inner_smul_left]
  ring

theorem mean_projection (u v : V) :
    ⟪(∫ y,hessian y truth ∂ν) u,v⟫_ℝ=(∫ y,⟪hessian y truth u,v⟫_ℝ ∂ν) := by
  let L : (V→L[ℝ] V)→L[ℝ] ℝ := (innerSL ℝ v).comp (ContinuousLinearMap.apply ℝ V u)
  have h := (L.integral_comp_comm hessian_integrable).symm
  change ⟪v,(∫ y,hessian y truth ∂ν) u⟫_ℝ=(∫ y,⟪v,hessian y truth u⟫_ℝ ∂ν) at h
  simpa only [real_inner_comm v] using h

theorem mean_hessian :
    (∫ y,hessian y truth ∂ν) = -Matrix.toEuclideanCLM (𝕜:=ℝ) information := by
  let H : V→L[ℝ] V := ∫ y,hessian y truth ∂ν
  let J := Matrix.toEuclideanCLM (𝕜:=ℝ) information
  have hd (v : V) : ⟪H v,v⟫_ℝ= -⟪J v,v⟫_ℝ := by rw [mean_projection]; exact mean_quadratic_identity v
  have hs (u v : V) : ⟪H u,v⟫_ℝ=⟪H v,u⟫_ℝ := by
    rw [mean_projection,mean_projection]
    simp_rw [hessian_symm _ _ u v]
  have hj (u v : V) : ⟪J u,v⟫_ℝ=⟪J v,u⟫_ℝ := by
    rw [real_inner_comm v (J u),real_inner_comm u (J v)]
    change ⟪v,Matrix.toEuclideanCLM (𝕜:=ℝ) information u⟫_ℝ=⟪u,Matrix.toEuclideanCLM (𝕜:=ℝ) information v⟫_ℝ
    rw [Matrix.inner_toEuclideanCLM,Matrix.inner_toEuclideanCLM]
    simp only [Matrix.mulVec,dotProduct,Finset.mul_sum]
    rw [Finset.sum_comm]
    apply Finset.sum_congr rfl
    intro i _
    apply Finset.sum_congr rfl
    intro j _
    have he : information i j=information j i := covariance_comm _ _
    rw [he]
    ring
  have hp (u v : V) : ⟪H u,v⟫_ℝ= -⟪J u,v⟫_ℝ := by
    have h := hd (u+v)
    rw [map_add,map_add,inner_add_left,inner_add_right,inner_add_right,
      inner_add_left,inner_add_right,inner_add_right] at h
    linarith only [h,hd u,hd v,hs u v,hj u v]
  change H= -J
  apply ContinuousLinearMap.ext
  intro u
  have h : ⟪H u+J u,H u+J u⟫_ℝ=0 := by
    rw [inner_add_left,hp]
    ring
  have he := inner_self_eq_zero.mp h
  exact eq_neg_of_add_eq_zero_left he

#print axioms mean_hessian
end Asymptotics.LeftPGWMeanHessian
