module

public import Asymptotics.Families.LeftEWCoreEnvelope

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped InnerProductSpace Matrix
namespace Asymptotics.LeftEWMeanHessian
open ExpWeibullInverseFace LeftEWCoreHessian LeftEWCoreMean LeftEWCoreEnvelope
open PGW (e inner_e)
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

theorem expQ_cont : Continuous expQ :=
  continuous_iff_continuousAt.mpr fun x ↦ (expQ_analytic x).continuousAt
theorem expQ_deriv_cont : Continuous (deriv expQ) :=
  continuous_iff_continuousAt.mpr fun x ↦ (expQ_analytic x).deriv.continuousAt
theorem expQ_second_cont : Continuous (deriv (deriv expQ)) :=
  continuous_iff_continuousAt.mpr fun x ↦ (expQ_analytic x).deriv.deriv.continuousAt

theorem hessian_continuousOn (y : ℝ) : ContinuousOn (hessian y) domain := by
  intro p hp
  have hb : p 0≠0 := hp.1.ne'
  have h1 := expQ_cont
  have h2 := expQ_deriv_cont
  have h3 := expQ_second_cont
  apply ContinuousAt.continuousWithinAt
  unfold hessian wHess wGrad zGrad x w phase
  fun_prop (disch := assumption)

theorem hessian_continuous_y (p : V) : Continuous (fun y ↦ hessian y p) := by
  have h1 := expQ_cont
  have h2 := expQ_deriv_cont
  have h3 := expQ_second_cont
  apply continuous_iff_continuousAt.mpr
  intro y
  unfold hessian wHess wGrad zGrad x w phase
  fun_prop

theorem hessian_integrable {k : ℝ} (hk : 0<k) (m : ℝ) :
    Integrable (fun y ↦ hessian y (truth k m)) (law (truth k m)) :=
  (envelope_integrable hk m).mono' (hessian_continuous_y _).aestronglyMeasurable
    (ae_of_all _ fun y ↦ local_hessian_bound hk m y (truth_mem hk m) (by simp [(radius_pos hk).le]))

theorem projection_integrable {k : ℝ} (hk : 0<k) (m : ℝ) (v : V) :
    Integrable (fun y ↦ ⟪hessian y (truth k m) v,v⟫_ℝ) (law (truth k m)) :=
  (innerSL ℝ v).integrable_comp ((ContinuousLinearMap.apply ℝ V v).integrable_comp (hessian_integrable hk m))
    |>.congr (ae_of_all _ fun y ↦ by change ⟪v,hessian y (truth k m) v⟫_ℝ=⟪hessian y (truth k m) v,v⟫_ℝ; exact real_inner_comm _ _)

theorem mean_quadratic_identity {k : ℝ} (hk : 0<k) (m : ℝ) (v : V) :
    (∫ y,⟪hessian y (truth k m) v,v⟫_ℝ ∂law (truth k m)) =
      -⟪op (information k m) v,v⟫_ℝ := by
  letI := law_probability (truth_mem hk m)
  let S (y : ℝ) := ⟪faceScore k m y,v⟫_ℝ
  let D (y : ℝ) := ⟪hessian y (truth k m) v,v⟫_ℝ+S y^2
  have hSi : Integrable (fun y ↦ S y^2) (law (truth k m)) :=
    (memLp_two_iff_integrable_sq (score_projection_memLp hk m v).aestronglyMeasurable).mp (score_projection_memLp hk m v)
  have hzero : (∫ y,D y ∂law (truth k m))=0 := by
    rw [law_locScale hk,LocScale.integral_observation (p:=(!₂[m,k⁻¹]:EuclideanSpace ℝ (Fin 2)))
      (inv_pos.mpr hk) Gumbel.contDiff_loss.continuous]
    change (∫ z,base z*D (m+k⁻¹*z))=0
    simp_rw [show ∀ z : ℝ, m+k⁻¹*z=m+z/k from fun z ↦ by ring]
    exact weighted_second_zero hk v
  have h2 : (∫ y,S y^2 ∂law (truth k m))=⟪op (information k m) v,v⟫_ℝ := by
    rw [← score_variance hk m v]
    change (∫ y,S y^2 ∂law (truth k m))=Var[S;law (truth k m)]
    rw [variance_eq_integral (score_projection_memLp hk m v).aemeasurable]
    simp only [S,score_centered hk m v,sub_zero]
  unfold D at hzero
  rw [integral_add (projection_integrable hk m v) hSi,h2] at hzero
  linarith

theorem hessian_symm (y : ℝ) (p u v : V) :
    ⟪hessian y p u,v⟫_ℝ=⟪hessian y p v,u⟫_ℝ := by
  simp only [hessian,wHess,zHess,ContinuousLinearMap.add_apply,ContinuousLinearMap.sub_apply,
    ContinuousLinearMap.neg_apply,ContinuousLinearMap.smul_apply,InnerProductSpace.rankOne_apply,
    inner_add_left,inner_sub_left,inner_neg_left,real_inner_smul_left]
  ring

theorem mean_projection {k : ℝ} (hk : 0<k) (m : ℝ) (u v : V) :
    ⟪(∫ y,hessian y (truth k m) ∂law (truth k m)) u,v⟫_ℝ=
      (∫ y,⟪hessian y (truth k m) u,v⟫_ℝ ∂law (truth k m)) := by
  let L : (V→L[ℝ] V)→L[ℝ] ℝ := (innerSL ℝ v).comp (ContinuousLinearMap.apply ℝ V u)
  have h := (L.integral_comp_comm (hessian_integrable hk m)).symm
  change ⟪v,(∫ y,hessian y (truth k m) ∂law (truth k m)) u⟫_ℝ=
    (∫ y,⟪v,hessian y (truth k m) u⟫_ℝ ∂law (truth k m)) at h
  simpa only [real_inner_comm v] using h

theorem mean_hessian {k : ℝ} (hk : 0<k) (m : ℝ) :
    (∫ y,hessian y (truth k m) ∂law (truth k m)) = -op (information k m) := by
  let H : V→L[ℝ] V := ∫ y,hessian y (truth k m) ∂law (truth k m)
  let J := op (information k m)
  have hd (v : V) : ⟪H v,v⟫_ℝ= -⟪J v,v⟫_ℝ := by rw [mean_projection hk]; exact mean_quadratic_identity hk m v
  have hs (u v : V) : ⟪H u,v⟫_ℝ=⟪H v,u⟫_ℝ := by
    rw [mean_projection hk,mean_projection hk]
    simp_rw [hessian_symm _ _ u v]
  have hj (u v : V) : ⟪J u,v⟫_ℝ=⟪J v,u⟫_ℝ := by
    rw [real_inner_comm v (J u),real_inner_comm u (J v)]
    change ⟪v,op (information k m) u⟫_ℝ=⟪u,op (information k m) v⟫_ℝ
    rw [Matrix.inner_toEuclideanCLM,Matrix.inner_toEuclideanCLM]
    simp only [Matrix.mulVec,dotProduct,Finset.mul_sum]
    rw [Finset.sum_comm]
    apply Finset.sum_congr rfl
    intro i _
    apply Finset.sum_congr rfl
    intro j _
    have he : information k m i j=information k m j i := covariance_comm _ _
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
  exact eq_neg_of_add_eq_zero_left (inner_self_eq_zero.mp h)

#print axioms mean_hessian
end Asymptotics.LeftEWMeanHessian
