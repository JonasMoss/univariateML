module

public import Asymptotics.Families.GEVSeamTruthAlgebra
public import Asymptotics.Families.FrechetInformationIdentity
import all Asymptotics.Families.FrechetScore

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Real
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.GEVRegular

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "d" => LocScale.baseDensity Gumbel.loss
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
open Frechet

@[expose] noncomputable def seamScore (x : ℝ) : V :=
  !₂[1-exp (-x),x*(1-exp (-x))-1,x^2/2*(1-exp (-x))-x]

@[expose] noncomputable def seamInformation : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ cov[fun x ↦ seamScore x i,fun x ↦ seamScore x j;standardLaw]

theorem seamScore_continuous : Continuous seamScore := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i <;> simp [seamScore] <;> fun_prop

theorem seam_projection (h : Param) (x : ℝ) :
    seamVelocityD h x+(exp (-x)-1)*seamVelocity h x=
      ⟪seamScore x,(!₂[h.1,h.2.1,h.2.2] : V)⟫_ℝ := by
  simp [seamScore,seamVelocity,seamVelocityD,PiLp.inner_apply,Fin.sum_univ_three]
  ring

theorem seam_score_projection (x : ℝ) (v : V) :
    seamScoreD (-x) (0,1,0) (v 0,v 1,v 2)=⟪seamScore x,v⟫_ℝ := by
  rw [seam_truth_score,seam_projection]
  rfl

private theorem velocity_powers (h : Param) : AllPowers (seamVelocity h) :=
  (((AllPowers.const (-h.1)).sub (AllPowers.id.const_mul h.2.1)).sub
    (((AllPowers.id.sq).const_mul h.2.2).div_const 2))

private theorem velocityD_powers (h : Param) : AllPowers (seamVelocityD h) :=
  (AllPowers.const (-h.2.1)).sub (AllPowers.id.const_mul h.2.2)

private theorem acceleration_powers (h : Param) : AllPowers (seamAcceleration h) := by
  have A := (AllPowers.const h.2.1).add (AllPowers.id.const_mul h.2.2)
  have B := (AllPowers.const h.1).add (AllPowers.id.const_mul h.2.1)
  have H := ((A.const_mul 2).mul B).add
    (((AllPowers.id.sq).mul AllPowers.id).const_mul ((2/3)*h.2.2^2))
  convert H using 1
  funext x
  unfold seamAcceleration
  ring

private theorem accelerationD_powers (h : Param) : AllPowers (seamAccelerationD h) := by
  have A := (AllPowers.const h.2.1).add (AllPowers.id.const_mul h.2.2)
  have B := (AllPowers.const h.1).add (AllPowers.id.const_mul h.2.1)
  have H := ((B.const_mul (2*h.2.2)).add ((A.const_mul 2).mul_const h.2.1)).add
    (AllPowers.id.sq.const_mul (2*h.2.2^2))
  exact H

private theorem exp_powers : AllPowers (fun x : ℝ ↦ exp (-x)) := by
  simpa using AllPowers.expNeg (r:=1) zero_le_one

private theorem project_powers (h : Param) :
    AllPowers (fun x ↦ seamVelocityD h x+(exp (-x)-1)*seamVelocity h x) :=
  (velocityD_powers h).add ((exp_powers.sub (AllPowers.const 1)).mul (velocity_powers h))

private theorem weighted_integral_zero {F H : ℝ→ℝ} (hF : AllPowers F) (hH : AllPowers H)
    (hd : ∀ z, HasDerivAt (fun x ↦ d x*F x) (d z*H z) z) :
    (∫ z,H z ∂standardLaw)=0 := by
  have h := integral_eq_zero_of_hasDerivAt_of_integrable hd hH.weighted_integrable hF.weighted_integrable
  have hm : Measurable (fun z ↦ ENNReal.ofReal (d z)) := by
    unfold LocScale.baseDensity Gumbel.loss; fun_prop
  rw [standardLaw,integral_withDensity_eq_integral_toReal_smul hm
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  have hd0 (z : ℝ) : 0≤d z := (exp_pos _).le
  simp_rw [ENNReal.toReal_ofReal (hd0 _),smul_eq_mul]
  exact h

theorem seam_projected_mean (h : Param) :
    (∫ x,seamVelocityD h x+(exp (-x)-1)*seamVelocity h x ∂standardLaw)=0 := by
  apply weighted_integral_zero (velocity_powers h) (project_powers h)
  intro x
  refine ((density_hasDerivAt x).mul (seamVelocity_hasDerivAt h x)).congr_deriv ?_
  ring

theorem seam_expected_hessian (h : Param) :
    (∫ x,seamHessianD (-x) (0,1,0) h ∂standardLaw)=
      -(∫ x,(seamVelocityD h x+(exp (-x)-1)*seamVelocity h x)^2 ∂standardLaw) := by
  let v := seamVelocity h
  let V' := seamVelocityD h
  let A := seamAcceleration h
  let A' := seamAccelerationD h
  let l := fun x : ℝ ↦ exp (-x)-1
  let S := fun x ↦ V' x+l x*v x
  let H := fun x ↦ A' x-(V' x)^2+l x*A x-exp (-x)*(v x)^2
  let F := fun x ↦ A x+l x*(v x)^2
  have hl := exp_powers.sub (AllPowers.const 1)
  have hF : AllPowers F := (acceleration_powers h).add (hl.mul (velocity_powers h).sq)
  have hH : AllPowers H := (((accelerationD_powers h).sub (velocityD_powers h).sq).add
    (hl.mul (acceleration_powers h))).sub (exp_powers.mul (velocity_powers h).sq)
  have hS : AllPowers S := project_powers h
  have hi : (∫ x,H x+(S x)^2 ∂standardLaw)=0 := by
    apply weighted_integral_zero hF (hH.add hS.sq)
    intro x
    have hL := (((hasDerivAt_id x).neg).exp).sub_const 1
    have hd := (density_hasDerivAt x).mul ((seamAcceleration_hasDerivAt h x).add
      (hL.mul ((seamVelocity_hasDerivAt h x).pow 2)))
    refine hd.congr_deriv ?_
    dsimp [H,S,v,V',A,A',l]
    ring
  rw [integral_add hH.integrable hS.sq.integrable] at hi
  have he : (∫ x,seamHessianD (-x) (0,1,0) h ∂standardLaw)=∫ x,H x ∂standardLaw := by
    apply integral_congr_ae
    exact ae_of_all _ fun x ↦ seam_truth_hessian h x
  rw [he]
  change _=-(∫ x,(S x)^2 ∂standardLaw)
  linarith

theorem seam_score_independent {a b c D : ℝ}
    (h : ∀ x : ℝ, a*(1-exp (-x))+b*(x*(1-exp (-x))-1)+c*(x^2/2*(1-exp (-x))-x)=D) :
    a=0 ∧ b=0 ∧ c=0 := by
  have hE : Tendsto (fun x : ℝ ↦ 1-exp (-x)) atTop (𝓝 1) := by
    simpa using (tendsto_const_nhds (x:=(1:ℝ))).sub Real.tendsto_exp_neg_atTop_nhds_zero
  have hi : Tendsto (fun x : ℝ ↦ x⁻¹) atTop (𝓝 0) := tendsto_inv_atTop_zero
  have hi2 := hi.pow 2
  have ha : Tendsto (fun x : ℝ ↦ a*(1-exp (-x))*x⁻¹^2) atTop (𝓝 0) := by
    simpa using (hE.const_mul a).mul hi2
  have hb : Tendsto (fun x : ℝ ↦ b*((1-exp (-x))*x⁻¹-x⁻¹^2)) atTop (𝓝 0) := by
    simpa using ((hE.mul hi).sub hi2).const_mul b
  have hc : Tendsto (fun x : ℝ ↦ c*((1-exp (-x))/2-x⁻¹)) atTop (𝓝 (c/2)) := by
    convert ((hE.div_const 2).sub hi).const_mul c using 1 <;> ring
  have H := (ha.add hb).add hc
  have he : (fun x : ℝ ↦ a*(1-exp (-x))*x⁻¹^2+b*((1-exp (-x))*x⁻¹-x⁻¹^2)+
    c*((1-exp (-x))/2-x⁻¹))=ᶠ[atTop] fun x ↦ D*x⁻¹^2 := by
    filter_upwards [eventually_gt_atTop (0:ℝ)] with x hx
    have hh := h x
    field_simp [hx.ne']
    nlinarith only [hh]
  have H' : Tendsto (fun x : ℝ ↦ D*x⁻¹^2) atTop (𝓝 0) := by simpa using hi2.const_mul D
  have hc0 : c/2=0 := tendsto_nhds_unique (by simpa using H) (H'.congr' he.symm)
  have hc' : c=0 := by linarith
  have hA : Tendsto (fun x : ℝ ↦ a*(1-exp (-x))*x⁻¹) atTop (𝓝 0) := by
    simpa using (hE.const_mul a).mul hi
  have hB : Tendsto (fun x : ℝ ↦ b*((1-exp (-x))-x⁻¹)) atTop (𝓝 b) := by
    simpa using (hE.sub hi).const_mul b
  have he' : (fun x : ℝ ↦ a*(1-exp (-x))*x⁻¹+b*((1-exp (-x))-x⁻¹))=ᶠ[atTop]
      fun x ↦ D*x⁻¹ := by
    filter_upwards [eventually_gt_atTop (0:ℝ)] with x hx
    have hh := h x
    rw [hc',zero_mul,add_zero] at hh
    field_simp [hx.ne']
    nlinarith only [hh]
  have H'' : Tendsto (fun x : ℝ ↦ D*x⁻¹) atTop (𝓝 0) := by simpa using hi.const_mul D
  have hb0 : b=0 := tendsto_nhds_unique (by simpa using hA.add hB) (H''.congr' he'.symm)
  have hD : D=0 := by simpa [hb0,hc'] using (h 0).symm
  have hh := h 1
  rw [hb0,hc',zero_mul,zero_mul,add_zero,add_zero,hD] at hh
  have hp : 0<1-exp (-1) := sub_pos.mpr (exp_lt_one_iff.mpr (by norm_num))
  exact ⟨(mul_eq_zero.mp hh).resolve_right hp.ne',hb0,hc'⟩

theorem seam_projection_constant {v : V} {D : ℝ} (h : ∀ x, ⟪seamScore x,v⟫_ℝ=D) : v=0 := by
  have hh (x : ℝ) := h x
  simp [seamScore,PiLp.inner_apply,Fin.sum_univ_three] at hh
  obtain ⟨h₁,h₂,h₃⟩ := seam_score_independent (a:=v 0) (b:=v 1) (c:=v 2) (D:=D)
    (fun x ↦ by linear_combination hh x)
  apply WithLp.ofLp_injective
  funext i
  fin_cases i <;> assumption

theorem seam_projection_memLp (v : V) :
    MemLp (fun x ↦ ⟪seamScore x,v⟫_ℝ) 2 standardLaw := by
  have h := project_powers (v 0,v 1,v 2)
  apply (memLp_two_iff_integrable_sq (seamScore_continuous.inner continuous_const).aestronglyMeasurable).mpr
  have H := h.sq.integrable
  apply H.congr
  exact ae_of_all _ fun x ↦ by
    change (seamVelocityD (v 0,v 1,v 2) x+(exp (-x)-1)*seamVelocity (v 0,v 1,v 2) x)^2 =
      ⟪seamScore x,v⟫_ℝ^2
    rw [seam_projection]
    rfl

theorem seam_projection_mean (v : V) :
    (∫ x,⟪seamScore x,v⟫_ℝ ∂standardLaw)=0 := by
  have h := seam_projected_mean (v 0,v 1,v 2)
  simp_rw [seam_projection] at h
  exact h

theorem seam_coord_memLp (i : Fin 3) : MemLp (fun x ↦ seamScore x i) 2 standardLaw := by
  simpa [EuclideanSpace.inner_single_right] using seam_projection_memLp (EuclideanSpace.single i 1)

theorem seam_score_variance (v : V) :
    Var[fun x ↦ ⟪seamScore x,v⟫_ℝ;standardLaw]=⟪op seamInformation v,v⟫_ℝ := by
  let := standardLaw_probability
  have h := seam_coord_memLp
  rw [← covariance_self (seam_projection_memLp v).aemeasurable,
    real_inner_comm v (op seamInformation v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,seamInformation]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem seam_information_posDef : seamInformation.PosDef := by
  let := standardLaw_probability
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,seamInformation,covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0<Var[fun z ↦ ⟪seamScore z,v⟫_ℝ;standardLaw] by
    rw [seam_score_variance,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (seam_projection_memLp v) hzero
  have hac : (volume : Measure ℝ) ≪ standardLaw := by
    unfold standardLaw
    apply withDensity_absolutelyContinuous' (by unfold LocScale.baseDensity Gumbel.loss; fun_prop)
    exact ae_of_all _ fun _ ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae)
    (seamScore_continuous.inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (seam_projection_constant (congrFun he)))

theorem seam_scoreMoments : ScoreMoments standardLaw seamScore seamInformation :=
  ⟨seam_information_posDef,seamScore_continuous.measurable,seam_projection_memLp,
    seam_projection_mean,seam_score_variance⟩

theorem seam_mean_hessian (v : V) :
    (∫ x,seamHessianD (-x) (0,1,0) (v 0,v 1,v 2) ∂standardLaw)=
      -⟪op seamInformation v,v⟫_ℝ := by
  have H := seam_expected_hessian (v 0,v 1,v 2)
  simp_rw [seam_projection] at H
  exact H.trans (by
    have hv := seam_score_variance v
    rw [variance_eq_integral (seam_projection_memLp v).aemeasurable,seam_projection_mean v] at hv
    simp only [sub_zero] at hv
    change -(∫ x,⟪seamScore x,v⟫_ℝ^2 ∂standardLaw)=_
    rw [hv])

end Asymptotics.GEVRegular
end
