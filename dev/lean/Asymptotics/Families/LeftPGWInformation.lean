module

public import Asymptotics.Families.LeftPGWHessian
import Mathlib.MeasureTheory.Integral.IntegralEqImproper

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace Matrix
namespace Asymptotics.LeftPGWInformation
open LeftPGWHessian PGWGompertzFaceConfine
open PGW (e inner_e)
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "ν" => PGWGompertzFaceConfine.law (1,1,0)
local notation "R1" => InnerProductSpace.rankOne ℝ

theorem truth_mem : truth∈domain := by change 0<(1:ℝ) ∧ 0≤(0:ℝ); norm_num
theorem standard_mem : (1,1,0)∈UnivariateML.PGWEnvelope.chartDomain := by
  change 0<(1:ℝ) ∧ 0<(1:ℝ) ∧ 0≤(0:ℝ); norm_num
instance : IsProbabilityMeasure ν := law_probability standard_mem

noncomputable def A (v : V) (y : ℝ) := v 0*y+v 1
noncomputable def T (v : V) (y : ℝ) := A v y-v 2*exp y/2
noncomputable def U (v : V) (y : ℝ) := (A v y)^2-2*v 2*exp y*A v y+2/3*(v 2)^2*(exp y)^2

theorem H_truth (y : ℝ) : H y truth=exp y := by
  simp [H,t,z,x,truth,Binet.logQuot_zero]
theorem Hgrad_truth (y : ℝ) : Hgrad y truth=exp y • zDir y-((exp y)^2/2:ℝ) • e 2 := by
  simp [Hgrad,hd,he,t,z,x,truth,Binet.logQuot_first.deriv,sub_eq_add_neg,neg_smul]
  rw [← neg_smul]
  congr 1
  ring

theorem inner_zDir (y : ℝ) (v : V) : ⟪zDir y,v⟫_ℝ=A v y := by
  simp [zDir,A,inner_e,real_inner_smul_left,inner_add_left]
  ring
theorem Hgrad_projection (v : V) (y : ℝ) : ⟪Hgrad y truth,v⟫_ℝ=exp y*T v y := by
  rw [Hgrad_truth,inner_sub_left,real_inner_smul_left,real_inner_smul_left,inner_zDir,inner_e]
  unfold T
  ring

theorem HessH_projection (v : V) (y : ℝ) :
    ⟪HessH y truth v,v⟫_ℝ=exp y*U v y := by
  simp [HessH,haa,hab,hbb,t,z,x,truth,Binet.logQuot_second.deriv,
    inner_zDir,inner_e,real_inner_smul_left,inner_add_left,InnerProductSpace.rankOne_apply,U]
  ring

theorem score_projection (v : V) (y : ℝ) :
    ⟪score y truth,v⟫_ℝ=v 0+A v y-v 2*exp y+(1-exp (exp y))*exp y*T v y := by
  unfold score
  rw [H_truth]
  simp [inner_e,inner_zDir,Hgrad_projection,
    inner_add_left,inner_sub_left,real_inner_smul_left]
  change _ = _
  simp [truth]
  ring

theorem hessian_projection (v : V) (y : ℝ) :
    ⟪hessian y truth v,v⟫_ℝ= -(v 0)^2+(1-exp (exp y))*exp y*U v y-
      exp (exp y)*(exp y*T v y)^2-2*v 2*exp y*T v y := by
  unfold hessian
  rw [H_truth]
  simp [HessH_projection,Hgrad_projection,
    inner_add_left,inner_sub_left,real_inner_smul_left,inner_e,InnerProductSpace.rankOne_apply]
  simp [truth]
  ring

theorem score_formula (y : ℝ) :
    score y truth=WithLp.toLp 2 ![1+y*PGWLayer.bulkScore y,PGWLayer.bulkScore y,PGWLayer.shapeScore y] := by
  apply WithLp.ofLp_injective
  funext i
  unfold score
  rw [H_truth,Hgrad_truth]
  fin_cases i <;>
    simp [zDir,e,truth,PGWLayer.bulkScore,PGWLayer.shapeScore,
      PiLp.single_apply] <;> ring

theorem score_continuous : Continuous (fun y ↦ score y truth) := by
  simp_rw [score_formula]
  unfold PGWLayer.bulkScore PGWLayer.shapeScore
  fun_prop

theorem coord_memLp (i : Fin 3) : MemLp (fun y ↦ score y truth i) 2 ν := by
  obtain ⟨hB,hY,hS⟩ := standard_scores_memLp
  fin_cases i
  · have H := (memLp_const (1:ℝ)).add hY
    apply H.ae_eq
    exact ae_of_all _ fun y ↦ by simp only [score_formula]; rfl
  · apply hB.ae_eq
    exact ae_of_all _ fun y ↦ by simp only [score_formula]; rfl
  · apply hS.ae_eq
    exact ae_of_all _ fun y ↦ by simp only [score_formula]; rfl

theorem projection_memLp (v : V) : MemLp (fun y ↦ ⟪score y truth,v⟫_ℝ) 2 ν := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (coord_memLp i).mul_const (v i)

theorem projection_centered (v : V) : (∫ y,⟪score y truth,v⟫_ℝ ∂ν)=0 := by
  obtain ⟨hB,hY,hS⟩ := LeftPGWScore.score_centered
  have h (i : Fin 3) : (∫ y,score y truth i ∂ν)=0 := by
    fin_cases i <;> simp [score_formula,hB,hY,hS]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [integral_finsetSum _ (fun i _ ↦ ((coord_memLp i).integrable (by norm_num)).mul_const _)]
  simp_rw [integral_mul_const,h,zero_mul,Finset.sum_const_zero]

noncomputable def information : Matrix (Fin 3) (Fin 3) ℝ :=
  fun i j ↦ covariance (fun y ↦ score y truth i) (fun y ↦ score y truth j) ν

theorem score_variance (v : V) :
    Var[fun y ↦ ⟪score y truth,v⟫_ℝ;ν]=
      ⟪Matrix.toEuclideanCLM (𝕜:=ℝ) information v,v⟫_ℝ := by
  rw [← covariance_self (projection_memLp v).aemeasurable,
    real_inner_comm v (Matrix.toEuclideanCLM (𝕜:=ℝ) information v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (coord_memLp i).mul_const (v i))
    (fun i ↦ (coord_memLp i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem information_posDef : information.PosDef := by
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0<Var[fun y ↦ ⟪score y truth,v⟫_ℝ;ν] by
    rw [score_variance v,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  have hne : v 0≠0 ∨ v 1≠0 ∨ v 2≠0 := by
    by_contra! h
    apply hx
    funext i
    fin_cases i
    · exact h.1
    · exact h.2.1
    · exact h.2.2
  have H := standard_information_pos (v 0) (v 1) (v 2) hne
  have he : (fun y ↦ ⟪score y truth,v⟫_ℝ) =
      fun y ↦ v 0+(v 0*y*PGWLayer.bulkScore y+v 1*PGWLayer.bulkScore y+v 2*PGWLayer.shapeScore y) := by
    funext y
    simp [score_formula,PiLp.inner_apply,Real.inner_apply,Fin.sum_univ_three]
    ring
  rw [he,variance_const_add]
  · exact H
  · exact (by unfold PGWLayer.bulkScore PGWLayer.shapeScore; fun_prop : Continuous (fun y : ℝ ↦ v 0*y*PGWLayer.bulkScore y+v 1*PGWLayer.bulkScore y+v 2*PGWLayer.shapeScore y)).aestronglyMeasurable

theorem scoreMoments : ScoreMoments ν (fun y ↦ score y truth) information :=
  ⟨information_posDef,score_continuous.measurable,projection_memLp,projection_centered,score_variance⟩

/-- Second CDF transport: the second density derivative is the
observation derivative of f times this expression. -/
noncomputable def transport2 (v : V) (y : ℝ) :=
  U v y+(1-exp (exp y))*exp y*(T v y)^2

theorem T_deriv (v : V) (y : ℝ) : HasDerivAt (T v) (v 0-v 2*exp y/2) y := by
  unfold T A
  convert (((hasDerivAt_id y).const_mul (v 0)).add_const (v 1)).sub
    (((hasDerivAt_exp y).const_mul (v 2)).div_const 2) using 1
  · rfl
  · simp

theorem U_deriv (v : V) (y : ℝ) :
    HasDerivAt (U v) (2*A v y*v 0-2*v 2*exp y*(A v y+v 0)+4/3*(v 2)^2*(exp y)^2) y := by
  have h := ((hasDerivAt_id y).const_mul (v 0)).add_const (v 1)
  have h' : HasDerivAt (A v) (v 0) y := by convert h using 1 <;> first | rfl | simp
  unfold U
  convert ((h'.pow 2).sub (((hasDerivAt_exp y).const_mul (2*v 2)).mul h')).add
    (((hasDerivAt_exp y).pow 2).const_mul (2/3*(v 2)^2)) using 1 <;> first | rfl | (simp; ring)

theorem transport2_deriv (v : V) (y : ℝ) :
    HasDerivAt (transport2 v)
      (2*A v y*v 0-2*v 2*exp y*(A v y+v 0)+4/3*(v 2)^2*(exp y)^2-
        exp (exp y)*(exp y)^2*(T v y)^2+(1-exp (exp y))*exp y*(T v y)^2+
        2*(1-exp (exp y))*exp y*T v y*(v 0-v 2*exp y/2)) y := by
  unfold transport2
  have h := ((hasDerivAt_exp (exp y)).comp y (hasDerivAt_exp y)).const_sub 1
  convert (U_deriv v y).add ((h.mul (hasDerivAt_exp y)).mul ((T_deriv v y).pow 2)) using 1
  · rfl
  · simp [Function.comp_def]; ring

theorem second_density_transport (v : V) (y : ℝ) :
    HasDerivAt (fun y ↦ LeftPGWScore.f y*transport2 v y)
      (LeftPGWScore.f y*(⟪hessian y truth v,v⟫_ℝ+⟪score y truth,v⟫_ℝ^2)) y := by
  apply ((LeftPGWScore.f_deriv y).mul (transport2_deriv v y)).congr_deriv
  rw [hessian_projection,score_projection]
  unfold transport2 T U PGWLayer.bulkScore
  ring

#print axioms scoreMoments
#print axioms second_density_transport

theorem transport2_bound (v : V) (y : ℝ) :
    |transport2 v y|≤6*(1+|v 0|+|v 1|+|v 2|)^2*(1+|y|)^2*exp (4*exp y) := by
  let C := 1+|v 0|+|v 1|+|v 2|
  let l := 1+|y|
  let t := exp y
  have hC : 1≤C := by unfold C; linarith [abs_nonneg (v 0),abs_nonneg (v 1),abs_nonneg (v 2)]
  have hl : 1≤l := by unfold l; linarith [abs_nonneg y]
  have ht : 0<t := exp_pos _
  have hE : 1≤exp t := one_le_exp_iff.mpr ht.le
  have h0 : |v 0|≤C := by unfold C; linarith [abs_nonneg (v 1),abs_nonneg (v 2)]
  have h1 : |v 1|≤C := by unfold C; linarith [abs_nonneg (v 0),abs_nonneg (v 2)]
  have h2 : |v 2|≤C := by unfold C; linarith [abs_nonneg (v 0),abs_nonneg (v 1)]
  have hA : |A v y|≤C*l := by
    unfold A
    apply (abs_add_le _ _).trans
    rw [abs_mul]
    unfold l
    nlinarith only [mul_le_mul_of_nonneg_right h0 (abs_nonneg y),h1]
  have hT : |T v y|≤C*l*(1+t) := by
    unfold T
    apply (abs_sub _ _).trans
    rw [abs_div,abs_mul,abs_of_pos ht,abs_of_pos (by norm_num : (0:ℝ)<2)]
    have H := h2.trans (le_mul_of_one_le_right (show 0≤C by linarith) hl)
    nlinarith only [hA,mul_le_mul_of_nonneg_right H ht.le,mul_nonneg (abs_nonneg (v 2)) ht.le]
  have hU : |U v y|≤5*(C*l)^2*(1+t)^2 := by
    unfold U
    refine (abs_add_le _ _).trans ((add_le_add (abs_sub ((A v y)^2) (2*v 2*exp y*A v y)) (le_refl |2/3*(v 2)^2*(exp y)^2|)).trans ?_)
    rw [abs_pow,abs_mul,abs_mul,abs_mul,abs_of_pos (by norm_num : (0:ℝ)<2),abs_of_pos ht,
      abs_mul,abs_mul,abs_of_pos (by norm_num : (0:ℝ)<2/3),abs_pow,abs_pow,abs_of_pos ht]
    have hc0 : 0≤C*l := by positivity
    have hc2 : |v 2|≤C*l := h2.trans (le_mul_of_one_le_right (show 0≤C by linarith) hl)
    have hA2 := pow_le_pow_left₀ (abs_nonneg _) hA 2
    have hC2 := pow_le_pow_left₀ (abs_nonneg _) hc2 2
    have hAT := mul_le_mul hA hc2 (abs_nonneg _) hc0
    have H := mul_le_mul_of_nonneg_right hAT (show 0≤2*t by positivity)
    have H' := mul_le_mul_of_nonneg_right hC2 (show 0≤2/3*t^2 by positivity)
    nlinarith only [hA2,H,H',mul_nonneg (sq_nonneg (C*l)) ht.le,
      mul_nonneg (sq_nonneg (C*l)) (sq_nonneg t),sq_nonneg (C*l)]
  unfold transport2
  refine (abs_add_le _ _).trans ?_
  rw [abs_mul,abs_mul,abs_of_nonpos (by linarith : 1-exp t≤0),abs_of_pos ht,abs_pow]
  have hTT := pow_le_pow_left₀ (abs_nonneg _) hT 2
  have hX : -(1-exp t)*t≤exp t*t := by nlinarith only [ht]
  have hG := mul_le_mul hX hTT (sq_nonneg _) (mul_nonneg (exp_pos _).le ht.le)
  have hP : (1+t)^3≤exp (3*t) := by
    rw [show 3*t=(↑(3:ℕ):ℝ)*t from rfl,exp_nat_mul]
    exact pow_le_pow_left₀ (by positivity) (by linarith [add_one_le_exp t]) 3
  have hQ : 5*(C*l)^2*(1+t)^2+exp t*t*(C*l*(1+t))^2≤6*(C*l)^2*(1+t)^3*exp t := by
    have h1 : (1+t)^2≤(1+t)^3 := pow_le_pow_right₀ (by linarith) (by norm_num)
    have h2 : (1+t)^3≤(1+t)^3*exp t := le_mul_of_one_le_right (by positivity) hE
    have h3 : t*(1+t)^2≤(1+t)^3 := by nlinarith only [sq_nonneg (1+t)]
    have h4 := mul_le_mul_of_nonneg_left (h1.trans h2) (show 0≤5*(C*l)^2 by positivity)
    have h5 := mul_le_mul_of_nonneg_left h3 (show 0≤exp t*(C*l)^2 by positivity)
    nlinarith only [h4,h5]
  calc
    _ ≤ 5*(C*l)^2*(1+t)^2+exp t*t*(C*l*(1+t))^2 := add_le_add hU hG
    _ ≤ _ := hQ
    _ ≤ 6*(C*l)^2*exp (3*t)*exp t := by gcongr
    _ = _ := by rw [mul_assoc,← exp_add]; change _=6*C^2*l^2*exp (4*t); rw [show 3*t+t=4*t by ring]; ring

theorem transport2_tails (v : V) :
    Tendsto (fun y ↦ LeftPGWScore.f y*transport2 v y) atBot (𝓝 0) ∧
    Tendsto (fun y ↦ LeftPGWScore.f y*transport2 v y) atTop (𝓝 0) := by
  let C := 6*(1+|v 0|+|v 1|+|v 2|)^2
  have hC : 0≤C := by unfold C; positivity
  have hbound (y : ℝ) : |LeftPGWScore.f y*transport2 v y|≤
      LeftPGWScore.f y*(C*(1+|y|)^2*exp (4*exp y)) := by
    have hf : 0<LeftPGWScore.f y := by unfold LeftPGWScore.f; positivity
    rw [abs_mul,abs_of_pos hf]
    exact mul_le_mul_of_nonneg_left (transport2_bound v y) hf.le
  constructor
  · apply tendsto_zero_iff_norm_tendsto_zero.mpr
    have hlim : Tendsto (fun y : ℝ ↦ (8*C*exp (9/2))*exp (y/2)) atBot (𝓝 0) := by
      have H := tendsto_exp_atBot.comp (tendsto_id.atBot_div_const (by norm_num : (0:ℝ)<2))
      simpa [Function.comp_def] using H.const_mul (8*C*exp (9/2))
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
      (Eventually.of_forall fun _ ↦ norm_nonneg _)
    filter_upwards [eventually_le_atBot (0:ℝ)] with y hy
    rw [Real.norm_eq_abs]
    have ht : exp y≤1 := exp_le_one_iff.mpr hy
    have hp : (1+|y|)^2≤8*exp ((1+|y|)/2) := by
      have H := quadratic_le_exp_of_nonneg (show 0≤(1+|y|)/2 by positivity)
      nlinarith only [H,show 0≤(1+|y|)/2 by positivity]
    calc
      _ ≤ _ := hbound y
      _ ≤ exp y*(C*(8*exp ((1+|y|)/2))*exp 4) := by
        apply mul_le_mul (LeftPGWScore.f_left y) _ (by positivity) (exp_pos _).le
        gcongr
        linarith
      _ = _ := by
        rw [abs_of_nonpos hy,show (9/2:ℝ)=1/2+4 by norm_num,exp_add]
        calc
          _ = 8*C*exp (y+(1+-y)/2+4) := by rw [exp_add,exp_add]; ring
          _ = _ := by rw [show y+(1+-y)/2+4=1/2+4+y/2 by ring,exp_add,exp_add]; ring
  · apply tendsto_zero_iff_norm_tendsto_zero.mpr
    have hlim : Tendsto (fun y : ℝ ↦ C*exp 62*exp (-y)) atTop (𝓝 0) := by
      simpa using (tendsto_exp_atBot.comp tendsto_neg_atTop_atBot).const_mul (C*exp 62)
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
      (Eventually.of_forall fun _ ↦ norm_nonneg _)
    filter_upwards [eventually_ge_atTop (0:ℝ)] with y hy
    rw [Real.norm_eq_abs]
    have hTy : y≤exp y := by linarith [add_one_le_exp y]
    have ht : 0<exp y := exp_pos _
    have hE : 11*exp y-61≤exp (exp y) := by
      nlinarith only [quadratic_le_exp_of_nonneg ht.le,sq_nonneg (exp y-11)]
    have hL : y+exp y+1-exp (exp y)+2*y+4*exp y≤62-y := by nlinarith only [hTy,hE,ht]
    have hp : (1+|y|)^2≤exp (2*y) := by
      rw [abs_of_nonneg hy,show 2*y=y+y by ring,exp_add,← pow_two]
      exact pow_le_pow_left₀ (by linarith) (by simpa [add_comm] using add_one_le_exp y) 2
    calc
      _ ≤ _ := hbound y
      _ ≤ LeftPGWScore.f y*(C*exp (2*y)*exp (4*exp y)) := by gcongr; unfold LeftPGWScore.f; positivity
      _ = C*exp (y+exp y+1-exp (exp y)+2*y+4*exp y) := by
        unfold LeftPGWScore.f
        rw [exp_add (y+exp y+1-exp (exp y)+2*y),exp_add (y+exp y+1-exp (exp y))]
        ring
      _ ≤ C*exp (62-y) := mul_le_mul_of_nonneg_left (exp_le_exp.mpr hL) hC
      _ = _ := by rw [sub_eq_add_neg,exp_add]; ring

#print axioms transport2_tails
end Asymptotics.LeftPGWInformation
