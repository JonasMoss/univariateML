module

public import Asymptotics.Families.FatigueMovingLaw
public import Asymptotics.Families.RelativeScoreHeld

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.FatigueMoving

open FatigueFixedThresholdLocal
local notation "V" => FatigueFixedThresholdLocal.V
local notation "W" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ)

theorem ratio_bound (t y : ℝ) (z : W) :
    |ratio t y z|≤176*exp (-y) ∧ |ratio2 t y z|≤256*exp (-2*y) := by
  obtain ⟨h1,h2⟩ := LocalRootClip.smoothGap_relative_bounds (half_pos (exp_pos y)) (gap t y (z 0))
  constructor
  · rw [ratio,abs_div,abs_of_pos (G0_pos t y (z 0)),div_le_iff₀ (G0_pos t y (z 0))]
    have he : 88/(exp y/2)=176*exp (-y) := by
      rw [exp_neg]
      field_simp
      ring
    rw [← he]
    exact h1
  · rw [ratio2,abs_div,abs_of_pos (G0_pos t y (z 0)),div_le_iff₀ (G0_pos t y (z 0))]
    have he : 64/(exp y/2)^2=256*exp (-2*y) := by
      rw [show -2*y= -(y+y) by ring,exp_neg,exp_add]
      field_simp
      ring
    rw [← he]
    exact h2

/-- The smooth comparison logarithm grows at most linearly in the
truth log-excess, uniformly on a unit physical-threshold ball. -/
theorem obs_bound (t y : ℝ) (z : W) (hm : |z 0-t|≤1) :
    |obs t y z|≤log 16+2*|y| := by
  let d := exp y
  let h := d/2
  have hd : 0<d := exp_pos _
  have hh : 0<h := half_pos hd
  have hg := Frechet.smoothGap_lower hh (gap t y (z 0))
  have hlow : exp y/16≤G0 t y (z 0) := by
    change d/16≤Frechet.smoothGap h (gap t y (z 0))
    convert hg using 1
    dsimp [h]
    ring
  have hml := abs_le.mp hm
  have hgap : -1≤gap t y (z 0) := by change -1≤t+exp y-z 0; linarith [hml.1,hml.2,exp_pos y]
  have hgap' : gap t y (z 0)≤d+1 := by change t+exp y-z 0≤exp y+1; linarith [hml.1,hml.2]
  have hG := Frechet.smoothGap_upper hh (by norm_num : 0≤(1:ℝ)) hgap
  have he : h*(1+1/h)^3=h+3+3/h+1/h^2 := by field_simp [hh.ne']; ring
  rw [he] at hG
  have hfrac : 3/h=6*exp (-y) := by
    dsimp [h,d]
    rw [exp_neg]
    field_simp
    ring
  have hfrac' : 1/h^2=4*exp (-2*y) := by
    dsimp [h,d]
    rw [show -2*y= -(y+y) by ring,exp_neg,exp_add]
    field_simp
    ring
  rw [hfrac,hfrac'] at hG
  have hG' : G0 t y (z 0)≤16*exp (2*|y|) := by
    have e1 : exp y≤exp (2*|y|) := exp_le_exp.mpr (by linarith [le_abs_self y,abs_nonneg y])
    have e2 : exp (-y)≤exp (2*|y|) := exp_le_exp.mpr (by linarith [neg_le_abs y,abs_nonneg y])
    have e3 : exp (-2*y)≤exp (2*|y|) := exp_le_exp.mpr (by linarith [neg_le_abs y])
    have e4 : 1≤exp (2*|y|) := by
      rw [← exp_zero,exp_le_exp]
      positivity
    change G0 t y (z 0)≤16*exp (2*|y|)
    change G0 t y (z 0)≤gap t y (z 0)+(h+3+6*exp (-y)+4*exp (-2*y)) at hG
    dsimp [h,d] at hG hgap'
    linarith
  have hl := log_le_log (div_pos hd (by norm_num : (0:ℝ)<16)) hlow
  rw [log_div (exp_pos y).ne' (by norm_num),log_exp] at hl
  have hu := log_le_log (G0_pos t y (z 0)) hG'
  rw [log_mul (by norm_num) (exp_pos _).ne',log_exp] at hu
  unfold obs
  exact abs_le.mpr ⟨by linarith [neg_le_abs y,abs_nonneg y],hu⟩

theorem matrix_norm_bound (A : Matrix (Fin 3) (Fin 3) ℝ) {C : ℝ}
    (hC : 0≤C) (h : ∀ i j, |A i j|≤C) : ‖op A‖≤9*C := by
  apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
  intro v
  have hrow (i : Fin 3) : ‖(op A v) i‖≤3*C*‖v‖ := by
    rw [show (op A v) i=(A *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _,
      Matrix.mulVec,dotProduct]
    have hj (j : Fin 3) : ‖A i j*v j‖≤C*‖v‖ := by
      rw [norm_mul]
      exact mul_le_mul (by simpa [Real.norm_eq_abs] using h i j)
        (PiLp.norm_apply_le v j) (norm_nonneg _) hC
    exact (norm_sum_le _ _).trans ((Finset.sum_le_sum fun j _ ↦ hj j).trans
      (by simp; ring_nf; exact le_rfl))
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_succ,Fin.sum_univ_two]
  have hj (i : Fin 3) : ‖op A v i‖^2≤(3*C*‖v‖)^2 :=
    pow_le_pow_left₀ (norm_nonneg _) (hrow i) 2
  nlinarith only [hj 0,hj ((0:Fin 2).succ),hj ((1:Fin 2).succ),sq_nonneg (C*‖v‖)]

theorem nuisance_hessian_entry_bound (p : V) (y : ℝ) (i j : Fin 2) :
    |FatigueFixedThresholdLocal.hessianMatrix y p i j|≤‖FatigueFixedThresholdLocal.hessian y p‖ := by
  let v : V := EuclideanSpace.single j 1
  have hv : ‖v‖=1 := by simp [v,PiLp.norm_single]
  have h := ((PiLp.norm_apply_le (FatigueFixedThresholdLocal.hessian y p v) i).trans
    ((FatigueFixedThresholdLocal.hessian y p).le_opNorm v))
  rw [hv,mul_one] at h
  have he : (FatigueFixedThresholdLocal.hessian y p v) i=FatigueFixedThresholdLocal.hessianMatrix y p i j := by
    rw [show (FatigueFixedThresholdLocal.hessian y p v) i=(FatigueFixedThresholdLocal.hessianMatrix y p *ᵥ v.ofLp) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [v,PiLp.ofLp_single,Matrix.col_apply]
  rw [he,Real.norm_eq_abs] at h
  exact h


theorem profile_obs_bound (t y : ℝ) (z : W) (hm : |z 0-t|≤1) :
    profile (obs t y z)≤48*profile y^2 := by
  have h := exp_le_exp.mpr (obs_bound t y z hm)
  rw [exp_add,exp_log (by norm_num : 0<(16:ℝ)),show 2*|y|=|y|+|y| by ring,exp_add] at h
  have hy : exp |y|≤profile y := by
    by_cases h : 0≤y
    · rw [abs_of_nonneg h]; unfold profile; linarith [exp_pos (-y)]
    · rw [abs_of_neg (lt_of_not_ge h)]; unfold profile; linarith [exp_pos y]
  have hsq := pow_le_pow_left₀ (exp_pos _).le hy 2
  nlinarith [profile_le_exp (obs t y z)]

theorem envelope {p : V} (hp : p∈domain)
    {S : Set V} (hS : IsCompact S) (hSD : S⊆domain) (t : ℝ) :
    ∃ E : ℝ→ℝ, Integrable E (law p) ∧
      ∀ y z, tail z∈S → |z 0-t|≤1 → ‖upperHessian t y z‖≤E y := by
  obtain ⟨B,hB,N,hb⟩ := (((Growth.const (S:=S) (B:=0) 1).sub
    (obsDerivative_growth hS hSD)).add (obsSecond_growth hS hSD))
  obtain ⟨C,hC,M,hc⟩ := (obsDerivative_growth hS hSD).sub (Growth.const 1)
  obtain ⟨D,hD,L,hd⟩ := growth_uniform_fin (fun i ↦ obsScore_growth hS hSD i)
  obtain ⟨F,hF,J,hf⟩ := score_hessian_growth hS hSD
  let e (y : ℝ) := B*48^N*176^2*profile y^(2*N+2)+
    C*48^M*256*profile y^(2*M+2)+D*48^L*176*profile y^(2*L+1)+F*48^J*profile y^(2*J)
  have hei : Integrable e (law p) :=
    (((profile_pow_integrable hp _).const_mul _).add
      ((profile_pow_integrable hp _).const_mul _)).add
      ((profile_pow_integrable hp _).const_mul _) |>.add ((profile_pow_integrable hp _).const_mul _)
  refine ⟨fun y ↦ 9*e y,hei.const_mul 9,?_⟩
  intro y z hz hm
  let q := tail z
  let w := obs t y z
  let r := ratio t y z
  let r₂ := ratio2 t y z
  have hP : 0≤profile y := le_trans zero_le_one (profile_one_le _)
  have hw : 0≤profile w := le_trans zero_le_one (profile_one_le _)
  have hg (n : ℕ) : profile w^n≤48^n*profile y^(2*n) := by
    rw [pow_mul,← mul_pow]
    exact pow_le_pow_left₀ hw (profile_obs_bound t y z hm) _
  have he : exp (-y)≤profile y := by unfold profile; linarith [exp_pos y]
  have hr : |r|≤176*profile y := (ratio_bound t y z).1.trans
    (mul_le_mul_of_nonneg_left he (by norm_num))
  have hr₂ : |r₂|≤256*profile y^2 := by
    apply (ratio_bound t y z).2.trans
    rw [← show (exp (-y))^2=exp (-2*y) by rw [← exp_nat_mul]; norm_num]
    exact mul_le_mul_of_nonneg_left (pow_le_pow_left₀ (exp_pos _).le he 2) (by norm_num)
  have hcoef : |1-obsDerivative w q+obsSecond w q|≤B*48^N*profile y^(2*N) :=
    (hb w q hz).trans (by rw [mul_assoc]; exact mul_le_mul_of_nonneg_left (hg N) hB)
  have hcoef' : |obsDerivative w q-1|≤C*48^M*profile y^(2*M) :=
    (hc w q hz).trans (by rw [mul_assoc]; exact mul_le_mul_of_nonneg_left (hg M) hC)
  have h00 : |(1-obsDerivative w q+obsSecond w q)*r^2+(obsDerivative w q-1)*r₂|≤
      B*48^N*176^2*profile y^(2*N+2)+C*48^M*256*profile y^(2*M+2) := by
    calc
      _ ≤ |(1-obsDerivative w q+obsSecond w q)*r^2|+
          |(obsDerivative w q-1)*r₂| := abs_add_le _ _
      _ ≤ (B*48^N*profile y^(2*N))*(176*profile y)^2+
          (C*48^M*profile y^(2*M))*(256*profile y^2) := by
        simp only [abs_mul,abs_pow]
        exact add_le_add (mul_le_mul hcoef (pow_le_pow_left₀ (abs_nonneg _) hr 2)
          (by positivity) (by positivity)) (mul_le_mul hcoef' hr₂ (abs_nonneg _) (by positivity))
      _ = _ := by rw [pow_add,pow_add]; ring
  have hcross (i : Fin 2) : |-r*obsScore w q i|≤D*48^L*176*profile y^(2*L+1) := by
    have h := (hd i w q hz).trans (mul_le_mul_of_nonneg_left (hg L) hD)
    rw [abs_mul,abs_neg]
    calc
      _ ≤ (176*profile y)*(D*(48^L*profile y^(2*L))) :=
        mul_le_mul hr h (abs_nonneg _) (by positivity)
      _ = _ := by rw [pow_add,pow_one]; ring
  have hshape (i j : Fin 2) : |hessianMatrix w q i j|≤F*48^J*profile y^(2*J) := by
    exact (nuisance_hessian_entry_bound q w i j).trans
      ((hf w q hz).2.trans (by rw [mul_assoc]; exact mul_le_mul_of_nonneg_left (hg J) hF))
  have h1 : 0≤B*48^N*176^2*profile y^(2*N+2) := by positivity
  have h2 : 0≤C*48^M*256*profile y^(2*M+2) := by positivity
  have h3 : 0≤D*48^L*176*profile y^(2*L+1) := by positivity
  have h4 : 0≤F*48^J*profile y^(2*J) := by positivity
  apply matrix_norm_bound _ (by unfold e; linarith)
  intro i j
  refine Fin.cases ?_ (fun i' ↦ ?_) i
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · exact h00.trans (by unfold e; linarith)
    · exact (hcross j').trans (by unfold e; linarith)
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · exact (hcross i').trans (by unfold e; linarith)
    · exact (hshape i' j').trans (by unfold e; linarith)

theorem thresholdHessian_continuous {p : V} (hp : p∈domain) :
    Continuous (fun y ↦ thresholdHessian y p) := by
  unfold thresholdHessian obsDerivative obsSecond
  have h : ∀ y : ℝ, exp y+p 1≠0 := fun y ↦ (add_pos (exp_pos _) hp.2).ne'
  fun_prop

theorem obsScore_continuous {p : V} (hp : p∈domain) : Continuous (fun y ↦ obsScore y p) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  all_goals
    simp only [obsScore]
    have h : ∀ y : ℝ, exp y+p 1≠0 := fun y ↦ (add_pos (exp_pos _) hp.2).ne'
    fun_prop

def report (t : ℝ) (p : V) : W :=
  WithLp.toLp 2 (Fin.cases t (fun i ↦ p i))

theorem report_zero (t : ℝ) (p : V) : report t p 0=t := rfl

theorem report_tail (t : ℝ) (p : V) : tail (report t p)=p := by
  ext i
  rfl

theorem report_mem {p : V} (hp : p∈domain) (t : ℝ) :
    report t p∈jointDomain := by
  change tail (report t p)∈domain
  rw [report_tail]
  exact hp

def interiorPoint {p : V} (hp : p∈domain) (t : ℝ) :
    InteriorPoint W := ⟨jointDomain,isOpen_jointDomain,report t p,report_mem hp t⟩

theorem G0_truth (t y : ℝ) : G0 t y t=exp y := by
  have he : gap t y t=exp y := by change t+exp y-t=exp y; ring
  rw [G0,he,Frechet.smoothGap_eq (half_pos (exp_pos y)) (half_le_self (exp_pos y).le)]

theorem G1_truth (t y : ℝ) : G1 t y t=1 := by
  have he : gap t y t=exp y := by change t+exp y-t=exp y; ring
  rw [G1,he,(Frechet.smoothGap_hasDerivAt (half_pos (exp_pos y)) _).deriv]
  have h : 1-exp y/(exp y/2)<0 := by
    rw [sub_neg,lt_div_iff₀ (half_pos (exp_pos y)),one_mul]
    exact half_lt_self (exp_pos y)
  rw [Frechet.threeHalf_neg h,mul_zero,sub_zero]

theorem G2_truth (t y : ℝ) : G2 t y t=0 := by
  have he : gap t y t=exp y := by change t+exp y-t=exp y; ring
  rw [G2,he,(Frechet.smoothGap_deriv_hasDerivAt (half_pos (exp_pos y)) _).deriv]
  have h : 1-exp y/(exp y/2)<0 := by
    rw [sub_neg,lt_div_iff₀ (half_pos (exp_pos y)),one_mul]
    exact half_lt_self (exp_pos y)
  rw [Frechet.oneHalf_neg h,mul_zero]

theorem obs_truth (t y : ℝ) (p : V) : obs t y (report t p)=y := by
  rw [obs,report_zero,G0_truth,log_exp]

theorem ratio_truth (t y : ℝ) (p : V) : ratio t y (report t p)=exp (-y) := by
  rw [ratio,report_zero,G0_truth,G1_truth,one_div,← exp_neg]

theorem ratio2_truth (t y : ℝ) (p : V) : ratio2 t y (report t p)=0 := by
  rw [ratio2,report_zero,G0_truth,G2_truth,zero_div]

theorem upperScore_truth (t y : ℝ) (p : V) : upperScore t y (report t p)=jointScore y p := by
  ext i
  refine Fin.cases ?_ (fun j ↦ ?_) i
  · rw [upperScore_zero,obs_truth,report_tail,ratio_truth,score_zero,thresholdScore]
  · rw [upperScore_succ,obs_truth,report_tail,score_succ]

noncomputable def truthMatrix (y : ℝ) (p : V) : Matrix (Fin 3) (Fin 3) ℝ :=
  let cross (i : Fin 2) := -obsScore y p i*exp (-y)
  Fin.cases (Fin.cases (thresholdHessian y p) cross)
    (fun i ↦ Fin.cases (cross i) (FatigueFixedThresholdLocal.hessianMatrix y p i))

theorem upperHessianMatrix_truth (t y : ℝ) (p : V) :
    upperHessianMatrix t y (report t p)=truthMatrix y p := by
  unfold upperHessianMatrix truthMatrix
  rw [obs_truth,report_tail,ratio_truth,ratio2_truth]
  have hh : (exp (-y))^2=exp (-2*y) := by rw [← exp_nat_mul]; norm_num
  ext i j
  refine Fin.cases ?_ (fun i' ↦ ?_) i
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · change (1-FatigueFixedThresholdLocal.obsDerivative y p+obsSecond y p)*(exp (-y))^2+
        (FatigueFixedThresholdLocal.obsDerivative y p-1)*0= thresholdHessian y p
      rw [hh,thresholdHessian,mul_zero,add_zero]
    · change -exp (-y)*obsScore y p j'= -obsScore y p j'*exp (-y)
      ring
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · change -exp (-y)*obsScore y p i'= -obsScore y p i'*exp (-y)
      ring
    · rfl

theorem hessianEntry_continuous {p : V} (hp : p∈domain) (i j : Fin 2) :
    Continuous (fun y ↦ FatigueFixedThresholdLocal.hessianMatrix y p i j) := by
  let v : V := EuclideanSpace.single j 1
  have he (y : ℝ) : (FatigueFixedThresholdLocal.hessian y p v) i=FatigueFixedThresholdLocal.hessianMatrix y p i j := by
    rw [show (FatigueFixedThresholdLocal.hessian y p v) i=(FatigueFixedThresholdLocal.hessianMatrix y p *ᵥ v.ofLp) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [v,PiLp.ofLp_single,Matrix.col_apply]
  simp_rw [← he]
  exact (PiLp.continuous_apply 2 _ i).comp
    ((ContinuousLinearMap.apply ℝ V v).continuous.comp (FatigueFixedThresholdLocal.continuous_hessian hp))

theorem truthMatrix_continuous {p : V} (hp : p∈domain) : Continuous (fun y ↦ truthMatrix y p) := by
  apply continuous_pi
  intro i
  apply continuous_pi
  intro j
  refine Fin.cases ?_ (fun i' ↦ ?_) i
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · exact thresholdHessian_continuous hp
    · exact (((PiLp.continuous_apply 2 _ j').comp (obsScore_continuous hp)).neg).mul
        (continuous_exp.comp continuous_neg)
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · exact (((PiLp.continuous_apply 2 _ i').comp (obsScore_continuous hp)).neg).mul
        (continuous_exp.comp continuous_neg)
    · exact hessianEntry_continuous hp i' j'

theorem truthHessian_continuous (t : ℝ) {p : V} (hp : p∈domain) :
    Continuous (fun y ↦ upperHessian t y (report t p)) := by
  simp_rw [upperHessian,upperHessianMatrix_truth]
  have hOp : Continuous (op : Matrix (Fin 3) (Fin 3) ℝ → _) :=
    (op : Matrix (Fin 3) (Fin 3) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  exact hOp.comp (truthMatrix_continuous hp)

theorem nuisance_entry_mean {p : V} (hp : p∈domain) (i j : Fin 2) :
    (∫ y,FatigueFixedThresholdLocal.hessianMatrix y p i j ∂law p)= -FatigueFixedThresholdLocal.information p i j := by
  let v : V := EuclideanSpace.single j 1
  let ev : (V→L[ℝ] V)→L[ℝ] ℝ :=
    (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ) i).comp (ContinuousLinearMap.apply ℝ V v)
  have hi : Integrable (fun y ↦ FatigueFixedThresholdLocal.hessian y p) (law p) :=
    by
      have h := LocalDensity.hessian_integrable regularDensity hp
      change Integrable (fun y ↦ H y p) (νlaw p) at h
      simpa only [law_eq_safe hp,H,safe_eq hp] using h
  have he (M : Matrix (Fin 2) (Fin 2) ℝ) : ev (op M)=M i j := by
    change (op M v) i=M i j
    rw [show (op M v) i=(M *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [v,PiLp.ofLp_single,Matrix.col_apply]
  have hm := FatigueFixedThresholdLocal.mean_hessian hp
  rw [law_eq_safe hp] at hm
  simp only [H,safe_eq hp] at hm
  have hh := congrArg ev hm
  rw [← ev.integral_comp_comm hi,map_neg,he] at hh
  simpa only [Function.comp_def,FatigueFixedThresholdLocal.hessian,he] using hh

theorem information_entry {p : V} (hp : p∈domain) (i j : Fin 3) :
    jointInformation p i j=∫ y,jointScore y p i*jointScore y p j ∂law p := by
  let := law_isProbabilityMeasure hp
  rw [jointInformation,covariance_eq_sub (coordinate_memLp hp i) (coordinate_memLp hp j),
    coordinate_mean hp i,zero_mul,sub_zero]
  rfl

theorem truthMatrix_entry_mean {p : V} (hp : p∈domain) (i j : Fin 3) :
    (∫ y,truthMatrix y p i j ∂law p)= -jointInformation p i j := by
  refine Fin.cases ?_ (fun i' ↦ ?_) i
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · rw [information_entry hp]
      simp only [truthMatrix,Fin.cases_zero,score_zero,← pow_two]
      exact threshold_mean_hessian hp
    · rw [information_entry hp]
      simp only [truthMatrix,Fin.cases_zero,Fin.cases_succ,score_zero,score_succ]
      exact cross_mean hp j'
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · rw [information_entry hp]
      simp only [truthMatrix,Fin.cases_zero,Fin.cases_succ,score_zero,score_succ]
      simpa [mul_comm] using cross_mean hp i'
    · change (∫ y,FatigueFixedThresholdLocal.hessianMatrix y p i' j' ∂law p)= -jointInformation p i'.succ j'.succ
      rw [nuisance_entry_mean hp]
      unfold FatigueFixedThresholdLocal.information LocalDensity.information jointInformation
      simp only [← law_eq_safe hp,S,safe_eq hp,score_succ]
      rfl

theorem joint_mean_hessian {p : V} (hp : p∈domain) (t : ℝ)
    (hi : Integrable (fun y ↦ upperHessian t y (report t p)) (law p)) :
    (∫ y,upperHessian t y (report t p) ∂law p) = -op (jointInformation p) := by
  -- Matrices are recovered by evaluating their operators on the
  -- coordinate basis vectors and applying coordinate projections.
  apply (op).symm.injective
  rw [map_neg]
  change (op).symm (∫ y,upperHessian t y (report t p) ∂law p) = -(op).symm (op (jointInformation p))
  rw [(op).symm_apply_apply]
  ext i j
  let v : W := EuclideanSpace.single j 1
  let ev : (W→L[ℝ] W)→L[ℝ] ℝ :=
    (pr i).comp (ContinuousLinearMap.apply ℝ W v)
  have he (M : Matrix (Fin 3) (Fin 3) ℝ) : ev (op M)=M i j := by
    change (op M v) i=M i j
    rw [show (op M v) i=(M *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [v,PiLp.ofLp_single,Matrix.col_apply]
  rw [← he ((op).symm (∫ y,upperHessian t y (report t p) ∂law p)),
    (op).apply_symm_apply,← ev.integral_comp_comm hi]
  simp only [Function.comp_def,upperHessian,upperHessianMatrix_truth,he,Matrix.neg_apply]
  exact truthMatrix_entry_mean hp i j


theorem upperScore_continuous_obs (t : ℝ) {z : W} (hz : z∈jointDomain) :
    Continuous (fun y ↦ upperScore t y z) := by
  have hc : Continuous (fun y : ℝ ↦ exp y/2) := continuous_exp.div_const 2
  have hd : Continuous (fun y : ℝ ↦ gap t y (z 0)) := by
    change Continuous (fun y : ℝ ↦ t+exp y-z 0)
    fun_prop
  have hzc : Continuous (fun y : ℝ ↦ 1-gap t y (z 0)/(exp y/2)) :=
    continuous_const.sub (hd.div hc (fun y ↦ (half_pos (exp_pos y)).ne'))
  have hg0 : Continuous (fun y ↦ G0 t y (z 0)) := by
    unfold G0 Frechet.smoothGap
    exact hd.add (hc.mul ((Real.continuous_rpow_const (by norm_num : 0≤(5/2:ℝ))).comp hzc))
  have hg1 : Continuous (fun y ↦ G1 t y (z 0)) := by
    have he (y : ℝ) : G1 t y (z 0)=1-(5/2)*(1-gap t y (z 0)/(exp y/2))^(3/2:ℝ) :=
      (Frechet.smoothGap_hasDerivAt (half_pos (exp_pos y)) _).deriv
    simp_rw [he]
    exact continuous_const.sub (continuous_const.mul
      ((Real.continuous_rpow_const (by norm_num : 0≤(3/2:ℝ))).comp hzc))
  have ho : Continuous (fun y ↦ obs t y z) := hg0.log (fun y ↦ (G0_pos t y (z 0)).ne')
  have hr : Continuous (fun y ↦ ratio t y z) := hg1.div hg0 (fun y ↦ (G0_pos t y (z 0)).ne')
  have hA : Continuous (fun w ↦ FatigueFixedThresholdLocal.obsDerivative w (tail z)) := by
    unfold FatigueFixedThresholdLocal.obsDerivative
    have h : ∀ y : ℝ, exp y+(tail z) 1≠0 := fun y ↦ (add_pos (exp_pos _) (show tail z∈domain from hz).2).ne'
    fun_prop
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  refine Fin.cases ?_ (fun j ↦ ?_) i
  · exact (continuous_const.sub (hA.comp ho)).mul hr
  · exact (PiLp.continuous_apply 2 _ j).comp ((FatigueFixedThresholdLocal.continuous_score (show tail z∈domain from hz)).comp ho)

theorem localData_nonempty {p : V} (hp : p∈domain) (t : ℝ) :
    Nonempty (RelativeScoreLLN.LocalData (law p) (interiorPoint hp t)
      (upper t) (upperScore t) (fun y ↦ upperHessian t y (report t p))) := by
  let z := report t p
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (isOpen_jointDomain.mem_nhds (report_mem hp t))
  let ρ := min (r/2) 1
  have hρ : 0<ρ := lt_min (half_pos hr) one_pos
  have hD : Metric.closedBall z ρ⊆jointDomain := by
    intro q hq
    exact hsub (Metric.mem_ball.mpr ((Metric.mem_closedBall.mp hq).trans_lt
      ((min_le_left _ _).trans_lt (by linarith))))
  let S := tail '' Metric.closedBall z ρ
  have hS : IsCompact S := (isCompact_closedBall _ _).image tail_continuous
  have hSD : S⊆domain := by
    rintro _ ⟨q,hq,rfl⟩
    exact hD hq
  obtain ⟨E,hEi,hE⟩ := envelope hp hS hSD t
  have hB (y : ℝ) (q : W) (hq : q∈Metric.closedBall z ρ) : ‖upperHessian t y q‖≤E y := by
    apply hE _ _ ⟨q,hq,rfl⟩
    have hh : |q 0-t|≤‖q-z‖ := by
      simpa [Real.norm_eq_abs,z,report_zero] using PiLp.norm_apply_le (q-z) 0
    exact hh.trans ((Metric.mem_closedBall.mp hq).trans (min_le_right _ _))
  have hzt : z∈Metric.closedBall z ρ := Metric.mem_closedBall_self hρ.le
  have hHm := (truthHessian_continuous t hp).measurable
  refine ⟨⟨ρ,hρ,hD,fun y q hq ↦ upper_deriv (hD hq) t y,
    fun y q hq ↦ (upperScore_deriv (hD hq) t y).continuousAt.continuousWithinAt,
    fun q hq ↦ (upperScore_continuous_obs t (hD ‹q∈Metric.closedBall z ρ›)).measurable,
    hHm,hEi.mono' hHm.aestronglyMeasurable (ae_of_all _ fun y ↦ hB y z hzt),
    ae_of_all _ fun y ↦ upperScore_deriv (report_mem hp t) t y,
    E,hEi,?_⟩⟩
  exact ae_of_all _ fun y q hq ↦
    Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le
      (fun w hw ↦ (upperScore_deriv (hD hw) t y).hasFDerivWithinAt)
      (fun w hw ↦ hB y w hw) (convex_closedBall _ _) hzt hq

noncomputable def localData {p : V} (hp : p∈domain) (t : ℝ) :
    RelativeScoreLLN.LocalData (law p) (interiorPoint hp t)
      (upper t) (upperScore t) (fun y ↦ upperHessian t y (report t p)) :=
  Classical.choice (localData_nonempty hp t)

theorem upperScoreMoments {p : V} (hp : p∈domain) (t : ℝ) :
    ScoreMoments (law p) (fun y ↦ upperScore t y (report t p)) (jointInformation p) := by
  simp_rw [upperScore_truth]
  exact jointScoreMoments hp

theorem upperMeanHessian {p : V} (hp : p∈domain) (t : ℝ) :
    (∫ y,upperHessian t y (report t p) ∂law p) = -op (jointInformation p) :=
  joint_mean_hessian hp t (localData hp t).integrable_hessian

end Asymptotics.FatigueMoving
end
