module

public import Asymptotics.Families.ParetoClanJointEnvelope
public import Asymptotics.Families.RelativeScoreHeld

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.ParetoClanJoint

local notation "V" => GB2.Parameter
local notation "W" => EuclideanSpace ℝ (Fin 5)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 5 ↦ ℝ)

def report (t : ℝ) (p : V) : W :=
  WithLp.toLp 2 (Fin.cases t (fun i ↦ p i))

theorem report_zero (t : ℝ) (p : V) : report t p 0=t := rfl

theorem report_tail (t : ℝ) (p : V) : tail (report t p)=p := by
  ext i
  rfl

theorem report_mem {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) (t : ℝ) :
    report t p∈domain := by
  unfold domain
  simp [report_tail,hp,hreg]

def interiorPoint {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) (t : ℝ) :
    InteriorPoint W := ⟨domain,isOpen_domain,report t p,report_mem hp hreg t⟩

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

theorem upperScore_truth (t y : ℝ) (p : V) : upperScore t y (report t p)=score y p := by
  ext i
  refine Fin.cases ?_ (fun j ↦ ?_) i
  · rw [upperScore_zero,obs_truth,report_tail,ratio_truth,score_zero,ParetoClanThreshold.score]
  · rw [upperScore_succ,obs_truth,report_tail,score_succ]

noncomputable def truthMatrix (y : ℝ) (p : V) : Matrix (Fin 5) (Fin 5) ℝ :=
  let cross (i : Fin 4) := -obsScore y p i*exp (-y)
  Fin.cases (Fin.cases (ParetoClanThreshold.hessian y p) cross)
    (fun i ↦ Fin.cases (cross i) (GB2.hessianMatrix y p i))

theorem upperHessianMatrix_truth (t y : ℝ) (p : V) :
    upperHessianMatrix t y (report t p)=truthMatrix y p := by
  unfold upperHessianMatrix truthMatrix
  rw [obs_truth,report_tail,ratio_truth,ratio2_truth]
  have hh : (exp (-y))^2=exp (-2*y) := by rw [← exp_nat_mul]; norm_num
  ext i j
  refine Fin.cases ?_ (fun i' ↦ ?_) i
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · change (1-GB2.obsDerivative y p-ParetoClanThreshold.k y p)*(exp (-y))^2+
        (GB2.obsDerivative y p-1)*0= ParetoClanThreshold.hessian y p
      rw [hh,ParetoClanThreshold.hessian,mul_zero,add_zero]
    · change -exp (-y)*obsScore y p j'= -obsScore y p j'*exp (-y)
      ring
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · change -exp (-y)*obsScore y p i'= -obsScore y p i'*exp (-y)
      ring
    · rfl

theorem hessianEntry_continuous (p : V) (i j : Fin 4) :
    Continuous (fun y ↦ GB2.hessianMatrix y p i j) := by
  let v : V := EuclideanSpace.single j 1
  have he (y : ℝ) : (GB2.hessian y p v) i=GB2.hessianMatrix y p i j := by
    rw [show (GB2.hessian y p v) i=(GB2.hessianMatrix y p *ᵥ v.ofLp) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [v,PiLp.ofLp_single,Matrix.col_apply]
  simp_rw [← he]
  exact (PiLp.continuous_apply 2 _ i).comp
    ((ContinuousLinearMap.apply ℝ V v).continuous.comp (GB2.continuous_hessian p))

theorem truthMatrix_continuous (p : V) : Continuous (fun y ↦ truthMatrix y p) := by
  apply continuous_pi
  intro i
  apply continuous_pi
  intro j
  refine Fin.cases ?_ (fun i' ↦ ?_) i
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · exact ParetoClanThreshold.hessian_continuous p
    · exact (((PiLp.continuous_apply 2 _ j').comp (obsScore_continuous p)).neg).mul
        (continuous_exp.comp continuous_neg)
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · exact (((PiLp.continuous_apply 2 _ i').comp (obsScore_continuous p)).neg).mul
        (continuous_exp.comp continuous_neg)
    · exact hessianEntry_continuous p i' j'

theorem truthHessian_continuous (t : ℝ) (p : V) :
    Continuous (fun y ↦ upperHessian t y (report t p)) := by
  simp_rw [upperHessian,upperHessianMatrix_truth]
  have hOp : Continuous (op : Matrix (Fin 5) (Fin 5) ℝ → _) :=
    (op : Matrix (Fin 5) (Fin 5) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  exact hOp.comp (truthMatrix_continuous p)

theorem nuisance_entry_mean {p : V} (hp : p∈GB2.domain) (i j : Fin 4) :
    (∫ y,GB2.hessianMatrix y p i j ∂GB2.law p)= -GB2.information p i j := by
  let v : V := EuclideanSpace.single j 1
  let ev : (V→L[ℝ] V)→L[ℝ] ℝ :=
    (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ) i).comp (ContinuousLinearMap.apply ℝ V v)
  have hi : Integrable (fun y ↦ GB2.hessian y p) (GB2.law p) :=
    LocalDensity.hessian_integrable GB2.regularDensity hp
  have he (M : Matrix (Fin 4) (Fin 4) ℝ) : ev (op M)=M i j := by
    change (op M v) i=M i j
    rw [show (op M v) i=(M *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [v,PiLp.ofLp_single,Matrix.col_apply]
  have hh := congrArg ev (GB2.mean_hessian hp)
  rw [← ev.integral_comp_comm hi,map_neg,he] at hh
  simpa only [Function.comp_def,GB2.hessian,he] using hh

theorem information_entry {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) (i j : Fin 5) :
    information p i j=∫ y,score y p i*score y p j ∂GB2.law p := by
  let := GB2.law_isProbabilityMeasure hp
  rw [information,covariance_eq_sub (coordinate_memLp hp hreg i) (coordinate_memLp hp hreg j),
    coordinate_mean hp hreg i,zero_mul,sub_zero]
  rfl

theorem truthMatrix_entry_mean {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) (i j : Fin 5) :
    (∫ y,truthMatrix y p i j ∂GB2.law p)= -information p i j := by
  refine Fin.cases ?_ (fun i' ↦ ?_) i
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · rw [information_entry hp hreg]
      simp only [truthMatrix,Fin.cases_zero,score_zero,← pow_two]
      exact ParetoClanThreshold.mean_hessian hp hreg
    · rw [information_entry hp hreg]
      simp only [truthMatrix,Fin.cases_zero,Fin.cases_succ,score_zero,score_succ]
      exact cross_mean hp hreg j'
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · rw [information_entry hp hreg]
      simp only [truthMatrix,Fin.cases_zero,Fin.cases_succ,score_zero,score_succ]
      simpa [mul_comm] using cross_mean hp hreg i'
    · change (∫ y,GB2.hessianMatrix y p i' j' ∂GB2.law p)= -information p i'.succ j'.succ
      rw [nuisance_entry_mean hp]
      rfl

theorem mean_hessian {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) (t : ℝ)
    (hi : Integrable (fun y ↦ upperHessian t y (report t p)) (GB2.law p)) :
    (∫ y,upperHessian t y (report t p) ∂GB2.law p) = -op (information p) := by
  -- Matrices are recovered by evaluating their operators on the
  -- coordinate basis vectors and applying coordinate projections.
  apply (op).symm.injective
  rw [map_neg]
  change (op).symm (∫ y,upperHessian t y (report t p) ∂GB2.law p) = -(op).symm (op (information p))
  rw [(op).symm_apply_apply]
  ext i j
  let v : W := EuclideanSpace.single j 1
  let ev : (W→L[ℝ] W)→L[ℝ] ℝ :=
    (pr i).comp (ContinuousLinearMap.apply ℝ W v)
  have he (M : Matrix (Fin 5) (Fin 5) ℝ) : ev (op M)=M i j := by
    change (op M v) i=M i j
    rw [show (op M v) i=(M *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [v,PiLp.ofLp_single,Matrix.col_apply]
  rw [← he ((op).symm (∫ y,upperHessian t y (report t p) ∂GB2.law p)),
    (op).apply_symm_apply,← ev.integral_comp_comm hi]
  simp only [Function.comp_def,upperHessian,upperHessianMatrix_truth,he,Matrix.neg_apply]
  exact truthMatrix_entry_mean hp hreg i j


theorem upperScore_continuous_obs (t : ℝ) (z : W) :
    Continuous (fun y ↦ upperScore t y z) := by
  have hc : Continuous (fun y : ℝ ↦ exp y/2) := continuous_exp.div_const 2
  have hd : Continuous (fun y : ℝ ↦ gap t y (z 0)) := by
    change Continuous (fun y : ℝ ↦ t+exp y-z 0)
    fun_prop
  have hz : Continuous (fun y : ℝ ↦ 1-gap t y (z 0)/(exp y/2)) :=
    continuous_const.sub (hd.div hc (fun y ↦ (half_pos (exp_pos y)).ne'))
  have hg0 : Continuous (fun y ↦ G0 t y (z 0)) := by
    unfold G0 Frechet.smoothGap
    exact hd.add (hc.mul ((Real.continuous_rpow_const (by norm_num : 0≤(5/2:ℝ))).comp hz))
  have hg1 : Continuous (fun y ↦ G1 t y (z 0)) := by
    have he (y : ℝ) : G1 t y (z 0)=1-(5/2)*(1-gap t y (z 0)/(exp y/2))^(3/2:ℝ) :=
      (Frechet.smoothGap_hasDerivAt (half_pos (exp_pos y)) _).deriv
    simp_rw [he]
    exact continuous_const.sub (continuous_const.mul
      ((Real.continuous_rpow_const (by norm_num : 0≤(3/2:ℝ))).comp hz))
  have ho : Continuous (fun y ↦ obs t y z) := hg0.log (fun y ↦ (G0_pos t y (z 0)).ne')
  have hr : Continuous (fun y ↦ ratio t y z) := hg1.div hg0 (fun y ↦ (G0_pos t y (z 0)).ne')
  have hA : Continuous (fun w ↦ GB2.obsDerivative w (tail z)) := by
    unfold GB2.obsDerivative
    fun_prop
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 5 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  refine Fin.cases ?_ (fun j ↦ ?_) i
  · exact (continuous_const.sub (hA.comp ho)).mul hr
  · exact (PiLp.continuous_apply 2 _ j).comp ((GB2.continuous_score (tail z)).comp ho)

theorem localData_nonempty {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) (t : ℝ) :
    Nonempty (RelativeScoreLLN.LocalData (GB2.law p) (interiorPoint hp hreg t)
      (upper t) (upperScore t) (fun y ↦ upperHessian t y (report t p))) := by
  let z := report t p
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (isOpen_domain.mem_nhds (report_mem hp hreg t))
  let ρ := min (r/2) 1
  have hρ : 0<ρ := lt_min (half_pos hr) one_pos
  have hD : Metric.closedBall z ρ⊆domain := by
    intro q hq
    exact hsub (Metric.mem_ball.mpr ((Metric.mem_closedBall.mp hq).trans_lt
      ((min_le_left _ _).trans_lt (by linarith))))
  let S := tail '' Metric.closedBall z ρ
  have hS : IsCompact S := (isCompact_closedBall _ _).image tail_continuous
  have hSD : S⊆GB2.domain := by
    rintro _ ⟨q,hq,rfl⟩
    exact (hD hq).1
  obtain ⟨E,hEi,hE⟩ := envelope hp hreg hS hSD t
  have hB (y : ℝ) (q : W) (hq : q∈Metric.closedBall z ρ) : ‖upperHessian t y q‖≤E y := by
    apply hE _ _ ⟨q,hq,rfl⟩
    have hh : |q 0-t|≤‖q-z‖ := by
      simpa [Real.norm_eq_abs,z,report_zero] using PiLp.norm_apply_le (q-z) 0
    exact hh.trans ((Metric.mem_closedBall.mp hq).trans (min_le_right _ _))
  have hzt : z∈Metric.closedBall z ρ := Metric.mem_closedBall_self hρ.le
  have hHm := (truthHessian_continuous t p).measurable
  refine ⟨⟨ρ,hρ,hD,fun y q hq ↦ upper_deriv (hD hq) t y,
    fun y q hq ↦ (upperScore_deriv (hD hq) t y).continuousAt.continuousWithinAt,
    fun q _ ↦ (upperScore_continuous_obs t q).measurable,
    hHm,hEi.mono' hHm.aestronglyMeasurable (ae_of_all _ fun y ↦ hB y z hzt),
    ae_of_all _ fun y ↦ upperScore_deriv (report_mem hp hreg t) t y,
    E,hEi,?_⟩⟩
  exact ae_of_all _ fun y q hq ↦
    Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le
      (fun w hw ↦ (upperScore_deriv (hD hw) t y).hasFDerivWithinAt)
      (fun w hw ↦ hB y w hw) (convex_closedBall _ _) hzt hq

noncomputable def localData {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) (t : ℝ) :
    RelativeScoreLLN.LocalData (GB2.law p) (interiorPoint hp hreg t)
      (upper t) (upperScore t) (fun y ↦ upperHessian t y (report t p)) :=
  Classical.choice (localData_nonempty hp hreg t)

theorem upperScoreMoments {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) (t : ℝ) :
    ScoreMoments (GB2.law p) (fun y ↦ upperScore t y (report t p)) (information p) := by
  simp_rw [upperScore_truth]
  exact scoreMoments hp hreg

theorem upperMeanHessian {p : V} (hp : p∈GB2.domain) (hreg : 2<p 0*p 1) (t : ℝ) :
    (∫ y,upperHessian t y (report t p) ∂GB2.law p) = -op (information p) :=
  mean_hessian hp hreg t (localData hp hreg t).integrable_hessian

end Asymptotics.ParetoClanJoint
end
