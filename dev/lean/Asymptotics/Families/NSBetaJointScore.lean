module

public import Asymptotics.Families.ParetoClanJointScore
public import Asymptotics.Families.NSBetaOneEdgeLocal
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real Matrix RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.NSBetaJoint

local notation "W" => EuclideanSpace ℝ (Fin 4)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
local notation "ψ" => TrGamma.psi

def betaParam (a b : ℝ) : GB2.Parameter := WithLp.toLp 2 ![1,a,b,1]

theorem betaParam_domain {a b : ℝ} (ha : 0<a) (hb : 0<b) :
    betaParam a b∈GB2.domain := ⟨one_pos,ha,hb,one_pos⟩

noncomputable abbrev law (a b : ℝ) := GB2.law (betaParam a b)

noncomputable def shapeScore (a b y : ℝ) (i : Fin 2) :=
  GB2.score y (betaParam a b) (if i=0 then 1 else 2)

noncomputable def score (a b y : ℝ) : W :=
  WithLp.toLp 2 ![b-(a-1)*exp (-y),(b-1)*exp y-a,shapeScore a b y 0,shapeScore a b y 1]

theorem shapeScore_zero (a b y : ℝ) :
    shapeScore a b y 0=ψ (a+b)-ψ a+log (sigmoid y) := by
  simp [shapeScore,GB2.score,betaParam]

theorem shapeScore_one (a b y : ℝ) :
    shapeScore a b y 1=ψ (a+b)-ψ b+log (1-sigmoid y) := by
  simp [shapeScore,GB2.score,betaParam]

theorem score_continuous (a b : ℝ) : Continuous (score a b) := by
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact continuous_const.sub ((continuous_exp.comp continuous_neg).const_mul _)
  · exact (continuous_exp.const_mul _).sub continuous_const
  · exact (PiLp.continuous_apply 2 _ 1).comp (GB2.continuous_score (betaParam a b))
  · exact (PiLp.continuous_apply 2 _ 2).comp (GB2.continuous_score (betaParam a b))

theorem exp_integrable {a b : ℝ} (ha : 0<a) (hb : 0<b) {t : ℝ} (ht : -a<t) (ht' : t<b) :
    Integrable (fun y ↦ exp (t*y)) (law a b) := by
  apply ParetoClanThreshold.exp_integrable (betaParam_domain ha hb)
  · simpa [betaParam] using ht
  · simpa [betaParam] using ht'

theorem exp_memLp {a b : ℝ} (ha : 2<a) (hb : 2<b) :
    MemLp exp 2 (law a b) ∧ MemLp (fun y ↦ exp (-y)) 2 (law a b) := by
  have hi := exp_integrable (by linarith : 0<a) (by linarith : 0<b) (t:=2) (by linarith) hb
  have hj := exp_integrable (by linarith : 0<a) (by linarith : 0<b) (t:= -2) (by linarith) (by linarith)
  constructor
  · apply (memLp_two_iff_integrable_sq continuous_exp.aestronglyMeasurable).mpr
    convert hi using 1
    ext y
    rw [← exp_nat_mul]
    norm_num
  · apply (memLp_two_iff_integrable_sq (continuous_exp.comp continuous_neg).aestronglyMeasurable).mpr
    convert hj using 1
    ext y
    change exp (-y)^2=exp (-2*y)
    rw [← exp_nat_mul]
    norm_num

theorem coordinate_memLp {a b : ℝ} (ha : 2<a) (hb : 2<b) (i : Fin 4) :
    MemLp (fun y ↦ score a b y i) 2 (law a b) := by
  let := GB2.law_isProbabilityMeasure (betaParam_domain (by linarith : 0<a) (by linarith : 0<b))
  obtain ⟨h₁,h₂⟩ := exp_memLp ha hb
  fin_cases i
  · exact (memLp_const b).sub (h₂.const_mul (a-1))
  · exact (h₁.const_mul (b-1)).sub (memLp_const a)
  · have h := (GB2.scoreMoments (betaParam_domain (by linarith : 0<a) (by linarith : 0<b))).square_integrable
      (EuclideanSpace.single (1:Fin 4) 1)
    simpa [score,shapeScore,PiLp.inner_apply,Real.inner_apply,PiLp.ofLp_single,Pi.single_apply] using h
  · have h := (GB2.scoreMoments (betaParam_domain (by linarith : 0<a) (by linarith : 0<b))).square_integrable
      (EuclideanSpace.single (2:Fin 4) 1)
    simpa [score,shapeScore,PiLp.inner_apply,Real.inner_apply,PiLp.ofLp_single,Pi.single_apply] using h

theorem projection_memLp {a b : ℝ} (ha : 2<a) (hb : 2<b) (v : W) :
    MemLp (fun y ↦ ⟪score a b y,v⟫_ℝ) 2 (law a b) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (coordinate_memLp ha hb i).mul_const (v i)

noncomputable def weighted (a b k y : ℝ) :=
  ParetoClanThreshold.weightedDensity (betaParam a b) k y

theorem weighted_bot {a b : ℝ} (ha : 0<a) (hb : 0<b) {k : ℝ} (hk : 0<a+k) :
    Tendsto (weighted a b k) atBot (𝓝 0) :=
  ParetoClanThreshold.weightedDensity_bot (betaParam_domain ha hb) (by simpa [betaParam] using hk)

theorem weighted_top {a b : ℝ} (ha : 0<a) (hb : 0<b) {k : ℝ} (hk : k<b) :
    Tendsto (weighted a b k) atTop (𝓝 0) :=
  ParetoClanThreshold.weightedDensity_top (betaParam_domain ha hb) (by simp [betaParam]; linarith)

theorem weighted_mul_exp (a b k t y : ℝ) :
    exp (t*y)*weighted a b k y=weighted a b (k+t) y := by
  unfold weighted ParetoClanThreshold.weightedDensity
  rw [← exp_add]
  congr 1
  ring

theorem weighted_deriv (a b k y : ℝ) :
    HasDerivAt (weighted a b k)
      ((a-(a+b)*sigmoid y+k)*weighted a b k y) y := by
  have H := ParetoClanThreshold.weightedDensity_deriv (betaParam a b) k y
  unfold weighted
  apply H.congr_deriv
  simp [betaParam,GB2.obsDerivative]

noncomputable def transportLower (a b y : ℝ) :=
  weighted a b 0 y+weighted a b (-1) y

noncomputable def transportUpper (a b y : ℝ) :=
  weighted a b 0 y+weighted a b 1 y

theorem lower_transport_eq (a b y : ℝ) :
    transportLower a b y=(1+exp (-y))*weighted a b 0 y := by
  unfold transportLower
  rw [add_mul,one_mul,show exp (-y)=exp ((-1:ℝ)*y) by ring_nf,weighted_mul_exp,zero_add]

theorem upper_transport_eq (a b y : ℝ) :
    transportUpper a b y=(1+exp y)*weighted a b 0 y := by
  unfold transportUpper
  rw [add_mul,one_mul,show exp y*weighted a b 0 y=weighted a b 1 y by simpa only [one_mul,zero_add] using weighted_mul_exp a b 0 1 y]

theorem sigmoid_inv (y : ℝ) : (1+exp (-y))*sigmoid y=1 := by
  rw [sigmoid_def,mul_inv_cancel₀ (by positivity)]

theorem sigmoid_compl_inv (y : ℝ) : (1+exp y)*(1-sigmoid y)=1 := by
  rw [sigmoid_def,exp_neg]
  field_simp [(exp_pos y).ne',show 1+(exp y)⁻¹≠0 by positivity]
  <;> ring

theorem lower_transport_deriv (a b y : ℝ) :
    HasDerivAt (transportLower a b)
      (-(score a b y 0*weighted a b 0 y)) y := by
  have H := (weighted_deriv a b 0 y).add (weighted_deriv a b (-1) y)
  convert H using 1
  · rfl
  · unfold score
    change -((b-(a-1)*exp (-y))*weighted a b 0 y)=_
    rw [← show exp (-y)*weighted a b 0 y=weighted a b (-1) y by
      simpa using weighted_mul_exp a b 0 (-1) y]
    have he := sigmoid_inv y
    nlinarith only [congrArg (fun x : ℝ ↦ x*(a+b)*weighted a b 0 y) he]

theorem upper_transport_deriv (a b y : ℝ) :
    HasDerivAt (transportUpper a b)
      (-(score a b y 1*weighted a b 0 y)) y := by
  have H := (weighted_deriv a b 0 y).add (weighted_deriv a b 1 y)
  convert H using 1
  · rfl
  · unfold score
    change -(((b-1)*exp y-a)*weighted a b 0 y)=_
    rw [← show exp y*weighted a b 0 y=weighted a b 1 y by
      simpa using weighted_mul_exp a b 0 1 y]
    have he := sigmoid_compl_inv y
    nlinarith only [congrArg (fun x : ℝ ↦ x*(a+b)*weighted a b 0 y) he]

theorem lower_transport_tail {a b : ℝ} (ha : 2<a) (hb : 2<b) :
    Tendsto (transportLower a b) atBot (𝓝 0) ∧ Tendsto (transportLower a b) atTop (𝓝 0) := by
  have ha' : 0<a := by linarith
  have hb' : 0<b := by linarith
  constructor
  · change Tendsto (fun y ↦ weighted a b 0 y+weighted a b (-1) y) atBot (𝓝 0)
    simpa only [zero_add] using
      (weighted_bot ha' hb' (k:=0) (by linarith)).add (weighted_bot ha' hb' (k:= -1) (by linarith))
  · change Tendsto (fun y ↦ weighted a b 0 y+weighted a b (-1) y) atTop (𝓝 0)
    simpa only [zero_add] using
      (weighted_top ha' hb' (k:=0) (by linarith)).add (weighted_top ha' hb' (k:= -1) (by linarith))

theorem upper_transport_tail {a b : ℝ} (ha : 2<a) (hb : 2<b) :
    Tendsto (transportUpper a b) atBot (𝓝 0) ∧ Tendsto (transportUpper a b) atTop (𝓝 0) := by
  have ha' : 0<a := by linarith
  have hb' : 0<b := by linarith
  constructor
  · change Tendsto (fun y ↦ weighted a b 0 y+weighted a b (1) y) atBot (𝓝 0)
    simpa only [zero_add] using
      (weighted_bot ha' hb' (k:=0) (by linarith)).add (weighted_bot ha' hb' (k:= 1) (by linarith))
  · change Tendsto (fun y ↦ weighted a b 0 y+weighted a b (1) y) atTop (𝓝 0)
    simpa only [zero_add] using
      (weighted_top ha' hb' (k:=0) (by linarith)).add (weighted_top ha' hb' (k:= 1) (by linarith))

theorem weighted_zero (a b y : ℝ) : weighted a b 0 y=exp (GB2.logDensity y (betaParam a b)) := by
  simp [weighted,ParetoClanThreshold.weightedDensity]

theorem coordinate_mean {a b : ℝ} (ha : 2<a) (hb : 2<b) (i : Fin 4) :
    (∫ y,score a b y i ∂law a b)=0 := by
  let := GB2.law_isProbabilityMeasure (betaParam_domain (by linarith : 0<a) (by linarith : 0<b))
  have hi := ((coordinate_memLp ha hb i).integrable (by norm_num))
  fin_cases i
  · have hd (y : ℝ) : HasDerivAt (transportLower a b)
        (-(exp (GB2.logDensity y (betaParam a b))*score a b y 0)) y := by
      simpa [weighted_zero,mul_comm] using lower_transport_deriv a b y
    have hInt := ((ParetoClanThreshold.integrable_density_mul _ _).mp hi).neg
    have he := integral_of_hasDerivAt_of_tendsto hd hInt
      (lower_transport_tail ha hb).1 (lower_transport_tail ha hb).2
    rw [integral_neg,sub_self,neg_eq_zero,← ParetoClanThreshold.integral_density_mul] at he
    exact he
  · have hd (y : ℝ) : HasDerivAt (transportUpper a b)
        (-(exp (GB2.logDensity y (betaParam a b))*score a b y 1)) y := by
      simpa [weighted_zero,mul_comm] using upper_transport_deriv a b y
    have hInt := ((ParetoClanThreshold.integrable_density_mul _ _).mp hi).neg
    have he := integral_of_hasDerivAt_of_tendsto hd hInt
      (upper_transport_tail ha hb).1 (upper_transport_tail ha hb).2
    rw [integral_neg,sub_self,neg_eq_zero,← ParetoClanThreshold.integral_density_mul] at he
    exact he
  · have h := (GB2.scoreMoments (betaParam_domain (by linarith : 0<a) (by linarith : 0<b))).centered
      (EuclideanSpace.single (1:Fin 4) 1)
    simpa [score,shapeScore,PiLp.inner_apply,Real.inner_apply,PiLp.ofLp_single,Pi.single_apply] using h
  · have h := (GB2.scoreMoments (betaParam_domain (by linarith : 0<a) (by linarith : 0<b))).centered
      (EuclideanSpace.single (2:Fin 4) 1)
    simpa [score,shapeScore,PiLp.inner_apply,Real.inner_apply,PiLp.ofLp_single,Pi.single_apply] using h

theorem projection_mean {a b : ℝ} (ha : 2<a) (hb : 2<b) (v : W) :
    (∫ y,⟪score a b y,v⟫_ℝ ∂law a b)=0 := by
  let := GB2.law_isProbabilityMeasure (betaParam_domain (by linarith : 0<a) (by linarith : 0<b))
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [integral_finsetSum _ (fun i _ ↦ ((coordinate_memLp ha hb i).mul_const (v i)).integrable (by norm_num))]
  simp_rw [integral_mul_const,coordinate_mean ha hb,zero_mul]
  simp

def shapeVector (v : W) : GB2.Parameter := WithLp.toLp 2 ![0,v 2,v 3,0]

theorem projection_eq (a b y : ℝ) (v : W) :
    ⟪score a b y,v⟫_ℝ=(b-(a-1)*exp (-y))*v 0+((b-1)*exp y-a)*v 1+
      ⟪GB2.score y (betaParam a b),shapeVector v⟫_ℝ := by
  simp [score,shapeScore,shapeVector,PiLp.inner_apply,Fin.sum_univ_four]; ring

theorem score_independent {a b : ℝ} (ha : 2<a) (hb : 2<b) (v : W)
    (h : ∃ c : ℝ,∀ y,⟪score a b y,v⟫_ℝ=c) : v=0 := by
  obtain ⟨c,hc⟩ := h
  have hp := betaParam_domain (by linarith : 0<a) (by linarith : 0<b)
  have he (y : ℝ) : exp y*c =
      (b*exp y-(a-1))*v 0+((b-1)*exp y^2-a*exp y)*v 1+
        exp y*⟪GB2.score y (betaParam a b),shapeVector v⟫_ℝ := by
    rw [← hc y,projection_eq,exp_neg]
    field_simp [(exp_pos y).ne']
  have hL := (((tendsto_exp_atBot.const_mul b).sub_const (a-1)).mul_const (v 0)).add
    ((((tendsto_exp_atBot.pow 2).const_mul (b-1)).sub (tendsto_exp_atBot.const_mul a)).mul_const (v 1))
  have hL := hL.add (ParetoClanJoint.nuisance_negligible hp (shapeVector v))
  have hL' : Tendsto (fun y ↦ exp y*c) atBot (𝓝 (-(a-1)*v 0)) := by
    simp only [mul_zero,zero_pow (by norm_num : (2:ℕ)≠0),sub_zero,zero_sub,zero_mul,add_zero] at hL
    exact hL.congr' (Eventually.of_forall fun y ↦ (he y).symm)
  have hv0 : v 0=0 := by
    have hh := tendsto_nhds_unique hL' (tendsto_exp_atBot.mul_const c)
    simp only [zero_mul] at hh
    exact (mul_eq_zero.mp hh).resolve_left (by linarith)
  have he' (y : ℝ) : exp (-y)*c =
      ((b-1)-a*exp (-y))*v 1+exp (-y)*⟪GB2.score y (betaParam a b),shapeVector v⟫_ℝ := by
    rw [← hc y,projection_eq,hv0,mul_zero,zero_add,exp_neg]
    field_simp [(exp_pos y).ne']
  have hExp : Tendsto (fun y : ℝ ↦ exp (-y)) atTop (𝓝 0) :=
    tendsto_exp_atBot.comp tendsto_neg_atTop_atBot
  have hL := (((hExp.const_mul a).const_sub (b-1)).mul_const (v 1)).add
    (ParetoClanJoint.nuisance_negligible_top hp (shapeVector v))
  have hL' : Tendsto (fun y ↦ exp (-y)*c) atTop (𝓝 ((b-1)*v 1)) := by
    simp only [mul_zero,sub_zero,add_zero] at hL
    exact hL.congr' (Eventually.of_forall fun y ↦ (he' y).symm)
  have hv1 : v 1=0 := by
    have hh := tendsto_nhds_unique hL' (hExp.mul_const c)
    simp only [zero_mul] at hh
    exact (mul_eq_zero.mp hh).resolve_left (by linarith)
  have hv : shapeVector v=0 := by
    apply GB2.score_independent hp
    refine ⟨c,fun y ↦ ?_⟩
    have h := hc y
    simpa only [projection_eq,hv0,hv1,mul_zero,zero_add] using h
  have hv2 : v 2=0 := congrArg (fun v : GB2.Parameter ↦ v 1) hv
  have hv3 : v 3=0 := congrArg (fun v : GB2.Parameter ↦ v 2) hv
  ext i
  fin_cases i <;> assumption

noncomputable def information (a b : ℝ) : Matrix (Fin 4) (Fin 4) ℝ :=
  fun i j ↦ cov[fun y ↦ score a b y i,fun y ↦ score a b y j;law a b]

theorem projection_variance {a b : ℝ} (ha : 2<a) (hb : 2<b) (v : W) :
    Var[fun y ↦ ⟪score a b y,v⟫_ℝ;law a b]=⟪op (information a b) v,v⟫_ℝ := by
  let := GB2.law_isProbabilityMeasure (betaParam_domain (by linarith : 0<a) (by linarith : 0<b))
  have h := coordinate_memLp ha hb
  rw [← covariance_self (projection_memLp ha hb v).aemeasurable,
    real_inner_comm v (op (information a b) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem information_posDef {a b : ℝ} (ha : 2<a) (hb : 2<b) :
    (information a b).PosDef := by
  let := GB2.law_isProbabilityMeasure (betaParam_domain (by linarith : 0<a) (by linarith : 0<b))
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : W := WithLp.toLp 2 x
  suffices hv : 0<Var[fun y ↦ ⟪score a b y,v⟫_ℝ;law a b] by
    rw [projection_variance ha hb,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hz
  have hae := ae_eq_integral_of_variance_eq_zero (projection_memLp ha hb v) hz
  have hac : (volume : Measure ℝ)≪law a b := GB2LogLaw.law_volume_ac _ _ _ _
  have he := Measure.eq_of_ae_eq (hac.ae_eq hae) ((score_continuous a b).inner continuous_const) continuous_const
  exact hx (congrArg WithLp.ofLp (score_independent ha hb v ⟨_,congrFun he⟩))

theorem scoreMoments {a b : ℝ} (ha : 2<a) (hb : 2<b) :
    ScoreMoments (law a b) (score a b) (information a b) :=
  ⟨information_posDef ha hb,(score_continuous a b).measurable,
    projection_memLp ha hb,projection_mean ha hb,projection_variance ha hb⟩

noncomputable def scoreDeriv (a b y : ℝ) : W :=
  WithLp.toLp 2 ![(a-1)*exp (-y),(b-1)*exp y,1-sigmoid y,-sigmoid y]

theorem score_coord_deriv {a b : ℝ} (ha : 2<a) (hb : 2<b) (y : ℝ) (i : Fin 4) :
    HasDerivAt (fun z ↦ score a b z i) (scoreDeriv a b y i) y := by
  have hp := betaParam_domain (by linarith : 0<a) (by linarith : 0<b)
  fin_cases i
  · have H := (((hasDerivAt_id y).neg.exp).const_mul (a-1)).const_sub b
    convert H using 1
    · rfl
    · simp [scoreDeriv]
  · have H := ((hasDerivAt_exp y).const_mul (b-1)).sub_const a
    exact H
  · have H := ParetoClanJoint.obsScore_coord_deriv hp y (1:Fin 4)
    simpa [score,shapeScore,scoreDeriv,ParetoClanJoint.obsScore,betaParam] using H
  · have H := ParetoClanJoint.obsScore_coord_deriv hp y (2:Fin 4)
    simpa [score,shapeScore,scoreDeriv,ParetoClanJoint.obsScore,betaParam] using H

theorem scoreDeriv_memLp {a b : ℝ} (ha : 2<a) (hb : 2<b) (i : Fin 4) :
    MemLp (fun y ↦ scoreDeriv a b y i) 2 (law a b) := by
  let := GB2.law_isProbabilityMeasure (betaParam_domain (by linarith : 0<a) (by linarith : 0<b))
  obtain ⟨h₁,h₂⟩ := exp_memLp ha hb
  fin_cases i
  · exact h₂.const_mul _
  · exact h₁.const_mul _
  · apply (memLp_const (1:ℝ)).mono' (by
      change AEStronglyMeasurable (fun y : ℝ ↦ 1-sigmoid y) (law a b)
      exact (continuous_const.sub continuous_sigmoid).aestronglyMeasurable)
    exact ae_of_all _ fun y ↦ by
      change ‖1-sigmoid y‖≤1
      rw [Real.norm_of_nonneg (sub_nonneg.mpr (sigmoid_lt_one _).le)]
      linarith [sigmoid_pos y]
  · apply (memLp_const (1:ℝ)).mono' (by
      change AEStronglyMeasurable (fun y : ℝ ↦ -sigmoid y) (law a b)
      exact continuous_sigmoid.neg.aestronglyMeasurable)
    exact ae_of_all _ fun y ↦ by
      change ‖-sigmoid y‖≤1
      rw [norm_neg,Real.norm_of_nonneg (sigmoid_pos _).le]
      exact (sigmoid_lt_one _).le

theorem weighted_score_tail {a b : ℝ} (ha : 2<a) (hb : 2<b)
    (k : ℝ) (hk : |k|≤1) (i : Fin 4) :
    Tendsto (fun y ↦ score a b y i*weighted a b k y) atBot (𝓝 0) ∧
    Tendsto (fun y ↦ score a b y i*weighted a b k y) atTop (𝓝 0) := by
  have ha' : 0<a := by linarith
  have hb' : 0<b := by linarith
  have hp := betaParam_domain ha' hb'
  have hk' := abs_le.mp hk
  have hBot (r : ℝ) (hr : |r|≤2) := weighted_bot ha' hb' (k:=r) (by linarith [(abs_le.mp hr).1])
  have hTop (r : ℝ) (hr : |r|≤2) := weighted_top ha' hb' (k:=r) (by linarith [(abs_le.mp hr).2])
  have hk0 : |k|≤2 := hk.trans (by norm_num)
  have hkm : |k-1|≤2 := abs_le.mpr ⟨by linarith [hk'.1],by linarith [hk'.2]⟩
  have hkp : |k+1|≤2 := abs_le.mpr ⟨by linarith [hk'.1],by linarith [hk'.2]⟩
  fin_cases i
  · have he (y : ℝ) : score a b y 0*weighted a b k y =
        b*weighted a b k y-(a-1)*weighted a b (k-1) y := by
      change (b-(a-1)*exp (-y))*weighted a b k y=_
      rw [sub_mul,mul_assoc,show exp (-y)*weighted a b k y=weighted a b (k-1) y by
        simpa only [neg_one_mul,sub_eq_add_neg] using weighted_mul_exp a b k (-1) y]
    constructor
    · have H := ((hBot k hk0).const_mul b).sub ((hBot (k-1) hkm).const_mul (a-1))
      simp only [mul_zero,sub_zero] at H
      exact H.congr' (Eventually.of_forall fun y ↦ (he y).symm)
    · have H := ((hTop k hk0).const_mul b).sub ((hTop (k-1) hkm).const_mul (a-1))
      simp only [mul_zero,sub_zero] at H
      exact H.congr' (Eventually.of_forall fun y ↦ (he y).symm)
  · have he (y : ℝ) : score a b y 1*weighted a b k y =
        (b-1)*weighted a b (k+1) y-a*weighted a b k y := by
      change ((b-1)*exp y-a)*weighted a b k y=_
      rw [sub_mul,mul_assoc,show exp y*weighted a b k y=weighted a b (k+1) y by
        simpa only [one_mul] using weighted_mul_exp a b k 1 y]
    constructor
    · have H := ((hBot (k+1) hkp).const_mul (b-1)).sub ((hBot k hk0).const_mul a)
      simp only [mul_zero,sub_zero] at H
      exact H.congr' (Eventually.of_forall fun y ↦ (he y).symm)
    · have H := ((hTop (k+1) hkp).const_mul (b-1)).sub ((hTop k hk0).const_mul a)
      simp only [mul_zero,sub_zero] at H
      exact H.congr' (Eventually.of_forall fun y ↦ (he y).symm)
  · have hj (y : ℝ) : score a b y (2:Fin 4)=
        ⟪GB2.score y (betaParam a b),EuclideanSpace.single (1:Fin 4) 1⟫_ℝ := by
      simp [score,shapeScore,PiLp.inner_apply,Real.inner_apply,PiLp.ofLp_single,Pi.single_apply]
    constructor
    · have H := (ParetoClanJoint.nuisance_negligible hp (EuclideanSpace.single (1:Fin 4) 1)).mul (hBot (k-1) hkm)
      simp only [zero_mul] at H
      refine H.congr' (Eventually.of_forall fun y ↦ ?_)
      rw [mul_comm (exp y),mul_assoc,show exp y*weighted a b (k-1) y=weighted a b k y by
        simpa only [one_mul,sub_add_cancel] using weighted_mul_exp a b (k-1) 1 y]
      exact congrArg (fun x : ℝ ↦ x*weighted a b k y) (hj y).symm
    · have H := (ParetoClanJoint.nuisance_negligible_top hp (EuclideanSpace.single (1:Fin 4) 1)).mul (hTop (k+1) hkp)
      simp only [zero_mul] at H
      refine H.congr' (Eventually.of_forall fun y ↦ ?_)
      rw [mul_comm (exp (-y)),mul_assoc,show exp (-y)*weighted a b (k+1) y=weighted a b k y by
        simpa only [neg_one_mul,add_neg_cancel_right] using weighted_mul_exp a b (k+1) (-1) y]
      exact congrArg (fun x : ℝ ↦ x*weighted a b k y) (hj y).symm
  · have hj (y : ℝ) : score a b y (3:Fin 4)=
        ⟪GB2.score y (betaParam a b),EuclideanSpace.single (2:Fin 4) 1⟫_ℝ := by
      simp [score,shapeScore,PiLp.inner_apply,Real.inner_apply,PiLp.ofLp_single,Pi.single_apply]
    constructor
    · have H := (ParetoClanJoint.nuisance_negligible hp (EuclideanSpace.single (2:Fin 4) 1)).mul (hBot (k-1) hkm)
      simp only [zero_mul] at H
      refine H.congr' (Eventually.of_forall fun y ↦ ?_)
      rw [mul_comm (exp y),mul_assoc,show exp y*weighted a b (k-1) y=weighted a b k y by
        simpa only [one_mul,sub_add_cancel] using weighted_mul_exp a b (k-1) 1 y]
      exact congrArg (fun x : ℝ ↦ x*weighted a b k y) (hj y).symm
    · have H := (ParetoClanJoint.nuisance_negligible_top hp (EuclideanSpace.single (2:Fin 4) 1)).mul (hTop (k+1) hkp)
      simp only [zero_mul] at H
      refine H.congr' (Eventually.of_forall fun y ↦ ?_)
      rw [mul_comm (exp (-y)),mul_assoc,show exp (-y)*weighted a b (k+1) y=weighted a b k y by
        simpa only [neg_one_mul,add_neg_cancel_right] using weighted_mul_exp a b (k+1) (-1) y]
      exact congrArg (fun x : ℝ ↦ x*weighted a b k y) (hj y).symm

theorem lower_cross_mean {a b : ℝ} (ha : 2<a) (hb : 2<b) (i : Fin 4) :
    (∫ y,scoreDeriv a b y i*(1+exp (-y)) ∂law a b)=
      ∫ y,score a b y i*score a b y 0 ∂law a b := by
  let := GB2.law_isProbabilityMeasure (betaParam_domain (by linarith : 0<a) (by linarith : 0<b))
  let G (y : ℝ) := score a b y i*transportLower a b y
  have hI : MemLp (fun y : ℝ ↦ 1+exp (-y)) 2 (law a b) := (memLp_const 1).add (exp_memLp ha hb).2
  have hi : Integrable (fun y ↦ scoreDeriv a b y i*(1+exp (-y))) (law a b) :=
    (scoreDeriv_memLp ha hb i).integrable_mul hI
  have hj : Integrable (fun y ↦ score a b y i*score a b y 0) (law a b) :=
    (coordinate_memLp ha hb i).integrable_mul (coordinate_memLp ha hb 0)
  have hd (y : ℝ) : HasDerivAt G
      (exp (GB2.logDensity y (betaParam a b))*
        (scoreDeriv a b y i*(1+exp (-y))-score a b y i*score a b y 0)) y := by
    have H := (score_coord_deriv ha hb y i).mul (lower_transport_deriv a b y)
    convert H using 1
    rw [lower_transport_eq,weighted_zero]
    ring
  have hInt := (ParetoClanThreshold.integrable_density_mul _ _).mp (hi.sub hj)
  have hbot : Tendsto G atBot (𝓝 0) := by
    have H := (weighted_score_tail ha hb 0 (by norm_num) i).1.add
      (weighted_score_tail ha hb (-1) (by norm_num) i).1
    simp only [zero_add] at H
    refine H.congr' (Eventually.of_forall fun y ↦ ?_)
    unfold G transportLower
    ring
  have htop : Tendsto G atTop (𝓝 0) := by
    have H := (weighted_score_tail ha hb 0 (by norm_num) i).2.add
      (weighted_score_tail ha hb (-1) (by norm_num) i).2
    simp only [zero_add] at H
    refine H.congr' (Eventually.of_forall fun y ↦ ?_)
    unfold G transportLower
    ring
  have he := integral_of_hasDerivAt_of_tendsto hd hInt hbot htop
  rw [sub_self,← ParetoClanThreshold.integral_density_mul] at he
  have H := integral_sub hi hj
  change (∫ y,scoreDeriv a b y i*(1+exp (-y))-score a b y i*score a b y 0 ∂law a b)=_ at H
  rw [H] at he
  linarith

theorem upper_cross_mean {a b : ℝ} (ha : 2<a) (hb : 2<b) (i : Fin 4) :
    (∫ y,scoreDeriv a b y i*(1+exp y) ∂law a b)=
      ∫ y,score a b y i*score a b y 1 ∂law a b := by
  let := GB2.law_isProbabilityMeasure (betaParam_domain (by linarith : 0<a) (by linarith : 0<b))
  let G (y : ℝ) := score a b y i*transportUpper a b y
  have hI : MemLp (fun y : ℝ ↦ 1+exp y) 2 (law a b) := (memLp_const 1).add (exp_memLp ha hb).1
  have hi : Integrable (fun y ↦ scoreDeriv a b y i*(1+exp y)) (law a b) :=
    (scoreDeriv_memLp ha hb i).integrable_mul hI
  have hj : Integrable (fun y ↦ score a b y i*score a b y 1) (law a b) :=
    (coordinate_memLp ha hb i).integrable_mul (coordinate_memLp ha hb 1)
  have hd (y : ℝ) : HasDerivAt G
      (exp (GB2.logDensity y (betaParam a b))*
        (scoreDeriv a b y i*(1+exp y)-score a b y i*score a b y 1)) y := by
    have H := (score_coord_deriv ha hb y i).mul (upper_transport_deriv a b y)
    convert H using 1
    rw [upper_transport_eq,weighted_zero]
    ring
  have hInt := (ParetoClanThreshold.integrable_density_mul _ _).mp (hi.sub hj)
  have hbot : Tendsto G atBot (𝓝 0) := by
    have H := (weighted_score_tail ha hb 0 (by norm_num) i).1.add
      (weighted_score_tail ha hb 1 (by norm_num) i).1
    simp only [zero_add] at H
    refine H.congr' (Eventually.of_forall fun y ↦ ?_)
    unfold G transportUpper
    ring
  have htop : Tendsto G atTop (𝓝 0) := by
    have H := (weighted_score_tail ha hb 0 (by norm_num) i).2.add
      (weighted_score_tail ha hb 1 (by norm_num) i).2
    simp only [zero_add] at H
    refine H.congr' (Eventually.of_forall fun y ↦ ?_)
    unfold G transportUpper
    ring
  have he := integral_of_hasDerivAt_of_tendsto hd hInt hbot htop
  rw [sub_self,← ParetoClanThreshold.integral_density_mul] at he
  have H := integral_sub hi hj
  change (∫ y,scoreDeriv a b y i*(1+exp y)-score a b y i*score a b y 1 ∂law a b)=_ at H
  rw [H] at he
  linarith

end Asymptotics.NSBetaJoint
end
