module

public import Asymptotics.Families.FatigueHeldAlphaLocal
public import Asymptotics.Local.Root
public import Asymptotics.Families.LocalDensity
public import Asymptotics.Held.CoordinateGeneral
public import Asymptotics.Families.TrGammaLocal
public import Asymptotics.Families.BetaPrimeCommon
import all Asymptotics.Local.Near
import all Asymptotics.Families.FatigueHeldAlphaLocal
import all Asymptotics.ExpFamily.Held.Basic
import all Asymptotics.ExpFamily.Families.Held
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.MeasureTheory.Function.JacobianOneDim

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
open scoped ENNReal NNReal InnerProductSpace Matrix

namespace Asymptotics.FatigueFixedThresholdLocal

noncomputable section

abbrev V := EuclideanSpace ℝ (Fin 2)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

def domain : Set V := {p | 0 < p 0 ∧ 0 < p 1}

/-- Reported coordinates (alpha,beta); log-excess observations. -/
def logDensity (y : ℝ) (p : V) : ℝ :=
  UnivariateML.Fatigue.logDensity (p 0) (p 1) (exp y)+y

def law (p : V) : Measure ℝ := LocalDensity.law logDensity p

def score (y : ℝ) (p : V) : V :=
  let a := p 0
  let b := p 1
  let t := exp y
  WithLp.toLp 2 ![-a⁻¹+(t*b⁻¹+t⁻¹*b-2)*(a⁻¹)^3,
    (t+b)⁻¹-(1/2)*b⁻¹+(t*(b⁻¹)^2-t⁻¹)*((a⁻¹)^2*(1/2))]

def hessianMatrix (y : ℝ) (p : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  let a := p 0
  let b := p 1
  let t := exp y
  let Q := t/b+b/t-2
  let M := (-t/b^2+1/t)/a^3
  !![(a^2)⁻¹-3*Q/a^4,M;M,-((t+b)^2)⁻¹+(b^2)⁻¹/2-t/(a^2*b^3)]

def hessian (y : ℝ) (p : V) : V →L[ℝ] V := op (hessianMatrix y p)

theorem isOpen_domain : IsOpen domain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 0)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1))

theorem logDensity_eq (y : ℝ) (p : V) :
    logDensity y p = log (exp y+p 1)-y/2-log (p 1)/2-log (2*p 0)-
      log (2*π)/2-(exp y/p 1+p 1/exp y-2)/(2*(p 0)^2) := by
  unfold logDensity UnivariateML.Fatigue.logDensity
  rw [log_exp]
  ring

theorem hasFDerivAt_logDensity {p : V} (hp : p ∈ domain) (y : ℝ) :
    HasFDerivAt (logDensity y) (innerSL ℝ (score y p)) p := by
  let t := exp y
  have ht : 0 < t := exp_pos _
  have ha := (pr 0).hasFDerivAt (x := p)
  have hb := (pr 1).hasFDerivAt (x := p)
  have hIa := (hasDerivAt_inv hp.1.ne').comp_hasFDerivAt p ha
  have hIb := (hasDerivAt_inv hp.2.ne').comp_hasFDerivAt p hb
  have hQ := ((hIb.const_mul t).add (hb.const_mul t⁻¹)).sub_const 2
  have hT := (hQ.mul ((hIa.pow 2).const_mul (1/2:ℝ)))
  have hL := ((hb.const_add t).log (add_pos ht hp.2).ne').sub_const (y/2)
  have h := (((hL.sub ((hb.log hp.2.ne').const_mul (1/2:ℝ))).sub ((ha.const_mul 2).log
      (mul_pos (by norm_num) hp.1).ne')).sub_const (log (2*π)/2)).sub hT
  have he : logDensity y =ᶠ[𝓝 p] (fun q ↦ log (t+q 1)-y/2-
    (1/2)*log (q 1)-log (2*q 0)-log (2*π)/2-
    (t*(q 1)⁻¹+t⁻¹*q 1-2)*((1/2)*((q 0)⁻¹)^2)) := by
    filter_upwards [isOpen_domain.mem_nhds hp] with q hq
    rw [logDensity_eq]
    dsimp [t]
    ring
  refine (h.congr_of_eventuallyEq he).congr_fderiv ?_
  ext v
  simp [score,PiLp.inner_apply,Fin.sum_univ_two,sub_apply,smul_apply,t]
  field_simp [hp.1.ne',hp.2.ne',(exp_pos y).ne',(add_pos (exp_pos y) hp.2).ne']
  ring

theorem hasFDerivAt_score {p : V} (hp : p ∈ domain) (y : ℝ) :
    HasFDerivAt (score y) (hessian y p) p := by
  let t := exp y
  have ht : 0 < t := exp_pos _
  have ha := (pr 0).hasFDerivAt (x := p)
  have hb := (pr 1).hasFDerivAt (x := p)
  have hIa := (hasDerivAt_inv hp.1.ne').comp_hasFDerivAt p ha
  have hIb := (hasDerivAt_inv hp.2.ne').comp_hasFDerivAt p hb
  have hQ := ((hIb.const_mul t).add (hb.const_mul t⁻¹)).sub_const 2
  have hInv := (hasDerivAt_inv (add_pos ht hp.2).ne').comp_hasFDerivAt p (hb.const_add t)
  have hop (v : V) (i : Fin 2) : (hessian y p v) i = (hessianMatrix y p *ᵥ v.ofLp) i :=
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    change HasFDerivAt (fun q : V ↦ -(q 0)⁻¹+(t*(q 1)⁻¹+t⁻¹*q 1-2)*((q 0)⁻¹)^3) _ p
    refine (hIa.neg.add (hQ.mul (hIa.pow 3))).congr_fderiv ?_
    ext v
    change _ = (hessian y p v) 0
    rw [hop]
    simp [hessianMatrix,Matrix.mulVec,dotProduct,Fin.sum_univ_two,sub_apply,smul_apply,t]
    field_simp [hp.1.ne',hp.2.ne',(exp_pos y).ne']
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    change HasFDerivAt (fun q : V ↦ (t+q 1)⁻¹-(1/2)*(q 1)⁻¹+
      (t*((q 1)⁻¹)^2-t⁻¹)*(((q 0)⁻¹)^2*(1/2))) _ p
    have hM := ((hIb.pow 2).const_mul t).sub_const t⁻¹
    have hh := ((hInv.sub (hIb.const_mul (1/2:ℝ))).add (hM.mul ((hIa.pow 2).mul_const (1/2:ℝ))))
    refine hh.congr_fderiv ?_
    ext v
    change _ = (hessian y p v) 1
    rw [hop]
    simp [hessianMatrix,Matrix.mulVec,dotProduct,Fin.sum_univ_two,sub_apply,smul_apply,t]
    field_simp [hp.1.ne',hp.2.ne',(exp_pos y).ne',(add_pos (exp_pos y) hp.2).ne']
    ring


theorem continuous_log {p : V} (hp : p ∈ domain) : Continuous (fun y ↦ logDensity y p) := by
  simp_rw [logDensity_eq]
  have h0 := hp.1
  have h1 := hp.2
  have h := (continuous_exp.add (continuous_const (y := p 1))).log
    (fun y ↦ (add_pos (exp_pos _) hp.2).ne')
  fun_prop (disch := intro x; positivity)

theorem continuous_score {p : V} (hp : p ∈ domain) : Continuous (fun y ↦ score y p) := by
  have h0 := hp.1
  have h1 := hp.2
  unfold score
  apply (PiLp.continuous_toLp 2 _).comp
  apply continuous_pi
  intro i
  fin_cases i <;> fun_prop (disch := intro x; positivity)

theorem continuous_hessian {p : V} (hp : p ∈ domain) : Continuous (fun y ↦ hessian y p) := by
  have h0 := hp.1
  have h1 := hp.2
  have hOp : Continuous (op : Matrix (Fin 2) (Fin 2) ℝ → _) :=
    (op : Matrix (Fin 2) (Fin 2) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  apply hOp.comp
  apply continuous_pi
  intro i
  apply continuous_pi
  intro j
  fin_cases i <;> fin_cases j <;> unfold hessianMatrix <;> fun_prop (disch := intro x; positivity)

theorem continuousOn_hessian (y : ℝ) : ContinuousOn (hessian y) domain := by
  have hOp : Continuous (op : Matrix (Fin 2) (Fin 2) ℝ → _) :=
    (op : Matrix (Fin 2) (Fin 2) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  apply hOp.comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  apply continuousOn_pi.mpr
  intro j
  have ha := (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0).continuousOn (s := domain)
  have hb := (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).continuousOn (s := domain)
  have hane (p : V) (hp : p∈domain) := hp.1.ne'
  have hbne (p : V) (hp : p∈domain) := hp.2.ne'
  have hQ := (((continuousOn_const (c := exp y)).div hb hbne).add (hb.div_const (exp y))).sub
    (continuousOn_const (c := (2:ℝ)))
  have hM := ((continuousOn_const (c := -exp y)).div (hb.pow 2) (fun p hp ↦ pow_ne_zero _ (hbne p hp))).add
    (continuousOn_const (c := (1/exp y)))
  have h00 := ((ha.pow 2).inv₀ (fun p hp ↦ pow_ne_zero _ (hane p hp))).sub
    ((hQ.const_mul 3).div (ha.pow 4) (fun p hp ↦ pow_ne_zero _ (hane p hp)))
  have h01 := hM.div (ha.pow 3) (fun p hp ↦ pow_ne_zero _ (hane p hp))
  have h11 := (((((continuousOn_const (c := exp y)).add hb).pow 2).inv₀
    (fun p hp ↦ pow_ne_zero _ (add_pos (exp_pos _) hp.2).ne')).neg.add
    (((hb.pow 2).inv₀ (fun p hp ↦ pow_ne_zero _ (hbne p hp))).div_const 2)).sub
    ((continuousOn_const (c := exp y)).div ((ha.pow 2).mul (hb.pow 3))
      (fun p hp ↦ mul_ne_zero (pow_ne_zero _ (hane p hp)) (pow_ne_zero _ (hbne p hp))))
  fin_cases i <;> fin_cases j
  · exact h00
  · exact h01
  · exact h01
  · exact h11

theorem score_independent {p : V} (hp : p ∈ domain) (v : V)
    (h : ∃ c : ℝ, ∀ y, ⟪score y p,v⟫_ℝ=c) : v=0 := by
  obtain ⟨c,h⟩ := h
  let a := p 0
  let b := p 1
  let A := v 0/(a^3*b)+v 1/(2*a^2*b^2)
  let D := v 0*b/a^3-v 1/(2*a^2)
  let E := -v 0/a-2*v 0/a^3-v 1/(2*b)-c
  have he (t : ℝ) (ht : 0<t) :
      A*t^3+(A*b+E)*t^2+(E*b+D+v 1)*t+D*b=0 := by
    have hh := h (log t)
    simp [score,PiLp.inner_apply,Fin.sum_univ_two,exp_log ht] at hh
    have hpoly : A*t+D/t+v 1/(t+b)+E=0 := by
      dsimp [A,D,E,a,b]
      field_simp [hp.1.ne',hp.2.ne',ht.ne',(add_pos ht hp.2).ne']
      field_simp [hp.1.ne',hp.2.ne',ht.ne',(add_pos ht hp.2).ne'] at hh
      nlinarith only [hh]
    have hb : 0<b := hp.2
    field_simp [ht.ne',(add_pos ht hb).ne'] at hpoly
    nlinarith only [hpoly]
  have h1 := he 1 (by norm_num)
  have h2 := he 2 (by norm_num)
  have h3 := he 3 (by norm_num)
  have h4 := he 4 (by norm_num)
  have hA : A=0 := by linarith
  have hDb : D*b=0 := by linarith
  have hD : D=0 := (mul_eq_zero.mp hDb).resolve_right hp.2.ne'
  dsimp [A,D,a,b] at hA hD
  field_simp [hp.1.ne',hp.2.ne'] at hA hD
  have hα : 2*p 1*v 0+p 0*v 1=0 := by nlinarith only [hA]
  have hβ : 2*p 1*v 0-p 0*v 1=0 := by nlinarith only [hD]
  have hv0 : v 0=0 :=
    (mul_eq_zero.mp (show p 1*v 0=0 by linarith [hα,hβ])).resolve_left hp.2.ne'
  have hv1 : v 1=0 :=
    (mul_eq_zero.mp (show p 0*v 1=0 by linarith [hα,hβ])).resolve_left hp.1.ne'
  ext i
  fin_cases i <;> assumption

/-- Extend the criterion and its jets harmlessly outside the parameter
domain, where the real log of exp(y)+beta need not be continuous. -/
def safe (p : V) : V := by classical exact if p∈domain then p else WithLp.toLp 2 ![1,1]

theorem safe_mem (p : V) : safe p ∈ domain := by
  unfold safe
  split <;> simp_all [domain]

theorem safe_eq {p : V} (hp : p ∈ domain) : safe p=p := by simp [safe,hp]

def L (y : ℝ) (p : V) := logDensity y (safe p)
def S (y : ℝ) (p : V) := score y (safe p)
def H (y : ℝ) (p : V) := hessian y (safe p)
def νlaw (p : V) := LocalDensity.law L p

theorem law_eq_safe {p : V} (hp : p∈domain) : νlaw p=law p := by
  simp [νlaw,law,LocalDensity.law,L,safe_eq hp]

def precision (p : V) : EuclideanSpace ℝ (Fin 1) := WithLp.toLp 2 ![1/(2*(p 0)^2)]

theorem precision_pos {p : V} (hp : p∈domain) : 0 < precision p 0 := by
  change 0<1/(2*(p 0)^2)
  have ha := hp.1
  positivity

theorem report_precision {p : V} (hp : p∈domain) :
    FatigueHeldAlphaLocal.report (precision p) 0=p 0 := by
  change sqrt (1/(2*(1/(2*(p 0)^2))))=p 0
  rw [show (1:ℝ)/(2*(1/(2*(p 0)^2)))=(p 0)^2 by field_simp [hp.1.ne']]
  exact sqrt_sq hp.1.le

theorem law_map {p : V} (hp : p ∈ domain) :
    law p = (FatigueHeldAlphaLocal.law (p 1) (precision p)).map log := by
  rw [FatigueHeldAlphaLocal.law_eq_density hp.2 (precision_pos hp),report_precision hp]
  ext A hA
  rw [Measure.map_apply measurable_log hA]
  unfold law LocalDensity.law
  rw [withDensity_apply _ hA,withDensity_apply _ (measurable_log hA),Measure.restrict_restrict (measurable_log hA)]
  have he : exp '' A = log ⁻¹' A ∩ Ioi 0 := by
    ext t
    constructor
    · rintro ⟨y,hy,rfl⟩
      exact ⟨by simpa using hy,exp_pos y⟩
    · rintro ⟨ht,ht0⟩
      exact ⟨log t,ht,exp_log ht0⟩
  rw [← he,lintegral_image_eq_lintegral_abs_deriv_mul hA
    (fun y _ ↦ (hasDerivAt_exp y).hasDerivWithinAt) exp_injective.injOn]
  apply lintegral_congr
  intro y
  rw [abs_of_pos (exp_pos y),← ENNReal.ofReal_mul (exp_pos y).le,← exp_add]
  congr 2
  unfold logDensity
  ring

theorem law_isProbabilityMeasure {p : V} (hp : p∈domain) :
    IsProbabilityMeasure (law p) := by
  rw [law_map hp]
  let := FatigueHeldAlphaLocal.model.isProbabilityMeasure_law
    (by rw [FatigueHeldAlphaLocal.domain_eq]; exact precision_pos hp)
  unfold FatigueHeldAlphaLocal.law
  let := (Measure.isProbabilityMeasure_map_iff (FatigueHeldAlphaLocal.measurable_excess (p 1)).aemeasurable).mpr
    (show IsProbabilityMeasure (FatigueHeldAlphaLocal.model.law (precision p)) from inferInstance)
  exact (Measure.isProbabilityMeasure_map_iff measurable_log.aemeasurable).mpr inferInstance


open Asymptotics.ExpFamily Asymptotics.ExpFamily.Held

def profile (y : ℝ) := 1+exp y+exp (-y)
theorem profile_one_le (y : ℝ) : 1≤profile y := by unfold profile; linarith [exp_pos y,exp_pos (-y)]

theorem excess_bound {b : ℝ} (hb : 0<b) (z : ℝ) :
    FatigueHeldAlphaLocal.excess b z ≤ b*(|z|+1)^2 := by
  have hs : sqrt (z^2+4) ≤ |z|+2 := by
    apply (sq_le_sq₀ (sqrt_nonneg _) (by positivity)).mp
    rw [sq_sqrt (by positivity)]
    nlinarith [sq_abs z,abs_nonneg z]
  have h0 : 0≤(z+sqrt (z^2+4))/2 := by
    have h : |z|≤sqrt (z^2+4) := by
      rw [← sqrt_sq_eq_abs]
      exact sqrt_le_sqrt (by linarith [sq_nonneg z])
    linarith [neg_abs_le z]
  unfold FatigueHeldAlphaLocal.excess
  apply mul_le_mul_of_nonneg_left _ hb.le
  exact pow_le_pow_left₀ h0 (by linarith [le_abs_self z]) 2

theorem excess_mul_reflect {b : ℝ} (z : ℝ) :
    FatigueHeldAlphaLocal.excess b z * FatigueHeldAlphaLocal.excess b (-z)=b^2 := by
  unfold FatigueHeldAlphaLocal.excess
  rw [neg_sq]
  have he : ((z+sqrt (z^2+4))/2)*((-z+sqrt (z^2+4))/2)=1 := by
    nlinarith [sq_sqrt (show 0≤z^2+4 by positivity)]
  calc
    _ = b^2*(((z+sqrt (z^2+4))/2)*((-z+sqrt (z^2+4))/2))^2 := by ring
    _ = _ := by rw [he]; ring

theorem profile_excess_bound {b : ℝ} (hb : 0<b) (z : ℝ) :
    profile (log (FatigueHeldAlphaLocal.excess b z)) ≤ (1+b+b⁻¹)*(|z|+1)^2 := by
  let t := FatigueHeldAlphaLocal.excess b z
  have ht : 0<t := FatigueHeldAlphaLocal.excess_pos hb _
  have hi : t⁻¹=FatigueHeldAlphaLocal.excess b (-z)/b^2 := by
    apply (eq_div_iff (pow_ne_zero _ hb.ne')).mpr
    have he := excess_mul_reflect (b:=b) z
    change t*FatigueHeldAlphaLocal.excess b (-z)=b^2 at he
    field_simp [ht.ne']
    linarith
  have hi' : t⁻¹ ≤ b⁻¹*(|z|+1)^2 := by
    rw [hi]
    apply (div_le_iff₀ (by positivity : 0<b^2)).mpr
    have hh := excess_bound hb (-z)
    rw [abs_neg] at hh
    convert hh using 1
    field_simp [hb.ne']
  unfold profile
  rw [exp_neg,exp_log ht]
  have h := excess_bound hb z
  have h1 : 1≤(|z|+1)^2 := by nlinarith [abs_nonneg z]
  change 1+t+t⁻¹ ≤ _
  nlinarith only [h,hi',h1]

theorem gaussian_model_law {p : V} (hp : p∈domain) :
    FatigueHeldAlphaLocal.model.law (precision p) =
      gaussianReal 0 (Real.toNNReal ((p 0)^2)) := by
  have he := (Normal.model 0).affineSlice_law (!₂[0,0] : EuclideanSpace ℝ (Fin 2))
    (direction (!₂[0,1])) (precision p)
  rw [secondSlice_chart] at he
  change FatigueHeldAlphaLocal.model.law (precision p) =
    (Normal.model 0).law !₂[0,precision p 0] at he
  rw [he,Normal.law_eq 0 (show (!₂[0,precision p 0] : EuclideanSpace ℝ (Fin 2)) ∈
    (Normal.model 0).domain from precision_pos hp)]
  congr 1
  · change 0+0/(2*precision p 0)=0
    simp
  · change Real.toNNReal (1/(2*precision p 0))=_
    congr 1
    change 1/(2*(1/(2*(p 0)^2)))=(p 0)^2
    field_simp [hp.1.ne']

theorem profile_pow_integrable {p : V} (hp : p∈domain) (n : ℕ) :
    Integrable (fun y ↦ (profile y)^n) (law p) := by
  rw [law_map hp,FatigueHeldAlphaLocal.law,
    Measure.map_map measurable_log (FatigueHeldAlphaLocal.measurable_excess _),gaussian_model_law hp,
    integrable_map_measure (by unfold profile; fun_prop)
      ((measurable_log.comp (FatigueHeldAlphaLocal.measurable_excess _)).aemeasurable)]
  let ν := gaussianReal 0 (Real.toNNReal ((p 0)^2))
  have hz : MemLp (id : ℝ → ℝ) ((2*n:ℕ):ℝ≥0∞) ν := by
    simpa [ν] using (memLp_id_gaussianReal ((2*n:ℕ):ℝ≥0) (μ:=0) (v:=Real.toNNReal ((p 0)^2)))
  have hh := hz.abs.add (memLp_const (1:ℝ))
  have hi : Integrable (fun z : ℝ ↦ (|z|+1)^(2*n)) ν := by
    refine hh.integrable_norm_pow'.congr (ae_of_all _ fun z ↦ ?_)
    change ‖|z|+1‖^(2*n)=_
    rw [Real.norm_eq_abs,abs_of_nonneg (by positivity)]
  let C := 1+p 1+(p 1)⁻¹
  have hC : 0≤C := by have h := hp.2; dsimp [C]; positivity
  apply (hi.const_mul (C^n)).mono' (((show Measurable (fun y ↦ (profile y)^n) from by
    unfold profile; fun_prop).comp (measurable_log.comp (FatigueHeldAlphaLocal.measurable_excess _))).aestronglyMeasurable)
  exact ae_of_all _ fun z ↦ by
    change ‖profile (log (FatigueHeldAlphaLocal.excess (p 1) z))^n‖ ≤ C^n*(|z|+1)^(2*n)
    rw [Real.norm_eq_abs,abs_of_nonneg (pow_nonneg (le_trans zero_le_one (profile_one_le _)) _)]
    have h := pow_le_pow_left₀ (show 0≤profile (log (FatigueHeldAlphaLocal.excess (p 1) z)) from
      le_trans zero_le_one (profile_one_le _)) (profile_excess_bound hp.2 z) n
    simpa only [C,mul_pow,← pow_mul] using h


def Growth (S : Set V) (B : ℝ) (f : ℝ → V → ℝ) : Prop :=
  ∃ C ≥ 0, ∃ n : ℕ, ∀ y q, q ∈ S → |f y q| ≤ C*(profile y)^n

namespace Growth

variable {S : Set V} {B : ℝ} {f g : ℝ → V → ℝ}

theorem const (c : ℝ) : Growth S B (fun _ _ ↦ c) :=
  ⟨|c|,abs_nonneg _,0,fun y q hq ↦ by simp⟩

theorem coeff {f : V → ℝ} (hS : IsCompact S) (hf : ContinuousOn f S) :
    Growth S B (fun _ q ↦ f q) := by
  obtain ⟨C,hC⟩ := hS.bddAbove_image hf.abs
  exact ⟨max 0 C,le_max_left _ _,0,fun y q hq ↦ by
    simp only [pow_zero,mul_one]
    exact (hC (mem_image_of_mem _ hq)).trans (le_max_right _ _)⟩

theorem add (hf : Growth S B f) (hg : Growth S B g) :
    Growth S B (fun y q ↦ f y q+g y q) := by
  obtain ⟨C,hC,n,hn⟩ := hf
  obtain ⟨D,hD,m,hm⟩ := hg
  refine ⟨C+D,add_nonneg hC hD,n+m,?_⟩
  intro y q hq
  have h := profile_one_le y
  have h1 := pow_le_pow_right₀ h (Nat.le_add_right n m)
  have h2 := pow_le_pow_right₀ h (Nat.le_add_left m n)
  calc
    _ ≤ |f y q|+|g y q| := abs_add_le _ _
    _ ≤ C*(profile y)^n+D*(profile y)^m :=
      add_le_add (hn _ _ hq) (hm _ _ hq)
    _ ≤ _ := by
      rw [add_mul]
      exact add_le_add (mul_le_mul_of_nonneg_left h1 hC)
        (mul_le_mul_of_nonneg_left h2 hD)

theorem neg (hf : Growth S B f) : Growth S B (fun y q ↦ -f y q) := by
  obtain ⟨C,hC,n,hn⟩ := hf
  exact ⟨C,hC,n,fun y q hq ↦ by simpa using hn y q hq⟩

theorem sub (hf : Growth S B f) (hg : Growth S B g) :
    Growth S B (fun y q ↦ f y q-g y q) := by simpa [sub_eq_add_neg] using hf.add hg.neg

theorem mul (hf : Growth S B f) (hg : Growth S B g) :
    Growth S B (fun y q ↦ f y q*g y q) := by
  obtain ⟨C,hC,n,hn⟩ := hf
  obtain ⟨D,hD,m,hm⟩ := hg
  refine ⟨C*D,mul_nonneg hC hD,n+m,?_⟩
  intro y q hq
  rw [abs_mul,pow_add]
  calc
    _ ≤ (C*(profile y)^n)*(D*(profile y)^m) :=
      mul_le_mul (hn _ _ hq) (hm _ _ hq) (abs_nonneg _) (by
        positivity [le_trans zero_le_one (profile_one_le y)])
    _ = _ := by ring

theorem pow (hf : Growth S B f) (n : ℕ) : Growth S B (fun y q ↦ (f y q)^n) := by
  induction n with
  | zero => simpa using (const (S := S) (B := B) 1)
  | succ n ih => simpa [pow_succ] using ih.mul hf


end Growth

theorem growth_uniform_fin {ι : Type*} [Fintype ι] {S : Set V} {B : ℝ}
    {f : ι → ℝ → V → ℝ} (h : ∀ i, Growth S B (f i)) :
    ∃ C ≥ 0, ∃ N : ℕ, ∀ i y q, q ∈ S → |f i y q| ≤ C*(profile y)^N := by
  classical
  choose C hC N hN using h
  refine ⟨∑ i,C i,Finset.sum_nonneg fun i _ ↦ hC i,∑ i,N i,?_⟩
  intro i y q hq
  have hci := Finset.single_le_sum (fun j _ ↦ hC j) (Finset.mem_univ i)
  have hni := Finset.single_le_sum (fun j _ ↦ Nat.zero_le (N j)) (Finset.mem_univ i)
  exact (hN i y q hq).trans (mul_le_mul hci
    (pow_le_pow_right₀ (profile_one_le y) hni)
    (by positivity [le_trans zero_le_one (profile_one_le y)])
    (Finset.sum_nonneg fun i _ ↦ hC i))



theorem score_hessian_growth {K : Set V} (hK : IsCompact K) (hKD : K ⊆ domain) :
    ∃ C ≥ 0, ∃ N : ℕ, ∀ y p, p ∈ K →
      ‖score y p‖ ≤ C*(profile y)^N ∧ ‖hessian y p‖ ≤ C*(profile y)^N := by
  have hc (i : Fin 2) : Continuous (fun p : V ↦ p i) := PiLp.continuous_apply 2 _ i
  have ga : Growth K 0 (fun _ p ↦ (p 0)⁻¹) :=
    Growth.coeff hK ((hc 0).continuousOn.inv₀ (fun p hp ↦ (hKD hp).1.ne'))
  have gb : Growth K 0 (fun _ p ↦ (p 1)⁻¹) :=
    Growth.coeff hK ((hc 1).continuousOn.inv₀ (fun p hp ↦ (hKD hp).2.ne'))
  have gB : Growth K 0 (fun _ p ↦ p 1) := Growth.coeff hK (hc 1).continuousOn
  have gt : Growth K 0 (fun y _ ↦ exp y) :=
    ⟨1,one_pos.le,1,fun y _ _ ↦ by
      rw [abs_of_pos (exp_pos _),pow_one,one_mul]
      unfold profile; linarith [exp_pos (-y)]⟩
  have gi : Growth K 0 (fun y _ ↦ (exp y)⁻¹) :=
    ⟨1,one_pos.le,1,fun y _ _ ↦ by
      change |(exp y)⁻¹| ≤ 1*profile y^1
      rw [← exp_neg,abs_of_pos (exp_pos _),pow_one,one_mul]
      unfold profile; linarith [exp_pos y]⟩
  have gsum : Growth K 0 (fun y p ↦ (exp y+p 1)⁻¹) := by
    obtain ⟨C,hC,N,hN⟩ := gb
    refine ⟨C,hC,N,fun y p hp ↦ ?_⟩
    have hb := (hKD hp).2
    rw [abs_of_pos (inv_pos.mpr (add_pos (exp_pos _) hb))]
    have h := hN y p hp
    rw [abs_of_pos (inv_pos.mpr hb)] at h
    exact (inv_le_inv₀ (add_pos (exp_pos _) hb) hb).mpr (by linarith [exp_pos y]) |>.trans h
  have gQ := ((gt.mul gb).add (gi.mul gB)).sub (Growth.const 2)
  have gM := (gt.mul (gb.pow 2)).sub gi
  have gs (i : Fin 2) : Growth K 0 (fun y p ↦ score y p i) := by
    fin_cases i
    · exact ga.neg.add (gQ.mul (ga.pow 3))
    · exact (gsum.sub ((Growth.const (1/2)).mul gb)).add
        (gM.mul ((ga.pow 2).mul (Growth.const (1/2))))
  have g00 := (ga.pow 2).sub (((Growth.const 3).mul gQ).mul (ga.pow 4))
  have g01 := ((gt.neg.mul (gb.pow 2)).add gi).mul (ga.pow 3)
  have g11 := ((gsum.pow 2).neg.add ((gb.pow 2).mul (Growth.const (1/2)))).sub
    ((gt.mul (gb.pow 3)).mul (ga.pow 2))
  have gh (i : Fin 2 × Fin 2) : Growth K 0 (fun y p ↦ hessianMatrix y p i.1 i.2) := by
    rcases i with ⟨i,j⟩
    fin_cases i <;> fin_cases j
    · simpa [hessianMatrix,div_eq_mul_inv,inv_pow,mul_comm,mul_left_comm,mul_assoc] using g00
    · simpa [hessianMatrix,div_eq_mul_inv,inv_pow,mul_comm,mul_left_comm,mul_assoc] using g01
    · simpa [hessianMatrix,div_eq_mul_inv,inv_pow,mul_comm,mul_left_comm,mul_assoc] using g01
    · simpa [hessianMatrix,div_eq_mul_inv,inv_pow,_root_.mul_inv_rev,mul_comm,mul_left_comm,mul_assoc] using g11
  obtain ⟨Cs,hCs,Ns,hs⟩ := growth_uniform_fin gs
  obtain ⟨Ch,hCh,Nh,hh⟩ := growth_uniform_fin gh
  refine ⟨2*Cs+4*Ch,by positivity,Ns+Nh,?_⟩
  intro y p hp
  let Z := profile y
  have hZ : 1 ≤ Z := profile_one_le _
  have hs' : ‖score y p‖ ≤ 2*Cs*Z^Ns := by
    apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
    rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_two]
    have h (i : Fin 2) : ‖score y p i‖^2 ≤ (Cs*Z^Ns)^2 := by
      apply pow_le_pow_left₀ (norm_nonneg _) _ 2
      simpa [Real.norm_eq_abs] using hs i y p hp
    nlinarith only [h 0,h 1,sq_nonneg (Cs*Z^Ns)]
  have hh' : ‖hessian y p‖ ≤ 4*(Ch*Z^Nh) := by
    apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
    intro v
    have hrow (i : Fin 2) : ‖hessian y p v i‖ ≤ 2*(Ch*Z^Nh)*‖v‖ := by
      rw [show (hessian y p v) i = (hessianMatrix y p *ᵥ v.ofLp) i from
        congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
      rw [Matrix.mulVec,dotProduct,Fin.sum_univ_two]
      have h (j : Fin 2) : ‖hessianMatrix y p i j*v j‖ ≤ (Ch*Z^Nh)*‖v‖ := by
        rw [norm_mul]
        exact mul_le_mul (by simpa [Real.norm_eq_abs] using hh (i,j) y p hp)
          (PiLp.norm_apply_le v j) (norm_nonneg _) (by positivity)
      exact (norm_add_le _ _).trans (by linarith [h 0,h 1])
    apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
    rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_two]
    have h (i : Fin 2) : ‖hessian y p v i‖^2 ≤ (2*(Ch*Z^Nh)*‖v‖)^2 :=
      pow_le_pow_left₀ (norm_nonneg _) (hrow i) 2
    nlinarith only [h 0,h 1,sq_nonneg (Ch*Z^Nh*‖v‖)]
  constructor
  · exact hs'.trans (mul_le_mul (by linarith) (pow_le_pow_right₀ hZ (Nat.le_add_right _ _))
      (by positivity) (by positivity))
  · calc
      _ ≤ _ := hh'
      _ = 4*Ch*Z^Nh := by ring
      _ ≤ _ := mul_le_mul (by linarith) (pow_le_pow_right₀ hZ (Nat.le_add_left _ _))
        (by positivity) (by positivity)


def rateA (p : V) := 1/(2*(p 0)^2*p 1)
def rateD (p : V) := p 1/(2*(p 0)^2)
def intercept (p : V) := -log (p 1)/2-log (2*p 0)-log (2*π)/2+1/(p 0)^2

theorem rateA_pos {p : V} (hp : p∈domain) : 0<rateA p := by
  have ha := hp.1; have hb := hp.2; unfold rateA; positivity
theorem rateD_pos {p : V} (hp : p∈domain) : 0<rateD p := by
  have ha := hp.1; have hb := hp.2; unfold rateD; positivity

theorem logDensity_rates (y : ℝ) (p : V) (hp : p∈domain) :
    logDensity y p = log (exp y+p 1)-y/2+intercept p-rateA p*exp y-rateD p*exp (-y) := by
  rw [logDensity_eq]
  unfold rateA rateD intercept
  rw [exp_neg]
  field_simp [hp.1.ne',hp.2.ne',(exp_pos y).ne']
  ring

theorem continuousOn_rateA : ContinuousOn rateA domain := by
  unfold rateA
  have ha := (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0).continuousOn (s := domain)
  have hb := (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).continuousOn (s := domain)
  exact continuousOn_const.div (((ha.pow 2).const_mul 2).mul hb)
    (fun p hp ↦ mul_ne_zero (mul_ne_zero two_ne_zero (pow_ne_zero _ hp.1.ne')) hp.2.ne')

theorem continuousOn_rateD : ContinuousOn rateD domain := by
  unfold rateD
  have ha := (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0).continuousOn (s := domain)
  have hb := (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).continuousOn (s := domain)
  exact hb.div ((ha.pow 2).const_mul 2)
    (fun p hp ↦ mul_ne_zero two_ne_zero (pow_ne_zero _ hp.1.ne'))

theorem continuousOn_intercept : ContinuousOn intercept domain := by
  unfold intercept
  have ha := (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 0).continuousOn (s := domain)
  have hb := (PiLp.continuous_apply 2 (fun _ : Fin 2 ↦ ℝ) 1).continuousOn (s := domain)
  exact ((((hb.log (fun p hp ↦ hp.2.ne')).neg.div_const 2).sub
    ((ha.const_mul 2).log (fun p hp ↦ mul_ne_zero two_ne_zero hp.1.ne'))).sub continuousOn_const).add
    (continuousOn_const.div (ha.pow 2) (fun p hp ↦ pow_ne_zero _ hp.1.ne'))

theorem reference_ratio_bound {K : Set V} (hK : IsCompact K) (hne : K.Nonempty) (hKD : K ⊆ domain) :
    ∃ r ∈ domain, ∃ C>0, ∀ y p, p∈K → LocalDensity.ratio L r p y≤C := by
  obtain ⟨u,hu,humin⟩ := hK.exists_isMinOn hne (continuousOn_rateA.mono hKD)
  obtain ⟨v,hv,hvmin⟩ := hK.exists_isMinOn hne (continuousOn_rateD.mono hKD)
  let m := min (rateA u) (rateD v)
  have hm : 0<m := lt_min (rateA_pos (hKD hu)) (rateD_pos (hKD hv))
  let r : V := WithLp.toLp 2 ![(sqrt m)⁻¹,1]
  have hr : r∈domain := ⟨inv_pos.mpr (sqrt_pos.mpr hm),one_pos⟩
  have hAr : rateA r=m/2 := by
    change 1/(2*((sqrt m)⁻¹)^2*1)=m/2
    field_simp [(sqrt_pos.mpr hm).ne',hm.ne']
    nlinarith [sq_sqrt hm.le]
  have hDr : rateD r=m/2 := by
    change 1/(2*((sqrt m)⁻¹)^2)=m/2
    change 1/(2*((sqrt m)⁻¹)^2*1)=m/2 at hAr
    simpa only [mul_one] using hAr
  have hcont : ContinuousOn (fun p : V ↦ intercept p+log (max 1 (p 1))) domain :=
    continuousOn_intercept.add ((continuous_const.max (PiLp.continuous_apply 2 _ 1)).continuousOn.log
      (fun p hp ↦ (lt_of_lt_of_le one_pos (le_max_left _ _)).ne'))
  obtain ⟨M,hM⟩ := hK.bddAbove_image (hcont.mono hKD)
  refine ⟨r,hr,exp (M-intercept r),exp_pos _,?_⟩
  intro y p hp
  unfold LocalDensity.ratio L
  rw [safe_eq (hKD hp),safe_eq hr]
  apply exp_le_exp.mpr
  rw [logDensity_rates y p (hKD hp),logDensity_rates y r hr,hAr,hDr]
  have h1 : m≤rateA p := (min_le_left _ _).trans (humin hp)
  have h2 : m≤rateD p := (min_le_right _ _).trans (hvmin hp)
  have hcoeff := hM (mem_image_of_mem _ hp)
  have hlog : log (exp y+p 1) ≤ log (exp y+1)+log (max 1 (p 1)) := by
    have hpos : 0<max 1 (p 1) := lt_of_lt_of_le one_pos (le_max_left _ _)
    have he : exp y+p 1≤(exp y+1)*max 1 (p 1) := by
      have h := mul_le_mul_of_nonneg_left (le_max_left (1:ℝ) (p 1)) (exp_pos y).le
      nlinarith only [h,le_max_right (1:ℝ) (p 1)]
    have h := log_le_log (add_pos (exp_pos _) (hKD hp).2) he
    rwa [log_mul (add_pos (exp_pos _) one_pos).ne' hpos.ne'] at h
  change log (exp y+(p 1))-y/2+intercept p-rateA p*exp y-rateD p*exp (-y) -
    (log (exp y+1)-y/2+intercept r-(m/2)*exp y-(m/2)*exp (-y)) ≤ _
  nlinarith only [hlog,hcoeff,mul_le_mul_of_nonneg_right (show m/2≤rateA p by linarith) (exp_pos y).le,
    mul_le_mul_of_nonneg_right (show m/2≤rateD p by linarith) (exp_pos (-y)).le]

theorem regularDensity : LocalDensity.RegularDensity domain L S H := by
  refine ⟨isOpen_domain,?_,fun p ↦ continuous_log (safe_mem p),
    fun p ↦ continuous_score (safe_mem p),fun p ↦ continuous_hessian (safe_mem p),?_,?_,?_,?_,?_⟩
  · intro p hp
    rw [show LocalDensity.law L p=law p from law_eq_safe hp]
    exact law_isProbabilityMeasure hp
  · intro y
    exact (continuousOn_hessian y).congr (fun p hp ↦ by simp [H,safe_eq hp])
  · intro p hp y
    have he : L y =ᶠ[𝓝 p] logDensity y := by
      filter_upwards [isOpen_domain.mem_nhds hp] with q hq
      simp [L,safe_eq hq]
    simpa [S,safe_eq hp] using (hasFDerivAt_logDensity hp y).congr_of_eventuallyEq he
  · intro p hp y
    have he : S y =ᶠ[𝓝 p] score y := by
      filter_upwards [isOpen_domain.mem_nhds hp] with q hq
      simp [S,safe_eq hq]
    simpa [H,safe_eq hp] using (hasFDerivAt_score hp y).congr_of_eventuallyEq he
  · intro p hp v hv
    simp only [S,safe_eq hp] at hv
    exact score_independent hp v hv
  · intro p hp
    obtain ⟨ρ,hρ,hsub⟩ := Metric.isOpen_iff.mp isOpen_domain p hp
    let r₀ := ρ/2
    have hr₀ : 0<r₀ := half_pos hρ
    let K := Metric.closedBall p r₀
    have hKD : K⊆domain := (Metric.closedBall_subset_ball (half_lt_self hρ)).trans hsub
    obtain ⟨r,hr,C,hC,hRatio⟩ := reference_ratio_bound (isCompact_closedBall p r₀)
      ⟨p,Metric.mem_closedBall_self hr₀.le⟩ hKD
    obtain ⟨D,hD,N,hGrowth⟩ := score_hessian_growth (isCompact_closedBall p r₀) hKD
    let B := fun y ↦ D*(profile y)^N
    have hBi (q : V) (hq : q∈domain) : Integrable B (LocalDensity.law L q) := by
      rw [show LocalDensity.law L q=law q from law_eq_safe hq]
      exact (profile_pow_integrable hq N).const_mul D
    have hB2i (q : V) (hq : q∈domain) : Integrable (fun y ↦ B y^2) (LocalDensity.law L q) := by
      rw [show LocalDensity.law L q=law q from law_eq_safe hq]
      simpa [B,mul_pow,pow_mul] using (profile_pow_integrable hq (N*2)).const_mul (D^2)
    refine ⟨r₀,hr₀,hKD,r,hr,C,hC,B,hBi p hp,hB2i p hp,hBi r hr,hB2i r hr,?_⟩
    intro y q hq
    have hb := hGrowth y q hq
    exact ⟨hRatio y q hq,by simpa [S,safe_eq (hKD hq),B] using hb.1,
      by simpa [H,safe_eq (hKD hq),B] using hb.2⟩


def information (p : V) : Matrix (Fin 2) (Fin 2) ℝ := LocalDensity.information L S p

def localLikelihood {p : V} (hp : p∈domain) :
    LocalLikelihood (ν := νlaw p) (LocalDensity.interior regularDensity p hp) L S H :=
  LocalDensity.localLikelihood regularDensity hp

theorem scoreMoments {p : V} (hp : p∈domain) :
    ScoreMoments (νlaw p) (fun y ↦ S y p) (information p) :=
  LocalDensity.scoreMoments regularDensity hp

theorem mean_hessian {p : V} (hp : p∈domain) :
    (∫ y,H y p ∂νlaw p) = -op (information p) := LocalDensity.mean_hessian regularDensity hp

def obsDerivative (y : ℝ) (p : V) :=
  exp y/(exp y+p 1)-1/2-rateA p*exp y+rateD p*exp (-y)

theorem hasDerivAt_observation {p : V} (hp : p∈domain) (y : ℝ) :
    HasDerivAt (fun y ↦ L y p) (obsDerivative y p) y := by
  have h0 := ((((hasDerivAt_exp y).add_const (p 1)).log
    (add_pos (exp_pos _) hp.2).ne').sub ((hasDerivAt_id y).div_const 2)).add_const (intercept p)
  have h := h0.sub ((hasDerivAt_exp y).const_mul (rateA p))
  have h' := h.sub ((((hasDerivAt_id y).neg).exp).const_mul (rateD p))
  have he : (fun y ↦ L y p) = fun y ↦ log (exp y+p 1)-y/2+intercept p-
      rateA p*exp y-rateD p*exp (-y) := by
    funext y
    simp [L,safe_eq hp,logDensity_rates y p hp]
  rw [he]
  convert h' using 1
  · rfl
  · simp [obsDerivative,id]

theorem identifiable {p q : V} (hp : p∈domain) (hq : q∈domain)
    (h : (fun y ↦ L y p) = fun y ↦ L y q) : p=q := by
  have hd (y : ℝ) : obsDerivative y p=obsDerivative y q := by
    have hh := hasDerivAt_observation hp y
    rw [h] at hh
    exact hh.unique (hasDerivAt_observation hq y)
  let A := rateA q-rateA p
  let D := rateD p-rateD q
  let b := p 1
  let c := q 1
  have he (t : ℝ) (ht : 0<t) :
      A*t^4+A*(b+c)*t^3+(A*b*c+D+c-b)*t^2+D*(b+c)*t+D*b*c=0 := by
    have hh := hd (log t)
    simp [obsDerivative,exp_neg,exp_log ht] at hh
    have hh' : A*t+D/t+t*(c-b)/((t+b)*(t+c))=0 := by
      dsimp [A,D,b,c]
      field_simp [ht.ne',(add_pos ht hp.2).ne',(add_pos ht hq.2).ne']
      field_simp [ht.ne',(add_pos ht hp.2).ne',(add_pos ht hq.2).ne'] at hh
      nlinarith only [hh]
    have hb : 0<b := hp.2
    have hc : 0<c := hq.2
    field_simp [ht.ne',(add_pos ht hb).ne',(add_pos ht hc).ne'] at hh'
    nlinarith only [hh']
  have h1 := he 1 (by norm_num)
  have h2 := he 2 (by norm_num)
  have h3 := he 3 (by norm_num)
  have h4 := he 4 (by norm_num)
  have h5 := he 5 (by norm_num)
  have hA : A=0 := by linarith
  have hD' : D*b*c=0 := by linarith
  have hD : D=0 := ((mul_eq_zero.mp hD').resolve_right hq.2.ne' |> mul_eq_zero.mp).resolve_right hp.2.ne'
  have hAeq : rateA p=rateA q := by linarith [hA]
  have hDeq : rateD p=rateD q := by linarith [hD]
  have heq (r : V) (hr : r∈domain) : rateD r/rateA r=(r 1)^2 := by
    unfold rateA rateD; field_simp [hr.1.ne',hr.2.ne']
  have hb : p 1=q 1 := by
    have h := heq p hp
    rw [hAeq,hDeq,heq q hq] at h
    nlinarith [hp.2,hq.2]
  have ha : p 0=q 0 := by
    unfold rateA at hAeq
    rw [hb] at hAeq
    field_simp [hp.1.ne',hq.1.ne',hq.2.ne'] at hAeq
    nlinarith [hp.1,hq.1]
  ext i
  fin_cases i <;> assumption

theorem distinct_ae {p q : V} (hp : p∈domain) (hq : q∈domain) (hne : q≠p) :
    ¬ (fun y ↦ L y q) =ᵐ[νlaw p] fun y ↦ L y p := by
  intro h
  have hac : (volume : Measure ℝ) ≪ νlaw p := by
    apply withDensity_absolutelyContinuous'
      ((continuous_log (safe_mem p)).measurable.exp.ennreal_ofReal.aemeasurable)
    exact ae_of_all _ fun _ ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
  exact hne (identifiable hq hp (Measure.eq_of_ae_eq (hac.ae_eq h)
    (continuous_log (safe_mem q)) (continuous_log (safe_mem p))))

theorem integrable_profile_parts {p : V} (hp : p∈domain) :
    Integrable exp (νlaw p) ∧ Integrable (fun y ↦ exp (-y)) (νlaw p) ∧
      Integrable (fun y : ℝ ↦ y) (νlaw p) := by
  have hi := profile_pow_integrable hp 1
  simp only [pow_one] at hi
  rw [← law_eq_safe hp] at hi
  refine ⟨hi.mono' continuous_exp.aestronglyMeasurable (ae_of_all _ fun y ↦ ?_),
    hi.mono' (by fun_prop) (ae_of_all _ fun y ↦ ?_),
    hi.mono' (by fun_prop) (ae_of_all _ fun y ↦ ?_)⟩
  · rw [Real.norm_eq_abs,abs_of_pos (exp_pos _)]
    unfold profile; linarith [exp_pos (-y)]
  · rw [Real.norm_eq_abs,abs_of_pos (exp_pos _)]
    unfold profile; linarith [exp_pos y]
  · rw [Real.norm_eq_abs]
    unfold profile
    exact abs_le.mpr ⟨by linarith [Real.add_one_le_exp (-y),exp_pos y],
      by linarith [Real.add_one_le_exp y,exp_pos (-y)]⟩

theorem integrable_logDensity {p q : V} (hp : p∈domain) (hq : q∈domain) :
    Integrable (fun y ↦ L y q) (νlaw p) := by
  let := law_isProbabilityMeasure hp
  letI : IsProbabilityMeasure (νlaw p) := by rw [law_eq_safe hp]; infer_instance
  obtain ⟨ht,hi,hy⟩ := integrable_profile_parts hp
  have hg : Integrable (fun y ↦ log (exp y+q 1)) (νlaw p) := by
    apply (ht.add (integrable_const (q 1+|log (q 1)|))).mono'
      (((continuous_exp.add continuous_const).log (fun y ↦ (add_pos (exp_pos _) hq.2).ne')).aestronglyMeasurable)
    exact ae_of_all _ fun y ↦ by
      rw [Real.norm_eq_abs]
      have hb := log_le_log hq.2 (show q 1≤exp y+q 1 by linarith [exp_pos y])
      have hlog := log_le_sub_one_of_pos (add_pos (exp_pos y) hq.2)
      change |log (exp y+q 1)| ≤ exp y+(q 1+|log (q 1)|)
      exact abs_le.mpr ⟨by linarith [neg_abs_le (log (q 1)),exp_pos y,hq.2],
        by linarith [abs_nonneg (log (q 1))]⟩
  simp_rw [L,safe_eq hq,logDensity_rates _ _ hq]
  exact ((((hg.sub (hy.div_const 2)).add (integrable_const (intercept q))).sub
    (ht.const_mul (rateA q))).sub (hi.const_mul (rateD q)))

theorem expected_gap {p q : V} (hp : p∈domain) (hq : q∈domain) (hne : q≠p) :
    (∫ y,L y q ∂νlaw p) < ∫ y,L y p ∂νlaw p := by
  letI : IsProbabilityMeasure (νlaw p) := by rw [law_eq_safe hp]; exact law_isProbabilityMeasure hp
  let R := BetaPrimeCommon.rootRatio L p q
  have hsq (x : ℝ) : (R x)^2 = LocalDensity.ratio L p q x := by
    unfold R BetaPrimeCommon.rootRatio LocalDensity.ratio
    rw [← Real.exp_nat_mul]
    congr 1
    push_cast
    ring
  have hi2 : Integrable (fun x ↦ R x^2) (νlaw p) := by
    simp_rw [hsq]
    exact LocalDensity.ratio_integrable regularDensity hq
  have hn : (∫ x,R x^2 ∂νlaw p)=1 := by
    simp_rw [hsq]
    exact LocalDensity.ratio_integral_one regularDensity hq
  have hRi : Integrable R (νlaw p) := by
    apply (hi2.add (integrable_const 1)).mono'
      ((show Measurable R from by
        unfold R BetaPrimeCommon.rootRatio
        exact (((continuous_log (safe_mem q)).measurable.sub
          (continuous_log (safe_mem p)).measurable).div_const _).exp).aestronglyMeasurable)
    exact ae_of_all _ fun x ↦ by
      rw [Real.norm_eq_abs,abs_of_pos (show 0<R x from exp_pos _)]
      change R x≤R x^2+1
      nlinarith [sq_nonneg (R x-1)]
  have hlt := BetaPrimeCommon.rootRatio_integral_lt_one hRi hi2 hn (distinct_ae hp hq hne)
  have hbound := integral_mono (integrable_logDensity hp hq)
    ((integrable_logDensity hp hp).add ((hRi.sub (integrable_const 1)).const_mul 2))
    (fun x ↦ BetaPrimeCommon.log_le_surrogate L p q x)
  change (∫ x,L x q ∂νlaw p) ≤ ∫ x,L x p+2*(R x-1) ∂νlaw p at hbound
  have he := integral_add (integrable_logDensity hp hp) ((hRi.sub (integrable_const 1)).const_mul 2)
  change (∫ x,L x p+2*(R x-1) ∂νlaw p) = _ at he
  rw [he] at hbound
  change (∫ x,L x q ∂νlaw p) ≤ (∫ x,L x p ∂νlaw p)+(∫ x,2*(R x-1) ∂νlaw p) at hbound
  rw [integral_const_mul] at hbound
  have hi := integral_sub hRi (integrable_const 1)
  change (∫ x,R x-1 ∂νlaw p) = _ at hi
  rw [hi] at hbound
  simp only [integral_const,probReal_univ,one_smul] at hbound
  exact hbound.trans_lt (by
    change (∫ x,L x p ∂νlaw p)+2*((∫ x,R x ∂νlaw p)-1)<_
    linarith)

theorem compact_excludes {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {p : V} (hp : p∈domain) (s : IIDSample P (νlaw p))
    {K A : Set V} (hK : IsCompact K) (hKD : K ⊆ domain) (_ht : p∈K)
    (hA : IsCompact A) (hAK : A ⊆ K) (htA : p∉A) :
    ∃ δ>0, Excludes P (meanGap s L p) A δ := by
  letI : IsProbabilityMeasure (νlaw p) := by rw [law_eq_safe hp]; exact law_isProbabilityMeasure hp
  obtain ⟨B,hB⟩ := hK.bddAbove_image (PiLp.continuous_apply 2 _ 1).continuousOn
  obtain ⟨M,hM⟩ := hK.bddAbove_image (continuousOn_intercept.mono hKD)
  obtain ⟨ht,hi,hy⟩ := integrable_profile_parts hp
  let e := fun y ↦ exp y+|y|/2+B+M
  have hei : Integrable e (νlaw p) :=
    (((ht.add (hy.abs.div_const 2)).add (integrable_const B)).add (integrable_const M))
  have hcont (x : ℝ) : ContinuousOn (L x) K := fun q hq ↦
    (regularDensity.derivative_log q (hKD hq) x).continuousAt.continuousWithinAt
  exact compact_excludes_of_continuous s hA hAK htA
    (continuous_log (safe_mem p)).measurable (integrable_logDensity hp hp)
    (fun q _ ↦ (continuous_log (safe_mem q)).measurable)
    (fun q hq ↦ integrable_logDensity hp (hKD hq)) hcont
    (fun q hq ↦ ⟨univ,e,isOpen_univ,mem_univ _,hei,ae_of_all _ fun y z hz ↦ by
      simp [L,safe_eq (hKD hz.1),logDensity_rates y z (hKD hz.1),e]
      have hlog := log_le_sub_one_of_pos (add_pos (exp_pos y) (hKD hz.1).2)
      linarith [hB (mem_image_of_mem _ hz.1),hM (mem_image_of_mem _ hz.1),
        neg_abs_le y,mul_pos (rateA_pos (hKD hz.1)) (exp_pos y),
        mul_pos (rateD_pos (hKD hz.1)) (exp_pos (-y))]⟩)
    (fun q hq hne ↦ expected_gap hp (hKD hq) hne)


namespace CompactSlice

open Asymptotics.Held

variable {k : ℕ} {Ω : Type*} [MeasurableSpace Ω]
  {P : Measure Ω} [IsProbabilityMeasure P]
local notation "F" => EuclideanSpace ℝ (Fin k)

/-- Every fixed-threshold fatigue regime is a coordinate slice of
the normalized fatigue log-excess law. Coefficients are not changed: the injection gives
the reported order of the free block. -/
theorem compact_slice_limit {p : V} (hp : p ∈ domain)
    (s : IIDSample P (νlaw p)) (e : Fin k ↪ Fin 2) {K : Set F}
    (hK : IsCompact K)
    (hKD : K ⊆ (point (includeCoordinates e) (LocalDensity.interior regularDensity p hp)
      (freeTruth e p)).domain)
    (ht : freeTruth e p ∈ interior K)
    (m : EstimatorSequence Ω F)
    (hf : NearLocal.NearMaximizes s
      (fun y z ↦ L y (chart (includeCoordinates e) p (freeTruth e p) z)) K m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((FatigueFixedThresholdLocal.information p).submatrix e e) ∧
      Tendsto (fun n ↦ P {w | m.estimate n w ∉ interior K}) atTop (𝓝 0) := by
  let A := includeCoordinates e
  let t := freeTruth e p
  let φ := chart A p t
  let Lslice := fun y z ↦ L y (φ z)
  have hc : Continuous φ := by unfold φ chart; fun_prop
  have htφ : φ t=p := by simp [φ,chart]
  have hinj : Function.Injective φ := by
    intro z u he
    have hh : A (z-t)=A (u-t) := add_left_cancel he
    exact sub_left_inj.mp ((includeCoordinates_isometry e).injective hh)
  have hs : Consistent P m.estimate t := by
    apply LocalRoot.consistent_of_compact_exclusion s (interior_subset ht) _ m hf
    intro ε hε
    let C := K ∩ {z | ε ≤ dist z t}
    have hC : IsCompact C := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
    obtain ⟨δ,hδ,G,hG,hbG⟩ := compact_excludes hp s
      (hK.image hc) (by rintro _ ⟨z,hz,rfl⟩; exact hKD hz)
      (by rw [← htφ]; exact mem_image_of_mem _ (interior_subset ht)) (hC.image hc)
      (image_mono inter_subset_left)
      (by rintro ⟨z,hz,hzp⟩
          have he := hinj (hzp.trans htφ.symm)
          have hh := hz.2
          change ε ≤ dist z t at hh
          simp [he,not_le.mpr hε] at hh)
    refine ⟨δ,hδ,G,hG,?_⟩
    intro n w hw z hz
    have h := hbG n w hw (φ z) (mem_image_of_mem _ hz)
    change δ < meanGap s Lslice t n w z
    unfold meanGap Lslice
    rw [htφ]
    exact h
  let h := localLikelihood hp
  have hl := local_restrict h A (includeCoordinates_isometry e) t
  have hmom := scoreMoments_restrict (scoreMoments hp) A (includeCoordinates_isometry e).injective
  have hmean := mean_hessian_restrict h A (mean_hessian hp)
  have he := LocalRoot.compact_near_limit_of_consistent s
    (p := point A (LocalDensity.interior regularDensity p hp) t)
    ht hl (by simpa only [point,chart,sub_self,map_zero,add_zero,LocalDensity.interior] using hmom)
    (by simpa only [point,chart,sub_self,map_zero,add_zero,LocalDensity.interior] using hmean)
    m hf hs
  simpa only [point,t,A,includeCoordinates_information] using he

theorem exists_compact_slice {p : V} (hp : p ∈ domain) (e : Fin k ↪ Fin 2) :
    ∃ K : Set F, IsCompact K ∧
      K ⊆ (point (includeCoordinates e) (LocalDensity.interior regularDensity p hp)
        (freeTruth e p)).domain ∧ freeTruth e p ∈ interior K := by
  let t := point (includeCoordinates e) (LocalDensity.interior regularDensity p hp) (freeTruth e p)
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (t.isOpen_domain.mem_nhds t.truth_mem)
  exact ⟨Metric.closedBall t.truth (r/2),isCompact_closedBall _ _,
    (Metric.closedBall_subset_ball (half_lt_self hr)).trans hsub,
    mem_interior_iff_mem_nhds.mpr (Metric.closedBall_mem_nhds _ (half_pos hr))⟩

end CompactSlice
/-- Dossier criterion under a held threshold; its change to log
excess contributes only the fixed Jacobian. -/
theorem log_excess_identity {p : V} (hp : p∈domain) {x μ : ℝ} (hx : μ<x) :
    L (log (x-μ)) p =
      UnivariateML.Fatigue.logDensity (p 0) (p 1) (x-μ)+log (x-μ) := by
  simp [L,safe_eq hp,logDensity,exp_log (sub_pos.mpr hx)]

end
end Asymptotics.FatigueFixedThresholdLocal
end
