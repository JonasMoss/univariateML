module

public import Asymptotics.Families.BhattSeparation
public import Asymptotics.Local.Gaussian
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.Calculus.Deriv.Inv
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.Tactic.FinCases

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace UnivariateML.SkewLSGaussian
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.Bhatt

/-- The endpoint-density/interval-mass ratio is at most linear in
the endpoint, uniformly for intervals of length bounded below.
This avoids a crude inverse-CDF-difference exponential bound. -/
theorem left_ratio_bound {l u d : ℝ} (hd : 0<d) (hdu : d≤u-l) :
    φ l/(Φ u-Φ l) ≤ Real.exp 2*(d⁻¹+1+|l|) := by
  let h := min d (1/(1+|l|))
  have hh : 0<h := lt_min hd (by positivity)
  have hd' : h≤d := min_le_left _ _
  have hh' : h≤1/(1+|l|) := min_le_right _ _
  have h1 : h≤1 := hh'.trans (div_le_one_of_le₀ (by linarith [abs_nonneg l]) (by positivity))
  have h2 : |l| * h≤1 := by
    have he := (le_div_iff₀ (show 0<1+|l| by positivity)).mp hh'
    nlinarith
  have hlu : l<u := by linarith
  have hm : 0<Φ u-Φ l := sub_pos.mpr (cdf_strictMono hlu)
  have hbound (z : ℝ) (hz : z ∈ Icc l (l+h)) : Real.exp (-2)*φ l≤φ z := by
    have hz' : 0≤z-l := sub_nonneg.mpr hz.1
    have hzh : z-l≤h := by linarith [hz.2]
    have hs := pow_le_pow_left₀ hz' hzh 2
    have hh2 := pow_le_pow_left₀ hh.le h1 2
    have h₁ := mul_le_mul_of_nonneg_left hzh (abs_nonneg l)
    have h₂ := mul_le_mul_of_nonneg_right (le_abs_self l) hz'
    have hsq : z^2/2-l^2/2≤2 := by nlinarith
    rw [phi_formula,phi_formula,← mul_assoc,mul_comm (Real.exp (-2)) (1/Real.sqrt (2*Real.pi)),
      mul_assoc,← Real.exp_add]
    exact mul_le_mul_of_nonneg_left (Real.exp_le_exp.mpr (by linarith)) (by positivity)
  have hI := intervalIntegral.integral_mono_on (μ:=volume) (show l≤l+h by linarith)
    (continuous_const.intervalIntegrable _ _) (phi_cont.intervalIntegrable _ _) hbound
  rw [intervalIntegral.integral_const,smul_eq_mul,show l+h-l=h by ring] at hI
  have hJ : (∫ z in l..(l+h), φ z)≤Φ u-Φ l := by
    rw [← interval_mass]
    linarith [cdf_strictMono.monotone (show l+h≤u by linarith)]
  have hlower : h*Real.exp (-2)*φ l≤Φ u-Φ l := by linarith
  have hratio : φ l/(Φ u-Φ l)≤Real.exp 2/h := by
    apply (div_le_iff₀ hm).mpr
    have H := mul_le_mul_of_nonneg_left hlower (show 0≤Real.exp 2/h by positivity)
    have he : Real.exp 2/h*(h*Real.exp (-2)*φ l)=φ l := by
      rw [Real.exp_neg]
      field_simp [hh.ne',Real.exp_ne_zero]
    rwa [he] at H
  apply hratio.trans
  rw [div_eq_mul_inv]
  apply mul_le_mul_of_nonneg_left _ (Real.exp_pos _).le
  rcases le_total d (1/(1+|l|)) with hle|hle
  · rw [show h=d from min_eq_left hle]
    linarith [abs_nonneg l]
  · rw [show h=1/(1+|l|) from min_eq_right hle,one_div,inv_inv]
    linarith [inv_pos.mpr hd]

theorem right_ratio_bound {l u d : ℝ} (hd : 0<d) (hdu : d≤u-l) :
    φ u/(Φ u-Φ l) ≤ Real.exp 2*(d⁻¹+1+|u|) := by
  have h := left_ratio_bound (l:= -u) (u:= -l) hd (by linarith)
  rw [cdf_reflect,cdf_reflect,show 1-Φ l-(1-Φ u)=Φ u-Φ l by ring,
    show φ (-u)=φ u by simp [phi_formula],abs_neg] at h
  exact h

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
local notation "R1" => InnerProductSpace.rankOne ℝ

@[expose] def physical (p : V) : Param := (p 0,p 1,p 2)
@[expose] def vectorDomain : Set V := {p | physical p ∈ fitDomain}
@[expose] def interior : Set V := {p | 0<p 0 ∧ 0<p 2}

theorem interior_subset : interior ⊆ vectorDomain := fun _ hp ↦ ⟨hp.1.le,hp.2⟩

@[expose] def e0 : V := !₂[1,0,0]
@[expose] def e2 : V := !₂[0,0,1]

theorem inner_e0 (v : V) : ⟪e0,v⟫_ℝ=v 0 := by
  simp [e0,PiLp.inner_apply,Fin.sum_univ_three]

theorem inner_e2 (v : V) : ⟪e2,v⟫_ℝ=v 2 := by
  simp [e2,PiLp.inner_apply,Fin.sum_univ_three]

@[expose] noncomputable def arg (c x : ℝ) (p : V) : ℝ := (x-p 1+c*p 0)/p 2
@[expose] noncomputable def dir (c x : ℝ) (p : V) : V :=
  (p 2)⁻¹ • (!₂[c,-1,0] - arg c x p • e2)

@[expose] noncomputable def dirDerivative (c x : ℝ) (p : V) : V →L[ℝ] V :=
  -(p 2)⁻¹ • (R1 (dir c x p) e2+R1 e2 (dir c x p))

theorem dir_coord (c x : ℝ) (p : V) :
    dir c x p = !₂[c/p 2,-1/p 2,-arg c x p/p 2] := by
  ext i
  fin_cases i <;> simp [dir,e2,div_eq_mul_inv] <;> ring

theorem arg_deriv {p : V} (hp : p ∈ interior) (c x : ℝ) :
    HasFDerivAt (arg c x) (innerSL ℝ (dir c x p)) p := by
  have hN := (((pr 1).hasFDerivAt (x:=p)).const_sub x).add
    (((pr 0).hasFDerivAt (x:=p)).const_mul c)
  have hI := (hasDerivAt_inv hp.2.ne').comp_hasFDerivAt p ((pr 2).hasFDerivAt (x:=p))
  have h := hN.mul hI
  convert h using 1
  · funext q; simp [arg,div_eq_mul_inv]
  · ext v
    simp [dir_coord,PiLp.inner_apply,Fin.sum_univ_three,smul_eq_mul,arg]
    field_simp [hp.2.ne']
    <;> ring

theorem dir_deriv {p : V} (hp : p ∈ interior) (c x : ℝ) :
    HasFDerivAt (dir c x) (dirDerivative c x p) p := by
  have hI := (hasDerivAt_inv hp.2.ne').comp_hasFDerivAt p ((pr 2).hasFDerivAt (x:=p))
  have hD := ((arg_deriv hp c x).smul_const e2).const_sub (!₂[c,-1,0])
  have h := hI.smul hD
  have hh : HasFDerivAt (dir c x) _ p := h
  apply hh.congr_fderiv
  ext v i
  simp [dirDerivative,dir,InnerProductSpace.rankOne_def,ContinuousLinearMap.smulRight_apply,
    inner_e2,smul_eq_mul]
  field_simp [hp.2.ne']
  <;> ring

@[expose] noncomputable def mass (x : ℝ) (p : V) : ℝ := Φ (arg 1 x p)-Φ (arg (-1) x p)
@[expose] noncomputable def R (c x : ℝ) (p : V) : ℝ := φ (arg c x p)/mass x p

theorem mass_pos {p : V} (hp : p ∈ interior) (x : ℝ) : 0<mass x p := by
  unfold mass
  apply sub_pos.mpr
  apply cdf_strictMono
  apply (div_lt_div_iff_of_pos_right hp.2).mpr
  linarith [hp.1]

theorem R_pos {p : V} (hp : p ∈ interior) (c x : ℝ) : 0<R c x p :=
  div_pos (phi_pos _) (mass_pos hp x)

@[expose] noncomputable def W (x : ℝ) (p : V) : V :=
  R 1 x p • dir 1 x p - R (-1) x p • dir (-1) x p

@[expose] noncomputable def score (x : ℝ) (p : V) : V :=
  W x p-(p 0)⁻¹ • e0

@[expose] noncomputable def L (x : ℝ) (p : V) : ℝ := fitLog x (physical p)

@[expose] noncomputable def H (x : ℝ) (p : V) : V →L[ℝ] V :=
  R 1 x p • (dirDerivative 1 x p - arg 1 x p • R1 (dir 1 x p) (dir 1 x p)) -
  R (-1) x p • (dirDerivative (-1) x p - arg (-1) x p • R1 (dir (-1) x p) (dir (-1) x p)) -
  R1 (W x p) (W x p)+(p 0)⁻¹^2 • R1 e0 e0

theorem mass_deriv {p : V} (hp : p ∈ interior) (x : ℝ) :
    HasFDerivAt (mass x) (mass x p • innerSL ℝ (W x p)) p := by
  have h := ((cdf_hasDerivAt _).comp_hasFDerivAt p (arg_deriv hp 1 x)).sub
    ((cdf_hasDerivAt _).comp_hasFDerivAt p (arg_deriv hp (-1) x))
  refine h.congr_fderiv ?_
  ext v
  simp [W,R,smul_eq_mul,ContinuousLinearMap.comp_apply,inner_sub_left,real_inner_smul_left]
  field_simp [(mass_pos hp x).ne']
  <;> ring

theorem R_deriv {p : V} (hp : p ∈ interior) (c x : ℝ) :
    HasFDerivAt (R c x)
      (-(R c x p) • (arg c x p • innerSL ℝ (dir c x p)+innerSL ℝ (W x p))) p := by
  have hN := (phi_hasDerivAt _).comp_hasFDerivAt p (arg_deriv hp c x)
  have hI := (hasDerivAt_inv (mass_pos hp x).ne').comp_hasFDerivAt p (mass_deriv hp x)
  have h := hN.mul hI
  convert h using 1
  · funext q; simp [R,div_eq_mul_inv]
  · ext v
    simp [R,smul_eq_mul,ContinuousLinearMap.comp_apply]
    field_simp [(mass_pos hp x).ne']
    <;> ring

theorem log_deriv {p : V} (hp : p ∈ interior) (x : ℝ) :
    HasFDerivAt (L x) (innerSL ℝ (score x p)) p := by
  have h := ((mass_deriv hp x).log (mass_pos hp x).ne').sub
    ((((pr 0).hasFDerivAt (x:=p)).const_mul 2).log (mul_ne_zero two_ne_zero hp.1.ne'))
  have he : (L x) =ᶠ[𝓝 p] (fun q ↦ Real.log (mass x q)-Real.log (2*q 0)) := by
    have ho : IsOpen interior := (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 0)).inter
      (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2))
    filter_upwards [ho.mem_nhds hp] with q hq
    have hq' : physical q ∈ domain := ⟨hq.1,hq.2⟩
    have hmass : density x (physical q)=mass x q/(2*q 0) := by
      simp [density,mass,arg,physical,div_eq_mul_inv,sub_eq_add_neg]
    rw [L,fitLog,fitDensity_eq hq',hmass,Real.log_div (mass_pos hq x).ne'
      (mul_ne_zero two_ne_zero hq.1.ne')]
  apply (h.congr_of_eventuallyEq he).congr_fderiv
  ext v
  simp [score,inner_sub_left,real_inner_smul_left,inner_e0,smul_eq_mul]
  field_simp [hp.1.ne',(mass_pos hp x).ne']
  <;> ring

theorem score_deriv {p : V} (hp : p ∈ interior) (x : ℝ) :
    HasFDerivAt (score x) (H x p) p := by
  have hU := (R_deriv hp 1 x).smul (dir_deriv hp 1 x)
  have hL := (R_deriv hp (-1) x).smul (dir_deriv hp (-1) x)
  have hA := ((hasDerivAt_inv hp.1.ne').comp_hasFDerivAt p ((pr 0).hasFDerivAt (x:=p))).smul_const e0
  have h := (hU.sub hL).sub hA
  have hh : HasFDerivAt (score x) _ p := h
  apply hh.congr_fderiv
  ext v i
  simp [H,W,InnerProductSpace.rankOne_def,ContinuousLinearMap.smulRight_apply,
    inner_e0,smul_eq_mul,inner_sub_left,real_inner_smul_left]
  ring

end Asymptotics.Bhatt

end
