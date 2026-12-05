module

public import Asymptotics.Families.GedKernel
public import Asymptotics.Families.Ged
public import Asymptotics.Families.Gamma
import all Asymptotics.Families.Gamma
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.SpecialFunctions.Log.Deriv
import Mathlib.Analysis.InnerProductSpace.LinearMap

set_option linter.style.header false

@[expose] public section

open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace

namespace Asymptotics.GedRegular

open GedKernel (term)
abbrev V := EuclideanSpace ℝ (Fin 3)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

def tuple (p : V) : Ged.Parameter := (p 0,p 1,p 2)
def fullDomain : Set V := tuple ⁻¹' Ged.domain
def domain : Set V := {p | 0 < p 1 ∧ 1 < p 2}
theorem domain_open : IsOpen domain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2))
theorem toFull {p : V} (hp : p ∈ domain) : p ∈ fullDomain := ⟨hp.1,hp.2.le⟩

noncomputable def logFactor (v : ℝ) :=
  (log (Gamma (3/v))-log (Gamma (1/v)))/2
noncomputable def A (v : ℝ) := log 2 + log (Gamma (1+1/v))-logFactor v
noncomputable def C (v : ℝ) := exp (v*logFactor v)
noncomputable def z (x : ℝ) (p : V) := (x-p 0)/p 1
noncomputable def K (o : Bool) (k : ℕ) (j : ℝ) (x : ℝ) (p : V) :=
  term o k (z x p,p 2-j)
noncomputable def logDensity (x : ℝ) (p : V) := Ged.reportedLogDensity x (tuple p)
noncomputable def density (x : ℝ) (p : V) := exp (logDensity x p)
noncomputable def law (p : V) := Ged.reportedLaw (tuple p)

theorem analytic_logFactor {v : ℝ} (hv : 0 < v) : AnalyticAt ℝ logFactor v := by
  have h (k : ℝ) (hk : 0 < k) : AnalyticAt ℝ (fun u : ℝ ↦ log (Gamma (k/u))) v :=
    (Asymptotics.Gamma.analyticAt_logGamma (div_pos hk hv)).comp
      ((analyticAt_const (v := k)).div analyticAt_id hv.ne')
  exact ((h 3 (by norm_num)).sub (h 1 one_pos)).div_const (c := 2)

theorem analytic_A {v : ℝ} (hv : 0 < v) : AnalyticAt ℝ A v := by
  have h : AnalyticAt ℝ (fun u : ℝ ↦ 1+1/u) v :=
    analyticAt_const.add (analyticAt_const.div analyticAt_id hv.ne')
  have hg : AnalyticAt ℝ (fun u : ℝ ↦ log (Gamma (1+1/u))) v :=
    (Asymptotics.Gamma.analyticAt_logGamma (show 0 < 1+1/v by positivity)).comp (f := fun u : ℝ ↦ 1+1/u) (g := Real.log ∘ Real.Gamma) (x := v) h
  exact (analyticAt_const.add hg).sub (analytic_logFactor hv)

theorem analytic_C {v : ℝ} (hv : 0 < v) : AnalyticAt ℝ C v :=
  (analyticAt_id.mul (analytic_logFactor hv)).rexp

theorem C_pos (v : ℝ) : 0 < C v := exp_pos _

theorem factor_eq {v : ℝ} (hv : 1 ≤ v) : Ged.reportFactor v = exp (logFactor v) := by
  have hv' : 0 < v := by linarith
  have h1 := Gamma_pos_of_pos (one_div_pos.mpr hv')
  have h3 := Gamma_pos_of_pos (div_pos (by norm_num : (0:ℝ)<3) hv')
  unfold Ged.reportFactor UnivariateML.Ged.sdFactor logFactor
  rw [max_eq_right hv, ← log_div h3.ne' h1.ne']
  have h : 0 < Gamma (3/v)/Gamma (1/v) := div_pos h3 h1
  rw [show log (Gamma (3/v)/Gamma (1/v))/2 = log (Gamma (3/v)/Gamma (1/v))*(1/2) by ring,
    ← rpow_def_of_pos h, ← sqrt_eq_rpow]

theorem logDensity_formula (x : ℝ) {p : V} (hp : p ∈ fullDomain) :
    logDensity x p = -log (p 1)-A (p 2)-C (p 2)*K false 0 0 x p := by
  change 0 < p 1 ∧ 1 ≤ p 2 at hp
  have hF := Ged.reportFactor_pos (p 2)
  have hv : 0 < p 2 := by linarith [hp.2]
  have hg := Gamma_pos_of_pos (show 0 < 1+1/p 2 by positivity)
  unfold logDensity Ged.reportedLogDensity Ged.logDensity Ged.chart tuple
  change -log (2*(p 1/Ged.reportFactor (p 2))*Gamma (1+1/p 2)) -
    (|x-p 0|/(p 1/Ged.reportFactor (p 2)))^p 2 = _
  rw [show |x-p 0|/(p 1/Ged.reportFactor (p 2)) = |z x p| * Ged.reportFactor (p 2) by
    rw [z,abs_div,abs_of_pos hp.1]; field_simp [hp.1.ne',hF.ne']]
  rw [mul_rpow (abs_nonneg _) hF.le]
  rw [log_mul (mul_ne_zero (by norm_num) (div_ne_zero hp.1.ne' hF.ne')) hg.ne',
    log_mul (by norm_num) (div_ne_zero hp.1.ne' hF.ne'),log_div hp.1.ne' hF.ne',
    factor_eq hp.2,log_exp]
  -- The power of the normalization factor is C.
  simp [A,C,K,term,rpow_def_of_pos (exp_pos (logFactor (p 2))),mul_comm]
  ring

noncomputable def scoreCoord (x : ℝ) (p : V) (i : Fin 3) : ℝ :=
  ![C (p 2)*p 2*K true 0 1 x p/p 1,
    (-1+C (p 2)*p 2*K false 0 0 x p)/p 1,
    -deriv A (p 2)-deriv C (p 2)*K false 0 0 x p-C (p 2)*K false 1 0 x p] i

noncomputable def gradient (x : ℝ) (p : V) : V :=
  WithLp.toLp 2 (fun i ↦ scoreCoord x p i)

noncomputable def hessEntry (x : ℝ) (p : V) (i j : Fin 3) : ℝ :=
  let v := p 2
  let s := p 1
  let c := C v
  let c' := deriv C v
  let D := (c' * v + c)*K true 0 1 x p+c*v*K true 1 1 x p
  let E := (c' * v + c)*K false 0 0 x p+c*v*K false 1 0 x p
  ![![-c*v*(v-1)*K false 0 2 x p/s^2,-c*v^2*K true 0 1 x p/s^2,D/s],
    ![-c*v^2*K true 0 1 x p/s^2,(1-c*v*(v+1)*K false 0 0 x p)/s^2,E/s],
    ![D/s,E/s,-deriv (deriv A) v-deriv (deriv C) v*K false 0 0 x p-
      2*c'*K false 1 0 x p-c*K false 2 0 x p]] i j

noncomputable def hessian (x : ℝ) (p : V) : V →L[ℝ] V := op (hessEntry x p)

theorem z_deriv (x : ℝ) {p : V} (hp : p ∈ domain) :
    HasFDerivAt (z x) (-(p 1)⁻¹ • pr 0 - (z x p/p 1) • pr 1) p := by
  have h := ((pr 0).hasFDerivAt (x := p)).const_sub x
  have hi := (hasDerivAt_inv hp.1.ne').comp_hasFDerivAt p ((pr 1).hasFDerivAt (x := p))
  convert h.mul hi using 1
  · funext q
    simp [z,div_eq_mul_inv]
  · apply ContinuousLinearMap.ext
    intro v
    simp [z,smul_apply,sub_apply,neg_apply]
    field_simp [hp.1.ne']
    ring

theorem z_mul_odd (x : ℝ) {p : V} {j : ℝ} (hj : j < p 2) :
    z x p * K true 0 (j+1) x p = K false 0 j x p := by
  unfold K term GedKernel.sign
  by_cases hz : z x p = 0
  · simp [hz,zero_rpow (show p 2-j ≠ 0 by linarith)]
  have he : z x p * (if z x p < 0 then (-1:ℝ) else 1) = |z x p| := by
    by_cases hn : z x p < 0
    · simp [hn,abs_of_neg hn]
    · simp [hn,abs_of_nonneg (not_lt.mp hn)]
  simp only [Bool.true_eq,if_true,Bool.false_eq_true,if_false,pow_zero,mul_one,one_mul]
  rw [← mul_assoc,he]
  calc
    _ = |z x p|^(1:ℝ)*|z x p|^(p 2-(j+1)) := by rw [rpow_one]
    _ = _ := by rw [← rpow_add (abs_pos.mpr hz)]; congr 1; ring

theorem z_mul_even (x : ℝ) {p : V} {j : ℝ} (hj : j < p 2) :
    z x p * K false 0 (j+1) x p = K true 0 j x p := by
  unfold K term GedKernel.sign
  by_cases hz : z x p = 0
  · simp [hz,zero_rpow (show p 2-j ≠ 0 by linarith)]
  have he : z x p = (if z x p < 0 then (-1:ℝ) else 1)*|z x p| := by
    by_cases hn : z x p < 0
    · simp [hn,abs_of_neg hn]
    · simp [hn,abs_of_nonneg (not_lt.mp hn)]
  simp only [Bool.true_eq,if_true,Bool.false_eq_true,if_false,pow_zero,mul_one,one_mul]
  calc
    _ = ((if z x p < 0 then (-1:ℝ) else 1)*|z x p|)*|z x p|^(p 2-(j+1)) := by rw [← he]
    _ = _ := by
      rw [mul_assoc]
      congr 1
      calc
        _ = |z x p|^(1:ℝ)*|z x p|^(p 2-(j+1)) := by rw [rpow_one]
        _ = _ := by rw [← rpow_add (abs_pos.mpr hz)]; congr 1; ring

theorem K_deriv (o : Bool) (j : ℝ) (x : ℝ) {p : V} (hp : p ∈ domain)
    (hj : 1 < p 2-j) :
    HasFDerivAt (K o 0 j x)
      (((p 2-j)*K (!o) 0 (j+1) x p) • (-(p 1)⁻¹ • pr 0 - (z x p/p 1) • pr 1) +
        K o 1 j x p • pr 2) p := by
  have h := (GedKernel.power_deriv o (z x p,p 2-j) hj).comp p
    ((z_deriv x hp).prodMk (((pr 2).hasFDerivAt (x := p)).sub_const j))
  apply h.congr_fderiv
  apply ContinuousLinearMap.ext
  intro v
  simp [K,sub_apply,smul_apply]
  rw [show p 2-j-1 = p 2-(j+1) by ring]
  simp

theorem Klog_deriv (o : Bool) (j : ℝ) (x : ℝ) {p : V} (hp : p ∈ domain)
    (hj : 1 < p 2-j) :
    HasFDerivAt (K o 1 j x)
      (((p 2-j)*K (!o) 1 (j+1) x p+K (!o) 0 (j+1) x p) •
        (-(p 1)⁻¹ • pr 0 - (z x p/p 1) • pr 1) + K o 2 j x p • pr 2) p := by
  have h := (GedKernel.logpower_deriv o (z x p,p 2-j) hj).comp p
    ((z_deriv x hp).prodMk (((pr 2).hasFDerivAt (x := p)).sub_const j))
  apply h.congr_fderiv
  apply ContinuousLinearMap.ext
  intro v
  simp [K,sub_apply,smul_apply]
  rw [show p 2-j-1 = p 2-(j+1) by ring]
  simp

theorem K_eq_mul_log (o : Bool) (k : ℕ) (j : ℝ) (x : ℝ) (p : V) :
    K o k j x p = K o 0 j x p * (log |z x p|)^k := by simp [K,term]

theorem z_mul_odd_log (x : ℝ) {p : V} {j : ℝ} (hj : j < p 2) :
    z x p * K true 1 (j+1) x p = K false 1 j x p := by
  rw [K_eq_mul_log true 1, K_eq_mul_log false 1,← mul_assoc,z_mul_odd x hj]

theorem z_mul_even_log (x : ℝ) {p : V} {j : ℝ} (hj : j < p 2) :
    z x p * K false 1 (j+1) x p = K true 1 j x p := by
  rw [K_eq_mul_log false 1, K_eq_mul_log true 1,← mul_assoc,z_mul_even x hj]

theorem log_deriv (x : ℝ) {p : V} (hp : p ∈ domain) :
    HasFDerivAt (logDensity x) (innerSL ℝ (gradient x p)) p := by
  have hv : 0 < p 2 := by linarith [hp.2]
  have hA := (analytic_A hv).differentiableAt.hasDerivAt.comp_hasFDerivAt p
    ((pr 2).hasFDerivAt (x := p))
  have hC := (analytic_C hv).differentiableAt.hasDerivAt.comp_hasFDerivAt p
    ((pr 2).hasFDerivAt (x := p))
  have hK := K_deriv false 0 x hp (by simpa using hp.2)
  have h := ((((pr 1).hasFDerivAt (x := p)).log hp.1.ne').neg.sub hA).sub (hC.mul hK)
  have he : (fun q : V ↦ -log (q 1)-A (q 2)-C (q 2)*K false 0 0 x q) =ᶠ[𝓝 p] logDensity x := by
    filter_upwards [domain_open.mem_nhds hp] with q hq
    exact (logDensity_formula x (toFull hq)).symm
  apply (h.congr_of_eventuallyEq he.symm).congr_fderiv
  apply ContinuousLinearMap.ext
  intro w
  have hZ : z x p*K true 0 1 x p = K false 0 0 x p := by
    simpa using z_mul_odd x (p := p) (j := 0) hv
  simp [gradient,scoreCoord,PiLp.inner_apply,Fin.sum_univ_three,Real.inner_apply,smul_apply,
    sub_apply,add_apply,neg_apply]
  field_simp [hp.1.ne']
  linear_combination C (p 2)*p 2*w 1*hZ

theorem hess_apply (x : ℝ) (p w : V) (i : Fin 3) :
    hessian x p w i = ∑ j : Fin 3, hessEntry x p i j*w j := by
  rw [show hessian x p w i = ((hessEntry x p)*ᵥ w.ofLp) i from
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  rfl

theorem scoreCoord_deriv (x : ℝ) {p : V} (hp : p ∈ domain) (hv2 : 2 < p 2)
    (i : Fin 3) :
    HasFDerivAt (fun q ↦ scoreCoord x q i)
      (∑ j : Fin 3, hessEntry x p i j • pr j) p := by
  have hv : 0 < p 2 := by linarith
  have hC := (analytic_C hv).differentiableAt.hasDerivAt.comp_hasFDerivAt p
    ((pr 2).hasFDerivAt (x := p))
  have hC' := (analytic_C hv).deriv.differentiableAt.hasDerivAt.comp_hasFDerivAt p
    ((pr 2).hasFDerivAt (x := p))
  have hA' := (analytic_A hv).deriv.differentiableAt.hasDerivAt.comp_hasFDerivAt p
    ((pr 2).hasFDerivAt (x := p))
  have hi := (hasDerivAt_inv hp.1.ne').comp_hasFDerivAt p ((pr 1).hasFDerivAt (x := p))
  have hν := (pr 2).hasFDerivAt (x := p)
  have hK := K_deriv false 0 x hp (by linarith)
  have hO := K_deriv true 1 x hp (by linarith)
  have hL := Klog_deriv false 0 x hp (by linarith)
  have hZ : z x p*K true 0 1 x p = K false 0 0 x p := by
    simpa using z_mul_odd x (p := p) (j := 0) hv
  have hZ' : z x p*K false 0 2 x p = K true 0 1 x p := by
    simpa only [show (1:ℝ)+1=2 by norm_num] using z_mul_even x (p := p) (j := 1) (by linarith)
  have hLZ : z x p*K true 1 1 x p = K false 1 0 x p := by
    simpa using z_mul_odd_log x (p := p) (j := 0) hv
  fin_cases i
  · have h := ((hC.mul hν).mul hO).mul hi
    convert h using 1
    · funext q
      simp [scoreCoord,div_eq_mul_inv]
    · apply ContinuousLinearMap.ext
      intro w
      simp [hessEntry,Fin.sum_univ_three,smul_apply,sub_apply,add_apply,neg_apply]
      norm_num at *
      field_simp [hp.1.ne']
      linear_combination C (p 2)*p 2*(p 2-1)*w 1*hZ'
  · have h := (((hC.mul hν).mul hK).const_add (-1)).mul hi
    convert h using 1
    · funext q
      simp [scoreCoord,div_eq_mul_inv]
    · apply ContinuousLinearMap.ext
      intro w
      simp [hessEntry,Fin.sum_univ_three,smul_apply,sub_apply,add_apply,neg_apply]
      norm_num at *
      field_simp [hp.1.ne']
      linear_combination C (p 2)*p 2^2*w 1*hZ
  · have h := (hA'.neg.sub (hC'.mul hK)).sub (hC.mul hL)
    convert h using 1
    · funext q
      rfl
    · apply ContinuousLinearMap.ext
      intro w
      simp [hessEntry,Fin.sum_univ_three,smul_apply,sub_apply,add_apply,neg_apply]
      norm_num at *
      field_simp [hp.1.ne']
      linear_combination -(deriv C (p 2)*p 2+C (p 2))*w 1*hZ-C (p 2)*p 2*w 1*hLZ

theorem gradient_deriv (x : ℝ) {p : V} (hp : p ∈ domain) (hv2 : 2 < p 2) :
    HasFDerivAt (gradient x) (hessian x p) p := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  apply HasFDerivAt.hasFDerivWithinAt
  apply (scoreCoord_deriv x hp hv2 i).congr_fderiv
  apply ContinuousLinearMap.ext
  intro w
  simp [hess_apply,smul_apply]

theorem K_continuousAt (o : Bool) (k : ℕ) (j : ℝ) (x : ℝ) {p : V}
    (hp : p ∈ domain) (hj : j < p 2) : ContinuousAt (K o k j x) p := by
  exact (GedKernel.continuousAt_term o k (z x p,p 2-j) (sub_pos.mpr hj)).comp (f := fun q : V ↦ (z x q,q 2-j)) (x := p)
    ((z_deriv x hp).continuousAt.prodMk (((pr 2).continuous.continuousAt).sub continuousAt_const))

theorem K_continuous_obs (o : Bool) (k : ℕ) (j : ℝ) {p : V}
    (hj : j < p 2) : Continuous (fun x ↦ K o k j x p) := by
  apply continuous_iff_continuousAt.mpr
  intro x
  exact (GedKernel.continuousAt_term o k (z x p,p 2-j) (sub_pos.mpr hj)).comp (f := fun y : ℝ ↦ (z y p,p 2-j)) (x := x)
    (((continuous_id.sub continuous_const).div_const (p 1)).continuousAt.prodMk continuousAt_const)

theorem scoreCoord_continuous_obs {p : V} (hp : p ∈ domain) (i : Fin 3) :
    Continuous (fun x ↦ scoreCoord x p i) := by
  have h0 := K_continuous_obs false 0 0 (p := p) (by linarith [hp.2])
  have h1 := K_continuous_obs true 0 1 (p := p) hp.2
  have h2 := K_continuous_obs false 1 0 (p := p) (by linarith [hp.2])
  fin_cases i <;> simp only [scoreCoord,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,
    Matrix.head_cons,Matrix.tail_cons] <;> fun_prop

theorem gradient_measurable {p : V} (hp : p ∈ domain) : Measurable (fun x ↦ gradient x p) :=
  ((PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).comp
    (continuous_pi fun i ↦ scoreCoord_continuous_obs hp i)).measurable

theorem scoreCoord_continuousAt (x : ℝ) {p : V} (hp : p ∈ domain) (i : Fin 3) :
    ContinuousAt (fun q ↦ scoreCoord x q i) p :=
  by
    have hv : 0 < p 2 := by linarith [hp.2]
    have hC : ContinuousAt (fun q : V ↦ C (q 2)) p :=
      (analytic_C hv).continuousAt.comp (f := fun q : V ↦ q 2) (x := p) ((pr 2).continuous.continuousAt)
    have hC' : ContinuousAt (fun q : V ↦ deriv C (q 2)) p :=
      (analytic_C hv).deriv.continuousAt.comp (f := fun q : V ↦ q 2) (x := p) ((pr 2).continuous.continuousAt)
    have hA' : ContinuousAt (fun q : V ↦ deriv A (q 2)) p :=
      (analytic_A hv).deriv.continuousAt.comp (f := fun q : V ↦ q 2) (x := p) ((pr 2).continuous.continuousAt)
    have h0 := K_continuousAt false 0 0 x hp (by linarith [hp.2])
    have h1 := K_continuousAt true 0 1 x hp hp.2
    have h2 := K_continuousAt false 1 0 x hp (by linarith [hp.2])
    have hs : ContinuousAt (fun q : V ↦ q 1) p := (pr 1).continuous.continuousAt
    have hn : ContinuousAt (fun q : V ↦ q 2) p := (pr 2).continuous.continuousAt
    fin_cases i <;> simp only [scoreCoord,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,
      Matrix.head_cons,Matrix.tail_cons] <;> fun_prop (disch := exact hp.1.ne')

theorem gradient_continuousAt (x : ℝ) {p : V} (hp : p ∈ domain) :
    ContinuousAt (gradient x) p :=
  (PiLp.continuous_toLp 2 (fun _ : Fin 3 ↦ ℝ)).continuousAt.comp
    (continuousAt_pi.mpr fun i ↦ scoreCoord_continuousAt x hp i)

theorem hessEntry_continuous_obs {p : V} (hp : p ∈ domain) (hv2 : 2 < p 2) (i j : Fin 3) :
    Continuous (fun x ↦ hessEntry x p i j) := by
  have h0 := K_continuous_obs false 0 0 (p := p) (by linarith)
  have h1 := K_continuous_obs true 0 1 (p := p) hp.2
  have h2 := K_continuous_obs false 1 0 (p := p) (by linarith)
  have h3 := K_continuous_obs false 0 2 (p := p) hv2
  have h4 := K_continuous_obs true 1 1 (p := p) hp.2
  have h5 := K_continuous_obs false 2 0 (p := p) (by linarith)
  fin_cases i <;> fin_cases j <;> simp only [hessEntry,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,
    Matrix.head_cons,Matrix.tail_cons] <;> fun_prop

theorem hessEntry_continuousAt (x : ℝ) {p : V} (hp : p ∈ domain) (hv2 : 2 < p 2) (i j : Fin 3) :
    ContinuousAt (fun q ↦ hessEntry x q i j) p := by
  have hv : 0 < p 2 := by linarith
  have hC : ContinuousAt (fun q : V ↦ C (q 2)) p :=
    (analytic_C hv).continuousAt.comp (f := fun q : V ↦ q 2) (x := p) ((pr 2).continuous.continuousAt)
  have hC' : ContinuousAt (fun q : V ↦ deriv C (q 2)) p :=
    (analytic_C hv).deriv.continuousAt.comp (f := fun q : V ↦ q 2) (x := p) ((pr 2).continuous.continuousAt)
  have hC'' : ContinuousAt (fun q : V ↦ deriv (deriv C) (q 2)) p :=
    (analytic_C hv).deriv.deriv.continuousAt.comp (f := fun q : V ↦ q 2) (x := p) ((pr 2).continuous.continuousAt)
  have hA'' : ContinuousAt (fun q : V ↦ deriv (deriv A) (q 2)) p :=
    (analytic_A hv).deriv.deriv.continuousAt.comp (f := fun q : V ↦ q 2) (x := p) ((pr 2).continuous.continuousAt)
  have h0 := K_continuousAt false 0 0 x hp (by linarith)
  have h1 := K_continuousAt true 0 1 x hp hp.2
  have h2 := K_continuousAt false 1 0 x hp (by linarith)
  have h3 := K_continuousAt false 0 2 x hp hv2
  have h4 := K_continuousAt true 1 1 x hp hp.2
  have h5 := K_continuousAt false 2 0 x hp (by linarith)
  have hs : ContinuousAt (fun q : V ↦ q 1) p := (pr 1).continuous.continuousAt
  have hn : ContinuousAt (fun q : V ↦ q 2) p := (pr 2).continuous.continuousAt
  have hss : p 1 ^ 2 ≠ 0 := pow_ne_zero _ hp.1.ne'
  fin_cases i <;> fin_cases j <;> simp only [hessEntry,Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two,
    Matrix.head_cons,Matrix.tail_cons] <;> fun_prop (disch := first | exact hss | exact hp.1.ne')

theorem hessian_measurable {p : V} (hp : p ∈ domain) (hv2 : 2 < p 2) :
    Measurable (fun x ↦ hessian x p) :=
  ((op : Matrix (Fin 3) (Fin 3) ℝ ≃⋆ₐ[ℝ] (V →L[ℝ] V)).toAlgEquiv.toLinearEquiv.toLinearMap.continuous_of_finiteDimensional.comp
    (continuous_pi fun i ↦ continuous_pi fun j ↦ hessEntry_continuous_obs hp hv2 i j)).measurable

theorem hessian_continuousAt (x : ℝ) {p : V} (hp : p ∈ domain) (hv2 : 2 < p 2) :
    ContinuousAt (hessian x) p :=
  ((op : Matrix (Fin 3) (Fin 3) ℝ ≃⋆ₐ[ℝ] (V →L[ℝ] V)).toAlgEquiv.toLinearEquiv.toLinearMap.continuous_of_finiteDimensional.continuousAt.comp
    (continuousAt_pi.mpr fun i ↦ continuousAt_pi.mpr fun j ↦ hessEntry_continuousAt x hp hv2 i j))

end Asymptotics.GedRegular
end
