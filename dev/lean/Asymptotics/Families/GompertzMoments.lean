module

public import Asymptotics.Families.Gompertz
public import Asymptotics.Local.Gaussian
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import all UnivariateML.Family.Misc
import Mathlib.MeasureTheory.Function.L2Space
import Mathlib.Analysis.Calculus.ContDiff.Deriv
import Mathlib.Tactic.FinCases
import Mathlib.MeasureTheory.Measure.OpenPos

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace intervalIntegral
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.Gompertz

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

/-- Integrated first and second exposure moments. -/
@[expose] noncomputable def exposure (p : V) (j : ℕ) (x : ℝ) : ℝ :=
  ∫ t in (0:ℝ)..x, t^j*Real.exp (p 0+p 1*t)

theorem exposure_eq (p : V) (j : ℕ) (x : ℝ) :
    exposure p j x = Real.exp (p 0) * UnivariateML.Gompertz.moment (fun _ : Fin 1 ↦ x) j (p 1) := by
  unfold exposure UnivariateML.Gompertz.moment
  simp only [Fin.sum_univ_one,Real.exp_add]
  rw [← intervalIntegral.integral_const_mul]
  congr 1
  funext t
  ring

theorem exposure_hasFDerivAt (p : V) (j : ℕ) (x : ℝ) :
    HasFDerivAt (fun q ↦ exposure q j x)
      (exposure p j x • pr 0 + exposure p (j+1) x • pr 1) p := by
  let M := UnivariateML.Gompertz.moment (fun _ : Fin 1 ↦ x) j
  let M' := UnivariateML.Gompertz.moment (fun _ : Fin 1 ↦ x) (j+1)
  have hm := UnivariateML.Gompertz.moment_deriv (fun _ : Fin 1 ↦ x) j (p 1)
  have h := ((pr 0).hasFDerivAt (x:=p)).exp.mul
    (hm.comp_hasFDerivAt p ((pr 1).hasFDerivAt (x:=p)))
  convert h using 1
  · funext q
    rw [exposure_eq]
    rfl
  · ext v
    simp [exposure_eq,ContinuousLinearMap.comp_apply,smul_eq_mul]
    ring

theorem exposure_x_derivative (p : V) (j : ℕ) (x : ℝ) :
    HasDerivAt (exposure p j) (x^j*Real.exp (p 0+p 1*x)) x := by
  unfold exposure
  have hc : Continuous (fun t : ℝ ↦ t^j*Real.exp (p 0+p 1*t)) := by fun_prop
  exact intervalIntegral.integral_hasDerivAt_right (hc.intervalIntegrable _ _)
    hc.aestronglyMeasurable.stronglyMeasurableAtFilter hc.continuousAt

theorem exposure_x_continuous (p : V) (j : ℕ) : Continuous (exposure p j) :=
  continuous_iff_continuousAt.mpr fun x ↦ (exposure_x_derivative p j x).continuousAt

theorem exposure_nonneg {p : V} (j : ℕ) {x : ℝ} (hx : 0 ≤ x) :
    0 ≤ exposure p j x := by
  apply intervalIntegral.integral_nonneg hx
  intro t ht
  exact mul_nonneg (pow_nonneg ht.1 _) (Real.exp_pos _).le

theorem exposure_upper {p : V} (hp : p ∈ domain) (j : ℕ) {x : ℝ} (hx : 0 ≤ x) :
    exposure p j x ≤ x^(j+1)*Real.exp (p 0+p 1*x) := by
  have hb : 0 < p 1 := hp
  have hF : IntervalIntegrable (fun t : ℝ ↦ t^j*Real.exp (p 0+p 1*t)) volume 0 x :=
    (by fun_prop : Continuous _).intervalIntegrable _ _
  have hh : ∀ t ∈ Icc (0:ℝ) x, t^j*Real.exp (p 0+p 1*t) ≤ x^j*Real.exp (p 0+p 1*x) := by
    intro t ht
    exact mul_le_mul (pow_le_pow_left₀ ht.1 ht.2 _) (Real.exp_le_exp.mpr (by
      linarith [mul_le_mul_of_nonneg_left ht.2 hb.le])) (Real.exp_pos _).le (pow_nonneg hx _)
  have H := intervalIntegral.integral_mono_on hx hF (intervalIntegrable_const) hh
  simpa [exposure,pow_succ,intervalIntegral.integral_const,smul_eq_mul,mul_comm,mul_left_comm,mul_assoc] using H

/-- All the exposure moments are square integrable under every interior
truth. The bound is exponential because polynomial moments can be
absorbed into an exponential tilt. -/
theorem exposure_memLp {p q : V} (hp : p ∈ domain) (hq : q ∈ domain) (j : ℕ) :
    MemLp (exposure q j) 2 (law p) := by
  apply (memLp_two_iff_integrable_sq (exposure_x_continuous q j).aestronglyMeasurable).mpr
  let C := ((Nat.factorial (j+1):ℕ):ℝ)*Real.exp (q 0)
  have hC : 0 ≤ C := by dsimp [C]; positivity
  refine ((exp_tilt_integrable hp (2*(1+q 1))).const_mul (C^2)).mono'
    ((exposure_x_continuous q j).pow 2).aestronglyMeasurable ?_
  filter_upwards [law_ae_pos p] with x hx
  have hpow := Real.pow_div_factorial_le_exp x hx.le (j+1)
  have hf : 0 < ((Nat.factorial (j+1):ℕ):ℝ) := by exact_mod_cast Nat.factorial_pos _
  have hpow' := (div_le_iff₀ hf).mp hpow
  have hE := mul_le_mul_of_nonneg_right hpow' (Real.exp_pos (q 0+q 1*x)).le
  have hE' : exposure q j x ≤ C*Real.exp ((1+q 1)*x) := by
    apply (exposure_upper hq j hx.le).trans
    convert hE using 1
    dsimp [C]
    rw [Real.exp_add, show (1+q 1)*x=x+q 1*x by ring,Real.exp_add]
    ring
  rw [Real.norm_of_nonneg (sq_nonneg _),show Real.exp (2*(1+q 1)*x) =
      Real.exp ((1+q 1)*x)^2 by rw [← Real.exp_nat_mul]; congr 1; norm_num; ring,← mul_pow]
  exact pow_le_pow_left₀ (exposure_nonneg j hx.le) hE' 2

/-- The raw score in log-initial-hazard and growth coordinates. -/
@[expose] noncomputable def score (p : V) (x : ℝ) : V :=
  !₂[1-exposure p 0 x,x-exposure p 1 x]

@[expose] noncomputable def curvature (p : V) (x : ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![exposure p 0 x,exposure p 1 x;exposure p 1 x,exposure p 2 x]

theorem hasFDerivAt_logDensity (p : V) (x : ℝ) :
    HasFDerivAt (logDensity x) (innerSL ℝ (score p x)) p := by
  have h := (((pr 0).hasFDerivAt (x:=p)).add (((pr 1).hasFDerivAt (x:=p)).mul_const x)).sub
    (exposure_hasFDerivAt p 0 x)
  convert h using 1
  · funext q
    unfold logDensity exposure
    simp
  · ext v
    simp [score,PiLp.inner_apply,Real.inner_apply,Fin.sum_univ_two,ContinuousLinearMap.comp_apply]
    ring

theorem exposure_exp_bound {p : V} (hp : p ∈ domain) (j : ℕ) {x : ℝ} (hx : 0 ≤ x) :
    exposure p j x ≤ ((Nat.factorial (j+1):ℕ):ℝ)*Real.exp (p 0)*
      Real.exp ((1+p 1)*x) := by
  have hpow := Real.pow_div_factorial_le_exp x hx (j+1)
  have hf : 0 < ((Nat.factorial (j+1):ℕ):ℝ) := by exact_mod_cast Nat.factorial_pos _
  have hpow' := (div_le_iff₀ hf).mp hpow
  have hE := mul_le_mul_of_nonneg_right hpow' (Real.exp_pos (p 0+p 1*x)).le
  apply (exposure_upper hp j hx).trans
  convert hE using 1
  rw [Real.exp_add,show (1+p 1)*x=x+p 1*x by ring,Real.exp_add]
  ring

theorem power_memLp {p : V} (hp : p ∈ domain) (j : ℕ) :
    MemLp (fun x : ℝ ↦ x^j) 2 (law p) := by
  apply (memLp_two_iff_integrable_sq (by fun_prop)).mpr
  let C := ((Nat.factorial (j*2):ℕ):ℝ)
  refine ((exp_tilt_integrable hp 1).const_mul C).mono' (by fun_prop) ?_
  filter_upwards [law_ae_pos p] with x hx
  rw [Real.norm_of_nonneg (sq_nonneg _),← pow_mul]
  have h := Real.pow_div_factorial_le_exp x hx.le (j*2)
  have hpos : 0 < C := by dsimp [C]; exact_mod_cast Nat.factorial_pos _
  simpa [C, mul_comm] using (div_le_iff₀ hpos).mp h

theorem density_eq_hazard_mul_survival {p : V} (hp : p ∈ domain) (x : ℝ) :
    Real.exp (logDensity x p) = Real.exp (p 0+p 1*x)*survival p x := by
  rw [logDensity_eq hp,survival,← Real.exp_add]
  congr 1

/-- Survival times any exponentially bounded nonnegative function
vanishes at infinity; the proof uses the already verified tail bound. -/
theorem mul_survival_tendsto_zero {p : V} (hp : p ∈ domain)
    {F : ℝ → ℝ} {C R : ℝ} (hC : 0 ≤ C)
    (hb : ∀ x ≥ 0, 0 ≤ F x ∧ F x ≤ C*Real.exp (R*x)) :
    Tendsto (fun x ↦ F x*survival p x) atTop (𝓝 0) := by
  let C' := Real.exp (p 0+Real.exp (p 0)/p 1+
    (p 1+(R-p 1)+1)^2/(2*Real.exp (p 0)*p 1))
  have hlim : Tendsto (fun x : ℝ ↦ (C*Real.exp (-p 0)*C')*Real.exp (-x)) atTop (𝓝 0) := by
    simpa using (Real.tendsto_exp_atBot.comp tendsto_neg_atTop_atBot).const_mul
      (C*Real.exp (-p 0)*C')
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
  · filter_upwards [eventually_ge_atTop (0:ℝ)] with x hx
    exact mul_nonneg (hb x hx).1 (Real.exp_pos _).le
  · filter_upwards [eventually_ge_atTop (0:ℝ)] with x hx
    have he : Real.exp (R*x)*survival p x =
        Real.exp (-p 0)*Real.exp (logDensity x p+(R-p 1)*x) := by
      rw [logDensity_eq hp,survival,← Real.exp_add,← Real.exp_add]
      congr 1
      ring
    calc
      _ ≤ C*Real.exp (R*x)*survival p x :=
        mul_le_mul_of_nonneg_right (hb x hx).2 (Real.exp_pos _).le
      _ = C*(Real.exp (-p 0)*Real.exp (logDensity x p+(R-p 1)*x)) := by rw [mul_assoc,he]
      _ ≤ _ := by
        have hh := mul_le_mul_of_nonneg_left (weighted_bound hp (R-p 1) x hx)
          (mul_nonneg hC (Real.exp_pos (-p 0)).le)
        dsimp [C'] at *
        simpa [mul_assoc] using hh

theorem integral_weighted_zero {p : V} (hp : p ∈ domain)
    {F g : ℝ → ℝ} (hg : Integrable g (law p))
    (hd : ∀ x ≥ 0, HasDerivAt F (Real.exp (logDensity x p)*g x) x)
    (hzero : F 0=0) (hlim : Tendsto F atTop (𝓝 0)) :
    (∫ x,g x ∂law p) = 0 := by
  have hm := (measurable_logDensity hp).exp.ennreal_ofReal
  have hi := hg
  rw [law,integrable_withDensity_iff_integrable_smul' hm
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)] at hi
  simp_rw [ENNReal.toReal_ofReal (Real.exp_pos _).le,smul_eq_mul] at hi
  rw [law,integral_withDensity_eq_integral_toReal_smul hm
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  simp_rw [ENNReal.toReal_ofReal (Real.exp_pos _).le,smul_eq_mul]
  rw [integral_Ioi_of_hasDerivAt_of_tendsto' hd hi hlim,hzero,sub_self]

theorem exposure_mean {p : V} (hp : p ∈ domain) (j : ℕ) :
    (∫ x,exposure p j x ∂law p) = ∫ x,x^j ∂law p := by
  let := law_probability hp
  have hi := (exposure_memLp hp hp j).integrable (by norm_num)
  have hj := (power_memLp hp j).integrable (by norm_num)
  have h := integral_weighted_zero hp (g:=fun x ↦ x^j-exposure p j x)
    (F:=fun x ↦ exposure p j x*survival p x) (hj.sub hi) ?_ ?_ ?_
  · change (∫ x,(fun x ↦ x^j-exposure p j x) x ∂law p) = 0 at h
    have he : (∫ x,x^j-exposure p j x ∂law p) =
        (∫ x,x^j ∂law p)-∫ x,exposure p j x ∂law p := integral_sub hj hi
    rw [he,sub_eq_zero] at h
    exact h.symm
  · intro x hx
    convert (exposure_x_derivative p j x).mul (survival_derivative hp x) using 1
    rw [density_eq_hazard_mul_survival hp]
    simp only [Pi.mul_apply]
    ring
  · simp [exposure]
  · apply mul_survival_tendsto_zero hp (C:=((Nat.factorial (j+1):ℕ):ℝ)*Real.exp (p 0))
      (R:=1+p 1) (by positivity)
    exact fun x hx ↦ ⟨exposure_nonneg j hx,exposure_exp_bound hp j hx⟩

theorem exposure_product_mean {p : V} (hp : p ∈ domain) (i j : ℕ) :
    (∫ x,exposure p i x*exposure p j x ∂law p) =
      ∫ x,x^i*exposure p j x+x^j*exposure p i x ∂law p := by
  let := law_probability hp
  have hi := exposure_memLp hp hp i
  have hj := exposure_memLp hp hp j
  have hA : Integrable (fun x ↦ x^i*exposure p j x+x^j*exposure p i x) (law p) :=
    ((power_memLp hp i).integrable_mul hj).add ((power_memLp hp j).integrable_mul hi)
  have hB : Integrable (fun x ↦ exposure p i x*exposure p j x) (law p) := hi.integrable_mul hj
  have h := integral_weighted_zero hp
    (g:=fun x ↦ x^i*exposure p j x+x^j*exposure p i x-exposure p i x*exposure p j x)
    (F:=fun x ↦ exposure p i x*exposure p j x*survival p x) (hA.sub hB) ?_ ?_ ?_
  · have he : (∫ x,x^i*exposure p j x+x^j*exposure p i x-exposure p i x*exposure p j x ∂law p) =
      (∫ x,x^i*exposure p j x+x^j*exposure p i x ∂law p) -
        ∫ x,exposure p i x*exposure p j x ∂law p := integral_sub hA hB
    rw [he,sub_eq_zero] at h
    exact h.symm
  · intro x hx
    convert ((exposure_x_derivative p i x).mul (exposure_x_derivative p j x)).mul
      (survival_derivative hp x) using 1
    rw [density_eq_hazard_mul_survival hp]
    simp only [Pi.mul_apply]
    ring
  · simp [exposure]
  · let Cj (j : ℕ) := ((Nat.factorial (j+1):ℕ):ℝ)*Real.exp (p 0)
    apply mul_survival_tendsto_zero hp (C:=Cj i*Cj j) (R:=2*(1+p 1)) (by dsimp [Cj]; positivity)
    intro x hx
    have hi' := exposure_nonneg (p:=p) i hx
    have hj' := exposure_nonneg (p:=p) j hx
    refine ⟨mul_nonneg hi' hj',?_⟩
    have h := mul_le_mul (exposure_exp_bound hp i hx) (exposure_exp_bound hp j hx)
      hj' (by positivity)
    apply h.trans_eq
    dsimp [Cj]
    rw [show 2*(1+p 1)*x=(1+p 1)*x+(1+p 1)*x by ring,Real.exp_add]
    ring

theorem score_coord (p : V) (x : ℝ) (i : Fin 2) :
    score p x i = x^i.val-exposure p i.val x := by
  fin_cases i <;> simp [score]

theorem score_continuous (p : V) : Continuous (score p) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  change Continuous (fun x ↦ score p x i)
  simp_rw [score_coord]
  exact (continuous_id.pow _).sub (exposure_x_continuous p _)

theorem score_memLp {p : V} (hp : p ∈ domain) (i : Fin 2) :
    MemLp (fun x ↦ score p x i) 2 (law p) := by
  simp_rw [score_coord]
  exact (power_memLp hp i.val).sub (exposure_memLp hp hp i.val)

theorem score_mean_coord {p : V} (hp : p ∈ domain) (i : Fin 2) :
    (∫ x,score p x i ∂law p) = 0 := by
  let := law_probability hp
  simp_rw [score_coord]
  rw [integral_sub ((power_memLp hp i.val).integrable (by norm_num))
    ((exposure_memLp hp hp i.val).integrable (by norm_num)),exposure_mean hp,sub_self]

@[expose] noncomputable def information (p : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  fun i j ↦ cov[fun x ↦ score p x i,fun x ↦ score p x j;law p]

/-- The expected negative Hessian entries equal the score covariance. -/
theorem information_entry_eq {p : V} (hp : p ∈ domain) (i j : Fin 2) :
    information p i j = ∫ x,exposure p (i.val+j.val) x ∂law p := by
  let := law_probability hp
  unfold information
  rw [covariance_eq_sub (score_memLp hp i) (score_memLp hp j),
    score_mean_coord hp i,score_mean_coord hp j,zero_mul,sub_zero]
  simp_rw [score_coord]
  let A (x : ℝ) := x^(i.val+j.val)
  let B (x : ℝ) := x^i.val*exposure p j.val x+x^j.val*exposure p i.val x
  let C (x : ℝ) := exposure p i.val x*exposure p j.val x
  have hA : Integrable A (law p) := (power_memLp hp _).integrable (by norm_num)
  have hB : Integrable B (law p) :=
    ((power_memLp hp i.val).integrable_mul (exposure_memLp hp hp j.val)).add
      ((power_memLp hp j.val).integrable_mul (exposure_memLp hp hp i.val))
  have hC : Integrable C (law p) := (exposure_memLp hp hp i.val).integrable_mul
    (exposure_memLp hp hp j.val)
  have he (x : ℝ) : (x^i.val-exposure p i.val x)*(x^j.val-exposure p j.val x) =
      A x-B x+C x := by
    dsimp [A,B,C]
    rw [pow_add]
    ring
  change (∫ x,(x^i.val-exposure p i.val x)*(x^j.val-exposure p j.val x) ∂law p) = _
  simp_rw [he]
  calc
    (∫ x,A x-B x+C x ∂law p) = (∫ x,A x-B x ∂law p)+∫ x,C x ∂law p :=
      integral_add (hA.sub hB) hC
    _ = ∫ x,A x ∂law p := by
      have hh : (∫ x,C x ∂law p) = ∫ x,B x ∂law p := exposure_product_mean hp _ _
      have hAB : (∫ x,A x-B x ∂law p) = (∫ x,A x ∂law p)-∫ x,B x ∂law p := integral_sub hA hB
      rw [hAB,hh,sub_add_cancel]
    _ = _ := (exposure_mean hp _).symm

theorem score_projection_memLp {p : V} (hp : p ∈ domain) (v : V) :
    MemLp (fun x ↦ ⟪score p x,v⟫_ℝ) 2 (law p) := by
  simp only [PiLp.inner_apply,Real.inner_apply]
  exact memLp_finsetSum _ fun i _ ↦ (score_memLp hp i).mul_const (v i)

theorem score_projection_mean {p : V} (hp : p ∈ domain) (v : V) :
    (∫ x,⟪score p x,v⟫_ℝ ∂law p) = 0 := by
  let := law_probability hp
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [integral_finsetSum _ (fun i _ ↦ ((score_memLp hp i).integrable (by norm_num)).mul_const (v i))]
  simp [MeasureTheory.integral_mul_const,score_mean_coord hp]

theorem score_projection_variance {p : V} (hp : p ∈ domain) (v : V) :
    Var[fun x ↦ ⟪score p x,v⟫_ℝ;law p] = ⟪op (information p) v,v⟫_ℝ := by
  let := law_probability hp
  have h := score_memLp hp
  rw [← covariance_self (score_projection_memLp hp v).aemeasurable,
    real_inner_comm v (op (information p) v),Matrix.inner_toEuclideanCLM]
  simp only [PiLp.inner_apply,Real.inner_apply]
  rw [covariance_fun_sum_fun_sum (fun i ↦ (h i).mul_const (v i))
    (fun i ↦ (h i).mul_const (v i))]
  simp only [covariance_mul_const_left,covariance_mul_const_right,Matrix.mulVec,dotProduct,
    Finset.mul_sum,information]
  exact Finset.sum_congr rfl fun i _ ↦ Finset.sum_congr rfl fun j _ ↦ by ring

theorem score_projection_constant {p : V} (hp : p ∈ domain) {v : V} {c : ℝ}
    (h : ∀ x > 0, ⟪score p x,v⟫_ℝ=c) : v=0 := by
  have hb : 0 < p 1 := hp
  let F (x : ℝ) := (1-exposure p 0 x)*v 0+(x-exposure p 1 x)*v 1
  have hF (x : ℝ) : F x = ⟪score p x,v⟫_ℝ := by
    simp [F,score,PiLp.inner_apply,Real.inner_apply,Fin.sum_univ_two]
    ring
  have hd (x : ℝ) : HasDerivAt F (v 1-(v 0+v 1*x)*Real.exp (p 0+p 1*x)) x := by
    have h' := (((exposure_x_derivative p 0 x).const_sub 1).mul_const (v 0)).add
      (((hasDerivAt_id x).sub (exposure_x_derivative p 1 x)).mul_const (v 1))
    convert h' using 1
    · rfl
    · simp
      ring
  have hzero (x : ℝ) (hx : 0<x) : v 1=(v 0+v 1*x)*Real.exp (p 0+p 1*x) := by
    have he : F =ᶠ[𝓝 x] (fun _ ↦ c) := by
      filter_upwards [Ioi_mem_nhds hx] with y hy
      rw [hF]; exact h y hy
    have hh := ((hd x).congr_of_eventuallyEq he.symm).unique (hasDerivAt_const x c)
    linarith
  have hd' (x : ℝ) : HasDerivAt (fun y ↦ (v 0+v 1*y)*Real.exp (p 0+p 1*y))
      ((v 1+p 1*(v 0+v 1*x))*Real.exp (p 0+p 1*x)) x := by
    have hh := (((hasDerivAt_id x).const_mul (v 1)).const_add (v 0)).mul
      (((hasDerivAt_id x).const_mul (p 1)).const_add (p 0)).exp
    convert hh using 1
    · funext y; rfl
    · simp; ring
  have hlin (x : ℝ) (hx : 0<x) : v 1+p 1*(v 0+v 1*x)=0 := by
    have he : (fun y ↦ (v 0+v 1*y)*Real.exp (p 0+p 1*y)) =ᶠ[𝓝 x] (fun _ ↦ v 1) := by
      filter_upwards [Ioi_mem_nhds hx] with y hy
      exact (hzero y hy).symm
    have hh := ((hd' x).congr_of_eventuallyEq he.symm).unique (hasDerivAt_const x (v 1))
    exact (mul_eq_zero.mp hh).resolve_right (Real.exp_pos _).ne'
  have hv1 : v 1=0 := by
    have he := hlin 1 one_pos
    have he' := hlin 2 (by norm_num)
    have hh : p 1*v 1=0 := by nlinarith
    exact (mul_eq_zero.mp hh).resolve_left hb.ne'
  have hv0 : v 0=0 := by
    have hh := hlin 1 one_pos
    simp [hv1,hb.ne'] at hh
    exact hh
  ext i
  fin_cases i <;> simp [hv0,hv1]

theorem information_posDef {p : V} (hp : p ∈ domain) :
    (information p).PosDef := by
  let := law_probability hp
  refine Matrix.posDef_iff_dotProduct_mulVec.mpr ⟨?_,?_⟩
  · ext i j
    simp [Matrix.conjTranspose_apply,information,covariance_comm]
  intro x hx
  let v : V := WithLp.toLp 2 x
  suffices hv : 0 < Var[fun y ↦ ⟪score p y,v⟫_ℝ;law p] by
    rw [score_projection_variance hp,real_inner_comm,Matrix.inner_toEuclideanCLM] at hv
    simpa [v] using hv
  apply lt_of_le_of_ne' (variance_nonneg _ _)
  intro hzero
  have hae := ae_eq_integral_of_variance_eq_zero (score_projection_memLp hp v) hzero
  have hac : volume.restrict (Ioi (0:ℝ)) ≪ law p := by
    unfold law
    apply withDensity_absolutelyContinuous' (measurable_logDensity hp).exp.ennreal_ofReal.aemeasurable
    exact ae_of_all _ fun x ↦ (ENNReal.ofReal_pos.mpr (Real.exp_pos _)).ne'
  have he := Measure.eqOn_open_of_ae_eq (hac.ae_eq hae) isOpen_Ioi
    ((score_continuous p).inner continuous_const).continuousOn continuous_const.continuousOn
  exact hx (congrArg WithLp.ofLp (score_projection_constant hp (fun x hx ↦ he hx)))

theorem scoreMoments {p : V} (hp : p ∈ domain) :
    ScoreMoments (law p) (score p) (information p) :=
  ⟨information_posDef hp,(score_continuous p).measurable,
    score_projection_memLp hp,score_projection_mean hp,score_projection_variance hp⟩

@[expose] noncomputable def A00 : V →L[ℝ] V := (pr 0).smulRight !₂[1,0]
@[expose] noncomputable def A01 : V →L[ℝ] V := (pr 1).smulRight !₂[1,0]+(pr 0).smulRight !₂[0,1]
@[expose] noncomputable def A11 : V →L[ℝ] V := (pr 1).smulRight !₂[0,1]

@[expose] noncomputable def hessian (p : V) (x : ℝ) : V →L[ℝ] V :=
  -(exposure p 0 x • A00+exposure p 1 x • A01+exposure p 2 x • A11)

theorem hessian_apply (p : V) (x : ℝ) (v : V) :
    hessian p x v = !₂[-(exposure p 0 x*v 0+exposure p 1 x*v 1),
      -(exposure p 1 x*v 0+exposure p 2 x*v 1)] := by
  ext i
  fin_cases i <;> simp [hessian,A00,A01,A11,ContinuousLinearMap.smulRight_apply] <;> ring

theorem score_hasFDerivAt (p : V) (x : ℝ) :
    HasFDerivAt (fun q ↦ score q x) (hessian p x) p := by
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := (exposure_hasFDerivAt p 0 x).const_sub 1
    convert h using 1
    · rfl
    · ext v
      rw [ContinuousLinearMap.comp_apply]
      change (hessian p x v) 0 = _
      simp [hessian_apply,ContinuousLinearMap.comp_apply,smul_eq_mul]
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := (exposure_hasFDerivAt p 1 x).const_sub x
    convert h using 1
    · rfl
    · ext v
      rw [ContinuousLinearMap.comp_apply]
      change (hessian p x v) 1 = _
      simp [hessian_apply,ContinuousLinearMap.comp_apply,smul_eq_mul]

theorem hessian_x_continuous (p : V) : Continuous (hessian p) := by
  unfold hessian
  exact ((exposure_x_continuous p 0).smul continuous_const |>.add
    ((exposure_x_continuous p 1).smul continuous_const) |>.add
    ((exposure_x_continuous p 2).smul continuous_const)).neg

theorem hessian_param_continuous (x : ℝ) : Continuous (fun p ↦ hessian p x) := by
  have he (j : ℕ) : Continuous (fun p : V ↦ exposure p j x) :=
    continuous_iff_continuousAt.mpr fun q ↦ (exposure_hasFDerivAt q j x).continuousAt
  unfold hessian
  exact ((he 0).smul continuous_const |>.add ((he 1).smul continuous_const) |>.add
    ((he 2).smul continuous_const)).neg

theorem hessian_integrable {p : V} (hp : p ∈ domain) :
    Integrable (hessian p) (law p) := by
  let := law_probability hp
  unfold hessian
  exact ((((exposure_memLp hp hp 0).integrable (by norm_num)).smul_const A00).add
    (((exposure_memLp hp hp 1).integrable (by norm_num)).smul_const A01) |>.add
    (((exposure_memLp hp hp 2).integrable (by norm_num)).smul_const A11)).neg

theorem mean_hessian {p : V} (hp : p ∈ domain) :
    (∫ x,hessian p x ∂law p) = -op (information p) := by
  let := law_probability hp
  apply ContinuousLinearMap.ext
  intro v
  ext i
  let ev : (V →L[ℝ] V) →L[ℝ] ℝ := (pr i).comp (ContinuousLinearMap.apply ℝ V v)
  change ev (∫ x,hessian p x ∂law p) = _
  rw [← ev.integral_comp_comm (hessian_integrable hp)]
  change (∫ x,(hessian p x v) i ∂law p) = _
  have hm (j : ℕ) : Integrable (exposure p j) (law p) :=
    (exposure_memLp hp hp j).integrable (by norm_num)
  fin_cases i
  · simp only [hessian_apply]
    change (∫ x,-(exposure p 0 x*v 0+exposure p 1 x*v 1) ∂law p) = _
    have h : (∫ x,-(exposure p 0 x*v 0+exposure p 1 x*v 1) ∂law p) =
      -((∫ x,exposure p 0 x ∂law p)*v 0+(∫ x,exposure p 1 x ∂law p)*v 1) := by
      rw [MeasureTheory.integral_neg,integral_add ((hm 0).mul_const _) ((hm 1).mul_const _),
        MeasureTheory.integral_mul_const,MeasureTheory.integral_mul_const]
    have h00 : information p 0 0 = ∫ x,exposure p 0 x ∂law p := information_entry_eq hp 0 0
    have h01 : information p 0 1 = ∫ x,exposure p 1 x ∂law p := information_entry_eq hp 0 1
    rw [h,← h00,← h01]
    simp [Matrix.ofLp_toEuclideanCLM,Matrix.mulVec,dotProduct,Fin.sum_univ_two]
  · simp only [hessian_apply]
    change (∫ x,-(exposure p 1 x*v 0+exposure p 2 x*v 1) ∂law p) = _
    have h : (∫ x,-(exposure p 1 x*v 0+exposure p 2 x*v 1) ∂law p) =
      -((∫ x,exposure p 1 x ∂law p)*v 0+(∫ x,exposure p 2 x ∂law p)*v 1) := by
      rw [MeasureTheory.integral_neg,integral_add ((hm 1).mul_const _) ((hm 2).mul_const _),
        MeasureTheory.integral_mul_const,MeasureTheory.integral_mul_const]
    have h10 : information p 1 0 = ∫ x,exposure p 1 x ∂law p := information_entry_eq hp 1 0
    have h11 : information p 1 1 = ∫ x,exposure p 2 x ∂law p := information_entry_eq hp 1 1
    rw [h,← h10,← h11]
    simp [Matrix.ofLp_toEuclideanCLM,Matrix.mulVec,dotProduct,Fin.sum_univ_two]

@[expose] def point (p : V) (hp : p ∈ domain) : InteriorPoint V where
  domain := domain
  truth := p
  isOpen_domain := isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)
  truth_mem := hp

@[expose] noncomputable def clippedGradient (x : ℝ) (q : V) : V := score q (max x 0)
@[expose] noncomputable def clippedHessian (x : ℝ) (q : V) : V →L[ℝ] V := hessian q (max x 0)

theorem clippedGradient_ae_eq (p : V) :
    (fun x ↦ clippedGradient x p) =ᵐ[law p] score p := by
  filter_upwards [law_ae_pos p] with x hx
  simp [clippedGradient,max_eq_left hx.le]

theorem clippedScoreMoments {p : V} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun x ↦ clippedGradient x p) (information p) := by
  have H := scoreMoments hp
  have he (v : V) : (fun x ↦ ⟪clippedGradient x p,v⟫_ℝ) =ᵐ[law p]
      (fun x ↦ ⟪score p x,v⟫_ℝ) :=
    (clippedGradient_ae_eq p).mono fun x hx ↦ congrArg (fun z : V ↦ ⟪z,v⟫_ℝ) hx
  refine ⟨H.posDef,(score_continuous p).measurable.comp (by fun_prop),?_,?_,?_⟩
  · intro v
    exact (H.square_integrable v).ae_eq (he v).symm
  · intro v
    rw [MeasureTheory.integral_congr_ae (he v)]
    exact H.centered v
  · intro v
    rw [variance_congr (he v)]
    exact H.variance v

theorem clipped_mean_hessian {p : V} (hp : p ∈ domain) :
    (∫ x,clippedHessian x p ∂law p) = -op (information p) := by
  have he : (fun x ↦ clippedHessian x p) =ᵐ[law p] hessian p := by
    filter_upwards [law_ae_pos p] with x hx
    simp [clippedHessian,max_eq_left hx.le]
  rw [MeasureTheory.integral_congr_ae he]
  exact mean_hessian hp

theorem hessian_norm_bound (p : V) {x : ℝ} (hx : 0 ≤ x) :
    ‖hessian p x‖ ≤ exposure p 0 x*‖A00‖+exposure p 1 x*‖A01‖+
      exposure p 2 x*‖A11‖ := by
  rw [hessian,norm_neg]
  refine (norm_add_le _ _).trans (add_le_add (norm_add_le _ _) le_rfl) |>.trans_eq ?_
  simp only [norm_smul,Real.norm_of_nonneg (exposure_nonneg 0 hx),
    Real.norm_of_nonneg (exposure_nonneg 1 hx),Real.norm_of_nonneg (exposure_nonneg 2 hx)]

/-- Verified C² derivative data and an integrable Hessian envelope on
a fixed ball in the joint concave chart. -/
noncomputable def localLikelihood {p : V} (hp : p ∈ domain) :
    LocalLikelihood (ν:=law p) (point p hp) clippedLog clippedGradient clippedHessian := by
  have hb : 0 < p 1 := hp
  let r := p 1/2
  have hr : 0 < r := by dsimp [r]; positivity
  have hcoord (q : V) (hq : q ∈ Metric.closedBall p r) (i : Fin 2) :
      |q i-p i| ≤ r := by
    have h := (PiLp.norm_apply_le (q-p) i).trans (Metric.mem_closedBall.mp hq)
    simpa [dist_eq_norm,Real.norm_eq_abs] using h
  have hsub : Metric.closedBall p r ⊆ domain := by
    intro q hq
    have h := (abs_le.mp (hcoord q hq 1)).1
    change 0 < q 1
    dsimp [r] at h
    linarith
  let Cj (j : ℕ) := ((Nat.factorial (j+1):ℕ):ℝ)*Real.exp (p 0+r)
  let C := Cj 0*‖A00‖+Cj 1*‖A01‖+Cj 2*‖A11‖
  let R := 1+p 1+r
  refine { radius := r
           radius_pos := hr
           ball_subset := hsub
           deriv_log := fun x q _ ↦ hasFDerivAt_logDensity q (max x 0)
           deriv_gradient := fun x q _ ↦ score_hasFDerivAt q (max x 0)
           continuous_hessian := fun x ↦ (hessian_param_continuous (max x 0)).continuousOn
           measurable_hessian := fun q _ ↦ (hessian_x_continuous q).measurable.comp (by fun_prop)
           envelope := fun x ↦ C*Real.exp (R*max x 0)
           integrable_envelope := ?_
           bound := ?_ }
  · apply ((exp_tilt_integrable hp R).const_mul C).congr
    filter_upwards [law_ae_pos p] with x hx
    simp [max_eq_left hx.le]
  · intro x q hq
    let y := max x 0
    have hy : 0 ≤ y := le_max_right _ _
    have hq0 := (abs_le.mp (hcoord q hq 0)).2
    have hq1 := (abs_le.mp (hcoord q hq 1)).2
    have hM (j : ℕ) : exposure q j y ≤ Cj j*Real.exp (R*y) := by
      apply (exposure_exp_bound (hsub hq) j hy).trans
      dsimp [Cj,R]
      have ha : Real.exp (q 0) ≤ Real.exp (p 0+r) := Real.exp_le_exp.mpr (by linarith)
      have he : Real.exp ((1+q 1)*y) ≤ Real.exp ((1+p 1+r)*y) :=
        Real.exp_le_exp.mpr (mul_le_mul_of_nonneg_right (by linarith) hy)
      exact mul_le_mul (mul_le_mul_of_nonneg_left ha (by positivity)) he (Real.exp_pos _).le (by positivity)
    change ‖hessian q y‖ ≤ C*Real.exp (R*y)
    apply (hessian_norm_bound q hy).trans
    have h0 := mul_le_mul_of_nonneg_right (hM 0) (norm_nonneg A00)
    have h1 := mul_le_mul_of_nonneg_right (hM 1) (norm_nonneg A01)
    have h2 := mul_le_mul_of_nonneg_right (hM 2) (norm_nonneg A11)
    dsimp [C]
    nlinarith only [h0,h1,h2]

end Asymptotics.Gompertz

end
