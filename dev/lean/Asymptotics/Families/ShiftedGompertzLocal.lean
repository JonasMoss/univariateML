module

public import Asymptotics.Families.ShiftedGompertzConfine
public import Asymptotics.Local.Gaussian
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.Calculus.Deriv.Inv
import Mathlib.Analysis.Calculus.ParametricIntegral
import Mathlib.MeasureTheory.Function.L2Space
import Mathlib.Tactic.FinCases

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.ShiftedGompertz

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

@[expose] def physical (p : V) : Param := (p 0,p 1)
@[expose] def interior : Set V := {p | 0 < p 0 ∧ 0 < p 1}
@[expose] def fitDomain : Set V := {p | physical p ∈ domain}

theorem interior_subset : interior ⊆ fitDomain := fun _ hp ↦ ⟨hp.1,hp.2.le⟩

@[expose] noncomputable def t (x : ℝ) (p : V) : ℝ := Real.exp (-p 0*x)
@[expose] noncomputable def A (x : ℝ) (p : V) : ℝ := 1+p 1*(1-t x p)
@[expose] noncomputable def L (x : ℝ) (p : V) : ℝ := clippedLog x (physical p)

@[expose] noncomputable def s0 (x : ℝ) (p : V) : ℝ :=
  (p 0)⁻¹-x+p 1*x*t x p+p 1*x*t x p/A x p
@[expose] noncomputable def s1 (x : ℝ) (p : V) : ℝ := -t x p+(1-t x p)/A x p
@[expose] noncomputable def score (x : ℝ) (p : V) : V := !₂[s0 x p,s1 x p]

@[expose] noncomputable def h00 (x : ℝ) (p : V) : ℝ :=
  -(p 0)⁻¹^2-p 1*x^2*t x p-p 1*x^2*t x p/A x p-(p 1*x*t x p/A x p)^2
@[expose] noncomputable def h01 (x : ℝ) (p : V) : ℝ := x*t x p+x*t x p/(A x p)^2
@[expose] noncomputable def h11 (x : ℝ) (p : V) : ℝ := -((1-t x p)/A x p)^2

@[expose] noncomputable def B00 : V →L[ℝ] V := (pr 0).smulRight !₂[1,0]
@[expose] noncomputable def B01 : V →L[ℝ] V := (pr 1).smulRight !₂[1,0]+(pr 0).smulRight !₂[0,1]
@[expose] noncomputable def B11 : V →L[ℝ] V := (pr 1).smulRight !₂[0,1]

@[expose] noncomputable def H (x : ℝ) (p : V) : V →L[ℝ] V :=
  h00 x p • B00+h01 x p • B01+h11 x p • B11

theorem H_apply (x : ℝ) (p v : V) :
    H x p v = !₂[h00 x p*v 0+h01 x p*v 1,h01 x p*v 0+h11 x p*v 1] := by
  ext i
  fin_cases i <;> simp [H,B00,B01,B11,ContinuousLinearMap.smulRight_apply] <;> ring

theorem A_ge_one {x : ℝ} {p : V} (hp : p ∈ fitDomain) (hx : 0 ≤ x) : 1 ≤ A x p :=
  (factor_bounds hp hx).1

theorem t_deriv (x : ℝ) (p : V) :
    HasFDerivAt (t x) ((-x*t x p) • pr 0) p := by
  have h := (((pr 0).hasFDerivAt (x:=p)).neg.mul_const x).exp
  apply HasFDerivAt.congr_fderiv h
  ext v
  simp [t,smul_eq_mul]
  ring

theorem A_deriv (x : ℝ) (p : V) :
    HasFDerivAt (A x) ((p 1*x*t x p) • pr 0+(1-t x p) • pr 1) p := by
  have h := (((pr 1).hasFDerivAt (x:=p)).mul ((t_deriv x p).const_sub 1)).const_add 1
  have hh : HasFDerivAt (A x) _ p := h
  apply hh.congr_fderiv
  ext v
  simp [smul_eq_mul]
  ring

theorem log_deriv {x : ℝ} {p : V} (hp : p ∈ interior) (hx : 0 ≤ x) :
    HasFDerivAt (fun q ↦ logDensity x (physical q)) (innerSL ℝ (score x p)) p := by
  have ha := (zero_lt_one.trans_le (A_ge_one (interior_subset hp) hx)).ne'
  have hb := hp.1.ne'
  have h := ((((pr 0).hasFDerivAt (x:=p)).log hb).sub
      (((pr 0).hasFDerivAt (x:=p)).mul_const x) |>.sub
      (((pr 1).hasFDerivAt (x:=p)).mul (t_deriv x p))).add ((A_deriv x p).log ha)
  convert h using 1
  · rfl
  · ext v
    simp [score,s0,s1,PiLp.inner_apply,Fin.sum_univ_two,
      Real.inner_apply,smul_eq_mul,div_eq_mul_inv]
    ring

theorem score_deriv {x : ℝ} {p : V} (hp : p ∈ interior) (hx : 0 ≤ x) :
    HasFDerivAt (score x) (H x p) p := by
  have ha := (zero_lt_one.trans_le (A_ge_one (interior_subset hp) hx)).ne'
  have hb := hp.1.ne'
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    have hN := (((pr 1).hasFDerivAt (x:=p)).mul_const x).mul (t_deriv x p)
    have hI := (hasDerivAt_inv hb).comp_hasFDerivAt p ((pr 0).hasFDerivAt (x:=p))
    have hAI := (hasDerivAt_inv ha).comp_hasFDerivAt p (A_deriv x p)
    have h := ((hI.sub_const x).add hN).add (hN.mul hAI)
    convert h using 1
    · funext q; simp [score,s0,s1,div_eq_mul_inv]
    · ext v
      change (H x p v) 0 = _
      simp [H_apply,h00,h01,ContinuousLinearMap.comp_apply,smul_eq_mul]
      field_simp [hb,ha]
      unfold A
      ring
  · apply HasFDerivAt.hasFDerivWithinAt
    have hAI := (hasDerivAt_inv ha).comp_hasFDerivAt p (A_deriv x p)
    have h := (t_deriv x p).neg.add (((t_deriv x p).const_sub 1).mul hAI)
    convert h using 1
    · funext q; simp [score,s0,s1,div_eq_mul_inv]
    · ext v
      change (H x p v) 1 = _
      simp [H_apply,h01,h11,ContinuousLinearMap.comp_apply,smul_eq_mul]
      field_simp [ha]
      unfold A
      ring

theorem t_bounds {x : ℝ} {p : V} (hp : p ∈ interior) (hx : 0 ≤ x) :
    0 < t x p ∧ t x p ≤ 1 := by
  exact ⟨Real.exp_pos _,Real.exp_le_one_iff.mpr (by nlinarith [hp.1])⟩

theorem quotient_bounds {x : ℝ} {p : V} (hp : p ∈ interior) (hx : 0 ≤ x) :
    0 ≤ t x p/A x p ∧ t x p/A x p ≤ 1 ∧
    0 ≤ (1-t x p)/A x p ∧ (1-t x p)/A x p ≤ 1 ∧
    0 ≤ t x p/(A x p)^2 ∧ t x p/(A x p)^2 ≤ 1 := by
  have ht := t_bounds hp hx
  have ha := A_ge_one (interior_subset hp) hx
  have ha' : 0 < A x p := by linarith
  have hsq : 1 ≤ (A x p)^2 := by nlinarith
  refine ⟨div_nonneg ht.1.le ha'.le, (div_le_iff₀ ha').mpr (by linarith),
    div_nonneg (by linarith) ha'.le,(div_le_iff₀ ha').mpr (by linarith),
    div_nonneg ht.1.le (sq_nonneg _), (div_le_iff₀ (sq_pos_of_pos ha')).mpr (by linarith)⟩

theorem score_coord_bounds {x : ℝ} {p : V} (hp : p ∈ interior) (hx : 0 ≤ x) :
    |s0 x p| ≤ (p 0)⁻¹+(1+2*p 1)*x ∧ |s1 x p| ≤ 2 := by
  have ht := t_bounds hp hx
  have hq := quotient_bounds hp hx
  have hη : 0 < p 1 := hp.2
  have hb : 0 < p 0 := hp.1
  have hh : 0 ≤ p 1*x := by positivity
  have hs : 0 ≤ p 1*x*t x p := mul_nonneg hh ht.1.le
  have hs' : p 1*x*t x p ≤ p 1*x := by
    simpa using mul_le_mul_of_nonneg_left ht.2 hh
  have hA : p 1*x*t x p/A x p = p 1*x*(t x p/A x p) := by ring
  have hU := mul_le_mul_of_nonneg_left hq.2.1 hh
  have hL := mul_nonneg hh hq.1
  constructor
  · rw [s0,hA]
    apply abs_le.mpr
    constructor <;> linarith [inv_pos.mpr hb]
  · rw [s1]
    exact abs_le.mpr ⟨by linarith [hq.2.2.1],by linarith [hq.2.2.2.1]⟩

theorem hessian_coord_bounds {x : ℝ} {p : V} (hp : p ∈ interior) (hx : 0 ≤ x) :
    |h00 x p| ≤ (p 0)⁻¹^2+(2*p 1+(p 1)^2)*x^2 ∧
      |h01 x p| ≤ 2*x ∧ |h11 x p| ≤ 1 := by
  have ht := t_bounds hp hx
  have hq := quotient_bounds hp hx
  have hη : 0 < p 1 := hp.2
  have hh : 0 ≤ p 1*x^2 := by positivity
  have hs : 0 ≤ p 1*x^2*t x p := mul_nonneg hh ht.1.le
  have hs' : p 1*x^2*t x p ≤ p 1*x^2 := by
    simpa using mul_le_mul_of_nonneg_left ht.2 hh
  have hA : p 1*x^2*t x p/A x p = p 1*x^2*(t x p/A x p) := by ring
  have hB : p 1*x*t x p/A x p = p 1*x*(t x p/A x p) := by ring
  have hV : 0 ≤ p 1*x*(t x p/A x p) := mul_nonneg (by positivity) hq.1
  have hW : p 1*x*(t x p/A x p) ≤ p 1*x := by
    simpa using mul_le_mul_of_nonneg_left hq.2.1 (show 0 ≤ p 1*x by positivity)
  have hsq := pow_le_pow_left₀ hV hW 2
  have hL := mul_nonneg hh hq.1
  have hU := mul_le_mul_of_nonneg_left hq.2.1 hh
  have h01a := mul_nonneg hx ht.1.le
  have h01b := mul_nonneg hx hq.2.2.2.2.1
  have h01c := mul_le_mul_of_nonneg_left ht.2 hx
  have h01d := mul_le_mul_of_nonneg_left hq.2.2.2.2.2 hx
  have h11a := pow_le_pow_left₀ hq.2.2.1 hq.2.2.2.1 2
  refine ⟨?_,?_,?_⟩
  · rw [h00,hA,hB]
    rw [abs_of_nonpos (by
      have hsq0 := sq_nonneg ((p 0)⁻¹)
      have hsq1 := sq_nonneg (p 1*x*(t x p/A x p))
      linarith)]
    nlinarith
  · rw [h01,show x*t x p/(A x p)^2=x*(t x p/(A x p)^2) by ring,
      abs_of_nonneg (add_nonneg h01a h01b)]
    linarith
  · rw [h11,abs_neg,abs_of_nonneg (sq_nonneg _)]
    simpa using h11a

theorem hessian_norm_bound {x : ℝ} {p : V} (hp : p ∈ interior) (hx : 0 ≤ x) :
    ‖H x p‖ ≤ ((p 0)⁻¹^2+(2*p 1+(p 1)^2)*x^2)*‖B00‖+
      2*x*‖B01‖+‖B11‖ := by
  have h := hessian_coord_bounds hp hx
  calc
    _ ≤ ‖h00 x p • B00‖+‖h01 x p • B01‖+‖h11 x p • B11‖ :=
      (norm_add_le _ _).trans (add_le_add (norm_add_le _ _) le_rfl)
    _ ≤ _ := by
      simp only [norm_smul,Real.norm_eq_abs]
      have h0 := mul_le_mul_of_nonneg_right h.1 (norm_nonneg B00)
      have h1 := mul_le_mul_of_nonneg_right h.2.1 (norm_nonneg B01)
      have h2 := mul_le_mul_of_nonneg_right h.2.2 (norm_nonneg B11)
      linarith

theorem Hessian_param_continuousOn (x : ℝ) (hx : 0 ≤ x) :
    ContinuousOn (H x) interior := by
  intro p hp
  have hb := hp.1.ne'
  have ha := (zero_lt_one.trans_le (A_ge_one (interior_subset hp) hx)).ne'
  have hc0 : Continuous (fun q : V ↦ q 0) := (PiLp.continuous_apply 2 _ 0)
  have hc1 : Continuous (fun q : V ↦ q 1) := (PiLp.continuous_apply 2 _ 1)
  have hc : ContinuousAt (H x) p := by
    unfold H h00 h01 h11 A t
    unfold A t at ha
    have hsq := pow_ne_zero 2 ha
    fun_prop (disch := first | assumption | exact hsq)
  exact hc.continuousWithinAt

theorem Hessian_obs_continuousOn {p : V} (hp : p ∈ interior) :
    ContinuousOn (fun x ↦ H x p) (Ici 0) := by
  intro x hx
  have ha := (zero_lt_one.trans_le (A_ge_one (interior_subset hp) hx)).ne'
  have hc : ContinuousAt (fun x ↦ H x p) x := by
    unfold H h00 h01 h11 A t
    unfold A t at ha
    have hsq := pow_ne_zero 2 ha
    fun_prop (disch := first | assumption | exact hsq)
  exact hc.continuousWithinAt

theorem power_integrable {p : Param} (hp : p ∈ domain) (j : ℕ) :
    Integrable (fun x : ℝ ↦ x^j) (law p) := by
  let R := p.1/2
  have hR : 0 < R := by have hb : 0 < p.1 := hp.1; dsimp [R]; positivity
  have hR' : R < p.1 := by have hb : 0 < p.1 := hp.1; dsimp [R]; linarith
  let C := ((Nat.factorial j : ℕ):ℝ)/R^j
  have hc : 0 < (Nat.factorial j:ℝ) := by exact_mod_cast Nat.factorial_pos j
  refine ((exp_tilt_integrable hp hR').const_mul C).mono' (by fun_prop) ?_
  filter_upwards [law_ae_pos p] with x hx
  rw [Real.norm_of_nonneg (pow_nonneg hx.le _)]
  have h := Real.pow_div_factorial_le_exp (R*x) (mul_nonneg hR.le hx.le) j
  rw [mul_pow,div_le_iff₀ hc] at h
  dsimp [C]
  rw [div_mul_eq_mul_div]
  apply (le_div_iff₀ (pow_pos hR j)).mpr
  nlinarith [h]

@[expose] noncomputable def G (x : ℝ) (p : V) : V := score (max x 0) p
@[expose] noncomputable def HH (x : ℝ) (p : V) : V →L[ℝ] V := H (max x 0) p

@[expose] def point (p : V) (hp : p ∈ interior) : InteriorPoint V where
  truth := p
  domain := interior
  truth_mem := hp
  isOpen_domain := (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 0)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1))

theorem score_obs_continuousOn {p : V} (hp : p ∈ interior) :
    ContinuousOn (fun x ↦ score x p) (Ici 0) := by
  intro x hx
  have ha := (zero_lt_one.trans_le (A_ge_one (interior_subset hp) hx)).ne'
  have hc : ContinuousAt (fun x ↦ score x p) x := by
    rw [show (fun x ↦ score x p) = (fun x ↦ WithLp.toLp 2 ![s0 x p,s1 x p]) from rfl]
    apply (PiLp.continuous_toLp 2 _).continuousAt.comp
    apply continuousAt_pi.mpr
    intro i
    fin_cases i <;> simp only [Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.head_cons]
    all_goals
      unfold s0 s1 A t
      unfold A t at ha
      fun_prop (disch := assumption)
  exact hc.continuousWithinAt

theorem G_continuous {p : V} (hp : p ∈ interior) : Continuous (fun x ↦ G x p) :=
  (score_obs_continuousOn hp).comp_continuous (continuous_id.max continuous_const)
    (fun x ↦ le_max_right x 0)

theorem HH_continuous {p : V} (hp : p ∈ interior) : Continuous (fun x ↦ HH x p) :=
  (Hessian_obs_continuousOn hp).comp_continuous (continuous_id.max continuous_const)
    (fun x ↦ le_max_right x 0)

noncomputable def localLikelihood {p : V} (hp : p ∈ interior) :
    LocalLikelihood (ν:=law (physical p)) (point p hp) L G HH := by
  let r := min (p 0) (p 1)/2
  have hr : 0 < r := by dsimp [r]; have := hp.1; have := hp.2; positivity
  have hcoord (q : V) (hq : q ∈ Metric.closedBall p r) (i : Fin 2) : |q i-p i| ≤ r := by
    have h := (PiLp.norm_apply_le (q-p) i).trans (Metric.mem_closedBall.mp hq)
    simpa [dist_eq_norm,Real.norm_eq_abs] using h
  have hr0 : r ≤ p 0/2 := div_le_div_of_nonneg_right (min_le_left _ _) (by norm_num)
  have hr1 : r ≤ p 1/2 := div_le_div_of_nonneg_right (min_le_right _ _) (by norm_num)
  have hb : 0 < p 0 := hp.1
  have hη : 0 < p 1 := hp.2
  have hsub : Metric.closedBall p r ⊆ interior := by
    intro q hq
    have h0 := (abs_le.mp (hcoord q hq 0)).1
    have h1 := (abs_le.mp (hcoord q hq 1)).1
    exact ⟨by linarith,by linarith⟩
  let B := p 1+r
  let C := (p 0/2)⁻¹^2*‖B00‖+‖B11‖
  let D := (2*B+B^2)*‖B00‖
  let E := 2*‖B01‖
  let := law_probability (interior_subset hp)
  refine {
    radius := r
    radius_pos := hr
    ball_subset := hsub
    deriv_log := fun x q hq ↦ log_deriv (hsub hq) (le_max_right x 0)
    deriv_gradient := fun x q hq ↦ score_deriv (hsub hq) (le_max_right x 0)
    continuous_hessian := fun x ↦ (Hessian_param_continuousOn (max x 0) (le_max_right x 0)).mono hsub
    measurable_hessian := fun q hq ↦ (HH_continuous (hsub hq)).measurable
    envelope := fun x ↦ C+D*(max x 0)^2+E*max x 0
    integrable_envelope := ?_, bound := ?_ }
  · have hI := ((integrable_const C).add ((power_integrable (interior_subset hp) 2).const_mul D)).add
      ((obs_integrable (interior_subset hp)).const_mul E)
    apply hI.congr
    filter_upwards [law_ae_pos (physical p)] with x hx
    simp [max_eq_left hx.le]
  · intro x q hq
    have h0 := (abs_le.mp (hcoord q hq 0)).1
    have h1 := (abs_le.mp (hcoord q hq 1)).2
    have hq0 : p 0/2 ≤ q 0 := by linarith
    have hq1 : q 1 ≤ B := by dsimp [B]; linarith
    have hqη : 0 < q 1 := (hsub hq).2
    have hinv := (inv_le_inv₀ (hsub hq).1 (show 0<p 0/2 by positivity)).mpr hq0
    have hs := pow_le_pow_left₀ (show 0 ≤ (q 0)⁻¹ by exact inv_nonneg.mpr (hsub hq).1.le) hinv 2
    have hs' := pow_le_pow_left₀ hqη.le hq1 2
    have h := hessian_norm_bound (hsub hq) (le_max_right x 0)
    have hcoef : 2*q 1+(q 1)^2 ≤ 2*B+B^2 := by linarith
    have hmul := mul_le_mul_of_nonneg_right hcoef (sq_nonneg (max x 0))
    have hmul' := mul_le_mul_of_nonneg_right (add_le_add hs hmul) (norm_nonneg B00)
    change ‖H (max x 0) q‖ ≤ C+D*(max x 0)^2+E*max x 0
    dsimp [C,D,E]
    linarith

end Asymptotics.ShiftedGompertz

end
