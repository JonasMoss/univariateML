module

public import Asymptotics.Families.BurrFace
public import Asymptotics.Local.Gaussian
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.Analysis.SpecialFunctions.Gaussian.GaussianIntegral
import Mathlib.Tactic.FinCases
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.GCongr

set_option linter.style.header false

public section

open Real Set MeasureTheory ProbabilityTheory Filter Topology RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.Burr

abbrev Parameter := EuclideanSpace ℝ (Fin 3)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)

@[expose] def reportedDomain : Set Parameter := {p | 0 < p 0 ∧ 0 < p 1 ∧ 0 < p 2}
@[expose] noncomputable def toChart (p : Parameter) : Chart := (p 0,p 1,log (p 2))
@[expose] noncomputable def report (q : Chart) : Parameter := WithLp.toLp 2 ![q.1,q.2.1,exp q.2.2]

theorem report_toChart {p : Parameter} (hp : p ∈ reportedDomain) : report (toChart p) = p := by
  ext i
  fin_cases i <;> simp [report,toChart,exp_log hp.2.2]

theorem toChart_report (q : Chart) : toChart (report q) = q := by simp [report,toChart]

theorem continuous_report : Continuous report := by
  apply (PiLp.continuous_toLp (p := 2) (β := fun _ : Fin 3 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact continuous_fst
  · exact continuous_fst.comp continuous_snd
  · exact continuous_exp.comp (continuous_snd.comp continuous_snd)

theorem reportedDomain_open : IsOpen reportedDomain :=
  (isOpen_lt continuous_const (pr 0).continuous).inter
    ((isOpen_lt continuous_const (pr 1).continuous).inter (isOpen_lt continuous_const (pr 2).continuous))

@[expose] def reportedInterior (p : Parameter) (hp : p ∈ reportedDomain) : InteriorPoint Parameter :=
  ⟨reportedDomain,reportedDomain_open,p,hp⟩

@[expose] noncomputable def reportedLaw (p : Parameter) : Measure ℝ := law (toChart p)
@[expose] noncomputable def reportedLogDensity (y : ℝ) (p : Parameter) := logDensity y (toChart p)

theorem toChart_mem {p : Parameter} (hp : p ∈ reportedDomain) : toChart p ∈ domain :=
  ⟨hp.1,hp.2.1,mem_univ _⟩

theorem reportedLaw_probability {p : Parameter} (hp : p ∈ reportedDomain) :
    IsProbabilityMeasure (reportedLaw p) := law_probability (toChart_mem hp)

@[expose] noncomputable def sigmoid (u : ℝ) := exp u/(1+exp u)

theorem sigmoid_bounds (u : ℝ) : 0 < sigmoid u ∧ sigmoid u < 1 := by
  unfold sigmoid
  refine ⟨div_pos (exp_pos _) (by positivity),?_⟩
  exact (div_lt_one (by positivity)).mpr (by linarith)

theorem sigmoid_deriv (u : ℝ) :
    HasDerivAt sigmoid (sigmoid u*(1-sigmoid u)) u := by
  have h := (hasDerivAt_exp u).div ((hasDerivAt_exp u).const_add 1) (by positivity)
  unfold sigmoid
  convert h using 1
  field_simp

theorem softplus_deriv (u : ℝ) : HasDerivAt UnivariateML.BurrHeld.softplus (sigmoid u) u := by
  exact ((hasDerivAt_exp u).const_add 1).log (by positivity)

@[expose] noncomputable def displacement (y : ℝ) (p : Parameter) := y-log (p 2)
@[expose] noncomputable def lin (y : ℝ) (p : Parameter) := p 1*displacement y p
@[expose] noncomputable def slope (y : ℝ) (p : Parameter) := 1-(p 0+1)*sigmoid (lin y p)

@[expose] noncomputable def score (y : ℝ) (p : Parameter) : Parameter :=
  WithLp.toLp 2 ![(p 0)⁻¹-UnivariateML.BurrHeld.softplus (lin y p),
    (p 1)⁻¹+displacement y p*slope y p,
    -(p 1)/(p 2)*slope y p]

@[expose] noncomputable def hessianMatrix (y : ℝ) (p : Parameter) : Matrix (Fin 3) (Fin 3) ℝ :=
  let d := displacement y p
  let F := sigmoid (lin y p)
  let R := F*(1-F)
  let D := slope y p
  !![-(p 0)⁻¹^2, -d*F, p 1/(p 2)*F;
     -d*F, -(p 1)⁻¹^2-(p 0+1)*d^2*R, -D/(p 2)+(p 0+1)*p 1*d/(p 2)*R;
     p 1/(p 2)*F, -D/(p 2)+(p 0+1)*p 1*d/(p 2)*R,
     p 1/(p 2)^2*D-(p 0+1)*(p 1)^2/(p 2)^2*R]

@[expose] noncomputable def hessian (y : ℝ) (p : Parameter) : Parameter →L[ℝ] Parameter :=
  op (hessianMatrix y p)

private theorem op_apply (A : Matrix (Fin 3) (Fin 3) ℝ) (v : Parameter) (i : Fin 3) :
    (op A v) i = A i 0*v 0+A i 1*v 1+A i 2*v 2 := by
  rw [show (op A v) i = (A *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) i]
  simp [Matrix.mulVec,dotProduct,Fin.sum_univ_three,add_assoc]

private theorem lin_deriv {p : Parameter} (hp : p ∈ reportedDomain) (y : ℝ) :
    HasFDerivAt (lin y) (displacement y p • pr 1-(p 1/(p 2)) • pr 2) p := by
  have hs : 0 < p 2 := hp.2.2
  have hd := ((pr 2).hasFDerivAt (x := p)).log hs.ne' |>.const_sub y
  have h := ((pr 1).hasFDerivAt (x := p)).mul hd
  unfold lin displacement
  refine h.congr_fderiv ?_
  ext v
  simp [smul_apply]
  ring

theorem hasFDerivAt_logDensity {p : Parameter} (hp : p ∈ reportedDomain) (y : ℝ) :
    HasFDerivAt (reportedLogDensity y) (innerSL ℝ (score y p)) p := by
  have hk : 0 < p 0 := hp.1
  have hc : 0 < p 1 := hp.2.1
  have h₀ := ((pr 0).hasFDerivAt (x := p))
  have h₁ := ((pr 1).hasFDerivAt (x := p))
  have hz := lin_deriv hp y
  have hsp := (softplus_deriv (lin y p)).comp_hasFDerivAt p hz
  have h := (((h₀.log hk.ne').add (h₁.log hc.ne')).add hz).sub ((h₀.add_const 1).mul hsp)
  change HasFDerivAt (fun q : Parameter ↦ log (q 0)+log (q 1)+lin y q -
    (q 0+1)*UnivariateML.BurrHeld.softplus (lin y q)) _ p
  refine h.congr_fderiv ?_
  ext v
  simp [score,slope,PiLp.inner_apply,Fin.sum_univ_three,smul_apply]
  ring

theorem hasFDerivAt_score {p : Parameter} (hp : p ∈ reportedDomain) (y : ℝ) :
    HasFDerivAt (score y) (hessian y p) p := by
  have hk : 0 < p 0 := hp.1
  have hc : 0 < p 1 := hp.2.1
  have hs : 0 < p 2 := hp.2.2
  have h₀ := ((pr 0).hasFDerivAt (x := p))
  have h₁ := ((pr 1).hasFDerivAt (x := p))
  have h₂ := ((pr 2).hasFDerivAt (x := p))
  have hz := lin_deriv hp y
  have hsp := (softplus_deriv (lin y p)).comp_hasFDerivAt p hz
  have hsig := (sigmoid_deriv (lin y p)).comp_hasFDerivAt p hz
  have hD := ((h₀.add_const 1).mul hsig).const_sub 1
  have hd := (h₂.log hs.ne').const_sub y
  have hi₀ := (hasDerivAt_inv hk.ne').comp_hasFDerivAt p h₀
  have hi₁ := (hasDerivAt_inv hc.ne').comp_hasFDerivAt p h₁
  have hi₂ := (hasDerivAt_inv hs.ne').comp_hasFDerivAt p h₂
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := hi₀.sub hsp
    change HasFDerivAt (fun q : Parameter ↦ (q 0)⁻¹-UnivariateML.BurrHeld.softplus (lin y q)) _ p
    refine h.congr_fderiv ?_
    ext v
    change _ = (hessian y p v) 0
    simp [hessian,op_apply,hessianMatrix,smul_apply]
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := hi₁.add (hd.mul hD)
    change HasFDerivAt (fun q : Parameter ↦ (q 1)⁻¹+displacement y q*slope y q) _ p
    refine h.congr_fderiv ?_
    ext v
    change _ = (hessian y p v) 1
    simp [hessian,op_apply,hessianMatrix,smul_apply,slope,displacement]
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    have h := ((h₁.neg.mul hi₂).mul hD)
    change HasFDerivAt (fun q : Parameter ↦ -(q 1)*(q 2)⁻¹*slope y q) _ p
    refine h.congr_fderiv ?_
    ext v
    change _ = (hessian y p v) 2
    simp [hessian,op_apply,hessianMatrix,smul_apply,slope,displacement]
    field_simp
    ring

/-- Polynomially weighted two-sided exponential envelopes. -/
theorem integrable_abs_pow_exp (k : ℕ) {a : ℝ} (ha : 0 < a) :
    Integrable (fun y : ℝ ↦ |y|^k*exp (-a* |y|)) := by
  have hp : IntegrableOn (fun y : ℝ ↦ y^k*exp (-a*y)) (Ioi 0) := by
    simpa only [rpow_natCast,rpow_one,neg_mul] using
      (integrableOn_rpow_mul_exp_neg_mul_rpow (p := 1) (s := (k:ℝ)) (b := a)
        (by linarith [Nat.cast_nonneg (α := ℝ) k]) one_pos ha)
  let F := fun y : ℝ ↦ |y|^k*exp (-a* |y|)
  have hplus : IntegrableOn F (Ioi 0) :=
    hp.congr_fun (fun y hy ↦ by simp [F,abs_of_pos (show 0 < y from hy)]) measurableSet_Ioi
  have hminus : IntegrableOn F (Iic 0) := by
    have h : IntegrableOn (fun y ↦ F (-y)) (Iic 0) :=
      IntegrableOn.comp_neg_Iic (by
        simp only [neg_zero]
        exact Iff.mpr integrableOn_Ici_iff_integrableOn_Ioi hplus)
    exact h.congr_fun (fun y _ ↦ by simp [F]) measurableSet_Iic
  rw [← integrableOn_univ,← Iic_union_Ioi (a := (0:ℝ))]
  exact hminus.union hplus

theorem integrable_tail_two {a : ℝ} (ha : 0 < a) :
    Integrable (fun y : ℝ ↦ (1+|y|)^2*exp (-a* |y|)) := by
  have h₀ := integrable_abs_pow_exp 0 ha
  have h₁ := (integrable_abs_pow_exp 1 ha).const_mul 2
  have h₂ := integrable_abs_pow_exp 2 ha
  convert (h₀.add h₁).add h₂ using 1
  funext y
  simp only [Pi.add_apply,pow_zero,pow_one,one_mul]
  ring

@[expose] def box (R : ℝ) : Set Parameter :=
  {q | ∀ i, R⁻¹ ≤ q i ∧ q i ≤ R}

theorem box_domain {R : ℝ} (hR : 1 ≤ R) : box R ⊆ reportedDomain := by
  intro q hq
  have h : 0 < R⁻¹ := inv_pos.mpr (by linarith)
  exact ⟨h.trans_le (hq 0).1,h.trans_le (hq 1).1,h.trans_le (hq 2).1⟩

theorem exists_box_ball {p : Parameter} (hp : p ∈ reportedDomain) :
    ∃ R r : ℝ, 1 ≤ R ∧ 0 < r ∧ Metric.closedBall p r ⊆ box R := by
  let a := min (p 0/2) (min (p 1/2) (p 2/2))
  have ha : 0 < a := lt_min (half_pos hp.1) (lt_min (half_pos hp.2.1) (half_pos hp.2.2))
  let R := max 1 (max a⁻¹ (max (p 0+a) (max (p 1+a) (p 2+a))))
  have hR : 1 ≤ R := le_max_left _ _
  refine ⟨R,a,hR,ha,?_⟩
  intro q hq i
  have hdist := (PiLp.norm_apply_le (q-p) i).trans (Metric.mem_closedBall.mp hq)
  change |q i-p i| ≤ a at hdist
  have hhalf (i : Fin 3) : a ≤ p i/2 := by
    fin_cases i
    · exact min_le_left _ _
    · exact (min_le_right _ _).trans (min_le_left _ _)
    · exact (min_le_right _ _).trans (min_le_right _ _)
  have hlow : a ≤ q i := by
    linarith [(abs_le.mp hdist).1,hhalf i]
  have hR' : a⁻¹ ≤ R := (le_max_left _ _).trans (le_max_right _ _)
  have ha' : R⁻¹ ≤ a := by
    have h := (inv_le_inv₀ (show 0 < R from by linarith) (inv_pos.mpr ha)).mpr hR'
    simpa using h
  refine ⟨ha'.trans hlow,?_⟩
  have hupper : q i ≤ p i+a := by linarith [(abs_le.mp hdist).2]
  apply hupper.trans
  fin_cases i
  · exact (le_max_left _ _).trans ((le_max_right _ _).trans (le_max_right _ _))
  · exact (le_max_left _ _).trans ((le_max_right _ _).trans ((le_max_right _ _).trans (le_max_right _ _)))
  · exact (le_max_right _ _).trans ((le_max_right _ _).trans ((le_max_right _ _).trans (le_max_right _ _)))

private theorem inv_le_R {R t : ℝ} (hR : 1 ≤ R) (ht : R⁻¹ ≤ t) :
    t⁻¹ ≤ R := by
  have hp : 0 < R := by linarith
  have h := (inv_le_inv₀ (inv_pos.mpr hp |>.trans_le ht) (inv_pos.mpr hp)).mpr ht
  simpa using h

private theorem log_abs_le_R {R t : ℝ} (hR : 1 ≤ R)
    (ht : R⁻¹ ≤ t) (ht' : t ≤ R) : |log t| ≤ R := by
  have hp : 0 < R := by linarith
  have htpos := (inv_pos.mpr hp).trans_le ht
  have h₁ := log_le_sub_one_of_pos htpos
  have h₂ := log_le_sub_one_of_pos (inv_pos.mpr htpos)
  rw [log_inv] at h₂
  have h₃ := inv_le_R hR ht
  rw [abs_le]
  constructor <;> linarith

private theorem score_entry_bound {R : ℝ} (hR : 1 ≤ R) {q : Parameter} (hq : q ∈ box R)
    (y : ℝ) (i : Fin 3) :
    |score y q i| ≤ 6*R^3*(1+|y|) := by
  have hp := box_domain hR hq
  have hk : 0 < q 0 := hp.1
  have hc : 0 < q 1 := hp.2.1
  have hs : 0 < q 2 := hp.2.2
  let W := 1+|y|
  have hW : 1 ≤ W := by unfold W; linarith [abs_nonneg y]
  have hd : |displacement y q| ≤ R*W := by
    unfold displacement
    have h := abs_sub y (log (q 2))
    have hh := log_abs_le_R hR (hq 2).1 (hq 2).2
    nlinarith [mul_nonneg (sub_nonneg.mpr hR) (abs_nonneg y)]
  have hlin : |lin y q| ≤ R^2*W := by
    unfold lin
    rw [abs_mul,abs_of_pos hc]
    calc
      _ ≤ R*(R*W) := mul_le_mul (hq 1).2 hd (abs_nonneg _) (by linarith)
      _ = _ := by ring
  have hD : |slope y q| ≤ 3*R := by
    have hF := sigmoid_bounds (lin y q)
    unfold slope
    refine (abs_sub _ _).trans ?_
    rw [abs_one,abs_of_nonneg (mul_nonneg (by linarith) hF.1.le)]
    nlinarith [mul_le_mul_of_nonneg_left hF.2.le (show 0≤q 0+1 by linarith), (hq 0).2]
  have hInv₀ := inv_le_R hR (hq 0).1
  have hInv₁ := inv_le_R hR (hq 1).1
  have hInv₂ := inv_le_R hR (hq 2).1
  have hpR : 0 ≤ R := by linarith
  have hW' : 0 ≤ W := by linarith
  have hR2 : R ≤ R^3 := by
    have h := mul_nonneg hpR (show 0≤R^2-1 by nlinarith)
    nlinarith only [h]
  have hR3 : R^2 ≤ R^3 := by nlinarith [mul_nonneg (sq_nonneg R) (sub_nonneg.mpr hR)]
  have hgoal : R+1+R^2*W+3*R^2*W ≤ 6*R^3*W := by
    have h := mul_le_mul_of_nonneg_right hR3 hW'
    have hh := mul_le_mul_of_nonneg_left hW (show 0 ≤ R^3 by positivity)
    nlinarith only [h,hh,hR2,hR]
  fin_cases i
  · change |(q 0)⁻¹-UnivariateML.BurrHeld.softplus (lin y q)| ≤ _
    refine (abs_sub _ _).trans ?_
    rw [abs_of_pos (inv_pos.mpr hk),abs_of_nonneg (softplus_bound _).1]
    have hh := (softplus_bound (lin y q)).2
    have hlog : log 2 ≤ 1 := by linarith [log_le_sub_one_of_pos (by norm_num : (0:ℝ)<2)]
    change _ ≤ 6*R^3*W
    linarith only [hInv₀,hh,hlin,hlog,hgoal,show 0 ≤ 3*R^2*W by positivity]
  · change |(q 1)⁻¹+displacement y q*slope y q| ≤ _
    refine (abs_add_le _ _).trans ?_
    rw [abs_of_pos (inv_pos.mpr hc),abs_mul]
    have hh := mul_le_mul hd hD (abs_nonneg _) (by positivity : 0 ≤ R*W)
    change _ ≤ 6*R^3*W
    nlinarith only [hInv₁,hh,hgoal,show 0 ≤ R^2*W by positivity]
  · change |-(q 1)/(q 2)*slope y q| ≤ _
    rw [abs_mul,abs_div,abs_neg,abs_of_pos hc,abs_of_pos hs,div_eq_mul_inv]
    have h := mul_le_mul (hq 1).2 hInv₂ (inv_nonneg.mpr hs.le) hpR
    have hh := mul_le_mul h hD (abs_nonneg _) (mul_nonneg hpR hpR)
    change _ ≤ 6*R^3*W
    have hh' : R^3 ≤ R^3*W := by simpa using mul_le_mul_of_nonneg_left hW (show 0 ≤ R^3 by positivity)
    nlinarith only [hh,hh',show 0 ≤ R^3 by positivity]

theorem integrable_tail_pow (k : ℕ) {a : ℝ} (ha : 0 < a) :
    Integrable (fun y : ℝ ↦ (1+|y|)^k*exp (-a* |y|)) := by
  have h₀ := integrable_abs_pow_exp 0 ha
  have hk := integrable_abs_pow_exp k ha
  have h := (h₀.add hk).const_mul ((2:ℝ)^k)
  refine h.mono' (by apply Continuous.aestronglyMeasurable;fun_prop) (ae_of_all _ fun y ↦ ?_)
  rw [Real.norm_eq_abs,abs_of_nonneg (by positivity)]
  change _ ≤ 2^k*(|y|^0*exp (-a* |y|)+|y|^k*exp (-a* |y|))
  have hb : (1+|y|)^k ≤ 2^k*(1+|y|^k) := by
    by_cases hy : |y| ≤ 1
    · exact (pow_le_pow_left₀ (by positivity) (show 1+|y| ≤ 2 by linarith) k).trans
        (le_mul_of_one_le_right (by positivity) (by linarith [pow_nonneg (abs_nonneg y) k]))
    · calc
        _ ≤ (2* |y|)^k := pow_le_pow_left₀ (by positivity) (by linarith) _
        _ = 2^k* |y|^k := mul_pow _ _ _
        _ ≤ _ := mul_le_mul_of_nonneg_left (by linarith) (by positivity)
  have hh := mul_le_mul_of_nonneg_right hb (exp_pos (-a*|y|)).le
  simp only [pow_zero,one_mul]
  nlinarith only [hh]

private theorem hessian_entry_bound {R : ℝ} (hR : 1 ≤ R) {q : Parameter} (hq : q ∈ box R)
    (y : ℝ) (i j : Fin 3) :
    |hessianMatrix y q i j| ≤ 2*(3*R*(1+|y|))^5 := by
  have hp := box_domain hR hq
  have hk : 0 < q 0 := hp.1
  have hc : 0 < q 1 := hp.2.1
  have hs : 0 < q 2 := hp.2.2
  let B := 3*R*(1+|y|)
  have hR' : 0 < R := by linarith
  have hB : 1 ≤ B := by
    unfold B
    nlinarith [mul_nonneg hR'.le (abs_nonneg y)]
  have hRB : R ≤ B := by unfold B;nlinarith [mul_nonneg hR'.le (abs_nonneg y)]
  have hd : |displacement y q| ≤ B := by
    unfold displacement B
    have h := abs_sub y (log (q 2))
    have hh := log_abs_le_R hR (hq 2).1 (hq 2).2
    nlinarith [mul_nonneg (sub_nonneg.mpr hR) (abs_nonneg y)]
  have hF := sigmoid_bounds (lin y q)
  have hRsig : |sigmoid (lin y q)*(1-sigmoid (lin y q))| ≤ 1 := by
    rw [abs_of_nonneg (mul_nonneg hF.1.le (sub_nonneg.mpr hF.2.le))]
    nlinarith [sq_nonneg (sigmoid (lin y q))]
  have hF' : |sigmoid (lin y q)| ≤ 1 := by rw [abs_of_pos hF.1];exact hF.2.le
  have hD : |slope y q| ≤ B := by
    unfold slope
    refine (abs_sub _ _).trans ?_
    rw [abs_one,abs_of_nonneg (mul_nonneg (by linarith) hF.1.le)]
    have hm := mul_le_mul_of_nonneg_left hF.2.le (show 0≤q 0+1 by linarith)
    unfold B
    nlinarith [hm,(hq 0).2,mul_nonneg hR'.le (abs_nonneg y)]
  have hInv (i : Fin 3) : |(q i)⁻¹| ≤ B := by
    have hqpos : 0 < q i := (inv_pos.mpr hR').trans_le (hq i).1
    rw [abs_of_pos (inv_pos.mpr hqpos)]
    exact (inv_le_R hR (hq i).1).trans hRB
  have hqB (i : Fin 3) : |q i| ≤ B := by
    have hqpos : 0 < q i := (inv_pos.mpr hR').trans_le (hq i).1
    rw [abs_of_pos hqpos]
    exact (hq i).2.trans hRB
  have hkB : |q 0+1| ≤ B := by
    rw [abs_of_nonneg (by linarith)]
    unfold B
    nlinarith [(hq 0).2,mul_nonneg hR'.le (abs_nonneg y)]
  have hF_B : |sigmoid (lin y q)| ≤ B := hF'.trans hB
  have hR_B : |sigmoid (lin y q)*(1-sigmoid (lin y q))| ≤ B := hRsig.trans hB
  have hB2 : B^2 ≤ B^5 := pow_le_pow_right₀ hB (by norm_num)
  have hB3 : B^3 ≤ B^5 := pow_le_pow_right₀ hB (by norm_num)
  have hB4 : B^4 ≤ B^5 := pow_le_pow_right₀ hB (by norm_num)
  have hkk : |-(q 0)⁻¹^2| ≤ B^5 := by
    rw [abs_neg,abs_pow]
    exact (pow_le_pow_left₀ (abs_nonneg _) (hInv 0) _).trans hB2
  have hkc : |-displacement y q*sigmoid (lin y q)| ≤ B^5 := by
    rw [abs_mul,abs_neg]
    exact (mul_le_mul hd hF_B (abs_nonneg _) (by linarith)).trans (by simpa [pow_two] using hB2)
  have hks : |q 1/(q 2)*sigmoid (lin y q)| ≤ B^5 := by
    rw [div_eq_mul_inv,abs_mul,abs_mul]
    calc
      _ ≤ B*B*B := by gcongr <;> first | exact hqB 1 | exact hInv 2 | exact hF_B
      _ ≤ _ := by simpa [pow_succ,pow_two] using hB3
  have hcc : |-(q 1)⁻¹^2-(q 0+1)*(displacement y q)^2*
      (sigmoid (lin y q)*(1-sigmoid (lin y q)))| ≤ 2*B^5 := by
    refine (abs_sub _ _).trans ?_
    rw [abs_neg,abs_pow,abs_mul,abs_mul,abs_pow]
    have h₁ := pow_le_pow_left₀ (abs_nonneg _) (hInv 1) 2
    have h₂ : |q 0+1| * |displacement y q|^2* |sigmoid (lin y q)*(1-sigmoid (lin y q))| ≤ B^4 := by
      calc
        _ ≤ B*B^2*B := by gcongr <;> first | exact hInv 2 | exact hqB 1 | exact hd | exact hkB | exact hRsig | assumption
        _ = _ := by ring
    linarith
  have hcs : |-slope y q/(q 2)+(q 0+1)*q 1*displacement y q/(q 2)*
      (sigmoid (lin y q)*(1-sigmoid (lin y q)))| ≤ 2*B^5 := by
    refine (abs_add_le _ _).trans ?_
    rw [div_eq_mul_inv,abs_mul,abs_neg,div_eq_mul_inv,abs_mul,abs_mul,abs_mul,abs_mul]
    have h₁ : |slope y q| * |(q 2)⁻¹| ≤ B^2 := by rw [pow_two];gcongr <;> exact hInv 2
    have h₂ : |q 0+1| * |q 1| * |displacement y q| * |(q 2)⁻¹| * 
        |sigmoid (lin y q)*(1-sigmoid (lin y q))| ≤ B^5 := by
      calc
        _ ≤ B*B*B*B*B := by gcongr <;> first | exact hInv 2 | exact hqB 1 | exact hd | exact hkB | exact hRsig | assumption
        _ = _ := by ring
    linarith
  have hss : |q 1/(q 2)^2*slope y q-(q 0+1)*(q 1)^2/(q 2)^2*
      (sigmoid (lin y q)*(1-sigmoid (lin y q)))| ≤ 2*B^5 := by
    -- The curvature term has six bounded factors; exploit the sigmoid
    -- derivative bound by one for the final factor.
    refine (abs_sub _ _).trans ?_
    simp only [div_eq_mul_inv,abs_mul,abs_pow,← inv_pow]
    have h₁ : |q 1| * |(q 2)⁻¹|^2* |slope y q| ≤ B^4 := by
      calc
        _ ≤ B*B^2*B := by gcongr <;> first | exact hInv 2 | exact hqB 1 | exact hd | exact hkB | exact hRsig | assumption
        _ = _ := by ring
    have h₂ : |q 0+1| * |q 1|^2* |(q 2)⁻¹|^2*
        |sigmoid (lin y q)*(1-sigmoid (lin y q))| ≤ B^5 := by
      calc
        _ ≤ B*B^2*B^2*1 := by gcongr <;> first | exact hInv 2 | exact hqB 1 | exact hd | exact hkB | exact hRsig | assumption
        _ = _ := by ring
    simp only [abs_mul] at h₂
    linarith only [h₁,h₂,hB4]
  have hpos : 0 ≤ B^5 := by positivity
  fin_cases i <;> fin_cases j
  · exact hkk.trans (by linarith)
  · exact hkc.trans (by linarith)
  · exact hks.trans (by linarith)
  · exact hkc.trans (by linarith)
  · exact hcc
  · exact hcs
  · exact hks.trans (by linarith)
  · exact hcs
  · exact hss

theorem score_bound {R : ℝ} (hR : 1 ≤ R) {q : Parameter} (hq : q ∈ box R) (y : ℝ) :
    ‖score y q‖ ≤ 18*R^3*(1+|y|) := by
  let B := 6*R^3*(1+|y|)
  have hB : 0 ≤ B := by unfold B;positivity
  have h (i : Fin 3) : ‖score y q i‖^2 ≤ B^2 :=
    pow_le_pow_left₀ (norm_nonneg _) (by rw [Real.norm_eq_abs];exact score_entry_bound hR hq y i) _
  have he : 18*R^3*(1+|y|) = 3*B := by unfold B;ring
  rw [he]
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_three]
  nlinarith [h 0,h 1,h 2,sq_nonneg B]

theorem hessian_bound {R : ℝ} (hR : 1 ≤ R) {q : Parameter} (hq : q ∈ box R) (y : ℝ) :
    ‖hessian y q‖ ≤ 18*(3*R*(1+|y|))^5 := by
  let B := 2*(3*R*(1+|y|))^5
  have hB : 0 ≤ B := by unfold B;positivity
  have he : 18*(3*R*(1+|y|))^5 = 9*B := by unfold B;ring
  rw [he]
  apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
  intro v
  have hrow (i : Fin 3) : ‖hessian y q v i‖ ≤ 3*B*‖v‖ := by
    rw [hessian,op_apply]
    refine (norm_add_le _ _).trans ?_
    have h₀ := norm_add_le (hessianMatrix y q i 0*v 0) (hessianMatrix y q i 1*v 1)
    have h (j : Fin 3) : ‖hessianMatrix y q i j*v j‖ ≤ B*‖v‖ := by
      rw [norm_mul]
      exact mul_le_mul (by rw [Real.norm_eq_abs];exact hessian_entry_bound hR hq y i j)
        (PiLp.norm_apply_le v j) (norm_nonneg _) hB
    linarith only [h₀,h 0,h 1,h 2]
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_three]
  have hh (i : Fin 3) : ‖hessian y q v i‖^2 ≤ (3*B*‖v‖)^2 :=
    pow_le_pow_left₀ (norm_nonneg _) (hrow i) _
  nlinarith [hh 0,hh 1,hh 2,sq_nonneg (B*‖v‖)]

/-- A single two-sided exponential bound for all densities on a
positive bounded parameter box. -/
theorem density_bound {R : ℝ} (hR : 1 ≤ R) {q : Parameter} (hq : q ∈ box R) (y : ℝ) :
    exp (reportedLogDensity y q) ≤ R^2*exp 1*exp (-(R⁻¹)^2*|y|) := by
  have hp := box_domain hR hq
  have hR' : 0 < R := by linarith
  have hk : 0 < q 0 := hp.1
  have hc : 0 < q 1 := hp.2.1
  have hInv : 0 < R⁻¹ := inv_pos.mpr hR'
  have hInv1 : R⁻¹ ≤ 1 := by exact inv_le_one_of_one_le₀ hR
  have hmin : (R⁻¹)^2 ≤ min (q 1) (q 0*q 1) := by
    apply le_min
    · have h := mul_le_mul_of_nonneg_left hInv1 hInv.le
      nlinarith only [h,(hq 1).1]
    · simpa [pow_two] using mul_le_mul (hq 0).1 (hq 1).1 hInv.le hk.le
  have hdis := abs_add_le (y-log (q 2)) (log (q 2))
  have hdis' : |y| ≤ |y-log (q 2)|+R := by
    have h := log_abs_le_R hR (hq 2).1 (hq 2).2
    rw [sub_add_cancel] at hdis
    linarith
  have hmul := mul_le_mul_of_nonneg_right hmin (abs_nonneg (y-log (q 2)))
  have hmul' := mul_le_mul_of_nonneg_left hdis' (sq_nonneg R⁻¹)
  have he : (R⁻¹)^2*R = R⁻¹ := by field_simp
  have hpen := logDensity_penalty y (toChart_mem hp)
  change reportedLogDensity y q ≤ log (q 0*q 1) -
    min (q 1) (q 0*q 1)*|y-log (q 2)| at hpen
  have hlog := log_le_log (mul_pos hk hc) (show q 0*q 1 ≤ R^2 by
    simpa [pow_two] using mul_le_mul (hq 0).2 (hq 1).2 hc.le hR'.le)
  have hmain : reportedLogDensity y q ≤ log (R^2)+1-(R⁻¹)^2*|y| := by
    rw [mul_add,he] at hmul'
    linarith
  apply (exp_le_exp.mpr hmain).trans_eq
  rw [exp_sub,exp_add,exp_log (sq_pos_of_pos hR')]
  rw [show -(R⁻¹)^2*|y| = -((R⁻¹)^2*|y|) by ring,exp_neg]
  ring

theorem measurable_reportedLogDensity (q : Parameter) :
    Measurable (fun y ↦ reportedLogDensity y q) := measurable_logDensity _

theorem weight_integrable {p : Parameter} (hp : p ∈ reportedDomain) (k : ℕ) :
    Integrable (fun y : ℝ ↦ (1+|y|)^k) (reportedLaw p) := by
  obtain ⟨R,r,hR,hr,hbox⟩ := exists_box_ball hp
  have hb := hbox (Metric.mem_closedBall_self hr.le)
  have hR' : 0 < R := by linarith
  have hmeas := (measurable_reportedLogDensity p).exp.ennreal_ofReal
  change Integrable (fun y : ℝ ↦ (1+|y|)^k) (volume.withDensity (fun y ↦ ENNReal.ofReal (exp (reportedLogDensity y p))))
  rw [integrable_withDensity_iff_integrable_smul' hmeas
    (ae_of_all _ fun _ ↦ ENNReal.ofReal_lt_top)]
  refine ((integrable_tail_pow k (sq_pos_of_pos (inv_pos.mpr hR'))).const_mul (R^2*exp 1)).mono'
    (by apply Measurable.aestronglyMeasurable;fun_prop) ?_
  filter_upwards with y
  change ‖(ENNReal.ofReal (exp (reportedLogDensity y p))).toReal • (1+|y|)^k‖ ≤ _
  rw [ENNReal.toReal_ofReal (exp_pos _).le,smul_eq_mul,Real.norm_eq_abs,
    abs_of_nonneg (by positivity)]
  have hh := mul_le_mul_of_nonneg_right (density_bound hR hb y) (show 0 ≤ (1+|y|)^k by positivity)
  change _ ≤ R^2*exp 1*((1+|y|)^k*exp (-(R⁻¹)^2*|y|))
  nlinarith only [hh]

theorem score_measurable (q : Parameter) : Measurable (fun y ↦ score y q) := by
  apply (WithLp.measurable_toLp 2 (Fin 3 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · change Measurable (fun y ↦ (q 0)⁻¹-UnivariateML.BurrHeld.softplus (lin y q))
    unfold lin displacement UnivariateML.BurrHeld.softplus
    fun_prop
  · change Measurable (fun y ↦ (q 1)⁻¹+displacement y q*slope y q)
    unfold slope lin displacement sigmoid
    fun_prop
  · change Measurable (fun y ↦ -(q 1)/(q 2)*slope y q)
    unfold slope lin displacement sigmoid
    fun_prop

open scoped Matrix.Norms.Elementwise in
private theorem op_continuous : Continuous (op : Matrix (Fin 3) (Fin 3) ℝ → _) :=
  (op : Matrix (Fin 3) (Fin 3) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
    |>.continuous_of_finiteDimensional

theorem hessian_measurable (q : Parameter) : Measurable (fun y ↦ hessian y q) := by
  apply op_continuous.measurable.comp
  apply Measurable.of_eval
  intro i
  apply Measurable.of_eval
  intro j
  fin_cases i <;> fin_cases j <;>
    unfold hessianMatrix slope lin displacement sigmoid <;>
    simp only [Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two] <;> fun_prop

theorem hessian_continuousOn (y : ℝ) : ContinuousOn (hessian y) reportedDomain := by
  apply op_continuous.comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  apply continuousOn_pi.mpr
  intro j q hq
  have hk : 0 < q 0 := hq.1
  have hc : 0 < q 1 := hq.2.1
  have hs : 0 < q 2 := hq.2.2
  apply ContinuousAt.continuousWithinAt
  fin_cases i <;> fin_cases j <;>
    unfold hessianMatrix slope lin displacement sigmoid <;>
    simp only [Matrix.cons_val_zero,Matrix.cons_val_one,Matrix.cons_val_two] <;>
    fun_prop (disch := positivity)

private theorem localLikelihood_nonempty {p : Parameter} (hp : p ∈ reportedDomain) :
    Nonempty (LocalLikelihood (ν := reportedLaw p) (reportedInterior p hp) reportedLogDensity score hessian) := by
  let := reportedLaw_probability hp
  obtain ⟨R,r,hR,hr,hbox⟩ := exists_box_ball hp
  have hsub := hbox.trans (box_domain hR)
  refine ⟨⟨r,hr,hsub,fun y q hq ↦ hasFDerivAt_logDensity (hsub hq) y,
    fun y q hq ↦ hasFDerivAt_score (hsub hq) y,
    fun y ↦ (hessian_continuousOn y).mono hsub,
    fun q _ ↦ hessian_measurable q,
    fun y ↦ 18*(3*R*(1+|y|))^5,?_,fun y q hq ↦ hessian_bound hR (hbox hq) y⟩⟩
  convert (weight_integrable hp 5).const_mul (18*(3*R)^5) using 1
  funext y
  ring

noncomputable def localLikelihood {p : Parameter} (hp : p ∈ reportedDomain) :
    LocalLikelihood (ν := reportedLaw p) (reportedInterior p hp) reportedLogDensity score hessian :=
  Classical.choice (localLikelihood_nonempty hp)

end Asymptotics.Burr

end
