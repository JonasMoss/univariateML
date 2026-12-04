module

public import Asymptotics.Families.KumarLaw
public import Asymptotics.Families.TrGammaLocal
public import Asymptotics.Held.CoordinateGeneral
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace Matrix

namespace Asymptotics.Kumar

noncomputable section

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)

def r (a z : ℝ) : ℝ := exp z*exp (-(a*exp z))/base a z

def h (a z : ℝ) : ℝ := (exp z)^2*exp (-(a*exp z))/(base a z)^2

def score (z : ℝ) (p : Parameter) : Parameter :=
  WithLp.toLp 2 ![(p 0)⁻¹-exp z+(p 1-1)*r (p 0) z,
    (p 1)⁻¹+log (base (p 0) z)]

def hessianMatrix (z : ℝ) (p : Parameter) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![-(p 0)⁻¹^2-(p 1-1)*h (p 0) z,r (p 0) z;
     r (p 0) z,-(p 1)⁻¹^2]

def hessian (z : ℝ) (p : Parameter) : Parameter →L[ℝ] Parameter :=
  op (hessianMatrix z p)

theorem hasDerivAt_base (a z : ℝ) :
    HasDerivAt (fun a ↦ base a z) (exp z*exp (-(a*exp z))) a := by
  have hd := (((hasDerivAt_id a).mul_const (exp z)).neg.exp.const_sub 1)
  convert hd using 1 <;> simp [base,mul_comm]

theorem hasDerivAt_log_base {a : ℝ} (ha : 0 < a) (z : ℝ) :
    HasDerivAt (fun a ↦ log (base a z)) (r a z) a :=
  (hasDerivAt_base a z).log (base_pos ha z).ne'

theorem hasDerivAt_r {a : ℝ} (ha : 0 < a) (z : ℝ) :
    HasDerivAt (fun a ↦ r a z) (-h a z) a := by
  have hn := (((hasDerivAt_id a).mul_const (exp z)).neg.exp.const_mul (exp z))
  have hd := hn.div (hasDerivAt_base a z) (base_pos ha z).ne'
  refine hd.congr_deriv ?_
  change (exp z*(exp (-(a*exp z))* -(1*exp z))*base a z -
    exp z*exp (-(a*exp z))*(exp z*exp (-(a*exp z))))/(base a z)^2 = _
  unfold h base
  field_simp [(base_pos ha z).ne']
  ring

theorem hasFDerivAt_logDensity {p : Parameter} (hp : p ∈ domain) (z : ℝ) :
    HasFDerivAt (logDensity z) (innerSL ℝ (score z p)) p := by
  have ha := (pr 0).hasFDerivAt (x := p)
  have hb := (pr 1).hasFDerivAt (x := p)
  have hl := (hasDerivAt_log_base hp.1 z).comp_hasFDerivAt p ha
  have hd := ((((ha.log hp.1.ne').add (hb.log hp.2.ne')).sub
    (ha.const_mul (exp z))).add ((hb.sub_const 1).mul hl)).add_const z
  have he : (fun x : Parameter ↦ log (x 0)+log (x 1)-exp z*x 0+
      (x 1-1)*log (base (x 0) z)+z) = logDensity z := by
    funext x; unfold logDensity; ring
  rw [← he]
  refine hd.congr_fderiv ?_
  ext v
  simp [score,PiLp.inner_apply,Fin.sum_univ_two,sub_apply,smul_apply]
  ring

theorem hasFDerivAt_score {p : Parameter} (hp : p ∈ domain) (z : ℝ) :
    HasFDerivAt (score z) (hessian z p) p := by
  have ha := (pr 0).hasFDerivAt (x := p)
  have hb := (pr 1).hasFDerivAt (x := p)
  have hr := (hasDerivAt_r hp.1 z).comp_hasFDerivAt p ha
  have hl := (hasDerivAt_log_base hp.1 z).comp_hasFDerivAt p ha
  have hIa := (hasDerivAt_inv hp.1.ne').comp_hasFDerivAt p ha
  have hIb := (hasDerivAt_inv hp.2.ne').comp_hasFDerivAt p hb
  have hop (v : Parameter) (i : Fin 2) :
      (hessian z p v) i = (hessianMatrix z p *ᵥ v.ofLp) i :=
    congrFun (Matrix.ofLp_toEuclideanCLM _ _) _
  rw [← hasFDerivWithinAt_univ,hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    refine ((hIa.sub_const _).add ((hb.sub_const 1).mul hr)).congr_fderiv ?_
    ext v
    change _ = (hessian z p v) 0
    rw [hop]
    simp [hessianMatrix,Matrix.mulVec,dotProduct,Fin.sum_univ_two,sub_apply,smul_apply,inv_pow]
    ring
  · apply HasFDerivAt.hasFDerivWithinAt
    refine (hIb.add hl).congr_fderiv ?_
    ext v
    change _ = (hessian z p v) 1
    rw [hop]
    simp [hessianMatrix,Matrix.mulVec,dotProduct,Fin.sum_univ_two,sub_apply,smul_apply,inv_pow]
    ring

theorem base_ne_zero {a : ℝ} (ha : a ≠ 0) (z : ℝ) : base a z ≠ 0 := by
  unfold base
  intro he
  have hq := exp_injective ((sub_eq_zero.mp he).symm.trans exp_zero.symm)
  exact ha ((mul_eq_zero.mp (neg_eq_zero.mp hq)).resolve_right (exp_ne_zero _))

theorem continuous_score (p : Parameter) : Continuous (fun z ↦ score z p) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  by_cases ha : p 0 = 0
  · fin_cases i <;> simp [score,ha,r,base] <;> fun_prop
  · fin_cases i <;> simp only [r,base,Matrix.cons_val_zero,Matrix.cons_val_one] <;>
      fun_prop (disch := intro z; exact base_ne_zero ha z)

theorem continuous_hessian (p : Parameter) : Continuous (fun z ↦ hessian z p) := by
  have hOp : Continuous (op : Matrix (Fin 2) (Fin 2) ℝ → _) :=
    (op : Matrix (Fin 2) (Fin 2) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  apply hOp.comp
  apply continuous_pi
  intro i
  apply continuous_pi
  intro j
  by_cases ha : p 0 = 0
  · fin_cases i <;> fin_cases j <;> simp [hessianMatrix,ha,r,h,base] <;> fun_prop
  · fin_cases i <;> fin_cases j <;> unfold hessianMatrix r h base <;>
      fun_prop (disch := intro z; first | exact base_ne_zero ha z | exact pow_ne_zero _ (base_ne_zero ha z))

theorem continuousOn_hessian (z : ℝ) : ContinuousOn (hessian z) domain := by
  have hOp : Continuous (op : Matrix (Fin 2) (Fin 2) ℝ → _) :=
    (op : Matrix (Fin 2) (Fin 2) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  apply hOp.comp_continuousOn
  apply continuousOn_pi.mpr
  intro i
  apply continuousOn_pi.mpr
  intro j
  have hc (i : Fin 2) : Continuous (fun p : Parameter ↦ p i) := PiLp.continuous_apply 2 _ i
  have h0 := (hc 0).continuousOn (s := domain)
  have h1 := (hc 1).continuousOn (s := domain)
  have hI0 := h0.inv₀ (fun p hp ↦ hp.1.ne')
  have hI1 := h1.inv₀ (fun p hp ↦ hp.2.ne')
  have hbase : Continuous (fun p : Parameter ↦ base (p 0) z) := by unfold base; fun_prop
  have hnum : Continuous (fun p : Parameter ↦ exp (-(p 0*exp z))) := by fun_prop
  have hr : ContinuousOn (fun p : Parameter ↦ r (p 0) z) domain :=
    ((hnum.const_mul _).continuousOn.div hbase.continuousOn (fun p hp ↦ (base_pos hp.1 z).ne'))
  have hh : ContinuousOn (fun p : Parameter ↦ h (p 0) z) domain :=
    ((hnum.const_mul _).continuousOn.div (hbase.pow 2).continuousOn
      (fun p hp ↦ pow_ne_zero _ (base_pos hp.1 z).ne'))
  fin_cases i <;> fin_cases j
  · exact (hI0.pow 2).neg.sub ((h1.sub continuousOn_const).mul hh)
  · exact hr
  · exact hr
  · exact (hI1.pow 2).neg

theorem r_nonneg {a : ℝ} (ha : 0 < a) (z : ℝ) : 0 ≤ r a z := by
  unfold r
  exact div_nonneg (mul_pos (exp_pos _) (exp_pos _)).le (base_pos ha z).le

theorem r_le {a : ℝ} (ha : 0 < a) (z : ℝ) : r a z ≤ a⁻¹ := by
  have hb := base_pos ha z
  unfold r
  apply (div_le_iff₀ hb).mpr
  have h₁ := (base_comparison ha z).1
  have h₂ : (1+a*exp z)*exp (-(a*exp z)) ≤ 1 := by
    rw [exp_neg,← div_eq_mul_inv]
    apply (div_le_one₀ (exp_pos _)).mpr
    linarith [add_one_le_exp (a*exp z)]
  have h₃ : a*exp z*exp (-(a*exp z)) ≤ a*exp z/(1+a*exp z) := by
    apply (le_div_iff₀ (show 0 < 1+a*exp z by positivity)).mpr
    nlinarith only [mul_le_mul_of_nonneg_left h₂ (show 0 ≤ a*exp z by positivity)]
  change exp z*exp (-(a*exp z)) ≤ a⁻¹*base a z
  have h₄ := mul_le_mul_of_nonneg_left (h₃.trans h₁) (inv_pos.mpr ha).le
  rw [← mul_assoc,← mul_assoc,inv_mul_cancel₀ ha.ne',one_mul] at h₄
  exact h₄

theorem h_nonneg {a : ℝ} (ha : 0 < a) (z : ℝ) : 0 ≤ h a z := by
  unfold h
  positivity

theorem h_le {a : ℝ} (ha : 0 < a) (z : ℝ) : h a z ≤ 2*(a⁻¹)^2 := by
  let v := a*exp z
  have hv : 0 < v := mul_pos ha (exp_pos z)
  have hb := base_pos ha z
  have hl := (base_comparison ha z).1
  have hE := quadratic_le_exp_of_nonneg hv.le
  have h₂ : (1+v)^2*exp (-v) ≤ 2 := by
    rw [exp_neg,← div_eq_mul_inv]
    apply (div_le_iff₀ (exp_pos _)).mpr
    nlinarith
  have h₃ : (exp z)^2*exp (-v) ≤ 2*(a⁻¹)^2*(v/(1+v))^2 := by
    field_simp [ha.ne',show 1+v ≠ 0 by positivity]
    dsimp [v] at *
    nlinarith only [mul_le_mul_of_nonneg_left h₂ (show 0 ≤ (a*exp z)^2 by positivity)]
  unfold h
  apply (div_le_iff₀ (sq_pos_of_pos hb)).mpr
  exact h₃.trans (mul_le_mul_of_nonneg_left
    (pow_le_pow_left₀ (by positivity : 0 ≤ v/(1+v)) hl 2) (by positivity))

theorem score_independent {p : Parameter} (hp : p ∈ domain) (v : Parameter)
    (hc : ∃ c : ℝ, ∀ z, ⟪score z p,v⟫_ℝ = c) : v = 0 := by
  obtain ⟨c,hc⟩ := hc
  have he (z : ℝ) : ((p 0)⁻¹-exp z+(p 1-1)*r (p 0) z)*v 0+
      ((p 1)⁻¹+log (base (p 0) z))*v 1 = c := by
    simpa [score,PiLp.inner_apply,Fin.sum_univ_two,real_inner_comm,mul_comm] using hc z
  have hv0 : v 0 = 0 := by
    by_contra hn
    let B := |(p 0)⁻¹*v 0-c|+|p 1-1| *|(v 0)| *(p 0)⁻¹+
      |(p 1)⁻¹*v 1|+|v 1| *log (1+(p 0)⁻¹)
    have hvp : 0 < |v 0| := abs_pos.mpr hn
    let z := max 0 (B/|v 0|+1)
    have hz : 0 ≤ z := le_max_left _ _
    have hbig : B < |v 0| *exp z := by
      have hh := mul_le_mul_of_nonneg_left (add_one_le_exp z) hvp.le
      have hm := mul_le_mul_of_nonneg_left (le_max_right 0 (B/|v 0|+1)) hvp.le
      rw [mul_add,mul_div_cancel₀ _ hvp.ne'] at hm
      linarith
    have hlog := log_base_right hp.1 hz
    have hlog' : |log (base (p 0) z)| ≤ log (1+(p 0)⁻¹) := by
      rw [abs_of_nonpos hlog.2]
      linarith [hlog.1]
    have hr := r_le hp.1 z
    have hr0 := r_nonneg hp.1 z
    have hEq : v 0*exp z = ((p 0)⁻¹*v 0-c)+((p 1-1)*v 0)*r (p 0) z+
        ((p 1)⁻¹*v 1)+v 1*log (base (p 0) z) := by
      nlinarith only [he z]
    have h₁ := abs_add_le (((p 0)⁻¹*v 0-c)+((p 1-1)*v 0)*r (p 0) z+
        ((p 1)⁻¹*v 1)) (v 1*log (base (p 0) z))
    rw [← hEq,abs_mul,abs_of_pos (exp_pos _),abs_mul] at h₁
    have h₂ := abs_add_le (((p 0)⁻¹*v 0-c)+((p 1-1)*v 0)*r (p 0) z)
      ((p 1)⁻¹*v 1)
    have h₃ := abs_add_le ((p 0)⁻¹*v 0-c) (((p 1-1)*v 0)*r (p 0) z)
    rw [abs_mul,abs_mul,abs_of_nonneg hr0] at h₃
    dsimp [B] at hbig
    linarith [mul_le_mul_of_nonneg_left hr (mul_nonneg (abs_nonneg (p 1-1)) (abs_nonneg (v 0))),
      mul_le_mul_of_nonneg_left hlog' (abs_nonneg (v 1))]
  have hv1 : v 1 = 0 := by
    have h0 := he 0
    have h1 := he 1
    simp only [hv0,mul_zero,zero_add] at h0 h1
    have hl : log (base (p 0) 0) < log (base (p 0) 1) := by
      apply log_lt_log (base_pos hp.1 0)
      unfold base
      have h := exp_lt_exp.mpr (neg_lt_neg
        (mul_lt_mul_of_pos_left (exp_lt_exp.mpr (show (0:ℝ)<1 by norm_num)) hp.1))
      linarith
    have hzero : (log (base (p 0) 0)-log (base (p 0) 1))*v 1 = 0 := by
      nlinarith only [h0,h1]
    exact (mul_eq_zero.mp hzero).resolve_left (sub_ne_zero.mpr hl.ne)
  ext i
  fin_cases i
  · exact hv0
  · exact hv1


def leftConstant (p : Parameter) : ℝ := log (p 0)+log (p 1)+(p 1-1)*log (p 0)

def leftError (p : Parameter) : ℝ := |p 1-1| * log (1+p 0)

def rightConstant (p : Parameter) : ℝ := log (p 0)+log (p 1)

def rightError (p : Parameter) : ℝ := |p 1-1| * log (1+(p 0)⁻¹)

theorem left_density_bounds {p : Parameter} (hp : p ∈ domain) {z : ℝ} (hz : z ≤ 0) :
    leftConstant p-leftError p-p 0+p 1*z ≤ logDensity z p ∧
      logDensity z p ≤ leftConstant p+leftError p+p 1*z := by
  have hb := log_base_left hp.1 hz
  have hab : |log (base (p 0) z)-(log (p 0)+z)| ≤ log (1+p 0) :=
    abs_le.mpr ⟨by linarith [hb.1],by linarith [hb.2]⟩
  have hmul := mul_le_mul_of_nonneg_left hab (abs_nonneg (p 1-1))
  have hs : |(p 1-1)*(log (base (p 0) z)-(log (p 0)+z))| ≤ leftError p := by
    rw [abs_mul]
    exact hmul
  obtain ⟨hlo,hhi⟩ := abs_le.mp hs
  have he := mul_le_mul_of_nonneg_left (exp_le_one_iff.mpr hz) hp.1.le
  unfold logDensity leftConstant
  constructor <;> nlinarith only [hlo,hhi,he,mul_pos hp.1 (exp_pos z)]

theorem right_density_bounds {p : Parameter} (hp : p ∈ domain) {z : ℝ} (hz : 0 ≤ z) :
    rightConstant p-rightError p-p 0*exp z+z ≤ logDensity z p ∧
      logDensity z p ≤ rightConstant p+rightError p-p 0*exp z+z := by
  have hb := log_base_right hp.1 hz
  have hab : |log (base (p 0) z)| ≤ log (1+(p 0)⁻¹) := by
    rw [abs_of_nonpos hb.2]
    linarith [hb.1]
  have hs : |(p 1-1)*log (base (p 0) z)| ≤ rightError p := by
    rw [abs_mul]
    exact mul_le_mul_of_nonneg_left hab (abs_nonneg (p 1-1))
  obtain ⟨hlo,hhi⟩ := abs_le.mp hs
  unfold logDensity rightConstant
  constructor <;> nlinarith only [hlo,hhi]

theorem continuousOn_leftUpper : ContinuousOn (fun p : Parameter ↦ leftConstant p+leftError p) domain := by
  have hc (i : Fin 2) : ContinuousOn (fun p : Parameter ↦ p i) domain :=
    (PiLp.continuous_apply 2 _ i).continuousOn
  have h0 := (hc 0).log (fun p hp ↦ hp.1.ne')
  have h1 := (hc 1).log (fun p hp ↦ hp.2.ne')
  have hb := (hc 1).sub (continuousOn_const (c := (1:ℝ)))
  have hl := ((continuousOn_const (c := (1:ℝ))).add (hc 0)).log
    (fun p hp ↦ (show 0 < 1+p 0 by linarith [hp.1]).ne')
  exact ((h0.add h1).add (hb.mul h0)).add (hb.abs.mul hl)

theorem continuousOn_rightUpper : ContinuousOn (fun p : Parameter ↦ rightConstant p+rightError p) domain := by
  have hc (i : Fin 2) : ContinuousOn (fun p : Parameter ↦ p i) domain :=
    (PiLp.continuous_apply 2 _ i).continuousOn
  have h0 := (hc 0).log (fun p hp ↦ hp.1.ne')
  have h1 := (hc 1).log (fun p hp ↦ hp.2.ne')
  have hb := (hc 1).sub (continuousOn_const (c := (1:ℝ)))
  have hl := ((continuousOn_const (c := (1:ℝ))).add
      ((hc 0).inv₀ (fun p hp ↦ hp.1.ne'))).log
    (fun p hp ↦ (show 0 < 1+(p 0)⁻¹ by linarith [inv_pos.mpr hp.1]).ne')
  exact (h0.add h1).add (hb.abs.mul hl)

theorem reference_ratio_bound {S : Set Parameter} (hS : IsCompact S) (hne : S.Nonempty)
    (hSD : S ⊆ domain) :
    ∃ r ∈ domain, ∃ C > 0, ∀ z q, q ∈ S →
      LocalDensity.ratio logDensity r q z ≤ C := by
  have hc (i : Fin 2) : Continuous (fun p : Parameter ↦ p i) := PiLp.continuous_apply 2 _ i
  obtain ⟨a,ha,ha'⟩ := hS.exists_isMinOn hne (hc 0).continuousOn
  obtain ⟨b,hb,hb'⟩ := hS.exists_isMinOn hne (hc 1).continuousOn
  let w := param (a 0/2) (b 1/2)
  have hw : w ∈ domain := param_mem (half_pos (hSD ha).1) (half_pos (hSD hb).2)
  obtain ⟨A,hA⟩ := hS.bddAbove_image (continuousOn_leftUpper.mono hSD)
  obtain ⟨B,hB⟩ := hS.bddAbove_image (continuousOn_rightUpper.mono hSD)
  let C := max (A-leftConstant w+leftError w+w 0) (B-rightConstant w+rightError w)
  refine ⟨w,hw,exp C,exp_pos _,?_⟩
  intro z q hq
  unfold LocalDensity.ratio
  apply exp_le_exp.mpr
  have hqa : w 0 ≤ q 0 := (half_lt_self (hSD ha).1).le.trans (ha' hq)
  have hqb : w 1 ≤ q 1 := (half_lt_self (hSD hb).2).le.trans (hb' hq)
  by_cases hz : z ≤ 0
  · have h₁ := (left_density_bounds (hSD hq) hz).2
    have h₂ := (left_density_bounds hw hz).1
    have h₃ : leftConstant q+leftError q ≤ A := hA (mem_image_of_mem _ hq)
    dsimp [C]
    linarith [mul_le_mul_of_nonpos_right hqb hz,
      le_max_left (A-leftConstant w+leftError w+w 0) (B-rightConstant w+rightError w)]
  · have hz' := le_of_not_ge hz
    have h₁ := (right_density_bounds (hSD hq) hz').2
    have h₂ := (right_density_bounds hw hz').1
    have h₃ : rightConstant q+rightError q ≤ B := hB (mem_image_of_mem _ hq)
    dsimp [C]
    linarith [mul_le_mul_of_nonneg_right hqa (exp_pos z).le,
      le_max_right (A-leftConstant w+leftError w+w 0) (B-rightConstant w+rightError w)]


open TrGamma (growthProfile)

theorem growth_integrable {p : Parameter} (hp : p ∈ domain) :
    Integrable (growthProfile 1) (law p) := by
  let := law_isProbabilityMeasure hp
  have he : Integrable exp (law p) := by
    simpa using integrable_exp hp (t := 1) (by linarith [hp.2])
  have heq : growthProfile 1 = fun z ↦ 1+|z|+exp z := by funext z; simp [growthProfile]
  rw [heq]
  exact ((integrable_const (1:ℝ)).add (integrable_obs hp).abs).add he

theorem growth_sq_integrable {p : Parameter} (hp : p ∈ domain) :
    Integrable (fun z ↦ (growthProfile 1 z)^2) (law p) := by
  let := law_isProbabilityMeasure hp
  have hz : MemLp (fun z : ℝ ↦ z) 2 (law p) := by
    simpa using memLp_of_mem_interior_integrableExpSet (expSet_interior hp) (2:NNReal)
  have he : MemLp exp 2 (law p) := by
    apply (memLp_two_iff_integrable_sq continuous_exp.measurable.aestronglyMeasurable).mpr
    simp_rw [← exp_nat_mul]
    simpa using integrable_exp hp (t := 2) (by linarith [hp.2])
  have h : MemLp (growthProfile 1) 2 (law p) := by
    have heq : growthProfile 1 = fun z ↦ 1+|z|+exp z := by funext z; simp [growthProfile]
    rw [heq]
    exact ((memLp_const (1:ℝ)).add hz.abs).add he
  exact h.integrable_sq

theorem norm_score_le_entry {z : ℝ} {q : Parameter} {B : ℝ} (hB : 0 ≤ B)
    (h : ∀ i, ‖score z q i‖ ≤ B) : ‖score z q‖ ≤ 2*B := by
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_two]
  have hh (i : Fin 2) := pow_le_pow_left₀ (norm_nonneg _) (h i) 2
  nlinarith only [hh 0,hh 1,sq_nonneg B]

theorem norm_hessian_le_entry {z : ℝ} {q : Parameter} {B : ℝ} (hB : 0 ≤ B)
    (h : ∀ i j, ‖hessianMatrix z q i j‖ ≤ B) : ‖hessian z q‖ ≤ 4*B := by
  apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
  intro v
  have hrow (i : Fin 2) : ‖hessian z q v i‖ ≤ 2*B*‖v‖ := by
    rw [show (hessian z q v) i = (hessianMatrix z q *ᵥ v.ofLp) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    rw [Matrix.mulVec,dotProduct,Fin.sum_univ_two]
    have hh (j : Fin 2) : ‖hessianMatrix z q i j*v j‖ ≤ B*‖v‖ := by
      rw [norm_mul]
      exact mul_le_mul (h i j) (PiLp.norm_apply_le v j) (norm_nonneg _) hB
    exact (norm_add_le _ _).trans (by linarith [hh 0,hh 1])
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_two]
  have hh (i : Fin 2) : ‖hessian z q v i‖^2 ≤ (2*B*‖v‖)^2 :=
    pow_le_pow_left₀ (norm_nonneg _) (hrow i) 2
  nlinarith only [hh 0,hh 1,sq_nonneg (B*‖v‖)]

theorem score_hessian_growth {S : Set Parameter} (hS : IsCompact S)
    (hne : S.Nonempty) (hSD : S ⊆ domain) :
    ∃ C ≥ 0, ∀ z q, q ∈ S →
      ‖score z q‖ ≤ C*growthProfile 1 z ∧ ‖hessian z q‖ ≤ C*growthProfile 1 z := by
  have hc (i : Fin 2) : Continuous (fun q : Parameter ↦ q i) := PiLp.continuous_apply 2 _ i
  obtain ⟨a,ha,ha'⟩ := hS.exists_isMinOn hne (hc 0).continuousOn
  obtain ⟨b,hb,hb'⟩ := hS.exists_isMinOn hne (hc 1).continuousOn
  obtain ⟨d,hd,hd'⟩ := hS.exists_isMaxOn hne (hc 1).continuousOn
  let m := min (a 0) (b 1)
  let R := m⁻¹
  let M := d 1+1
  let L := log (1+R)
  have hm : 0 < m := lt_min (hSD ha).1 (hSD hb).2
  have hR : 0 < R := inv_pos.mpr hm
  have hM : 0 < M := by dsimp [M]; linarith [(hSD hd).2]
  have hL : 0 ≤ L := log_nonneg (by linarith)
  let Cs := R+M*R+L+1
  let Ch := R^2+2*M*R^2+R
  have hCs : 0 ≤ Cs := by dsimp [Cs]; positivity
  have hCh : 0 ≤ Ch := by dsimp [Ch]; positivity
  refine ⟨2*Cs+4*Ch,by positivity,?_⟩
  intro z q hq
  have ha₀ := (hSD hq).1
  have hb₀ := (hSD hq).2
  have hA : (q 0)⁻¹ ≤ R := inv_anti₀ hm ((min_le_left _ _).trans (ha' hq))
  have hB : (q 1)⁻¹ ≤ R := inv_anti₀ hm ((min_le_right _ _).trans (hb' hq))
  have hAb : |q 1-1| ≤ M := by
    apply abs_le.mpr
    have hh : q 1 ≤ d 1 := hd' hq
    dsimp [M]
    constructor <;> linarith [(hSD hd).2]
  have hlog := log_base_bounds ha₀ z
  have hlog' : |log (base (q 0) z)| ≤ |z|+L := by
    rw [abs_of_nonpos (neg_nonneg.mp hlog.1)]
    have hh := log_le_log (show 0 < 1+(q 0)⁻¹ by linarith [inv_pos.mpr ha₀])
      (show 1+(q 0)⁻¹ ≤ 1+R by linarith)
    dsimp [L]
    linarith [hlog.2]
  have hr0 := r_nonneg ha₀ z
  have hr := (r_le ha₀ z).trans hA
  have hh0 := h_nonneg ha₀ z
  have hh := (h_le ha₀ z).trans (mul_le_mul_of_nonneg_left
    (pow_le_pow_left₀ (inv_pos.mpr ha₀).le hA 2) (by norm_num))
  let Z := growthProfile 1 z
  have hZ : 1 ≤ Z := TrGamma.growthProfile_one_le _ _
  have hE : exp z ≤ Z := by dsimp [Z,growthProfile]; simp; linarith [abs_nonneg z]
  have hAbs : |z| ≤ Z := by dsimp [Z,growthProfile]; linarith [exp_pos (1*z)]
  have hscore (i : Fin 2) : ‖score z q i‖ ≤ Cs*Z := by
    rw [Real.norm_eq_abs]
    fin_cases i
    · change |(q 0)⁻¹-exp z+(q 1-1)*r (q 0) z| ≤ _
      have h₁ := abs_add_le ((q 0)⁻¹-exp z) ((q 1-1)*r (q 0) z)
      rw [abs_mul,abs_of_nonneg hr0] at h₁
      have h₂ := abs_add_le (q 0)⁻¹ (-exp z)
      rw [← sub_eq_add_neg,abs_of_pos (inv_pos.mpr ha₀),abs_neg,abs_of_pos (exp_pos z)] at h₂
      have h₃ := mul_le_mul hAb hr hr0 hM.le
      have h₄ := mul_le_mul_of_nonneg_left hZ (show 0 ≤ R+M*R+L by positivity)
      dsimp [Cs]
      nlinarith only [h₁,h₂,h₃,h₄,hA,hE,hL]
    · change |(q 1)⁻¹+log (base (q 0) z)| ≤ _
      have h₁ := abs_add_le (q 1)⁻¹ (log (base (q 0) z))
      rw [abs_of_pos (inv_pos.mpr hb₀)] at h₁
      have h₄ := mul_le_mul_of_nonneg_left hZ (show 0 ≤ R+M*R+L by positivity)
      dsimp [Cs]
      nlinarith only [h₁,h₄,hB,hlog',hAbs,mul_nonneg hM.le hR.le]
  have hHess (i j : Fin 2) : ‖hessianMatrix z q i j‖ ≤ Ch := by
    rw [Real.norm_eq_abs]
    fin_cases i <;> fin_cases j
    · change |-(q 0)⁻¹^2-(q 1-1)*h (q 0) z| ≤ _
      have h₁ := abs_add_le (-((q 0)⁻¹^2)) (-((q 1-1)*h (q 0) z))
      simp only [abs_neg,abs_mul,abs_of_nonneg (sq_nonneg ((q 0)⁻¹)),
        abs_of_nonneg hh0] at h₁
      rw [← sub_eq_add_neg] at h₁
      have h₂ := mul_le_mul hAb hh hh0 hM.le
      have h₃ := pow_le_pow_left₀ (inv_pos.mpr ha₀).le hA 2
      dsimp [Ch]
      nlinarith only [h₁,h₂,h₃,hR]
    · change |r (q 0) z| ≤ _
      rw [abs_of_nonneg hr0]
      exact hr.trans (by dsimp [Ch]; nlinarith [sq_nonneg R,mul_nonneg hM.le (sq_nonneg R)])
    · change |r (q 0) z| ≤ _
      rw [abs_of_nonneg hr0]
      exact hr.trans (by dsimp [Ch]; nlinarith [sq_nonneg R,mul_nonneg hM.le (sq_nonneg R)])
    · change |-(q 1)⁻¹^2| ≤ _
      rw [abs_neg,abs_of_nonneg (sq_nonneg _)]
      exact (pow_le_pow_left₀ (inv_pos.mpr hb₀).le hB 2).trans
        (by dsimp [Ch]; nlinarith [mul_nonneg hM.le (sq_nonneg R)])
  constructor
  · have hh := norm_score_le_entry (by positivity : 0 ≤ Cs*Z) hscore
    nlinarith only [hh,mul_nonneg hCh (show 0 ≤ Z by linarith)]
  · have hh := norm_hessian_le_entry hCh hHess
    nlinarith only [hh,mul_le_mul_of_nonneg_left hZ hCh,mul_nonneg hCs (show 0 ≤ Z by linarith)]


theorem regularDensity : LocalDensity.RegularDensity domain logDensity score hessian := by
  refine ⟨isOpen_domain,fun p hp ↦ law_isProbabilityMeasure hp,
    continuous_logDensity,continuous_score,continuous_hessian,continuousOn_hessian,
    fun p hp z ↦ hasFDerivAt_logDensity hp z,fun p hp z ↦ hasFDerivAt_score hp z,
    fun p hp v ↦ score_independent hp v,?_⟩
  intro p hp
  obtain ⟨ρ,hρ,hsub⟩ := Metric.isOpen_iff.mp isOpen_domain p hp
  let r₀ := ρ/2
  have hr₀ : 0 < r₀ := half_pos hρ
  let S := Metric.closedBall p r₀
  have hSD : S ⊆ domain := (Metric.closedBall_subset_ball (half_lt_self hρ)).trans hsub
  have hne : S.Nonempty := ⟨p,Metric.mem_closedBall_self hr₀.le⟩
  obtain ⟨r,hr,C,hC,hRatio⟩ := reference_ratio_bound (isCompact_closedBall p r₀) hne hSD
  obtain ⟨D,hD,hGrowth⟩ := score_hessian_growth (isCompact_closedBall p r₀) hne hSD
  let B := fun z ↦ D*growthProfile 1 z
  have hBi (q : Parameter) (hq : q ∈ domain) : Integrable B (law q) :=
    (growth_integrable hq).const_mul D
  have hB2i (q : Parameter) (hq : q ∈ domain) : Integrable (fun z ↦ B z^2) (law q) := by
    simpa [B,mul_pow] using (growth_sq_integrable hq).const_mul (D^2)
  exact ⟨r₀,hr₀,hSD,r,hr,C,hC,B,hBi p hp,hB2i p hp,hBi r hr,hB2i r hr,
    fun z q hq ↦ ⟨hRatio z q hq,(hGrowth z q hq).1,(hGrowth z q hq).2⟩⟩

def information (p : Parameter) : Matrix (Fin 2) (Fin 2) ℝ :=
  LocalDensity.information logDensity score p

def localLikelihood {p : Parameter} (hp : p ∈ domain) :
    LocalLikelihood (ν := law p) (LocalDensity.interior regularDensity p hp)
      logDensity score hessian := LocalDensity.localLikelihood regularDensity hp

theorem scoreMoments {p : Parameter} (hp : p ∈ domain) :
    ScoreMoments (law p) (fun z ↦ score z p) (information p) :=
  LocalDensity.scoreMoments regularDensity hp

theorem mean_hessian {p : Parameter} (hp : p ∈ domain) :
    (∫ z, hessian z p ∂law p) = -op (information p) :=
  LocalDensity.mean_hessian regularDensity hp

theorem mle_limit {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hmax : MaximizesInProbability sample logDensity domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information p) := by
  let := law_isProbabilityMeasure hp
  have hcons := consistent hp sample m hmax
  have h := scoreMoments hp
  exact ⟨hcons,((localLikelihood hp).efficient (sample := sample) m h.posDef
    (mean_hessian hp) h.measurable_score h.square_integrable h.centered h.variance
    hcons hmax.tendsto_failure_isMaxOn).2⟩

namespace Held

open Asymptotics.Held

theorem mle_limit {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) (e : Fin k ↪ Fin 2)
    (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin k)))
    (hm : MaximizesInProbability sample
      (fun z w ↦ logDensity z (Asymptotics.Held.chart (includeCoordinates e) p (freeTruth e p) w))
      (point (includeCoordinates e) (LocalDensity.interior regularDensity p hp) (freeTruth e p)).domain m) :
    Consistent P m.estimate (freeTruth e p) ∧
      Efficient P m.estimate (freeTruth e p) ((information p).submatrix e e) := by
  let := law_isProbabilityMeasure hp
  obtain ⟨K,hK,hKD,ht,hE⟩ := confine hp sample
  apply coordinate_mle_limit_confined (localLikelihood hp) (mean_hessian hp)
    (scoreMoments hp) hE _ e m hm
  intro ε hε
  apply compact_excludes hp sample hK hKD ht
    (hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const)))
    inter_subset_left
  intro h
  have hh := h.2
  change ε ≤ dist p p at hh
  rw [dist_self] at hh
  exact hε.not_ge hh

end Held


end
end Asymptotics.Kumar
