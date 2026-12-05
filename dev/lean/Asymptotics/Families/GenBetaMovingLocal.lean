module

public import Asymptotics.Families.GenBetaMovingLaw
public import Asymptotics.Families.RelativeScoreHeld

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace Matrix
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.GenBetaMoving

open GenBetaPowerLocal
open Kumar (r h base)
local notation "V" => GenBetaPowerLocal.V
local notation "W" => EuclideanSpace ℝ (Fin 4)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
local notation "pr" => PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 4 ↦ ℝ)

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

theorem matrix_norm_bound (A : Matrix (Fin 4) (Fin 4) ℝ) {C : ℝ}
    (hC : 0≤C) (h : ∀ i j, |A i j|≤C) : ‖op A‖≤16*C := by
  apply ContinuousLinearMap.opNorm_le_bound _ (by positivity)
  intro v
  have hrow (i : Fin 4) : ‖(op A v) i‖≤4*C*‖v‖ := by
    rw [show (op A v) i=(A *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _,
      Matrix.mulVec,dotProduct]
    have hj (j : Fin 4) : ‖A i j*v j‖≤C*‖v‖ := by
      rw [norm_mul]
      exact mul_le_mul (by simpa [Real.norm_eq_abs] using h i j)
        (PiLp.norm_apply_le v j) (norm_nonneg _) hC
    exact (norm_sum_le _ _).trans ((Finset.sum_le_sum fun j _ ↦ hj j).trans
      (by simp; ring_nf; exact le_rfl))
  apply (sq_le_sq₀ (norm_nonneg _) (by positivity)).mp
  rw [EuclideanSpace.norm_sq_eq,Fin.sum_univ_succ,Fin.sum_univ_three]
  have hj (i : Fin 4) : ‖op A v i‖^2≤(4*C*‖v‖)^2 :=
    pow_le_pow_left₀ (norm_nonneg _) (hrow i) 2
  nlinarith only [hj 0,hj ((0:Fin 3).succ),hj ((1:Fin 3).succ),hj ((2:Fin 3).succ),sq_nonneg (C*‖v‖)]

theorem nuisance_hessian_entry_bound (p : V) (y : ℝ) (i j : Fin 3) :
    |GenBetaPowerLocal.hessianMatrix y p i j|≤‖GenBetaPowerLocal.hessian y p‖ := by
  let v : V := EuclideanSpace.single j 1
  have hv : ‖v‖=1 := by simp [v,PiLp.norm_single]
  have h := ((PiLp.norm_apply_le (GenBetaPowerLocal.hessian y p v) i).trans
    ((GenBetaPowerLocal.hessian y p).le_opNorm v))
  rw [hv,mul_one] at h
  have he : (GenBetaPowerLocal.hessian y p v) i=GenBetaPowerLocal.hessianMatrix y p i j := by
    rw [show (GenBetaPowerLocal.hessian y p v) i=(GenBetaPowerLocal.hessianMatrix y p *ᵥ v.ofLp) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [v,PiLp.ofLp_single,Matrix.col_apply]
  rw [he,Real.norm_eq_abs] at h
  exact h



noncomputable def edgeProfile (y : ℝ) := 1+exp y+exp (-2*y)

theorem edgeProfile_integrable {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) :
    Integrable edgeProfile (law p) := by
  let := law_isProbabilityMeasure hp
  have h1 := integrable_exp hp (t:=1) (by linarith [hp.2.2])
  have h2 := integrable_exp hp (t:= -2) (by linarith)
  convert ((integrable_const (1:ℝ)).add h1).add h2 using 1
  funext y
  simp [edgeProfile,one_mul]

theorem gap_derivatives_bound (t y : ℝ) (z : W) (hm : |z 0-t|≤1) :
    G0 t y (z 0)≤16*edgeProfile y ∧ |G1 t y (z 0)|≤16*edgeProfile y ∧
      |G2 t y (z 0)|≤24*edgeProfile y := by
  have hgap : -1≤gap t y (z 0) := by change -1≤t+exp y-z 0; linarith [(abs_le.mp hm).2,exp_pos y]
  have hgap' : gap t y (z 0)≤exp y+1 := by change t+exp y-z 0≤_; linarith [(abs_le.mp hm).1]
  let u := exp y/2
  have hu : 0<u := half_pos (exp_pos _)
  have he : 1/u=2*exp (-y) := by dsimp [u]; rw [exp_neg]; field_simp
  have he' : u*(1+1/u)^3=u+3+3/u+1/u^2 := by field_simp [hu.ne']; ring
  have hex : (exp (-y))^2=exp (-2*y) := by rw [← exp_nat_mul]; norm_num
  have hs : exp (-y)≤1+exp (-2*y) := by rw [← hex]; nlinarith [sq_nonneg (exp (-y)-1)]
  have hg := Frechet.smoothGap_upper hu (by norm_num : 0≤(1:ℝ)) hgap
  change G0 t y (z 0)≤gap t y (z 0)+u*(1+1/u)^3 at hg
  rw [he',show 3/u=3*(1/u) by ring,show 1/u^2=(1/u)^2 by ring,he,mul_pow,hex] at hg
  have h1 := Frechet.smoothGap_deriv_bound hu (by norm_num : 0≤(1:ℝ)) hgap
  change |G1 t y (z 0)|≤1+(5/2)*(1+1/u)^2 at h1
  rw [he] at h1
  have h2 := Frechet.smoothGap_second_bound hu (by norm_num : 0≤(1:ℝ)) hgap
  change |G2 t y (z 0)|≤(15/4)/u*(1+1/u) at h2
  rw [show (15/4)/u=(15/4)*(1/u) by ring,he] at h2
  unfold edgeProfile
  dsimp [u] at hg
  constructor
  · nlinarith [exp_pos y,exp_pos (-2*y)]
  constructor <;> nlinarith [exp_pos y,exp_pos (-2*y)]

theorem coefficients_uniform {S : Set V} (hS : IsCompact S) (hSD : S⊆positiveDomain) :
    ∃ B≥0, ∀ p∈S, |p 2-1|≤B ∧ p 0*p 1≤B ∧ p 0+p 1≤B ∧
      3*|p 2-1| *(p 0)⁻¹+1≤B ∧ (p 0)⁻¹^2+|p 2-1| *(2*(p 0)⁻¹^2)≤B ∧
      (p 0)⁻¹≤B ∧
      |deriv TrGamma.psi (p 1+p 2)|+|deriv TrGamma.psi (p 1)|+|deriv TrGamma.psi (p 2)|≤B := by
  have hc (i : Fin 3) : Continuous (fun p : V ↦ p i) := PiLp.continuous_apply 2 _ i
  have hi : ContinuousOn (fun p : V ↦ (p 0)⁻¹) S :=
    (hc 0).continuousOn.inv₀ (fun p hp ↦ (hSD hp).1.ne')
  have hq : ContinuousOn (fun p : V ↦ |p 2-1|) S := ((hc 2).sub continuous_const).abs.continuousOn
  have hd (i : Fin 3) : ContinuousOn (fun p : V ↦ deriv TrGamma.psi (p i)) S := by
    intro p hp
    have hpos : 0<p i := by fin_cases i <;> first | exact (hSD hp).1 | exact (hSD hp).2.1 | exact (hSD hp).2.2
    exact ((TrGamma.analyticAt_psi hpos).deriv.continuousAt.comp
      (f:=fun p : V ↦ p i) (hc i).continuousAt).continuousWithinAt
  have hs : ContinuousOn (fun p : V ↦ deriv TrGamma.psi (p 1+p 2)) S := by
    intro p hp
    exact ((TrGamma.analyticAt_psi (add_pos (hSD hp).2.1 (hSD hp).2.2)).deriv.continuousAt.comp
      (f:=fun p : V ↦ p 1+p 2) ((hc 1).add (hc 2)).continuousAt).continuousWithinAt
  let f (p : V) := |p 2-1|+p 0*p 1+(p 0+p 1)+(3*|p 2-1| *(p 0)⁻¹+1)+
    ((p 0)⁻¹^2+|p 2-1| *(2*(p 0)⁻¹^2))+(p 0)⁻¹+
    (|deriv TrGamma.psi (p 1+p 2)|+|deriv TrGamma.psi (p 1)|+|deriv TrGamma.psi (p 2)|)
  have hf : ContinuousOn f S := by
    unfold f
    exact ((((((hq.add (((hc 0).mul (hc 1)).continuousOn)).add (((hc 0).add (hc 1)).continuousOn)).add
      (((hq.const_mul 3).mul hi).add continuousOn_const)).add
      ((hi.pow 2).add (hq.mul ((hi.pow 2).const_mul 2)))).add hi).add
      ((hs.abs.add (hd 1).abs).add (hd 2).abs))
  obtain ⟨B,hB⟩ := hS.bddAbove_image hf
  refine ⟨max B 0,le_max_right _ _,fun p hp ↦ ?_⟩
  have H := (hB (mem_image_of_mem _ hp)).trans (le_max_left B 0)
  have ha := (hSD hp).1
  have hb := (hSD hp).2.1
  have hinv : 0≤(p 0)⁻¹ := (inv_pos.mpr ha).le
  have h1 : 0≤3*|p 2-1| *(p 0)⁻¹+1 := by positivity
  have h2 : 0≤(p 0)⁻¹^2+|p 2-1| *(2*(p 0)⁻¹^2) := by positivity
  dsimp [f] at H
  refine ⟨?_,?_,?_,?_,?_,?_,?_⟩ <;>
    linarith [abs_nonneg (p 2-1),mul_nonneg ha.le hb.le,abs_nonneg (deriv TrGamma.psi (p 1+p 2)),
      abs_nonneg (deriv TrGamma.psi (p 1)),abs_nonneg (deriv TrGamma.psi (p 2))]

theorem envelope {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2)
    {S : Set V} (hS : IsCompact S) (hSD : S⊆positiveDomain) (t : ℝ) :
    ∃ E : ℝ→ℝ, Integrable E (law p) ∧
      ∀ y z, tail z∈S → |z 0-t|≤1 → ‖upperHessian t y z‖≤E y := by
  obtain ⟨B,hB,hbb⟩ := coefficients_uniform hS hSD
  let C := 2*B*176^2+256*B+24*B+176*B+16*B+B+16
  have hC : 0≤C := by dsimp [C]; positivity
  refine ⟨fun y ↦ 16*C*edgeProfile y,(edgeProfile_integrable hp hreg).const_mul _,?_⟩
  intro y z hz hm
  let q := tail z
  let w := obs t y z
  let R := ratio t y z
  let R₂ := ratio2 t y z
  have hq : q∈positiveDomain := hSD hz
  obtain ⟨hb1,hb2,hb3,hb4,hb5,hb6,hb7⟩ := hbb q hz
  have hP : 0≤edgeProfile y := by unfold edgeProfile; positivity
  have he2 : exp (-2*y)≤edgeProfile y := by unfold edgeProfile; linarith [exp_pos y]
  have he : exp (-y)≤edgeProfile y := by
    have hh : (exp (-y))^2=exp (-2*y) := by rw [← exp_nat_mul]; norm_num
    unfold edgeProfile
    nlinarith [sq_nonneg (exp (-y)-1),exp_pos y]
  have h1 : exp w=G0 t y (z 0) := exp_log (G0_pos _ _ _)
  have h2 : |R| *exp w=|G1 t y (z 0)| := by
    change |ratio t y z| *exp w=_
    rw [h1,ratio,abs_div,abs_of_pos (G0_pos _ _ _),div_mul_cancel₀ _ (G0_pos _ _ _).ne']
  have h3 : |R₂| *exp w=|G2 t y (z 0)| := by
    change |ratio2 t y z| *exp w=_
    rw [h1,ratio2,abs_div,abs_of_pos (G0_pos _ _ _),div_mul_cancel₀ _ (G0_pos _ _ _).ne']
  obtain ⟨hg0,hg1,hg2⟩ := gap_derivatives_bound t y z hm
  have hr := (ratio_bound t y z).1
  have hr₂ := (ratio_bound t y z).2
  have her : R^2≤176^2*exp (-2*y) := by
    have hh := pow_le_pow_left₀ (abs_nonneg _) hr 2
    rw [sq_abs,mul_pow,← exp_nat_mul] at hh
    norm_num at hh
    change ratio t y z^2≤176^2*exp (-2*y)
    rw [show -2*y= -(2*y) by ring]
    norm_num
    exact hh
  have hcoef : |1-obsDerivative w q+obsSecond w q|≤2*B := by
    have hh := Kumar.h_le hq.1 w
    have he : 1-obsDerivative w q+obsSecond w q= -(q 2-1)*(q 0)^2*h (q 0) w := by
      unfold obsDerivative obsSecond; ring
    rw [he]
    simp only [abs_mul,abs_neg,abs_pow,sq_abs,abs_of_nonneg (Kumar.h_nonneg hq.1 w)]
    have H := mul_le_mul_of_nonneg_left hh (by positivity : 0≤|q 2-1| *(q 0)^2)
    have he : |q 2-1| *(q 0)^2*(2*(q 0)⁻¹^2)=2*|q 2-1| := by
      have ha : q 0≠0 := hq.1.ne'
      field_simp [ha]
    rw [he] at H
    linarith
  have h00 : |(1-obsDerivative w q+obsSecond w q)*R^2+(obsDerivative w q-1)*R₂|≤
      (2*B*176^2+256*B+24*B)*edgeProfile y := by
    calc
      _ ≤ |(1-obsDerivative w q+obsSecond w q)*R^2|+|(obsDerivative w q-1)*R₂| := abs_add_le _ _
      _ ≤ (2*B)*(176^2*exp (-2*y))+(q 0*q 1*exp w+|q 2-1|)*|R₂| := by
        simp only [abs_mul,abs_pow,sq_abs]
        exact add_le_add (mul_le_mul hcoef her (sq_nonneg _) (by positivity))
          (mul_le_mul_of_nonneg_right (obsDerivative_bound hq w) (abs_nonneg _))
      _ = (2*B)*(176^2*exp (-2*y))+(q 0*q 1)*|G2 t y (z 0)|+|q 2-1| * |R₂| := by
        rw [← h3]; ring
      _ ≤ _ := by
        have H1 := mul_le_mul hb2 hg2 (abs_nonneg _) hB
        have H2 := mul_le_mul hb1 hr₂ (abs_nonneg _) hB
        nlinarith only [H1,H2,mul_le_mul_of_nonneg_left he2 (by positivity : 0≤2*B*176^2),
          mul_le_mul_of_nonneg_left he2 (by positivity : 0≤256*B)]
  have hcross (i : Fin 3) : |-R*obsScore w q i|≤(176*B+16*B)*edgeProfile y := by
    rw [abs_mul,abs_neg]
    calc
      _ ≤ |R| *((q 0+q 1)*exp w+3*|q 2-1| *(q 0)⁻¹+1) :=
        mul_le_mul_of_nonneg_left (obsScore_bound hq w i) (abs_nonneg _)
      _ = (q 0+q 1)*|G1 t y (z 0)|+(3*|q 2-1| *(q 0)⁻¹+1)*|R| := by rw [← h2]; ring
      _ ≤ _ := by
        have H1 := mul_le_mul hb3 hg1 (abs_nonneg _) hB
        have H2 := mul_le_mul hb4 hr (abs_nonneg _) hB
        nlinarith only [H1,H2,mul_le_mul_of_nonneg_left he (by positivity : 0≤176*B)]
  have hshape (i j : Fin 3) : |hessianMatrix w q i j|≤(B+16)*edgeProfile y := by
    have h0 : 1≤edgeProfile y := by unfold edgeProfile; linarith [exp_pos y,exp_pos (-2*y)]
    have hrb := (Kumar.r_le hq.1 w).trans hb6
    have hrn := Kumar.r_nonneg hq.1 w
    have hhb := Kumar.h_le hq.1 w
    have hhn := Kumar.h_nonneg hq.1 w
    have hgap : exp w≤16*edgeProfile y := h1 ▸ hg0
    have hB' := mul_le_mul_of_nonneg_left h0 hB
    fin_cases i <;> fin_cases j <;> simp [hessianMatrix] <;>
      try (rw [abs_neg,abs_of_pos (exp_pos _)]; linarith)
    · rw [← inv_pow]
      calc
        _ ≤ |-(q 0)⁻¹^2|+|(q 2-1)*h (q 0) w| := abs_sub _ _
        _ ≤ _ := by
          rw [abs_neg,abs_of_nonneg (sq_nonneg _),abs_mul,abs_of_nonneg hhn]
          nlinarith only [mul_le_mul_of_nonneg_left hhb (abs_nonneg (q 2-1)),hb5,hB',hP]
    all_goals
      first
      | rw [abs_of_nonneg hrn]; linarith
      | exact (abs_sub _ _).trans (by linarith [abs_nonneg (deriv TrGamma.psi (q 1)),abs_nonneg (deriv TrGamma.psi (q 2))])
      | linarith [abs_nonneg (deriv TrGamma.psi (q 1)),abs_nonneg (deriv TrGamma.psi (q 2))]
  change ‖op (upperHessianMatrix t y z)‖≤16*C*edgeProfile y
  rw [mul_assoc]
  apply matrix_norm_bound _ (mul_nonneg hC hP)
  intro i j
  have hA : 2*B*176^2+256*B+24*B≤C := by dsimp [C]; nlinarith
  have hD : 176*B+16*B≤C := by dsimp [C]; nlinarith
  have hF : B+16≤C := by dsimp [C]; nlinarith
  refine Fin.cases ?_ (fun i' ↦ ?_) i
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · exact h00.trans (mul_le_mul_of_nonneg_right hA hP)
    · exact (hcross j').trans (mul_le_mul_of_nonneg_right hD hP)
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · exact (hcross i').trans (mul_le_mul_of_nonneg_right hD hP)
    · exact (hshape i' j').trans (mul_le_mul_of_nonneg_right hF hP)

def report (t : ℝ) (p : V) : W :=
  WithLp.toLp 2 (Fin.cases t (fun i ↦ p i))

theorem report_zero (t : ℝ) (p : V) : report t p 0=t := rfl

theorem report_tail (t : ℝ) (p : V) : tail (report t p)=p := by
  ext i
  rfl

theorem report_mem {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (t : ℝ) :
    report t p∈jointDomain := by
  change tail (report t p)∈positiveDomain ∧ 2<(tail (report t p)) 2
  rw [report_tail]
  exact ⟨hp,hreg⟩

def interiorPoint {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (t : ℝ) :
    InteriorPoint W := ⟨jointDomain,isOpen_jointDomain,report t p,report_mem hp hreg t⟩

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

noncomputable def truthMatrix (y : ℝ) (p : V) : Matrix (Fin 4) (Fin 4) ℝ :=
  let cross (i : Fin 3) := -obsScore y p i*exp (-y)
  Fin.cases (Fin.cases (thresholdHessian y p) cross)
    (fun i ↦ Fin.cases (cross i) (GenBetaPowerLocal.hessianMatrix y p i))

theorem upperHessianMatrix_truth (t y : ℝ) (p : V) :
    upperHessianMatrix t y (report t p)=truthMatrix y p := by
  unfold upperHessianMatrix truthMatrix
  rw [obs_truth,report_tail,ratio_truth,ratio2_truth]
  have hh : (exp (-y))^2=exp (-2*y) := by rw [← exp_nat_mul]; norm_num
  ext i j
  refine Fin.cases ?_ (fun i' ↦ ?_) i
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · change (1-obsDerivative y p+obsSecond y p)*(exp (-y))^2+
        (obsDerivative y p-1)*0= thresholdHessian y p
      rw [hh,thresholdHessian,mul_zero,add_zero]
    · change -exp (-y)*obsScore y p j'= -obsScore y p j'*exp (-y)
      ring
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · change -exp (-y)*obsScore y p i'= -obsScore y p i'*exp (-y)
      ring
    · rfl

theorem hessianEntry_continuous {p : V} (hp : p∈positiveDomain) (i j : Fin 3) :
    Continuous (fun y ↦ GenBetaPowerLocal.hessianMatrix y p i j) := by
  let v : V := EuclideanSpace.single j 1
  have he (y : ℝ) : (GenBetaPowerLocal.hessian y p v) i=GenBetaPowerLocal.hessianMatrix y p i j := by
    rw [show (GenBetaPowerLocal.hessian y p v) i=(GenBetaPowerLocal.hessianMatrix y p *ᵥ v.ofLp) i from
      congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [v,PiLp.ofLp_single,Matrix.col_apply]
  simp_rw [← he]
  exact (PiLp.continuous_apply 2 _ i).comp
    ((ContinuousLinearMap.apply ℝ V v).continuous.comp (GenBetaPowerLocal.continuous_hessian p))

theorem truthMatrix_continuous {p : V} (hp : p∈positiveDomain) : Continuous (fun y ↦ truthMatrix y p) := by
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

theorem truthHessian_continuous (t : ℝ) {p : V} (hp : p∈positiveDomain) :
    Continuous (fun y ↦ upperHessian t y (report t p)) := by
  simp_rw [upperHessian,upperHessianMatrix_truth]
  have hOp : Continuous (op : Matrix (Fin 4) (Fin 4) ℝ → _) :=
    (op : Matrix (Fin 4) (Fin 4) ℝ ≃⋆ₐ[ℝ] _).toAlgEquiv.toLinearEquiv.toLinearMap
      |>.continuous_of_finiteDimensional
  exact hOp.comp (truthMatrix_continuous hp)

theorem nuisance_entry_mean {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (i j : Fin 3) :
    (∫ y,GenBetaPowerLocal.hessianMatrix y p i j ∂law p)= -GenBetaPowerLocal.information p i j := by
  let v : V := EuclideanSpace.single j 1
  let ev : (V→L[ℝ] V)→L[ℝ] ℝ :=
    (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).comp (ContinuousLinearMap.apply ℝ V v)
  have hi : Integrable (fun y ↦ GenBetaPowerLocal.hessian y p) (law p) :=
    LocalDensity.hessian_integrable regularDensity (reg_domain hp hreg)
  have he (M : Matrix (Fin 3) (Fin 3) ℝ) : ev (op M)=M i j := by
    change (op M v) i=M i j
    rw [show (op M v) i=(M *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [v,PiLp.ofLp_single,Matrix.col_apply]
  have hm := GenBetaPowerLocal.mean_hessian (reg_domain hp hreg)
  have hh := congrArg ev hm
  rw [← ev.integral_comp_comm hi,map_neg,he] at hh
  simpa only [Function.comp_def,GenBetaPowerLocal.hessian,he] using hh

theorem information_entry {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (i j : Fin 4) :
    jointInformation p i j=∫ y,jointScore y p i*jointScore y p j ∂law p := by
  let := law_isProbabilityMeasure hp
  rw [jointInformation,covariance_eq_sub (coordinate_memLp hp hreg i) (coordinate_memLp hp hreg j),
    coordinate_mean hp hreg i,zero_mul,sub_zero]
  rfl

theorem truthMatrix_entry_mean {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (i j : Fin 4) :
    (∫ y,truthMatrix y p i j ∂law p)= -jointInformation p i j := by
  refine Fin.cases ?_ (fun i' ↦ ?_) i
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · rw [information_entry hp hreg]
      simp only [truthMatrix,Fin.cases_zero,score_zero,← pow_two]
      exact threshold_mean_hessian hp hreg
    · rw [information_entry hp hreg]
      simp only [truthMatrix,Fin.cases_zero,Fin.cases_succ,score_zero,score_succ]
      exact cross_mean hp hreg j'
  · refine Fin.cases ?_ (fun j' ↦ ?_) j
    · rw [information_entry hp hreg]
      simp only [truthMatrix,Fin.cases_zero,Fin.cases_succ,score_zero,score_succ]
      simpa [mul_comm] using cross_mean hp hreg i'
    · change (∫ y,GenBetaPowerLocal.hessianMatrix y p i' j' ∂law p)= -jointInformation p i'.succ j'.succ
      rw [nuisance_entry_mean hp hreg]
      rfl

theorem joint_mean_hessian {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (t : ℝ)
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
  have he (M : Matrix (Fin 4) (Fin 4) ℝ) : ev (op M)=M i j := by
    change (op M v) i=M i j
    rw [show (op M v) i=(M *ᵥ v.ofLp) i from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [v,PiLp.ofLp_single,Matrix.col_apply]
  rw [← he ((op).symm (∫ y,upperHessian t y (report t p) ∂law p)),
    (op).apply_symm_apply,← ev.integral_comp_comm hi]
  simp only [Function.comp_def,upperHessian,upperHessianMatrix_truth,he,Matrix.neg_apply]
  exact truthMatrix_entry_mean hp hreg i j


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
  have hA : Continuous (fun w ↦ obsDerivative w (tail z)) := by
    unfold obsDerivative r
    have h : ∀ y : ℝ, base ((tail z) 0) y≠0 := fun y ↦ (Kumar.base_pos hz.1.1 y).ne'
    unfold base at h ⊢
    fun_prop
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  refine Fin.cases ?_ (fun j ↦ ?_) i
  · exact (continuous_const.sub (hA.comp ho)).mul hr
  · exact (PiLp.continuous_apply 2 _ j).comp ((GenBetaPowerLocal.continuous_score (tail z)).comp ho)

theorem localData_nonempty {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (t : ℝ) :
    Nonempty (RelativeScoreLLN.LocalData (law p) (interiorPoint hp hreg t)
      (upper t) (upperScore t) (fun y ↦ upperHessian t y (report t p))) := by
  let z := report t p
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (isOpen_jointDomain.mem_nhds (report_mem hp hreg t))
  let ρ := min (r/2) 1
  have hρ : 0<ρ := lt_min (half_pos hr) one_pos
  have hD : Metric.closedBall z ρ⊆jointDomain := by
    intro q hq
    exact hsub (Metric.mem_ball.mpr ((Metric.mem_closedBall.mp hq).trans_lt
      ((min_le_left _ _).trans_lt (by linarith))))
  let S := tail '' Metric.closedBall z ρ
  have hS : IsCompact S := (isCompact_closedBall _ _).image tail_continuous
  have hSD : S⊆positiveDomain := by
    rintro _ ⟨q,hq,rfl⟩
    exact (hD hq).1
  obtain ⟨E,hEi,hE⟩ := envelope hp hreg hS hSD t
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
    ae_of_all _ fun y ↦ upperScore_deriv (report_mem hp hreg t) t y,
    E,hEi,?_⟩⟩
  exact ae_of_all _ fun y q hq ↦
    Convex.norm_image_sub_le_of_norm_hasFDerivWithin_le
      (fun w hw ↦ (upperScore_deriv (hD hw) t y).hasFDerivWithinAt)
      (fun w hw ↦ hB y w hw) (convex_closedBall _ _) hzt hq

noncomputable def localData {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (t : ℝ) :
    RelativeScoreLLN.LocalData (law p) (interiorPoint hp hreg t)
      (upper t) (upperScore t) (fun y ↦ upperHessian t y (report t p)) :=
  Classical.choice (localData_nonempty hp hreg t)

theorem upperScoreMoments {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (t : ℝ) :
    ScoreMoments (law p) (fun y ↦ upperScore t y (report t p)) (jointInformation p) := by
  simp_rw [upperScore_truth]
  exact jointScoreMoments hp hreg

theorem upperMeanHessian {p : V} (hp : p∈positiveDomain) (hreg : 2<p 2) (t : ℝ) :
    (∫ y,upperHessian t y (report t p) ∂law p) = -op (jointInformation p) :=
  joint_mean_hessian hp hreg t (localData hp hreg t).integrable_hessian

end Asymptotics.GenBetaMoving
end
