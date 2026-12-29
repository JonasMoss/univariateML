module

public import Asymptotics.Families.FKMLContactFastScore
import Mathlib.Analysis.Calculus.Deriv.Prod
import Mathlib.Tactic

set_option linter.style.header false

/-! # Uniform partial derivative bounds for the fast FKML score, issue #142

The score is affine in log probability once the exponential factor is
treated as a separate coordinate. Both coefficients are smooth on a
compact rectangle.
-/

@[expose] public section
noncomputable section
open Real MeasureTheory Set Filter Topology Asymptotics.FKMLFractional
namespace Asymptotics.FKMLContact.Fast

variable {p b x : ℝ} {q : ℝ × ℝ}

def Jx (b x : ℝ) := deriv (J b) x
def Jb (b x : ℝ) := deriv (fun a ↦ J a x) b

theorem J_smooth (hq : 0 < q.1) :
    ContDiffAt ℝ 1 (fun y : ℝ × ℝ ↦ J y.1 y.2) q := by
  unfold J
  fun_prop (disch := positivity)

theorem has_Jx (hb : 0 < b) (x : ℝ) : HasDerivAt (J b) (Jx b x) x := by
  apply DifferentiableAt.hasDerivAt
  exact ((J_smooth (q:=(b,x)) hb).differentiableAt one_ne_zero).comp x
    (f:=fun u ↦ (b,u)) (by fun_prop)

theorem has_Jb (hb : 0 < b) (x : ℝ) : HasDerivAt (fun a ↦ J a x) (Jb b x) b := by
  apply DifferentiableAt.hasDerivAt
  exact ((J_smooth (q:=(b,x)) hb).differentiableAt one_ne_zero).comp b
    (f:=fun a ↦ (a,x)) (by fun_prop)

theorem Jx_continuous (hq : 0 < q.1) :
    ContinuousAt (fun y : ℝ × ℝ ↦ Jx y.1 y.2) q := by
  refine (((J_smooth hq).continuousAt_fderiv one_ne_zero).clm_apply
    (continuousAt_const (y:=((0,1):ℝ × ℝ)))).congr ?_
  filter_upwards [(continuousAt_fst (p:=q)).eventually (Ioi_mem_nhds hq)] with y hy
  have hd := ((J_smooth (q:=y) hy).differentiableAt one_ne_zero).hasFDerivAt.comp_hasDerivAt y.2
    (HasDerivAt.prodMk (hasDerivAt_const y.2 y.1) (hasDerivAt_id' y.2))
  exact hd.unique (has_Jx hy y.2)

theorem Jb_continuous (hq : 0 < q.1) :
    ContinuousAt (fun y : ℝ × ℝ ↦ Jb y.1 y.2) q := by
  refine (((J_smooth hq).continuousAt_fderiv one_ne_zero).clm_apply
    (continuousAt_const (y:=((1,0):ℝ × ℝ)))).congr ?_
  filter_upwards [(continuousAt_fst (p:=q)).eventually (Ioi_mem_nhds hq)] with y hy
  have hd := ((J_smooth (q:=y) hy).differentiableAt one_ne_zero).hasFDerivAt.comp_hasDerivAt y.1
    (HasDerivAt.prodMk (hasDerivAt_id' y.1) (hasDerivAt_const y.1 y.2))
  exact hd.unique (has_Jb hy y.2)

private def rect := Icc (1/3:ℝ) 1 ×ˢ Icc (0:ℝ) 1

private def A (q : ℝ × ℝ) :=
  -1/(q.1*(1+q.1)) + ((1-q.2)/(q.1+1))*(1-q.1)/(q.1*(1+q.2)^2)

private def B (q : ℝ × ℝ) := -1/(1+q.2) - (1-q.1)/(q.1*(1+q.2)^2)

private def Y (b x : ℝ) := (b, exp ((1-b)*x))

private theorem split_J (b x : ℝ) : J b x = A (Y b x) + x * B (Y b x) := by
  simp only [J,A,B,Y]
  ring

private theorem smooth (hq : q ∈ rect) :
    ContDiffAt ℝ 1 A q ∧ ContDiffAt ℝ 1 B q := by
  have h : 0 < q.1 := lt_of_lt_of_le (by norm_num) hq.1.1
  have h' : 0 ≤ q.2 := hq.2.1
  unfold A B
  constructor <;> fun_prop (disch := positivity)

private theorem compact_bound :
    ∃ C > (0:ℝ), ∀ q ∈ rect,
      ‖B q‖ ≤ C ∧ ‖fderiv ℝ A q‖ ≤ C ∧ ‖fderiv ℝ B q‖ ≤ C := by
  have hk : IsCompact rect := isCompact_Icc.prod isCompact_Icc
  obtain ⟨M,hM⟩ := hk.exists_bound_of_continuousOn (f:=B)
    (fun q hq ↦ (smooth hq).2.continuousAt.continuousWithinAt)
  obtain ⟨N,hN⟩ := hk.exists_bound_of_continuousOn (f:=fderiv ℝ A)
    (fun q hq ↦ ((smooth hq).1.continuousAt_fderiv one_ne_zero).continuousWithinAt)
  obtain ⟨K,hK⟩ := hk.exists_bound_of_continuousOn (f:=fderiv ℝ B)
    (fun q hq ↦ ((smooth hq).2.continuousAt_fderiv one_ne_zero).continuousWithinAt)
  refine ⟨max 1 (max M (max N K)),by positivity,?_⟩
  intro q hq
  exact ⟨(hM q hq).trans (le_max_of_le_right (le_max_left _ _)),
    (hN q hq).trans (le_max_of_le_right (le_max_of_le_right (le_max_left _ _))),
    (hK q hq).trans (le_max_of_le_right (le_max_of_le_right (le_max_right _ _)))⟩

private theorem partials (hY : Y b x ∈ rect) :
    let a := fderiv ℝ A (Y b x)
    let d := fderiv ℝ B (Y b x)
    let u : ℝ × ℝ := (0,exp ((1-b)*x)*(1-b))
    let v : ℝ × ℝ := (1,exp ((1-b)*x)*(-x))
    Jx b x = a u + (B (Y b x) + x*d u) ∧ Jb b x = a v + x*d v := by
  have hA := ((smooth hY).1.differentiableAt one_ne_zero).hasFDerivAt
  have hB := ((smooth hY).2.differentiableAt one_ne_zero).hasFDerivAt
  have hx : HasDerivAt (Y b) (0,exp ((1-b)*x)*(1-b)) x := by
    unfold Y
    simpa using (HasDerivAt.prodMk (hasDerivAt_const x b)
      (((hasDerivAt_id' x).const_mul (1-b)).exp))
  have hb : HasDerivAt (fun a ↦ Y a x) (1,exp ((1-b)*x)*(-x)) b := by
    simpa [Y] using (HasDerivAt.prodMk (hasDerivAt_id' b)
      ((((hasDerivAt_id' b).const_sub 1).mul_const x).exp))
  have h₁ := (hA.comp_hasDerivAt x hx).add ((hasDerivAt_id' x).mul (hB.comp_hasDerivAt x hx))
  have h₂ := (hA.comp_hasDerivAt b hb).add ((hB.comp_hasDerivAt b hb).const_mul x)
  constructor
  · unfold Jx
    rw [show J b = fun z ↦ A (Y b z) + z * B (Y b z) from funext (split_J b)]
    simpa [Function.comp_def,Pi.add_def,Pi.mul_def] using h₁.deriv
  · unfold Jb
    simp_rw [split_J]
    exact h₂.deriv

theorem J_bounds : ∃ C > (0:ℝ), ∀ b ∈ Icc (1/3:ℝ) 1, ∀ x ≤ (0:ℝ),
    |Jx b x| ≤ C ∧ |Jb b x| ≤ C*(1+x^2) := by
  obtain ⟨C,hC,h⟩ := compact_bound
  refine ⟨3*C,by positivity,?_⟩
  intro b hb x hx
  have h₀ := sub_nonneg.mpr hb.2
  have he := exp_le_one_iff.mpr (mul_nonpos_of_nonneg_of_nonpos h₀ hx)
  have hY : Y b x ∈ rect := ⟨hb,(exp_pos _).le,he⟩
  obtain ⟨hc,ha,hd⟩ := h _ hY
  let u : ℝ × ℝ := (0,exp ((1-b)*x)*(1-b))
  let v : ℝ × ℝ := (1,exp ((1-b)*x)*(-x))
  have hu : ‖u‖ = exp ((1-b)*x)*(1-b) := by
    simp [u,Prod.norm_def,abs_of_nonneg h₀,max_eq_right (mul_nonneg (exp_pos ((1-b)*x)).le h₀)]
  have hu₁ : ‖u‖ ≤ 1 := by
    rw [hu]; exact (mul_le_of_le_one_left h₀ he).trans (by linarith [hb.1])
  have hu₂ : |x| *‖u‖ ≤ 1 := by
    rw [hu,abs_of_nonpos hx,← neg_neg ((1-b)*x),exp_neg]
    have h' := add_one_le_exp (-(x*(1-b)))
    field_simp
    linarith
  have hv : ‖v‖ ≤ 1+|x| := by
    simp only [v,Prod.norm_def,Real.norm_eq_abs,abs_one,abs_mul,abs_neg,abs_exp]
    exact max_le (le_add_of_nonneg_right (abs_nonneg _))
      ((mul_le_of_le_one_left (abs_nonneg x) he).trans (le_add_of_nonneg_left zero_le_one))
  have aux (F : ℝ × ℝ →L[ℝ] ℝ) (hF : ‖F‖ ≤ C) (z : ℝ × ℝ) :
      |F z| ≤ C * ‖z‖ :=
    (F.le_opNorm z).trans (mul_le_mul_of_nonneg_right hF (norm_nonneg _))
  obtain ⟨h₁,h₂⟩ := partials hY
  constructor
  · rw [h₁]
    apply (abs_add_le _ _).trans
    apply (add_le_add le_rfl (abs_add_le _ _)).trans
    rw [abs_mul]
    apply (add_le_add (aux _ ha u) (add_le_add hc
      (mul_le_mul_of_nonneg_left (aux _ hd u) (abs_nonneg x)))).trans
    linarith only [mul_le_mul_of_nonneg_left hu₁ hC.le,mul_le_mul_of_nonneg_left hu₂ hC.le]
  rw [h₂]
  apply (abs_add_le _ _).trans
  rw [abs_mul]
  apply (add_le_add (aux _ ha v)
    (mul_le_mul_of_nonneg_left (aux _ hd v) (abs_nonneg x))).trans
  have hsq : ‖v‖ * (1+|x|) ≤ 3*(1+x^2) := by
    apply (mul_le_mul_of_nonneg_right hv (by positivity : 0 ≤ 1+|x|)).trans
    nlinarith [sq_nonneg (1-|x|),sq_abs x]
  linarith only [mul_le_mul_of_nonneg_left hsq hC.le]

end Asymptotics.FKMLContact.Fast
