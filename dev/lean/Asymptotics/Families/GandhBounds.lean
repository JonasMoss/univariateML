module

public import Asymptotics.Families.GQuantileBounds
public import Asymptotics.Families.GandhConsistency

/-!
# Uniform weighted bounds for Tukey's g-and-h log density

The term `h z B(z)` in the Jacobian controls the observation-dependent
weights even for large positive h. For the terms without the observation
weight one uses the growth of the quadratic exponential in the Jacobian.

## Deviations

The proof uses h > 0. It permits arbitrary fixed skew, including zero.
-/

@[expose] public section

open Set Real UnivariateML UnivariateML.GQuantile
open Asymptotics.GQuantileTransport Asymptotics.GQuantileBounds
open Asymptotics.GQuantileWeighted

namespace Asymptotics.GandhBounds

noncomputable section

private def jet (g : ℝ) : Jet (Gandh.shape g) where
  dD z := g * exp (g*z)
  d2D z := g * (g * exp (g*z))
  dP _ := 1
  d2P _ := 0
  firstD z := by
    convert ((hasDerivAt_id' z).const_mul g).exp using 1 <;> try rfl
    ring
  secondD z := by
    convert (((hasDerivAt_id' z).const_mul g).exp.const_mul g) using 1
    ring
  firstP z := hasDerivAt_id' _
  secondP z := hasDerivAt_const _ _

private theorem bound_B (g : ℝ) {h : ℝ} (hh : 0 < h) :
    UB (fun z ↦ (Gandh.shape g).B z * R z / M (Gandh.shape g) h z) := by
  let B := (Gandh.shape g).B
  let m := M (Gandh.shape g) h
  have ht := GandhConsistency.transport g hh
  have hm : ∀ z, 0 < m z := M_pos ht
  have cm : Continuous m :=
    ht.reg.contD.add (continuous_const.mul (ht.reg.contP.mul ht.reg.contB))
  have cb : Continuous (fun z ↦ |B z * R z / m z|) :=
    ((ht.reg.contB.mul (continuous_const.add continuous_id.abs)).div cm
      (fun z ↦ (hm z).ne')).abs
  obtain ⟨u,_,hu⟩ := isCompact_Icc.exists_isMaxOn
    (Set.nonempty_Icc.mpr (by norm_num : (-1:ℝ) ≤ 1)) cb.continuousOn
  refine ⟨max |B u * R u / m u| (2 / h),fun z ↦ ?_⟩
  by_cases hz : |z| ≤ 1
  · exact (hu (abs_le.mp hz)).trans (le_max_left _ _)
  apply le_trans _ (le_max_right _ _)
  change |B z * R z / m z| ≤ _
  have hmz := hm z
  have hn : 0 ≤ z * B z := ht.reg.monoP z
  have hb : h * (|z| * |B z|) ≤ m z := by
    rw [← abs_mul,abs_of_nonneg hn]
    exact le_add_of_nonneg_left (ht.reg.monoD z).le
  rw [abs_div,abs_mul,abs_of_pos (R_pos _),abs_of_pos hmz,div_le_div_iff₀ hmz hh]
  unfold R
  nlinarith [mul_le_mul_of_nonneg_right (le_of_not_ge hz)
    (show 0 ≤ h * |B z| by positivity)]

private theorem jet_bounds (g : ℝ) {h : ℝ} (hh : 0 < h) : Bounds (jet g) h := by
  have ht := GandhConsistency.transport g hh
  have hd := ratioD ht
  constructor
  · refine ((bound_B g hh).mul invR.sq).eq ?_
    intro z
    have hz := R_pos z
    field_simp
  · refine ((hd.scale g).mul invR).eq ?_
    intro z
    dsimp only [jet,Gandh.shape]
    ring
  · refine (((hd.scale g).scale g).mul invR).eq ?_
    intro z
    dsimp only [jet,Gandh.shape]
    ring
  · exact idR
  · exact UB.const _
  · exact UB.const _

private theorem jac_bound (g : ℝ) {h : ℝ} (hh : 0 < h) :
    UB (fun z ↦ R z / jac (Gandh.shape g) 1 h z) := by
  have ht := GandhConsistency.transport g hh
  refine ⟨(1 + 1/h) * exp (g^2 / h),fun z ↦ ?_⟩
  have hj := ht.reg.positive zero_lt_one hh.le z
  rw [abs_of_pos (div_pos (R_pos z) hj), div_le_iff₀ hj, mul_assoc]
  have hj' : exp (h * (z^2 / 2)) * exp (g*z) ≤ jac (Gandh.shape g) 1 h z := by
    rw [jac,one_mul]
    exact mul_le_mul_of_nonneg_left
      (le_add_of_nonneg_right (mul_nonneg hh.le (ht.reg.monoP z))) (exp_pos _).le
  have ht' : exp (h * (z^2 / 4)) ≤ exp (g^2 / h) * jac (Gandh.shape g) 1 h z := by
    refine le_trans ?_ (mul_le_mul_of_nonneg_left hj' (exp_pos _).le)
    rw [← exp_add,← exp_add,exp_le_exp]
    field_simp
    nlinarith [sq_nonneg (2*g+h*z)]
  have hl : |z| ≤ 1/h + h*(z^2/4) := by
    field_simp
    nlinarith [sq_nonneg (2-h*|z|),mul_nonneg (sq_nonneg h) (sq_nonneg z),
      congrArg (fun a ↦ h^2*a) (sq_abs z)]
  have hb := add_one_le_exp (h*(z^2/4))
  have hx : 0 ≤ 1/h := by positivity
  have hd := Real.one_le_exp_iff.mpr (by positivity : 0 ≤ h*(z^2/4))
  unfold R
  refine le_trans ?_ (mul_le_mul_of_nonneg_left ht' (by positivity))
  linarith [le_mul_of_one_le_right hx hd]

theorem weight (g : ℝ) {h : ℝ} (hh : 0 < h) (hf : ContDiff ℝ 2 (base (Gandh.shape g) h)) :
    ∃ A : ℝ, Weighted (base (Gandh.shape g) h) A 0 := by
  have ht := GandhConsistency.transport g hh
  apply weighted (jet g) ht hf (jet_bounds g hh) (m := 0)
  have hb := bound_B g hh
  obtain ⟨C,hC⟩ := hb
  have hb' : UB (fun z ↦ |(Gandh.shape g).B z| * R z / M (Gandh.shape g) h z) := by
    refine ⟨C,fun z ↦ ?_⟩
    have hc := hC z
    dsimp only at hc
    rw [abs_div,abs_mul,abs_of_pos (R_pos z),abs_of_pos (M_pos ht z)] at hc
    rw [abs_div,abs_mul,abs_abs,abs_of_pos (R_pos z),abs_of_pos (M_pos ht z)]
    exact hc
  refine ((jac_bound g hh).add hb').eq ?_
  intro z
  simp only [pow_zero,div_one,forward,zero_add,one_mul,R,abs_mul,
    abs_of_pos (exp_pos _),jac,M]
  have hm := M_pos ht z
  unfold M at hm
  field_simp

end
end Asymptotics.GandhBounds
end
