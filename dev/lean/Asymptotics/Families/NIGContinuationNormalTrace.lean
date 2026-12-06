module

public import Asymptotics.Families.NIGNormalConeChart
public import UnivariateML.Family.NIG3Failure
import all UnivariateML.Family.NIG2Regular
import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section
open Real Filter Topology
open Asymptotics.NIGNormalConeChart
open UnivariateML.NIGExponent
namespace Asymptotics.NIGContinuationNormalTrace

theorem radius_at_center {a b d g m : ℝ} (ha : 0<a) (hd : 0<d) (hg : 0<g)
    (he : a^2=b^2+g^2) :
    q d (center b d g m-m)=d*a/g := by
  unfold center q
  apply (sqrt_eq_iff_mul_self_eq_of_pos (by positivity)).2
  field_simp
  linear_combination d^2*he

/-- Exact interpretation of the detailed normal trace curvature at
the minimizing radius. -/
theorem center_curvature {a b d g m : ℝ} (ha : 0<a) (hd : 0<d) (hg : 0<g)
    (he : a^2=b^2+g^2) :
    a*d^2/(q d (center b d g m-m))^3 = (variance a d g)⁻¹ := by
  rw [radius_at_center ha hd hg he]
  unfold variance
  field_simp

theorem center_radius_product {a b d g m : ℝ} (ha : 0<a) (hd : 0<d) (hg : 0<g)
    (he : a^2=b^2+g^2) :
    (a*d^2/(q d (center b d g m-m))^3)*(q d (center b d g m-m))^2 = d*g := by
  rw [radius_at_center ha hd hg he]
  field_simp

/-- A bounded shift of an escaping radius has relative error tending
to zero, not merely a fixed factor comparison. -/
theorem radius_ratio {d m c : ℕ→ℝ} {c₀ : ℝ}
    (hQ : Tendsto (fun n ↦ q (d n) (m n)) atTop atTop)
    (hc : Tendsto c atTop (𝓝 c₀)) :
    Tendsto (fun n ↦ q (d n) (c n-m n)/q (d n) (m n)) atTop (𝓝 1) := by
  have hE : Tendsto (fun n ↦ |c n|/q (d n) (m n)) atTop (𝓝 0) := by
    have H := hc.abs.mul (tendsto_inv_atTop_zero.comp hQ)
    simpa only [mul_zero,div_eq_mul_inv,Function.comp_apply] using H
  have hl := hE.const_sub 1
  have hu := hE.const_add 1
  simp only [sub_zero,add_zero] at hl hu
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' hl hu
  · filter_upwards [hQ.eventually_gt_atTop (0:ℝ)] with n hn
    have h := UnivariateML.NIG2Regular.q_triangle (d n) (c n-m n) (-c n)
    rw [show c n-m n+-c n = -m n by ring,show q (d n) (-m n)=q (d n) (m n) by simp [q],abs_neg] at h
    apply (le_div_iff₀ hn).mpr
    field_simp
    nlinarith
  · filter_upwards [hQ.eventually_gt_atTop (0:ℝ)] with n hn
    have h := UnivariateML.NIG2Regular.q_triangle (d n) (-m n) (c n)
    rw [show -m n+c n=c n-m n by ring,show q (d n) (-m n)=q (d n) (m n) by simp [q]] at h
    apply (div_le_iff₀ hn).mpr
    field_simp
    nlinarith

/-- The detailed normal escape trace implies convergence in the actual
moment chart. In particular, escaping physical coefficients do not
prevent consistency in the finite triangle coordinates. -/
theorem chart_recovery {a b d g m : ℕ→ℝ} {κ c₀ : ℝ}
    (hκ : 0<κ) (ha : ∀ n,0<a n) (hd : ∀ n,0<d n) (hg : ∀ n,0<g n)
    (he : ∀ n,(a n)^2=(b n)^2+(g n)^2)
    (hQ : Tendsto (fun n ↦ q (d n) (m n)) atTop atTop)
    (hK : Tendsto (fun n ↦ a n*(d n)^2/(q (d n) (m n))^3) atTop (𝓝 κ))
    (hc : Tendsto (fun n ↦ center (b n) (d n) (g n) (m n)) atTop (𝓝 c₀)) :
    Tendsto (fun n ↦ variance (a n) (d n) (g n)) atTop (𝓝 κ⁻¹) ∧
    Tendsto (fun n ↦ A (a n) (b n) (d n) (g n)) atTop (𝓝 0) ∧
    Tendsto (fun n ↦ B (a n) (d n) (g n)) atTop (𝓝 0) := by
  let c n := center (b n) (d n) (g n) (m n)
  let Q n := q (d n) (m n)
  let U n := q (d n) (c n-m n)
  have hqp (n : ℕ) : 0<Q n := by unfold Q q; positivity [hd n]
  have hup (n : ℕ) : 0<U n := by unfold U q; positivity [hd n]
  have hR := radius_ratio hQ hc
  change Tendsto (fun n ↦ U n/Q n) atTop (𝓝 1) at hR
  have hU : Tendsto U atTop atTop := by
    apply (Filter.Tendsto.atTop_mul_pos one_pos hQ hR).congr
    intro n
    change Q n*(U n/Q n)=U n
    field_simp [(hqp n).ne']
  have hKu : Tendsto (fun n ↦ a n*(d n)^2/(U n)^3) atTop (𝓝 κ) := by
    have H := hK.div (hR.pow 3) (by norm_num)
    simp only [one_pow,div_one] at H
    apply H.congr
    intro n
    change (a n*(d n)^2/(Q n)^3)/((U n/Q n)^3)=_
    field_simp [(hqp n).ne',(hup n).ne']
  have hv : Tendsto (fun n ↦ variance (a n) (d n) (g n)) atTop (𝓝 κ⁻¹) := by
    apply (hKu.inv₀ hκ.ne').congr
    intro n
    change (a n*(d n)^2/(U n)^3)⁻¹=_
    rw [show a n*(d n)^2/(U n)^3=(variance (a n) (d n) (g n))⁻¹ from
      center_curvature (ha n) (hd n) (hg n) (he n)]
    rw [inv_inv]
  have hprod : Tendsto (fun n ↦ d n*g n) atTop atTop := by
    apply (Filter.Tendsto.pos_mul_atTop hκ hKu (hU.atTop_pow₀ (by decide : 2≠0))).congr
    intro n
    exact center_radius_product (ha n) (hd n) (hg n) (he n)
  have hT : Tendsto (fun n ↦ (A (a n) (b n) (d n) (g n))^2+B (a n) (d n) (g n))
      atTop (𝓝 0) := by
    apply (tendsto_inv_atTop_zero.comp hprod).congr
    intro n
    simpa only [Function.comp_apply,one_div] using (shape_sum (ha n) (hd n) (hg n) (he n)).symm
  have hB : Tendsto (fun n ↦ B (a n) (d n) (g n)) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hT
    · exact Eventually.of_forall fun n ↦ (B_pos (ha n) (hd n) (hg n)).le
    · exact Eventually.of_forall fun n ↦ le_add_of_nonneg_left (sq_nonneg _)
  have hAsq : Tendsto (fun n ↦ (A (a n) (b n) (d n) (g n))^2) atTop (𝓝 0) := by
    have H := hT.sub hB
    simpa using H
  have hAb : Tendsto (fun n ↦ |A (a n) (b n) (d n) (g n)|) atTop (𝓝 0) := by
    simpa only [sqrt_sq_eq_abs,sqrt_zero] using hAsq.sqrt
  refine ⟨hv,?_,hB⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' (by simpa using hAb.neg) hAb
  · exact Eventually.of_forall fun _ ↦ neg_abs_le _
  · exact Eventually.of_forall fun _ ↦ le_abs_self _

#print axioms chart_recovery
#print axioms center_curvature
#print axioms center_radius_product
#print axioms radius_ratio
end Asymptotics.NIGContinuationNormalTrace
end
