module

public import Asymptotics.Families.NIGNormalPole
public import Asymptotics.Families.NIGNormalBase
import Mathlib.Tactic

set_option linter.style.header false

/-! # Extending the normal cubic upper bound across the pole

Outside the Taylor window, divide the log gain bound and its Taylor
polynomial by the target cubic weight. The result is a polynomial in
the unit direction, the inverse window size, the reciprocal observation
weight and the rescaled observation. All four variables stay bounded.

## Deviations

The absolute remainder on a small window is an explicit hypothesis.
The conclusion is one-sided, for ordinary trials with positive noise.
-/

@[expose] public section
open Real RealInnerProductSpace
namespace Asymptotics.NIGNormalFit
open NIGBoundaryNormalInformation NIGContinuationNormalQuadratic

theorem gain_upper {u : V} (hu : ‖u‖ ≤ 1 / 3) (hb : 0 < u 3) (x : ℝ) :
    actual u x - truth x ≤ 5 + x^2/2 := by
  have he (i : Fin 4) : |u i| ≤ 1/3 := (PiLp.norm_apply_le u i).trans hu
  have hv : 1/2 ≤ 1 + u 1 := by linarith only [(abs_le.mp (he 1)).1]
  have hp : 0 < 1 + u 1 := lt_of_lt_of_le (by norm_num) hv
  have hl := log_le_sub_one_of_pos (inv_pos.mpr hp)
  rw [log_inv] at hl
  have hi : (1 + u 1)⁻¹ ≤ 2 := by
    rw [← one_div,div_le_iff₀ hp]
    linarith
  have hd := chart_upper (a := u 2) ((he 2).trans (by norm_num)) hb
    ((le_abs_self _).trans (he 3)) ((x - u 0) / √(1 + u 1))
  unfold actual truth
  linarith only [hl,hi,hd]

private noncomputable def scaled (p : V × ℝ × ℝ × ℝ) :=
  let m := p.1 0
  let v := p.1 1
  let a := p.1 2
  let b := p.1 3
  let s := p.2.1
  let t := p.2.2.1
  let w := p.2.2.2
  s^3*(5*t^2 + w^2/2) -
  s^2*(m*w*t^3 + v*(w^2-t^2)*t^2/2 + a*(w^3-3*w*t^2)*t/2 + b*(w^4-6*w^2*t^2+3*t^4)/8) -
  s*(-m^2*t^6/2-m*v*w*t^5-v^2*w^2*t^4/2+v^2*t^6/4
    -(m*t+v*w/2)*(a*3*(w^2-t^2)*t/2+b*(4*w^3-12*w*t^2)/8)*t^2
    +a^2*(3*w^2*t^2/4-w^4/2)*t^2
    +a*b*(3*w^3*t^2/2-3*w^5/8-3*w*t^4/8)*t
    +b^2*(3*w^4*t^2/8-w^6/16-3*w^2*t^4/16-3*t^6/16))

private theorem scaled_eq (u : V) (x r L : ℝ) :
    scaled (r⁻¹ • u, (r*L^2)⁻¹, L⁻¹, x/L) =
      (5 + x^2/2 - ⟪u,score x⟫ - quad u x) / (r^3*L^8) := by
  rw [real_inner_comm,projection_eq]
  simp only [scaled,projection,quad,quadratic,PiLp.smul_apply,smul_eq_mul,
    div_eq_mul_inv,mul_inv_rev,← inv_pow]
  ring

private theorem tail_bound {δ : ℝ} (hd : 0 < δ) :
    ∃ M : ℝ, ∀ u : V, ∀ x : ℝ, δ < ‖u‖ * (1+|x|)^2 →
      5 + x^2/2 - ⟪u,score x⟫ - quad u x ≤ M*‖u‖^3*weight x := by
  have hs : Continuous scaled := by unfold scaled; fun_prop
  obtain ⟨M,hM⟩ := (isCompact_closedBall 0 (max 1 δ⁻¹)).exists_bound_of_continuousOn
    hs.continuousOn
  refine ⟨M,?_⟩
  intro u x hx
  let L := 1 + |x|
  have hL : 1 ≤ L := le_add_of_nonneg_right (abs_nonneg _)
  have hp := zero_lt_one.trans_le hL
  have hr : 0 < ‖u‖ := pos_of_mul_pos_left (hd.trans hx) (sq_nonneg _)
  have he : ‖u‖⁻¹ • u ∈ Metric.closedBall (0 : V) (max 1 δ⁻¹) := by
    rw [Metric.mem_closedBall,dist_zero_right,norm_smul,norm_inv,Real.norm_of_nonneg hr.le,
      inv_mul_cancel₀ hr.ne']
    exact le_max_left _ _
  have hb : ‖(‖u‖ * L^2)⁻¹‖ ≤ δ⁻¹ := by
    rw [Real.norm_of_nonneg (by positivity)]
    exact inv_anti₀ hd hx.le
  have ht : ‖L⁻¹‖ ≤ 1 := by
    rw [Real.norm_of_nonneg (by positivity)]
    exact inv_le_one_of_one_le₀ hL
  have hw : ‖x/L‖ ≤ 1 := by
    rw [Real.norm_eq_abs,abs_div,abs_of_pos hp,div_le_iff₀ hp,one_mul]
    exact le_add_of_nonneg_left zero_le_one
  have h := hM (‖u‖⁻¹ • u,(‖u‖ * L^2)⁻¹,L⁻¹,x/L) (by
    rw [Metric.mem_closedBall,dist_zero_right,Prod.norm_def,Prod.norm_def,Prod.norm_def]
    rw [Metric.mem_closedBall,dist_zero_right] at he
    exact max_le he (max_le (hb.trans (le_max_right _ _))
      ((max_le ht hw).trans (le_max_left _ _))))
  rw [scaled_eq,Real.norm_eq_abs] at h
  rw [weight,mul_assoc]
  exact (div_le_iff₀ (by positivity)).mp (le_trans (le_abs_self _) h)

theorem global_upper {δ C : ℝ} (hd : 0 < δ) (hC : 0 < C)
    (h : ∀ u : V, ∀ x : ℝ, 0 < u 3 → ‖u‖*(1+|x|)^2 ≤ δ →
      |residual u x| ≤ C*‖u‖^3*weight x) :
    ∃ ε > 0, ∃ K > 0, ∀ u : V, ∀ x : ℝ, 0 < u 3 → ‖u‖ ≤ ε →
      residual u x ≤ K*‖u‖^3*weight x := by
  obtain ⟨M,hM⟩ := tail_bound hd
  refine ⟨1/3,by norm_num,max C M,hC.trans_le (le_max_left _ _),?_⟩
  intro u x hb hu
  have hw : 0 ≤ weight x := by unfold weight; positivity
  rcases le_or_gt (‖u‖*(1+|x|)^2) δ with hx | hx
  · refine ((le_abs_self _).trans (h u x hb hx)).trans ?_
    gcongr
    exact le_max_left _ _
  unfold residual
  refine (sub_le_sub (sub_le_sub (gain_upper hu hb x) le_rfl) le_rfl).trans ?_
  exact (hM u x hx).trans (by gcongr; exact le_max_right _ _)

end Asymptotics.NIGNormalFit
