module

public import Asymptotics.Families.FKMLContactProfileUniform
public import Asymptotics.Families.FKMLContactLeftArgmax
import Mathlib.Tactic

set_option linter.style.header false

/-! # Preserving a strict derivative bound under relative error -/

public section
noncomputable section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.FKMLContact

theorem profile_sign_extra {M k B c X Y U z r σ : ℝ} (hc : 0 < c)
    (hk : k ∈ Ioc (0:ℝ) (1/2)) (hsmall : k*(1+B)+M ≤ c/4)
    (hr : 0 < r) (hs : σ ∈ Icc (1/2:ℝ) 2)
    (hy : |Y/r| ≤ B) (hu : |U-X| ≤ k*(r+|X-Y|)+M*r)
    (hx : c*|z| ≤ z*(X/r)) :
    c/8*r*|z| ≤ z*(U/σ) := by
  have hs' : 0 < σ := by linarith [hs.1]
  rw [abs_div,abs_of_pos hr,div_le_iff₀ hr] at hy
  rw [← mul_div_assoc,le_div_iff₀ hr] at hx
  rw [← mul_div_assoc,le_div_iff₀ hs']
  have hX : 0 ≤ z*X := (by positivity : 0 ≤ c*|z| *r).trans hx
  have h₁ := (abs_le.mp (show |z*U-z*X| ≤
      |z| *(k*(r+(|X|+B*r))+M*r) by
    rw [← mul_sub,abs_mul]
    exact mul_le_mul_of_nonneg_left (hu.trans (add_le_add (mul_le_mul_of_nonneg_left
      (add_le_add le_rfl ((abs_sub _ _).trans (add_le_add le_rfl hy))) hk.1.le) le_rfl))
      (abs_nonneg _))).1
  have h₂ := mul_le_mul_of_nonneg_right hsmall (mul_nonneg (abs_nonneg z) hr.le)
  have h₃ := mul_le_mul_of_nonneg_right hk.2 hX
  have h₄ : k*(z*X) = k*(|z| *|X|) := by rw [← abs_mul,abs_of_nonneg hX]
  have h₅ := mul_le_mul_of_nonneg_left hs.2 (by positivity : 0 ≤ c/8*r*|z|)
  linarith only [hx,h₁,h₂,h₃,h₄,h₅]

theorem profile_sign {k B c X Y U z r σ : ℝ} (hc : 0 < c)
    (hk : k ∈ Ioc (0:ℝ) (1/2)) (hsmall : k*(1+B) ≤ c/4)
    (hr : 0 < r) (hs : σ ∈ Icc (1/2:ℝ) 2)
    (hy : |Y/r| ≤ B) (hu : |U-X| ≤ k*(r+|X-Y|))
    (hx : c*|z| ≤ z*(X/r)) :
    c/8*r*|z| ≤ z*(U/σ) := by
  exact profile_sign_extra (M:=0) hc hk (by rwa [add_zero]) hr hs hy
    (by rwa [zero_mul,add_zero]) hx

end Asymptotics.FKMLContact
