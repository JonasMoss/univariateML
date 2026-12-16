module

public import Asymptotics.Families.EdgeHeldFamilies
import all Asymptotics.Families.EdgeJoinBound
import all Asymptotics.Families.BroadPowerEnvelope
import all Asymptotics.Families.BroadStudent

set_option linter.style.header false

/-! # A common join envelope as shape varies

The power secant is controlled at the original observation by the two
endpoint powers of the shape interval, at the cost of the inverse
relative gap. The Student secant already has a uniform constant bound.

## Deviations

The true shape is fixed and positive. Only the trial shape varies in
the indicated interval. The broad scale is at least one half.
-/

public section

open Real Set MeasureTheory
namespace Asymptotics.ThinEdge

variable {v ρ : ℝ}

theorem power_join_uniform (hv : 0 < v) (hρ : 0 < ρ) :
    ∃ H, Integrable H (halfLaw (power (powerScale v) v) (powerScale v)) ∧
      ∀ u ∈ Icc (v / 2) (2 * v), JoinEnvelope (powPhi u) ρ H := by
  let C := (1 + 2 * v) * (2 : ℝ) ^ (2 * v) / ρ
  have hC : 0 < C := by unfold C; positivity
  let H (x : ℝ) := x ^ (v / 2 - 1) + x ^ (2 * v - 1)
  have hi : Integrable H (halfLaw (power (powerScale v) v) (powerScale v)) :=
    (power_moment_integrable hv (k := v / 2 - 1) (by linarith)).add
      (power_moment_integrable hv (k := 2 * v - 1) (by linarith))
  refine ⟨fun x ↦ C * |H x|,hi.abs.const_mul C,fun u hu ↦ ⟨fun _ ↦ by positivity,?_⟩⟩
  intro x y t b hx ht hty hxy hyx hb
  have hu' := (half_pos hv).trans_le hu.1
  have hb' : 0 < b := by linarith
  have hy := ht.trans_lt hty
  have hp : (y / b) ^ u / y ≤ ((2 : ℝ) ^ (2 * v) * H x) / ρ := by
    calc
      _ ≤ (x / b) ^ u / (ρ * x) :=
        (div_le_div_of_nonneg_right (rpow_le_rpow (by positivity)
          (div_le_div_of_nonneg_right hyx hb'.le) hu'.le) hy.le).trans
            (div_le_div_of_nonneg_left (by positivity) (by positivity) hxy)
      _ = (x / b) ^ (u - 1) / b / ρ := by
        rw [rpow_sub_one (by positivity)]
        field_simp
      _ ≤ _ := div_le_div_of_nonneg_right (first_term hx hb hu' hu) hρ.le
  unfold powPhi
  apply (power_step hu' (div_nonneg ht hb'.le) (div_lt_div_of_pos_right hty hb')).trans
  calc
    _ = (1 + u) * ((y / b) ^ u / y) * (y - t) := by
      rw [rpow_sub_one (by positivity)]
      field_simp
    _ ≤ (1 + 2 * v) * (((2 : ℝ) ^ (2 * v) * H x) / ρ) * (y - t) :=
      mul_le_mul_of_nonneg_right (mul_le_mul (by linarith [hu.2]) hp
        (by positivity) (by positivity)) (sub_nonneg.mpr hty.le)
    _ = _ := by
      rw [abs_of_nonneg (show 0 ≤ H x by unfold H; positivity)]
      unfold C
      ring

theorem student_join_uniform (hv : 0 < v) (_hρ : 0 < ρ) :
    ∃ H, Integrable H (halfLaw (student (studentScale v) v) (studentScale v)) ∧
      ∀ u ∈ Icc (v / 2) (2 * v), JoinEnvelope (stuPhi u) ρ H := by
  let _ := student_probability hv
  let C := (2 * v + 1) / (2 * sqrt (v / 2))
  have hC : 0 < C := by unfold C; positivity
  refine ⟨fun _ ↦ 2 * C,integrable_const _,fun u hu ↦ ⟨fun _ ↦ by positivity,?_⟩⟩
  intro x y t b _ ht hty _ _ hb
  have hb' : 0 < b := by linarith
  have hd := sub_pos.mpr (div_lt_div_of_pos_right hty hb')
  have hs := stuSecant_bound hv hu (div_pos (ht.trans_lt hty) hb') (y / b - t / b)
  rw [secant,ite_eq_right hd.ne',sub_sub_cancel,max_eq_left (div_nonneg ht hb'.le)] at hs
  have h := (div_le_iff₀ hd).mp ((le_abs_self _).trans hs)
  apply h.trans
  change C * (y / b - t / b) ≤ 2 * C * (y - t)
  rw [← sub_div, mul_comm 2 C, mul_assoc]
  exact mul_le_mul_of_nonneg_left ((div_le_iff₀ hb').mpr
    (by nlinarith [mul_nonneg (sub_nonneg.mpr hty.le) (sub_nonneg.mpr hb)])) hC.le

end Asymptotics.ThinEdge
