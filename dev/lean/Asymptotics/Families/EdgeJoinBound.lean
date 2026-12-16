module

public import Asymptotics.Families.BroadExpansion
public import Asymptotics.Families.BroadPowerEnvelope
public import Asymptotics.Families.BroadStudent
import all Asymptotics.Families.BroadPower
import all Asymptotics.Families.BroadStudent

set_option linter.style.header false

/-! # Moving a broad-side join past the first depth

Already clipped observations contribute nothing to the change. For a
remaining observation the residual at the first depth is a positive
fraction of the observation. A secant starting at this residual controls
even a displacement that clips the observation completely. For power
losses below shape one the derivative at the new residual need not be
bounded.

## Deviations

The deterministic comparison assumes a relative gap after the first
mark and a bound on the sum of the envelope. The exponent is fixed and
the broad scale is at least one half.
-/

@[expose] public section

open Real Set MeasureTheory
namespace Asymptotics.ThinEdge

/-- Control secants from a residual at least a fraction `ρ` of the
observation down to any smaller nonnegative residual. -/
structure JoinEnvelope (φ : ℝ → ℝ) (ρ : ℝ) (H : ℝ → ℝ) : Prop where
  nonneg : ∀ x, 0 ≤ H x
  bound_loss : ∀ {x y t b : ℝ}, 0 < x → 0 ≤ t → t < y → ρ * x ≤ y → y ≤ x →
    1 / 2 ≤ b → φ (y / b) - φ (t / b) ≤ H x * (y - t)

variable {φ H : ℝ → ℝ} {ρ v : ℝ}

private theorem JoinEnvelope.pointwise (h : JoinEnvelope φ ρ H)
    {x d y r : ℝ} (hx : 0 < x) (hy : 0 ≤ y) (hd : y < d) (hr : 1 / 2 ≤ exp r)
    (hgap : x ≤ y ∨ ρ * x ≤ x - y) :
    broadGain φ x d r - broadGain φ x y r ≤ H x * (d - y) := by
  have hpos := h.nonneg x
  have he : broadGain φ x d r - broadGain φ x y r =
      φ (max (x - y) 0 / exp r) - φ (max (x - d) 0 / exp r) := by unfold broadGain; ring
  rw [he]
  by_cases hxy : x ≤ y
  · rw [max_eq_right (sub_nonpos.mpr hxy), max_eq_right (sub_nonpos.mpr (hxy.trans hd.le)),
      sub_self]
    exact mul_nonneg hpos (sub_nonneg.mpr hd.le)
  have hxy' := lt_of_not_ge hxy
  rw [max_eq_left (sub_nonneg.mpr hxy'.le)]
  have ht : max (x - d) 0 < x - y := max_lt (by linarith) (sub_pos.mpr hxy')
  apply (h.bound_loss hx (le_max_right _ _) ht (hgap.resolve_left hxy)
    (sub_le_self _ hy) hr).trans
  exact mul_le_mul_of_nonneg_left (by linarith [le_max_left (x - d) 0]) hpos

/-- At a scaled first depth `Y`, the same deterministic coefficient
controls every join `D`, with no upper cutoff on the displacement. -/
theorem JoinEnvelope.bound (h : JoinEnvelope φ ρ H)
    {n : ℕ} {x : Fin n → ℝ} {c Y r K : ℝ}
    (hn : 0 < n) (hc : 0 < c) (hx : ∀ i, 0 < x i) (hy : 0 ≤ Y) (hr : 1 / 2 ≤ exp r)
    (hgap : ∀ i, x i ≤ Y / (n * c) ∨ ρ * x i ≤ x i - Y / (n * c))
    (havg : ∑ i, H (x i) ≤ n * c * K) (D : ℝ) :
    (∑ i, broadGain φ (x i) (D / (n * c)) r) -
      (∑ i, broadGain φ (x i) (min D Y / (n * c)) r) ≤ K * max (D - Y) 0 := by
  rcases le_or_gt D Y with hd | hd
  · rw [min_eq_left hd, max_eq_right (sub_nonpos.mpr hd), sub_self, mul_zero]
  have hnc : 0 < (n : ℝ) * c := by positivity
  have hlt := div_lt_div_of_pos_right hd hnc
  rw [min_eq_right hd.le, max_eq_left (sub_nonneg.mpr hd.le), ← Finset.sum_sub_distrib]
  apply (Finset.sum_le_sum fun i _ ↦ h.pointwise (hx i) (div_nonneg hy hnc.le) hlt hr
    (hgap i)).trans
  rw [← Finset.sum_mul]
  apply (mul_le_mul_of_nonneg_right havg (sub_nonneg.mpr hlt.le)).trans_eq
  field_simp

private theorem power_step {y t : ℝ} (hv : 0 < v) (ht : 0 ≤ t) (hty : t < y) :
    y ^ v - t ^ v ≤ (1 + v) * y ^ (v - 1) * (y - t) := by
  have hy := ht.trans_lt hty
  rcases le_total v 1 with h|h
  · apply (small_power_diff ht hty h).trans
    exact mul_le_mul_of_nonneg_right (le_mul_of_one_le_left (by positivity) (by linarith))
      (sub_nonneg.mpr hty.le)
  obtain ⟨u,hu,he⟩ := exists_hasDerivAt_eq_slope (powPhi v) (powGrad v) hty
    (continuous_id.rpow_const (fun _ ↦ Or.inr hv.le)).continuousOn
    (fun u hu ↦ power_smooth.deriv v hv u (ht.trans_lt hu.1))
  apply (div_le_iff₀ (sub_pos.mpr hty)).mp
  rw [← show powGrad v u = (y ^ v - t ^ v) / (y - t) from he, powGrad]
  exact mul_le_mul (by linarith) (Real.rpow_le_rpow (ht.trans hu.1.le) hu.2.le
    (sub_nonneg.mpr h)) (rpow_nonneg (ht.trans hu.1.le) _) (by positivity)

theorem power_join_envelope (hv : 0 < v) (hρ : 0 < ρ) :
    ∃ H, Integrable H (halfLaw (power (powerScale v) v) (powerScale v)) ∧
      JoinEnvelope (powPhi v) ρ H := by
  let C := (1 + v) * (2 : ℝ) ^ v / ρ
  have hC : 0 < C := by unfold C; positivity
  refine ⟨fun x ↦ C * |x ^ (v - 1)|,
    (power_moment_integrable hv (k := v - 1) (by linarith)).abs.const_mul C,
    fun _ ↦ by positivity, ?_⟩
  intro x y t b hx ht hty hxy hyx hb
  have hb' : 0 < b := by linarith
  have hy := ht.trans_lt hty
  have hpow : (y / b) ^ v / y ≤ (2 * x) ^ v / (ρ * x) := by
    have hz : y / b ≤ 2 * x := (div_le_iff₀ hb').mpr (by nlinarith)
    apply (div_le_div_of_nonneg_right (rpow_le_rpow (by positivity) hz hv.le) hy.le).trans
    exact div_le_div_of_nonneg_left (by positivity) (by positivity) hxy
  unfold powPhi
  apply (power_step hv (div_nonneg ht hb'.le) (div_lt_div_of_pos_right hty hb')).trans
  calc
    _ = (1 + v) * ((y / b) ^ v / y) * (y - t) := by
      rw [rpow_sub_one (by positivity)]
      field_simp
    _ ≤ (1 + v) * ((2 * x) ^ v / (ρ * x)) * (y - t) :=
      mul_le_mul_of_nonneg_right (mul_le_mul_of_nonneg_left hpow (by positivity))
        (sub_nonneg.mpr hty.le)
    _ = _ := by
      rw [mul_rpow (by norm_num) hx.le, abs_of_pos (by positivity : 0 < x ^ (v - 1)),
        rpow_sub_one hx.ne']
      unfold C
      field_simp

theorem student_join_envelope (hv : 0 < v) (_hρ : 0 < ρ) :
    ∃ H, Integrable H (halfLaw (student (studentScale v) v) (studentScale v)) ∧
      JoinEnvelope (stuPhi v) ρ H := by
  let _ := student_probability hv
  let C := (2 * v + 1) / (2 * sqrt (v / 2))
  have hC : 0 < C := by unfold C; positivity
  refine ⟨fun _ ↦ 2 * C,integrable_const _,fun _ ↦ by positivity,?_⟩
  intro x y t b _ ht hty _ _ hb
  have hb' : 0 < b := by linarith
  have h := (convex_univ : Convex ℝ (univ : Set ℝ)).norm_image_sub_le_of_norm_hasDerivWithin_le
    (f := stuPhi v) (f' := stuGrad v) (C := C)
    (fun u _ ↦ (stuPhi_deriv hv u).hasDerivWithinAt)
    (fun u _ ↦ by simpa only [Real.norm_eq_abs] using
      stuGrad_bound hv (show v ∈ Icc (v / 2) (2 * v) from ⟨by linarith, by linarith⟩) u)
    (mem_univ (t / b)) (mem_univ (y / b))
  rw [Real.norm_eq_abs,Real.norm_eq_abs,abs_of_pos (sub_pos.mpr (div_lt_div_of_pos_right
    hty hb')),← sub_div] at h
  apply ((le_abs_self _).trans h).trans
  rw [mul_assoc, mul_comm 2, mul_assoc]
  exact mul_le_mul_of_nonneg_left ((div_le_iff₀ hb').mpr
    (by nlinarith [mul_nonneg (sub_nonneg.mpr hty.le) (sub_nonneg.mpr hb)])) hC.le

end Asymptotics.ThinEdge
