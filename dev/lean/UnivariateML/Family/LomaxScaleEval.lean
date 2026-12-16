module

public import UnivariateML.Family.LomaxScale
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The actual Lomax profile at the new rate

Along the integer parameter sequence, the smooth expressions for the
height gap and score agree with the profile of the expanded sample at
rate `1 / w`. The two intermediate coordinates `D` and `Y` scale `Ar` and
`U` by reciprocal factors.
-/

@[expose] public section

namespace UnivariateML.LomaxScale

open Lomax LomaxTwoPoint LomaxExpand Real

noncomputable section

variable {n N : ℕ} {p : Params} {x : Fin n → ℝ} {h b : ℝ}

private theorem avg_log_shift (hn : 0 < n) (hx : ∀ i, 0 < x i) {z : ℝ} (hz : 0 < z) :
    avg (fun i ↦ log (1 + z⁻¹ * x i)) = -log z + avg (fun i ↦ log (x i + z)) := by
  have he (i : Fin n) : log (1 + z⁻¹ * x i) = -log z + log (x i + z) := by
    rw [show 1 + z⁻¹ * x i = z⁻¹ * (x i + z) by field_simp; ring,
      log_mul (inv_ne_zero hz.ne') (add_pos (hx i) hz).ne', log_inv]
  simp only [avg, he, Finset.sum_add_distrib, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  have hn' : 0 < (n : ℝ) := by exact_mod_cast hn
  field_simp

private theorem avg_inv_shift (x : Fin n → ℝ) {z : ℝ} (hz : 0 < z) :
    avg (fun i ↦ (1 + z⁻¹ * x i)⁻¹) = z * avg (fun i ↦ (x i + z)⁻¹) := by
  have he (i : Fin n) : (1 + z⁻¹ * x i)⁻¹ = z * (x i + z)⁻¹ := by
    rw [show 1 + z⁻¹ * x i = z⁻¹ * (x i + z) by field_simp; ring,
      mul_inv, inv_inv]
  simp only [avg, he, ← Finset.mul_sum, mul_div_assoc]

private theorem scaled_Ar (hn : 0 < n) (hx : ∀ i, 0 < x i)
    (he : p.1 = ((N : ℝ) + 1)⁻¹) (hu : 0 < p.2.1) (hb : 0 < b)
    (hc : 0 < c p h) (ht : 0 < tiny p h) (hw : 0 < w p h b) :
    Ar (grow N x (tiny p h)) (w p h b)⁻¹ =
      -log (w p h b) + p.1 * log (tiny p h) + G p x h b := by
  have hobs : log (1 + (w p h b)⁻¹ * tiny p h) =
      -log (w p h b) + (log (tiny p h) + log (1 + p.2.1 * b / c p h)) := by
    have hprod : 1 + (w p h b)⁻¹ * tiny p h =
        (w p h b)⁻¹ * (tiny p h * (1 + p.2.1 * b / c p h)) := by
      apply (mul_right_inj' hw.ne').mp
      rw [mul_add, mul_one, ← mul_assoc, mul_inv_cancel₀ hw.ne', one_mul, ← mul_assoc,
        mul_inv_cancel₀ hw.ne', one_mul]
      unfold w
      ring
    rw [hprod, log_mul (inv_ne_zero hw.ne') (by positivity),
      log_mul ht.ne' (by positivity), log_inv]
  unfold Ar G
  rw [avg_grow hn N x (tiny p h) (fun a ↦ log (1 + (w p h b)⁻¹ * a)),
    ← he, avg_log_shift hn hx hw, hobs]
  ring

private theorem scaled_U (hn : 0 < n) (x : Fin n → ℝ)
    (he : p.1 = ((N : ℝ) + 1)⁻¹) (hu : 0 < p.2.1) (hb : 0 < b)
    (hc : 0 < c p h) (ht : 0 < tiny p h) (hw : 0 < w p h b)
    (hglue : p.1 * expNegInvGlue (p.1 * p.2.1 / (c p h - p.1)) = tiny p h) :
    U (grow N x (tiny p h)) (w p h b)⁻¹ = p.1 * p.2.1 * Y p x h b := by
  have hobs : (1 + (w p h b)⁻¹ * tiny p h)⁻¹ = p.2.1 * b / (p.2.1 * b + c p h) := by
    unfold w
    field_simp
  unfold U Y
  rw [avg_grow hn N x (tiny p h) (fun a ↦ (1 + (w p h b)⁻¹ * a)⁻¹),
    ← he, avg_inv_shift x hw, hobs]
  unfold w
  rw [← hglue]
  ring

private theorem glue_mul (he : 0 < p.1) (hu : 0 < p.2.1)
    (hl : log p.1 = -p.2.1⁻¹) (hc : p.1 < c p h) :
    p.1 * expNegInvGlue (p.1 * p.2.1 / (c p h - p.1)) = tiny p h := by
  have hc' := he.trans hc
  have hd := sub_pos.mpr hc
  rw [tiny, expNegInvGlue, ite_eq_right (not_le.mpr (by positivity)),
    expNegInvGlue, ite_eq_right (not_le.mpr (by positivity))]
  calc
    _ = exp (log p.1 + -(p.1 * p.2.1 / (c p h - p.1))⁻¹) := by
      rw [exp_add, exp_log he]
    _ = _ := by
      rw [hl]
      congr 1
      field_simp
      ring

private theorem scaled_D (he : 0 < p.1) (hu : 0 < p.2.1)
    (hv : p.2.2 = -p.2.1 * log p.2.1) (hc : 0 < c p h) (hb : 0 < b)
    (ht : 0 < tiny p h) (hl : log (tiny p h) = -(p.1 * p.2.1 / c p h)⁻¹)
    (x : Fin n → ℝ) :
    D p x h b = p.1 * p.2.1 * (-log (w p h b) + p.1 * log (tiny p h) + G p x h b) := by
  unfold D
  rw [w, log_div (by positivity) hc.ne', log_mul (by positivity) hb.ne',
    log_mul ht.ne' hu.ne', hl, hv]
  field_simp
  ring

private theorem scaled_gap (he : 0 < p.1) (hu : 0 < p.2.1)
    (hle : log p.1 = -p.2.1⁻¹) (hv : p.2.2 = -p.2.1 * log p.2.1)
    (hl : log (tiny p h) = -(p.1 * p.2.1 / c p h)⁻¹) :
    p.1 * log (tiny p h) = log (p.1 * p.2.1) - h := by
  rw [hl, log_mul he.ne' hu.ne', hle, c, hv]
  field_simp
  ring

private theorem fresh_eq_of_path (hn : 0 < n) (hx : ∀ i, 0 < x i)
    (heN : p.1 = ((N : ℝ) + 1)⁻¹) (he : 0 < p.1) (hu : 0 < p.2.1)
    (hle : log p.1 = -p.2.1⁻¹) (hv : p.2.2 = -p.2.1 * log p.2.1)
    (hb : 0 < b) (hc : p.1 < c p h) :
    fresh p x h b = residual (grow N x (tiny p h)) (w p h b)⁻¹ := by
  have hc' := he.trans hc
  have ht : 0 < tiny p h := expNegInvGlue.pos_of_pos (by positivity)
  have hw : 0 < w p h b := by unfold w; positivity
  have hl : log (tiny p h) = -(p.1 * p.2.1 / c p h)⁻¹ := by
    rw [tiny, expNegInvGlue, ite_eq_right (not_le.mpr (by positivity)), log_exp]
  have hA := scaled_Ar hn hx heN hu hb hc' ht hw
  have hU := scaled_U hn x heN hu hb hc' ht hw (glue_mul he hu hle hc)
  have hD := scaled_D he hu hv hc' hb ht hl x
  rw [← hA] at hD
  have hm : avg (grow N x (tiny p h)) = mean p x h := by
    unfold mean
    rw [heN]
    exact avg_grow hn N x (tiny p h) id
  have hg : ∀ i, 0 < grow N x (tiny p h) i := grow_pos hx ht
  have hsize : 0 < (N + 1) * n := Nat.mul_pos (Nat.succ_pos N) hn
  have hmpos := Lomax.avg_pos hsize hg
  have hApos : 0 < Ar (grow N x (tiny p h)) (w p h b)⁻¹ := by
    apply Lomax.avg_pos hsize
    intro i
    exact log_pos (lt_add_of_pos_right _ (mul_pos (inv_pos.mpr hw) (hg i)))
  unfold fresh residual F
  apply Prod.ext
  · dsimp
    rw [hD, log_mul (mul_pos he hu).ne' hApos.ne',
      log_mul (inv_ne_zero hw.ne') hmpos.ne', log_inv, hm, hA, scaled_gap he hu hle hv hl]
    ring
  · dsimp
    rw [hU, hD]
    ring

/-- On the integer sequence, the new peak coordinates compute exactly the
profile gap and rescaled score on the expanded sample. -/
theorem fresh_eq {n N : ℕ} (hn : 0 < n) (hN : 0 < N) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (h b : ℝ) (hb : 0 < b) (hc : (path N).1 < c (path N) h) :
    fresh (path N) x h b = residual (grow N x (tiny (path N) h)) (w (path N) h b)⁻¹ := by
  have hL : 0 < log ((N : ℝ) + 1) := log_pos (lt_add_of_pos_left _ (by positivity))
  refine fresh_eq_of_path hn hx rfl ?_ ?_ ?_ ?_ hb hc
  · dsimp [path]
    positivity
  · exact inv_pos.mpr hL
  · simp [path]
  · simp [path]

end

end UnivariateML.LomaxScale
