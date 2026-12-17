module

public import Asymptotics.Families.SgedFreeMoments
public import Asymptotics.Families.GedMovingGain

set_option linter.style.header false

/-! # SGED recovery in the reported mean chart

Each adjusted endpoint z is an outward displacement on the n scale.
Multiplying the adjusted width by the reciprocal of twice the first
half moment restores the physical width without moving the join.
A hard side keeps its displacement exactly, including at sample contact.

## Deviations

The recovery is deterministic. Feasibility of the support constraints
and the optimizer limit must be checked separately.
-/

@[expose] public section
open Real Filter Topology Set
namespace Asymptotics.SgedFreeMoments
open Rate2EndpointCriterion Twopiece3SgedUniformChart
open GedMovingGain (scaleError scale_deriv scale_zero)

/-- Physical displacement for the first side. Swap z and y and replace
the given fraction w by 1-w to obtain the other displacement. -/
noncomputable def out (n : ℕ) (z y w t : ℝ) :=
  z + w * totalWidth n z y * (n * scaleError (t / n))

variable {n : ℕ} {z y w t : ℝ}

theorem out_zero (h : w * t = 0) : out n z y w t = z := by
  rcases mul_eq_zero.mp h with rfl | rfl <;> simp [out, scale_zero]

theorem out_width (hn : 0 < n) (z y w t : ℝ) :
    totalWidth n (out n z y w t) (out n y z (1-w) t) =
      totalWidth n z y * (2 * halfExt (t/n))⁻¹ := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  unfold out scaleError totalWidth
  generalize (2 * halfExt (t / n))⁻¹ = k
  field_simp
  ring

theorem out_join (hn : 0 < n) (z y w t : ℝ) :
    Rate2EndpointCriterion.join n (out n z y w t) (out n y z (1-w) t) w =
      Rate2EndpointCriterion.join n z y w := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  rw [Rate2EndpointCriterion.join, out_width hn, Rate2EndpointCriterion.join, out, scaleError]
  generalize (2 * halfExt (t / n))⁻¹ = k
  field_simp
  ring

theorem out_mean (hn : 0 < n) (ht : 0 ≤ t) (z y w : ℝ) :
    mean n (out n z y w t) (out n y z (1-w) t) w t = 1/2 + (y-z)/(2*n) := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have h : 0 < halfExt (t/n) := div_pos (Gamma_pos_of_pos (by positivity))
    (mul_pos two_pos (Gamma_pos_of_pos (by positivity)))
  rw [mean, out_join hn, out_width hn, Rate2EndpointCriterion.join, totalWidth]
  field_simp
  ring

theorem out_held (hn : 0 < n) (ht : 0 ≤ t) :
    mean n (out n z y w t) (out n y z (1-w) t) w t = 1/2 ↔ z = y := by
  rw [out_mean hn ht, add_eq_left, div_eq_zero_iff, sub_eq_zero]
  simp [hn.ne', eq_comm]

variable {u : ℕ → ℕ} {l r a b : ℕ → ℝ} {L R P Q T : ℝ}

/-- Recovery commutes with the limit even if the width fraction a
oscillates at zero total temperature b. -/
theorem out_limit (hu : Tendsto u atTop atTop)
    (hl : Tendsto l atTop (𝓝 L)) (hr : Tendsto r atTop (𝓝 R))
    (hb : Tendsto b atTop (𝓝 T))
    (hp : Tendsto (fun j ↦ a j * b j) atTop (𝓝 P)) :
    Tendsto (fun j ↦ out (u j) (l j) (r j) (a j) (b j)) atTop
      (𝓝 (L + eulerMascheroniConstant * P)) := by
  have h := (continuousAt_dslope_same.mpr scale_deriv.differentiableAt).tendsto
  rw [dslope_same, scale_deriv.deriv] at h
  have hs := h.comp (hb.div_atTop (tendsto_natCast_atTop_atTop.comp hu))
  have hv := hl.add ((hs.mul hp).mul (width_limit hu hl hr))
  rw [mul_one] at hv
  apply hv.congr'
  filter_upwards [hu.eventually (eventually_gt_atTop 0)] with j hj
  have hn : 0 < (u j : ℝ) := Nat.cast_pos.mpr hj
  have he := sub_smul_dslope scaleError 0 (b j / u j)
  simp only [smul_eq_mul, scale_zero, sub_zero] at he
  simp only [Function.comp_apply, out]
  rw [← he]
  field_simp

theorem out_report (hu : Tendsto u atTop atTop)
    (hl : Tendsto l atTop (𝓝 L)) (hr : Tendsto r atTop (𝓝 R))
    (hp : Tendsto (fun j ↦ a j * b j) atTop (𝓝 P))
    (hq : Tendsto (fun j ↦ (1 - a j) * b j) atTop (𝓝 Q))
    (ha : ∀ᶠ j in atTop, a j ∈ Icc (0 : ℝ) 1) :
    Tendsto (fun j ↦ report (u j)
      (out (u j) (l j) (r j) (a j) (b j))
      (out (u j) (r j) (l j) (1-a j) (b j)) (a j) (b j)) atTop
      (𝓝 ((R - L) / 2, (L + R) / sqrt 12)) := by
  have hb := total_limit hp hq
  have h := joint hu (out_limit hu hl hr hb hp) (out_limit hu hr hl hb hq) hp hq ha
  rwa [show result (L + eulerMascheroniConstant * P) (R + eulerMascheroniConstant * Q) P Q =
    ((R - L) / 2, (L + R) / sqrt 12) by unfold result; congr 1 <;> ring] at h

end Asymptotics.SgedFreeMoments
