module

public import Asymptotics.Families.FKMLRegularBartlett
import all Asymptotics.Families.FKMLRegularBartlett
import all Asymptotics.Families.FKMLRegularExpansion
import all Asymptotics.Families.FKMLRegularInverse
import all Asymptotics.Families.FKMLRegularTaylor
import Mathlib.Tactic

set_option linter.style.header false

/-!
# The regular endpoint term in mixed FKML information

## Deviations
Issue #114. At the right end the transport estimate uses the strict
half condition only on the right shape. The left shape may be fractional or at contact.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLRegular

variable {q : Chart} {p s : ℝ} (hs : 0 < q.1.2)
    (ha : q.2.1 ∈ Icc (1 / 2 : ℝ) 1) (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
include hs ha hb

private theorem right_flux_bound (hp : p ∈ Ioo (0 : ℝ) 1) (hpos : 0 < s)
    (hr : Ready q.2.1 q.2.2 p s)
    (hi : ∀ h : ScoreSpace, ‖h‖ ≤ s → inverseAt q h p (1 * (‖h‖ / s))) (v : ScoreSpace) :
    |flux q v p| ≤ 2 * (17 * (‖v‖ / s) ^ 2 * min p (1 - p)) := by
  have hA := (transport_local hs hp).1
  have hc : Tendsto (fun t : ℝ ↦ (t • v, p)) (𝓝 0) (𝓝 ((0 : ScoreSpace), p)) := by
    simpa using (show Continuous (fun t : ℝ ↦ (t • v, p)) by fun_prop).tendsto 0
  refine curvature_bound (f := fun t : ℝ ↦ transport q (t • v, p)) ?_
    (line_deriv (analytic_direction hA (v, 0)) v) ?_
  · filter_upwards [hc.eventually ((isOpen_analyticAt ℝ (transport q)).mem_nhds hA)] with t ht
    have hd : HasDerivAt (fun r : ℝ ↦ r • v) v t :=
      ((hasDerivAt_id' t).smul_const v).congr_deriv (by simp)
    exact ht.differentiableAt.hasFDerivAt.comp_hasDerivAt t (hd.prodMk (hasDerivAt_const t p))
  have hlim : Tendsto (fun t : ℝ ↦ ‖t • v‖ / s) (𝓝 0) (𝓝 0) := by
    simpa using (show Continuous (fun t : ℝ ↦ ‖t • v‖ / s) by fun_prop).tendsto 0
  filter_upwards [hlim.eventually_lt_const (by norm_num : (0 : ℝ) < 1 / 100)] with t ht
  let h := t • v
  have he : ‖h‖ / s ≤ 1 / 100 := ht.le
  have hv := hi h ((div_le_one hpos).mp (by linarith))
  rw [one_mul] at hv
  obtain ⟨u, hu, heq, hl, hr'⟩ := hv
  have aux (z : ℝ) (hz : s * z ≤ 1) : ‖h‖ * z ≤ ‖h‖ / s := by
    rw [le_div_iff₀ hpos]
    linarith only [mul_le_mul_of_nonneg_left hz (norm_nonneg h)]
  have hd : ‖h‖ * drift q.2.1 q.2.2 p ≤ ‖h‖ / s * min p (1 - p) * slopeQ q.2.1 q.2.2 p := by
    rw [div_mul_eq_mul_div, div_mul_eq_mul_div, le_div_iff₀ hpos]
    linarith only [mul_le_mul_of_nonneg_left hr.2.2 (norm_nonneg h)]
  have hab {z : ℝ} (hz : z ∈ Icc (-1 : ℝ) 1) : |z - 1| ≤ 2 := by
    rw [abs_le]; constructor <;> linarith [hz.1, hz.2]
  have ht' : trial q.2.1 q.2.2 (h 0) (h 1) (h 2) (h 3) u = quantile q.2.1 q.2.2 p := by
    apply mul_left_cancel₀ hs.ne'
    simp only [physical, move] at heq
    unfold trial quantile
    linarith only [heq]
  have H := inverse_error hp hu (hab ⟨by linarith [ha.1], ha.2⟩)
    (hab ⟨hb.1, by linarith [hb.2]⟩) ht' hl hr' (aux _ hr.1) (aux _ hr.2.1) he hd
  have hspeed : speed q.2.1 q.2.2 p h = t * speed q.2.1 q.2.2 p v := by
    simp [speed, h]
    ring
  rw [zero_smul, transport_eq (z := (t • v, p)) hs hu heq, (transport_local hs hp).2.1,
    transport_speed hs hp]
  rw [hspeed, mul_assoc] at H
  refine H.trans_eq ?_
  rw [show h = t • v from rfl, norm_smul, Real.norm_eq_abs, div_pow, mul_pow, sq_abs]
  ring

theorem mixed_flux_right_contact (v : ScoreSpace) :
    Tendsto (flux q v) (𝓝[<] 1) (𝓝 0) := by
  obtain ⟨c, hc, hc'⟩ := exists_between (max_lt (by norm_num : (0 : ℝ) < 1 / 2) hb.2)
  obtain ⟨hc0, hcb⟩ := max_lt_iff.mp hc
  have hr := (ready_left q.2.1 hc0 hcb).and
    (inverse_right (q := q) (by linarith [hb.2]) hc0 hcb zero_lt_one)
  let B (t : ℝ) := 34 * ‖v‖ ^ 2 * t ^ (1 - (c + c))
  have ht : Tendsto B (𝓝[>] 0) (𝓝 0) := by
    simpa [B] using (power_zero (show 0 < 1 - (c + c) by linarith)).const_mul (34 * ‖v‖ ^ 2)
  have hbnd (t : ℝ) (ht0 : 0 < t) (w : ℝ) (hw : w ≤ t) :
      2 * (17 * (‖v‖ / t ^ c) ^ 2 * w) ≤ B t := by
    unfold B
    rw [rpow_sub ht0, rpow_one, rpow_add ht0, div_pow, ← sq]
    field_simp
    nlinarith only [mul_le_mul_of_nonneg_left hw (sq_nonneg ‖v‖)]
  have hi : ∀ᶠ p : ℝ in 𝓝[>] 0, p ∈ Ioo (0 : ℝ) 1 :=
    Ioo_mem_nhdsGT zero_lt_one
  have hf : Tendsto (fun t : ℝ ↦ 1 - t) (𝓝[<] 1) (𝓝[>] 0) := by
    rw [tendsto_nhdsWithin_iff]; constructor
    · simpa using ((show Continuous (fun t : ℝ ↦ 1 - t) by fun_prop).continuousAt
        (x := 1)).continuousWithinAt (s := Iio 1) |>.tendsto
    · filter_upwards [self_mem_nhdsWithin] with t h using sub_pos.mpr h
  apply squeeze_zero_norm' _ (ht.comp hf)
  filter_upwards [hf.eventually hi, hf.eventually hr] with t h h'
  have h₁ := h'.1.reflect
  have h₂ := h'.2
  rw [sub_sub_cancel] at h₁ h₂
  rw [Real.norm_eq_abs]
  exact (right_flux_bound hs ha hb (p := t) ⟨by linarith [h.2], by linarith [h.1]⟩
    (rpow_pos_of_pos h.1 _) h₁ h₂ v).trans (hbnd _ h.1 _ (min_le_right _ _))

omit ha hb in
theorem mixed_flux_right_closed (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (v : ScoreSpace) :
    Tendsto (flux q v) (𝓝[<] 1) (𝓝 0) :=
  mixed_flux_right_contact hs ⟨ht.1, ht.2.le⟩ hr v

omit ha hb in
theorem mixed_flux_right (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (v : ScoreSpace) :
    Tendsto (flux q v) (𝓝[<] 1) (𝓝 0) :=
  mixed_flux_right_closed hs ⟨ht.1.le, ht.2⟩ hr v

end Asymptotics.FKMLRegular
