module

public import Mathlib.MeasureTheory.Integral.Bochner.Set
public import Mathlib.MeasureTheory.Measure.Lebesgue.Basic
public import Mathlib.Analysis.SpecialFunctions.Exp
import Mathlib.MeasureTheory.Group.Integral
import Mathlib.Tactic.Linarith

set_option linter.style.header false

/-! # Strict drift gap at a one-sided edge

Translating the hard step by a signed distance changes the area by that
distance. The inequality for the exponential controls the positive half-line
and the negative half-line contributes a strictly positive loss.

## Deviations

The penalty may be any finite measurable nonnegative function with the stated
integrability. The proof does not require a GB2 formula for the penalty.
-/

@[expose] public section
open Real Set MeasureTheory
namespace Asymptotics.GB2Edge

noncomputable def area (P : ℝ → ℝ) :=
  ∫ z : ℝ, ((Ioi (0:ℝ)).indicator (fun _ ↦ (1:ℝ)) z - exp (-P z))

private noncomputable def step (a : ℝ) := (Ioi a).indicator (1 : ℝ → ℝ)

private theorem step_interval {a b : ℝ} (hab : a ≤ b) :
    Integrable (step a - step b) volume ∧ (∫ z, (step a - step b) z) = b - a := by
  have he : step a - step b = (Ioc a b).indicator (1 : ℝ → ℝ) := by
    ext z
    by_cases h : b < z
    · simp [step, h, hab.trans_lt h, h.not_ge]
    · simp [step, h, le_of_not_gt h, indicator]
  rw [he, integral_indicator_one measurableSet_Ioc, volume_real_Ioc_of_le hab]
  exact ⟨(integrableOn_const (by simp : volume (Ioc a b) ≠ ⊤)).integrable_indicator
    measurableSet_Ioc, rfl⟩

private theorem step_shift (b : ℝ) :
    Integrable (step 0 - step b) volume ∧ (∫ z, (step 0 - step b) z) = b := by
  rcases le_total 0 b with hb|hb
  · simpa using step_interval hb
  obtain ⟨hi,he⟩ := step_interval hb
  rw [← neg_sub (step b), Pi.neg_def, integral_neg, he, neg_sub, sub_zero]
  exact ⟨hi.neg, rfl⟩

theorem area_lt {P : ℝ → ℝ} (_hP : ∀ z, 0 ≤ P z) (_hm : Measurable P)
    (hi : Integrable (fun z : ℝ ↦ ((Ioi (0:ℝ)).indicator (fun _ ↦ (1:ℝ)) z -
      exp (-P z))) volume) (b : ℝ) (hb : IntegrableOn (fun z ↦ P (z-b)) (Ioi 0) volume) :
    b + area P < ∫ z in Ioi 0, P (z-b) := by
  let f (z : ℝ) := step 0 z - exp (-P z)
  let g := (Ioi (0:ℝ)).indicator (fun z ↦ P (z-b))
  let d (z : ℝ) := g z - ((step 0 - step b) z + f (z-b))
  have hneg (z : ℝ) (hz : z ≤ 0) : 0 < d z := by
    have he : step 0 (z-b) = step b z := by simp [step, indicator, sub_pos]
    have hg : g z = 0 := indicator_of_notMem (not_lt.mpr hz : z ∉ Ioi (0:ℝ)) _
    have hs : step 0 z = 0 := indicator_of_notMem (not_lt.mpr hz : z ∉ Ioi (0:ℝ)) _
    simp only [d, f, Pi.sub_apply, hg, hs, he]
    linarith [exp_pos (-P (z-b))]
  have hn : 0 ≤ d := by
    intro z
    rcases le_or_gt z 0 with hz|hz
    · exact (hneg z hz).le
    have he : step 0 (z-b) = step b z := by simp [step, indicator, sub_pos]
    have hg : g z = P (z-b) := indicator_of_mem (mem_Ioi.mpr hz) _
    have hs : step 0 z = 1 := indicator_of_mem (mem_Ioi.mpr hz) _
    change 0 ≤ d z
    simp only [d, f, Pi.sub_apply, hg, hs, he]
    linarith [add_one_le_exp (-P (z-b))]
  have hs : Iic (0:ℝ) ⊆ Function.support d := fun z hz ↦ (hneg z hz).ne'
  obtain ⟨hiS,heS⟩ := step_shift b
  have hiF : Integrable (fun z ↦ f (z-b)) volume := hi.comp_sub_right b
  have hiG : Integrable g volume := hb.integrable_indicator measurableSet_Ioi
  have hd : Integrable d volume := hiG.sub (hiS.add hiF)
  have h := (integral_pos_iff_support_of_nonneg hn hd).mpr
    (lt_of_lt_of_le (by simp : 0 < volume (Iic (0:ℝ))) (measure_mono hs))
  change 0 < ∫ z, (g - ((step 0 - step b) + fun t ↦ f (t-b))) z at h
  rw [integral_sub' hiG (hiS.add hiF), integral_add' hiS hiF, heS,
    integral_sub_right_eq_self f, sub_pos] at h
  unfold g at h
  rw [integral_indicator measurableSet_Ioi] at h
  exact h

theorem area_neg {P : ℝ → ℝ} (hP : ∀ z, 0 ≤ P z) (hm : Measurable P)
    (hi : Integrable (fun z : ℝ ↦ ((Ioi (0:ℝ)).indicator (fun _ ↦ (1:ℝ)) z -
      exp (-P z))) volume) (hz : ∀ z, 0 ≤ z → P z = 0) : area P < 0 := by
  have he : (fun z ↦ P (z-0)) =ᵐ[volume.restrict (Ioi 0)] fun _ ↦ 0 := by
    filter_upwards [ae_restrict_mem measurableSet_Ioi] with z hz'
    rw [sub_zero]
    exact hz z (mem_Ioi.mp hz').le
  have h := area_lt hP hm hi 0 (integrable_zero _ _ _ |>.congr he.symm)
  rwa [zero_add, integral_congr_ae he, integral_zero] at h

end Asymptotics.GB2Edge
end
