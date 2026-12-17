module

public import Asymptotics.Families.GedMovingGain

set_option linter.style.header false

/-! # A free SGED edge with possibly vanishing temperature

A zero side width or zero total temperature imposes a support constraint.
Bernoulli's inequality at the first mark forces that same constraint
in every bounded-penalty limit. At contact we only get a lower bound
on the penalty. Moving the endpoint to sample contact recovers zero.

## Deviations

Pathwise on the marked uniform coupling. The single-edge result
does not assume that either width or temperature stays away from zero.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.SgedFree
open BhattRace BhattExperiment Rate2EndpointCriterion

def covers (w : Path) (b : Bool) (n : ℕ) (r d t : ℝ) : Prop :=
  r * t = 0 → 0 ≤ start false w n b + d

noncomputable def cost (w : Path) (b : Bool) (n : ℕ) (r W d t : ℝ) :=
  if r * t = 0 then 0 else GedMoving.sample w b n (r*W) d t

noncomputable def penalty (w : Path) (b : Bool) (D p : ℝ) :=
  if p = 0 then 0 else GedMoving.limit w b D p

theorem nonneg (w : Path) (b : Bool) (n : ℕ) (r W d t : ℝ) :
    0 ≤ cost w b n r W d t := by
  unfold cost GedMoving.sample
  split
  · exact le_rfl
  · exact Finset.sum_nonneg fun _ _ ↦ GedMoving.power_nonneg _ _ _ _ _

variable {w : Path} {b : Bool} {n : ℕ}

/-- A bounded penalty controls the inward displacement even at a vanishing side. -/
theorem contact (hw : Good w) (hn : BhattSigns.first w.1 b < n)
    {r W d t : ℝ} (hr : 0 ≤ r) (hW : 0 < W) (ht : t ∈ Icc (0 : ℝ) n)
    (hc : covers w b n r d t) :
    0 ≤ start false w n b + d + r * W * t * cost w b n r W d t := by
  by_cases hz : r * t = 0
  · simpa [cost, hz] using hc hz
  have hr' := hr.lt_of_ne (Ne.symm (left_ne_zero_of_mul hz))
  have ht' := ht.1.lt_of_ne (Ne.symm (right_ne_zero_of_mul hz))
  have hn' := ht'.trans_le ht.2
  have ha := mul_pos hr' hW
  have he : 1 - (start false w n b + d) / (n * (r*W)) ≤
      max (1 - (start false w n b + d) / (n * (r*W))) 0 := le_max_left _ _
  have h := one_add_mul_self_le_rpow_one_add
    (show -1 ≤ max (1 - (start false w n b + d) / (n * (r*W))) 0 - 1 by
      linarith only [le_max_right (1 - (start false w n b + d) / (n * (r*W))) 0])
    ((one_le_div ht').mpr ht.2)
  rw [add_sub_cancel] at h
  have hfirst : edgePower n (r*W) d t (start false w n b) ≤ cost w b n r W d t := by
    rw [cost, ite_eq_right hz, GedMoving.sample, ← GedMoving.first_mark hw n b]
    exact Finset.single_le_sum (fun _ _ ↦ GedMoving.power_nonneg _ _ _ _ _)
      (Finset.mem_range.mpr hn)
  have h' := h.trans hfirst
  have h'' := mul_le_mul_of_nonneg_left (sub_le_sub_right he 1) (div_pos hn' ht').le
  have heq : (n:ℝ) / t * (1 - (start false w n b + d) / (n * (r*W)) - 1) =
      -(start false w n b + d) / (r*W*t) := by field_simp; ring
  rw [heq] at h''
  have := (div_le_iff₀ (mul_pos ha ht')).mp (h''.trans (by linarith only [h'] :
    (n:ℝ)/t * (max (1 - (start false w n b + d) / (n * (r*W))) 0 - 1) ≤
      cost w b n r W d t))
  linarith only [this]

variable {u : ℕ → ℕ} {r W d t : ℕ → ℝ} {R D T : ℝ}

theorem contact_limit (hw : Good w) (hu : Tendsto u atTop atTop)
    (hr : Tendsto r atTop (𝓝 R)) (hW : Tendsto W atTop (𝓝 1))
    (hd : Tendsto d atTop (𝓝 D)) (ht : Tendsto t atTop (𝓝 T))
    (hf : ∀ᶠ j in atTop, 0 ≤ r j ∧ 0 < W j ∧ t j ∈ Icc (0 : ℝ) (u j) ∧
      covers w b (u j) (r j) (d j) (t j))
    {C : ℝ} (hC : ∀ᶠ j in atTop, cost w b (u j) (r j) (W j) (d j) (t j) ≤ C)
    (hz : R * T = 0) : 0 ≤ base false w b + D := by
  have h := (((start_limit hw false b).comp hu).add hd).add
    (((hr.mul hW).mul ht).mul_const C)
  rw [mul_one, hz, zero_mul, add_zero] at h
  apply ge_of_tendsto h
  filter_upwards [hu.eventually (eventually_gt_atTop (BhattSigns.first w.1 b)), hf, hC]
    with j hn hj hbound
  exact (contact hw hn hj.1 hj.2.1 hj.2.2.1 hj.2.2.2).trans
    (add_le_add_right (mul_le_mul_of_nonneg_left hbound
      (mul_nonneg (mul_nonneg hj.1 hj.2.1.le) hj.2.2.1.1)) _)

/-- Keep the moving penalty on soft limiting sides and discard it on hard ones. -/
theorem lower (hw : Good w) (b : Bool) (hu : Tendsto u atTop atTop)
    (hr : Tendsto r atTop (𝓝 R)) (hW : Tendsto W atTop (𝓝 1))
    (hd : Tendsto d atTop (𝓝 D)) (ht : Tendsto t atTop (𝓝 T))
    (hR : 0 ≤ R) (hT : 0 ≤ T) :
    ∃ v : ℕ → ℝ, Tendsto v atTop (𝓝 (penalty w b D (R*T))) ∧
      (∀ j, v j ≤ cost w b (u j) (r j) (W j) (d j) (t j)) ∧
      (∀ᶠ j in atTop, (R*T = 0 → r j * t j = 0) →
        v j = cost w b (u j) (r j) (W j) (d j) (t j)) := by
  unfold penalty
  split
  · refine ⟨fun _ ↦ 0, tendsto_const_nhds, fun _ ↦ nonneg .., ?_⟩
    rename_i hz
    exact Eventually.of_forall fun j h ↦ (ite_eq_left (h hz)).symm
  · rename_i hz
    have hr' := hR.lt_of_ne (Ne.symm (left_ne_zero_of_mul hz))
    have ht' := hT.lt_of_ne (Ne.symm (right_ne_zero_of_mul hz))
    have ha := hr.mul hW
    rw [mul_one] at ha
    refine ⟨_, ?_, fun j ↦ le_refl (cost w b (u j) (r j) (W j) (d j) (t j)),
      Eventually.of_forall fun _ _ ↦ rfl⟩
    apply (GedMoving.moving hw b hu ha hd ht hr' ht').congr'
    filter_upwards [(hr.mul ht).eventually_ne hz] with j hj
    exact (ite_eq_right hj).symm

end Asymptotics.SgedFree
