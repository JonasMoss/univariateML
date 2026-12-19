module

public import Asymptotics.Families.GB2CubicCovariance
import all Asymptotics.Families.GB2CubicKernel
public import Mathlib.Analysis.InnerProductSpace.PiL2

set_option linter.style.header false

/-! # The moving GB2 layer on a common location and width scale

Use a fixed rectangle with both coordinates in units of the largest
allowed smoothing width. The increments have an integrable exponential
envelope in the rescaled observation, even when a join crosses it.

## Deviations

The rectangle includes zero width. The sharp log density itself is
separate from this smoothing term.
-/

@[expose] public section
open Real Set Metric MeasureTheory
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoMoment
noncomputable section

abbrev Plane := EuclideanSpace ℝ (Fin 2)
def pair (m u : ℝ) : Plane := WithLp.toLp 2 ![m,u]
def rectangle : Set Plane := (fun p : ℝ × ℝ ↦ pair p.1 p.2) '' (Icc (-1) 1 ×ˢ Icc 0 1)
abbrev Box := ↥rectangle

theorem compact_rectangle : IsCompact rectangle := by
  apply (isCompact_Icc.prod isCompact_Icc).image
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
    (f := fun p : ℝ × ℝ ↦ ![p.1, p.2])
  apply continuous_pi
  intro i
  fin_cases i
  · exact continuous_fst
  · exact continuous_snd

def point (m u : ℝ) (hm : |m| ≤ 1) (hu : u ∈ Icc 0 1) : Box :=
  ⟨pair m u, ⟨(m,u), ⟨abs_le.mp hm, hu⟩, rfl⟩⟩

def loc (p : Box) := p.val 0
def wid (p : Box) := p.val 1

theorem box_bounds (p : Box) : |loc p| ≤ 1 ∧ wid p ∈ Icc 0 1 := by
  rcases p with ⟨_, ⟨⟨m,u⟩, ⟨hm,hu⟩, rfl⟩⟩
  exact ⟨abs_le.mpr hm, hu⟩

theorem point_dist {m z u : ℝ} (hm : |m| ≤ 1) (hz : |z| ≤ 1) (hu : u ∈ Icc 0 1) :
    dist (point m u hm hu) (point z u hz hu) = |m-z| := by
  change dist (pair m u) (pair z u) = _
  rw [dist_eq_norm, EuclideanSpace.norm_eq, Fin.sum_univ_two]
  simp [pair, Real.norm_eq_abs, Real.sqrt_sq_eq_abs]

private theorem away {m : ℝ} (hm : |m| ≤ 1) (x : ℝ) :
    exp (-|x-m|/2) ≤ exp 1 * exp (-|x|/2) := by
  rw [← exp_add]
  apply exp_le_exp.mpr
  linarith [abs_sub_abs_le_abs_sub x m, le_abs_self (|x|-|m|)]

private theorem shift_one {m z u : ℝ} (hm : |m| ≤ 1) (hu : u ∈ Icc 0 1)
    (x : ℝ) (h : |x - m| ≤ |x - z|) :
    |layer u (x-m) - layer u (x-z)| ≤ |m-z| * (exp 1 * exp (-|x|/2)) := by
  rcases hu.1.eq_or_lt with he|hp
  · subst u; simp only [layer_zero, sub_self, abs_zero]; positivity
  have hc : layer u (x-z) ≤ layer u (x-m) := by
    unfold layer kernel
    rw [abs_div, abs_div]
    exact mul_le_mul_of_nonneg_left (log_le_log (by positivity) (by gcongr)) hp.le
  rw [abs_of_nonneg (sub_nonneg.mpr hc)]
  have hh := mul_le_mul_of_nonneg_left
    (soft_diff (div_le_div_of_nonneg_right h hp.le)) hp.le
  unfold layer kernel
  rw [abs_div, abs_div, abs_of_pos hp, ← mul_sub]
  refine hh.trans ?_
  rw [show u * (exp (-(|x-m|/u)) * (|x-z|/u-|x-m|/u)) =
    (|x-z|-|x-m|) * exp (-(|x-m|/u)) by field_simp]
  have hd : |x-z|-|x-m| ≤ |m-z| := by
    simpa only [sub_sub_sub_cancel_left] using abs_sub_abs_le_abs_sub (x-z) (x-m)
  refine mul_le_mul hd (le_trans ?_ (away hm x)) (exp_pos _).le (abs_nonneg _)
  rw [neg_div]
  exact exp_le_exp.mpr (neg_le_neg (div_le_div_of_nonneg_left
    (abs_nonneg _) hp (hu.2.trans (by norm_num))))

def profile (p : Box) (x : ℝ) := layer (wid p) (x - loc p)
def lip : ℝ := 3 * exp 1

theorem lip_pos : 0 < lip := by unfold lip; positivity

theorem profile_diff (p q : Box) (x : ℝ) :
    |profile p x - profile q x| ≤ lip * dist p q * exp (-|x|/2) := by
  obtain ⟨hm,hu⟩ := box_bounds p
  obtain ⟨hz,hv⟩ := box_bounds q
  have hl : |loc p - loc q| ≤ dist p q := PiLp.dist_apply_le p.val q.val 0
  have hw : |wid p - wid q| ≤ dist p q := PiLp.dist_apply_le p.val q.val 1
  have h₁ : |layer (wid p) (x-loc p) - layer (wid p) (x-loc q)| ≤
      dist p q * (exp 1 * exp (-|x|/2)) := by
    refine le_trans ?_ (mul_le_mul_of_nonneg_right hl (by positivity))
    rcases le_total |x-loc p| |x-loc q| with h|h
    · exact shift_one hm hu x h
    · rw [abs_sub_comm, abs_sub_comm (loc p)]
      exact shift_one hz hu x h
  have h₂ := layer_increment hu.1 hv.1 hu.2 hv.2 (x-loc q)
  rw [mul_one] at h₂
  have h₃ := h₂.trans (mul_le_mul hw (mul_le_mul_of_nonneg_left (away hz x)
    (by norm_num : (0:ℝ) ≤ 2)) (by positivity) dist_nonneg)
  exact (abs_sub_le _ _ _).trans ((add_le_add h₁ h₃).trans_eq (by unfold lip; ring))

end
end Asymptotics.GB2Cubic
end
