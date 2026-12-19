module

public import Asymptotics.Families.GB2EdgeGain

set_option linter.style.header false

/-! # Profiling the double Pareto join in the one-sided GB2 limit

At fixed contact the penalty is the sum of positive overshoots divided by
the width. The best width is the square root of this sum. The first
overshoot alone forces a winning width to be at least two. The gain and
width then determine the contact even if the join lies on a mark.

## Deviations

The result concerns the limiting gain on a strictly increasing arrival
path satisfying the strong law. Only the double Pareto axis is profiled.
-/

@[expose] public section
open Real
namespace Asymptotics.GB2Edge
noncomputable section

variable {E : ℕ → ℝ} {p q : Trial}

def overshoots (E : ℕ → ℝ) (d : ℝ) :=
  ∑' i, max (d - (E i - E 0)) 0

theorem contact_le_overshoots (h : Arrival E) (d : ℝ) : d ≤ overshoots E d := by
  have hs : Summable (fun i ↦ max (d - (E i - E 0)) 0) := by
    simpa only [penalty, lt_self_iff_false, ite_false, div_one, neg_sub] using
      cost_summable h.strict h.growth one_pos le_rfl zero_le_one (zero_add _) d
  apply le_trans _ (hs.le_tsum 0 (fun _ _ ↦ le_max_right _ _))
  simp

theorem kink_profile {w : ℝ} (hw : 0 < w) (d : ℝ) :
    score E w 0 1 (d/w) = d - w - overshoots E d / w := by
  rw [score, kink_area, mul_add, mul_div_cancel₀ _ hw.ne', mul_neg_one, ← sub_eq_add_neg,
    overshoots, ← tsum_div_const]
  congr 1
  apply tsum_congr
  intro i
  simp only [penalty, lt_self_iff_false, ite_false, div_one, neg_sub]
  rw [← sub_div, ← max_div_div_right hw.le, zero_div]

private theorem kink_unit (hu : p.u = 0) : p.k = 1 := by
  simpa only [hu, zero_add] using p.unit

theorem kink_optimal (h : Arrival E) (hu : p.u = 0) (hp : Wins (limit E) (some p)) :
    overshoots E (p.w*p.b) = p.w ^ 2 ∧ limit E (some p) = p.w*p.b - 2*p.w ∧ 2 ≤ p.w := by
  let d := p.w*p.b
  let s := overshoots E d
  have hw := p.pos
  have he : limit E (some p) = d - p.w - s / p.w := by
    rw [limit, hu, kink_unit hu]
    simpa only [d, s, mul_div_cancel_left₀ _ hw.ne'] using kink_profile (E := E) hw d
  have h0 : 0 ≤ d - p.w - s / p.w := he ▸ hp none
  have hn : 0 ≤ s := tsum_nonneg (fun _ ↦ le_max_right _ _)
  have hd : d ≤ s := contact_le_overshoots h d
  have hs : 0 < s := by linarith [div_nonneg hn hw.le]
  have hr := sqrt_pos.mpr hs
  have hb : d - √s - s / √s ≤ d - p.w - s / p.w := by
    rw [← he, ← kink_profile hr]
    exact hp (some ⟨√s, 0, 1, d / √s, hr, le_rfl, zero_le_one, zero_add _⟩)
  rw [show s / √s = √s from (div_eq_iff hr.ne').mpr (mul_self_sqrt hs.le).symm] at hb
  have h1 : s / p.w ≤ 2 * √s - p.w := by linarith only [hb]
  have hrw : p.w = √s := by
    apply sub_eq_zero.mp
    apply sq_eq_zero_iff.mp
    nlinarith only [(div_le_iff₀ hw).mp h1, sq_sqrt hs.le, sq_nonneg (p.w - √s)]
  have hsq : s = p.w ^ 2 := by rw [hrw, sq_sqrt hs.le]
  have hgain : limit E (some p) = d - 2*p.w := by
    rw [he, hsq, sq, mul_div_cancel_right₀ _ hw.ne']
    ring
  refine ⟨hsq,hgain,?_⟩
  have hwin : 0 ≤ limit E (some p) := hp none
  apply le_of_mul_le_mul_right _ hw
  nlinarith only [hwin, hgain, hd, hsq]

theorem kink_bounds (h : Arrival E) (hu : p.u = 0) (hp : Wins (limit E) (some p)) :
    0 < p.b ∧ 1 < p.w := by
  obtain ⟨_,he,hw⟩ := kink_optimal h hu hp
  have hwin : 0 ≤ limit E (some p) := hp none
  refine ⟨pos_of_mul_pos_right ?_ p.pos.le, by linarith⟩
  linarith only [hwin, he, hw]

theorem kink_eq_of_width (h : Arrival E) (hu : p.u = 0) (hv : q.u = 0)
    (hp : Wins (limit E) (some p)) (hq : Wins (limit E) (some q))
    (hw : p.w = q.w) : p = q := by
  have he := (kink_optimal h hu hp).2.1
  rw [hw] at he
  have hf := (kink_optimal h hv hq).2.1
  have hb : p.b = q.b := by
    apply mul_left_cancel₀ q.pos.ne'
    linarith only [he, hf, hp (some q), hq (some p)]
  have hk := (kink_unit hu).trans (kink_unit hv).symm
  have ht := hu.trans hv.symm
  cases p
  cases q
  congr

end
end Asymptotics.GB2Edge
end
