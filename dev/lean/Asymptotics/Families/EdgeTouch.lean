module

public import Asymptotics.Families.EdgeProfile
public import Mathlib.Analysis.Calculus.Deriv.Mul
public import Mathlib.Analysis.Calculus.Deriv.Add
public import Mathlib.Analysis.Calculus.Deriv.Comp

set_option linter.style.header false

/-! # Slopes of competitive trials at a half face

A positive-width winner beats the hard trial in surplus strictly, so its
first mark is crossed strictly even if it makes contact at another mark.

## Deviations

Only the two scalar derivatives of individual trials are asserted here.
-/

@[expose] public section
open Set Filter Topology
noncomputable section
namespace Asymptotics.ThinEdge

variable {loss d : ℝ → ℝ} {C : Trial → ℝ} {s u : ℝ} {x : Trial}

theorem surplus_gt (h : IdentifyingLoss loss d) (hC : ∀ y, 0 ≤ C y)
    (hs : 0 < s) (hi : IsMaxOn (payoff loss C s u) univ (some x)) : u < surplus x := by
  have hm : payoff loss C s u none ≤ payoff loss C s u (some x) := hi (mem_univ _)
  simp only [payoff, max_eq_left hs.le] at hm
  have hq : u ≤ surplus x := by
    apply le_of_mul_le_mul_left _ hs
    linarith [h.nonneg _ (le_max_right ((x.join - u) / x.width) 0), hC x]
  have hj : 0 < x.join - u := by unfold surplus at hq; linarith [x.pos]
  have hp := h.pos (max ((x.join - u) / x.width) 0) (lt_max_of_lt_left (div_pos hj x.pos))
  exact lt_of_mul_lt_mul_left (by linarith [hC x] : s * u < s * surplus x) hs.le

def rate (u : ℝ) : Option Trial → ℝ
  | none => u
  | some y => surplus y

theorem scale_deriv (loss : ℝ → ℝ) (C : Trial → ℝ) (hs : 0 < s) (u : ℝ)
    (i : Option Trial) : HasDerivAt (fun r ↦ payoff loss C r u i) (rate u i) s := by
  have hm : HasDerivAt (fun r : ℝ ↦ max r 0) 1 s := by
    apply (hasDerivAt_id' s).congr_of_eventuallyEq
    filter_upwards [lt_mem_nhds hs] with y hy using max_eq_left (le_of_lt hy)
  cases i with
  | none => simpa [payoff, rate] using hm.mul_const u
  | some y =>
    simpa [payoff, rate] using ((hm.mul_const (surplus y)).sub_const
      (loss (max ((y.join - u) / y.width) 0))).sub_const (C y)

theorem mark_deriv (h : IdentifyingLoss loss d) (C : Trial → ℝ) (s : ℝ)
    (hx : u < surplus x) :
    HasDerivAt (fun v ↦ payoff loss C s v (some x))
      (x.width⁻¹ * d (1 + (surplus x - u) * x.width⁻¹)) u := by
  have hr : 1 < (x.join - u) / x.width := by
    rw [lt_div_iff₀ x.pos]
    unfold surplus at hx
    linarith
  have he : (x.join - u) / x.width = 1 + (surplus x - u) * x.width⁻¹ := by
    unfold surplus
    field_simp [x.pos.ne']
    ring
  have hg := ((hasDerivAt_id' u).const_sub x.join).div_const x.width
  have hg' : HasDerivAt (fun v ↦ max ((x.join - v) / x.width) 0) (-(1 : ℝ) / x.width) u := by
    apply hg.congr_of_eventuallyEq
    filter_upwards [hg.continuousAt.eventually (lt_mem_nhds hr)] with y hy
    exact max_eq_left (zero_le_one.trans (le_of_lt hy))
  have hd : HasDerivAt loss (d ((x.join - u) / x.width)) (max ((x.join - u) / x.width) 0) := by
    rw [max_eq_left (zero_le_one.trans hr.le)]
    exact h.deriv _ hr
  have hh := ((hd.comp u hg').const_sub (max s 0 * surplus x)).sub_const (C x)
  convert hh using 1
  · rfl
  rw [he]
  ring

end Asymptotics.ThinEdge
