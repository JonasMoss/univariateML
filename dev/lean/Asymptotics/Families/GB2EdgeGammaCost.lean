module

public import Asymptotics.Families.GB2EdgeLaw

set_option linter.style.header false

/-! # One-sided penalty secants at the exponential GB2 axis

Rational bounds for the logarithm squeeze the difference quotient
between two continuous functions which agree on the exponential axis.
The upper bound also serves as a majorant for summing the costs.

## Deviations

These results are pointwise in the observation. The first width has
a strictly positive limit. The normalization term is separate.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.GB2Edge

private theorem log_upper {x : ℝ} (hx : 0 ≤ x) :
    log (1+x) ≤ x - x^2 / (2*(1+x)) := by
  let f (t : ℝ) := 1+t - (1+t)⁻¹ - 2*log (1+t)
  have hd (t : ℝ) (ht : 0 ≤ t) : HasDerivAt f (t^2/(1+t)^2) t := by
    have hp : 1+t ≠ 0 := by positivity
    have h := (hasDerivAt_id' t).const_add 1
    convert (h.sub (h.inv hp)).sub ((h.log hp).const_mul 2) using 1
    field_simp
    ring
  have hm : MonotoneOn f (Ici 0) := by
    apply monotoneOn_of_deriv_nonneg (convex_Ici 0)
      (fun t ht ↦ (hd t ht).continuousAt.continuousWithinAt)
    · intro t ht
      exact (hd t (interior_subset ht)).differentiableAt.differentiableWithinAt
    intro t ht
    rw [(hd t (interior_subset ht)).deriv]
    positivity
  have h := hm (show (0:ℝ) ∈ Ici 0 by simp) hx hx
  have he : 1+x - (1+x)⁻¹ = 2*(x - x^2/(2*(1+x))) := by field_simp; ring
  unfold f at h
  rw [he] at h
  norm_num at h
  linarith

private theorem secant_lower {u k : ℝ} (hu : 0 < u) (hk : 0 < k) (z : ℝ) :
    let v := exp (-z/u)
    v/(u+k) + (u*v^2/2)/((u+k)*(u+k+k*v)) ≤ (penalty u 0 z - penalty u k z) / k := by
  let v := exp (-z/u)
  have hv : 0 < v := exp_pos _
  simp only [penalty, ite_eq_left hu, ite_eq_left hk, lt_self_iff_false, ite_false]
  refine le_trans ?_ (div_le_div_of_nonneg_right
    (sub_le_sub_left (mul_le_mul_of_nonneg_left
      (log_upper (show 0 ≤ v / (1 + u/k) by positivity)) (div_pos hu hk).le) v) hk.le)
  apply le_of_eq
  change v/(u+k) + (u*v^2/2)/((u+k)*(u+k+k*v)) = _
  field_simp
  ring

theorem gamma_cost_bounds {u k : ℝ} (hu : 0 < u) (hk : 0 < k) (z : ℝ) :
    0 ≤ (penalty u 0 z - penalty u k z) / k ∧
      (penalty u 0 z - penalty u k z) / k ≤ (exp (-z/u) + exp (-z/u)^2/2)/u := by
  refine ⟨le_trans (by positivity) (secant_lower hu hk z), ?_⟩
  let v := exp (-z/u)
  have hv : 0 < v := exp_pos _
  simp only [penalty, ite_eq_left hu, ite_eq_left hk, lt_self_iff_false, ite_false]
  apply le_trans (div_le_div_of_nonneg_right (sub_le_sub_left (mul_le_mul_of_nonneg_left
    (le_log_one_add_of_nonneg (show 0 ≤ v / (1 + u/k) by positivity))
    (div_pos hu hk).le) v) hk.le)
  calc
    _ = (v + v^2/2)/(u+k+k*v/2) := by field_simp; ring
    _ ≤ _ := div_le_div_of_nonneg_left (by positivity) hu
      (le_add_of_le_of_nonneg (le_add_of_nonneg_right hk.le) (by positivity))

theorem gamma_cost_limit {u k z : ℕ → ℝ} {U Z : ℝ}
    (hu : ∀ n, 0 < u n) (hk : ∀ n, 0 < k n) (hU : 0 < U)
    (tu : Tendsto u atTop (𝓝 U)) (tk : Tendsto k atTop (𝓝 0))
    (tz : Tendsto z atTop (𝓝 Z)) :
    Tendsto (fun n ↦ (penalty (u n) 0 (z n) - penalty (u n) (k n) (z n)) / k n)
      atTop (𝓝 ((exp (-Z/U) + exp (-Z/U)^2/2)/U)) := by
  have tv := (tz.neg.div tu hU.ne').rexp
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le ?_
    ((tv.add ((tv.pow 2).div_const 2)).div tu hU.ne')
    (fun n ↦ secant_lower (hu n) (hk n) (z n))
    (fun n ↦ (gamma_cost_bounds (hu n) (hk n) (z n)).2)
  have hh := (tv.div (tu.add tk) (by positivity)).add
    (((tu.mul (tv.pow 2)).div_const 2).div
      ((tu.add tk).mul ((tu.add tk).add (tk.mul tv))) (by positivity))
  convert hh using 2
  field_simp
  ring

end Asymptotics.GB2Edge
end
