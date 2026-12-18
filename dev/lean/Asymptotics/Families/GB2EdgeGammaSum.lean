module

public import Asymptotics.Families.GB2EdgeAxisScore
public import Asymptotics.Families.GB2EdgeGammaCost
import Mathlib.Analysis.Normed.Group.Tannery

set_option linter.style.header false

/-! # Summed one-sided penalty secants in the GB2 edge experiment

The lower bound on centered exponential ranks dominates the exponential
penalty and its square by a summable series. The secant limit therefore
holds along arbitrary convergent contacts, first widths and bulk rates.

## Deviations

The positive second width tends to zero. This is a pathwise result on
the spacing coupling. It concerns the penalty part of the score only.
-/

@[expose] public section
open Real Filter Topology
namespace Asymptotics.GB2Edge
noncomputable section

def gammaV (E : ℕ → ℝ) (U D : ℝ) (i : ℕ) := exp (-((E i - E 0) - D)/U)

private theorem square_envelope {x y u d : ℝ} (hu : 0 < u) (hx : 0 ≤ x) (hxy : x ≤ y / u) :
    (exp (-(y-d)/u) + exp (-(y-d)/u)^2/2)/u ≤
      (exp (d/u) + exp (d/u)^2/2)/u * exp (-x) := by
  have hv : exp (-(y-d)/u) ≤ exp (d/u) * exp (-x) := by
    rw [← exp_add,exp_le_exp,neg_sub,sub_div]
    linarith
  have hv' : exp (-(y-d)/u) ≤ exp (d/u) :=
    hv.trans (mul_le_of_le_one_right (exp_pos _).le (exp_le_one_iff.mpr (neg_nonpos.mpr hx)))
  have hs := mul_le_mul hv' hv (exp_pos _).le (exp_pos _).le
  rw [div_mul_eq_mul_div]
  exact div_le_div_of_nonneg_right (by nlinarith only [hs,hv]) hu.le

variable {E : ℕ → ℝ} {N : ℕ → ℕ} {ρ u k d : ℕ → ℝ} {U D : ℝ}

theorem gamma_sum_limit (h : Arrival E) (hN : Tendsto N atTop atTop)
    (hu : ∀ n, 0 < u n) (hk : ∀ n, 0 < k n) (hU : 0 < U)
    (tρ : Tendsto ρ atTop (𝓝 1)) (tu : Tendsto u atTop (𝓝 U))
    (tk : Tendsto k atTop (𝓝 0)) (td : Tendsto d atTop (𝓝 D)) :
    Tendsto (fun n ↦ ∑ i ∈ Finset.range (N n),
      (penalty (u n) 0 (scaledDepth E (N n) (ρ n) i - d n) -
       penalty (u n) (k n) (scaledDepth E (N n) (ρ n) i - d n)) / k n) atTop
      (𝓝 (∑' i, (gammaV E U D i + (gammaV E U D i)^2/2)/U)) := by
  let c := (1/U)/2
  have hc : 0 < c := half_pos (by positivity)
  let C := (exp (D/U) + exp (D/U)^2/2)/U + 1
  have hC : 0 < C := by unfold C; positivity
  have tv := (td.div tu hU.ne').rexp
  have tC := ((tv.add ((tv.pow 2).div_const 2)).div tu hU.ne').eventually_lt_const
    (show _ < C from lt_add_one _)
  let z (n i : ℕ) := scaledDepth E (N n) (ρ n) i - d n
  let F (n i : ℕ) := if i < N n then
    (penalty (u n) 0 (z n i) - penalty (u n) (k n) (z n i)) / k n else 0
  have tf (i : ℕ) : Tendsto (fun n ↦ F n i) atTop
      (𝓝 ((gammaV E U D i + (gammaV E U D i)^2/2)/U)) := by
    have tz : Tendsto (fun n ↦ z n i) atTop (𝓝 ((E i - E 0) - D)) := by
      simpa only [one_mul, z, scaledDepth, Function.comp_apply] using
        (tρ.mul ((depth_fixed h.growth i).comp hN)).sub td
    apply (gamma_cost_limit hu hk hU tu tk tz).congr'
    filter_upwards [hN.eventually (eventually_gt_atTop i)] with n hn
    exact (ite_eq_left hn).symm
  have hb : ∀ᶠ n in atTop, ∀ i, ‖F n i‖ ≤ C * exp (-(c * (E i - E 0))) := by
    filter_upwards [tC, tρ.eventually_const_lt one_pos, (tρ.div tu hU.ne').eventually_const_lt
      (half_lt_self (by positivity : 0 < 1/U))] with n hn hp hr
    intro i
    by_cases hi : i < N n
    · have h0 := sub_nonneg.mpr (h.strict.monotone (Nat.zero_le i))
      have hD : c * (E i - E 0) ≤ scaledDepth E (N n) (ρ n) i / u n := by
        apply le_trans (mul_le_mul_of_nonneg_right hr.le h0)
        rw [Pi.div_apply, div_mul_eq_mul_div]
        exact div_le_div_of_nonneg_right
          (mul_le_mul_of_nonneg_left (depth_lower h.strict h.start hi) hp.le) (hu n).le
      obtain ⟨hl,hb⟩ := gamma_cost_bounds (hu n) (hk n) (z n i)
      rw [show F n i = _ from ite_eq_left hi, Real.norm_of_nonneg hl]
      exact hb.trans ((square_envelope (d := d n) (hu n) (mul_nonneg hc.le h0) hD).trans
        (mul_le_mul_of_nonneg_right hn.le (exp_pos _).le))
    · rw [show F n i = 0 from ite_eq_right hi, norm_zero]
      exact mul_nonneg hC.le (exp_pos _).le
  apply (tendsto_tsum_of_dominated_convergence
    ((marks_summable h.growth hc).mul_left C) tf hb).congr
  intro n
  rw [tsum_eq_sum (s := Finset.range (N n))
    (fun i hi ↦ ite_eq_right (mt Finset.mem_range.mpr hi))]
  exact Finset.sum_congr rfl fun i hi ↦ ite_eq_left (Finset.mem_range.mp hi)

theorem gamma_penalty_limit (h : Arrival E) (hN : Tendsto N atTop atTop)
    (hu : ∀ n, 0 < u n) (hk : ∀ n, 0 < k n) (hU : 0 < U)
    (tρ : Tendsto ρ atTop (𝓝 1)) (tu : Tendsto u atTop (𝓝 U))
    (tk : Tendsto k atTop (𝓝 0)) (td : Tendsto d atTop (𝓝 D)) :
    Tendsto (fun n ↦ ∑ i ∈ Finset.range (N n),
      penalty (u n) (k n) (scaledDepth E (N n) (ρ n) i - d n)) atTop
      (𝓝 (∑' i, gammaV E U D i)) := by
  have tv := cost_limit h.strict h.start h.growth hN hu (fun _ ↦ zero_le_one)
    (fun _ ↦ le_refl (0:ℝ)) (fun _ ↦ add_zero 1) hU tu tρ tendsto_const_nhds
    tendsto_const_nhds (td.div tu hU.ne')
  have te (i : ℕ) : penalty 1 0 ((E i - E 0)/U - D/U) = gammaV E U D i := by
    simp [penalty, gammaV, sub_div]
  simp only [te] at tv
  have ht := tv.sub ((gamma_sum_limit h hN hu hk hU tρ tu tk td).mul tk)
  rw [mul_zero,sub_zero] at ht
  apply ht.congr
  intro n
  rw [Finset.sum_mul, ← Finset.sum_sub_distrib]
  apply Finset.sum_congr rfl
  intro i _
  rw [div_mul_cancel₀ _ (hk n).ne', ← penalty_scale 1 0 _ (hu n), mul_one, mul_zero,
    mul_sub, Pi.div_apply, mul_div_cancel₀ _ (hu n).ne', mul_div_cancel₀ _ (hu n).ne', scaledDepth]
  ring

end
end Asymptotics.GB2Edge
end
