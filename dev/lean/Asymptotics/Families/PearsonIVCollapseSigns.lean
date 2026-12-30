module

public import Asymptotics.Families.PearsonIVCollapseFit
import Mathlib.Analysis.SpecialFunctions.Trigonometric.ArctanDeriv
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Sign tests and held-location spikes for Pearson IV

At the critical exponent with location held, unfavorable residual signs
force strict loss relative to the collapse value. A positive reciprocal
sum gives the opposite decision by a one-sided derivative. With power
free, even one observation at the held location permits unbounded fits.

## Deviations

The sign tests are sufficient. A nonpositive derivative alone does not
settle the mixed-sign case. The spike result uses the full proper interval
for a free power when the location is held.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Collapse

variable {n : ℕ} {x : Fin n → ℝ} {m ν t σ y : ℝ}

theorem held_eq (he : margin x t m = 0) (hs : 0 < σ) (ν : ℝ) :
    logLik x t σ m ν = smoothPart x t 0 m ν t σ := by
  have h : near x t t := fun i hi ↦ mul_self_pos.mpr (sub_ne_zero.mpr hi)
  rw [decompose hs h, he, zero_mul, add_zero, sub_self, zero_div]

theorem off_center (hn : 0 < n) (he : margin x t m = 0) : ∃ i, x i ≠ t := by
  by_contra! h
  simp [margin,h,hn.ne'] at he

private theorem strict_loss (hm : 1 / 2 < m) (hs : 0 < σ)
    (hν : ν * (y - t) ≤ 0) (hy : y ≠ t) :
    remainder t 0 m ν y t σ < remainder t 0 m ν y t 0 := by
  have hh : ν * arctan (σ / (y-t)) ≤ 0 := by
    rcases lt_or_gt_of_ne hy with h|h
    · have h1 : 0 ≤ ν := by
        by_contra! hn
        exact hν.not_gt (mul_pos_of_neg_of_neg hn (sub_neg.mpr h))
      have h2 : arctan (σ / (y-t)) ≤ 0 := by
        rw [← arctan_zero, arctan_le_arctan_iff]
        exact (div_neg_of_pos_of_neg hs (sub_neg.mpr h)).le
      exact mul_nonpos_of_nonneg_of_nonpos h1 h2
    have h1 : ν ≤ 0 := le_of_mul_le_mul_right
      (by simpa using hν : ν * (y - t) ≤ 0 * (y-t)) (sub_pos.mpr h)
    exact mul_nonpos_of_nonpos_of_nonneg h1
      (arctan_nonneg.mpr (div_pos hs (sub_pos.mpr h)).le)
  have hl := log_lt_log (sq_pos_of_ne_zero (sub_ne_zero.mpr hy))
    (lt_add_of_pos_left ((y-t)^2) (sq_pos_of_pos hs))
  simp only [remainder,ite_eq_left hy,zero_pow,ne_eq,OfNat.ofNat_ne_zero,not_false_eq_true,
    zero_add,zero_div,arctan_zero]
  linarith [mul_lt_mul_of_pos_right hl (show 0 < m by linarith)]

theorem held_strict (hn : 0 < n) (hm : 1 / 2 < m) (he : margin x t m = 0)
    (hν : ∀ i, ν * (x i - t) ≤ 0) (hs : 0 < σ) : logLik x t σ m ν < face x t 0 m ν := by
  obtain ⟨j,hj⟩ := off_center hn he
  rw [held_eq he hs]
  apply Finset.sum_lt_sum _ ⟨j,Finset.mem_univ _,strict_loss hm hs (hν j) hj⟩
  intro i _
  by_cases hi : x i = t
  · simp [remainder, hi]
  exact (strict_loss hm hs (hν i) hi).le

theorem scale_no_max (hn : 0 < n) (hm : 1 / 2 < m) (he : margin x t m = 0)
    (hν : ∀ i, ν * (x i - t) ≤ 0) :
    ¬ ∃ σ > 0, IsMaxOn (fun u ↦ logLik x t u m ν) (Ioi 0) σ := by
  intro h
  obtain ⟨_, σ, hs, hσ⟩ := (scale_iff hn x t ν hm).mp h
  exact (held_strict hn hm he hν hs).not_ge (hσ he)

theorem held_derivative (x : Fin n → ℝ) (t m ν : ℝ) :
    HasDerivAt (fun σ ↦ smoothPart x t 0 m ν t σ)
      (ν * ∑ i, (x i - t)⁻¹) 0 := by
  unfold smoothPart
  rw [Finset.mul_sum]
  apply HasDerivAt.fun_sum
  intro i _
  change HasDerivAt (fun σ ↦ remainder t 0 m ν (x i) t σ) (ν * (x i-t)⁻¹) 0
  by_cases hi : x i = t
  · simpa [remainder,hi] using hasDerivAt_const (0:ℝ) (central m ν 0)
  have hne := sub_ne_zero.mpr hi
  have h := ((((((hasDerivAt_id' (0:ℝ)).pow 2).add_const ((x i - t)^2)).log
    (by dsimp; positivity)).neg.mul_const m).sub
      ((((hasDerivAt_id' (0:ℝ)).div_const (x i-t)).arctan.const_sub
        (angle (x i-t))).mul_const ν))
  simp only [remainder, ite_eq_left hi]
  convert h.sub_const (log (normalizer m ν)) using 1
  simp [div_eq_mul_inv, mul_comm]

theorem scale_exists_of_slope (hn : 0 < n) (hm : 1 / 2 < m) (he : margin x t m = 0)
    (hν : 0 < ν * ∑ i, (x i - t)⁻¹) :
    ∃ σ > 0, IsMaxOn (fun u ↦ logLik x t u m ν) (Ioi 0) σ := by
  have h := (held_derivative x t m ν).tendsto_slope_zero_right.eventually
    (eventually_gt_nhds hν)
  obtain ⟨σ,hs,hh⟩ := (eventually_mem_nhdsWithin.and h).exists
  have hs' : 0 < σ := hs
  simp only [smul_eq_mul, zero_add] at hh
  exact (scale_iff hn x t ν hm).mpr ⟨he.ge, σ, hs', fun _ ↦ by
    rw [held_eq he hs']
    exact (sub_pos.mp (pos_of_mul_pos_right hh (inv_pos.mpr hs').le)).le⟩

/-- At any held observed location the free power can be fixed close
enough to one half that sending the scale to zero makes the likelihood
unbounded. The same construction works for every prescribed skew. -/
theorem power_scale_spike (x : Fin n → ℝ) (i : Fin n) (ν : ℝ) :
    ∃ m > 1 / 2, ∀ B, ∃ σ > 0, B < logLik x (x i) σ m ν := by
  let S := Finset.univ.filter fun j ↦ x j ≠ x i
  have hS : S ⊂ Finset.univ := by
    refine ⟨Finset.subset_univ _, fun h ↦ ?_⟩
    exact (Finset.mem_filter.mp (h (Finset.mem_univ i))).2 rfl
  have hc : (S.card:ℝ) < n := by
    exact_mod_cast (show S.card < n by simpa using Finset.card_lt_card hS)
  have h : ∀ᶠ m : ℝ in 𝓝[>] (1/2:ℝ), 2*m*S.card < n := by
    have hlim := (show Continuous (fun m : ℝ ↦ 2*m*(S.card:ℝ)) by fun_prop).tendsto (1/2)
    exact (hlim.mono_left nhdsWithin_le_nhds).eventually
      (eventually_lt_nhds (show 2*(1/2:ℝ)*(S.card:ℝ) < n by linarith))
  obtain ⟨m, hm, hh⟩ := (eventually_mem_nhdsWithin.and h).exists
  exact ⟨m,hm,scale_unbounded x (x i) ν hm hh⟩

end Collapse

end
end Asymptotics.PearsonIV.Mixed
end
