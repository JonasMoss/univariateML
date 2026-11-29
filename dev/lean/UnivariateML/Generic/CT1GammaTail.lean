module

public import UnivariateML.Family.GT3TransformedGamma
public import Mathlib.Analysis.Convex.Deriv

/-! A strict value bound on the large-power collar. Its cutoff uses only
sample size and the gap from the mean log to the chosen endpoint. -/

@[expose] public section

namespace UnivariateML.CT1GammaTail

open Real Set

private theorem gap_lower {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (j : Fin n) (p : ℝ) :
    p * (log (x j) - Gamma.avgLog x) - log n ≤
      Gamma.jensenGap (TransformedGamma.powerSample x p) := by
  let y := TransformedGamma.powerSample x p
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hy (i : Fin n) : 0 < y i := exp_pos _
  have hsum : y j ≤ ∑ i, y i :=
    Finset.single_le_sum (fun i _ ↦ (hy i).le) (Finset.mem_univ j)
  have h := log_le_log (div_pos (hy j) hn') (div_le_div_of_nonneg_right hsum hn'.le)
  rw [log_div (hy j).ne' hn'.ne'] at h
  change log (exp (p * log (x j))) - log n ≤ log (Gamma.avg y) at h
  rw [log_exp] at h
  have hm : Gamma.avgLog y = p * Gamma.avgLog x := by
    simp only [y, Gamma.avgLog, Gamma.avg, TransformedGamma.powerSample, log_exp, ← Finset.mul_sum]
    ring
  change _ ≤ Gamma.jensenGap y
  rw [Gamma.jensenGap, hm, mul_sub]
  linarith

private theorem gamma_tangent {k : ℝ} (hk : 0 < k) :
    Gamma.digamma 1*k ≤ log (Gamma k)+log k := by
  have hd : DifferentiableAt ℝ (log ∘ Gamma) 1 :=
    ((hasDerivAt_Gamma_of_pos one_pos).log (Gamma_pos_of_pos one_pos).ne').differentiableAt
  have h := convexOn_log_Gamma.deriv_le_slope (show (1 : ℝ) ∈ Ioi 0 by norm_num)
    (show k+1 ∈ Ioi 0 from add_pos hk one_pos) (lt_add_of_pos_left _ hk) hd
  change Gamma.digamma 1 ≤ slope (log ∘ Gamma) 1 (k+1) at h
  simp only [slope_def_field, Function.comp_apply, Gamma_one, log_one, sub_zero,
    add_sub_cancel_right] at h
  rw [Gamma_add_one hk.ne', log_mul hk.ne' (Gamma_pos_of_pos hk).ne'] at h
  simpa only [add_comm] using (le_div_iff₀ hk).mp h

/-- Beyond the sample-size bound every finite value is strictly below
the power comparison height, even after both nuisance parameters are fitted. -/
theorem tail_below_face {n : ℕ} (hn : 0 < n) {x : Fin n → ℝ}
    (hx : ∀ i, 0 < x i) (hne : ∃ i j, x i ≠ x j)
    (j : Fin n) {p : ℝ} (hp : 0 < p)
    (hLarge : (n : ℝ)*exp (-Gamma.digamma 1) < p*(log (x j)-Gamma.avgLog x)) :
    ∀ k > 0, ∀ a > 0, TransformedGamma.logLik x k p a <
      log (log (x j)-Gamma.avgLog x)⁻¹-Gamma.avgLog x-1 := by
  let D := log (x j)-Gamma.avgLog x
  let v := p*D
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hv : 0 < v := (mul_pos hn' (exp_pos _)).trans hLarge
  have hD : 0 < D := pos_of_mul_pos_right hv hp.le
  obtain ⟨k, ⟨hk, hs, hm⟩, _⟩ := GBTTrGamma.conditional_score hn hx hne hp
  have hklt : k < v⁻¹ := GT3TransformedGamma.tail_shape_bound hn x j hp hk hs hLarge
  have hlogV := log_lt_log (mul_pos hn' (exp_pos (-Gamma.digamma 1))) hLarge
  change _ < log v at hlogV
  rw [log_mul hn'.ne' (exp_pos _).ne', log_exp] at hlogV
  have hlogK := log_lt_log hk hklt
  rw [log_inv] at hlogK
  have hg := gap_lower hn x j p
  change v-log n ≤ _ at hg
  have hθ : v < 1 + Gamma.digamma 1 - log k +
      Gamma.jensenGap (TransformedGamma.powerSample x p) := by linarith
  have ht := gamma_tangent hk
  have hpen := mul_lt_mul_of_pos_left hθ hk
  have hJ := log_le_sub_one_of_pos (mul_pos hk hv)
  rw [log_mul hk.ne' hv.ne'] at hJ
  have hsum : log p - log v = log D⁻¹ := by
    rw [log_inv, show v=p*D from rfl, log_mul hp.ne' hD.ne']
    ring
  have he : GBTTrGamma.scaleProfile x k p < log D⁻¹-Gamma.avgLog x-1 := by
    unfold GBTTrGamma.scaleProfile
    linarith only [hpen, ht, hJ, hsum]
  intro w hw a ha
  exact (((GBTTrGamma.scaleProfile_spec hn x hw hp).2 a ha).trans
    (isMaxOn_iff.mp hm w hw)).trans_lt he

end UnivariateML.CT1GammaTail

end
