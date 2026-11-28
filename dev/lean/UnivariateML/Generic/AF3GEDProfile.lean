module

public import Mathlib.Analysis.SpecialFunctions.Gamma.BohrMollerup
public import Mathlib.NumberTheory.Harmonic.GammaDeriv
public import Mathlib.Analysis.Convex.Deriv
public import Mathlib.Analysis.Complex.ExponentialBounds
public import Mathlib.Analysis.Convex.Jensen

@[expose] public section

namespace UnivariateML.AF3GEDProfile

open Real Set Filter
open scoped Topology

private theorem gamma_bound : eulerMascheroniConstant < 59/100 := by
  refine (eulerMascheroniConstant_lt_eulerMascheroniSeq' 64).trans ?_
  have hlog : log 64 = 6*log 2 := by
    rw [show (64 : ℝ) = 2^6 by norm_num, log_pow]
    norm_num
  have hH : ((harmonic 64 : ℚ) : ℝ) < 4744/1000 := by
    norm_num [harmonic, Finset.sum_range_succ]
  unfold eulerMascheroniSeq'
  norm_num only [OfNat.ofNat_ne_zero, if_false, Nat.cast_ofNat]
  rw [hlog]
  linarith only [hH, log_two_gt_d9]

private theorem log_three_halves_lt : log (3/2) < 41/100 := by
  have h := (log_div_le_sum_range_add (x := (1/5 : ℝ)) (by norm_num) (by norm_num) 3)
  rw [show (1+1/5)/(1-1/5) = (3/2 : ℝ) by norm_num] at h
  norm_num [Finset.sum_range_succ] at h
  linarith only [h]

private theorem gamma_left_tangent {t : ℝ} (ht : 0 < t) :
    -eulerMascheroniConstant*t ≤ log (Gamma (1+t)) := by
  have hd : HasDerivAt (log ∘ Gamma) (-eulerMascheroniConstant) 1 := by
    simpa only [Gamma_one, inv_one, one_mul] using
      (hasDerivAt_log (x := Gamma 1) (by simp [Gamma_one])).comp 1 hasDerivAt_Gamma_one
  have h := convexOn_log_Gamma.le_slope_of_hasDerivAt
    (show (1 : ℝ) ∈ Ioi 0 by norm_num) (show 1+t ∈ Ioi (0 : ℝ) from (by positivity : 0 < 1+t))
    (lt_add_of_pos_right 1 ht) hd
  rw [slope_fun_def_field] at h
  simp only [Function.comp_def, Gamma_one, log_one, sub_zero, add_sub_cancel_left] at h
  exact (le_div_iff₀ ht).mp h

private theorem gamma_right_tangent {t : ℝ} (ht : 0 < t) (ht' : t ≤ 1) :
    (t-1)/2 ≤ log (Gamma (1+t)) := by
  rcases ht'.eq_or_lt with h | h
  · subst t
    norm_num [show (1 : ℝ)+1=2 by norm_num, Gamma_two]
  have hg : HasDerivAt (fun x : ℝ ↦ Gamma (x+1)) (1-eulerMascheroniConstant) 1 := by
    have hprod := (hasDerivAt_id (1 : ℝ)).mul hasDerivAt_Gamma_one
    have hh : HasDerivAt (fun x : ℝ ↦ x*Gamma x) (1-eulerMascheroniConstant) 1 := by
      simpa [Gamma_one, sub_eq_add_neg, id_eq,Pi.mul_def] using hprod
    apply hh.congr_of_eventuallyEq
    filter_upwards [lt_mem_nhds (show (0 : ℝ) < 1 by norm_num)] with x hx
    exact Gamma_add_one hx.ne'
  have hG : Gamma (1+1) = 1 := by rw [show (1 : ℝ)+1=2 by norm_num, Gamma_two]
  have hd' : HasDerivAt (fun x : ℝ ↦ log (Gamma (x+1))) (1-eulerMascheroniConstant) 1 := by
    simpa only [hG,div_one] using hg.log (hG.symm ▸ one_ne_zero)
  have hd : HasDerivAt (log ∘ Gamma) (1-eulerMascheroniConstant) 2 := by
    have htran : HasDerivAt (fun x : ℝ ↦ x-1) 1 2 := (hasDerivAt_id (2 : ℝ)).sub_const 1
    have hd'' : HasDerivAt (fun x : ℝ ↦ log (Gamma (x+1))) (1-eulerMascheroniConstant)
        ((fun x : ℝ ↦ x-1) 2) := by norm_num; exact hd'
    convert hd''.comp 2 htran using 1
    · funext x
      simp [Function.comp_def]
    · ring
  have h' := convexOn_log_Gamma.slope_le_of_hasDerivAt
    (show 1+t ∈ Ioi (0 : ℝ) from (by positivity : 0 < 1+t)) (show (2 : ℝ) ∈ Ioi 0 by norm_num)
    (by linarith : 1+t < 2) hd
  rw [slope_fun_def_field] at h'
  have h₂ : Gamma 2 = 1 := by convert hG using 1 <;> norm_num
  simp only [Function.comp_def, h₂, log_one, zero_sub] at h'
  have he := (div_le_iff₀ (by linarith : 0 < 2-(1+t))).mp h'
  have hγ := mul_le_mul_of_nonneg_right
    (show 1-eulerMascheroniConstant ≤ 1/2 by linarith [one_half_lt_eulerMascheroniConstant])
    (show 0 ≤ 2-(1+t) by linarith)
  linarith only [he, hγ]

private noncomputable def lowerMass (p : ℝ) : ℝ := 1/6+(2/3)*(1/2 : ℝ)^p

private theorem power_tangent {p : ℝ} (k : ℝ) :
    (1/2 : ℝ)^k * (1-(p-k)*log 2) ≤ (1/2 : ℝ)^p := by
  have h := mul_le_mul_of_nonneg_left (add_one_le_exp (-(p-k)*log 2))
    (rpow_nonneg (by norm_num : 0 ≤ (1/2 : ℝ)) k)
  have he : (1/2 : ℝ)^k * exp (-(p-k)*log 2) = (1/2 : ℝ)^p := by
    simp only [rpow_def_of_pos (by norm_num : 0 < (1/2 : ℝ)), ← exp_add,
      log_div one_ne_zero two_ne_zero, log_one, zero_sub]
    congr 1
    ring
  rw [he] at h
  convert h using 1 <;> ring

private theorem mass_small {t : ℝ} (ht : 0 < t) (ht' : t ≤ 1/2) :
    (2/3)*t ≤ lowerMass (1/t) := by
  have hhalf : (1/2 : ℝ) ∈ Ioo 0 1 := by norm_num
  have hlog : log 2 ≤ 7/10 := by linarith [log_two_lt_d9]
  have hlog' : 0 ≤ log 2 := log_nonneg (by norm_num)
  by_cases h₁ : t ≤ 1/4
  · unfold lowerMass
    linarith [rpow_nonneg hhalf.1.le (1/t)]
  by_cases h₂ : t ≤ 5/16
  · have hp : 1/t ≤ 4 := (div_le_iff₀ ht).mpr (by linarith)
    have hh := rpow_le_rpow_of_exponent_ge hhalf.1 hhalf.2.le hp
    rw [show (4 : ℝ) = (4 : ℕ) by norm_num, rpow_natCast] at hh
    unfold lowerMass
    linarith
  by_cases h₃ : t ≤ 7/20
  · have hp : 1/t ≤ 16/5 := (div_le_iff₀ ht).mpr (by linarith)
    have hh := power_tangent (p := 1/t) 3
    rw [show (3 : ℝ) = (3 : ℕ) by norm_num, rpow_natCast] at hh
    have hprod : (1/t-3)*log 2 ≤ (1/5)*(7/10) :=
      (mul_le_mul_of_nonneg_right (show 1/t-3 ≤ 1/5 by linarith) hlog').trans
        (mul_le_mul_of_nonneg_left hlog (by norm_num))
    unfold lowerMass
    linarith
  have hp : 0 ≤ 1/t-2 := sub_nonneg.mpr ((le_div_iff₀ ht).mpr (by linarith))
  have hh := power_tangent (p := 1/t) 2
  rw [show (2 : ℝ) = (2 : ℕ) by norm_num, rpow_natCast] at hh
  have hcoeff : log 2 / t ≤ 2 := (div_le_iff₀ ht).mpr (by linarith)
  have hprod := mul_nonneg (show 0 ≤ 1-2*t by linarith)
    (show 0 ≤ 2-log 2/t by linarith)
  have he : (1-2*t)*(2-log 2/t) = 2-4*t-(1/t-2)*log 2 := by field_simp <;> ring
  rw [he] at hprod
  unfold lowerMass
  linarith

private theorem mass_large {t : ℝ} (ht : 1/2 ≤ t) (ht' : t ≤ 1) :
    exp ((1/t-3)/2) < lowerMass (1/t)/t := by
  let p := 1/t
  have ht₀ : 0 < t := by linarith
  have hpt : p*t = 1 := by dsimp [p]; field_simp
  have hp1 : 1 ≤ p := (le_div_iff₀ ht₀).mpr (by linarith)
  have hp2 : p ≤ 2 := (div_le_iff₀ ht₀).mpr (by linarith)
  have hlog : 1/2 ≤ log 2 := by linarith [log_two_gt_d9]
  have hh := power_tangent (p := p) 2
  rw [show (2 : ℝ) = (2 : ℕ) by norm_num, rpow_natCast] at hh
  have hmul := mul_le_mul_of_nonneg_left hlog (show 0 ≤ 2-p by linarith)
  have hm : (6-p)/12 ≤ lowerMass p := by unfold lowerMass; linarith
  have hline : (2-p)*(5/12)+(p-1)*(2/3) ≤ p*((6-p)/12) := by
    nlinarith only [mul_nonneg (show 0 ≤ p-1 by linarith) (show 0 ≤ 2-p by linarith)]
  have he₁ : exp (-1) < 5/12 := by linarith [exp_neg_one_lt_d9]
  have he₂ : exp (-(1/2)) < 2/3 := by
    rw [exp_neg, inv_lt_comm₀ (exp_pos _) (by norm_num : (0:ℝ) < 2/3)]
    convert add_one_lt_exp (x := (1/2 : ℝ)) (by norm_num) using 1 <;> norm_num
  have hj := convexOn_exp.2 (show (-1 : ℝ) ∈ univ from mem_univ _)
    (show (-(1/2) : ℝ) ∈ univ from mem_univ _) (show 0 ≤ 2-p by linarith)
    (show 0 ≤ p-1 by linarith) (show 2-p+(p-1)=1 by ring)
  simp only [smul_eq_mul] at hj
  rw [show (2-p)*(-1)+(p-1)*(-(1/2))=(p-3)/2 by ring] at hj
  have hlt : (2-p)*exp (-1)+(p-1)*exp (-(1/2)) <
      (2-p)*(5/12)+(p-1)*(2/3) := by
    rcases hp1.eq_or_lt with h | h
    · rw [← h]; linarith only [he₁]
    · exact add_lt_add_of_le_of_lt
        (mul_le_mul_of_nonneg_left he₁.le (by linarith))
        (mul_lt_mul_of_pos_left he₂ (by linarith))
  calc
    _ ≤ _ := hj
    _ < _ := hlt
    _ ≤ _ := hline
    _ ≤ p*lowerMass p := mul_le_mul_of_nonneg_left hm (by linarith)
    _ = _ := by dsimp [p]; ring

/-- The explicit lower power mean for the six-point deformation already
forces the optimized finite-shape half profile below the uniform value.
The comparison uses two Gamma tangents and rational inequalities. -/
theorem half_profile_negative {t : ℝ} (ht : 0 < t) (ht' : t ≤ 1) {m : ℝ}
    (hm : 1/6+(2/3)*(1/2 : ℝ)^(1/t) ≤ m) :
    t*log t-t*(1+log m)-log (Gamma (1+t)) < 0 := by
  have hm' : 0 < m := lt_of_lt_of_le (by positivity) hm
  have hratio : 0 < m/t := div_pos hm' ht
  have hlog := log_div hm'.ne' ht.ne'
  by_cases h : t ≤ 1/2
  · have hmt : (2/3 : ℝ) ≤ m/t := (le_div_iff₀ ht).mpr ((mass_small ht h).trans hm)
    have h' := log_le_log (by norm_num : (0 : ℝ) < 2/3) hmt
    rw [show (2/3 : ℝ) = (3/2 : ℝ)⁻¹ by norm_num, log_inv, hlog] at h'
    have hs : 0 < 1+log m-log t-eulerMascheroniConstant := by
      linarith only [h', log_three_halves_lt, gamma_bound]
    nlinarith only [gamma_left_tangent ht, mul_pos ht hs]
  · have hmt := (mass_large (le_of_not_ge h) ht').trans_le
        (div_le_div_of_nonneg_right hm ht.le)
    have h' := log_lt_log (exp_pos _) hmt
    rw [log_exp, hlog] at h'
    have hs := mul_lt_mul_of_pos_left h' ht
    have he : t*((1/t-3)/2) = (1-3*t)/2 := by field_simp <;> ring
    rw [he] at hs
    nlinarith only [hs, gamma_right_tangent ht ht']

/-- The reciprocal-shape contribution to the profiled scale peak.
It grows as the fitted shape increases. -/
noncomputable def logProfilePeak (t : ℝ) : ℝ :=
  t*(log t-1)-log (Gamma (1+t))

theorem log_profile_peak_anti : AntitoneOn logProfilePeak (Ioi (0 : ℝ)) := by
  have hG (t : ℝ) (ht : 0 < t) :
      DifferentiableAt ℝ (log ∘ Gamma) (1+t) := by
    have he (m : ℕ) : 1+t ≠ -(m : ℝ) := by
      have hm : (0 : ℝ) ≤ m := Nat.cast_nonneg m
      exact ne_of_gt (by linarith)
    exact (Real.differentiableAt_Gamma he).log (Gamma_pos_of_pos (by linarith)).ne'

  have hD (t : ℝ) (ht : 0 < t) :
      HasDerivAt logProfilePeak (log t-deriv (log ∘ Gamma) (1+t)) t := by
    have h₁ := (hasDerivAt_id t).mul ((hasDerivAt_log ht.ne').sub_const 1)
    have h₂ := (hG t ht).hasDerivAt.comp t ((hasDerivAt_id t).const_add 1)
    convert h₁.sub h₂ using 1
    · rfl
    · simp [id_eq,ht.ne']
  apply antitoneOn_of_deriv_nonpos (convex_Ioi _)
  · exact fun t ht ↦ (hD t ht).continuousAt.continuousWithinAt
  · rw [interior_Ioi]
    exact fun t ht ↦ (hD t ht).differentiableAt.differentiableWithinAt
  · rw [interior_Ioi]
    intro t ht
    have ht' : 0 < t := ht
    have h := convexOn_log_Gamma.slope_le_of_hasDerivAt ht
      (show 1+t ∈ Ioi (0 : ℝ) from (by positivity : 0 < 1+t)) (by linarith : t < 1+t) (hG t ht).hasDerivAt
    rw [slope_fun_def_field] at h
    change (log (Gamma (1+t))-log (Gamma t))/(1+t-t) ≤ deriv (log ∘ Gamma) (1+t) at h
    rw [show 1+t-t=1 by ring,div_one,add_comm 1 t,
      Gamma_add_one (ne_of_gt ht),log_mul (ne_of_gt ht) (Gamma_pos_of_pos ht).ne',
      add_sub_cancel_right] at h
    rw [add_comm t 1] at h
    rw [(hD t ht).deriv]
    linarith

/-- The power mean is monotone for a nonempty nonnegative sample. -/
theorem power_mean_mono {n : ℕ} (hn : 0 < n) (d : Fin n → ℝ)
    (hd : ∀ i, 0 ≤ d i) {p q : ℝ} (hp : 0 < p) (hpq : p ≤ q) :
    ((∑ i, (d i)^p)/(n : ℝ))^(1/p) ≤
      ((∑ i, (d i)^q)/(n : ℝ))^(1/q) := by
  have hN : 0 < (n : ℝ) := by exact_mod_cast hn
  have hq := hp.trans_le hpq
  have hpq' : 1 ≤ q/p := (le_div_iff₀ hp).mpr (by simpa using hpq)
  have hw : (∑ _i : Fin n, (n : ℝ)⁻¹) = 1 := by simp [hN.ne']
  have hj := (convexOn_rpow hpq').map_sum_le (t := Finset.univ)
    (w := fun _ : Fin n ↦ (n : ℝ)⁻¹) (p := fun i ↦ d i ^ p)
    (fun _ _ ↦ inv_nonneg.mpr hN.le) hw (fun i _ ↦ rpow_nonneg (hd i) p)
  simp only [smul_eq_mul, ← Finset.mul_sum, ← div_eq_inv_mul] at hj
  have hpow (i : Fin n) : ((d i)^p)^(q/p) = (d i)^q := by
    rw [← rpow_mul (hd i),show p*(q/p)=q by field_simp]
  simp_rw [hpow] at hj
  rw [← Finset.sum_div, ← Finset.sum_div] at hj
  have hs : 0 ≤ (∑ i, (d i)^p)/(n : ℝ) :=
    div_nonneg (Finset.sum_nonneg fun i _ ↦ rpow_nonneg (hd i) _) hN.le
  have h := rpow_le_rpow (rpow_nonneg hs _) hj (one_div_nonneg.mpr hq.le)
  rwa [← rpow_mul hs, show (q/p)*(1/q)=1/p by field_simp] at h

/-- For shape at least the reciprocal of the smaller extreme mass, the
extreme-only bound on the optimized half profile is below the uniform. -/
theorem extreme_tail_negative {m t : ℝ} (ht : 0 < t) (htm : t ≤ m) :
    logProfilePeak t-t*log m < 0 := by
  have hΓ := gamma_left_tangent ht
  have hℓ := log_le_log ht htm
  have hγ : eulerMascheroniConstant < 1 := by linarith [gamma_bound]
  have hh : 0 < t*(1-eulerMascheroniConstant) := mul_pos ht (sub_pos.mpr hγ)
  unfold logProfilePeak
  nlinarith only [hΓ, mul_le_mul_of_nonneg_left hℓ ht.le, hh]

end UnivariateML.AF3GEDProfile
end
