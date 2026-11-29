module

public import UnivariateML.Family.J2SkewNormal
public import UnivariateML.Generic.AE11Occupied
public import UnivariateML.Generic.W1Bounds
public import Mathlib.Analysis.Real.Pi.Bounds

set_option linter.style.header false

/-! The exact reflected skew-normal witness uses rational Gaussian CDF
enclosures. The likelihood comparisons use the physical scale. -/

@[expose] public section

open Real Set MeasureTheory
open UnivariateML.SkewLSGaussian

namespace UnivariateML.AE15SN

noncomputable section

private def area (x : ℝ) : ℝ :=
  x - x ^ 3 / 6 + x ^ 5 / 40 - x ^ 7 / 336 + x ^ 9 / 3456 - x ^ 11 / 42240

private def error (x : ℝ) : ℝ := 7 * x ^ 13 / 3594240

private def kernel (x : ℝ) : ℝ :=
  1 - x ^ 2 / 2 + x ^ 4 / 8 - x ^ 6 / 48 + x ^ 8 / 384 - x ^ 10 / 3840

private theorem area_deriv (x : ℝ) : HasDerivAt area (kernel x) x := by
  unfold area kernel
  have H := fun n : ℕ ↦ (hasDerivAt_id x).pow n
  have h := (((((hasDerivAt_id x).sub ((H 3).div_const 6)).add
    ((H 5).div_const 40)).sub ((H 7).div_const 336)).add
    ((H 9).div_const 3456)).sub ((H 11).div_const 42240)
  convert h using 1
  · rfl
  · norm_num
    ring

private theorem error_deriv (x : ℝ) :
    HasDerivAt error (7 * x ^ 12 / 276480) x := by
  unfold error
  convert (((hasDerivAt_id x).pow 13).const_mul 7).div_const 3594240 using 1
  · rfl
  · norm_num
    ring

private theorem kernel_bounds {x : ℝ} (hx : 0 ≤ x) (hX : x ≤ 11/10) :
    kernel x - 7 * x ^ 12 / 276480 ≤ exp (-(x ^ 2 / 2)) ∧
    exp (-(x ^ 2 / 2)) ≤ kernel x + 7 * x ^ 12 / 276480 := by
  have ht : |-(x ^ 2 / 2)| ≤ 1 := by
    rw [abs_neg, abs_of_nonneg (by positivity)]
    nlinarith [sq_nonneg x, mul_nonneg hx (sub_nonneg.mpr hX)]
  have h := exp_bound ht (by decide : 0 < 6)
  have h1 : (∑ i ∈ Finset.range 6, (-(x ^ 2 / 2)) ^ i / i.factorial) = kernel x := by
    norm_num [kernel, Finset.sum_range_succ]
    ring
  have h2 : |-(x ^ 2 / 2)| ^ 6 * (((6 : ℕ).succ : ℝ) / ((6 : ℕ).factorial * ((6 : ℕ) : ℝ))) =
      7 * x ^ 12 / 276480 := by
    rw [abs_neg, abs_of_nonneg (by positivity)]
    norm_num
    ring
  rw [h1, h2] at h
  obtain ⟨ha, hb⟩ := abs_le.mp h
  constructor <;> linarith

private theorem cdf_bounds {x : ℝ} (hx : 0 ≤ x) (hX : x ≤ 11/10) :
    1 + (2 * φ 0) * (area x - error x) ≤ 2 * Φ x ∧
    2 * Φ x ≤ 1 + (2 * φ 0) * (area x + error x) := by
  let c := 2 * φ 0
  let D := Icc (0 : ℝ) (11/10)
  have hc : 0 ≤ c := mul_nonneg (by norm_num) (phi_pos _).le
  have hφ (t : ℝ) : 2 * φ t = c * exp (-(t ^ 2 / 2)) := by
    simp [c, phi_formula, mul_assoc]
  let lo := fun t ↦ 2 * Φ t - c * (area t - error t)
  let hi := fun t ↦ c * (area t + error t) - 2 * Φ t
  have hdlo (t : ℝ) : HasDerivAt lo
      (2 * φ t - c * (kernel t - 7 * t ^ 12 / 276480)) t :=
    ((cdf_hasDerivAt t).const_mul 2).sub
      (((area_deriv t).sub (error_deriv t)).const_mul c)
  have hdhi (t : ℝ) : HasDerivAt hi
      (c * (kernel t + 7 * t ^ 12 / 276480) - 2 * φ t) t :=
    (((area_deriv t).add (error_deriv t)).const_mul c).sub
      ((cdf_hasDerivAt t).const_mul 2)
  have hmonoLo : MonotoneOn lo D := by
    apply monotoneOn_of_deriv_nonneg (convex_Icc _ _)
      (fun t _ ↦ (hdlo t).continuousAt.continuousWithinAt)
      (fun t _ ↦ (hdlo t).differentiableAt.differentiableWithinAt)
    intro t ht
    have ht' : t ∈ D := interior_subset ht
    rw [(hdlo t).deriv, hφ]
    exact sub_nonneg.mpr (mul_le_mul_of_nonneg_left (kernel_bounds ht'.1 ht'.2).1 hc)
  have hmonoHi : MonotoneOn hi D := by
    apply monotoneOn_of_deriv_nonneg (convex_Icc _ _)
      (fun t _ ↦ (hdhi t).continuousAt.continuousWithinAt)
      (fun t _ ↦ (hdhi t).differentiableAt.differentiableWithinAt)
    intro t ht
    have ht' : t ∈ D := interior_subset ht
    rw [(hdhi t).deriv, hφ]
    exact sub_nonneg.mpr (mul_le_mul_of_nonneg_left (kernel_bounds ht'.1 ht'.2).2 hc)
  have hlo := hmonoLo (show 0 ∈ D from ⟨le_rfl, by norm_num⟩) ⟨hx, hX⟩ hx
  have hhi := hmonoHi (show 0 ∈ D from ⟨le_rfl, by norm_num⟩) ⟨hx, hX⟩ hx
  have ha : area 0 = 0 := by norm_num [area]
  have he : error 0 = 0 := by norm_num [error]
  simp only [lo, hi, ha, he, sub_zero, add_zero, mul_zero, cdf_zero] at hlo hhi
  dsimp [c] at hlo hhi
  exact ⟨by linarith, by linarith⟩

private theorem coefficient_bounds :
    (797884 : ℝ) / 1000000 ≤ 2 * φ 0 ∧ 2 * φ 0 ≤ 797885 / 1000000 := by
  have hsq : (2 * φ 0)^2 = 2 / π := by
    simp only [phi_formula, zero_pow (by decide : 2 ≠ 0), zero_div, neg_zero,
      exp_zero, mul_one, mul_pow, div_pow, one_pow, sq_sqrt (by positivity : 0 ≤ 2*π)]
    ring
  have hlo : ((797884 : ℝ) / 1000000)^2 ≤ 2/π := by
    apply (le_div_iff₀ pi_pos).mpr
    nlinarith [pi_lt_d6]
  have hhi : 2/π ≤ ((797885 : ℝ) / 1000000)^2 := by
    apply (div_le_iff₀ pi_pos).mpr
    nlinarith [pi_gt_d6]
  rw [← hsq] at hlo hhi
  have hφ : 0 ≤ 2 * φ 0 := mul_nonneg (by norm_num) (phi_pos _).le
  exact ⟨(sq_le_sq₀ (by norm_num) hφ).mp hlo, (sq_le_sq₀ hφ (by norm_num)).mp hhi⟩

private theorem cdf_pos_arg {x : ℝ} (hx : 0 ≤ x) (hX : x ≤ 11/10)
    (hA : 0 ≤ area x - error x) :
    1 + (797884 : ℝ) / 1000000 * (area x - error x) ≤ 2 * Φ x :=
  (add_le_add_right (mul_le_mul_of_nonneg_right coefficient_bounds.1 hA) 1).trans
    (cdf_bounds hx hX).1

private theorem cdf_neg_arg {x : ℝ} (hx : 0 ≤ x) (hX : x ≤ 11/10)
    (hA : 0 ≤ area x + error x) :
    1 - (797885 : ℝ) / 1000000 * (area x + error x) ≤ 2 * Φ (-x) := by
  rw [cdf_reflect]
  have hB := (cdf_bounds hx hX).2
  have hC := mul_le_mul_of_nonneg_right coefficient_bounds.2 hA
  linarith

private theorem exact_ratio :
    1 < (2 * (437/250 : ℝ)^2 / 7)^7 *
      exp (7 - 2*(437/250 : ℝ)^2 - 7*(357/1000 : ℝ)^2) *
      (2 * Φ (-(1391/2000)))^2 * (2 * Φ (357/2000))^10 *
      (2 * Φ (421/400))^2 := by
  have hm := cdf_neg_arg (x := 1391/2000) (by norm_num) (by norm_num)
    (by norm_num [area, error])
  have hz := cdf_pos_arg (x := 357/2000) (by norm_num) (by norm_num)
    (by norm_num [area, error])
  have hp := cdf_pos_arg (x := 421/400) (by norm_num) (by norm_num)
    (by norm_num [area, error])
  let E : ℝ := 7 - 2*(437/250 : ℝ)^2 - 7*(357/1000 : ℝ)^2
  let M := 1 - 797885 / 1000000 * (area (1391/2000) + error (1391/2000))
  let Z := 1 + 797884 / 1000000 * (area (357/2000) - error (357/2000))
  let P := 1 + 797884 / 1000000 * (area (421/400) - error (421/400))
  calc
    1 < (2 * (437/250 : ℝ)^2 / 7)^7 * (1 + E) * M^2 * Z^10 * P^2 := by
      norm_num [E, M, Z, P, area, error]
    _ ≤ _ := by
      have hE : 1 + E ≤ exp E := by simpa [add_comm] using add_one_le_exp E
      have hM : 0 ≤ M := by norm_num [M, area, error]
      have hZ : 0 ≤ Z := by norm_num [Z, area, error]
      have hP : 0 ≤ P := by norm_num [P, area, error]
      gcongr


private def sample (c : ℝ) : Fin 7 → ℝ := ![-c, 0, 0, 0, 0, 0, c]

private theorem sample_mean (c : ℝ) : Normal.mean (sample c) = 0 := by
  norm_num [Normal.mean, sample, Fin.sum_univ_succ]

private theorem sample_residual (c m : ℝ) : Normal.residual (sample c) m = 2*c^2 + 7*m^2 := by
  norm_num [Normal.residual, sample, Fin.sum_univ_succ]
  ring

private theorem log_phi_zero : log (φ 0) = -log (2 * π) / 2 := by
  rw [phi_formula]
  simp only [zero_pow (by decide : 2 ≠ 0), zero_div, neg_zero, exp_zero, mul_one]
  rw [one_div, log_inv, log_sqrt (by positivity : 0 ≤ 2 * π)]
  ring

private theorem log_factor (a m s t : ℝ) (hs : 0 < s) :
    log (SkewLSSN.density a m s t) =
      log (φ 0) - log s - ((t-m)/s)^2/2 + log (2 * Φ (a*((t-m)/s))) := by
  let z := (t-m)/s
  have hφ : φ z = φ 0 * exp (-(z^2/2)) := by simp [phi_formula]
  change log (((2 * φ z) / s) * Φ (a*z)) = _
  have hC : 0 < 2 * φ 0 := mul_pos two_pos (phi_pos _)
  rw [hφ, show 2 * (φ 0 * exp (-(z^2/2))) = (2*φ 0)*exp (-(z^2/2)) by ring]
  rw [log_mul (div_ne_zero (mul_ne_zero hC.ne' (exp_pos _).ne') hs.ne') (cdf_pos _).ne',
    log_div (mul_ne_zero hC.ne' (exp_pos _).ne') hs.ne',
    log_mul hC.ne' (exp_pos _).ne', log_exp, log_mul two_ne_zero (phi_pos _).ne',
    log_mul two_ne_zero (cdf_pos _).ne']
  ring

private theorem zero_slant (x : Fin 7 → ℝ) (m : ℝ) {s : ℝ} (hs : 0 < s) :
    SkewLSSN.logLik 0 x (m,s) = Normal.logLik x m s := by
  unfold SkewLSSN.logLik
  simp only [log_factor _ _ _ _ hs, zero_mul, cdf_zero,
    show (2 : ℝ) * (1/2) = 1 by norm_num, log_one, add_zero]
  rw [Normal.logLik_formula x m hs, Finset.sum_sub_distrib, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, log_phi_zero]
  have he : (∑ i, ((x i - m) / s)^2 / 2) = Normal.residual x m / (2*s^2) := by
    rw [Normal.residual, Finset.sum_div]
    apply Finset.sum_congr rfl
    intro i _
    rw [div_pow]
    ring
  rw [he]
  ring

private def normalHeight (c : ℝ) : ℝ :=
  Normal.logLik (sample c) 0 (c * sqrt (2/7))

private theorem sd_sample {c m q : ℝ} (hc : 0 < c) (_hq : 0 ≤ q)
    (hm : Normal.residual (sample c) m = q * c^2) :
    Normal.sd (sample c) m = c * sqrt (q/7) := by
  unfold Normal.sd
  rw [hm, show q * c^2 / (7 : ℕ) = c^2 * (q/7) by push_cast; ring,
    sqrt_mul (sq_nonneg c), sqrt_sq hc.le]

private theorem normal_upper {c s : ℝ} (hc : 0 < c) (hs : 0 < s) (m : ℝ) :
    SkewLSSN.logLik 0 (sample c) (m,s) ≤ normalHeight c := by
  rw [zero_slant _ _ hs]
  have hnc : LocationScale.Nonconstant (sample c) := by
    refine ⟨0, 6, ?_⟩
    change -c ≠ c
    linarith
  obtain ⟨_, h⟩ := (Normal.jointMLE (by decide : 0 < 7) hnc
    (Normal.mean (sample c), Normal.sd (sample c) (Normal.mean (sample c)))).mpr rfl
  rw [sample_mean, sd_sample hc (by norm_num : (0 : ℝ) ≤ 2)
    (by rw [sample_residual]; ring)] at h
  exact h (show (m,s) ∈ Normal.domain from ⟨mem_univ _, hs⟩)

private theorem normal_at_sd {c m q : ℝ} (hc : 0 < c) (hq : 0 < q)
    (hm : Normal.residual (sample c) m = q*c^2) :
    Normal.logLik (sample c) m (c * sqrt (q/7)) =
      7 * log (φ 0) - 7 * log (c * sqrt (q/7)) - 7/2 := by
  have hS : 0 < c * sqrt (q/7) := mul_pos hc (sqrt_pos.mpr (by positivity))
  have hSq : sqrt (q/7)^2 = q/7 := sq_sqrt (by positivity)
  rw [Normal.logLik_formula _ _ hS, log_phi_zero, hm, mul_pow, hSq]
  field_simp [hc.ne', hq.ne']
  ring

private theorem face_below_normal {c : ℝ} (hc : 0 < c) {m : ℝ}
    (hm : m = -c ∨ m = c) : FinishSN.face (sample c) m < normalHeight c := by
  have hres : Normal.residual (sample c) m = 9*c^2 := by
    rcases hm with rfl | rfl <;> rw [sample_residual] <;> ring
  unfold FinishSN.face normalHeight
  rw [sd_sample hc (by norm_num : (0 : ℝ) ≤ 9) hres,
    normal_at_sd hc (by norm_num : (0 : ℝ) < 9) hres,
    normal_at_sd hc (by norm_num : (0 : ℝ) < 2) (by rw [sample_residual]; ring)]
  have h : 2 * (c * sqrt (2/7)) < c * sqrt (9/7) := by
    have hh : (2 * sqrt (2/7)) ^ 2 < (sqrt (9/7)) ^ 2 := by
      rw [mul_pow, sq_sqrt (by norm_num : (0 : ℝ) ≤ 2/7), sq_sqrt (by norm_num : (0 : ℝ) ≤ 9/7)]
      norm_num
    have hq := (sq_lt_sq₀ (by positivity) (sqrt_nonneg _)).mp hh
    nlinarith only [mul_lt_mul_of_pos_left hq hc]
  have hlog := log_lt_log (show 0 < 2 * (c * sqrt (2/7)) from by positivity) h
  rw [log_mul two_ne_zero (by positivity : c * sqrt (2/7) ≠ 0)] at hlog
  linarith

private def witnessScale (c : ℝ) : ℝ := c * (250/437)
private def witnessLoc (c : ℝ) : ℝ := -(357/1000) * witnessScale c

private theorem witness_resid {c : ℝ} (hc : 0 < c) (i : Fin 7) :
    (sample c i - witnessLoc c) / witnessScale c = (437/250) * sample 1 i + 357/1000 := by
  have he : sample c i = c * sample 1 i := by
    fin_cases i <;> norm_num [sample]
  rw [he, witnessLoc, witnessScale]
  field_simp [hc.ne']
  ring

private theorem strict_witness {c : ℝ} (hc : 0 < c) :
    normalHeight c < SkewLSSN.logLik (1/2) (sample c) (witnessLoc c,witnessScale c) := by
  let s := witnessScale c
  let m := witnessLoc c
  have hs : 0 < s := by unfold s witnessScale; positivity
  have hN : normalHeight c =
      7 * log (φ 0) - 7 * log (c * sqrt (2/7)) - 7/2 := by
    unfold normalHeight
    exact normal_at_sd hc (by norm_num) (by rw [sample_residual]; ring)
  have hW : SkewLSSN.logLik (1/2) (sample c) (m,s) =
      7 * log (φ 0) - 7 * log s - (2*(437/250 : ℝ)^2 + 7*(357/1000 : ℝ)^2)/2 +
      log (2 * Φ (-(1391/2000))) + 5*log (2 * Φ (357/2000)) + log (2 * Φ (421/400)) := by
    unfold SkewLSSN.logLik
    have hz (i : Fin 7) : (sample c i - m) / s = (437/250) * sample 1 i + 357/1000 :=
      witness_resid hc i
    simp only [log_factor _ _ _ _ hs, hz]
    norm_num [Fin.sum_univ_succ, sample]
    ring
  have hlog : 2 * (log (c * sqrt (2/7)) - log s) =
      log (2 * (437/250 : ℝ)^2 / 7) := by
    rw [← log_div (by positivity : c * sqrt (2/7) ≠ 0) hs.ne']
    calc
      _ = log ((c * sqrt (2/7) / s)^2) := (log_pow _ 2).symm
      _ = _ := congrArg log ?_
    dsimp [s, witnessScale]
    field_simp [hc.ne']
    rw [sq_sqrt (by norm_num : (0 : ℝ) ≤ 2/7)]
    norm_num
  change normalHeight c < SkewLSSN.logLik (1/2) (sample c) (m,s)
  rw [← sub_pos, ← mul_pos_iff_of_pos_left (by norm_num : (0:ℝ) < 2),
    ← exp_lt_exp, exp_zero, hN, hW]
  have he : 2 * ((7 * log (φ 0) - 7 * log s -
        (2*(437/250 : ℝ)^2 + 7*(357/1000 : ℝ)^2)/2 +
      log (2 * Φ (-(1391/2000))) + 5*log (2 * Φ (357/2000)) + log (2 * Φ (421/400))) -
      (7 * log (φ 0) - 7 * log (c * sqrt (2/7)) - 7/2)) =
      7 * log (2 * (437/250 : ℝ)^2 / 7) + (7 - 2*(437/250 : ℝ)^2 - 7*(357/1000 : ℝ)^2) +
      2*log (2*Φ (-(1391/2000))) + 10*log (2*Φ (357/2000)) + 2*log (2*Φ (421/400)) := by
    linarith [hlog]
  rw [he, exp_add, exp_add, exp_add, exp_add]
  simp only [show (7 : ℝ) = (7 : ℕ) by norm_num, show (2 : ℝ) = (2 : ℕ) by norm_num,
    show (10 : ℝ) = (10 : ℕ) by norm_num, exp_nat_mul]
  norm_num only [Nat.cast_ofNat]
  rw [exp_log (mul_pos two_pos (cdf_pos _)), exp_log (mul_pos two_pos (cdf_pos _)),
    exp_log (mul_pos two_pos (cdf_pos _)), exp_log (by norm_num : 0 < (190969 / 218750 : ℝ))]
  have h := exact_ratio
  norm_num at h ⊢
  exact h



private theorem sample_nonconstant {c : ℝ} (hc : 0 < c) :
    LocationScale.Nonconstant (sample c) := by
  refine ⟨0,6,?_⟩
  change -c ≠ c
  linarith

private theorem sample_min {c : ℝ} (hc : 0 < c) (i : Fin 7) :
    sample c 0 ≤ sample c i := by
  fin_cases i <;> simp [sample] <;> linarith

private theorem sample_max {c : ℝ} (hc : 0 < c) (i : Fin 7) :
    sample c i ≤ sample c 6 := by
  fin_cases i <;> simp [sample] <;> linarith

private def reflectIndices : Fin 7 ≃ Fin 7 := Equiv.swap 0 6

private theorem sample_reflect (c : ℝ) (i : Fin 7) :
    sample c (reflectIndices i) = -sample c i := by
  fin_cases i <;> norm_num [reflectIndices, Equiv.swap_apply_def, sample]

private theorem all_free_witness :
    let x : Fin 7 → ℝ := ![-1, 0, 0, 0, 0, 0, 1]
    let D : Set (ℝ × ℝ × ℝ) := univ ×ˢ LocationScale.domain
    let L := fun p : ℝ × ℝ × ℝ ↦ SkewLSSN.logLik p.1 x p.2
    ∃ a m s, a ≠ 0 ∧ 0 < s ∧
      IsMaxOn L D (a,m,s) ∧ IsMaxOn L D (-a,-m,s) := by
  change ∃ a m s, a ≠ 0 ∧ 0 < s ∧
    IsMaxOn (fun p : ℝ × ℝ × ℝ ↦ SkewLSSN.logLik p.1 (sample 1) p.2)
      (univ ×ˢ LocationScale.domain) (a,m,s) ∧
    IsMaxOn (fun p : ℝ × ℝ × ℝ ↦ SkewLSSN.logLik p.1 (sample 1) p.2)
      (univ ×ˢ LocationScale.domain) (-a,-m,s)
  let w : LocationScale.domain :=
    ⟨(witnessLoc 1, witnessScale 1), ⟨mem_univ _, by norm_num [witnessScale]⟩⟩
  let E := LocationScale.inverseEquiv
  have hW := strict_witness (c := 1) one_pos
  have hF : max (FinishSN.face (sample 1) (sample 1 0))
      (FinishSN.face (sample 1) (sample 1 6)) < normalHeight 1 :=
    max_lt (face_below_normal one_pos (Or.inl rfl)) (face_below_normal one_pos (Or.inr rfl))
  obtain ⟨⟨a,q⟩, hq⟩ :=
    (FinishSN.all_free_criterion (sample_nonconstant one_pos) 0 6
      (sample_min one_pos) (sample_max one_pos)).mpr
      ⟨1/2, E w, (hF.trans (by rwa [FinishSN.objective_transfer])).le⟩
  let p := E.symm q
  have hL : ∀ (r : ℝ) (u : LocationScale.domain),
      SkewLSSN.logLik r (sample 1) u ≤ SkewLSSN.logLik a (sample 1) p := by
    intro r u
    have h := hq (mem_univ (r, E u))
    change FinishSN.objective (sample 1) r (E u) ≤ FinishSN.objective (sample 1) a q at h
    rw [show q = E p from (E.apply_symm_apply q).symm] at h
    exact (FinishSN.objective_transfer _ r u) ▸ (FinishSN.objective_transfer _ a p) ▸ h
  have ha : a ≠ 0 := by
    intro hzero
    have h := hL (1/2) w
    rw [hzero] at h
    exact hW.not_ge (h.trans (normal_upper one_pos p.property.2 p.val.1))
  have hp : IsMaxOn (fun p : ℝ × ℝ × ℝ ↦ SkewLSSN.logLik p.1 (sample 1) p.2)
      (univ ×ˢ LocationScale.domain) (a,p.val.1,p.val.2) := by
    intro r hr
    exact hL r.1 ⟨r.2, hr.2⟩
  exact ⟨a,p.val.1,p.val.2,ha,p.property.2,hp,
    (LocScaleSN.reflected_winner (sample 1) reflectIndices (sample_reflect 1) ha hp).2⟩

/-- The all-free finite uniqueness and face criterion on fixed counts,
with distinct reflected winners on the exact seven-observation sample. -/
theorem all_free {k : ℕ} (counts : Fin k → ℕ) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    (
    (∀ x : Fin n → ℝ,
      let z := AE5Lomax.expanded w x
      let L := fun p : ℝ × LocationScale.inverseDomain ↦ FinishSN.objective z p.1 p.2
      ∀ i j, (∀ k, z i ≤ z k) → (∀ k, z k ≤ z j) →
        let B := max (FinishSN.face z (z i)) (FinishSN.face z (z j))
        ((∃ p, IsMaxOn L univ p) ↔ LocationScale.Nonconstant z ∧ ∃ p, B ≤ L p) ∧
        (¬ LocationScale.Nonconstant z → ¬ BddAbove (range L)) ∧
        (LocationScale.Nonconstant z →
          ((¬ ∃ p, IsMaxOn L univ p) ↔ ∀ p, L p < B) ∧
          ((¬ ∃ p, IsMaxOn L univ p) → IsLUB (range L) B))) ∧
    (7 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let z := AE5Lomax.expanded w x
      let L := fun p : ℝ × LocationScale.inverseDomain ↦ FinishSN.objective z p.1 p.2
      ∀ i j, (∀ k, z i ≤ z k) → (∀ k, z k ≤ z j) →
        ((∃! p, IsMaxOn L univ p) ↔ LocationScale.Nonconstant z ∧
          ∃ p, max (FinishSN.face z (z i)) (FinishSN.face z (z j)) ≤ L p))) ∧
    (let x : Fin 7 → ℝ := ![-1, 0, 0, 0, 0, 0, 1]
     let D : Set (ℝ × ℝ × ℝ) := univ ×ˢ LocationScale.domain
     let L := fun p : ℝ × ℝ × ℝ ↦ SkewLSSN.logLik p.1 x p.2
     ∃ a m s, a ≠ 0 ∧ 0 < s ∧
       IsMaxOn L D (a,m,s) ∧ IsMaxOn L D (-a,-m,s)) := by
  intro n w
  exact ⟨AE6SN.all_free w (AE11Occupied.counts_pos counts), all_free_witness⟩


private theorem held_face_upper {c s : ℝ} (hc : 0 < c) (hs : 0 < s) {m : ℝ}
    (hm : m = -c ∨ m = c) :
    log (SkewLSSN.halfNormalEnvelope (sample c) m s) ≤ FinishSN.face (sample c) m := by
  have hEq (i : Fin 7) :
      log (2 * φ ((sample c i - m)/s) / s) =
        log (SkewLSSN.density 0 m s (sample c i)) + log 2 := by
    have hp : 0 < φ ((sample c i - m)/s) / s := div_pos (phi_pos _) hs
    have he : SkewLSSN.density 0 m s (sample c i) = φ ((sample c i - m)/s) / s := by
      unfold SkewLSSN.density
      simp only [zero_mul, cdf_zero]
      ring
    rw [he, show 2 * φ ((sample c i - m)/s) / s = (φ ((sample c i - m)/s) / s) * 2 by ring,
      log_mul hp.ne' two_ne_zero]
  have hx : ∃ i, sample c i ≠ m := by
    rcases hm with hm | hm
    · refine ⟨6, ?_⟩
      rw [hm]
      change c ≠ -c
      linarith
    · refine ⟨0, ?_⟩
      rw [hm]
      change -c ≠ c
      linarith
  have hM := ((Normal.heldMean (by decide : 0 < 7) hx (Normal.sd (sample c) m)).mpr rfl).2
  unfold SkewLSSN.halfNormalEnvelope FinishSN.face
  rw [log_prod (f := fun i : Fin 7 ↦ 2 * φ ((sample c i - m)/s) / s)
    (fun _ _ ↦ (div_pos (mul_pos two_pos (phi_pos _)) hs).ne')]
  simp_rw [hEq]
  rw [Finset.sum_add_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  change SkewLSSN.logLik 0 (sample c) (m,s) + _ ≤ _
  rw [zero_slant _ _ hs]
  exact add_le_add_left (hM (show s ∈ Ioi 0 from hs)) _

private theorem reflect_likelihood (c a m s : ℝ) :
    SkewLSSN.logLik (-a) (sample c) (-m,s) = SkewLSSN.logLik a (sample c) (m,s) := by
  unfold SkewLSSN.logLik
  rw [← reflectIndices.sum_comp (fun j ↦ log (SkewLSSN.density (-a) (-m) s (sample c j)))]
  apply Finset.sum_congr rfl
  intro j _
  simp only [sample_reflect, SkewLSSN.density]
  rw [show (-sample c j - -m) / s = -((sample c j - m)/s) by ring,
    neg_mul_neg]
  simp only [phi_formula, neg_sq]

set_option maxHeartbeats 600000 in
-- The expanded and explicit seven-element samples use different index types.
private theorem held_witness :
    let x : Fin 7 → ℝ := ![-437, 0, 0, 0, 0, 0, 437]
    let L := fun p : ℝ × ℝ ↦ SkewLSSN.logLik p.2 x (p.1,250)
    ∃ m a, a ≠ 0 ∧ IsMaxOn L univ (m,a) ∧ IsMaxOn L univ (-m,-a) := by
  let w : Fin 7 → ℕ := fun _ ↦ 1
  let z := AE5Lomax.expanded w (sample 437)
  let e : Fin (Fintype.card (Σ i, Fin (w i))) ≃ Fin 7 :=
    (Fintype.equivFin _).symm.trans (Equiv.sigmaUnique (Fin 7) fun i ↦ Fin (w i))
  have he (i) : z i = sample 437 (e i) := rfl
  have hL (m a : ℝ) : SkewLSSN.logLik a z (m,250) =
      SkewLSSN.logLik a (sample 437) (m,250) := by
    unfold SkewLSSN.logLik
    simp only [he]
    exact e.sum_comp (fun i ↦ log (SkewLSSN.density a m 250 (sample 437 i)))
  have hE (m : ℝ) : SkewLSSN.halfNormalEnvelope z m 250 =
      SkewLSSN.halfNormalEnvelope (sample 437) m 250 := by
    unfold SkewLSSN.halfNormalEnvelope
    simp only [he]
    exact e.prod_comp (fun i ↦ 2 * φ ((sample 437 i - m) / 250) / 250)
  let i := e.symm 0
  let j := e.symm 6
  have hi : z i = -437 := by rw [he, Equiv.apply_symm_apply]; rfl
  have hj : z j = 437 := by rw [he, Equiv.apply_symm_apply]; rfl
  have hMin (l) : z i ≤ z l := by
    rw [hi, he]
    exact sample_min (by norm_num) (e l)
  have hMax (l) : z l ≤ z j := by
    rw [he, hj]
    exact sample_max (by norm_num) (e l)
  have hs : (0 : ℝ) < 250 := by norm_num
  have hc : (0 : ℝ) < 437 := by norm_num
  have hW := strict_witness hc
  rw [show witnessScale 437 = 250 by norm_num [witnessScale]] at hW
  have hf {m : ℝ} (hm : m = -437 ∨ m = 437) :
      log (SkewLSSN.halfNormalEnvelope (sample 437) m 250) < normalHeight 437 :=
    (held_face_upper hc hs hm).trans_lt (face_below_normal hc hm)
  have hcrit := ((AE6SN.held_omega w (fun _ ↦ by decide) hs).1
    (sample 437) i j hMin hMax).1
  obtain ⟨⟨m,a⟩, hma⟩ := hcrit.mpr ⟨(witnessLoc 437, 1/2), by
    change max (log (SkewLSSN.halfNormalEnvelope z (z i) 250))
      (log (SkewLSSN.halfNormalEnvelope z (z j) 250)) ≤ SkewLSSN.logLik (1/2) z (_,250)
    rw [hi, hj, hE, hE, hL]
    exact ((max_lt (hf (Or.inl rfl)) (hf (Or.inr rfl))).trans hW).le⟩
  let L := fun p : ℝ × ℝ ↦ SkewLSSN.logLik p.2 (sample 437) (p.1,250)
  have hM : IsMaxOn L univ (m,a) := by
    intro p _
    have h := hma (mem_univ p)
    change SkewLSSN.logLik p.2 z (p.1,250) ≤ SkewLSSN.logLik a z (m,250) at h
    rwa [hL, hL] at h
  have ha : a ≠ 0 := by
    intro h
    have hh := isMaxOn_iff.mp hM (witnessLoc 437, 1/2) (mem_univ _)
    change SkewLSSN.logLik (1/2) (sample 437) (witnessLoc 437,250) ≤
      SkewLSSN.logLik a (sample 437) (m,250) at hh
    rw [h] at hh
    exact hW.not_ge (hh.trans (normal_upper hc hs m))
  have hR : IsMaxOn L univ (-m,-a) := by
    intro p _
    have h := isMaxOn_iff.mp hM (-p.1,-p.2) (mem_univ _)
    change SkewLSSN.logLik (-p.2) (sample 437) (-p.1,250) ≤
      SkewLSSN.logLik a (sample 437) (m,250) at h
    rw [reflect_likelihood] at h
    change _ ≤ SkewLSSN.logLik (-a) (sample 437) (-m,250)
    rwa [reflect_likelihood]
  exact ⟨m,a,ha,hM,hR⟩

/-- At held positive scale the stationary and constant-face criteria apply
pointwise, with almost-everywhere finite uniqueness and the exact reflected
witness at scale 250. -/
theorem held_omega {k : ℕ} (counts : Fin k → ℕ) {s : ℝ} (hs : 0 < s) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    let z := fun x : Fin n → ℝ ↦ AE5Lomax.expanded w x
    let L := fun x (p : ℝ × ℝ) ↦ SkewLSSN.logLik p.2 (z x) (p.1,s)
    (∀ x i j, (∀ k, z x i ≤ z x k) → (∀ k, z x k ≤ z x j) →
      let A := SkewLSSN.halfNormalEnvelope (z x) (z x i) s
      let B := SkewLSSN.halfNormalEnvelope (z x) (z x j) s
      let F := max (log A) (log B)
      ((∃ p, IsMaxOn (L x) univ p) ↔ ∃ p : ℝ × ℝ, F ≤ L x p ∧
        deriv (fun m ↦ L x (m,p.2)) p.1 = 0 ∧ deriv (fun a ↦ L x (p.1,a)) p.2 = 0) ∧
      ((∀ k, z x k = z x i) → A = B ∧ ¬ ∃ p, IsMaxOn (L x) univ p)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      ∀ i j, (∀ k, z x i ≤ z x k) → (∀ k, z x k ≤ z x j) →
        let F := max (log (SkewLSSN.halfNormalEnvelope (z x) (z x i) s))
          (log (SkewLSSN.halfNormalEnvelope (z x) (z x j) s))
        ((∃! p, IsMaxOn (L x) univ p) ↔ ∃ p, F ≤ L x p) ∧
        (Function.Injective x → ∀ p, IsMaxOn (L x) univ p → F < L x p)) ∧
    (s = 250 →
      let x : Fin 7 → ℝ := ![-437, 0, 0, 0, 0, 0, 437]
      let L := fun p : ℝ × ℝ ↦ SkewLSSN.logLik p.2 x (p.1,s)
      ∃ m a, a ≠ 0 ∧ IsMaxOn L univ (m,a) ∧ IsMaxOn L univ (-m,-a)) := by
  intro n w z L
  have hw : ∀ i, 0 < w i := AE11Occupied.counts_pos counts
  refine ⟨?_, (AE6SN.held_omega w hw hs).2, fun h ↦ h.symm ▸ held_witness⟩
  intro x i j hi hj
  have h := J2SkewNormal.held_scale_joined w hw x hs i j hi hj
  exact ⟨h.2.1, h.2.2.2.2.2⟩


end

end UnivariateML.AE15SN

end
