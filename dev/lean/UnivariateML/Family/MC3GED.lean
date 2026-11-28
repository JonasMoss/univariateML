module

public import UnivariateML.Family.AE13GED
public import UnivariateML.Generic.AE11Occupied
import UnivariateML.Generic.W1Bounds
import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics
import Mathlib.Analysis.Real.Pi.Bounds

set_option linter.style.header false

/-! GED with mean and standard deviation held.

## Deviations
The joined result covers score separation, occupied-level almost-everywhere
uniqueness, all-zero residuals and strict off-contact comparison. The
interval comparisons for the named exceptional sample remain open.
-/

@[expose] public section

namespace UnivariateML.MC3GED

open Set Filter Real MeasureTheory
open scoped Topology

noncomputable section

private noncomputable def A (t : ℝ) := Gamma (1 + t)

private noncomputable def V (t : ℝ) := sqrt (Gamma (1 + 3 * t) / (3 * A t))

private noncomputable def P (σ t : ℝ) := V t / (2 * σ * A t)

private noncomputable def penalty (σ t r : ℝ) := (r * V t / σ) ^ (1 / t)

private noncomputable def height {n : ℕ} (x : Fin n → ℝ) (σ : ℝ) (tc : ℝ × ℝ) :=
  P σ tc.1 ^ n * exp (-(∑ i, penalty σ tc.1 |x i - tc.2|))

private theorem A_pos {t : ℝ} (ht : 0 ≤ t) : 0 < A t :=
  Gamma_pos_of_pos (by positivity)

private theorem V_pos {t : ℝ} (ht : 0 ≤ t) : 0 < V t := by
  unfold V
  exact sqrt_pos.mpr (div_pos (Gamma_pos_of_pos (by positivity)) (by positivity [A_pos ht]))

private theorem P_pos {σ t : ℝ} (hσ : 0 < σ) (ht : 0 ≤ t) : 0 < P σ t :=
  div_pos (V_pos ht) (by positivity [A_pos ht])

private theorem height_pos {n : ℕ} (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ)
    {tc : ℝ × ℝ} (ht : 0 ≤ tc.1) : 0 < height x σ tc :=
  mul_pos (pow_pos (P_pos hσ ht) _) (exp_pos _)

private theorem height_eq_exp_logLik {n : ℕ} (x : Fin n → ℝ) {σ t : ℝ} (c : ℝ)
    (hσ : 0 < σ) (ht : 0 < t) :
    height x σ (t,c) = exp (Ged.logLik (1 / t) x (c,σ)) := by
  have ht' : 0 < 1 / t := one_div_pos.mpr ht
  have hg : Ged.sdFactor (1 / t) = V t := by
    unfold Ged.sdFactor V A
    rw [show 3 / (1 / t) = 3 * t by field_simp, one_div_one_div]
    congr 1
    rw [add_comm 1 (3*t), add_comm 1 t, Gamma_add_one (by positivity : 3*t ≠ 0),
      Gamma_add_one ht.ne']
    field_simp [ht.ne', (Gamma_pos_of_pos ht).ne']
  let b := σ / V t
  have hb : 0 < b := div_pos hσ (V_pos ht.le)
  have hprod : b * Ged.sdFactor (1 / t) = σ := by
    rw [hg]
    exact div_mul_cancel₀ _ (V_pos ht.le).ne'
  have hkernel := TwoPieceGED.kernelLogLik_eq ht' hb x c
  rw [hprod] at hkernel
  rw [← hkernel]
  unfold TwoPieceGED.kernelLogLik height
  rw [show 1 / (1 / t) = t from one_div_one_div _, exp_sub]
  have hbase : 2 * b * Gamma (1 + t) = (P σ t)⁻¹ := by
    unfold b P A
    field_simp [(V_pos ht.le).ne', hσ.ne', (Gamma_pos_of_pos (by positivity : 0 < 1+t)).ne']
  have hℓ : exp (-(n : ℝ) * log (2 * b * Gamma (1 + t))) = (P σ t) ^ n := by
    rw [hbase, log_inv, neg_mul_neg, ← log_pow,
      exp_log (pow_pos (P_pos hσ ht.le) _)]
  rw [hℓ, exp_neg]
  congr 3
  apply Finset.sum_congr rfl
  intro i _
  unfold penalty b
  rw [div_div_eq_mul_div]

private theorem gamma_cont {z : ℝ} (hz : 0 < z) : ContinuousAt Gamma z :=
  (differentiableAt_Gamma (fun m ↦ ne_of_gt (lt_of_le_of_lt
    (neg_nonpos.mpr (Nat.cast_nonneg m)) hz))).continuousAt

private theorem A_cont {t : ℝ} (ht : 0 ≤ t) : ContinuousAt A t := by
  unfold A
  exact (gamma_cont (show 0 < 1 + t by positivity)).comp (by fun_prop)

private theorem V_cont {t : ℝ} (ht : 0 ≤ t) : ContinuousAt V t := by
  unfold V
  apply ContinuousAt.sqrt
  have harg : ContinuousAt (fun s : ℝ ↦ 1 + 3 * s) t := by fun_prop
  have hnum : ContinuousAt (fun s : ℝ ↦ Gamma (1 + 3 * s)) t :=
    (gamma_cont (show 0 < 1 + 3 * t by positivity)).comp (f := fun s ↦ 1 + 3 * s) harg
  exact hnum.div ((A_cont ht).const_mul 3) (mul_ne_zero (by norm_num) (A_pos ht).ne')

private theorem P_cont {σ t : ℝ} (hσ : 0 < σ) (ht : 0 ≤ t) : ContinuousAt (P σ) t :=
  (V_cont ht).div ((A_cont ht).const_mul (2 * σ))
    (mul_ne_zero (by positivity) (A_pos ht).ne')

private theorem peak_zero (σ : ℝ) : P σ 0 = 1 / (2 * (sqrt 3 * σ)) := by
  unfold P V A
  simp only [mul_zero, add_zero, Gamma_one, mul_one]
  have h : sqrt (1 / (3 : ℝ)) * sqrt 3 = 1 := by
    rw [← sqrt_mul (by norm_num : (0 : ℝ) ≤ 1 / 3)]
    norm_num
  rw [show sqrt (1 / (3 : ℝ)) = 1 / sqrt 3 from (eq_div_iff (by positivity)).mpr h]
  ring

private theorem normalized_width_limit :
    Tendsto (fun t : ℝ ↦ sqrt 3 * V t) (𝓝 (0 : ℝ)) (𝓝 1) := by
  have h := (V_cont (t := 0) le_rfl).const_mul (sqrt 3)
  have he : sqrt 3 * V 0 = 1 := by
    unfold V A
    rw [← sqrt_mul (by norm_num : (0 : ℝ) ≤ 3)]
    norm_num
  simpa only [he] using h.tendsto

private theorem gamma_log_gap {t : ℝ} (ht : 0 ≤ t) :
    3*log (1+t) - log (1+3*t) ≤ log (Gamma (1+3*t)) - 3*log (Gamma (1+t)) := by
  obtain ⟨_,hv⟩ := convexOn_log_Gamma
  have h := hv (show (2 : ℝ) ∈ Ioi 0 by norm_num)
    (show 2+3*t ∈ Ioi (0 : ℝ) by simp only [mem_Ioi]; positivity)
    (a := (2/3 : ℝ)) (b := (1/3 : ℝ)) (by norm_num) (by norm_num) (by norm_num)
  simp only [Function.comp_apply, smul_eq_mul, Gamma_ofNat_eq_factorial, Nat.factorial_one,
    Nat.cast_one, log_one, mul_zero, zero_add] at h
  rw [show 2/3*2+1/3*(2+3*t)=1+t+1 by ring,
    show 2+3*t=1+3*t+1 by ring] at h
  have h₁ : 0 < 1+t := by positivity
  have h₃ : 0 < 1+3*t := by positivity
  rw [Gamma_add_one h₁.ne', Gamma_add_one h₃.ne',
    log_mul h₁.ne' (Gamma_pos_of_pos h₁).ne',
    log_mul h₃.ne' (Gamma_pos_of_pos h₃).ne'] at h
  linarith

private theorem inside_decay {b : ℝ} (hb₀ : 0 < b) (hb₁ : b < 1) :
    Tendsto (fun t : ℝ ↦ b^(1/t)/t^2) (𝓝[>] 0) (𝓝 0) := by
  have hb : 0 < -log b := neg_pos.mpr (log_neg hb₀ hb₁)
  have ht : Tendsto (fun t : ℝ ↦ 1/t) (𝓝[>] 0) atTop := by
    simpa only [one_div] using (tendsto_inv_nhdsGT_zero (𝕜 := ℝ))
  apply ((tendsto_rpow_mul_exp_neg_mul_atTop_nhds_zero 2 (-log b) hb).comp ht).congr'
  filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with t _
  simp only [Function.comp_def, rpow_two, div_pow, one_pow, neg_neg, rpow_def_of_pos hb₀]
  ring

private theorem log_peak_eq {σ t : ℝ} (hσ : 0 < σ) (ht : 0 ≤ t) :
    log (P σ t) - log (P σ 0) =
      (log (Gamma (1 + 3 * t)) - 3 * log (Gamma (1 + t))) / 2 := by
  have hA := A_pos ht
  have hV := V_pos ht
  have hG : 0 < Gamma (1 + 3 * t) := Gamma_pos_of_pos (by positivity)
  have hz : 0 < 2 * σ := by positivity
  unfold P
  rw [log_div hV.ne' (mul_pos hz hA).ne']
  unfold V
  rw [log_sqrt (by positivity), log_div hG.ne' (by positivity : 3 * A t ≠ 0),
    log_mul (by norm_num : (3 : ℝ) ≠ 0) hA.ne', log_mul hz.ne' hA.ne']
  simp only [A, mul_zero, add_zero, Gamma_one, mul_one]
  rw [log_div (sqrt_pos.2 (by norm_num : (0 : ℝ) < 1 / 3)).ne' hz.ne',
    log_sqrt (by norm_num : (0 : ℝ) ≤ 1 / 3),
    log_div (by norm_num : (1 : ℝ) ≠ 0) (by norm_num : (3 : ℝ) ≠ 0), log_one]
  ring

private theorem log_peak_gap {σ t : ℝ} (hσ : 0 < σ) (ht : t ∈ Ioc (0 : ℝ) 1) :
    t ^ 2 / 8 ≤ log (P σ t) - log (P σ 0) := by
  rw [log_peak_eq hσ ht.1.le]
  have hb : 0 < 1 + t := by positivity [ht.1]
  have h3 : 0 < 1 + 3 * t := by positivity [ht.1]
  have hp : 0 < (1 + t) ^ 3 := pow_pos hb _
  have hl := one_sub_inv_le_log_of_pos (div_pos hp h3)
  rw [inv_div, log_div hp.ne' h3.ne', log_pow] at hl
  have hcap : (1 + t) ^ 3 ≤ 8 := by
    have h := pow_le_pow_left₀ hb.le (show 1 + t ≤ 2 by linarith [ht.2]) 3
    norm_num at h ⊢
    exact h
  have hquad : t ^ 2 / 4 ≤ 1 - (1 + 3 * t) / (1 + t) ^ 3 := by
    rw [le_sub_iff_add_le', ← mul_le_mul_iff_right₀ hp]
    rw [mul_add, mul_comm ((1+t)^3) ((1+3*t)/(1+t)^3), div_mul_cancel₀ _ hp.ne', mul_one]
    have h := mul_le_mul_of_nonneg_left hcap (by positivity : 0 ≤ t ^ 2 / 4)
    nlinarith [mul_nonneg ht.1.le (sq_nonneg t)]
  linarith [gamma_log_gap ht.1.le]

private theorem log_gamma_deriv {u : ℝ} (hu : 0 < u) :
    HasDerivAt (fun u ↦ log (Real.Gamma u)) (UnivariateML.Gamma.digamma u) u :=
  (((hasDerivAt_Gamma_of_pos hu).log (Gamma_pos_of_pos hu).ne').differentiableAt).hasDerivAt

private theorem log_gamma_ratio_strict :
    StrictMonoOn (fun t : ℝ ↦ log (A (3*t)) - 3*log (A t)) (Ioi 0) := by
  let f (t : ℝ) := log (A (3*t)) - 3*log (A t)
  have hd (t : ℝ) (ht : 0 < t) :
      HasDerivAt f
        (3 * (UnivariateML.Gamma.digamma (1+3*t) - UnivariateML.Gamma.digamma (1+t))) t := by
    have h₁ := (log_gamma_deriv (show 0 < 1+t by positivity)).comp t
      ((hasDerivAt_id t).const_add (1 : ℝ))
    have h₃ := (log_gamma_deriv (show 0 < 1+3*t by positivity)).comp t
      (((hasDerivAt_id t).const_mul (3 : ℝ)).const_add 1)
    convert h₃.sub (h₁.const_mul (3 : ℝ)) using 1
    · funext u
      simp only [f, A, Function.comp_apply, Pi.sub_apply, id_eq]
    · ring
  apply strictMonoOn_of_deriv_pos (convex_Ioi 0)
    (fun t ht ↦ (hd t ht).continuousAt.continuousWithinAt)
  intro t ht
  have ht' : 0 < t := interior_subset ht
  rw [(hd t ht').deriv]
  have h := UnivariateML.Gamma.scoreGap_strictAnti
    (show 1+t ∈ Ioi (0 : ℝ) by exact add_pos one_pos ht')
    (show 1+3*t ∈ Ioi (0 : ℝ) by exact add_pos one_pos (mul_pos (by norm_num) ht'))
    (show 1+t < 1+3*t by linarith)
  unfold UnivariateML.Gamma.scoreGap at h
  have hl := log_lt_log (show 0 < 1+t by positivity) (show 1+t < 1+3*t by linarith)
  linarith

private theorem inside_strict {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {σ c : ℝ}
    (hσ : 0 < σ) (hx : ∀ i, |x i - c| < sqrt 3 * σ) :
    ∃ p ∈ Ici (1 : ℝ), -(n : ℝ) * log (2 * (sqrt 3 * σ)) < Ged.logLik p x (c,σ) := by
  let r := sqrt 3 * σ
  have hr : 0 < r := by dsimp [r]; positivity
  have hN : 0 < (n : ℝ) := by exact_mod_cast hn
  obtain ⟨j, _, hj⟩ := Finset.exists_max_image Finset.univ (fun i ↦ |x i - c|)
    ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  let d := |x j - c|
  have hd : 0 ≤ d := abs_nonneg _
  have hin : d < r := hx j
  have hdc (i : Fin n) : |x i - c| ≤ d := hj i (Finset.mem_univ i)
  let β := (1 + d / r) / 2
  have hβ : 0 < β := by dsimp [β]; positivity
  have hβ₁ : β < 1 := by dsimp [β]; linarith [(div_lt_one hr).mpr hin]
  have hβd : d / r < β := by dsimp [β]; linarith [(div_lt_one hr).mpr hin]
  have hlim : Tendsto (fun t ↦ d * V t / σ) (𝓝[>] 0) (𝓝 (d / r)) := by
    convert ((normalized_width_limit.mono_left
      (nhdsWithin_le_nhds (s := Ioi (0 : ℝ)))).const_mul (d / r)) using 1
    · funext t
      dsimp [r]
      field_simp [show sqrt (3 : ℝ) ≠ 0 by positivity, hσ.ne']
    · rw [mul_one]
  have hsmall := (inside_decay hβ hβ₁).eventually (gt_mem_nhds (by norm_num : (0 : ℝ) < 1/8))
  have hPos : ∀ᶠ t : ℝ in 𝓝[>] 0, 0 < t := self_mem_nhdsWithin
  have hLt : ∀ᶠ t : ℝ in 𝓝[>] 0, t < 1 :=
    mem_nhdsWithin_of_mem_nhds (Iio_mem_nhds zero_lt_one)
  have hev := hPos.and (hLt.and ((hlim.eventually (gt_mem_nhds hβd)).and hsmall))
  obtain ⟨w, hw, hw₁, hwidth, hdecay⟩ := hev.exists
  have hwE : w ∈ Ioc (0 : ℝ) 1 := ⟨hw, hw₁.le⟩
  have hloss : ∑ i, penalty σ w |x i-c| < (n : ℝ) * (w ^ 2 / 8) := by
    have hsmall' : β ^ (1 / w) < w ^ 2 / 8 := by
      have hh := (div_lt_iff₀ (sq_pos_of_pos hw)).mp hdecay
      linarith
    calc
      _ ≤ ∑ _ : Fin n, β ^ (1 / w) := by
        apply Finset.sum_le_sum
        intro i _
        apply rpow_le_rpow (by positivity [V_pos hw.le]) _ (by positivity)
        exact (div_le_div_of_nonneg_right
          (mul_le_mul_of_nonneg_right (hdc i) (V_pos hw.le).le) hσ.le).trans hwidth.le
      _ = (n : ℝ) * β ^ (1 / w) := by simp
      _ < _ := mul_lt_mul_of_pos_left hsmall' hN
  have hwin : P σ 0 ^ n < height x σ (w,c) := by
    apply (log_lt_log_iff (pow_pos (P_pos hσ le_rfl) _) (height_pos x hσ hw.le)).mp
    unfold height
    rw [log_mul (pow_pos (P_pos hσ hw.le) _).ne' (exp_pos _).ne',
      log_exp, log_pow, log_pow]
    have h := mul_le_mul_of_nonneg_left (log_peak_gap hσ hwE) hN.le
    linarith
  refine ⟨1 / w, (le_div_iff₀ hw).mpr (by simpa using hw₁.le), ?_⟩
  have h := log_lt_log (pow_pos (P_pos hσ le_rfl) n) hwin
  rw [height_eq_exp_logLik x c hσ hw, log_exp, log_pow, peak_zero,
    one_div, log_inv, mul_neg, ← neg_mul] at h
  exact h

private theorem all_zero {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {m s : ℝ}
    (hs : 0 < s) (hx : ∀ i, x i = m) {p : ℝ} (hp : 1 < p) :
    Ged.logLik p x (m,s) < Ged.logLik 1 x (m,s) := by
  have hp' : 0 < p := zero_lt_one.trans hp
  have ht : 0 < 1 / p := one_div_pos.mpr hp'
  have hmono := log_gamma_ratio_strict ht one_pos
    (by simpa using one_div_lt_one_div_of_lt one_pos hp)
  have hLt : log (P s (1 / p)) < log (P s 1) := by
    have h₁ := log_peak_eq hs ht.le
    have h₂ := log_peak_eq hs (zero_le_one : (0 : ℝ) ≤ 1)
    unfold A at hmono
    linarith
  have hle := (log_lt_log_iff (P_pos hs ht.le) (P_pos hs zero_le_one)).mp hLt
  have he := pow_lt_pow_left₀ hle (P_pos hs ht.le).le hn.ne'
  have hL := height_eq_exp_logLik x m hs ht
  have h1 := height_eq_exp_logLik x m hs one_pos
  rw [one_div_one_div] at hL
  rw [one_div_one] at h1
  rw [← exp_lt_exp, ← hL, ← h1]
  simpa [height, penalty, hx, hp'.ne'] using he

private def spatialScore (m s p z : ℝ) : ℝ :=
  -(p * (|z - m| / (s / Ged.sdFactor p)) ^ p) / (z - m)

private theorem separates {m s p q u v : ℝ} (hs : 0 < s) (hp : 0 < p) (hq : 0 < q)
    (hu : u ≠ m) (hv : v ≠ m) (huv : |u - m| ≠ |v - m|)
    (hU : spatialScore m s p u = spatialScore m s q u)
    (hV : spatialScore m s p v = spatialScore m s q v) : p = q := by
  have hf {p : ℝ} (hp : 0 < p) : 0 < Ged.sdFactor p := by
    unfold Ged.sdFactor
    exact sqrt_pos_of_pos (div_pos (Gamma_pos_of_pos (div_pos (by norm_num) hp))
      (Gamma_pos_of_pos (one_div_pos.mpr hp)))
  let b := s / Ged.sdFactor p
  let c := s / Ged.sdFactor q
  have hb : 0 < b := div_pos hs (hf hp)
  have hc : 0 < c := div_pos hs (hf hq)
  have hlog (z : ℝ) (hz : z ≠ m) (he : spatialScore m s p z = spatialScore m s q z) :
      log p + (log |z - m| - log b) * p = log q + (log |z - m| - log c) * q := by
    have hr := sub_ne_zero.mpr hz
    have ha := abs_pos.mpr hr
    change -(p * (|z - m| / b)^p) / (z - m) = -(q * (|z - m| / c)^q) / (z - m) at he
    have hpow := neg_inj.mp ((div_left_inj₀ hr).mp he)
    have hh := congrArg Real.log hpow
    rw [log_mul hp.ne' (rpow_pos_of_pos (div_pos ha hb) _).ne',
      log_mul hq.ne' (rpow_pos_of_pos (div_pos ha hc) _).ne',
      log_rpow (div_pos ha hb), log_rpow (div_pos ha hc), log_div ha.ne' hb.ne',
      log_div ha.ne' hc.ne'] at hh
    linear_combination hh
  have hne : log |u - m| - log |v - m| ≠ 0 := sub_ne_zero.mpr fun he ↦
    huv (strictMonoOn_log.injOn (abs_pos.mpr (sub_ne_zero.mpr hu))
      (abs_pos.mpr (sub_ne_zero.mpr hv)) he)
  have he : (log |u - m| - log |v - m|) * (p - q) = 0 := by
    linear_combination hlog u hu hU - hlog v hv hV
  exact sub_eq_zero.mp ((mul_eq_zero.mp he).resolve_left hne)

/-- Pointwise score separation, almost-everywhere uniqueness in the
occupied-level chart, the all-zero winner and strict off-contact
uniform comparison for GED with both moments held. -/
theorem held_mean_sd {n k : ℕ} (hn : 0 < n) (x : Fin n → ℝ) (w : Fin k → ℕ)
    (m : ℝ) {s : ℝ} (hs : 0 < s) :
    let L := fun p ↦ Ged.logLik p x (m, s)
    let r := sqrt 3 * s
    let v := AE11Occupied.counts w
    let D := Ici (1 : ℝ)
    let score := fun p z ↦ -(p * (|z-m| / (s / Ged.sdFactor p)) ^ p) / (z-m)
    (∀ p q : ℝ, p ∈ D → q ∈ D → ∀ u z, u ≠ m → z ≠ m → |u-m| ≠ |z-m| →
      score p u = score q u → score p z = score q z → p = q) ∧
    (2 ≤ Fintype.card (AE11Occupied.Occupied w) →
      ∀ᵐ y : Fin (Fintype.card (AE11Occupied.Occupied w)) → ℝ ∂volume,
        ∀ p q : ℝ, p ∈ D → q ∈ D →
          IsMaxOn (fun a ↦ Ged.logLik a (AE5Lomax.expanded v y) (m,s)) D p →
          IsMaxOn (fun a ↦ Ged.logLik a (AE5Lomax.expanded v y) (m,s)) D q → p = q) ∧
    ((∀ i, x i = m) → {p ∈ D | IsMaxOn L D p} = {1}) ∧
    ((∀ i, |x i-m| < r) → ∃ p ∈ D, -(n : ℝ) * log (2*r) < L p) ∧
    ((∃ i, r < |x i-m|) → Tendsto L atTop atBot) := by
  intro L r v D score
  refine ⟨fun p q hp hq u z hu hz hne h₁ h₂ ↦ separates hs
    (zero_lt_one.trans_le hp) (zero_lt_one.trans_le hq) hu hz hne h₁ h₂,
    ?_, ?_, inside_strict hn x hs, (TwoPiece2GED.heldMeanSd_uniformTrace hs x m).2⟩
  · intro h
    have hpos : 0 < Fintype.card (AE11Occupied.Occupied w) := by omega
    filter_upwards [(AE13GED.held_mean_sd v (AE11Occupied.counts_pos w) hpos m hs).2 h]
      with y hy p q hp hq hmp hmq
    exact hy p q ⟨hp, hmp⟩ ⟨hq, hmq⟩
  · intro hx
    ext p
    constructor
    · intro hp
      have hp' : 1 ≤ p := hp.1
      rcases hp'.eq_or_lt with he | hlt
      · exact mem_singleton_iff.mpr he.symm
      · exact ((all_zero hn x hs hx hlt).not_ge (hp.2 (show (1 : ℝ) ∈ D from le_rfl))).elim
    · intro hp
      have he : p = 1 := mem_singleton_iff.mp hp
      subst p
      exact ⟨le_rfl, fun q hq ↦ (show 1 ≤ q from hq).eq_or_lt.elim
        (fun h ↦ h ▸ le_rfl) (fun h ↦ (all_zero hn x hs hx h).le)⟩

/-- The fixed outer radius in the separated-shape example, exactly
`0x1.6c84e093fc0ecp+0`. -/
def outerRadius : ℝ := 0x16c84e093fc0ec / 2^52

/-- Eight zeros, 23 copies of each of the signed inner radius, and 12
copies of each of the signed outer radius. -/
def separatedSample (a : ℝ) : Fin 78 → ℝ :=
  Fin.addCases (motive := fun _ ↦ ℝ) (fun _ : Fin 8 ↦ 0)
    (Fin.addCases (motive := fun _ ↦ ℝ) (fun _ : Fin 23 ↦ a)
      (Fin.addCases (motive := fun _ ↦ ℝ) (fun _ : Fin 23 ↦ -a)
        (Fin.addCases (motive := fun _ ↦ ℝ) (fun _ : Fin 12 ↦ outerRadius)
          (fun _ : Fin 12 ↦ -outerRadius))))

private theorem outerRadius_pos : 0 < outerRadius := by
  norm_num [outerRadius]

private theorem separated_score {a p : ℝ} (hp : 0 < p) :
    Ged.logLik p (separatedSample a) (0,1) =
      78 * log (P 1 (1 / p)) -
        (46 * penalty 1 (1 / p) |a| + 24 * penalty 1 (1 / p) outerRadius) := by
  have ht := one_div_pos.mpr hp
  have h := congrArg log (height_eq_exp_logLik (separatedSample a) 0 one_pos ht)
  rw [one_div_one_div, log_exp] at h
  rw [← h]
  unfold height
  simp only [log_mul (pow_pos (P_pos one_pos ht.le) _).ne' (exp_ne_zero _),
    log_pow, log_exp, separatedSample,
    Fin.sum_univ_add (a := 8) (b := 70),
    Fin.sum_univ_add (a := 23) (b := 47), Fin.sum_univ_add (a := 23) (b := 24),
    Fin.sum_univ_add (a := 12) (b := 12),
    Fin.addCases_left, Fin.addCases_right, sub_zero, abs_zero, abs_neg,
    abs_of_pos outerRadius_pos, penalty, zero_mul, zero_div, zero_rpow hp.ne',
    one_div_one_div, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  ring

private theorem gamma_secant_mono {t u : ℝ} (ht : 0 < t) (htu : t ≤ u) :
    (log (A (3*t)) - log (A t)) / (2*t) ≤
      (log (A (3*u)) - log (A u)) / (2*u) := by
  rcases htu.eq_or_lt with rfl | htu
  · exact le_rfl
  have hu := ht.trans htu
  have ha : (1+t : ℝ) ∈ Ioi 0 := by change 0 < _; positivity
  have hb : (1+3*u : ℝ) ∈ Ioi 0 := by change 0 < _; positivity
  have h₁ := convexOn_log_Gamma.secant_mono_aux2 ha hb
    (show 1+t < 1+3*t by linarith) (show 1+3*t < 1+3*u by linarith)
  have h₂ := convexOn_log_Gamma.secant_mono_aux3 ha hb
    (show 1+t < 1+u by linarith) (show 1+u < 1+3*u by linarith)
  have h := h₁.trans h₂
  simp only [Function.comp_apply] at h
  rw [show 1+3*t-(1+t) = 2*t by ring,
    show 1+3*u-(1+u) = 2*u by ring] at h
  exact h

private theorem log_penalty {t r : ℝ} (ht : 0 < t) (hr : 0 < r) :
    log (penalty 1 t r) =
      (log (A (3*t)) - log (A t)) / (2*t) + log (r / sqrt 3) / t := by
  have hv := V_pos ht.le
  have h₁ := A_pos ht.le
  have h₃ : 0 < Gamma (1 + 3*t) := Gamma_pos_of_pos (by positivity)
  unfold penalty
  rw [div_one, log_rpow (mul_pos hr hv), log_mul hr.ne' hv.ne',
    log_div hr.ne' (by positivity : sqrt (3 : ℝ) ≠ 0), log_sqrt (by norm_num : (0 : ℝ) ≤ 3)]
  unfold V
  rw [log_sqrt (by positivity), log_div h₃.ne' (mul_pos (by norm_num) h₁).ne',
    log_mul (by norm_num : (3 : ℝ) ≠ 0) h₁.ne']
  change _ = (log (Gamma (1 + 3 * t)) - log (A t)) / (2*t) + _
  ring

private theorem penalty_mono {t u r : ℝ} (ht : 0 < t) (htu : t ≤ u)
    (hr : 0 ≤ r) (hr' : r ≤ sqrt 3) : penalty 1 t r ≤ penalty 1 u r := by
  have hu := ht.trans_le htu
  rcases hr.eq_or_lt with he | hr
  · simp [← he, penalty, ht.ne', hu.ne']
  apply (log_le_log_iff (rpow_pos_of_pos (by positivity [V_pos ht.le]) _)
    (rpow_pos_of_pos (by positivity [V_pos hu.le]) _)).mp
  change log (penalty 1 t r) ≤ log (penalty 1 u r)
  rw [log_penalty ht hr, log_penalty hu hr]
  apply add_le_add (gamma_secant_mono ht htu)
  have hlog := log_nonpos (div_nonneg hr.le (by positivity))
    ((div_le_one (by positivity : 0 < sqrt (3 : ℝ))).mpr hr')
  simpa only [div_eq_mul_inv, one_mul] using
    mul_le_mul_of_nonpos_left (one_div_le_one_div_of_le ht htu) hlog

private theorem zero_sample_score {p : ℝ} (hp : 0 < p) :
    Ged.logLik p (fun _ : Fin 78 ↦ 0) (0,1) = 78 * log (P 1 (1/p)) := by
  have ht := one_div_pos.mpr hp
  have h := congrArg log (height_eq_exp_logLik (fun _ : Fin 78 ↦ 0) 0 one_pos ht)
  rw [one_div_one_div, log_exp] at h
  rw [← h]
  simp [height, penalty, zero_rpow hp.ne', log_pow]

/-- A cell upper bound for the named sample, using its smallest inner
radius and the largest shape for the penalty, and the smallest shape
for the peak. This is the comparison used in each finite interval cover. -/
theorem separated_cell_bound {a₀ a u p v : ℝ} (ha₀ : 0 ≤ a₀) (ha : a₀ ≤ a)
    (ha' : a ≤ sqrt 3) (hu : 0 < u) (hup : u ≤ p) (hpv : p ≤ v) :
    let L := fun a p ↦ Ged.logLik p (separatedSample a) (0,1)
    let C := fun p ↦ Ged.logLik p (fun _ : Fin 78 ↦ 0) (0,1)
    L a p ≤ L a₀ v + C u - C v := by
  intro L C
  have hp := hu.trans_le hup
  have hv := hp.trans_le hpv
  have hapos := ha₀.trans ha
  have houter : outerRadius ≤ sqrt 3 := by
    have h : outerRadius ≤ (3 : ℝ)/2 := by norm_num [outerRadius]
    exact h.trans (by nlinarith [sq_sqrt (by norm_num : (0 : ℝ) ≤ 3), sqrt_nonneg 3])
  have hmono := one_div_le_one_div_of_le hp hpv
  have hTail := penalty_mono (one_div_pos.mpr hv) hmono outerRadius_pos.le houter
  have hInner : penalty 1 (1/v) a₀ ≤ penalty 1 (1/p) a :=
    (penalty_mono (one_div_pos.mpr hv) hmono ha₀ (ha.trans ha')).trans (by
      unfold penalty
      apply rpow_le_rpow (by positivity [V_pos (one_div_pos.mpr hp).le]) _
        (one_div_pos.mpr (one_div_pos.mpr hp)).le
      exact div_le_div_of_nonneg_right
        (mul_le_mul_of_nonneg_right ha (V_pos (one_div_pos.mpr hp).le).le) zero_le_one)
  have hPeak : log (P 1 (1/p)) ≤ log (P 1 (1/u)) := by
    have hp' := one_div_pos.mpr hp
    have hu' := one_div_pos.mpr hu
    have h := log_gamma_ratio_strict.monotoneOn hp' hu' (one_div_le_one_div_of_le hu hup)
    have h₁ := log_peak_eq one_pos hp'.le
    have h₂ := log_peak_eq one_pos hu'.le
    unfold A at h
    linarith
  dsimp [L, C]
  rw [separated_score hp, separated_score hv, zero_sample_score hu, zero_sample_score hv,
    abs_of_nonneg hapos, abs_of_nonneg ha₀]
  linarith only [hPeak, hInner, hTail]

private theorem penalty_factor {p a : ℝ} (hp : 0 < p) (ha : 0 ≤ a) :
    penalty 1 (1/p) a = penalty 1 (1/p) (sqrt 3) * (a / sqrt 3)^p := by
  have hV := V_pos (one_div_pos.mpr hp).le
  have hr : 0 < sqrt (3 : ℝ) := by positivity
  simp only [penalty, div_one, one_div_one_div]
  rw [← mul_rpow (mul_nonneg hr.le hV.le) (div_nonneg ha hr.le)]
  congr 1
  field_simp

private theorem gamma_five_halves :
    Gamma (1 + 3 * (1/2)) = (3/2) * Gamma (1 + (1/2)) := by
  rw [show 1 + 3*(1/2 : ℝ) = 3/2 + 1 by norm_num,
    Gamma_add_one (by norm_num : (3/2 : ℝ) ≠ 0)]
  congr 2
  norm_num

private theorem width_half_sq : V (1/2) ^ 2 = 1/2 := by
  unfold V
  rw [sq_sqrt (by positivity [A_pos (by norm_num : (0 : ℝ) ≤ 1/2)]), gamma_five_halves]
  unfold A
  field_simp [(Gamma_pos_of_pos (by norm_num : 0 < 1+(1/2 : ℝ))).ne']

private theorem multiplier_half : penalty 1 (1/2) (sqrt 3) = 3/2 := by
  unfold penalty
  rw [show 1/(1/2 : ℝ) = (2 : ℝ) by norm_num, rpow_two, div_one, mul_pow,
    sq_sqrt (by norm_num), width_half_sq]
  norm_num

/-- The Gaussian member lies strictly below the centered uniform
approach height throughout the radius band in the separated-shape
example. The logarithm comparison is a rational Taylor enclosure. -/
theorem separated_gaussian_below_uniform {a : ℝ}
    (ha : a ∈ Icc (329 / 1000 : ℝ) (331 / 1000)) :
    Ged.logLik 2 (separatedSample a) (0,1) < -(78 : ℝ) * log (2 * sqrt 3) := by
  have ha0 : 0 ≤ a := (by norm_num : (0 : ℝ) ≤ 329 / 1000).trans ha.1
  have hΓ : Gamma (1 + (1/2 : ℝ)) = sqrt π / 2 := by
    rw [add_comm, Gamma_add_one (by norm_num : (1/2 : ℝ) ≠ 0), Gamma_one_half_eq]
    ring
  have hlogΓ : log (Gamma (1 + (1/2 : ℝ))) = log π / 2 - log 2 := by
    rw [hΓ, log_div (sqrt_pos.mpr pi_pos).ne' two_pos.ne', log_sqrt pi_pos.le]
  have hpeak : log (P 1 (1/2)) = -log (2 * sqrt 3) + log (6 / π) / 2 := by
    have h := log_peak_eq one_pos (by norm_num : (0 : ℝ) ≤ 1/2)
    rw [gamma_five_halves, log_mul (by norm_num : (3/2 : ℝ) ≠ 0)
      (Gamma_pos_of_pos (by norm_num : (0 : ℝ) < 1+1/2)).ne', hlogΓ, peak_zero,
      mul_one, one_div (2 * sqrt (3 : ℝ)), log_inv] at h
    rw [log_div (by norm_num : (6 : ℝ) ≠ 0) pi_ne_zero]
    have he : log (3/2 : ℝ) + 2 * log 2 = log 6 := by
      rw [show (6 : ℝ) = (3/2)*2^2 by norm_num, log_mul (by norm_num) (by norm_num), log_pow]
      norm_num
    linarith
  have hlog : log (6 / π) < (67 : ℝ)/100 := by
    have hp : (31 : ℝ)/10 < π := by linarith [pi_gt_d20]
    have hb : 6 / π < (60 : ℝ)/31 := by
      apply (div_lt_iff₀ pi_pos).mpr
      linarith
    have he := (W1Bounds.log_mem_Icc (by norm_num : (1 : ℝ) ≤ 60/31) 4).2
    norm_num [Finset.sum_range_succ] at he
    exact (log_lt_log (div_pos (by norm_num) pi_pos) hb).trans_le (he.trans (by norm_num))
  have ha2 : ((329 : ℝ)/1000)^2 ≤ a^2 := pow_le_pow_left₀ (by norm_num) ha.1 _
  have ho2 : ((142 : ℝ)/100)^2 ≤ outerRadius^2 :=
    pow_le_pow_left₀ (by norm_num) (by norm_num [outerRadius]) _
  have hpen (r : ℝ) : penalty 1 (1/2) r = r^2/2 := by
    unfold penalty
    rw [show 1/(1/2 : ℝ) = 2 by norm_num, rpow_two, div_one, mul_pow, width_half_sq]
    ring
  rw [separated_score (by norm_num : (0 : ℝ) < 2), abs_of_nonneg ha0,
    hpen, hpen, hpeak]
  linarith

private theorem multiplier_one_lt : penalty 1 1 (sqrt 3) < 3 := by
  have hV : V 1 ^ 2 = 2 := by
    unfold V A
    rw [show (1 : ℝ) + 3 * 1 = 4 by norm_num, show (1 : ℝ) + 1 = 2 by norm_num,
      Gamma_two, Gamma_ofNat_eq_factorial, sq_sqrt (by positivity)]
    norm_num [Nat.factorial]
  have hsq : (sqrt 3 * V 1)^2 = (6 : ℝ) := by
    rw [mul_pow, sq_sqrt (by norm_num), hV]
    norm_num
  have hnon : 0 ≤ sqrt 3 * V 1 := mul_nonneg (sqrt_nonneg _) (V_pos zero_le_one).le
  simp only [penalty, div_one, rpow_one]
  nlinarith

private theorem separated_deriv {a p : ℝ} (ha : 0 < a) (hp : 0 < p) :
    HasDerivAt (fun a ↦ Ged.logLik p (separatedSample a) (0,1))
      (-(46 * penalty 1 (1/p) (sqrt 3) * p * (a / sqrt 3)^p / a)) a := by
  have hr : 0 < sqrt (3 : ℝ) := by positivity
  have hbase : 0 < a / sqrt 3 := div_pos ha hr
  have hd := ((hasDerivAt_id a).div_const (sqrt 3)).rpow_const
    (p := p) (Or.inl hbase.ne')
  have h := (hd.const_mul (46 * penalty 1 (1/p) (sqrt 3))).const_sub
    (78 * log (P 1 (1/p)) - 24 * penalty 1 (1/p) outerRadius)
  apply (h.congr_deriv ?_).congr_of_eventuallyEq
  · filter_upwards [Ioi_mem_nhds ha] with b hb
    have hb' : 0 < b := hb
    rw [separated_score hp, abs_of_pos hb', penalty_factor hp hb'.le, id_eq]
    ring
  · simp only [id_eq]
    rw [rpow_sub_one hbase.ne']
    field_simp [ha.ne', hr.ne']

private theorem derivative_separates {a p q : ℝ}
    (ha : a ∈ Icc (329 / 1000 : ℝ) (331 / 1000))
    (hp : p ∈ Icc (1 : ℝ) 2) (hq : q ∈ Icc (8 : ℝ) 100) :
    0 < deriv (fun a ↦ Ged.logLik q (separatedSample a) (0,1) -
      Ged.logLik p (separatedSample a) (0,1)) a := by
  have ha0 : 0 < a := by linarith [ha.1]
  have hp0 : 0 < p := zero_lt_one.trans_le hp.1
  have hq0 : 0 < q := (by norm_num : (0 : ℝ) < 8).trans_le hq.1
  have hr : 0 < sqrt (3 : ℝ) := by positivity
  have hrlo : (5 : ℝ)/3 < sqrt 3 := by
    nlinarith [sq_sqrt (by norm_num : (0 : ℝ) ≤ 3), sqrt_nonneg (3 : ℝ)]
  have hrhi : sqrt (3 : ℝ) < 2 := by
    nlinarith [sq_sqrt (by norm_num : (0 : ℝ) ≤ 3), sqrt_nonneg (3 : ℝ)]
  have hb0 : (1 : ℝ)/7 ≤ a/sqrt 3 := by
    apply (le_div_iff₀ hr).mpr
    linarith [ha.1]
  have hb1 : a/sqrt 3 ≤ (1 : ℝ)/5 := by
    apply (div_le_iff₀ hr).mpr
    linarith [ha.2]
  have hb := div_pos ha0 hr
  have hMp : (3 : ℝ)/2 ≤ penalty 1 (1/p) (sqrt 3) := by
    rw [← multiplier_half]
    exact penalty_mono (by norm_num) (one_div_le_one_div_of_le hp0 hp.2) hr.le le_rfl
  have hMq : penalty 1 (1/q) (sqrt 3) ≤ 3 := by
    apply le_trans _ multiplier_one_lt.le
    apply penalty_mono (one_div_pos.mpr hq0) _ hr.le le_rfl
    exact (div_le_iff₀ hq0).mpr (by linarith [hq.1])
  have hPowP : (1 : ℝ)/49 ≤ (a/sqrt 3)^p := by
    calc
      _ = ((1 : ℝ)/7)^2 := by norm_num
      _ ≤ (a/sqrt 3)^2 := pow_le_pow_left₀ (by norm_num) hb0 _
      _ = (a/sqrt 3)^(2 : ℝ) := by rw [rpow_two]
      _ ≤ _ := rpow_le_rpow_of_exponent_ge hb (hb1.trans (by norm_num)) hp.2
  have hPowQ : (a/sqrt 3)^q ≤ (1 : ℝ)/390625 := by
    calc
      _ ≤ (a/sqrt 3)^(8 : ℝ) :=
        rpow_le_rpow_of_exponent_ge hb (hb1.trans (by norm_num)) hq.1
      _ = (a/sqrt 3)^8 := rpow_natCast _ 8
      _ ≤ ((1 : ℝ)/5)^8 := pow_le_pow_left₀ hb.le hb1 _
      _ = _ := by norm_num
  have hP : 1 ≤ 46 * penalty 1 (1/p) (sqrt 3) * p * (a/sqrt 3)^p / a := by
    apply (le_div_iff₀ ha0).mpr
    have hM0 : 0 ≤ penalty 1 (1/p) (sqrt 3) := (by norm_num : (0 : ℝ) ≤ 3/2).trans hMp
    have h := mul_le_mul (mul_le_mul (mul_le_mul_of_nonneg_left hMp (by norm_num : (0 : ℝ) ≤ 46))
      hp.1 zero_le_one (by positivity)) hPowP (by norm_num)
      (by positivity : 0 ≤ 46 * penalty 1 (1/p) (sqrt 3) * p)
    linarith [ha.2]
  have hQ : 46 * penalty 1 (1/q) (sqrt 3) * q * (a/sqrt 3)^q / a < 1 := by
    apply (div_lt_iff₀ ha0).mpr
    have hM0 : 0 ≤ penalty 1 (1/q) (sqrt 3) := by
      unfold penalty
      exact rpow_nonneg (by positivity [V_pos (one_div_pos.mpr hq0).le]) _
    have h := mul_le_mul (mul_le_mul (mul_le_mul_of_nonneg_left hMq (by norm_num : (0 : ℝ) ≤ 46))
      hq.2 hq0.le (by norm_num)) hPowQ (rpow_nonneg hb.le _)
      (by norm_num : (0 : ℝ) ≤ 46 * 3 * 100)
    linarith [ha.1]
  have hd := ((separated_deriv ha0 hq0).sub (separated_deriv ha0 hp0)).deriv
  change deriv (fun a ↦ Ged.logLik q (separatedSample a) (0,1) -
      Ged.logLik p (separatedSample a) (0,1)) a = _ at hd
  rw [hd]
  linarith

private def clippedProfile (a p : ℝ) : ℝ :=
  Ged.logLik (max 1 p) (separatedSample a) (0,1)

private theorem clipped_continuous : Continuous (Function.uncurry clippedProfile) := by
  let Q : ℝ × ℝ → ℝ := fun z ↦ max 1 z.2
  let T : ℝ × ℝ → ℝ := fun z ↦ 1 / Q z
  have hQ : Continuous Q := continuous_const.max continuous_snd
  have hQpos (z : ℝ × ℝ) : 0 < Q z := zero_lt_one.trans_le (le_max_left _ _)
  have hT : Continuous T := continuous_const.div hQ (fun z ↦ (hQpos z).ne')
  have hTpos (z : ℝ × ℝ) : 0 < T z := one_div_pos.mpr (hQpos z)
  have hV : Continuous (fun z ↦ V (T z)) :=
    continuous_iff_continuousAt.mpr fun z ↦ (V_cont (hTpos z).le).comp hT.continuousAt
  have hP : Continuous (fun z ↦ log (P 1 (T z))) :=
    continuous_iff_continuousAt.mpr fun z ↦ ((P_cont one_pos (hTpos z).le).comp
      hT.continuousAt).log (P_pos one_pos (hTpos z).le).ne'
  have hpow {r : ℝ × ℝ → ℝ} (hr : Continuous r) :
      Continuous (fun z ↦ (r z * V (T z)) ^ (Q z)) :=
    (hr.mul hV).rpow hQ fun z ↦ Or.inr (hQpos z)
  have he : Function.uncurry clippedProfile = fun z ↦
      78 * log (P 1 (T z)) -
        (46 * (|z.1| * V (T z)) ^ (Q z) +
          24 * (outerRadius * V (T z)) ^ (Q z)) := by
    funext z
    change Ged.logLik (Q z) (separatedSample z.1) (0,1) = _
    rw [separated_score (hQpos z)]
    simp only [T, penalty, div_one, one_div_one_div]
  rw [he]
  exact (hP.const_mul 78).sub
    (((hpow continuous_fst.abs).const_mul 46).add ((hpow continuous_const).const_mul 24))

/-- Exact reduction for the named GED sample. The hypotheses are the
strict interval comparisons needed to certify the two opposing envelope
orders and exclude shapes outside the two open intervals. -/
theorem separated_crossing_of_comparisons :
    let L := fun a p ↦ Ged.logLik p (separatedSample a) (0,1)
    (∀ q ∈ Icc (8 : ℝ) 100, L (329 / 1000) q < L (329 / 1000) (111/100)) →
    (∀ p ∈ Icc (1 : ℝ) 2, L (331 / 1000) p < L (331 / 1000) (127/5)) →
    (∀ a ∈ Icc (329 / 1000 : ℝ) (331 / 1000), ∀ p ∈ Ici (1 : ℝ),
      p ∉ Ioo (1 : ℝ) 2 ∪ Ioo (8 : ℝ) 100 → L a p < L a (127/5)) →
    ∃! a, a ∈ Ioo (329 / 1000 : ℝ) (331 / 1000) ∧ ∃ p ∈ Ioo (1 : ℝ) 2,
      ∃ q ∈ Ioo (8 : ℝ) 100,
        IsMaxOn (L a) (Ici 1) p ∧ IsMaxOn (L a) (Ici 1) q := by
  intro L hleft hright hgap
  let a₀ : ℝ := 329 / 1000
  let a₁ : ℝ := 331 / 1000
  let S : Set ℝ := Icc 1 2
  let T : Set ℝ := Icc 8 100
  let lo a := sSup (clippedProfile a '' S)
  let hi a := sSup (clippedProfile a '' T)
  have hLo : Continuous lo := isCompact_Icc.continuous_sSup clipped_continuous
  have hHi : Continuous hi := isCompact_Icc.continuous_sSup clipped_continuous
  have he (a p : ℝ) (hp : 1 ≤ p) : clippedProfile a p = L a p := by
    simp only [clippedProfile, max_eq_right hp, L]
  have hS (a : ℝ) : ∃ p ∈ S, lo a = L a p ∧ ∀ z ∈ S, L a z ≤ L a p := by
    obtain ⟨p, hp, hh, hm⟩ := isCompact_Icc.exists_sSup_image_eq_and_ge
      (f := clippedProfile a) (show S.Nonempty from ⟨1, by norm_num [S]⟩)
      (clipped_continuous.comp (continuous_const.prodMk continuous_id)).continuousOn
    have hp₁ : 1 ≤ p := hp.1
    refine ⟨p, hp, hh.trans (he a p hp₁), fun z hz ↦ ?_⟩
    simpa only [he a p hp₁, he a z (show 1 ≤ z from hz.1)] using hm z hz
  have hT (a : ℝ) : ∃ q ∈ T, hi a = L a q ∧ ∀ z ∈ T, L a z ≤ L a q := by
    obtain ⟨q, hq, hh, hm⟩ := isCompact_Icc.exists_sSup_image_eq_and_ge
      (f := clippedProfile a) (show T.Nonempty from ⟨8, by norm_num [T]⟩)
      (clipped_continuous.comp (continuous_const.prodMk continuous_id)).continuousOn
    have hq₁ : 1 ≤ q := (by norm_num : (1 : ℝ) ≤ 8).trans hq.1
    refine ⟨q, hq, hh.trans (he a q hq₁), fun z hz ↦ ?_⟩
    simpa only [he a q hq₁, he a z ((by norm_num : (1 : ℝ) ≤ 8).trans hz.1)] using hm z hz
  have hstrict : StrictMonoOn (fun a ↦ hi a - lo a) (Icc a₀ a₁) := by
    intro b hb c hc hbc
    obtain ⟨p, hp, hpE, hpM⟩ := hS c
    obtain ⟨q, hq, hqE, hqM⟩ := hT b
    have hcmp : StrictMonoOn (fun a ↦ L a q - L a p) (Icc a₀ a₁) := by
      have hp0 : 0 < p := zero_lt_one.trans_le hp.1
      have hq0 : 0 < q := (by norm_num : (0 : ℝ) < 8).trans_le hq.1
      apply strictMonoOn_of_deriv_pos (convex_Icc _ _)
      · intro z hz
        have hz0 : 0 < z := (by norm_num : (0 : ℝ) < 329 / 1000).trans_le hz.1
        exact ((separated_deriv hz0 hq0).sub (separated_deriv hz0 hp0)).continuousAt
          |>.continuousWithinAt
      · exact fun z hz ↦ derivative_separates (interior_subset hz) hp hq
    have hd := hcmp hb hc hbc
    obtain ⟨p', _, hp'E, hp'M⟩ := hS b
    obtain ⟨q', _, hq'E, hq'M⟩ := hT c
    linarith only [hd, hpE, hqE, hp'E, hq'E, hp'M p hp, hq'M q hq]
  have h₀ : hi a₀ < lo a₀ := by
    obtain ⟨p, _, hp, hm⟩ := hS a₀
    obtain ⟨q, hq, hqE, _⟩ := hT a₀
    rw [hp, hqE]
    exact (hleft q hq).trans_le (hm _ (by norm_num [S]))
  have h₁ : lo a₁ < hi a₁ := by
    obtain ⟨p, hp, hpE, _⟩ := hS a₁
    obtain ⟨q, _, hqE, hm⟩ := hT a₁
    rw [hpE, hqE]
    exact (hright p hp).trans_le (hm _ (by norm_num [T]))
  have ha : a₀ ≤ a₁ := by norm_num [a₀,a₁]
  obtain ⟨a, haI, haE⟩ := intermediate_value_Icc ha
    (hHi.sub hLo).continuousOn (show 0 ∈ Icc (hi a₀ - lo a₀) (hi a₁ - lo a₁) from
      ⟨sub_nonpos.mpr h₀.le, sub_nonneg.mpr h₁.le⟩)
  have hEq : hi a = lo a := sub_eq_zero.mp haE
  have ha' : a ∈ Ioo a₀ a₁ := ⟨lt_of_le_of_ne haI.1 (fun h ↦
    h₀.ne (by simpa only [← h] using hEq)), lt_of_le_of_ne haI.2 (fun h ↦
      h₁.ne (by simpa only [h] using hEq.symm))⟩
  obtain ⟨p, hp, hpE, hpM⟩ := hS a
  obtain ⟨q, hq, hqE, hqM⟩ := hT a
  have htie : L a p = L a q := hpE.symm.trans (hEq.symm.trans hqE)
  have hhigh : L a (127/5) ≤ L a q := hqM _ (by norm_num [T])
  have hpI : p ∈ Ioo (1 : ℝ) 2 := by
    by_contra hn
    have hout : p ∉ Ioo (1 : ℝ) 2 ∪ Ioo (8 : ℝ) 100 := by
      rintro (h | h)
      · exact hn h
      · linarith only [hp.2, h.1]
    exact (hgap a haI p hp.1 hout).not_ge (hhigh.trans_eq htie.symm)
  have hqI : q ∈ Ioo (8 : ℝ) 100 := by
    by_contra hn
    have hout : q ∉ Ioo (1 : ℝ) 2 ∪ Ioo (8 : ℝ) 100 := by
      rintro (h | h)
      · linarith only [hq.1, h.2]
      · exact hn h
    exact (hgap a haI q ((by norm_num : (1 : ℝ) ≤ 8).trans hq.1) hout).not_ge hhigh
  have hmax : IsMaxOn (L a) (Ici 1) p := by
    intro z hz
    by_cases h : z ∈ Ioo (1 : ℝ) 2 ∪ Ioo (8 : ℝ) 100
    · rcases h with hz' | hz'
      · exact hpM z ⟨hz'.1.le, hz'.2.le⟩
      · exact (hqM z ⟨hz'.1.le, hz'.2.le⟩).trans_eq htie.symm
    · exact (hgap a haI z hz h).le.trans (hhigh.trans_eq htie.symm)
  refine ⟨a, ⟨ha', p, hpI, q, hqI, hmax, fun z hz ↦ (hmax hz).trans_eq htie⟩, ?_⟩
  rintro b ⟨hb, p', hp', q', hq', hp'M, hq'M⟩
  obtain ⟨u, hu, huE, huM⟩ := hS b
  obtain ⟨v, hv, hvE, hvM⟩ := hT b
  have hp'₁ : p' ∈ S := ⟨hp'.1.le, hp'.2.le⟩
  have hq'₁ : q' ∈ T := ⟨hq'.1.le, hq'.2.le⟩
  have hlow : lo b = L b p' := huE.trans
    (le_antisymm (hp'M hu.1) (huM p' hp'₁))
  have hhi : hi b = L b q' := hvE.trans
    (le_antisymm (hq'M ((by norm_num : (1 : ℝ) ≤ 8).trans hv.1)) (hvM q' hq'₁))
  apply hstrict.injOn ⟨hb.1.le, hb.2.le⟩ haI
  have he := le_antisymm (hp'M ((by norm_num : (1 : ℝ) ≤ 8).trans hq'.1.le))
    (hq'M hp'.1.le)
  change hi b - lo b = hi a - lo a
  rw [hlow, hhi, he, hEq, sub_self, sub_self]

end
end UnivariateML.MC3GED
end
