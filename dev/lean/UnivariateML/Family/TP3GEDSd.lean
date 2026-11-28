module

public import UnivariateML.Family.TwoPieceGED
public import UnivariateML.Family.SG3Uniform
public import UnivariateML.Generic.TP3Endpoint
public import Mathlib.Analysis.SpecialFunctions.Gamma.BohrMollerup

@[expose] public section

/-! Free-mean GED with held standard deviation, including exact uniform contact. -/

namespace UnivariateML.TP3GEDSd

open Set Filter Real
open scoped Topology BigOperators

/-- Rational extrema and a nonzero rational held standard deviation
cannot be in exact real contact. Finite binary64 data satisfy these
rationality hypotheses when the half-range is formed exactly. -/
theorem rational_halfRange_noContact (lo hi σ : ℚ) (hσ : σ ≠ 0) :
    ((hi : ℝ) - (lo : ℝ)) / 2 ≠ sqrt 3 * (σ : ℝ) := by
  simpa only [Rat.cast_div, Rat.cast_sub, Rat.cast_ofNat] using
    TwoPieceGED.rational_noContact ((hi - lo) / 2) σ hσ

private noncomputable def A (t : ℝ) := Gamma (1 + t)

private noncomputable def V (t : ℝ) := sqrt (Gamma (1 + 3 * t) / (3 * A t))

private noncomputable def P (σ t : ℝ) := V t / (2 * σ * A t)

private noncomputable def penalty (σ t r : ℝ) := (r * V t / σ) ^ (1 / t)

/-- The zero-skew GED likelihood in reciprocal shape and location,
with standard deviation fixed. -/
@[no_expose] noncomputable def height {n : ℕ} (x : Fin n → ℝ) (σ : ℝ) (tc : ℝ × ℝ) :=
  P σ tc.1 ^ n * exp (-(∑ i, penalty σ tc.1 |x i - tc.2|))

private theorem A_pos {t : ℝ} (ht : 0 ≤ t) : 0 < A t :=
  Gamma_pos_of_pos (by positivity)

private theorem V_pos {t : ℝ} (ht : 0 ≤ t) : 0 < V t := by
  unfold V
  exact sqrt_pos.mpr (div_pos (Gamma_pos_of_pos (by positivity)) (by positivity [A_pos ht]))

private theorem P_pos {σ t : ℝ} (hσ : 0 < σ) (ht : 0 ≤ t) : 0 < P σ t :=
  div_pos (V_pos ht) (by positivity [A_pos ht])

private theorem penalty_nonneg (σ t r : ℝ) (hσ : 0 < σ) (hr : 0 ≤ r) :
    0 ≤ penalty σ t r :=
  rpow_nonneg (div_nonneg (mul_nonneg hr (sqrt_nonneg _)) hσ.le) _

private theorem height_pos {n : ℕ} (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ)
    {tc : ℝ × ℝ} (ht : 0 ≤ tc.1) : 0 < height x σ tc :=
  mul_pos (pow_pos (P_pos hσ ht) _) (exp_pos _)

/-- The reciprocal-shape height is the exponential of the GED
log likelihood parametrized by standard deviation. -/
theorem height_eq_exp_logLik {n : ℕ} (x : Fin n → ℝ) {σ t : ℝ} (c : ℝ)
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

private theorem height_cont {n : ℕ} (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ)
    {tc : ℝ × ℝ} (ht : 0 < tc.1) : ContinuousAt (height x σ) tc := by
  unfold height penalty
  apply ((P_cont hσ ht.le).comp continuous_fst.continuousAt).pow n |>.mul
  apply continuous_exp.continuousAt.comp
  apply ContinuousAt.neg
  apply tendsto_finsetSum Finset.univ
  intro i _
  apply ContinuousAt.rpow
  · exact ((continuousAt_const.sub continuous_snd.continuousAt).abs.mul
      ((V_cont ht.le).comp continuous_fst.continuousAt)).div_const σ
  · exact continuousAt_const.div continuous_fst.continuousAt ht.ne'
  · exact Or.inr (one_div_pos.mpr ht)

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

private theorem normalized_penalty_limit :
    Tendsto (fun t : ℝ ↦ (sqrt 3 * V t) ^ (1 / t)) (𝓝[>] 0)
      (𝓝 (exp (-eulerMascheroniConstant))) := by
  simpa [V, A] using SG3Uniform.fixed_skew_contact
    (show (0 : ℝ) ∈ Ioo (-1) 1 by norm_num)

private theorem penalty_eq {σ t r : ℝ} (hσ : 0 < σ) (ht : 0 < t) (hr : 0 ≤ r) :
    penalty σ t r = (sqrt 3 * V t) ^ (1 / t) * (r / (sqrt 3 * σ)) ^ (1 / t) := by
  rw [← mul_rpow (by positivity [V_pos ht.le]) (by positivity)]
  unfold penalty
  field_simp [show sqrt (3 : ℝ) ≠ 0 by positivity]

private theorem clamp_height {n : ℕ} {x : Fin n → ℝ} {σ t a b c : ℝ}
    (hσ : 0 < σ) (ht : 0 < t) (hx : ∀ i, x i ∈ Icc a b) :
    height x σ (t,c) ≤ height x σ (t, min b (max a c)) := by
  unfold height penalty
  apply mul_le_mul_of_nonneg_left _ (pow_nonneg (P_pos hσ ht.le).le _)
  apply exp_le_exp.mpr
  apply neg_le_neg
  apply Finset.sum_le_sum
  intro i _
  apply rpow_le_rpow (by positivity [V_pos ht.le]) _ (by positivity)
  apply div_le_div_of_nonneg_right _ hσ.le
  apply mul_le_mul_of_nonneg_right _ (V_pos ht.le).le
  rcases le_or_gt c a with hc | hc
  · rw [max_eq_left hc, min_eq_right ((hx i).1.trans (hx i).2),
      abs_of_nonneg (sub_nonneg.mpr (hx i).1),
      abs_of_nonneg (sub_nonneg.mpr (hc.trans (hx i).1))]
    linarith
  · rw [max_eq_right hc.le]
    rcases le_or_gt c b with hb | hb
    · rw [min_eq_right hb]
    · rw [min_eq_left hb.le, abs_of_nonpos (sub_nonpos.mpr (hx i).2),
        abs_of_nonpos (sub_nonpos.mpr ((hx i).2.trans hb.le))]
      linarith

private theorem reciprocal_limit :
    Tendsto (fun t : ℝ ↦ 1 / t) (𝓝[>] 0) atTop := by
  simpa only [one_div] using (tendsto_inv_nhdsGT_zero (𝕜 := ℝ))

private theorem peak_limit {σ : ℝ} (hσ : 0 < σ) :
    Tendsto (P σ) (𝓝[>] 0) (𝓝 (1 / (2 * (sqrt 3 * σ)))) := by
  rw [← peak_zero]
  exact (P_cont hσ le_rfl).tendsto.mono_left nhdsWithin_le_nhds

private theorem compact_witness {n : ℕ} (x : Fin n → ℝ) {σ a b w c : ℝ}
    (hσ : 0 < σ) (hx : ∀ i, x i ∈ Icc a b) (hw : w ∈ Ioc 0 1) (hc : c ∈ Icc a b)
    (hcut : ∀ᶠ t in 𝓝[>] 0, ∀ z ∈ Icc a b, height x σ (t, z) < height x σ (w, c)) :
    ∃ y ∈ Ioc (0 : ℝ) 1 ×ˢ (univ : Set ℝ),
      IsMaxOn (height x σ) (Ioc 0 1 ×ˢ univ) y := by
  obtain ⟨δ, hδ, hsmall⟩ :=
    Metric.eventually_nhds_iff.mp (eventually_nhdsWithin_iff.mp hcut)
  let e := min w (δ / 2)
  have he : 0 < e := lt_min hw.1 (half_pos hδ)
  let K := Icc e 1 ×ˢ Icc a b
  have hwK : (w,c) ∈ K := ⟨⟨min_le_left _ _, hw.2⟩, hc⟩
  have hK : IsCompact K := isCompact_Icc.prod isCompact_Icc
  obtain ⟨m, hm, hmax⟩ := hK.exists_isMaxOn ⟨_, hwK⟩
    (fun tc htc ↦ (height_cont x hσ (he.trans_le htc.1.1)).continuousWithinAt)
  refine ⟨m, ⟨⟨he.trans_le hm.1.1, hm.1.2⟩, mem_univ _⟩, ?_⟩
  rintro ⟨t,z⟩ ht
  let z' := min b (max a z)
  have hz' : z' ∈ Icc a b := ⟨le_min (hc.1.trans hc.2) (le_max_left _ _), min_le_left _ _⟩
  apply (clamp_height hσ ht.1.1 hx).trans
  by_cases hte : e ≤ t
  · exact hmax ⟨⟨hte, ht.1.2⟩, hz'⟩
  · have htδ : t < δ := (lt_of_not_ge hte).trans_le
      ((min_le_right w (δ / 2)).trans (by linarith))
    have hdist : dist t 0 < δ := by
      rwa [Real.dist_eq, sub_zero, abs_of_pos ht.1.1]
    exact (hsmall hdist ht.1.1 z' hz').le.trans (hmax hwK)

private theorem outside_attains {n : ℕ} (x : Fin n → ℝ) {σ a b : ℝ}
    (hσ : 0 < σ) (hx : ∀ i, x i ∈ Icc a b) (ha : ∃ i, x i = a) (hb : ∃ i, x i = b)
    (hout : sqrt 3 * σ < (b - a) / 2) :
    ∃ y ∈ Ioc (0 : ℝ) 1 ×ˢ (univ : Set ℝ),
      IsMaxOn (height x σ) (Ioc 0 1 ×ˢ univ) y := by
  let r := sqrt 3 * σ
  let d := (b - a) / 2
  have hr : 0 < r := by dsimp [r]; positivity
  have hd : 0 < d := hr.trans hout
  have hV : Tendsto (fun t ↦ d * V t / σ) (𝓝[>] 0) (𝓝 (d / r)) := by
    convert ((normalized_width_limit.mono_left
      (nhdsWithin_le_nhds (s := Ioi (0 : ℝ)))).const_mul (d / r)) using 1
    · funext t
      dsimp [r]
      field_simp [show sqrt (3 : ℝ) ≠ 0 by positivity, hσ.ne']
    · rw [mul_one]
  have hpen := SG3Localization.uniform_loss_outside ((one_lt_div hr).mpr hout) hV reciprocal_limit
  have hdecay : Tendsto (fun t ↦ P σ t ^ n * exp (-penalty σ t d))
      (𝓝[>] 0) (𝓝 0) := by
    simpa only [penalty, mul_zero, Function.comp_def] using
      ((peak_limit hσ).pow n).mul
        (tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp hpen))
  have hbound (t : ℝ) (ht : 0 < t) (z : ℝ) (hz : z ∈ Icc a b) :
      height x σ (t,z) ≤ P σ t ^ n * exp (-penalty σ t d) := by
    obtain ⟨i, hi⟩ := ha
    obtain ⟨j, hj⟩ := hb
    have hh : ∃ q, d ≤ |x q - z| := by
      by_cases h : d ≤ z - a
      · exact ⟨i, by rw [hi, abs_of_nonpos (sub_nonpos.mpr hz.1)]; linarith⟩
      · exact ⟨j, by rw [hj, abs_of_nonneg (sub_nonneg.mpr hz.2)]; dsimp [d] at *; linarith⟩
    obtain ⟨q, hq⟩ := hh
    unfold height
    apply mul_le_mul_of_nonneg_left _ (pow_nonneg (P_pos hσ ht.le).le _)
    apply exp_le_exp.mpr
    apply neg_le_neg
    apply le_trans _ (Finset.single_le_sum
      (f := fun i ↦ penalty σ t |x i-z|) (fun i _ ↦ penalty_nonneg σ t _ hσ (abs_nonneg _))
      (Finset.mem_univ q))
    exact rpow_le_rpow (by positivity [V_pos ht.le])
      (div_le_div_of_nonneg_right (mul_le_mul_of_nonneg_right hq (V_pos ht.le).le) hσ.le)
      (by positivity)
  have hab : a ≤ b := by dsimp [d] at hd; linarith
  apply compact_witness x hσ hx (w := 1) (c := a) (by norm_num) ⟨le_rfl, hab⟩
  filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ)),
    hdecay.eventually (gt_mem_nhds (height_pos x hσ (tc := (1,a)) (by norm_num)))] with t ht hh
  exact fun z hz ↦ (hbound t ht z hz).trans_lt hh

private theorem gamma_log_gap {t : ℝ} (ht : 0 ≤ t) :
    3*log (1+t) - log (1+3*t) ≤ log (Gamma (1+3*t)) - 3*log (Gamma (1+t)) := by
  obtain ⟨_,hv⟩ := convexOn_log_Gamma
  have h := hv (show (2 : ℝ) ∈ Ioi 0 by norm_num)
    (show 2+3*t ∈ Ioi (0 : ℝ) by simp; positivity)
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

private theorem log_peak_gap {σ t : ℝ} (hσ : 0 < σ) (ht : t ∈ Ioc (0 : ℝ) 1) :
    t ^ 2 / 8 ≤ log (P σ t) - log (P σ 0) := by
  have hA := A_pos ht.1.le
  have hV := V_pos ht.1.le
  have hG : 0 < Gamma (1 + 3 * t) := Gamma_pos_of_pos (by positivity [ht.1])
  have hz : 0 < 2 * σ := by positivity
  have hlog : log (P σ t) - log (P σ 0) =
      (log (Gamma (1 + 3 * t)) - 3 * log (Gamma (1 + t))) / 2 := by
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
  rw [hlog]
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

private theorem inside_attains {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {σ a b : ℝ}
    (hσ : 0 < σ) (hx : ∀ i, x i ∈ Icc a b) (hab : a ≤ b)
    (hin : (b - a) / 2 < sqrt 3 * σ) :
    ∃ y ∈ Ioc (0 : ℝ) 1 ×ˢ (univ : Set ℝ),
      IsMaxOn (height x σ) (Ioc 0 1 ×ˢ univ) y := by
  let c := (a + b) / 2
  let d := (b - a) / 2
  let r := sqrt 3 * σ
  have hr : 0 < r := by dsimp [r]; positivity
  have hd : 0 ≤ d := by dsimp [d]; linarith
  have hc : c ∈ Icc a b := ⟨by dsimp [c]; linarith, by dsimp [c]; linarith⟩
  have hN : (0 : ℝ) < n := by exact_mod_cast hn
  have hdc (i : Fin n) : |x i - c| ≤ d := by
    rw [abs_le]
    exact ⟨by dsimp [d,c]; linarith [(hx i).1], by dsimp [d,c]; linarith [(hx i).2]⟩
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
  apply compact_witness x hσ hx hwE hc
  have hpeak := ((P_cont hσ le_rfl).tendsto.mono_left
    (nhdsWithin_le_nhds (s := Ioi (0 : ℝ)))).pow n
  filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ)),
      hpeak.eventually (gt_mem_nhds hwin)] with t ht hcut z _
  refine lt_of_le_of_lt ?_ hcut
  unfold height
  apply mul_le_of_le_one_right (pow_nonneg (P_pos hσ ht.le).le _)
  exact exp_le_one_iff.mpr (neg_nonpos.mpr (Finset.sum_nonneg fun i _ ↦
    penalty_nonneg σ t _ hσ (abs_nonneg _)))

private noncomputable def count {n : ℕ} (x : Fin n → ℝ) (a : ℝ) : ℝ := by
  classical
  exact ((Finset.univ.filter fun i ↦ x i = a).card : ℝ)

private theorem count_pos {n : ℕ} {x : Fin n → ℝ} {a : ℝ} (ha : ∃ i, x i = a) :
    0 < count x a := by
  classical
  obtain ⟨i, hi⟩ := ha
  unfold count
  have hi' : i ∈ Finset.univ.filter (fun j ↦ x j = a) :=
    Finset.mem_filter.mpr ⟨Finset.mem_univ _, hi⟩
  exact_mod_cast Finset.card_pos.mpr ⟨i, hi'⟩

private theorem split_sum {n : ℕ} (x : Fin n → ℝ) {a b : ℝ} (hab : a < b)
    (f : ℝ → ℝ) :
    (∑ i, f (x i)) = count x a * f a + count x b * f b +
      ∑ i with x i ≠ a ∧ x i ≠ b, f (x i) := by
  classical
  have hsplit (z : ℝ) :
      f z = (if z = a then f a else 0) + (if z = b then f b else 0) +
        (if z ≠ a ∧ z ≠ b then f z else 0) := by
    by_cases ha : z = a
    · subst z
      simp [hab.ne]
    · by_cases hb : z = b
      · subst z
        simp [hab.ne']
      · simp [ha, hb]
  calc
    _ = ∑ i, ((if x i = a then f a else 0) + (if x i = b then f b else 0) +
      (if x i ≠ a ∧ x i ≠ b then f (x i) else 0)) :=
      Finset.sum_congr rfl (fun i _ ↦ hsplit (x i))
    _ = _ := by simp only [Finset.sum_add_distrib, ← Finset.sum_filter,
      Finset.sum_const, nsmul_eq_mul, count]

private theorem endpoint_limit {k l : ℝ} (hk : 0 < k) (hl : 0 < l) :
    Tendsto (fun t ↦ k * (TP3Endpoint.distance k l t) ^ (1 / t) +
      l * (TP3Endpoint.distance l k t) ^ (1 / t)) (𝓝[>] 0) (𝓝 (2 * sqrt (k*l))) := by
  have he (k l : ℝ) (hk : 0 < k) (hl : 0 < l) :
      k * exp ((log l - log k) / 2) = sqrt (k*l) := by
    apply (sq_eq_sq₀ (by positivity) (sqrt_nonneg _)).mp
    rw [mul_pow, sq_sqrt (by positivity), pow_two (exp _), ← exp_add,
      show (log l - log k) / 2 + (log l - log k) / 2 = log l - log k by ring,
      ← log_div hl.ne' hk.ne', exp_log (div_pos hl hk)]
    field_simp
  simpa only [he k l hk hl, he l k hl hk, mul_comm l k, ← two_mul] using
    ((TP3Endpoint.power_limit k l).const_mul k).add
      ((TP3Endpoint.power_limit l k).const_mul l)

/-- Exact uniform approach height at real width contact, with the
geometric mean of the two extreme multiplicities in the penalty. -/
@[no_expose] noncomputable def contactHeight {n : ℕ} (x : Fin n → ℝ)
    (σ a b : ℝ) : ℝ :=
  (1 / (2 * (sqrt 3 * σ))) ^ n *
    exp (-(exp (-eulerMascheroniConstant) * (2 * sqrt (count x a * count x b))))

private theorem contact_bounds {n : ℕ} (x : Fin n → ℝ) {σ a b : ℝ}
    (hσ : 0 < σ) (hx : ∀ i, x i ∈ Icc a b) (ha : ∃ i, x i = a) (hb : ∃ i, x i = b)
    (hcontact : (b - a) / 2 = sqrt 3 * σ) :
    let H := contactHeight x σ a b
    (∀ M > H, ∀ᶠ t in 𝓝[>] 0, ∀ c ∈ Icc a b, height x σ (t,c) < M) ∧
      ∃ c : ℝ → ℝ, (∀ᶠ t in 𝓝[>] 0, t ∈ Ioc 0 1 ∧ c t ∈ Icc a b) ∧
        Tendsto (fun t ↦ height x σ (t,c t)) (𝓝[>] 0) (𝓝 H) := by
  classical
  intro H
  let r := sqrt 3 * σ
  have hr : 0 < r := by dsimp [r]; positivity
  have hab : a < b := by linarith
  let k := count x a
  let l := count x b
  have hk := count_pos ha
  have hl := count_pos hb
  let u := TP3Endpoint.distance k l
  let v := TP3Endpoint.distance l k
  let E := fun t : ℝ ↦ (sqrt 3 * V t) ^ (1 / t)
  let Q := fun t : ℝ ↦ k * (u t) ^ (1 / t) + l * (v t) ^ (1 / t)
  have hE (t : ℝ) (ht : 0 < t) : 0 ≤ E t :=
    rpow_nonneg (mul_nonneg (sqrt_nonneg _) (V_pos ht.le).le) _
  have hU : Tendsto (fun t ↦ P σ t ^ n * exp (-(E t * Q t))) (𝓝[>] 0) (𝓝 H) :=
    ((peak_limit hσ).pow n).mul
      (continuous_exp.continuousAt.tendsto.comp
        ((normalized_penalty_limit.mul (endpoint_limit hk hl)).neg))
  have hnorm (t : ℝ) (ht : 0 < t) (c : ℝ) :
      (∑ i, penalty σ t |x i - c|) =
        E t * (k * (|a - c| / r) ^ (1 / t) + l * (|b - c| / r) ^ (1 / t) +
          ∑ i with x i ≠ a ∧ x i ≠ b, (|x i - c| / r) ^ (1 / t)) := by
    simp_rw [penalty_eq hσ ht (abs_nonneg _), ← Finset.mul_sum]
    rw [split_sum x hab (fun z ↦ (|z - c| / r) ^ (1 / t))]
  have hsmall : ∀ᶠ t in 𝓝[>] (0 : ℝ), t ∈ Ioo (0 : ℝ) 1 := Ioo_mem_nhdsGT zero_lt_one
  refine ⟨?_, ?_⟩
  · intro M hM
    filter_upwards [hsmall, hU.eventually (gt_mem_nhds hM)] with t ht htM c hc
    refine lt_of_le_of_lt ?_ htM
    have he := TP3Endpoint.loss_ge hk hl ht
      (div_nonneg (abs_nonneg (a-c)) hr.le) (div_nonneg (abs_nonneg (b-c)) hr.le)
      (by
        rw [← add_div, le_div_iff₀ hr, abs_of_nonpos (sub_nonpos.mpr hc.1),
          abs_of_nonneg (sub_nonneg.mpr hc.2)]
        linarith)
    have hin : 0 ≤ ∑ i with x i ≠ a ∧ x i ≠ b, (|x i-c| / r) ^ (1/t) :=
      Finset.sum_nonneg (fun i _ ↦ rpow_nonneg (div_nonneg (abs_nonneg _) hr.le) _)
    unfold height
    dsimp only
    rw [hnorm t ht.1]
    exact mul_le_mul_of_nonneg_left (exp_le_exp.mpr (neg_le_neg
      (mul_le_mul_of_nonneg_left (he.trans (le_add_of_nonneg_right hin)) (hE t ht.1))))
      (pow_nonneg (P_pos hσ ht.1.le).le _)
  · let c := fun t ↦ a + r * u t
    have huv (t : ℝ) : u t + v t = 2 := TP3Endpoint.distance_sum _ _ _
    have hu (t : ℝ) : 0 < u t := by unfold u TP3Endpoint.distance; positivity
    have hv (t : ℝ) : 0 < v t := by unfold v TP3Endpoint.distance; positivity
    have hc (t : ℝ) : c t ∈ Icc a b := by
      refine ⟨le_add_of_nonneg_right (mul_nonneg hr.le (hu t).le), ?_⟩
      have he := congrArg (fun y : ℝ ↦ r * y) (huv t)
      have hg := mul_nonneg hr.le (hv t).le
      dsimp only [c]
      linarith only [he, hg, hcontact]
    have hcu (t : ℝ) : |a - c t| / r = u t := by
      rw [abs_of_nonpos (sub_nonpos.mpr (hc t).1)]
      dsimp only [c]
      field_simp [hr.ne']
      ring
    have hcv (t : ℝ) : |b - c t| / r = v t := by
      rw [abs_of_nonneg (sub_nonneg.mpr (hc t).2), div_eq_iff hr.ne']
      have he := congrArg (fun y : ℝ ↦ r * y) (huv t)
      dsimp only [c]
      linarith only [he, hcontact]
    have hclim : Tendsto c (𝓝[>] 0) (𝓝 ((a+b)/2)) := by
      have hucont : ContinuousAt u 0 := by
        unfold u TP3Endpoint.distance
        fun_prop (disch := norm_num)
      have h := ((hucont.const_mul r).const_add a).tendsto.mono_left
        (nhdsWithin_le_nhds (s := Ioi (0 : ℝ)))
      have he : a + r * u 0 = (a+b)/2 := by
        have hu₀ : u 0 = 1 := by norm_num [u, TP3Endpoint.distance]
        rw [hu₀, mul_one]
        linarith
      simpa only [he] using h
    have hint : Tendsto (fun t ↦ ∑ i with x i ≠ a ∧ x i ≠ b,
        (|x i - c t| / r) ^ (1 / t)) (𝓝[>] 0) (𝓝 0) := by
      have hone (i : Fin n) (hi : i ∈ Finset.univ.filter (fun i ↦ x i ≠ a ∧ x i ≠ b)) :
          Tendsto (fun t ↦ (|x i - c t| / r) ^ (1 / t)) (𝓝[>] 0) (𝓝 0) := by
        have hi' := (Finset.mem_filter.mp hi).2
        refine SG3Localization.uniform_loss_inside ?_
          ((tendsto_const_nhds.sub hclim).abs.div_const r) reciprocal_limit ?_
        · apply (div_lt_one hr).mpr
          rw [abs_lt]
          exact ⟨by linarith [lt_of_le_of_ne (hx i).1 hi'.1.symm],
            by linarith [lt_of_le_of_ne (hx i).2 hi'.2]⟩
        · exact Eventually.of_forall (fun _ ↦ div_nonneg (abs_nonneg _) hr.le)
      simpa only [Finset.sum_const_zero] using tendsto_finsetSum _ hone
    refine ⟨c, hsmall.mono (fun t ht ↦ ⟨⟨ht.1, ht.2.le⟩, hc t⟩), ?_⟩
    have htotal := normalized_penalty_limit.mul ((endpoint_limit hk hl).add hint)
    rw [add_zero] at htotal
    apply (((peak_limit hσ).pow n).mul
      (continuous_exp.continuousAt.tendsto.comp htotal.neg)).congr'
    filter_upwards [hsmall] with t ht
    change _ = P σ t ^ n * exp (-(∑ i, penalty σ t |x i-c t|))
    rw [hnorm t ht.1, hcu, hcv]
    rfl

private theorem contact_compare {n : ℕ} (x : Fin n → ℝ) {σ a b : ℝ}
    (hσ : 0 < σ) (hx : ∀ i, x i ∈ Icc a b) (ha : ∃ i, x i = a) (hb : ∃ i, x i = b)
    (he : (b - a) / 2 = sqrt 3 * σ) :
    let D : Set (ℝ × ℝ) := Ioc (0 : ℝ) 1 ×ˢ univ
    let F := height x σ
    let H := contactHeight x σ a b
    ((∃ y ∈ D, IsMaxOn F D y) ↔ ∃ y ∈ D, H ≤ F y) ∧
      ((¬ ∃ y ∈ D, IsMaxOn F D y) → IsLUB (F '' D) H) := by
  intro D F H
  obtain ⟨hcut, c, hc, hlim⟩ := contact_bounds x hσ hx ha hb he
  have ha' : a ≤ b := by obtain ⟨i, hi⟩ := ha; exact hi ▸ (hx i).2
  have hface {M : ℝ} (hM : M ∈ upperBounds (F '' D)) : H ≤ M := by
    apply le_of_tendsto hlim
    exact hc.mono (fun t ht ↦ hM (mem_image_of_mem F ⟨ht.1, mem_univ _⟩))
  have hcmp : (∃ y ∈ D, IsMaxOn F D y) ↔ ∃ y ∈ D, H ≤ F y := by
    constructor
    · rintro ⟨y, hy, hm⟩
      refine ⟨y, hy, hface ?_⟩
      rintro _ ⟨z, hz, rfl⟩
      exact hm hz
    · rintro ⟨y, hy, hyH⟩
      by_cases hgt : ∃ z ∈ D, H < F z
      · obtain ⟨⟨w,z⟩, hwz, hgt⟩ := hgt
        let z' := min b (max a z)
        have hz' : z' ∈ Icc a b := ⟨le_min ha' (le_max_left _ _), min_le_left _ _⟩
        have hw : w ∈ Ioc (0 : ℝ) 1 := hwz.1
        exact compact_witness x hσ hx hw hz' (hcut _ (hgt.trans_le
          (clamp_height hσ hw.1 hx)))
      · push Not at hgt
        exact ⟨y, hy, fun z hz ↦ (hgt z hz).trans hyH⟩
  refine ⟨hcmp, fun hno ↦ ⟨?_, fun _ hM ↦ hface hM⟩⟩
  rintro _ ⟨y, hy, rfl⟩
  exact (lt_of_not_ge (fun hh ↦ hno (hcmp.mpr ⟨y, hy, hh⟩))).le

private theorem extrema {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) :
    ∃ a b : ℝ, (∀ i, x i ∈ Icc a b) ∧ (∃ i, x i = a) ∧ (∃ i, x i = b) := by
  let i : Fin n := ⟨0, hn⟩
  obtain ⟨l, _, hl⟩ := Finset.exists_min_image Finset.univ x ⟨i, Finset.mem_univ _⟩
  obtain ⟨h, _, hh⟩ := Finset.exists_max_image Finset.univ x ⟨i, Finset.mem_univ _⟩
  exact ⟨x l, x h, fun j ↦ ⟨hl j (Finset.mem_univ _), hh j (Finset.mem_univ _)⟩,
    ⟨l, rfl⟩, ⟨h, rfl⟩⟩

/-- A finite fit always exists away from exact width contact. At contact,
the finite candidates must reach the exact optimized uniform trace. -/
private theorem criterion_of_extrema {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ)
    (a b : ℝ) (hx : ∀ i, x i ∈ Icc a b) (ha : ∃ i, x i = a) (hb : ∃ i, x i = b) :
    let D : Set (ℝ × ℝ) := Ioc (0 : ℝ) 1 ×ˢ univ
    let F := height x σ
    let d := (b - a) / 2
    let r := sqrt 3 * σ
    (∃ y ∈ D, IsMaxOn F D y) ↔
      d ≠ r ∨ (d = r ∧ ∃ y ∈ D, contactHeight x σ a b ≤ F y) := by
  intro D F d r
  by_cases he : d = r
  · simp only [he, ne_eq, not_true_eq_false, true_and, false_or]
    exact (contact_compare x hσ hx ha hb he).1
  · have hab : a ≤ b := by obtain ⟨i, hi⟩ := ha; exact hi ▸ (hx i).2
    have hm : ∃ y ∈ D, IsMaxOn F D y := by
      rcases lt_or_gt_of_ne he with h | h
      · exact inside_attains hn x hσ hx hab h
      · exact outside_attains x hσ hx ha hb h
    exact ⟨fun _ ↦ Or.inl he, fun _ ↦ hm⟩

/-- For every nonempty sample, attainment off contact and the comparison
at contact use the actual data extrema. -/
theorem criterion {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ) :
    ∃ a b : ℝ, (∀ i, x i ∈ Icc a b) ∧ (∃ i, x i = a) ∧ (∃ i, x i = b) ∧
      let D : Set (ℝ × ℝ) := Ioc (0 : ℝ) 1 ×ˢ univ
      let F := height x σ
      let d := (b - a) / 2
      let r := sqrt 3 * σ
      (∃ y ∈ D, IsMaxOn F D y) ↔
        d ≠ r ∨ (d = r ∧ ∃ y ∈ D, contactHeight x σ a b ≤ F y) := by
  obtain ⟨a, b, hx, ha, hb⟩ := extrema hn x
  exact ⟨a, b, hx, ha, hb, criterion_of_extrema hn x hσ a b hx ha hb⟩

/-- If the finite fit fails, the half-range is at exact real contact
and the supremum is the contact-penalized uniform height. -/
theorem failure {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {σ : ℝ} (hσ : 0 < σ) :
    let D : Set (ℝ × ℝ) := Ioc (0 : ℝ) 1 ×ˢ univ
    let F := height x σ
    (¬ ∃ y ∈ D, IsMaxOn F D y) →
      ∃ a b : ℝ, (∀ i, x i ∈ Icc a b) ∧ (∃ i, x i = a) ∧ (∃ i, x i = b) ∧
        (b - a) / 2 = sqrt 3 * σ ∧ IsLUB (F '' D) (contactHeight x σ a b) := by
  intro D F hno
  obtain ⟨a, b, hx, ha, hb, hc⟩ := criterion hn x hσ
  have he : (b - a) / 2 = sqrt 3 * σ := by
    by_contra hne
    exact hno (hc.mpr (Or.inl hne))
  exact ⟨a, b, hx, ha, hb, he, (contact_compare x hσ hx ha hb he).2 hno⟩

end UnivariateML.TP3GEDSd

end
