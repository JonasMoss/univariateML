module

public import UnivariateML.Family.GB2CCurvatureChart
public import UnivariateML.Generic.GB4Curvature
public import Mathlib.MeasureTheory.Group.Integral

set_option linter.style.header false

/-! Bounds and normalization in the GB2 mode chart. -/

@[expose] public section

open Real Set MeasureTheory Filter Topology

namespace UnivariateML.GB4Modal

noncomputable section

def mode (v a p q : ℝ) : ℝ :=
  v + log (p / q) / a

def modalLoss (v a p q d : ℝ) : ℝ :=
  let m := mode v a p q
  GBTGB2.logDensity v a p q m - GBTGB2.logDensity v a p q (m + d)

theorem modal_loss_convex (v : ℝ) {a p q : ℝ}
    (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) :
    ConvexOn ℝ univ (modalLoss v a p q) ∧ modalLoss v a p q 0 = 0 ∧
      ∀ d, 0 ≤ modalLoss v a p q d := by
  let A := a * p
  let D := a * q
  have hA : 0 < A := mul_pos ha hp
  have hD : 0 < D := mul_pos ha hq
  let U := modalLoss v a p q
  have hd (d : ℝ) :
      HasDerivAt U (A * D * (exp (a * d) - 1) / (D + A * exp (a * d))) d :=
    GB2CModal.modal_potential_deriv v ha hp hq d
  have he (d : ℝ) :
      deriv U d = D - D * (A + D) / (D + A * exp (a * d)) := by
    rw [(hd d).deriv]
    field_simp [(add_pos hD (mul_pos hA (exp_pos _))).ne']
    ring
  have hmono : Monotone (deriv U) := by
    intro x y hxy
    rw [he, he]
    exact sub_le_sub_left (div_le_div_of_nonneg_left (mul_nonneg hD.le (add_pos hA hD).le)
      (add_pos hD (mul_pos hA (exp_pos _))) (by
        gcongr)) _
  have hc := hmono.convexOn_univ_of_deriv fun d ↦ (hd d).differentiableAt
  have h0 : U 0 = 0 := by simp only [U, modalLoss, add_zero, sub_self]
  refine ⟨hc, h0, fun d ↦ ?_⟩
  have hd0 : HasDerivAt U 0 0 := by
    simpa only [mul_zero, exp_zero, sub_self, zero_div] using hd 0
  rcases lt_trichotomy d 0 with ht | rfl | ht
  · have hz := hc.slope_le_of_hasDerivAt (mem_univ d) (mem_univ 0) ht hd0
    rw [slope_def_field, h0, zero_sub, zero_sub] at hz
    exact by linarith only [(div_le_iff₀ (neg_pos.mpr ht)).mp hz]
  · change 0 ≤ U 0
    rw [h0]
  · have hz := hc.le_slope_of_hasDerivAt (mem_univ 0) (mem_univ d) ht hd0
    rw [slope_def_field, h0, sub_zero, sub_zero] at hz
    simpa only [zero_mul] using (le_div_iff₀ ht).mp hz

private theorem betaKernel_normalized {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    let K := fun u : ℝ ↦ exp ((p - 1) * log u + (q - 1) * log (1 - u))
    IntegrableOn K (Ioo 0 1) ∧ ∫ u in Ioo (0 : ℝ) 1, K u = Beta.normalizer (p, q) := by
  intro K
  have he {z : ℝ} (hz : z ∈ Ioo (0 : ℝ) 1) :
      (K z : ℂ) = (z : ℂ) ^ ((p : ℂ) - 1) * (1 - (z : ℂ)) ^ ((q : ℂ) - 1) := by
    have h₁ : 0 < z := hz.1
    have h₂ : 0 < 1 - z := sub_pos.mpr hz.2
    dsimp [K]
    rw [exp_add, mul_comm (p - 1), mul_comm (q - 1),
      ← rpow_def_of_pos h₁, ← rpow_def_of_pos h₂, Complex.ofReal_mul,
      Complex.ofReal_cpow h₁.le, Complex.ofReal_cpow h₂.le]
    push_cast
    ring
  constructor
  · have hi := (Complex.betaIntegral_convergent
      (show 0 < (p : ℂ).re from hp) (show 0 < (q : ℂ).re from hq)).1
    exact (Integrable.iff_ofReal (𝕜 := ℂ)).mpr
      ((hi.mono_set Ioo_subset_Ioc_self).congr
        ((ae_restrict_mem measurableSet_Ioo).mono fun _ hz ↦ (he hz).symm))
  · apply Complex.ofReal_injective
    rw [← integral_complex_ofReal, ← integral_Ioc_eq_integral_Ioo,
      ← intervalIntegral.integral_of_le zero_le_one]
    trans Complex.betaIntegral p q
    · exact intervalIntegral.integral_congr_Ioo_of_le zero_le_one (fun _ hz ↦ he hz)
    · rw [Complex.betaIntegral_eq_Gamma_mul_div _ _
        (show 0 < (p : ℂ).re from hp) (show 0 < (q : ℂ).re from hq), ← Complex.ofReal_add]
      simp only [Beta.normalizer, Complex.ofReal_div,
        Complex.ofReal_mul, Complex.Gamma_ofReal]

private theorem density_normalized (v : ℝ) {a p q : ℝ} (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) :
    Integrable (fun y ↦ exp (GBTGB2.logDensity v a p q y)) volume ∧
      ∫ y, exp (GBTGB2.logDensity v a p q y) = 1 := by
  let u (y : ℝ) := sigmoid (a * (y - v))
  let d (y : ℝ) := u y * (1 - u y) * a
  let B := Beta.normalizer (p, q)
  let K (z : ℝ) := exp ((p - 1) * log z + (q - 1) * log (1 - z))
  have hB : 0 < B := div_pos (mul_pos (Gamma_pos_of_pos hp) (Gamma_pos_of_pos hq))
    (Gamma_pos_of_pos (add_pos hp hq))
  have hder (y : ℝ) : HasDerivWithinAt u (d y) univ y := by
    apply HasDerivAt.hasDerivWithinAt
    exact (hasDerivAt_sigmoid _).comp y (((hasDerivAt_id y).sub_const v).const_mul a)
      |>.congr_deriv (by dsimp [d]; ring)
  have hu : InjOn u univ := fun x _ y _ h ↦ by
    have he := mul_left_cancel₀ ha.ne' (sigmoid_injective h)
    linarith only [he]
  have hu_range : u '' univ = Ioo 0 1 := by
    rw [← range_sigmoid]
    ext z
    constructor
    · rintro ⟨y, _, hy⟩
      exact ⟨a * (y - v), hy⟩
    · rintro ⟨t, rfl⟩
      refine ⟨v + t / a, mem_univ _, congrArg sigmoid ?_⟩
      field_simp
      ring
  have hid (y : ℝ) : |d y| • (B⁻¹ * K (u y)) = exp (GBTGB2.logDensity v a p q y) := by
    have h₁ : 0 < u y := sigmoid_pos _
    have h₂ : 0 < 1 - u y := sub_pos.mpr (sigmoid_lt_one _)
    have hd : 0 < d y := mul_pos (mul_pos h₁ h₂) ha
    rw [abs_of_pos hd, smul_eq_mul, GBTGB2.logDensity]
    change d y * (B⁻¹ * exp ((p - 1) * log (u y) + (q - 1) * log (1 - u y))) =
      exp (log a - log B + p * log (u y) + q * log (1 - u y))
    rw [show log a - log B + p * log (u y) + q * log (1 - u y) =
      (log (u y) + log (1 - u y) + log a - log B) +
        ((p - 1) * log (u y) + (q - 1) * log (1 - u y)) by ring]
    conv_rhs =>
      rw [exp_add, exp_sub, exp_add, exp_add, exp_log h₁, exp_log h₂, exp_log ha, exp_log hB]
    dsimp [d]
    ring
  have hchange := integrableOn_image_iff_integrableOn_abs_deriv_smul
    MeasurableSet.univ (fun y _ ↦ hder y) hu (fun z ↦ B⁻¹ * K z)
  rw [hu_range] at hchange
  have hI := hchange.mp ((betaKernel_normalized hp hq).1.const_mul B⁻¹)
  simp only [hid, integrableOn_univ] at hI
  refine ⟨hI, ?_⟩
  have h := integral_image_eq_integral_abs_deriv_smul
    MeasurableSet.univ (fun y _ ↦ hder y) hu (fun z ↦ B⁻¹ * K z)
  rw [hu_range] at h
  simp only [hid, Measure.restrict_univ] at h
  rw [← h, integral_const_mul, (betaKernel_normalized hp hq).2, inv_mul_cancel₀ hB.ne']

private theorem modal_losses_bounded {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (C : ℝ) :
    ∃ H, ∀ (v : ℝ) {a p q : ℝ}, 0 < a → 0 < p → 0 < q →
      C ≤ (∑ i, GBTGB2.logDensity v a p q (y i)) / n →
      ∀ i, modalLoss v a p q (y i - mode v a p q) ≤ H := by
  have hnR : (0 : ℝ) < n := by exact_mod_cast hn
  obtain ⟨B, _, hB⟩ := GBTGB2.log_sample_superlevel hn y hne C
  let H := (n : ℝ) * (log B - C)
  refine ⟨H, fun v a p q ha hp hq hlev i ↦ ?_⟩
  let m := mode v a p q
  let f := GBTGB2.logDensity v a p q
  let U := modalLoss v a p q
  have hb := hB v ha hp hq hlev
  have hlogB : f m ≤ log B := by
    have h := log_le_log (exp_pos (f m)) hb.2.1
    simpa only [log_exp] using h
  have hconv := modal_loss_convex v ha hp hq
  have hsum : (∑ l, U (y l - m)) ≤ H := by
    have he (l : Fin n) : U (y l - m) = f m - f (y l) := by
      change f m - f (m + (y l - m)) = _
      rw [show m + (y l - m) = y l by ring]
    simp only [he, Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
      Fintype.card_fin, nsmul_eq_mul, H]
    have h := (le_div_iff₀ hnR).mp hlev
    nlinarith only [mul_le_mul_of_nonneg_left hlogB hnR.le, h]
  exact (Finset.single_le_sum (f := fun l ↦ U (y l - m))
    (fun l _ ↦ hconv.2.2 _) (Finset.mem_univ i)).trans hsum

/-- Modal curvature in the log coordinate. -/
def curvature (a p q : ℝ) : ℝ := a ^ 2 * p * q / (p + q)

private def ratio (p q : ℝ) : ℝ := p / (p + q)

private theorem slope_eq (v : ℝ) {a p q : ℝ} (ha : 0 < a) (hp : 0 < p)
    (hq : 0 < q) (d : ℝ) :
    deriv (modalLoss v a p q) d =
      curvature a p q * ((exp (a * d) - 1) / a) /
        (1 - ratio p q + ratio p q * exp (a * d)) := by
  have hder : HasDerivAt (modalLoss v a p q)
      ((a * p) * (a * q) * (exp (a * d) - 1) / (a * q + a * p * exp (a * d))) d :=
    GB2CModal.modal_potential_deriv v ha hp hq d
  rw [hder.deriv]
  have hpq := add_pos hp hq
  have he : 1 - ratio p q + ratio p q * exp (a * d) =
      (q + p * exp (a * d)) / (p + q) := by
    unfold ratio
    field_simp [hpq.ne']
    ring
  rw [he, show a * q + a * p * exp (a * d) = a * (q + p * exp (a * d)) by ring]
  unfold curvature
  field_simp [ha.ne', hpq.ne', (add_pos hq (mul_pos hp (exp_pos _))).ne']

/-- The centered loss is bounded above and below by quadratic functions
on a bounded interval. Both bounds are uniform in the shape ratio. -/
theorem quadratic_comparison (v : ℝ) {a p q R d : ℝ} (ha : 0 < a)
    (hp : 0 < p) (hq : 0 < q) (hd : |d| ≤ R) :
    curvature a p q * exp (-3 * (a * R)) * d ^ 2 / 2 ≤ modalLoss v a p q d ∧
      modalLoss v a p q d ≤ curvature a p q * exp (3 * (a * R)) * d ^ 2 / 2 := by
  let U := modalLoss v a p q
  have hf (x : ℝ) : HasDerivAt U (deriv U x) x := by
    exact (GB2CModal.modal_potential_deriv v ha hp hq x).congr_deriv
      (GB2CModal.modal_potential_deriv v ha hp hq x).deriv.symm
  have hr : 0 ≤ ratio p q := (div_pos hp (add_pos hp hq)).le
  have hr' : ratio p q ≤ 1 := (div_le_one₀ (add_pos hp hq)).mpr (by linarith)
  have he : deriv U = fun d ↦ curvature a p q * ((exp (a * d) - 1) / a) /
      (1 - ratio p q + ratio p q * exp (a * d)) := funext (slope_eq v ha hp hq)
  have hg (x : ℝ) : HasDerivAt (deriv U) (deriv (deriv U) x) x := by
    rw [he]
    exact (GB2CCurvature.potential_slope_deriv (C := curvature a p q) ha hr hr').congr_deriv
      (GB2CCurvature.potential_slope_deriv (C := curvature a p q) ha hr hr').deriv.symm
  have hU₀ : U 0 = 0 := by simp [U, modalLoss]
  have hderiv₀ : deriv U 0 = 0 := by simp [he]
  apply GB4Curvature.quadratic_bounds hf hg hU₀ hderiv₀ hd
  intro x hx
  have hax : |a * x| ≤ a * R := by
    rw [abs_mul, abs_of_pos ha]
    exact mul_le_mul_of_nonneg_left hx ha.le
  exact GB2CCurvatureChart.modal_curvature_bounds v ha hp hq hax

/-- The reciprocal modal peak is the integral of the centered kernel. -/
private theorem modal_integral (v : ℝ) {a p q : ℝ} (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) :
    Integrable (fun d ↦ exp (-modalLoss v a p q d)) volume ∧
      (∫ d, exp (-modalLoss v a p q d)) = (exp (GBTGB2.logDensity v a p q
        (mode v a p q)))⁻¹ := by
  let m := mode v a p q
  let f (y : ℝ) := exp (GBTGB2.logDensity v a p q y)
  have he (d : ℝ) : exp (-modalLoss v a p q d) = (f m)⁻¹ * f (d + m) := by
    rw [modalLoss, neg_sub, exp_sub, add_comm m d, div_eq_mul_inv, mul_comm]
  have h := density_normalized v ha hp hq
  refine ⟨?_, ?_⟩
  · have hshift := (measurePreserving_add_right (volume : Measure ℝ) m)
      |>.integrable_comp_of_integrable h.1
    simpa only [he, Function.comp_apply] using hshift.const_mul ((f m)⁻¹)
  · simp only [he, integral_const_mul, integral_add_right_eq_self]
    change (f m)⁻¹ * (∫ y, exp (GBTGB2.logDensity v a p q y)) = (f m)⁻¹
    rw [h.2, mul_one]

/-- The reciprocal peaks converge with the centered kernel integral when
the losses at unit distance stay positive on both sides. -/
theorem reciprocal_peak_limit {ι : Type*} {l : Filter ι} [l.IsCountablyGenerated]
    {v a p q : ι → ℝ} {g : ℝ → ℝ} {δ : ℝ}
    (hδ : 0 < δ) (hpos : ∀ᶠ j in l, 0 < a j ∧ 0 < p j ∧ 0 < q j)
    (hl : ∀ᶠ j in l, δ ≤ modalLoss (v j) (a j) (p j) (q j) (-1))
    (hr : ∀ᶠ j in l, δ ≤ modalLoss (v j) (a j) (p j) (q j) 1)
    (ht : ∀ᵐ d ∂volume, Tendsto
      (fun j ↦ exp (-modalLoss (v j) (a j) (p j) (q j) d)) l (𝓝 (g d))) :
    Tendsto (fun j ↦ (exp (GBTGB2.logDensity (v j) (a j) (p j) (q j)
      (mode (v j) (a j) (p j) (q j))))⁻¹) l (𝓝 (∫ d, g d)) := by
  let U (j : ι) := modalLoss (v j) (a j) (p j) (q j)
  have hconv : ∀ᶠ j in l, ConvexOn ℝ univ (U j) ∧ U j 0 = 0 ∧
      (∀ x, 0 ≤ U j x) ∧ δ ≤ U j (-1) ∧ δ ≤ U j 1 := by
    filter_upwards [hpos, hl, hr] with j hj hlj hrj
    obtain ⟨hc, hz, hm⟩ := modal_loss_convex (v j) hj.1 hj.2.1 hj.2.2
    exact ⟨hc, hz, hm, hlj, hrj⟩
  have hM : ∀ᶠ j in l, AEStronglyMeasurable (fun x ↦ exp (-U j x)) volume := by
    filter_upwards [hpos] with j hj
    exact (modal_integral (v j) hj.1 hj.2.1 hj.2.2).1.aestronglyMeasurable
  have hI := GB2CCurvature.normalizing_integral_limit hδ hconv hM ht
  apply hI.congr'
  filter_upwards [hpos] with j hj
  exact (modal_integral (v j) hj.1 hj.2.1 hj.2.2).2

/-- The centered kernel divided by the reciprocal peak is the original
density at the corresponding shifted point. -/
theorem density_eq_kernel (v a p q d : ℝ) :
    exp (-modalLoss v a p q d) /
        (exp (GBTGB2.logDensity v a p q (mode v a p q)))⁻¹ =
      exp (GBTGB2.logDensity v a p q (mode v a p q + d)) := by
  rw [div_inv_eq_mul, modalLoss, neg_sub, ← exp_add]
  congr 1
  ring

/-- Nonconstant log-sample superlevels at bounded power confine the modal
curvature to a positive compact interval, uniformly in the shape ratio. -/
theorem bounded_power_curvature {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (c P : ℝ) :
    ∃ L B : ℝ, 0 < L ∧ ∀ (v : ℝ) {a p q : ℝ}, 0 < a → 0 < p → 0 < q →
      a ≤ P → c ≤ (∑ i, GBTGB2.logDensity v a p q (y i)) / n →
      L ≤ curvature a p q ∧ curvature a p q ≤ B := by
  obtain ⟨_, M, hpeak⟩ := GBTGB2.log_sample_superlevel hn y hne c
  obtain ⟨K, hloss⟩ := modal_losses_bounded hn y hne c
  obtain ⟨i, j, hij⟩ := hne
  let gap := |y i - y j| / 2
  have hgap : 0 < gap := half_pos (abs_pos.mpr (sub_ne_zero.mpr hij))
  let S := max (|y i|) (|y j|) + M
  let R := exp (-c) + 1
  have hR : 0 < R := by dsimp [R]; positivity
  let L := log 2 / (exp (3 * (P * R)) * R ^ 2 / 2)
  have hden : 0 < exp (3 * (P * R)) * R ^ 2 / 2 := by positivity
  have hL : 0 < L := div_pos (log_pos (by norm_num)) hden
  refine ⟨L, K / (exp (-3 * (P * S)) * gap ^ 2 / 2), hL, ?_⟩
  intro v a p q ha hp hq haP hlevel
  let m := mode v a p q
  let H := exp (GBTGB2.logDensity v a p q m)
  let C := curvature a p q
  let U := modalLoss v a p q
  have hC : 0 < C := by unfold C curvature; positivity
  have hmb := (hpeak v ha hp hq hlevel).2.2
  have hdist (k : Fin n) (hk : |y k| ≤ max (|y i|) (|y j|)) : |y k - m| ≤ S :=
    (abs_sub _ _).trans (add_le_add hk hmb)
  have hrange : gap ≤ |y i - m| ∨ gap ≤ |y j - m| := by
    have h := abs_sub_le (y i) m (y j)
    rw [abs_sub_comm m (y j)] at h
    by_contra! hcontra
    dsimp [gap] at hcontra
    linarith only [h, hcontra.1, hcontra.2]
  constructor
  · by_contra! hCL
    have hsmall : C * (exp (3 * (P * R)) * R ^ 2 / 2) < log 2 :=
      (lt_div_iff₀ hden).mp hCL
    have hbound (d : ℝ) (hd : d ∈ Icc (-R) R) : (2 : ℝ)⁻¹ ≤ exp (-U d) := by
      have hd' := abs_le.mpr hd
      have hquad := (quadratic_comparison v ha hp hq hd').2
      have hex : exp (3 * (a * R)) ≤ exp (3 * (P * R)) := by
        apply exp_le_exp.mpr
        gcongr
      have hsquare : d ^ 2 ≤ R ^ 2 := by
        rw [← sq_abs d]
        exact pow_le_pow_left₀ (abs_nonneg _) hd' _
      have hprod : C * exp (3 * (a * R)) * d ^ 2 / 2 ≤
          C * (exp (3 * (P * R)) * R ^ 2 / 2) := by
        calc
          _ ≤ C * exp (3 * (P * R)) * R ^ 2 / 2 :=
            div_le_div_of_nonneg_right
              (mul_le_mul (mul_le_mul_of_nonneg_left hex hC.le) hsquare
                (sq_nonneg _) (mul_nonneg hC.le (exp_pos _).le)) (by norm_num)
          _ = _ := by ring
      rw [← exp_log (show (0 : ℝ) < 2 by norm_num), ← exp_neg]
      exact exp_le_exp.mpr (neg_le_neg (hquad.trans (hprod.trans hsmall.le)))
    obtain ⟨hint, heq⟩ := modal_integral v ha hp hq
    change (∫ d, exp (-U d)) = H⁻¹ at heq
    have hi : R ≤ ∫ d in Icc (-R) R, exp (-U d) := by
      calc
        R = ∫ _ in Icc (-R) R, (2 : ℝ)⁻¹ := by
          rw [setIntegral_const, Measure.real, Real.volume_Icc,
            ENNReal.toReal_ofReal (by linarith : 0 ≤ R - -R), smul_eq_mul]
          ring
        _ ≤ _ := setIntegral_mono_on (integrableOn_const (by simp))
          hint.integrableOn measurableSet_Icc hbound
    have hfull := setIntegral_le_integral hint (ae_of_all _ fun d ↦ (exp_pos (-U d)).le)
      (s := Icc (-R) R)
    have hH : exp c ≤ H := (hpeak v ha hp hq hlevel).1
    have hInv : H⁻¹ ≤ exp (-c) := by
      rw [exp_neg]
      exact (inv_le_inv₀ (exp_pos _) (exp_pos c)).mpr hH
    have := hi.trans (hfull.trans (heq.le.trans hInv))
    linarith only [this, show R = exp (-c) + 1 from rfl]
  · obtain ⟨k, hk, hk'⟩ : ∃ k : Fin n,
        gap ≤ |y k - m| ∧ |y k| ≤ max (|y i|) (|y j|) := by
      rcases hrange with h | h
      · exact ⟨i, h, le_max_left _ _⟩
      · exact ⟨j, h, le_max_right _ _⟩
    have hd := hdist k hk'
    have hS : 0 ≤ S := (abs_nonneg _).trans hd
    have hex : exp (-3 * (P * S)) ≤ exp (-3 * (a * S)) := by
      apply exp_le_exp.mpr
      linarith only [mul_le_mul_of_nonneg_right haP hS]
    have hsquare : gap ^ 2 ≤ (y k - m) ^ 2 := by
      rw [← sq_abs (y k - m)]
      exact pow_le_pow_left₀ hgap.le hk _
    have hprod : C * (exp (-3 * (P * S)) * gap ^ 2 / 2) ≤
        C * exp (-3 * (a * S)) * (y k - m) ^ 2 / 2 := by
      rw [← mul_div_assoc, ← mul_assoc]
      gcongr
    exact (le_div_iff₀ (by positivity)).mpr
      (hprod.trans ((quadratic_comparison v ha hp hq hd).1.trans (hloss v ha hp hq hlevel k)))

theorem density_reflect (v a p q y : ℝ) :
    GBTGB2.logDensity (-v) a q p (-y) = GBTGB2.logDensity v a p q y := by
  have hb : Beta.logBeta (q, p) = Beta.logBeta (p, q) := by
    simp [Beta.logBeta, Beta.normalizer, mul_comm, add_comm]
  unfold GBTGB2.logDensity
  rw [show a * (-y - -v) = -(a * (y - v)) by ring, sigmoid_neg, hb]
  ring_nf

theorem mode_reflect (v a : ℝ) {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    mode (-v) a q p = -(mode v a p q) := by
  unfold mode
  rw [log_div hp.ne' hq.ne', log_div hq.ne' hp.ne']
  ring

theorem modal_loss_reflect (v a d : ℝ) {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    modalLoss (-v) a q p d = modalLoss v a p q (-d) := by
  simp only [modalLoss, mode_reflect v a hp hq, density_reflect]
  rw [show -(mode v a p q) + d = -(mode v a p q + -d) by ring, density_reflect]

/-- Every observed density stays uniformly positive on a nonconstant
log-sample superlevel. The same bound applies when observations are tied. -/
theorem sample_density_lower_bound {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (c : ℝ) :
    ∃ l > 0, ∀ (v : ℝ) {a p q : ℝ}, 0 < a → 0 < p → 0 < q →
      c ≤ (∑ i, GBTGB2.logDensity v a p q (y i)) / n →
      ∀ i, l ≤ exp (GBTGB2.logDensity v a p q (y i)) := by
  obtain ⟨_, _, hpeak⟩ := GBTGB2.log_sample_superlevel hn y hne c
  obtain ⟨K, hK⟩ := modal_losses_bounded hn y hne c
  refine ⟨exp (c - K), exp_pos _, fun v a p q ha hp hq hl i ↦ ?_⟩
  have hlow : c ≤ GBTGB2.logDensity v a p q (mode v a p q) :=
    exp_le_exp.mp (hpeak v ha hp hq hl).1
  have h := hK v ha hp hq hl i
  unfold modalLoss at h
  simp only [← add_sub_assoc, add_sub_cancel_left] at h
  exact exp_le_exp.mpr (by linarith only [hlow, h])

end
end UnivariateML.GB4Modal
end
