module

public import UnivariateML.Family.SS3HeldMomentsShape
public import UnivariateML.Family.Student2Normal
public import UnivariateML.Generic.Endpoint3GammaRatio
import Mathlib.Analysis.SpecialFunctions.Gamma.Deriv
import Mathlib.Analysis.Real.Pi.Bounds

set_option linter.style.header false

/-! # Gaussian collar in the ordinary-width skew Student chart -/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.SS3Normal

open TwoPieceStudent SS3HeldShapeSkew

noncomputable section

variable {n : ℕ}

def normalHalfMoment : ℝ := sqrt (2/π)

def normalValue (x : Fin n → ℝ) (w c A : ℝ) : ℝ :=
  exp (n * (log 2 - log (2*π)/2 + log A) -
    (1/2 : ℝ) * ∑ i, (((x i-c)*A) / side w ((x i-c)*A))^2)

private theorem tendsto_affine_atTop :
    Tendsto (fun q : ℝ ↦ (q-1)/2) atTop atTop :=
  (tendsto_atTop_add_const_right _ (-1) tendsto_id).atTop_div_const (by norm_num)

private theorem log_scale_ratio :
    Tendsto (fun q : ℝ ↦ log q - log ((q-1)/2)) atTop (𝓝 (log 2)) := by
  have ht : Tendsto (fun q : ℝ ↦ (q-1)/2) atTop atTop := tendsto_affine_atTop
  have hh := ((tendsto_inv_atTop_zero.comp ht).const_add (2 : ℝ))
  rw [add_zero] at hh
  apply ((continuousAt_log (by norm_num : (2 : ℝ) ≠ 0)).tendsto.comp hh).congr'
  filter_upwards [eventually_gt_atTop (1 : ℝ)] with q hq
  have hT : 0 < (q-1)/2 := by linarith
  change log (2 + ((q-1)/2)⁻¹) = log q - log ((q-1)/2)
  rw [← log_div (by linarith : q ≠ 0) hT.ne']
  congr 1
  field_simp
  ring

/-- The denominator-unit half mean, converted to ordinary units,
converges to the Gaussian half mean. -/
theorem halfMoment_limit :
    Tendsto (fun q : ℝ ↦ sqrt q * halfMoment q) atTop (𝓝 normalHalfMoment) := by
  have hΓ := (Endpoint3GammaRatio.log_gamma_ratio (1/2) (by norm_num)).comp tendsto_affine_atTop
  have h := (((log_scale_ratio.div_const 2).sub_const (log π/2)).sub hΓ)
  have he : log 2/2 - log π/2 - 0 = log (sqrt (2/π)) := by
    rw [log_sqrt (by positivity),log_div (by norm_num : (2 : ℝ) ≠ 0) pi_ne_zero]
    ring
  rw [he] at h
  have ht := continuous_exp.continuousAt.tendsto.comp h
  rw [exp_log (sqrt_pos.2 (by positivity))] at ht
  apply ht.congr'
  filter_upwards [eventually_gt_atTop (1 : ℝ)] with q hq
  have hT : 0 < (q-1)/2 := by linarith
  have hq' : 0 < q := by linarith
  have hG₀ := Gamma_pos_of_pos hT
  have hG₁ := Gamma_pos_of_pos (show 0 < q/2 by positivity)
  have hS := sqrt_pos.2 pi_pos
  have hPos : 0 < sqrt q * halfMoment q := by
    unfold halfMoment
    exact mul_pos (sqrt_pos.2 hq') (div_pos hG₀ (mul_pos hS hG₁))
  apply log_injOn_pos (exp_pos _) hPos
  rw [log_exp,log_mul (sqrt_pos.2 hq').ne' (show halfMoment q ≠ 0 from (div_pos hG₀ (mul_pos hS hG₁)).ne')]
  unfold halfMoment
  rw [log_div hG₀.ne' (mul_pos hS hG₁).ne',log_mul hS.ne' hG₁.ne',
    log_sqrt hq'.le,log_sqrt pi_pos.le]
  dsimp only [Function.comp_apply]
  rw [show (q-1)/2+1/2 = q/2 by ring]
  ring

theorem normalizer_limit :
    Tendsto TDist.logNormalizer atTop (𝓝 (-(log (2*π)/2))) := by
  have h := TDist.density_tendsto_normal 0 0 (s := 1) (a := fun _ ↦ 1)
    zero_lt_one tendsto_const_nhds
  have h' : Tendsto (fun v ↦ exp (TDist.logNormalizer v)) atTop
      (𝓝 (exp (-(log (2*π)/2)))) := by
    simpa [TDist.density, TDist.normalDensity] using h
  simpa only [log_exp] using h'.log (exp_ne_zero _)

theorem kernel_limit {ι : Type*} {l : Filter ι} {R q : ι → ℝ} {r : ℝ}
    (hR : Tendsto R l (𝓝 r)) (hq : Tendsto q l atTop) (hR₀ : ∀ᶠ t in l, 0 ≤ R t) :
    Tendsto (fun t ↦ (q t+1)/2 * log (1+ R t/q t)) l (𝓝 (r/2)) := by
  have hP := hR.div_atTop hq
  have hD : Tendsto (fun t ↦ R t/(1+R t/q t)) l (𝓝 r) := by
    have h := hR.div (hP.const_add 1) (by norm_num)
    rwa [add_zero,div_one] at h
  have hqR : Tendsto (fun t ↦ q t * log (1+ R t/q t)) l (𝓝 r) := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' hD hR ?_ ?_
    · filter_upwards [hq.eventually_gt_atTop 0,hR₀] with t hq hR
      have hpos : 0 < 1+R t/q t := by positivity
      have he : R t/(1+R t/q t) = q t * (1-(1+R t/q t)⁻¹) := by
        field_simp [hq.ne', show q t+R t ≠ 0 by positivity]
        ring
      rw [he]
      exact mul_le_mul_of_nonneg_left (one_sub_inv_le_log_of_pos hpos) hq.le
    · filter_upwards [hq.eventually_gt_atTop 0,hR₀] with t hq hR
      calc
        _ ≤ q t * ((1+R t/q t)-1) :=
          mul_le_mul_of_nonneg_left (log_le_sub_one_of_pos (by positivity)) hq.le
        _ = _ := by rw [add_sub_cancel_left,mul_div_cancel₀ _ hq.ne']
  have hf : Tendsto (fun t ↦ (1+(q t)⁻¹)/2) l (𝓝 (1/2)) := by
    have h := ((tendsto_inv_atTop_zero.comp hq).const_add 1).div_const 2
    rwa [add_zero] at h
  have h := hf.mul hqR
  rw [show (1/2 : ℝ)*r = r/2 by ring] at h
  apply h.congr'
  filter_upwards [hq.eventually_gt_atTop 0] with t ht
  field_simp [ht.ne']

private theorem square_sides (w r : ℝ) :
    (r/side w r)^2 = (min r 0/w)^2 + (max r 0/(1-w))^2 := by
  by_cases h : r < 0
  · simp [side,h,min_eq_left h.le,max_eq_right h.le]
  · simp [side,h,min_eq_right (le_of_not_gt h),max_eq_left (le_of_not_gt h)]

/-- The positive-width normal profile with interior limiting skew is
the joint limit. Observations at the limiting join may cross it. -/
theorem moving_normal_face {ι : Type*} {l : Filter ι} (x : Fin n → ℝ)
    {q c A w : ι → ℝ} {c₀ A₀ w₀ : ℝ} (hA₀ : 0 < A₀) (hw₀ : w₀ ∈ Ioo (0 : ℝ) 1)
    (hq : Tendsto q l atTop) (hc : Tendsto c l (𝓝 c₀))
    (hA : Tendsto A l (𝓝 A₀)) (hw : Tendsto w l (𝓝 w₀)) :
    Tendsto (fun t ↦ value x (q t) (w t) (c t,A t/sqrt (q t))) l
      (𝓝 (normalValue x w₀ c₀ A₀)) := by
  let v (i : Fin n) (t : ι) := (x i-c t)*A t
  let R (i : Fin n) (t : ι) := (v i t / side (w t) (v i t))^2
  let r (i : Fin n) := (x i-c₀)*A₀
  have hR (i : Fin n) : Tendsto (R i) l (𝓝 ((r i/side w₀ (r i))^2)) := by
    have ht : Tendsto (v i) l (𝓝 (r i)) := ((tendsto_const_nhds (x := x i)).sub hc).mul hA
    simp only [R,square_sides]
    have hmin := ((ht.min (tendsto_const_nhds (x := 0))).div hw hw₀.1.ne').pow 2
    have hmax := ((ht.max (tendsto_const_nhds (x := 0))).div (hw.const_sub 1)
      (sub_pos.mpr hw₀.2).ne').pow 2
    exact hmin.add hmax
  have hK (i : Fin n) := kernel_limit (hR i) hq (.of_forall fun t ↦ sq_nonneg _)
  have hP := (((normalizer_limit.comp hq).const_add (log 2)).add
    ((continuousAt_log hA₀.ne').tendsto.comp hA)).const_mul (n : ℝ)
  have ht := continuous_exp.continuousAt.tendsto.comp
    (hP.sub (tendsto_finsetSum Finset.univ fun i _ ↦ hK i))
  have hN : (n * (log 2 + -(log (2*π)/2) + log A₀) -
      ∑ i, (r i/side w₀ (r i))^2/2) =
      n * (log 2 - log (2*π)/2 + log A₀) - (1/2 : ℝ)*∑ i, (r i/side w₀ (r i))^2 := by
    rw [← Finset.sum_div]
    ring
  rw [hN] at ht
  apply ht.congr'
  filter_upwards [hq.eventually_gt_atTop 0,hA.eventually (lt_mem_nhds hA₀)] with t htq htA
  dsimp only [Function.comp_apply]
  unfold value logLik
  congr 1
  have hpeak : logPeak (q t) + log (A t/sqrt (q t)) =
      log 2 + TDist.logNormalizer (q t) + log (A t) := by
    unfold logPeak
    rw [log_div htA.ne' (sqrt_pos.2 htq).ne',log_sqrt htq.le]
    ring
  rw [hpeak]
  simp only [← Finset.mul_sum]
  congr 2
  apply Finset.sum_congr rfl
  intro i _
  unfold R v loss
  have hpos : 0 < sqrt (q t) := sqrt_pos.2 htq
  have he : (x i-c t)*(A t/sqrt (q t)) = (x i-c t)*A t / sqrt (q t) := by ring
  rw [he]
  have hs : side (w t) ((x i-c t)*A t/sqrt (q t)) = side (w t) ((x i-c t)*A t) := by
    unfold side
    simp only [div_neg_iff, hpos.not_gt, hpos, and_false, and_true, false_or]
  rw [hs]
  congr 2
  rw [div_div, mul_comm (sqrt (q t)), ← div_div]
  simp only [div_pow, sq_sqrt htq.le]


def normalVariance (w : ℝ) : ℝ :=
  (1-normalHalfMoment^2)*(1-2*w)^2+w*(1-w)

def normalInverseWidth (σ w : ℝ) : ℝ := sqrt (normalVariance w) / σ

theorem normalVariance_pos {w : ℝ} (hw : w ∈ Icc (0 : ℝ) 1) :
    0 < normalVariance w := by
  have hN : 0 < 1 - normalHalfMoment^2 := by
    unfold normalHalfMoment
    rw [sq_sqrt (by positivity)]
    exact sub_pos.mpr ((div_lt_one pi_pos).mpr (by linarith [pi_gt_three]))
  unfold normalVariance
  rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hw with rfl | rfl | hw
  · simpa using hN
  · convert hN using 1
    norm_num
  · exact add_pos_of_nonneg_of_pos (mul_nonneg hN.le (sq_nonneg _))
      (mul_pos hw.1 (sub_pos.mpr hw.2))

private theorem variance_limit {ι : Type*} {l : Filter ι} {q w : ι → ℝ} {w₀ : ℝ}
    (hq : Tendsto q l atTop) (hw : Tendsto w l (𝓝 w₀)) :
    Tendsto (fun t ↦ q t * SS3HeldMomentsShape.varianceFraction (q t) (w t)) l
      (𝓝 (normalVariance w₀)) := by
  have ht : Tendsto (fun t ↦ q t - 2) l atTop :=
    tendsto_atTop_add_const_right l (-2) hq
  have hv : Tendsto (fun t ↦ q t/(q t-2)) l (𝓝 1) := by
    have h := ((tendsto_inv_atTop_zero.comp ht).const_mul 2).const_add (1 : ℝ)
    rw [mul_zero,add_zero] at h
    apply h.congr'
    filter_upwards [hq.eventually_gt_atTop 2] with t ht
    dsimp only [Function.comp_apply]
    field_simp [sub_ne_zero.mpr ht.ne']
    ring
  have hm := ((halfMoment_limit.comp hq).pow 2)
  have hz := ((hw.const_mul 2).const_sub 1).pow 2
  unfold normalVariance
  have hlim := ((hv.sub hm).mul hz).add ((hw.mul (hw.const_sub 1)).mul hv)
  rw [mul_one] at hlim
  apply hlim.congr'
  filter_upwards [hq.eventually_gt_atTop 2] with t ht
  dsimp only [Function.comp_apply]
  rw [mul_pow, sq_sqrt (by linarith : 0 ≤ q t)]
  unfold SS3HeldMomentsShape.varianceFraction
  field_simp [sub_ne_zero.mpr ht.ne']

/-- If standard deviation is held, the ordinary inverse width converges
to the matched normal width even when the skew tends to an endpoint. -/
theorem heldSd_width_limit {ι : Type*} {l : Filter ι} {q w : ι → ℝ} {w₀ σ : ℝ}
    (hq : Tendsto q l atTop) (hw : Tendsto w l (𝓝 w₀)) :
    Tendsto (fun t ↦ sqrt (q t) * SS3HeldMomentsShape.inverseWidth (q t) σ (w t)) l
      (𝓝 (normalInverseWidth σ w₀)) := by
  apply ((variance_limit hq hw).sqrt.div_const σ).congr'
  filter_upwards [hq.eventually_gt_atTop 0] with t ht
  unfold SS3HeldMomentsShape.inverseWidth
  rw [sqrt_mul ht.le]
  ring

/-- When mean, standard deviation and interior skew are held, the
normal limit preserves the two moments and the skew. -/
theorem heldMomentsSkew_normal_face (x : Fin n → ℝ) (μ σ w : ℝ) (hσ : 0 < σ)
    (hw : w ∈ Ioo 0 1) :
    Tendsto (fun q ↦ SS3HeldMomentsShape.objective x μ q σ w) atTop
      (𝓝 (normalValue x w (μ-normalHalfMoment*(1-2*w)/normalInverseWidth σ w)
        (normalInverseWidth σ w))) := by
  let u (q : ℝ) := SS3HeldMomentsShape.inverseWidth q σ w
  let A (q : ℝ) := sqrt q * u q
  let a := normalInverseWidth σ w
  have ha : 0 < a := div_pos (sqrt_pos.2 (normalVariance_pos ⟨hw.1.le,hw.2.le⟩)) hσ
  have hA : Tendsto A atTop (𝓝 a) :=
    heldSd_width_limit (q := id) tendsto_id (w := fun _ ↦ w) tendsto_const_nhds
  have hc : Tendsto (fun q ↦ SS3HeldMomentsShape.join μ q σ w) atTop
      (𝓝 (μ-normalHalfMoment*(1-2*w)/a)) := by
    have h := (((halfMoment_limit.mul_const (1-2*w)).div hA ha.ne')).const_sub μ
    apply h.congr'
    filter_upwards [eventually_gt_atTop (2 : ℝ)] with q hq
    unfold SS3HeldMomentsShape.join A u
    change μ - (sqrt q * halfMoment q * (1-2*w)) /
      (sqrt q * SS3HeldMomentsShape.inverseWidth q σ w) =
      μ - halfMoment q * (1-2*w) / SS3HeldMomentsShape.inverseWidth q σ w
    rw [mul_assoc, mul_div_mul_left _ _ (sqrt_pos.2 (by linarith : 0 < q)).ne']

  apply (moving_normal_face x ha hw tendsto_id hc hA (w := fun _ ↦ w) tendsto_const_nhds).congr'
  filter_upwards [eventually_gt_atTop (2 : ℝ)] with q hq
  simp only [SS3HeldMomentsShape.objective, id_eq, A, u,
    mul_div_cancel_left₀ _ (sqrt_pos.2 (by linarith : 0 < q)).ne']


/-- Enlarging both observation-side widths to total width bounds the
two-piece product by the symmetric Student product times `2^n`. -/
theorem symmetric_upper (x : Fin n → ℝ) {q w c u : ℝ}
    (hq : 0 < q) (hw : w ∈ Ioo (0 : ℝ) 1) (hu : 0 < u) :
    value x q w (c,u) ≤ exp (n*log 2) * TDist.likelihood x c q (1/(sqrt q*u)) := by
  let a := 1/(sqrt q*u)
  have ha : 0 < a := one_div_pos.mpr (mul_pos (sqrt_pos.2 hq) hu)
  have hq' : 0 < sqrt q := sqrt_pos.2 hq
  have he : q*a^2 = (u^2)⁻¹ := by
    dsimp [a]
    rw [one_div,inv_pow,mul_pow,sq_sqrt hq.le]
    field_simp
  have ha' : log a = -(log q/2 + log u) := by
    dsimp [a]
    rw [log_div one_ne_zero (mul_ne_zero hq'.ne' hu.ne'),log_one,zero_sub,
      log_mul hq'.ne' hu.ne',log_sqrt hq.le]
  have hl (i : Fin n) :
      log (1+(x i-c)^2/(q*a^2)) ≤ loss w ((x i-c)*u) := by
    rw [he,div_inv_eq_mul,← mul_pow]
    unfold loss
    let r := (x i-c)*u
    have hs : 0 < side w r ∧ side w r ≤ 1 := by
      unfold side
      split <;> constructor <;> linarith [hw.1,hw.2]
    apply log_le_log (by positivity)
    rw [div_pow]
    apply add_le_add_right
    exact (le_div_iff₀ (sq_pos_of_pos hs.1)).mpr
      (mul_le_of_le_one_right (sq_nonneg _) (by nlinarith [mul_nonneg hs.1.le (sub_nonneg.mpr hs.2)]))
  change value x q w (c,u) ≤ exp (n*log 2) * TDist.likelihood x c q a
  rw [value,TDist.likelihood,← exp_add]
  apply exp_le_exp.mpr
  unfold logLik TDist.logLik logPeak
  simp only [Finset.sum_sub_distrib, ← Finset.mul_sum, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul, ha']
  have H := mul_le_mul_of_nonneg_left (Finset.sum_le_sum fun i (_ : i ∈ Finset.univ) ↦ hl i)
    (show 0 ≤ (q+1)/2 by linarith)
  nlinarith only [H]

/-- The ordinary-width remote bounds of symmetric Student apply jointly
to fitted skew Student through the total-width upper bound. -/
theorem remote_ends {ι : Type*} {l : Filter ι} (x : Fin n → ℝ) (hn : 0 < n)
    {q w c u : ι → ℝ} (hq : ∀ᶠ t in l, 2 < q t)
    (hw : ∀ᶠ t in l, w t ∈ Ioo 0 1) (hu : ∀ᶠ t in l, 0 < u t)
    (he : Tendsto (fun t ↦ 1/(sqrt (q t)*u t)) l atTop ∨ Tendsto c l (cocompact ℝ)) :
    Tendsto (fun t ↦ value x (q t) (w t) (c t,u t)) l (𝓝 0) := by
  have ha : ∀ᶠ t in l, 0 < 1/(sqrt (q t)*u t) := (hq.and hu).mono fun _ h ↦ by
    exact one_div_pos.mpr (mul_pos (sqrt_pos.2 (by linarith [h.1])) h.2)
  have hv : ∀ᶠ t in l, 1 ≤ q t := hq.mono fun _ ht ↦ by linarith
  have hh := (Student2Normal.moving_shape_remote_ends x hn ha hv he).const_mul (exp (n*log 2))
  rw [mul_zero] at hh
  refine squeeze_zero' (.of_forall fun _ ↦ exp_nonneg _) ?_ hh
  filter_upwards [hq,hw,hu] with t hq hw hu
  exact symmetric_upper x (by linarith) hw hu

/-- At the Gaussian shape end, a shrinking ordinary width loses as soon
as one limiting residual is nonzero. -/
theorem zero_width_normal_corner {ι : Type*} {l : Filter ι} (x : Fin n → ℝ)
    {q w c u : ι → ℝ} {y : ℝ} (hq : Tendsto q l atTop) (hc : Tendsto c l (𝓝 y))
    (ha : Tendsto (fun t ↦ 1/(sqrt (q t)*u t)) l (𝓝[>] 0))
    (hw : ∀ᶠ t in l, w t ∈ Ioo 0 1) (hu : ∀ᶠ t in l, 0 < u t) (hx : ∃ i, x i ≠ y) :
    Tendsto (fun t ↦ value x (q t) (w t) (c t,u t)) l (𝓝 0) := by
  have ht := (Student2Normal.zero_scale_normal_corner x hc ha hq hx).const_mul (exp (n*log 2))
  rw [mul_zero] at ht
  refine squeeze_zero' (.of_forall fun _ ↦ exp_nonneg _) ?_ ht
  filter_upwards [hq.eventually_gt_atTop 0,hw,hu] with t hq hw hu
  exact symmetric_upper x hq hw hu

end
end UnivariateML.SS3Normal

end
