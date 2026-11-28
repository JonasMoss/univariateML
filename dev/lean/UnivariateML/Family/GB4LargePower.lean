module

public import UnivariateML.Family.GB4Modal
public import UnivariateML.Family.GB2CHeld

set_option linter.style.header false

/-! Large-power GB2 limits in reciprocal tail-rate coordinates. -/

@[expose] public section

open Real Filter Set MeasureTheory Topology

namespace UnivariateML.GB4LargePower

open GB4Modal

noncomputable section

/-- The limiting centered kernel in reciprocal left and right rate coordinates.
Zero reciprocal rate removes that open half-line, with full density at contact. -/
def kernel (u w d : ℝ) : ℝ :=
  if d < 0 then (if u = 0 then 0 else exp (d / u))
  else if 0 < d then (if w = 0 then 0 else exp (-d / w))
  else 1

private theorem right_kernel_limit {ι : Type*} {l : Filter ι} {a p q v : ι → ℝ}
    {u w d : ℝ} (hd : 0 < d) (ha : Tendsto a l atTop)
    (hp : ∀ᶠ j in l, 0 < p j) (hq : ∀ᶠ j in l, 0 < q j)
    (hA : Tendsto (fun j ↦ (a j * p j)⁻¹) l (𝓝 u))
    (hD : Tendsto (fun j ↦ (a j * q j)⁻¹) l (𝓝 w)) (hw : 0 ≤ w) :
    Tendsto (fun j ↦ exp (-modalLoss (v j) (a j) (p j) (q j) d)) l
      (𝓝 (kernel u w d)) ∧
    ∃ δ > 0, ∀ᶠ j in l, δ ≤ modalLoss (v j) (a j) (p j) (q j) d := by
  let U (j : ι) := modalLoss (v j) (a j) (p j) (q j)
  let A (j : ι) := a j * p j
  let D (j : ι) := a j * q j
  let S (j : ι) (t : ℝ) :=
    A j * D j * (exp (a j * t) - 1) / (D j + A j * exp (a j * t))
  have hpos := (ha.eventually (eventually_gt_atTop (0 : ℝ))).and (hp.and hq)
  have hAp : ∀ᶠ j in l, 0 < A j := hpos.mono fun _ hj ↦ mul_pos hj.1 hj.2.1
  have hDp : ∀ᶠ j in l, 0 < D j := hpos.mono fun _ hj ↦ mul_pos hj.1 hj.2.2
  have hconv : ∀ᶠ j in l, ConvexOn ℝ univ (U j) ∧ U j 0 = 0 ∧ ∀ x, 0 ≤ U j x :=
    hpos.mono fun j hj ↦ modal_loss_convex (v j) hj.1 hj.2.1 hj.2.2
  have hderiv (t : ℝ) : ∀ᶠ j in l, HasDerivAt (U j) (S j t) t :=
    hpos.mono fun j hj ↦ GB2CModal.modal_potential_deriv (v j) hj.1 hj.2.1 hj.2.2 t
  have hinv {t : ℝ} (ht : 0 < t) :
      Tendsto (fun j ↦ (S j t)⁻¹) l (𝓝 w) :=
    GB2CCurvature.inverse_slope_large_power ht ha hAp hDp hA hD
  have hS {t : ℝ} (ht : 0 < t) : ∀ᶠ j in l, 0 < S j t := by
    filter_upwards [hpos, hAp, hDp] with j hj hjA hjD
    exact div_pos (mul_pos (mul_pos hjA hjD)
      (sub_pos.mpr (one_lt_exp_iff.mpr (mul_pos hj.1 ht))))
      (add_pos hjD (mul_pos hjA (exp_pos _)))
  rcases eq_or_lt_of_le hw with rfl | hw
  · have hi : Tendsto (fun j ↦ (S j (d / 2))⁻¹) l (𝓝[>] 0) :=
      tendsto_nhdsWithin_iff.mpr ⟨hinv (half_pos hd),
        (hS (half_pos hd)).mono fun _ h ↦ inv_pos.mpr h⟩
    have hs := (tendsto_inv_nhdsGT_zero.comp hi).congr
      (fun j ↦ inv_inv (S j (d / 2)))
    have hU : Tendsto (fun j ↦ U j d) l atTop :=
      GB2CCurvature.potential_infinite_rate hd hconv (fun t _ ↦ hderiv t) hs
    refine ⟨?_, 1, zero_lt_one, hU.eventually (eventually_ge_atTop 1)⟩
    rw [kernel, ite_eq_right hd.not_gt, ite_eq_left hd, ite_eq_left rfl]
    exact tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp hU)
  · have hs (t : ℝ) (ht : 0 < t) : Tendsto (fun j ↦ S j t) l (𝓝 w⁻¹) :=
      ((hinv ht).inv₀ hw.ne').congr (fun j ↦ inv_inv (S j t))
    have hU := GB2CCurvature.potential_finite_rate hd (inv_pos.mpr hw)
      hconv (fun t _ ↦ hderiv t) hs
    refine ⟨?_, d * w⁻¹ / 2, by positivity, ?_⟩
    · simpa only [kernel, hd.not_gt, hd, hw.ne', ite_false, ite_true,
        neg_mul, div_eq_mul_inv] using hU.neg.rexp
    · exact (hU.eventually (Ioi_mem_nhds (half_lt_self (mul_pos hd
        (inv_pos.mpr hw))))).mono fun _ h ↦ h.le

private theorem left_kernel_limit {ι : Type*} {l : Filter ι} {a p q v : ι → ℝ}
    {u w d : ℝ} (hd : d < 0) (ha : Tendsto a l atTop)
    (hp : ∀ᶠ j in l, 0 < p j) (hq : ∀ᶠ j in l, 0 < q j)
    (hA : Tendsto (fun j ↦ (a j * p j)⁻¹) l (𝓝 u))
    (hD : Tendsto (fun j ↦ (a j * q j)⁻¹) l (𝓝 w)) (hu : 0 ≤ u) :
    Tendsto (fun j ↦ exp (-modalLoss (v j) (a j) (p j) (q j) d)) l
      (𝓝 (kernel u w d)) ∧
    ∃ δ > 0, ∀ᶠ j in l, δ ≤ modalLoss (v j) (a j) (p j) (q j) d := by
  have hneg : 0 < -d := neg_pos.mpr hd
  obtain ⟨ht, δ, hδ, hbound⟩ :=
    right_kernel_limit (v := fun j ↦ -v j) hneg ha hq hp hD hA hu
  have he : ∀ᶠ j in l, modalLoss (-v j) (a j) (q j) (p j) (-d) =
      modalLoss (v j) (a j) (p j) (q j) d := by
    filter_upwards [hp, hq] with j hj hj'
    rw [modal_loss_reflect _ _ _ hj hj', neg_neg]
  refine ⟨?_, δ, hδ, ?_⟩
  · have htarget : kernel w u (-d) = kernel u w d := by
      simp [kernel, hd, hneg, hneg.not_gt]
    rw [← htarget]
    exact ht.congr' (he.mono fun _ h ↦ congrArg (fun x ↦ exp (-x)) h)
  · filter_upwards [he, hbound] with j hj hb
    rwa [← hj]

private theorem kernel_integral {u w : ℝ} (hu : 0 ≤ u) (hw : 0 ≤ w) :
    (∫ d, kernel u w d) = u + w := by
  let L (d : ℝ) := if u = 0 then 0 else exp (u⁻¹ * d)
  let R (d : ℝ) := if w = 0 then 0 else exp (-(w⁻¹) * d)
  have hL : IntegrableOn L (Iio 0) ∧ (∫ d in Iio (0 : ℝ), L d) = u := by
    rcases eq_or_lt_of_le hu with rfl | hp
    · simp [L]
    · have h := integrableOn_exp_mul_Iic (inv_pos.mpr hp) 0
      refine ⟨?_, ?_⟩
      · simpa [L, hp.ne'] using h.mono_set Iio_subset_Iic_self
      · rw [← integral_Iic_eq_integral_Iio]
        simp [L, hp.ne', integral_exp_mul_Iic (inv_pos.mpr hp)]
  have hR : IntegrableOn R (Ioi 0) ∧ (∫ d in Ioi (0 : ℝ), R d) = w := by
    rcases eq_or_lt_of_le hw with rfl | hp
    · simp [R]
    · have hn := neg_neg_of_pos (inv_pos.mpr hp)
      exact ⟨by simpa [R, hp.ne'] using integrableOn_exp_mul_Ioi hn 0,
        by
          simp only [R, ite_eq_right hp.ne']
          rw [integral_exp_mul_Ioi hn]
          simp⟩
  have hle : EqOn (kernel u w) L (Iio 0) := by
    intro d hd
    simp [kernel, L, show d < 0 from hd, div_eq_mul_inv, mul_comm]
  have hre : EqOn (kernel u w) R (Ioi 0) := by
    intro d hd
    have h : 0 < d := hd
    simp [kernel, R, h, h.not_gt, div_eq_mul_inv, mul_comm]
  have hLI : IntegrableOn (kernel u w) (Iic 0) := by
    rw [integrableOn_Iic_iff_integrableOn_Iio]
    exact hL.1.congr ((ae_restrict_mem measurableSet_Iio).mono fun d hd ↦ (hle hd).symm)
  have hRI : IntegrableOn (kernel u w) (Ioi 0) :=
    hR.1.congr ((ae_restrict_mem measurableSet_Ioi).mono fun d hd ↦ (hre hd).symm)
  have hf : Integrable (kernel u w) volume := by
    simpa only [Iic_union_Ioi, integrableOn_univ] using hLI.union hRI
  rw [← integral_add_compl measurableSet_Iic hf, compl_Iic, integral_Iic_eq_integral_Iio]
  rw [setIntegral_congr_fun measurableSet_Iio hle, setIntegral_congr_fun measurableSet_Ioi hre,
    hL.2, hR.2]

/-- Large power makes the reciprocal peak converge to the sum of the
limiting reciprocal tail rates, including when either or both vanish. -/
theorem large_power_reciprocal_peak {ι : Type*} {l : Filter ι} [l.IsCountablyGenerated]
    {a p q v : ι → ℝ} {u w : ℝ} (hu : 0 ≤ u) (hw : 0 ≤ w)
    (ha : Tendsto a l atTop) (hp : ∀ᶠ j in l, 0 < p j) (hq : ∀ᶠ j in l, 0 < q j)
    (hA : Tendsto (fun j ↦ (a j * p j)⁻¹) l (𝓝 u))
    (hD : Tendsto (fun j ↦ (a j * q j)⁻¹) l (𝓝 w)) :
    Tendsto (fun j ↦ (exp (GBTGB2.logDensity (v j) (a j) (p j) (q j)
      (mode (v j) (a j) (p j) (q j))))⁻¹) l (𝓝 (u + w)) := by
  obtain ⟨_, δL, hδL, hleft⟩ :=
    left_kernel_limit (v := v) (show (-1 : ℝ) < 0 by norm_num) ha hp hq hA hD hu
  obtain ⟨_, δR, hδR, hright⟩ := right_kernel_limit (v := v) zero_lt_one ha hp hq hA hD hw
  have hpos := (ha.eventually (eventually_gt_atTop (0 : ℝ))).and (hp.and hq)
  let U (j : ι) := modalLoss (v j) (a j) (p j) (q j)
  have ht : ∀ᵐ d ∂volume, Tendsto (fun j ↦ exp (-U j d)) l (𝓝 (kernel u w d)) := by
    apply ae_of_all
    intro d
    rcases lt_trichotomy d 0 with hd | rfl | hd
    · exact (left_kernel_limit hd ha hp hq hA hD hu).1
    · have hc : Tendsto (fun _ : ι ↦ (1 : ℝ)) l (𝓝 (kernel u w 0)) := by
        simpa [kernel] using (tendsto_const_nhds : Tendsto _ l (𝓝 (1 : ℝ)))
      apply hc.congr'
      filter_upwards [hpos] with j hj
      change 1 = exp (-modalLoss (v j) (a j) (p j) (q j) 0)
      rw [(modal_loss_convex (v j) hj.1 hj.2.1 hj.2.2).2.1, neg_zero, exp_zero]
    · exact (right_kernel_limit hd ha hp hq hA hD hw).1
  have hI := reciprocal_peak_limit (lt_min hδL hδR) hpos
    (hleft.mono fun _ h ↦ (min_le_left _ _).trans h)
    (hright.mono fun _ h ↦ (min_le_right _ _).trans h) ht
  rwa [kernel_integral hu hw] at hI

/-- The integral limit excludes simultaneous infinite tail rates on every
nonconstant GB2 likelihood superlevel at diverging power. -/
theorem no_two_infinite_rates {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (c : ℝ) {a p q v : ℕ → ℝ}
    (ha : Tendsto a atTop atTop) (hp : ∀ᶠ j in atTop, 0 < p j)
    (hq : ∀ᶠ j in atTop, 0 < q j)
    (hA : Tendsto (fun j ↦ a j * p j) atTop atTop)
    (hD : Tendsto (fun j ↦ a j * q j) atTop atTop) :
    ¬ (∀ᶠ j in atTop, c ≤
      (∑ i, GBTGB2.logDensity (v j) (a j) (p j) (q j) (y i)) / n) := by
  intro hlev
  obtain ⟨B, _, hB⟩ := GBTGB2.log_sample_superlevel hn y hne c
  let H (j : ℕ) := exp (GBTGB2.logDensity (v j) (a j) (p j) (q j)
    (mode (v j) (a j) (p j) (q j)))
  have hb : ∀ᶠ j in atTop, H j ≤ B := by
    filter_upwards [ha.eventually (eventually_gt_atTop 0), hp, hq, hlev]
      with j haj hpj hqj hj
    exact (hB (v j) haj hpj hqj hj).2.1
  obtain ⟨j, hj⟩ := hb.exists
  have hBp : 0 < B := (exp_pos _).trans_le hj
  have hinv : Tendsto (fun j ↦ (H j)⁻¹) atTop (𝓝 0) := by
    simpa only [add_zero] using large_power_reciprocal_peak (v := v)
      le_rfl le_rfl ha hp hq (tendsto_inv_atTop_zero.comp hA) (tendsto_inv_atTop_zero.comp hD)
  have hlo : ∀ᶠ j in atTop, B⁻¹ ≤ (H j)⁻¹ :=
    hb.mono fun _ hj ↦ (inv_le_inv₀ hBp (exp_pos _)).mpr hj
  exact (inv_pos.mpr hBp).not_ge (ge_of_tendsto hinv hlo)

private theorem right_kernel_antitone (v : ℝ) {a p q : ℝ}
    (ha : 0 < a) (hp : 0 < p) (hq : 0 < q) :
    AntitoneOn (fun d ↦ exp (-modalLoss v a p q d)) (Ici 0) := by
  intro x hx y hy hxy
  apply exp_le_exp.mpr
  apply neg_le_neg
  have hder (t : ℝ) := GB2CModal.modal_potential_deriv v ha hp hq t
  apply monotoneOn_of_deriv_nonneg (convex_Ici 0)
    (fun t _ ↦ (hder t).continuousAt.continuousWithinAt)
    (fun t _ ↦ (hder t).differentiableAt.differentiableWithinAt) _ hx hy hxy
  intro t ht
  have ht' : 0 ≤ t := interior_subset ht
  rw [(hder t).deriv]
  have hExp : 1 ≤ exp (a * t) := one_le_exp_iff.mpr (mul_nonneg ha.le ht')
  exact div_nonneg (mul_nonneg (mul_nonneg (mul_pos ha hp).le (mul_pos ha hq).le)
    (sub_nonneg.mpr hExp)) (add_pos (mul_pos ha hq)
      (mul_pos (mul_pos ha hp) (exp_pos _))).le

private theorem right_moving_kernel {ι : Type*} {l : Filter ι} {a p q v d : ι → ℝ}
    {u w t : ℝ} (ht : 0 < t) (hd : Tendsto d l (𝓝 t)) (ha : Tendsto a l atTop)
    (hp : ∀ᶠ j in l, 0 < p j) (hq : ∀ᶠ j in l, 0 < q j)
    (hA : Tendsto (fun j ↦ (a j * p j)⁻¹) l (𝓝 u))
    (hD : Tendsto (fun j ↦ (a j * q j)⁻¹) l (𝓝 w)) (hw : 0 ≤ w) :
    Tendsto (fun j ↦ exp (-modalLoss (v j) (a j) (p j) (q j) (d j))) l
      (𝓝 (kernel u w t)) := by
  let g (j : ι) (s : ℝ) := exp (-modalLoss (v j) (a j) (p j) (q j) s)
  have hpos := (ha.eventually (eventually_gt_atTop (0 : ℝ))).and (hp.and hq)
  let k (s : ℝ) := if w = 0 then 0 else exp (-s / w)
  have hk : Continuous k := by
    unfold k
    split_ifs <;> fun_prop
  have he (s : ℝ) (hs : 0 < s) : kernel u w s = k s := by
    simp [kernel, k, hs, hs.not_gt]
  rw [he t ht]
  have hlim (s : ℝ) (hs : 0 < s) : Tendsto (fun j ↦ g j s) l (𝓝 (k s)) := by
    rw [← he s hs]
    exact (right_kernel_limit hs ha hp hq hA hD hw).1
  apply tendsto_order.2
  constructor
  · intro b hb
    have hgood : ∀ᶠ s in 𝓝[>] t, b < k s :=
      (hk.continuousAt.continuousWithinAt.tendsto).eventually (Ioi_mem_nhds hb)
    obtain ⟨s, hs, hts⟩ := (hgood.and self_mem_nhdsWithin).exists
    have hts' : t < s := hts
    filter_upwards [hd.eventually (Ioo_mem_nhds ht hts'), hpos,
      (hlim s (ht.trans hts')).eventually (Ioi_mem_nhds hs)] with j hj hpj hbj
    exact hbj.trans_le (right_kernel_antitone (v j) hpj.1 hpj.2.1 hpj.2.2
      hj.1.le (ht.trans hts').le hj.2.le)
  · intro b hb
    have hgood : ∀ᶠ s in 𝓝[<] t, k s < b :=
      (hk.continuousAt.continuousWithinAt.tendsto).eventually (Iio_mem_nhds hb)
    have hgood' : ∀ᶠ s in 𝓝[<] t, 0 < s :=
      nhdsWithin_le_nhds (Ioi_mem_nhds ht)
    obtain ⟨s, ⟨hs, hs₀⟩, hst⟩ := ((hgood.and hgood').and self_mem_nhdsWithin).exists
    have hst' : s < t := hst
    filter_upwards [hd.eventually (Ioi_mem_nhds hst'), hpos,
      (hlim s hs₀).eventually (Iio_mem_nhds hs)] with j hj hpj hbj
    exact (right_kernel_antitone (v j) hpj.1 hpj.2.1 hpj.2.2
      hs₀.le (hs₀.trans hj).le hj.le).trans_lt hbj

/-- Large-power normalized densities converge at every noncontact moving
offset. In an excluded half-line the limiting value is zero. -/
theorem large_power_off_contact {ι : Type*} {l : Filter ι} [l.IsCountablyGenerated]
    {a p q v d : ι → ℝ} {u w t : ℝ} (hu : 0 ≤ u) (hw : 0 ≤ w) (hsum : 0 < u + w)
    (ht : t ≠ 0) (hd : Tendsto d l (𝓝 t))
    (ha : Tendsto a l atTop) (hp : ∀ᶠ j in l, 0 < p j) (hq : ∀ᶠ j in l, 0 < q j)
    (hA : Tendsto (fun j ↦ (a j * p j)⁻¹) l (𝓝 u))
    (hD : Tendsto (fun j ↦ (a j * q j)⁻¹) l (𝓝 w)) :
    Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) (p j) (q j)
      (mode (v j) (a j) (p j) (q j) + d j))) l (𝓝 (kernel u w t / (u + w))) := by
  have hI := large_power_reciprocal_peak hu hw ha hp hq hA hD (v := v)
  have hU : Tendsto (fun j ↦ exp (-modalLoss (v j) (a j) (p j) (q j) (d j))) l
      (𝓝 (kernel u w t)) := by
    rcases lt_or_gt_of_ne ht with h | h
    · have hneg := neg_pos.mpr h
      have htarget : kernel w u (-t) = kernel u w t := by
        simp [kernel, h, hneg, hneg.not_gt]
      rw [← htarget]
      apply (right_moving_kernel (v := fun j ↦ -v j) hneg hd.neg ha hq hp hD hA hu).congr'
      filter_upwards [hp, hq] with j hpj hqj
      rw [modal_loss_reflect _ _ _ hpj hqj, neg_neg]
    · exact right_moving_kernel h hd ha hp hq hA hD hw
  exact (hU.div hI hsum.ne').congr (fun j ↦ density_eq_kernel (v j) (a j) (p j) (q j) (d j))

private theorem modal_loss_rate_bound (v : ℝ) {a p q : ℝ} (ha : 0 < a)
    (hp : 0 < p) (hq : 0 < q) (d : ℝ) :
    modalLoss v a p q d ≤ max (a * p) (a * q) * |d| := by
  let A := a * p
  let D := a * q
  let U := modalLoss v a p q
  have hA : 0 < A := mul_pos ha hp
  have hD : 0 < D := mul_pos ha hq
  have hd (t : ℝ) : HasDerivAt U
      (A * D * (exp (a * t) - 1) / (D + A * exp (a * t))) t :=
    GB2CModal.modal_potential_deriv v ha hp hq t
  have hbound (t : ℝ) : ‖deriv U t‖ ≤ max A D := by
    rw [(hd t).deriv, Real.norm_eq_abs]
    have hden := add_pos hD (mul_pos hA (exp_pos (a * t)))
    apply abs_le.mpr
    constructor
    · apply (le_div_iff₀ hden).mpr
      calc
        -(max A D) * (D + A * exp (a * t)) ≤ -A * (D + A * exp (a * t)) :=
          mul_le_mul_of_nonneg_right (neg_le_neg (le_max_left _ _)) hden.le
        _ ≤ _ := by nlinarith only [mul_pos (mul_pos hA (add_pos hA hD)) (exp_pos (a * t))]
    · apply (div_le_iff₀ hden).mpr
      calc
        _ ≤ D * (D + A * exp (a * t)) := by nlinarith only [mul_pos hD (add_pos hA hD)]
        _ ≤ max A D * (D + A * exp (a * t)) :=
          mul_le_mul_of_nonneg_right (le_max_right _ _) hden.le
  have h := convex_univ.norm_image_sub_le_of_norm_deriv_le
    (fun t _ ↦ (hd t).differentiableAt) (fun t _ ↦ hbound t)
    (mem_univ (0 : ℝ)) (mem_univ d)
  have hzero : U 0 = 0 := (modal_loss_convex v ha hp hq).2.1
  simp only [hzero, sub_zero, Real.norm_eq_abs] at h
  exact (le_abs_self _).trans h

private theorem finite_rates_contact {ι : Type*} {l : Filter ι} {a p q v d : ι → ℝ}
    {u w : ℝ} (hu : 0 < u) (hw : 0 < w) (hd : Tendsto d l (𝓝 0))
    (ha : Tendsto a l atTop) (hp : ∀ᶠ j in l, 0 < p j) (hq : ∀ᶠ j in l, 0 < q j)
    (hA : Tendsto (fun j ↦ (a j * p j)⁻¹) l (𝓝 u))
    (hD : Tendsto (fun j ↦ (a j * q j)⁻¹) l (𝓝 w)) :
    Tendsto (fun j ↦ exp (-modalLoss (v j) (a j) (p j) (q j) (d j))) l (𝓝 1) := by
  have hA' := (hA.inv₀ hu.ne').congr (fun j ↦ inv_inv (a j * p j))
  have hD' := (hD.inv₀ hw.ne').congr (fun j ↦ inv_inv (a j * q j))
  have hmax := (hA'.max hD').mul hd.abs
  rw [abs_zero, mul_zero] at hmax
  have hpos := (ha.eventually (eventually_gt_atTop (0 : ℝ))).and (hp.and hq)
  have h := tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
    (hpos.mono fun j hj ↦ (modal_loss_convex (v j) hj.1 hj.2.1 hj.2.2).2.2 (d j))
    (hpos.mono fun j hj ↦ modal_loss_rate_bound (v j) hj.1 hj.2.1 hj.2.2 (d j))
  simpa only [neg_zero, exp_zero] using h.neg.rexp

/-- Along a subsequence every observation tied at the limiting mode gets
the same factor in `[0,1]` times the limiting peak. Other observations
have the normalized off-contact trace. -/
theorem large_power_sample_trace {n : ℕ} (y : Fin n → ℝ)
    {a p q v : ℕ → ℝ} {u w m : ℝ} (hu : 0 ≤ u) (hw : 0 ≤ w) (hsum : 0 < u + w)
    (ha : Tendsto a atTop atTop) (hp : ∀ᶠ j in atTop, 0 < p j)
    (hq : ∀ᶠ j in atTop, 0 < q j)
    (hA : Tendsto (fun j ↦ (a j * p j)⁻¹) atTop (𝓝 u))
    (hD : Tendsto (fun j ↦ (a j * q j)⁻¹) atTop (𝓝 w))
    (hm : Tendsto (fun j ↦ mode (v j) (a j) (p j) (q j)) atTop (𝓝 m)) :
    ∃ θ ∈ Icc (0 : ℝ) 1, (0 < u → 0 < w → θ = 1) ∧
      ∃ ψ : ℕ → ℕ, StrictMono ψ ∧ ∀ i,
      Tendsto (fun j ↦ exp (GBTGB2.logDensity (v (ψ j)) (a (ψ j))
        (p (ψ j)) (q (ψ j)) (y i))) atTop
        (𝓝 ((if y i = m then θ else kernel u w (y i - m)) / (u + w))) := by
  let mseq (j : ℕ) := mode (v j) (a j) (p j) (q j)
  let z (j : ℕ) := exp (-modalLoss (v j) (a j) (p j) (q j) (m - mseq j))
  have hbox : ∀ᶠ j in atTop, z j ∈ Icc (0 : ℝ) 1 := by
    filter_upwards [ha.eventually (eventually_gt_atTop 0), hp, hq] with j haj hpj hqj
    exact ⟨(exp_pos _).le, exp_le_one_iff.mpr
      (neg_nonpos.mpr ((modal_loss_convex (v j) haj hpj hqj).2.2 _))⟩
  obtain ⟨θ, hθ, ψ, hψ, hz⟩ := isCompact_Icc.tendsto_subseq' hbox.frequently
  have hψ' := hψ.tendsto_atTop
  refine ⟨θ, hθ, ?_, ψ, hψ, fun i ↦ ?_⟩
  · intro hu' hw'
    exact tendsto_nhds_unique hz
      ((finite_rates_contact hu' hw' (by simpa using hm.const_sub m) ha hp hq hA hD).comp hψ')
  by_cases hi : y i = m
  · rw [ite_eq_left hi]
    have hI := large_power_reciprocal_peak hu hw ha hp hq hA hD (v := v)
    refine (hz.div (hI.comp hψ') hsum.ne').congr (fun j ↦ ?_)
    have h := density_eq_kernel (v (ψ j)) (a (ψ j)) (p (ψ j)) (q (ψ j)) (m - mseq (ψ j))
    simp only [mseq, ← add_sub_assoc, add_sub_cancel_left] at h
    rw [hi]
    exact h
  · rw [ite_eq_right hi]
    have hd : Tendsto (fun j ↦ y i - mseq j) atTop (𝓝 (y i - m)) := hm.const_sub _
    have ht := large_power_off_contact (v := v) hu hw hsum (sub_ne_zero.mpr hi)
      hd ha hp hq hA hD
    refine (ht.comp hψ').congr (fun j ↦ ?_)
    simp [mseq]

/-- Fixing the mode at the desired cutoff realizes the full endpoint
density at every tied observation simultaneously. A zero reciprocal rate
is approached by an infinite rate. -/
theorem large_power_full_contact {n : ℕ} (y : Fin n → ℝ) (m : ℝ)
    {u w : ℝ} (hu : 0 ≤ u) (hw : 0 ≤ w) (hsum : 0 < u + w) :
    ∃ a p q v : ℕ → ℝ, (∀ j, 0 < a j ∧ 0 < p j ∧ 0 < q j) ∧
      Tendsto a atTop atTop ∧ ∀ i,
      Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) (p j) (q j) (y i))) atTop
        (𝓝 (kernel u w (y i - m) / (u + w))) := by
  let a (j : ℕ) : ℝ := j + 1
  let p (j : ℕ) := (u + (a j)⁻¹)⁻¹ / a j
  let q (j : ℕ) := (w + (a j)⁻¹)⁻¹ / a j
  let v (j : ℕ) := m - log (p j / q j) / a j
  have hap (j : ℕ) : 0 < a j := by dsimp [a]; positivity
  have hpp (j : ℕ) : 0 < p j :=
    div_pos (inv_pos.mpr (add_pos_of_nonneg_of_pos hu (inv_pos.mpr (hap j)))) (hap j)
  have hqp (j : ℕ) : 0 < q j :=
    div_pos (inv_pos.mpr (add_pos_of_nonneg_of_pos hw (inv_pos.mpr (hap j)))) (hap j)
  have ha : Tendsto a atTop atTop :=
    tendsto_atTop_add_const_right atTop (1 : ℝ) tendsto_natCast_atTop_atTop
  have hi := tendsto_inv_atTop_zero.comp ha
  have hA : Tendsto (fun j ↦ (a j * p j)⁻¹) atTop (𝓝 u) := by
    simpa only [add_zero] using (hi.const_add u).congr (fun j ↦ by
      dsimp [p]
      rw [mul_div_cancel₀ _ (hap j).ne', inv_inv])
  have hD : Tendsto (fun j ↦ (a j * q j)⁻¹) atTop (𝓝 w) := by
    simpa only [add_zero] using (hi.const_add w).congr (fun j ↦ by
      dsimp [q]
      rw [mul_div_cancel₀ _ (hap j).ne', inv_inv])
  have hm (j : ℕ) : mode (v j) (a j) (p j) (q j) = m := by simp [mode, v]
  have hp : ∀ᶠ j in atTop, 0 < p j := Eventually.of_forall hpp
  have hq : ∀ᶠ j in atTop, 0 < q j := Eventually.of_forall hqp
  refine ⟨a, p, q, v, fun j ↦ ⟨hap j, hpp j, hqp j⟩, ha, fun i ↦ ?_⟩
  by_cases hy : y i = m
  · have hI := large_power_reciprocal_peak hu hw ha hp hq hA hD (v := v)
    simpa only [hy, sub_self, kernel, lt_irrefl, ite_false, one_div, inv_inv, hm] using
      hI.inv₀ hsum.ne'
  · have h := large_power_off_contact hu hw hsum (sub_ne_zero.mpr hy)
      tendsto_const_nhds ha hp hq hA hD (v := v) (d := fun _ ↦ y i - m)
    simpa only [hm, ← add_sub_assoc, add_sub_cancel_left] using h

private theorem contact_scaled_offset {θ : ℝ} (hθ : θ ∈ Icc (0 : ℝ) 1) :
    ∃ z : ℝ → ℝ, Tendsto (fun a ↦ z a / a) atTop (𝓝 0) ∧
      Tendsto (fun a ↦ sigmoid (z a)) atTop (𝓝 θ) := by
  have h := (show Tendsto (fun a : ℝ ↦ log a / a) atTop (𝓝 0) by
    simpa using tendsto_pow_log_div_mul_add_atTop 1 0 1 one_ne_zero)
  rcases eq_or_lt_of_le hθ.1 with rfl | hpos
  · exact ⟨fun a ↦ -log a, by simpa only [neg_div, neg_zero] using h.neg,
      tendsto_sigmoid_atBot.comp (tendsto_neg_atTop_atBot.comp tendsto_log_atTop)⟩
  rcases eq_or_lt_of_le hθ.2 with rfl | hlt
  · exact ⟨log, h, tendsto_sigmoid_atTop.comp tendsto_log_atTop⟩
  have hmem : θ ∈ range sigmoid := by rw [range_sigmoid]; exact ⟨hpos, hlt⟩
  obtain ⟨z, hz⟩ := hmem
  exact ⟨fun _ ↦ z, by simpa [div_eq_mul_inv] using tendsto_inv_atTop_zero.const_mul z,
    by simpa only [hz] using (tendsto_const_nhds : Tendsto (fun _ : ℝ ↦ sigmoid z) atTop _)⟩

/-- Every common tied contact factor in `[0,1]` is realized on the
right-exponential face, with the full normalized off-contact trace. -/
theorem right_exponential_contact_path {n : ℕ} (y : Fin n → ℝ) (m : ℝ)
    {w θ : ℝ} (hw : 0 < w) (hθ : θ ∈ Icc (0 : ℝ) 1) :
    ∃ v : ℝ → ℝ, ∀ i,
      Tendsto (fun a ↦ exp (GBTGB2.logDensity (v a) a 1 (w⁻¹ / a) (y i))) atTop
        (𝓝 ((if y i = m then θ else kernel 0 w (y i - m)) / w)) := by
  obtain ⟨z, hz, hs⟩ := contact_scaled_offset hθ
  let v (a : ℝ) := m - z a / a
  let D := w⁻¹
  let q (a : ℝ) := D / a
  have hD : 0 < D := inv_pos.mpr hw
  have hq : Tendsto q atTop (𝓝[>] 0) := by
    refine tendsto_nhdsWithin_iff.mpr ⟨?_, ?_⟩
    · simpa [q, div_eq_mul_inv] using tendsto_inv_atTop_zero.const_mul D
    · exact (eventually_gt_atTop (0 : ℝ)).mono fun a ha ↦ div_pos hD ha
  have hrate : Tendsto (fun a ↦ a * q a) atTop (𝓝 D) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_gt_atTop (0 : ℝ)] with a ha
    exact (mul_div_cancel₀ _ ha.ne').symm
  have hv : Tendsto v atTop (𝓝 m) := by simpa [v] using hz.const_sub m
  refine ⟨v, fun i ↦ ?_⟩
  rcases lt_trichotomy (y i) m with hi | hi | hi
  · have ht := (GB2CHeld.held_lower_off_contact zero_lt_one hD tendsto_id hq hrate hv).2 hi
    simp only [ite_eq_right hi.ne, kernel, sub_neg.mpr hi, ite_true, eq_self, zero_div]
    exact ht
  · have hs' : Tendsto (fun a ↦ sigmoid (a * (m - v a))) atTop (𝓝 θ) := by
      apply hs.congr'
      filter_upwards [eventually_gt_atTop (0 : ℝ)] with a ha
      dsimp [v]
      rw [sub_sub_cancel, mul_div_cancel₀ _ ha.ne']
    have ht := GB2CHeld.held_lower_cutoff_trace zero_lt_one hD tendsto_id hq hrate hv hs'
    rw [hi, ite_eq_left rfl]
    simpa only [sub_self, mul_zero, sub_zero, exp_log hD, rpow_one, D, q, id_eq, div_eq_mul_inv,
      mul_comm] using ht
  · have ht := (GB2CHeld.held_lower_off_contact zero_lt_one hD tendsto_id hq hrate hv).1 hi
    rw [ite_eq_right hi.ne', kernel, ite_eq_right (sub_pos.mpr hi).not_gt, ite_eq_left (sub_pos.mpr hi),
      ite_eq_right hw.ne']
    rw [show log D - D * (y i - m) = log D + (-(y i - m)) / w by
      dsimp [D]; rw [div_eq_mul_inv, neg_mul, mul_comm (y i - m)]; ring, exp_add,
      exp_log hD] at ht
    simpa only [div_eq_mul_inv, D, q, id_eq, mul_comm] using ht

/-- Reflection realizes every common contact factor for a left-exponential
cutoff. -/
theorem left_exponential_contact_path {n : ℕ} (y : Fin n → ℝ) (m : ℝ)
    {u θ : ℝ} (hu : 0 < u) (hθ : θ ∈ Icc (0 : ℝ) 1) :
    ∃ v : ℝ → ℝ, ∀ i,
      Tendsto (fun a ↦ exp (GBTGB2.logDensity (v a) a (u⁻¹ / a) 1 (y i))) atTop
        (𝓝 ((if y i = m then θ else kernel u 0 (y i - m)) / u)) := by
  obtain ⟨v, hv⟩ := right_exponential_contact_path (fun i ↦ -y i) (-m) hu hθ
  have hreflect (d : ℝ) : kernel 0 u (-d) = kernel u 0 d := by
    rcases lt_trichotomy d 0 with hd | rfl | hd
    · simp [kernel, hd, neg_pos.mpr hd, (neg_pos.mpr hd).not_gt]
    · simp [kernel]
    · simp [kernel, hd, hd.not_gt, neg_lt_zero.mpr hd]
  refine ⟨fun a ↦ -v a, fun i ↦ ?_⟩
  have h := hv i
  change Tendsto (fun a ↦ exp (GBTGB2.logDensity (v a) a 1 (u⁻¹ / a) (-y i))) atTop
    (𝓝 ((if -y i = -m then θ else kernel 0 u (-y i - -m)) / u)) at h
  rw [show -y i - -m = -(y i - m) by ring, hreflect] at h
  simp only [neg_inj] at h
  refine h.congr (fun a ↦ ?_)
  simpa only [neg_neg] using
    congrArg exp (density_reflect (v a) a 1 (u⁻¹ / a) (-y i)).symm

end
end UnivariateML.GB4LargePower
end
