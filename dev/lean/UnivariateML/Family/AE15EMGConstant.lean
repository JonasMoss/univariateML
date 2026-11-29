module

public import UnivariateML.Family.AE6EMG
public import UnivariateML.Generic.AE11Occupied
public import UnivariateML.Generic.W1Bounds
public import Mathlib.Analysis.Real.Pi.Bounds
public import Mathlib.Analysis.Complex.ExponentialBounds

set_option linter.style.header false

/-!
# Constant positive residuals for EMG at held location

Deviations: the constant-positive branch is joined to the fixed-count
criterion. The stationary inventory for other bounded data is separate.
-/

@[expose] public section

open Real Set Filter MeasureTheory
open scoped Topology
open UnivariateML.SkewLSGaussian

namespace UnivariateML.AE15EMGConstant

noncomputable section

private def ratio (t : ℝ) : ℝ := φ t / Φ t

private theorem ratio_deriv (t : ℝ) :
    HasDerivAt ratio (-(ratio t * (t + ratio t))) t := by
  unfold ratio
  convert (phi_hasDerivAt t).div (cdf_hasDerivAt t) (cdf_pos t).ne' using 1
  field_simp [(cdf_pos t).ne']
  ring

private def objective (z k : ℝ) : ℝ :=
  log z + log k - k*z + k^2/2 + log (Φ (z-k))

private theorem objective_z (z k : ℝ) (hz : 0 < z) :
    HasDerivAt (fun t ↦ objective t k) (1/z-k+ratio (z-k)) z := by
  have h := hasDerivAt_id z
  have hP := ((cdf_hasDerivAt (z-k)).log (cdf_pos _).ne').comp z (h.sub_const k)
  unfold objective ratio
  convert ((((h.log hz.ne').add_const (log k)).sub (h.const_mul k)).add_const (k^2/2)).add
    hP using 1
  · rfl
  · simp

private theorem objective_k (z k : ℝ) (hk : 0 < k) :
    HasDerivAt (objective z) (1/k-z+k-ratio (z-k)) k := by
  have h := hasDerivAt_id k
  have hP := ((cdf_hasDerivAt (z-k)).log (cdf_pos _).ne').comp k (h.const_sub z)
  unfold objective ratio
  convert ((((h.log hk.ne').const_add (log z)).sub (h.mul_const z)).add ((h.pow 2).div_const 2)).add
    hP using 1
  · rfl
  · norm_num
    ring

private def shapeAt (z : ℝ) : ℝ := z/(z^2-1)

private theorem shape_pos {z : ℝ} (hz : 1 < z) : 0 < shapeAt z := by
  unfold shapeAt
  exact div_pos (zero_lt_one.trans hz) (by nlinarith [mul_pos (sub_pos.mpr hz) (by linarith : 0 < z+1)])

private def eqScore (z : ℝ) : ℝ := ratio (z-shapeAt z) - 1/(z*(z^2-1))

private theorem shape_comp_deriv {z : ℝ} (hz : 1 < z) :
    HasDerivAt shapeAt (-(z^2+1)/(z^2-1)^2) z := by
  have hden : 0 < z^2-1 := by nlinarith [mul_pos (sub_pos.mpr hz) (by linarith : 0 < z+1)]
  have h := (hasDerivAt_id z).div (((hasDerivAt_id z).pow 2).sub_const 1) hden.ne'
  convert h using 1
  · rfl
  · norm_num
    ring

private theorem node_z {z k : ℝ} (hz : 0 < z) (hk : 0 < k)
    (hZ : 1/z-k+ratio (z-k) = 0) (hK : 1/k-z+k-ratio (z-k) = 0) :
    1 < z ∧ k = shapeAt z ∧ eqScore z = 0 := by
  have he : 1/k = z-1/z := by linarith
  have he' : 1/k = (z^2-1)/z := by rw [he]; field_simp
  have hden : 0 < z^2-1 := (div_pos_iff_of_pos_right hz).mp (he' ▸ one_div_pos.mpr hk)
  have h1 : 1 < z := by
    by_contra! h
    nlinarith [pow_le_pow_left₀ hz.le h 2]
  have hkEq : k = shapeAt z := by
    unfold shapeAt
    have h := congrArg Inv.inv he'
    simpa only [one_div, inv_inv, inv_div] using h
  refine ⟨h1, hkEq, ?_⟩
  rw [hkEq] at hZ
  unfold eqScore
  have heq : shapeAt z - 1/z = 1/(z*(z^2-1)) := by
    unfold shapeAt
    field_simp [hz.ne', hden.ne']
    ring
  linarith

private theorem curve_deriv {z : ℝ} (hz : 1 < z) :
    HasDerivAt (fun t ↦ objective t (shapeAt t))
      ((1+(z^2+1)/(z^2-1)^2)*eqScore z) z := by
  have h := hasDerivAt_id z
  have hk := shape_comp_deriv hz
  have hz' := zero_lt_one.trans hz
  have hp := shape_pos hz
  have hd : 0 < z^2-1 := by nlinarith [mul_pos (sub_pos.mpr hz) (by linarith : 0 < z+1)]
  have hP := ((cdf_hasDerivAt (z-shapeAt z)).log (cdf_pos _).ne').comp z (h.sub hk)
  unfold objective
  convert ((((h.log hz'.ne').add (hk.log hp.ne')).sub (hk.mul h)).add ((hk.pow 2).div_const 2)).add hP
    using 1
  · rfl
  · unfold eqScore shapeAt ratio
    norm_num
    field_simp [hz'.ne', hd.ne', (cdf_pos _).ne']
    ring

private theorem eq_score_deriv_at_zero {z : ℝ} (hz : 1 < z) (hf : eqScore z = 0) :
    HasDerivAt eqScore (-(z^2-3)/(z^2*(z^2-1))) z := by
  have hz' := zero_lt_one.trans hz
  have hd : 0 < z^2-1 := by nlinarith [mul_pos (sub_pos.mpr hz) (by linarith : 0 < z+1)]
  have h := hasDerivAt_id z
  have hk := shape_comp_deriv hz
  have hR := (ratio_deriv (z-shapeAt z)).comp z (h.sub hk)
  have hQ := (hasDerivAt_const z (1 : ℝ)).div (h.mul ((h.pow 2).sub_const 1))
    (mul_pos hz' hd).ne'
  have he : ratio (z-shapeAt z) = 1/(z*(z^2-1)) := sub_eq_zero.mp hf
  unfold eqScore
  convert hR.sub hQ using 1
  · rfl
  · rw [he]
    unfold shapeAt
    norm_num
    field_simp [hz'.ne', hd.ne']
    ring


private theorem right_slope {f : ℝ → ℝ} {z d : ℝ} (h : HasDerivAt f d z) :
    Tendsto (slope f z) (𝓝[>] z) (𝓝 d) :=
  h.tendsto_slope.mono_left (nhdsGT_le_nhdsNE z)

private theorem right_increases {f : ℝ → ℝ} {z d : ℝ} (h : HasDerivAt f d z) (hd : 0 < d) :
    ∀ᶠ t in 𝓝[>] z, f z < f t := by
  filter_upwards [(right_slope h).eventually (Ioi_mem_nhds hd),
    (show ∀ᶠ t : ℝ in 𝓝[>] z, z < t from self_mem_nhdsWithin)] with t hq ht
  simp only [slope, vsub_eq_sub, smul_eq_mul] at hq
  exact sub_pos.mp (pos_of_mul_pos_right hq (inv_nonneg.mpr (sub_nonneg.mpr ht.le)))

private theorem right_decreases {f : ℝ → ℝ} {z d : ℝ} (h : HasDerivAt f d z) (hd : d < 0) :
    ∀ᶠ t in 𝓝[>] z, f t < f z := by
  have h' := right_increases h.neg (neg_pos.mpr hd)
  exact h'.mono fun _ h ↦ neg_lt_neg_iff.mp h

private theorem left_above {f : ℝ → ℝ} {z d : ℝ} (h : HasDerivAt f d z) (hd : d < 0) :
    ∀ᶠ t in 𝓝[<] z, f z < f t := by
  have h' := h.tendsto_slope.mono_left (nhdsLT_le_nhdsNE z)
  filter_upwards [h'.eventually (Iio_mem_nhds hd),
    (show ∀ᶠ t : ℝ in 𝓝[<] z, t < z from self_mem_nhdsWithin)] with t hq ht
  simp only [slope, vsub_eq_sub, smul_eq_mul] at hq
  by_contra! he
  exact hq.not_ge (mul_nonneg_of_nonpos_of_nonpos
    (inv_nonpos.mpr (sub_nonpos.mpr ht.le)) (sub_nonpos.mpr he))

private theorem cdf_tangent {t : ℝ} (ht : 0 ≤ t) : Φ t ≤ 1/2 + t*φ 0 := by
  let f := fun x : ℝ ↦ x*φ 0 - Φ x
  have hD (x : ℝ) : HasDerivAt f (φ 0 - φ x) x := by
    change HasDerivAt (fun x ↦ x * φ 0 - Φ x) _ x
    convert ((hasDerivAt_id x).mul_const (φ 0)).sub (cdf_hasDerivAt x) using 1
    · rfl
    · ring
  have hp (x : ℝ) : φ x ≤ φ 0 := by
    have he : φ x = φ 0 * exp (-(x^2/2)) := by simp [phi_formula]
    rw [he]
    exact mul_le_of_le_one_right (phi_pos _).le
      (exp_le_one_iff.mpr (by nlinarith [sq_nonneg x]))
  have hm : MonotoneOn f (Icc (0 : ℝ) t) := by
    apply monotoneOn_of_deriv_nonneg (convex_Icc _ _)
      (fun x _ ↦ (hD x).continuousAt.continuousWithinAt)
      (fun x _ ↦ (hD x).differentiableAt.differentiableWithinAt)
    intro x _
    rw [(hD x).deriv]
    exact sub_nonneg.mpr (hp x)
  have h := hm ⟨le_rfl,ht⟩ ⟨ht,le_rfl⟩ ht
  simp only [f, zero_mul, zero_sub, cdf_zero] at h
  linarith

private theorem positive_at_sqrt_three : 0 < eqScore (sqrt 3) := by
  let z := sqrt 3
  have hz : 0 < z := sqrt_pos.mpr (by norm_num)
  have hsq : z^2 = 3 := sq_sqrt (by norm_num)
  have hz' : z-shapeAt z = z/2 := by
    unfold shapeAt
    rw [hsq]
    ring
  have hE : 2/3 < exp (-(3/8 : ℝ)) := by
    have h := (W1Bounds.exp_mem_Icc
      (show -(3/8 : ℝ) ∈ Icc (-(3/8)) (-(3/8)) from ⟨le_rfl,le_rfl⟩)
      (by norm_num) (by norm_num) (by decide : 0 < 4)).1
    norm_num [Finset.sum_range_succ] at h
    linarith
  have hs : sqrt (2*π)/2 < 5*z/6 := by
    have ha : (sqrt (2*π)/2)^2 = π/2 := by
      rw [div_pow, sq_sqrt (by positivity : 0 ≤ 2*π)]
      ring
    have hb : (5*z/6)^2 = 25/12 := by
      rw [div_pow, mul_pow, hsq]
      norm_num
    exact (sq_lt_sq₀ (by positivity) (by positivity)).mp (by rw [ha,hb]; linarith [pi_lt_four])
  have hφ : φ (z/2) = φ 0 * exp (-(3/8)) := by
    have he : (z/2)^2/2 = 3/8 := by rw [div_pow, hsq]; norm_num
    simp [phi_formula, he]
  have hC : Φ (z/2) ≤ φ 0 * (sqrt (2*π)/2 + z/2) := by
    have he : φ 0 * (sqrt (2*π)/2 + z/2) = 1/2 + (z/2)*φ 0 := by
      rw [phi_formula]
      simp only [zero_pow (by decide : 2 ≠ 0), zero_div, neg_zero, exp_zero, mul_one]
      field_simp [(sqrt_pos.mpr (by positivity : (0:ℝ) < 2*π)).ne']
    rw [he]
    exact cdf_tangent (half_pos hz).le
  have hM : Φ (z/2) < 2*z * φ (z/2) := by
    rw [hφ]
    calc
      _ ≤ _ := hC
      _ < φ 0 * (2*z * exp (-(3/8))) := by
        apply mul_lt_mul_of_pos_left _ (phi_pos _)
        nlinarith only [hs, mul_lt_mul_of_pos_left hE (show 0 < 2*z by positivity)]
      _ = _ := by ring
  change 0 < eqScore z
  unfold eqScore ratio
  rw [hz', hsq, show (3 : ℝ)-1 = 2 by norm_num, mul_comm z 2]
  apply sub_pos.mpr
  apply (lt_div_iff₀ (cdf_pos _)).mpr
  rw [div_mul_eq_mul_div, one_mul]
  exact (div_lt_iff₀ (by positivity : 0 < 2*z)).mpr (by simpa only [mul_comm] using hM)

private theorem eqScore_continuous {z : ℝ} (hz : 1 < z) : ContinuousAt eqScore z := by
  have h := (shape_comp_deriv hz).continuousAt
  have hp : 0 < z*(z^2-1) := mul_pos (zero_lt_one.trans hz)
    (by nlinarith [mul_pos (sub_pos.mpr hz) (by linarith : 0 < z+1)])
  have hS : ContinuousAt (fun t : ℝ ↦ t - shapeAt t) z := continuousAt_id.sub h
  have hR : ContinuousAt (ratio ∘ (fun t : ℝ ↦ t - shapeAt t)) z :=
    ContinuousAt.comp' (f := fun t : ℝ ↦ t - shapeAt t)
      (ratio_deriv (z-shapeAt z)).continuousAt hS
  have hQ : ContinuousAt (fun t : ℝ ↦ 1/(t*(t^2-1))) z :=
    continuousAt_const.div (by fun_prop) hp.ne'
  exact hR.sub hQ

private theorem root_above_threshold {z : ℝ} (hz : 1 < z) (hF : eqScore z = 0)
    (hM : ∀ t > 1, objective t (shapeAt t) ≤ objective z (shapeAt z)) : sqrt 3 < z := by
  have hz' := zero_lt_one.trans hz
  have hs : 0 < z^2-1 := by nlinarith [mul_pos (sub_pos.mpr hz) (by linarith : 0 < z+1)]
  have hsq : (sqrt 3 : ℝ)^2 = 3 := sq_sqrt (by norm_num)
  by_contra! h
  have hl : z < sqrt 3 := h.lt_of_ne (fun he ↦ positive_at_sqrt_three.ne' (he ▸ hF))
  have hP : 0 < -(z^2-3)/(z^2*(z^2-1)) := by
    have hh := pow_lt_pow_left₀ hl hz'.le (by decide : 2 ≠ 0)
    rw [hsq] at hh
    exact div_pos (by linarith) (mul_pos (sq_pos_of_pos hz') hs)
  have hR := right_increases (eq_score_deriv_at_zero hz hF) hP
  rw [hF] at hR
  obtain ⟨b, hb, hB⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp hR
  obtain ⟨u, hu, hub⟩ := exists_between hb
  let f := fun t ↦ objective t (shapeAt t)
  have hc : ContinuousOn f (Icc z u) := fun t ht ↦
    (curve_deriv (hz.trans_le ht.1)).continuousAt.continuousWithinAt
  have hm : StrictMonoOn f (Icc z u) := by
    apply strictMonoOn_of_deriv_pos (convex_Icc _ _) hc
    intro t ht
    rw [interior_Icc] at ht
    rw [(curve_deriv (hz.trans ht.1)).deriv]
    exact mul_pos (by positivity) (hB ⟨ht.1,ht.2.trans hub⟩)
  exact (hm ⟨le_rfl,hu.le⟩ ⟨hu.le,le_rfl⟩ hu).not_ge (hM u (hz.trans hu))

private theorem root_unique {z t : ℝ} (hz : sqrt 3 < z) (ht : sqrt 3 < t)
    (hZ : eqScore z = 0) (hT : eqScore t = 0) : z = t := by
  have hs : 1 < sqrt (3 : ℝ) := by
    simpa using (sqrt_lt_sqrt (by norm_num : (0 : ℝ) ≤ 1) (by norm_num : (1 : ℝ) < 3))
  have desc (x : ℝ) (hx : sqrt 3 < x) (hX : eqScore x = 0) :
      HasDerivAt eqScore (-(x^2-3)/(x^2*(x^2-1))) x ∧ -(x^2-3)/(x^2*(x^2-1)) < 0 := by
    refine ⟨eq_score_deriv_at_zero (hs.trans hx) hX, ?_⟩
    have hsq := pow_lt_pow_left₀ hx (sqrt_nonneg 3) (by decide : 2 ≠ 0)
    rw [sq_sqrt (by norm_num : (0 : ℝ) ≤ 3)] at hsq
    exact div_neg_of_neg_of_pos (by linarith) (mul_pos (by linarith) (by linarith))
  have noTwo (a b : ℝ) (ha : sqrt 3 < a) (hab : a < b)
      (hA : eqScore a = 0) (hB : eqScore b = 0) : False := by
    have hDa := desc a ha hA
    have hDb := desc b (ha.trans hab) hB
    obtain ⟨u, hu, huI⟩ := ((right_decreases hDa.1 hDa.2).and
      ((nhdsGT_basis a).mem_of_mem hab)).exists
    obtain ⟨v, hv, hvI⟩ := ((left_above hDb.1 hDb.2).and
      ((nhdsLT_basis b).mem_of_mem huI.2)).exists
    rw [hA] at hu
    rw [hB] at hv
    have hC : ContinuousOn eqScore (Icc u v) := fun p hp ↦
      (eqScore_continuous ((hs.trans (ha.trans huI.1)).trans_le hp.1)).continuousWithinAt
    obtain ⟨p, hp, hpF⟩ := intermediate_value_Icc hvI.1.le hC ⟨hu.le,hv.le⟩
    have hClosed := hC.preimage_isClosed_of_isClosed isClosed_Icc
      (isClosed_singleton (x := (0 : ℝ)))
    obtain ⟨m, hm, hmmin⟩ := (isCompact_Icc.of_isClosed_subset hClosed inter_subset_left).exists_isLeast
      ⟨p, hp, hpF⟩
    have hum : u < m := lt_of_le_of_ne hm.1.1 (fun h ↦ hu.ne (h ▸ hm.2))
    have hDm := desc m ((ha.trans huI.1).trans hum) hm.2
    obtain ⟨p', hp', hp'I⟩ := ((left_above hDm.1 hDm.2).and
      ((nhdsLT_basis m).mem_of_mem hum)).exists
    rw [show eqScore m = 0 from hm.2] at hp'
    obtain ⟨r, hr, hrF⟩ := intermediate_value_Icc hp'I.1.le
      (hC.mono (fun _ h ↦ ⟨h.1,h.2.trans hp'I.2.le |>.trans hm.1.2⟩)) ⟨hu.le,hp'.le⟩
    exact (hr.2.trans_lt hp'I.2).not_ge (hmmin ⟨⟨hr.1,hr.2.trans hp'I.2.le |>.trans hm.1.2⟩,hrF⟩)
  rcases lt_trichotomy z t with h | h | h
  · exact (noTwo z t hz h hZ hT).elim
  · exact h
  · exact (noTwo t z ht h hT hZ).elim



private theorem chart_winners_agree {z k t l : ℝ}
    (hz : 0 < z) (hk : 0 < k) (ht : 0 < t) (hl : 0 < l)
    (hZ : ∀ a > 0, ∀ b > 0, objective a b ≤ objective z k)
    (hT : ∀ a > 0, ∀ b > 0, objective a b ≤ objective t l) :
    z = t ∧ k = l := by
  have hClass (u v : ℝ) (hu : 0 < u) (hv : 0 < v)
      (hM : ∀ a > 0, ∀ b > 0, objective a b ≤ objective u v) :
      sqrt 3 < u ∧ v = shapeAt u ∧ eqScore u = 0 := by
    have hA : IsMaxOn (fun a ↦ objective a v) (Ioi 0) u := fun a ha ↦ hM a ha v hv
    have hB : IsMaxOn (objective u) (Ioi 0) v := fun b hb ↦ hM u hu b hb
    obtain ⟨hu',hve,hf⟩ := node_z hu hv
      ((hA.isLocalMax (Ioi_mem_nhds hu)).hasDerivAt_eq_zero (objective_z u v hu))
      ((hB.isLocalMax (Ioi_mem_nhds hv)).hasDerivAt_eq_zero (objective_k u v hv))
    refine ⟨root_above_threshold hu' hf (fun a ha ↦ ?_), hve, hf⟩
    rw [← hve]
    exact hM a (zero_lt_one.trans ha) (shapeAt a) (shape_pos ha)
  obtain ⟨hZ',hK',hFZ⟩ := hClass z k hz hk hZ
  obtain ⟨hT',hL',hFT⟩ := hClass t l ht hl hT
  have h := root_unique hZ' hT' hFZ hFT
  exact ⟨h, by rw [hK',hL',h]⟩

private def domain : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0

private theorem physical_log {d r s : ℝ} (hd : 0 < d) (hr : 0 < r) (hs : 0 < s) (m : ℝ) :
    log (SkewLSEMG.density r m s (m+d)) = objective (d/s) (r*s) - log d := by
  have h : m+d-m = d := by ring
  unfold SkewLSEMG.density objective
  rw [h, log_mul (mul_ne_zero hr.ne' (exp_pos _).ne') (cdf_pos _).ne',
    log_mul hr.ne' (exp_pos _).ne', log_exp, log_div hd.ne' hs.ne', log_mul hr.ne' hs.ne']
  have he : r*s*(d/s) = r*d := by field_simp
  rw [he]
  ring

private theorem physical_to_chart {d : ℝ} (hd : 0 < d) (m : ℝ) {p : ℝ × ℝ}
    (hp : p ∈ domain) (h : ∀ q ∈ domain,
      SkewLSEMG.density q.1 m q.2 (m+d) ≤ SkewLSEMG.density p.1 m p.2 (m+d)) :
    ∀ z > 0, ∀ k > 0, objective z k ≤ objective (d/p.2) (p.1*p.2) := by
  intro z hz k hk
  let s := d/z
  let r := k/s
  have hs : 0 < s := div_pos hd hz
  have hr : 0 < r := div_pos hk hs
  have hp1 : 0 < p.1 := hp.1
  have hp2 : 0 < p.2 := hp.2
  have hh := h (r,s) ⟨hr,hs⟩
  have hh' := log_le_log
    (show 0 < SkewLSEMG.density r m s (m+d) from
      mul_pos (mul_pos hr (exp_pos _)) (cdf_pos _)) hh
  change log (SkewLSEMG.density r m s (m+d)) ≤
    log (SkewLSEMG.density p.1 m p.2 (m+d)) at hh'
  rw [physical_log hd hr hs, physical_log hd hp1 hp2] at hh'
  have he : r*s = k := div_mul_cancel₀ _ hs.ne'
  have he' : d/s = z := by unfold s; field_simp
  rwa [he, he', sub_le_sub_iff_right] at hh'

private theorem normal_below_exponential : φ 1 < exp (-1) := by
  rw [phi_formula]
  have hS : 0 < sqrt (2*π) := sqrt_pos.mpr (by positivity)
  have hs : exp (1/2) < sqrt (2*π) := by
    apply (sq_lt_sq₀ (exp_pos _).le hS.le).mp
    rw [← exp_nat_mul, sq_sqrt (by positivity : 0 ≤ 2*π)]
    norm_num
    linarith [exp_one_lt_three, pi_gt_three]
  rw [one_div_mul_eq_div]
  apply (div_lt_iff₀ hS).mpr
  have h := mul_lt_mul_of_pos_left hs (exp_pos (-1))
  rw [← exp_add] at h
  norm_num at h ⊢
  exact h

private theorem constant_positive_attains {n : ℕ} (hn : 0 < n) {d : ℝ} (hd : 0 < d)
    (m : ℝ) :
    ∃ p ∈ domain,
      IsMaxOn (fun p : ℝ × ℝ ↦ ∏ _ : Fin n, SkewLSEMG.density p.1 m p.2 (m+d)) domain p := by
  let x : Fin n → ℝ := fun _ ↦ m+d
  let r := 1/d
  have hr : 0 < r := one_div_pos.mpr hd
  have hX (i : Fin n) : m < x i := by dsimp [x]; linarith
  have hne : ∃ i, x i ≠ m := ⟨⟨0,hn⟩,(hX ⟨0,hn⟩).ne'⟩
  obtain ⟨s,hs,hw⟩ := (SkewLSEMG.held_rate_location_criterion hn x hr).mp
    (SkewLSEMG.held_rate_location_below_attainment hn x hr hX)
  have hN : Normal.sd x m = d := by
    have hnat : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
    unfold Normal.sd Normal.residual x
    simp only [add_sub_cancel_left, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
      nsmul_eq_mul]
    rw [show (n : ℝ) * d^2 / n = d^2 by field_simp, sqrt_sq hd.le]
  have hR : Exponential.rate (fun j ↦ x j-m) = r := by
    have he (i) : x i-m = d := by dsimp [x]; ring
    simp only [Exponential.rate, he, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
      nsmul_eq_mul, r]
    field_simp [(Nat.cast_ne_zero.mpr hn.ne' : (n : ℝ) ≠ 0),hd.ne']
  have hD : SkewLSEMG.normalTrace x m (Normal.sd x m) ≤ SkewLSEMG.exponentialTrace x r m := by
    rw [hN]
    unfold SkewLSEMG.normalTrace SkewLSEMG.exponentialTrace
    have he (i) : x i-m = d := by dsimp [x]; ring
    simp only [he, hX, ite_true, mul_one, div_self hd.ne', Finset.prod_const, Finset.card_univ,
      Fintype.card_fin]
    have hrD : r*d = 1 := by unfold r; field_simp
    rw [neg_mul, hrD]
    apply pow_le_pow_left₀ (div_pos (phi_pos _) hd).le _ n
    unfold r
    rw [one_div_mul_eq_div]
    exact div_le_div_of_nonneg_right normal_below_exponential.le hd.le
  apply (LocScaleEMG.held_location_rms_criterion hn x m).mpr
  refine ⟨hne,(r,s),⟨hr,hs⟩,?_⟩
  have hSupport (i : Fin n) : m ≤ x i := (hX i).le
  have hE : (if ∀ j, m ≤ x j then
      SkewLSEMG.exponentialTrace x (Exponential.rate (fun j ↦ x j-m)) m else 0) =
      SkewLSEMG.exponentialTrace x r m := by simp [hSupport, hR]
  rw [hE, max_eq_right hD]
  exact hw

private theorem constant_positive_unique {n : ℕ} (hn : 0 < n) {d : ℝ} (hd : 0 < d)
    (m : ℝ) :
    ∃! p, p ∈ domain ∧
      IsMaxOn (fun p : ℝ × ℝ ↦ ∏ _ : Fin n, SkewLSEMG.density p.1 m p.2 (m+d)) domain p := by
  obtain ⟨p,hp,hP⟩ := constant_positive_attains hn hd m
  refine ⟨p,⟨hp,hP⟩,fun q ⟨hq,hQ⟩ ↦ ?_⟩
  have transfer {a : ℝ × ℝ}
      (ha : a ∈ domain) (hA : IsMaxOn
        (fun p : ℝ × ℝ ↦ ∏ _ : Fin n, SkewLSEMG.density p.1 m p.2 (m+d)) domain a) :
      ∀ b ∈ domain,
        SkewLSEMG.density b.1 m b.2 (m+d) ≤ SkewLSEMG.density a.1 m a.2 (m+d) := by
    intro b hb
    have hbR : 0 < b.1 := hb.1
    have hh := isMaxOn_iff.mp hA b hb
    simp only [Finset.prod_const, Finset.card_univ, Fintype.card_fin] at hh
    refine (pow_le_pow_iff_left₀
      (show 0 ≤ SkewLSEMG.density b.1 m b.2 (m+d) from
        (mul_pos (mul_pos hbR (exp_pos _)) (cdf_pos _)).le) ?_ hn.ne').mp hh
    have haR : 0 < a.1 := ha.1
    exact (mul_pos (mul_pos haR (exp_pos _)) (cdf_pos _)).le
  have hp1 : 0 < p.1 := hp.1
  have hp2 : 0 < p.2 := hp.2
  have hq1 : 0 < q.1 := hq.1
  have hq2 : 0 < q.2 := hq.2
  obtain ⟨hs,hr⟩ := chart_winners_agree (div_pos hd hq2) (mul_pos hq1 hq2)
    (div_pos hd hp2) (mul_pos hp1 hp2) (physical_to_chart hd m hq (transfer hq hQ))
    (physical_to_chart hd m hp (transfer hp hP))
  have hs' : q.2 = p.2 := by
    field_simp [hp2.ne',hq2.ne'] at hs
    exact hs.symm
  rw [hs'] at hr
  exact Prod.ext ((mul_left_inj' hp2.ne').mp hr) hs'



private theorem ratio_pos (t : ℝ) : 0 < ratio t := div_pos (phi_pos _) (cdf_pos _)

private theorem ratio_neg_deriv (t : ℝ) : deriv ratio t < 0 := by
  rw [(ratio_deriv t).deriv]
  have h : 0 < t + ratio t := by
    have hh : -t < ratio t := by
      apply (lt_div_iff₀ (cdf_pos t)).mpr
      have h := phi_add_mul_cdf_pos t
      linarith
    linarith
  exact neg_neg_of_pos (mul_pos (ratio_pos _) h)

private theorem ratio_strictAnti : StrictAnti ratio :=
  strictAnti_of_deriv_neg ratio_neg_deriv

private theorem ratio_pos_tail : Tendsto ratio atTop (𝓝 0) := by
  have h : Tendsto (fun t : ℝ ↦ t^2/2) atTop atTop := by
    simpa only [div_eq_mul_inv,id_eq] using
      (tendsto_id.atTop_pow₀ (by decide : 2 ≠ 0)).atTop_mul_const (by norm_num : (0:ℝ) < 2⁻¹)
  have hφ : Tendsto φ atTop (𝓝 0) := by
    have H := (tendsto_exp_neg_atTop_nhds_zero.comp h).const_mul (1 / sqrt (2*π))
    rw [mul_zero] at H
    exact H.congr (fun t ↦ (phi_formula t).symm)
  have hP := hφ.div cdf_atTop one_ne_zero
  rw [zero_div] at hP
  exact hP

private def profileTerm (k d b : ℝ) : ℝ :=
  log b - k*b*d + log (Φ (b*d-k))

private def profileScore (k d b : ℝ) : ℝ :=
  b⁻¹ - k*d + d*ratio (b*d-k)

private theorem profile_term_deriv {b : ℝ} (hb : 0 < b) (k d : ℝ) :
    HasDerivAt (profileTerm k d) (profileScore k d b) b := by
  have h := hasDerivAt_id b
  have hC := ((cdf_hasDerivAt (b*d-k)).log (cdf_pos _).ne').comp b
    ((h.mul_const d).sub_const k)
  unfold profileTerm profileScore ratio
  convert ((h.log hb.ne').sub ((h.const_mul k).mul_const d)).add hC using 1
  · rfl
  · simp only [id_eq, one_mul, one_div]
    ring

private theorem profile_score_anti (k d : ℝ) : StrictAntiOn (profileScore k d) (Ioi 0) := by
  intro a ha b hb hab
  have ha' : 0 < a := ha
  have hb' : 0 < b := hb
  have hI := (inv_lt_inv₀ hb' ha').2 hab
  have hQ : d*ratio (b*d-k) ≤ d*ratio (a*d-k) := by
    rcases le_total d 0 with hd | hd
    · exact mul_le_mul_of_nonpos_left (ratio_strictAnti.antitone
        (sub_le_sub_right (mul_le_mul_of_nonpos_right hab.le hd) _)) hd
    · exact mul_le_mul_of_nonneg_left (ratio_strictAnti.antitone
        (sub_le_sub_right (mul_le_mul_of_nonneg_right hab.le hd) _)) hd
  unfold profileScore
  linarith

private theorem profile_score_small (k d : ℝ) :
    ∀ᶠ b : ℝ in 𝓝[>] 0, 0 < profileScore k d b := by
  have h0 : Tendsto (fun b : ℝ ↦ b) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have hc : ContinuousAt (fun b : ℝ ↦ b*d-k) 0 := by fun_prop
  have hc' : ContinuousAt (fun b ↦ ratio (b*d-k)) 0 :=
    ContinuousAt.comp' (f := fun b : ℝ ↦ b*d-k) (ratio_deriv _).continuousAt hc
  have hC := hc'.tendsto.mono_left
    (show 𝓝[>] (0 : ℝ) ≤ 𝓝 0 from nhdsWithin_le_nhds)
  have h := (hC.const_mul d).sub_const (k*d)
  have ht := (h0.mul h).const_add 1
  rw [zero_mul, add_zero] at ht
  filter_upwards [ht.eventually (Ioi_mem_nhds one_pos),
    (show ∀ᶠ b : ℝ in 𝓝[>] 0, 0 < b from self_mem_nhdsWithin)] with b hp hb
  have he : b*profileScore k d b = 1 + b*(d*ratio (b*d-k) - k*d) := by
    unfold profileScore
    field_simp [hb.ne']
    ring
  rw [← he] at hp
  exact pos_of_mul_pos_right hp hb.le

private theorem profile_score_large {k : ℝ} (hk : 0 < k) (d : ℝ) :
    ∃ c : ℝ, (0 ≤ c ∧ (d ≠ 0 → 0 < c)) ∧
      ∀ᶠ b : ℝ in atTop, profileScore k d b ≤ b⁻¹ - c := by
  rcases lt_trichotomy d 0 with hd | hd | hd
  · refine ⟨d^2,⟨sq_nonneg _,fun h ↦ sq_pos_of_ne_zero h⟩,?_⟩
    filter_upwards [eventually_ge_atTop (1 : ℝ)] with b hb
    have hm : -(b*d-k) < ratio (b*d-k) := by
      apply (lt_div_iff₀ (cdf_pos _)).mpr
      have h := phi_add_mul_cdf_pos (b*d-k)
      linarith
    have hM := mul_le_mul_of_nonpos_left hm.le hd.le
    have hB := mul_le_mul_of_nonneg_right hb (sq_nonneg d)
    unfold profileScore
    nlinarith only [hM,hB]
  · subst d
    exact ⟨0,⟨le_rfl,fun h ↦ (h rfl).elim⟩,
      Eventually.of_forall (by intro b; simp [profileScore])⟩
  · refine ⟨k*d/2,⟨by positivity,fun _ ↦ by positivity⟩,?_⟩
    have hArg : Tendsto (fun b : ℝ ↦ b*d-k) atTop atTop := by
      simpa [sub_eq_add_neg,id_eq] using
        (tendsto_atTop_add_const_right _ (-k) (tendsto_id.atTop_mul_const hd))
    have hh := (ratio_pos_tail.comp hArg).eventually (Iio_mem_nhds (half_pos hk))
    filter_upwards [hh] with b hb
    have hb' : ratio (b*d-k) ≤ k/2 := hb.le
    unfold profileScore
    linarith [mul_le_mul_of_nonneg_left hb' hd.le]

private theorem conditional_inverse_scale {n : ℕ} (x : Fin n → ℝ) {k : ℝ}
    (hk : 0 < k) (m : ℝ) (hX : ∃ i, x i ≠ m) :
    ∃! b, b ∈ Ioi (0 : ℝ) ∧
      IsMaxOn (fun b ↦ ∑ i, log (SkewLSEMG.density (k*b) m b⁻¹ (x i))) (Ioi 0) b := by
  classical
  let : Nonempty (Fin n) := ⟨Classical.choose hX⟩
  let F := fun b : ℝ ↦ ∑ i, profileTerm k (x i-m) b
  let S := fun b : ℝ ↦ ∑ i, profileScore k (x i-m) b
  have hD (b) (hb : 0 < b) : HasDerivAt F (S b) b :=
    HasDerivAt.fun_sum (u := Finset.univ) fun i _ ↦ profile_term_deriv hb k (x i-m)
  have hAnti : StrictAntiOn S (Ioi 0) := by
    intro a ha b hb hab
    exact Finset.sum_lt_sum_of_nonempty Finset.univ_nonempty
      (fun i _ ↦ profile_score_anti k (x i-m) ha hb hab)
  have hSmall : ∀ᶠ b : ℝ in 𝓝[>] 0, 0 < S b := by
    have hh := Filter.eventually_all.mpr (fun i : Fin n ↦ profile_score_small k (x i-m))
    filter_upwards [hh] with b hb
    exact Finset.sum_pos (fun i _ ↦ hb i) Finset.univ_nonempty
  choose c hc hEnd using fun i : Fin n ↦ profile_score_large hk (x i-m)
  have hc' : 0 < ∑ i, c i := by
    obtain ⟨i,hi⟩ := hX
    exact Finset.sum_pos' (fun i _ ↦ (hc i).1) ⟨i,Finset.mem_univ _,(hc i).2 (sub_ne_zero.mpr hi)⟩
  have hLarge : ∀ᶠ b : ℝ in atTop, S b < 0 := by
    have hh := Filter.eventually_all.mpr hEnd
    have hnR : Tendsto (fun b : ℝ ↦ (n : ℝ)*b⁻¹) atTop (𝓝 0) := by
      simpa only [mul_zero] using tendsto_inv_atTop_zero.const_mul (n : ℝ)
    filter_upwards [hh,hnR.eventually (Iio_mem_nhds hc')] with b hb hn
    have h := Finset.sum_le_sum (s := Finset.univ) (fun i _ ↦ hb i)
    simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
      Fintype.card_fin, nsmul_eq_mul] at h
    exact h.trans_lt (sub_neg.mpr hn)
  obtain ⟨a, ha, ha'⟩ := ((show ∀ᶠ b : ℝ in 𝓝[>] 0, 0 < b from self_mem_nhdsWithin).and hSmall).exists
  obtain ⟨b, hab, hb'⟩ := ((eventually_gt_atTop a).and hLarge).exists
  have hC : ContinuousOn S (Icc a b) := by
    apply continuousOn_finsetSum
    intro i _
    have hp (t : ℝ) (ht : t ∈ Icc a b) : t ≠ 0 := (ha.trans_le ht.1).ne'
    unfold profileScore
    have hr : Continuous ratio := continuous_iff_continuousAt.mpr fun t ↦
      (ratio_deriv t).continuousAt
    exact ((continuousOn_id.inv₀ hp).sub continuousOn_const).add
      (continuousOn_const.mul (hr.comp (by fun_prop)).continuousOn)
  obtain ⟨u, hu, hu'⟩ := intermediate_value_Icc' hab.le hC ⟨hb'.le,ha'.le⟩
  have huP : 0 < u := ha.trans_le hu.1
  have hleft : StrictMonoOn F (Ioc 0 u) := by
    apply strictMonoOn_of_deriv_pos (convex_Ioc 0 u)
      (fun t ht ↦ (hD t ht.1).continuousAt.continuousWithinAt)
    intro t ht
    rw [interior_Ioc] at ht
    rw [(hD t ht.1).deriv, ← hu']
    exact hAnti ht.1 huP ht.2
  have hright : StrictAntiOn F (Ici u) := by
    apply strictAntiOn_of_deriv_neg (convex_Ici u)
      (fun t ht ↦ (hD t (huP.trans_le ht)).continuousAt.continuousWithinAt)
    intro t ht
    rw [interior_Ici] at ht
    rw [(hD t (huP.trans ht)).deriv, ← hu']
    exact hAnti huP (huP.trans ht) ht
  have hstrict (t : ℝ) (ht : 0 < t) (hte : t ≠ u) : F t < F u := by
    rcases lt_or_gt_of_ne hte with h | h
    · exact hleft ⟨ht,h.le⟩ ⟨huP,le_rfl⟩ h
    · exact hright le_rfl h.le h
  let G := fun b : ℝ ↦ ∑ i, log (SkewLSEMG.density (k*b) m b⁻¹ (x i))
  have hG (t : ℝ) (ht : 0 < t) : G t = F t + (n : ℝ)*(log k + k^2/2) := by
    unfold G F
    have he : (∑ _ : Fin n, (log k + k^2/2)) = (n : ℝ)*(log k + k^2/2) := by
      simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
    rw [← he, ← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i _
    unfold profileTerm SkewLSEMG.density
    rw [log_mul (mul_ne_zero (mul_pos hk ht).ne' (exp_pos _).ne') (cdf_pos _).ne',
      log_mul (mul_pos hk ht).ne' (exp_pos _).ne', log_exp, log_mul hk.ne' ht.ne',
      mul_assoc k, mul_inv_cancel₀ ht.ne', mul_one, div_inv_eq_mul, mul_comm (x i-m) t]
    ring
  refine ⟨u,⟨huP,?_⟩,?_⟩
  · intro t ht
    by_cases he : t = u
    · subst t
      exact le_rfl
    · change G t ≤ G u
      rw [hG t ht,hG u huP]
      exact add_le_add_left (hstrict t ht he).le _
  · intro t ht
    by_contra he
    have hh := isMaxOn_iff.mp ht.2 u huP
    change G u ≤ G t at hh
    rw [hG t ht.1,hG u huP] at hh
    exact (hstrict t ht.1 he).not_ge (le_of_add_le_add_right hh)

/-- At held location, constant strictly positive residuals give a unique
finite rate and scale. The five-level a.e. conclusion and the pointwise
normal/exponential comparison use the same occupied sample. -/
theorem held_mu {k l : ℕ} (counts : Fin k → ℕ)
    (v : Fin l → ℕ) (y : Fin l → ℝ)
    (hN : 0 < Fintype.card (Σ i, Fin (Fin.append v (AE11Occupied.counts counts) i)))
    (m : ℝ) :
    let n := Fintype.card (AE11Occupied.Occupied counts)
    let w := AE11Occupied.counts counts
    (∀ x : Fin n → ℝ,
      let z := AE5Lomax.expanded (Fin.append v w) (Fin.append y x)
      let S : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ∏ j, SkewLSEMG.density p.1 m p.2 (z j)
      let N := SkewLSEMG.normalTrace z m (Normal.sd z m)
      let E := if ∀ j, m ≤ z j then
        SkewLSEMG.exponentialTrace z (Exponential.rate (fun j ↦ z j - m)) m else 0
      ((∃ p ∈ S, IsMaxOn L S p) ↔ (∃ j, z j ≠ m) ∧ ∃ p ∈ S, max N E ≤ L p) ∧
      ((∀ j, z j = m) → ¬ BddAbove (L '' S)) ∧
      ((∃ j, z j ≠ m) →
        ((¬ ∃ p ∈ S, IsMaxOn L S p) ↔
          (∀ p ∈ S, L p < max N E) ∧ IsLUB (L '' S) (max N E))) ∧
      ((∀ j, z j ≤ m) → ¬ ∃ p ∈ S, IsMaxOn L S p) ∧
      (∀ d > 0, (∀ j, z j = m+d) → ∃! p, p ∈ S ∧ IsMaxOn L S p) ∧
      ((∃ j, z j ≠ m) → ∀ k > 0, ∃! b, b ∈ Ioi (0 : ℝ) ∧
        IsMaxOn (fun b ↦ ∑ j, log (SkewLSEMG.density (k*b) m b⁻¹ (z j))) (Ioi 0) b)) ∧
    (5 ≤ n → ∀ᵐ x : Fin n → ℝ ∂volume,
      let z := AE5Lomax.expanded (Fin.append v w) (Fin.append y x)
      let S : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun p : ℝ × ℝ ↦ ∏ j, SkewLSEMG.density p.1 m p.2 (z j)
      let N := SkewLSEMG.normalTrace z m (Normal.sd z m)
      let E := if ∀ j, m ≤ z j then
        SkewLSEMG.exponentialTrace z (Exponential.rate (fun j ↦ z j - m)) m else 0
      (∃! p, p ∈ S ∧ IsMaxOn L S p) ↔ (∃ j, z j ≠ m) ∧ ∃ p ∈ S, max N E ≤ L p) := by
  classical
  intro n w
  constructor
  · intro x z S L N E
    refine ⟨LocScaleEMG.held_location_rms_criterion hN z m,
      LocScaleEMG.held_location_zero_residual_collapse hN z (μ := m),
      LocScaleEMG.held_location_face_supremum hN z m,
      SkewLSEMG.held_location_above_no_fit hN z m, ?_, ?_⟩
    · intro d hd hx
      have he : L = fun p : ℝ × ℝ ↦ ∏ _ : Fin (Fintype.card (Σ i, Fin (Fin.append v w i))),
          SkewLSEMG.density p.1 m p.2 (m+d) := by
        funext p
        simp only [L, hx]
      rw [he]
      exact constant_positive_unique hN hd m
    · exact fun h k hk ↦ conditional_inverse_scale z hk m h
  intro hn
  exact (AE6EMG.held_mu w (AE11Occupied.counts_pos counts)
    (lt_of_lt_of_le (by decide : 0 < 5) hn) v y m).2 hn

end

end UnivariateML.AE15EMGConstant

end
