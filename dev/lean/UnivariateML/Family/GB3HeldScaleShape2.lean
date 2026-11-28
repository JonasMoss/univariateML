module

public import UnivariateML.Family.GBEndpointTrace
public import UnivariateML.Family.Gamma
public import UnivariateML.Family.GBHeldScaleShape1
public import UnivariateML.Family.GB3EndpointBound
public import UnivariateML.Generic.SS3Sequence
public import UnivariateML.Generic.GB3Concentration
public import UnivariateML.Generic.GB3GammaRatio
public import Mathlib.Analysis.Convex.Deriv
public import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
public import Mathlib.Analysis.SpecialFunctions.ExpDeriv
public import Mathlib.Analysis.Calculus.Deriv.Slope
public import Mathlib.Analysis.Calculus.LocalExtr.Basic

import Mathlib.Tactic

/-!
# Generalized beta with held upper shape

The held-endpoint chart uses the product rate and power. The endpoint
slack is zero because these log distances are measured from the held
endpoint, which lies strictly above the sample.

## Deviations

The criteria and failure results are in log-distance coordinates.
The escape statements classify sampled likelihoods and parameter limits.
They do not assert convergence in a topology on probability measures.
-/

@[expose] public section

open Set Real Filter MeasureTheory
open scoped Topology

namespace UnivariateML.GB3HeldScaleShape2

open GBEndpointTrace (endpointObjective)
variable {n : ℕ}

private theorem endpoint_shift (d : Fin n → ℝ) (p q a s : ℝ) :
    endpointObjective d p q a s = endpointObjective (fun i ↦ s+d i) p q a 0 := by
  simp only [endpointObjective, add_zero]
  simp only [add_comm s]

private theorem log_normalizer {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    -Beta.logBeta (p, q) = log (Gamma (p + q)) - log (Gamma p) - log (Gamma q) := by
  unfold Beta.logBeta Beta.normalizer
  dsimp
  rw [log_div (mul_pos (Gamma_pos_of_pos hp) (Gamma_pos_of_pos hq)).ne'
    (Gamma_pos_of_pos (add_pos hp hq)).ne',
    log_mul (Gamma_pos_of_pos hp).ne' (Gamma_pos_of_pos hq).ne']
  ring

private noncomputable def correction (q p : ℝ) : ℝ :=
  -Beta.logBeta (p, q) - log p - (q - 1) * log (1 + p)

private theorem correction_small {q : ℝ} (hq : 0 < q) :
    Tendsto (correction q) (𝓝[>] 0) (𝓝 0) := by
  have h := Endpoint3GammaRatio.log_gamma_ratio_at_zero hq
  have hc : Tendsto (fun p : ℝ ↦ (q - 1) * log (1 + p)) (𝓝[>] 0) (𝓝 0) := by
    have h₁ : Tendsto (fun p : ℝ ↦ 1 + p) (𝓝[>] 0) (𝓝 1) := by
      simpa using (show Tendsto id (𝓝[>] (0 : ℝ)) (𝓝 0) from tendsto_id.mono_left nhdsWithin_le_nhds).const_add 1
    simpa using ((continuousAt_log one_ne_zero).tendsto.comp h₁).const_mul (q - 1)
  simpa only [sub_zero] using (h.sub hc).congr' (by
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with p hp
    rw [correction, log_normalizer hp hq, add_comm p q]
    ring)

private theorem correction_large {q : ℝ} (hq : 0 < q) :
    Tendsto (correction q) atTop (𝓝 (-log (Gamma q))) := by
  have hh : Tendsto (fun p : ℝ ↦ log (1 + p⁻¹)) atTop (𝓝 0) := by
    simpa [Function.comp_def] using (continuousAt_log one_ne_zero).tendsto.comp
      (show Tendsto (fun p : ℝ ↦ 1 + p⁻¹) atTop (𝓝 1) by
        simpa using tendsto_inv_atTop_zero.const_add (1 : ℝ))
  have h := ((Endpoint3GammaRatio.log_gamma_ratio q hq).sub_const (log (Gamma q))).sub
    (hh.const_mul (q - 1))
  simpa only [zero_sub, mul_zero, sub_zero] using h.congr' (by
    filter_upwards [eventually_gt_atTop (0 : ℝ)] with p hp
    have he : log (1 + p⁻¹) = log (1 + p) - log p := by
      rw [← log_div (by positivity : 1 + p ≠ 0) hp.ne']
      congr 1
      field_simp [hp.ne'] <;> ring
    rw [he, correction, log_normalizer hp hq]
    ring)

private noncomputable def gap (r a y : ℝ) : ℝ :=
  (1 + r / a) * (1 - exp (-(a * y)))

private theorem gap_bounds {r a y : ℝ} (hr : 0 < r) (ha : 0 < a) (hy : 0 < y) :
    min 1 (r * y) ≤ gap r a y ∧ gap r a y ≤ 1 + r * y := by
  have ht := mul_pos ha hy
  have hlow : a * y / (1 + a * y) ≤ 1 - exp (-(a * y)) := by
    have he := Real.add_one_le_exp (a * y)
    rw [exp_neg]
    have hi := (inv_le_inv₀ (exp_pos _) (by positivity : 0 < 1 + a * y)).mpr
      (by linarith : 1 + a * y ≤ exp (a * y))
    have hs : a * y / (1 + a * y) = 1 - (1 + a * y)⁻¹ := by
      field_simp
      ring
    rw [hs]
    linarith
  have hhigh : 1 - exp (-(a * y)) ≤ a * y := by linarith [Real.add_one_le_exp (-(a*y))]
  have hm := mul_le_mul_of_nonneg_left hlow (by positivity : 0 ≤ 1 + r / a)
  have he : (1 + r / a) * (a * y / (1 + a * y)) =
      (a * y + r * y) / (1 + a * y) := by
    field_simp
  rw [he] at hm
  refine ⟨le_trans ?_ hm, ?_⟩
  · apply (le_div_iff₀ (by positivity : 0 < 1 + a * y)).mpr
    nlinarith [mul_le_mul_of_nonneg_right (min_le_left (1 : ℝ) (r*y)) ht.le,
      min_le_right (1 : ℝ) (r*y)]
  · have h₁ : 1 - exp (-(a * y)) ≤ 1 := by linarith [exp_pos (-(a*y))]
    have h₂ := mul_le_mul_of_nonneg_left hhigh (div_nonneg hr.le ha.le)
    have h₃ : r / a * (a * y) = r * y := by field_simp
    unfold gap
    rw [add_mul, one_mul]
    linarith

private theorem chart {y : Fin n → ℝ} (hy : ∀ i, 0 < y i)
    {q r a : ℝ} (hq : 0 < q) (hr : 0 < r) (ha : 0 < a) :
    endpointObjective y (r / a) q a 0 =
      ∑ i, (log r - r * y i + correction q (r/a) + (q - 1) * log (gap r a (y i))) := by
  unfold endpointObjective
  apply Finset.sum_congr rfl
  intro i _
  have hp := div_pos hr ha
  have hgap : 0 < 1 - exp (-(a * y i)) :=
    sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos ha (hy i))))
  unfold correction gap
  rw [log_mul (by positivity) hgap.ne', log_div hr.ne' ha.ne']
  have he : r / a * a = r := div_mul_cancel₀ _ ha.ne'
  simp only [add_zero, he]
  ring

private theorem correction_continuous {q : ℝ} (hq : 0 < q) :
    ContinuousOn (correction q) (Ioi 0) := by
  intro p hp
  have hΓ (t : ℝ) (ht : 0 < t) : ContinuousAt (fun a ↦ log (Gamma a)) t :=
    (hasDerivAt_Gamma_of_pos ht).continuousAt.log (Gamma_pos_of_pos ht).ne'
  have hsum : ContinuousAt (fun a ↦ a + q) p := continuousAt_id.add continuousAt_const
  have h₁ := ((hΓ (p + q) (add_pos hp hq)).comp' (x := p) hsum).sub (hΓ p hp)
  have h₂ := (h₁.sub_const (log (Gamma q))).sub (continuousAt_log hp.ne')
  have h₃ : ContinuousAt (fun a : ℝ ↦ 1 + a) p := continuousAt_const.add continuousAt_id
  have h₄ : ContinuousAt (fun a ↦ log (Gamma (a+q)) - log (Gamma a) - log (Gamma q) -
      log a - (q-1)*log (1+a)) p :=
    h₂.sub ((h₃.log (add_pos one_pos (show 0 < p from hp)).ne').const_mul (q-1))
  apply ContinuousAt.continuousWithinAt
  apply h₄.congr_of_eventuallyEq
  filter_upwards [Ioi_mem_nhds hp] with a ha
  dsimp [correction]
  rw [log_normalizer ha hq]

private theorem correction_bounded {q : ℝ} (hq : 0 < q) :
    ∃ C, ∀ p > 0, correction q p ≤ C := by
  have h₁ := (correction_small hq).eventually (Iio_mem_nhds (by norm_num : (0 : ℝ) < 1))
  have h₂ := (correction_large hq).eventually (Iio_mem_nhds (lt_add_one (-log (Gamma q))))
  obtain ⟨δ, hδ, hδ'⟩ := (mem_nhdsGT_iff_exists_Ioo_subset' (by norm_num : (0 : ℝ) < 1)).mp h₁
  obtain ⟨M, hM⟩ := eventually_atTop.mp h₂
  let K := Icc δ (max M δ)
  have hK : IsCompact K := isCompact_Icc
  have hd : δ ∈ K := ⟨le_rfl, le_max_right _ _⟩
  obtain ⟨p, _, hp⟩ := hK.exists_isMaxOn ⟨δ, hd⟩
    ((correction_continuous hq).mono fun _ hz ↦ hδ.trans_le hz.1)
  refine ⟨max 1 (max (-log (Gamma q) + 1) (correction q p)), fun t ht ↦ ?_⟩
  rcases lt_or_ge t δ with h | h
  · exact (hδ' ⟨ht, h⟩).le.trans (le_max_left _ _)
  rcases le_or_gt t (max M δ) with h' | h'
  · exact (hp (show t ∈ K from ⟨h, h'⟩)).trans
      ((le_max_right _ _).trans (le_max_right _ _))
  · exact (hM t ((le_max_left _ _).trans h'.le)).le.trans
      ((le_max_left _ _).trans (le_max_right _ _))

private theorem objective_upper {q r a y C : ℝ} (hr : 0 < r) (ha : 0 < a) (hy : 0 < y)
    (hC : correction q (r / a) ≤ C) :
    let F := log r - r * y + correction q (r/a) + (q - 1) * log (gap r a y)
    let B := C + max (0 : ℝ) ((q - 1) * log (1 + y)) +
      max 0 ((q - 1) * min 0 (log y))
    (r ≤ 1 → F ≤ min q 1 * log r + B) ∧
    (1 ≤ r → F ≤ max q 1 * log r - r * y + B) := by
  intro F B
  have hG := gap_bounds hr ha hy
  have hg : 0 < gap r a y := (lt_min one_pos (mul_pos hr hy)).trans_le hG.1
  have hmin : exp (min 0 (log y)) = min 1 y := by
    rcases le_total 0 (log y) with h | h
    · rw [min_eq_left h, exp_zero, min_eq_left ((log_nonneg_iff hy).mp h)]
    · rw [min_eq_right h, exp_log hy, min_eq_right ((log_nonpos_iff hy.le).mp h)]
  have hlow (h : r ≤ 1) : log r + min 0 (log y) ≤ log (gap r a y) := by
    rw [← log_exp (log r + min 0 (log y))]
    apply log_le_log (exp_pos _)
    rw [exp_add, exp_log hr, hmin]
    exact (le_min ((mul_le_mul_of_nonneg_left (min_le_left 1 y) hr.le).trans (by simpa))
      (mul_le_mul_of_nonneg_left (min_le_right 1 y) hr.le)).trans hG.1
  have hlow' (h : 1 ≤ r) : min 0 (log y) ≤ log (gap r a y) := by
    rw [← log_exp (min 0 (log y))]
    apply log_le_log (exp_pos _)
    rw [hmin]
    exact (min_le_min le_rfl (by nlinarith [mul_nonneg (sub_nonneg.mpr h) hy.le])).trans hG.1
  have hhigh (h : r ≤ 1) : log (gap r a y) ≤ log (1 + y) :=
    log_le_log hg (hG.2.trans (by nlinarith [mul_nonneg (sub_nonneg.mpr h) hy.le]))
  have hhigh' (h : 1 ≤ r) : log (gap r a y) ≤ log r + log (1 + y) := by
    rw [← log_mul hr.ne' (by positivity : 1 + y ≠ 0)]
    exact log_le_log hg (hG.2.trans (by linarith))
  have hB₁ := le_max_right (0 : ℝ) ((q - 1) * log (1 + y))
  have hB₂ := le_max_right (0 : ℝ) ((q - 1) * min 0 (log y))
  have hB₃ := le_max_left (0 : ℝ) ((q - 1) * log (1 + y))
  have hB₄ := le_max_left (0 : ℝ) ((q - 1) * min 0 (log y))
  rcases le_total q 1 with hq | hq
  · have hq' := sub_nonpos.mpr hq
    rw [min_eq_left hq, max_eq_right hq]
    exact ⟨fun h ↦ by
      dsimp [F, B]
      nlinarith only [mul_le_mul_of_nonpos_left (hlow h) hq', hC, hB₂, hB₃, (mul_pos hr hy).le],
      fun h ↦ by
        dsimp [F, B]
        nlinarith only [mul_le_mul_of_nonpos_left (hlow' h) hq', hC, hB₂, hB₃]⟩
  · have hq' := sub_nonneg.mpr hq
    rw [min_eq_right hq, max_eq_left hq]
    exact ⟨fun h ↦ by
      dsimp [F, B]
      nlinarith only [mul_le_mul_of_nonneg_left (hhigh h) hq', hC, hB₁, hB₄, (mul_pos hr hy).le],
      fun h ↦ by
        dsimp [F, B]
        nlinarith only [mul_le_mul_of_nonneg_left (hhigh' h) hq', hC, hB₁, hB₄]⟩

private theorem gamma_trace {ι : Type*} {l : Filter ι} {y : Fin n → ℝ}
    (hy : ∀ i, 0 < y i) {q R : ℝ} (hq : 0 < q) (hR : 0 < R)
    {r a : ι → ℝ} (hr : Tendsto r l (𝓝 R)) (ha : Tendsto a l (𝓝 0))
    (hp : ∀ᶠ j in l, 0 < r j ∧ 0 < a j) :
    Tendsto (fun j ↦ endpointObjective y (r j / a j) q (a j) 0) l
      (𝓝 (∑ i, (log R - R * y i - log (Gamma q) + (q - 1) * log (R * y i)))) := by
  have hn : Tendsto (fun j ↦ a j) l (𝓝[>] 0) := tendsto_nhdsWithin_iff.mpr
    ⟨ha, hp.mono fun _ h ↦ h.2⟩
  have hdiv : Tendsto (fun j ↦ r j / a j) l atTop := by
    rw [tendsto_atTop]
    intro M
    let M' := max M 1
    have hM : 0 < M' := one_pos.trans_le (le_max_right _ _)
    filter_upwards [hr.eventually (Ioi_mem_nhds (half_lt_self hR)),
      ha.eventually (Iio_mem_nhds (div_pos (half_pos hR) hM)), hp] with j hj hj' h
    apply (le_max_left M 1).trans
    apply (le_div_iff₀ h.2).mpr
    rw [mul_comm]
    exact ((lt_div_iff₀ hM).mp hj').le.trans (show R/2 < r j from hj).le
  have hterm (i : Fin n) : Tendsto (fun j ↦ log (r j) - r j * y i +
      correction q (r j/a j) + (q-1) * log (gap (r j) (a j) (y i))) l
      (𝓝 (log R - R * y i - log (Gamma q) + (q - 1) * log (R * y i))) := by
    have hg := (ha.add hr).mul (GB3GammaRatio.normalized_exp_gap ha (tendsto_const_nhds (x := y i))
        (hp.mono fun _ h ↦ ⟨h.2, hy i⟩))
    simp only [zero_add] at hg
    have hg' : Tendsto (fun j ↦ gap (r j) (a j) (y i)) l (𝓝 (R * y i)) := by
      apply hg.congr'
      filter_upwards [hp] with j hj
      unfold gap
      field_simp [hj.2.ne'] <;> ring
    simpa only [sub_eq_add_neg,Function.comp_apply] using (((hr.log hR.ne').sub (hr.mul_const (y i))).add
      ((correction_large hq).comp hdiv)).add ((hg'.log (mul_pos hR (hy i)).ne').const_mul (q - 1))

  apply (tendsto_finsetSum Finset.univ fun i _ ↦ hterm i).congr'
  filter_upwards [hp] with j hj
  exact (chart hy hq hj.1 hj.2).symm

private theorem power_trace {ι : Type*} {l : Filter ι} {y : Fin n → ℝ}
    (hy : ∀ i, 0 < y i) {q R : ℝ} (hq : 0 < q) (hR : 0 < R)
    {r a : ι → ℝ} (hr : Tendsto r l (𝓝 R)) (ha : Tendsto a l atTop)
    (hp : ∀ᶠ j in l, 0 < r j ∧ 0 < a j) :
    Tendsto (fun j ↦ endpointObjective y (r j / a j) q (a j) 0) l
      (𝓝 (∑ i, (log R - R * y i))) := by
  have hd : Tendsto (fun j ↦ r j / a j) l (𝓝 0) := by
    simpa [div_eq_mul_inv] using hr.mul (tendsto_inv_atTop_zero.comp ha)
  have hd' : Tendsto (fun j ↦ r j / a j) l (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨hd, hp.mono fun _ h ↦ div_pos h.1 h.2⟩
  have hterm (i : Fin n) : Tendsto (fun j ↦ log (r j) - r j * y i +
      correction q (r j/a j) + (q-1) * log (gap (r j) (a j) (y i))) l
      (𝓝 (log R - R * y i)) := by
    have he := tendsto_exp_neg_atTop_nhds_zero.comp (ha.atTop_mul_const (hy i))
    have hg : Tendsto (fun j ↦ gap (r j) (a j) (y i)) l (𝓝 1) := by
      simpa [gap] using (hd.const_add 1).mul (he.const_sub 1)
    simpa using (((hr.log hR.ne').sub (hr.mul_const (y i))).add
      ((correction_small hq).comp hd')).add ((hg.log one_ne_zero).const_mul (q - 1))

  apply (tendsto_finsetSum Finset.univ fun i _ ↦ hterm i).congr'
  filter_upwards [hp] with j hj
  exact (chart hy hq hj.1 hj.2).symm

private theorem rate_box (hn : 0 < n) {y : Fin n → ℝ} (hy : ∀ i, 0 < y i)
    {q : ℝ} (hq : 0 < q) (L : ℝ) :
    ∃ δ M, 0 < δ ∧ ∀ r a : ℝ, 0 < r → 0 < a →
      L ≤ endpointObjective y (r/a) q a 0 → r ∈ Icc δ M := by
  obtain ⟨C, hC⟩ := correction_bounded hq
  let B := fun i ↦ C + max 0 ((q - 1) * log (1 + y i)) + max 0 ((q - 1) * min 0 (log (y i)))
  let T := ∑ i, y i
  have hT : 0 < T := Finset.sum_pos' (fun i _ ↦ (hy i).le)
    ⟨⟨0,hn⟩, Finset.mem_univ _, hy _⟩
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  let c := (n : ℝ) * min q 1
  let d := (n : ℝ) * max q 1
  have hc : 0 < c := mul_pos hn' (lt_min hq one_pos)
  have hd : 0 < d := mul_pos hn' (one_pos.trans_le (le_max_right _ _))
  have hs : Tendsto (fun r : ℝ ↦ c * log r + ∑ i, B i) (𝓝[>] 0) atBot :=
    tendsto_atBot_add_const_right _ _ (tendsto_log_nhdsGT_zero.const_mul_atBot hc)
  obtain ⟨δ₀, hδ₀, hδ⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp
    (hs.eventually_lt_atBot L)
  have hlog : Tendsto (fun r : ℝ ↦ log r / r) atTop (𝓝 0) := by
    simpa using tendsto_pow_log_div_mul_add_atTop 1 0 1 one_ne_zero
  have hlarge : Tendsto (fun r : ℝ ↦ d * log r - r * T + ∑ i, B i) atTop atBot := by
    apply tendsto_atBot_mono' _ ?_
      (tendsto_atBot_add_const_right _ (∑ i, B i)
        (tendsto_id.const_mul_atTop_of_neg (show -(T/2) < 0 by linarith)))
    filter_upwards [eventually_gt_atTop (0 : ℝ),
      (hlog.const_mul d).eventually (Iio_mem_nhds (show d * 0 < T / 2 by linarith))] with r hr h
    change d * (log r / r) < T/2 at h
    rw [← mul_div_assoc] at h
    have h' := (div_lt_iff₀ hr).mp h
    change d * log r - r * T + ∑ i, B i ≤ -(T/2) * r + ∑ i, B i
    linarith
  obtain ⟨M, hM⟩ := eventually_atTop.mp (hlarge.eventually_lt_atBot L)
  refine ⟨min δ₀ 1, max M 1, lt_min hδ₀ one_pos, fun r a hr ha hL ↦ ⟨?_, ?_⟩⟩
  · by_contra! h
    have hF := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦
      (objective_upper hr ha (hy i) (hC (r/a) (div_pos hr ha))).1
        (h.le.trans (min_le_right _ _))
    rw [← chart hy hq hr ha, Finset.sum_add_distrib] at hF
    simp only [B, Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at hF
    have hF' : endpointObjective y (r/a) q a 0 ≤ c * log r + ∑ i, B i := by
      simpa only [c, B, mul_assoc] using hF
    have hδ' : c * log r + ∑ i, B i < L :=
      hδ (show r ∈ Ioo 0 δ₀ from ⟨hr, h.trans_le (min_le_left _ _)⟩)
    exact hδ'.not_ge (hL.trans hF')
  · by_contra! h
    have hF := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦
      (objective_upper hr ha (hy i) (hC (r/a) (div_pos hr ha))).2
        ((le_max_right _ _).trans h.le)
    rw [← chart hy hq hr ha, Finset.sum_add_distrib, Finset.sum_sub_distrib, ← Finset.mul_sum] at hF
    simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at hF
    have hF' : endpointObjective y (r/a) q a 0 ≤ d * log r - r * T + ∑ i, B i := by
      simp only [← Finset.mul_sum] at hF
      convert hF using 1 <;> simp [d,T,B] <;> ring
    exact (hM r ((le_max_left _ _).trans h.le)).not_ge (hL.trans hF')

private noncomputable def gammaFace (y : Fin n → ℝ) (q r : ℝ) : ℝ :=
  ∑ i, (log r - r * y i - log (Gamma q) + (q - 1) * log (r * y i))

private noncomputable def powerFace (y : Fin n → ℝ) (r : ℝ) : ℝ :=
  ∑ i, (log r - r * y i)

private theorem gamma_face_max {y : Fin n → ℝ} (hy : ∀ i, 0 < y i)
    (hn : 0 < n) {q : ℝ} (hq : 0 < q) :
    let R := (n : ℝ) * q / ∑ i, y i
    0 < R ∧ ∀ r > 0, gammaFace y q r ≤ gammaFace y q R ∧
      (gammaFace y q r = gammaFace y q R ↔ r = R) := by
  intro R
  let Y := ∑ i, y i
  let N := (n : ℝ)
  have hN : 0 < N := Nat.cast_pos.mpr hn
  have hA : 0 < N * q := mul_pos hN hq
  have hY : 0 < Y := Finset.sum_pos' (fun i _ ↦ (hy i).le) ⟨⟨0, hn⟩, Finset.mem_univ _, hy _⟩
  have hR : 0 < R := div_pos hA hY
  have hRY : R * Y = N * q := div_mul_cancel₀ _ hY.ne'
  have hdiff (r : ℝ) (hr : 0 < r) :
      gammaFace y q r - gammaFace y q R = (N*q) * (log r - log R) - (r-R)*Y := by
    unfold gammaFace
    rw [← Finset.sum_sub_distrib]
    trans ∑ i, (q * (log r - log R) - (r - R) * y i)
    · apply Finset.sum_congr rfl
      intro i _
      rw [log_mul hr.ne' (hy i).ne', log_mul hR.ne' (hy i).ne']
      ring
    · simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
        nsmul_eq_mul, ← Finset.mul_sum, N, Y]
      ring
  refine ⟨hR, fun r hr ↦ ?_⟩
  have hopt := log_le_sub_one_of_pos (div_pos hr hR)
  have hEq : (N*q) * (r/R - 1) = (r-R)*Y := by rw [← hRY]; field_simp [hR.ne'] <;> ring
  have hL : gammaFace y q r - gammaFace y q R ≤ 0 := by
    rw [log_div hr.ne' hR.ne'] at hopt
    rw [hdiff r hr]
    have h := mul_le_mul_of_nonneg_left hopt hA.le
    linarith only [h, hEq]
  refine ⟨sub_nonpos.mp hL, ⟨fun he ↦ ?_, fun h ↦ by rw [h]⟩⟩
  by_contra h
  have hratio : r/R ≠ 1 := by
    intro hh
    exact h (by simpa using (div_eq_iff hR.ne').mp hh)
  have hlt := log_lt_sub_one_of_pos (div_pos hr hR) hratio
  rw [log_div hr.ne' hR.ne'] at hlt
  have H := mul_lt_mul_of_pos_left hlt hA
  have H' := hdiff r hr
  rw [he, sub_self] at H'
  linarith only [H, H', hEq]

private theorem power_face_max {y : Fin n → ℝ} (hy : ∀ i, 0 < y i) (hn : 0 < n) :
    let R := (n : ℝ) / ∑ i, y i
    0 < R ∧ ∀ r > 0, powerFace y r ≤ powerFace y R ∧
      (powerFace y r = powerFace y R ↔ r = R) := by
  simpa [gammaFace, powerFace, Gamma_one] using gamma_face_max hy hn (q := 1) one_pos

private noncomputable def objective (y : Fin n → ℝ) (q : ℝ) (v : ℝ × ℝ) : ℝ :=
  endpointObjective y (v.1 / v.2) q v.2 0

private theorem objective_continuous {y : Fin n → ℝ} (hy : ∀ i, 0 < y i) {q : ℝ} (hq : 0 < q) :
    ContinuousOn (objective y q) (Ioi 0 ×ˢ Ioi 0) := by
  intro v hv
  have hr : 0 < v.1 := hv.1
  have ha : 0 < v.2 := hv.2
  have hp : 0 < v.1/v.2 := div_pos hr ha
  have hd : ContinuousAt (fun w : ℝ × ℝ ↦ w.1/w.2) v :=
    continuous_fst.continuousAt.div continuous_snd.continuousAt ha.ne'
  have hc : ContinuousWithinAt (fun w : ℝ × ℝ ↦ correction q (w.1/w.2))
      (Ioi 0 ×ˢ Ioi 0) v :=
    (correction_continuous hq _ hp).comp (x := v) (f := fun w : ℝ × ℝ ↦ w.1/w.2)
      hd.continuousWithinAt (fun w hw ↦ div_pos hw.1 hw.2)
  have ht (i : Fin n) : ContinuousWithinAt (fun w : ℝ × ℝ ↦ log w.1 - w.1 * y i +
      correction q (w.1/w.2) + (q-1) * log (gap w.1 w.2 (y i))) (Ioi 0 ×ˢ Ioi 0) v := by
    have hg : ContinuousAt (fun w : ℝ × ℝ ↦ gap w.1 w.2 (y i)) v := by
      unfold gap
      exact (hd.const_add 1).mul
        (((continuous_snd.continuousAt.mul_const (y i)).neg.rexp).const_sub 1)
    have hg' : 0 < gap v.1 v.2 (y i) :=
      (lt_min one_pos (mul_pos hr (hy i))).trans_le (gap_bounds hr ha (hy i)).1
    exact ((((continuous_fst.continuousAt.log hr.ne').sub
      (continuous_fst.continuousAt.mul_const (y i))).continuousWithinAt.add hc).add
        ((hg.log hg'.ne').continuousWithinAt.const_mul (q-1)))
  have h := tendsto_finsetSum Finset.univ (fun i _ ↦ (ht i).tendsto)
  apply (show ContinuousWithinAt _ (Ioi (0 : ℝ) ×ˢ Ioi 0) v from h).congr
  · exact fun _ hw ↦ chart hy hq hw.1 hw.2
  · exact chart hy hq hr ha

private theorem subsequence {y : Fin n → ℝ} (hn : 0 < n) (hy : ∀ i, 0 < y i)
    {q : ℝ} (hq : 0 < q) (L : ℝ) (v : ℕ → ℝ × ℝ)
    (hv : ∀ j, v j ∈ Ioi 0 ×ˢ Ioi 0) (hL : ∀ j, L ≤ objective y q (v j)) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ z ∈ Ioi 0 ×ˢ Ioi 0, Tendsto (v ∘ φ) atTop (𝓝 z)) ∨
      (∃ R > 0, Tendsto (fun j ↦ (v (φ j)).1) atTop (𝓝 R) ∧
        Tendsto (fun j ↦ (v (φ j)).2) atTop (𝓝 0) ∧
        Tendsto (fun j ↦ objective y q (v (φ j))) atTop (𝓝 (gammaFace y q R))) ∨
      (∃ R > 0, Tendsto (fun j ↦ (v (φ j)).1) atTop (𝓝 R) ∧
        Tendsto (fun j ↦ (v (φ j)).2) atTop atTop ∧
        Tendsto (fun j ↦ objective y q (v (φ j))) atTop (𝓝 (powerFace y R)))) := by
  obtain ⟨δ,M,hδ,hbox⟩ := rate_box hn hy hq L
  let w : ℕ → ℝ × EReal := fun j ↦ ((v j).1, (v j).2)
  have hK : IsCompact (Icc δ M ×ˢ (univ : Set EReal)) := isCompact_Icc.prod isCompact_univ
  have hmem (j : ℕ) : w j ∈ Icc δ M ×ˢ (univ : Set EReal) :=
    ⟨hbox _ _ (hv j).1 (hv j).2 (hL j), mem_univ _⟩
  obtain ⟨z,hz,φ,hφ,ht⟩ := hK.tendsto_subseq hmem
  have hR : 0 < z.1 := hδ.trans_le hz.1.1
  let r := fun j ↦ (v (φ j)).1
  let a := fun j ↦ (v (φ j)).2
  have hr : Tendsto r atTop (𝓝 z.1) := (continuous_fst.tendsto z).comp ht
  have ha : Tendsto (fun j ↦ (a j : EReal)) atTop (𝓝 z.2) :=
    (continuous_snd.tendsto z).comp ht
  have hp : ∀ᶠ j in atTop, 0 < r j ∧ 0 < a j := .of_forall fun j ↦ hv (φ j)
  refine ⟨φ,hφ,?_⟩
  generalize z.2 = A at ha
  cases A using EReal.rec with
  | bot =>
    obtain ⟨j,hj,hbad⟩ := (hp.and
      ((EReal.tendsto_coe_nhds_bot_iff.mp ha).eventually_le_atBot 0)).exists
    exact (hj.2.not_ge hbad).elim
  | top =>
    have ha' := EReal.tendsto_coe_nhds_top_iff.mp ha
    exact .inr (.inr ⟨_, hR, hr, ha', power_trace hy hq hR hr ha' hp⟩)
  | coe A =>
    have ha' := EReal.tendsto_coe.mp ha
    obtain h | h := (ge_of_tendsto ha' (hp.mono fun _ h ↦ h.2.le)).lt_or_eq
    · exact .inl ⟨(z.1,A),⟨hR,h⟩,hr.prodMk_nhds ha'⟩
    · subst A
      exact .inr (.inl ⟨_, hR, hr, ha', gamma_trace hy hq hR hr ha' hp⟩)

private theorem max_of_comparison {y : Fin n → ℝ} (hn : 0 < n) (hy : ∀ i, 0 < y i)
    {q : ℝ} (hq : 0 < q) {w : ℝ × ℝ} (hw : w ∈ Ioi 0 ×ˢ Ioi 0)
    (hG : gammaFace y q (n*q/∑ i, y i) ≤ objective y q w)
    (hW : powerFace y (n/∑ i, y i) ≤ objective y q w) :
    ∃ v ∈ Ioi 0 ×ˢ Ioi 0, IsMaxOn (objective y q) (Ioi 0 ×ˢ Ioi 0) v := by
  let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
  by_cases hm : IsMaxOn (objective y q) D w
  · exact ⟨w,hw,hm⟩
  rw [isMaxOn_iff] at hm
  push Not at hm
  obtain ⟨u,hu,hwu⟩ := hm
  let L := objective y q u
  let K := {v ∈ D | L ≤ objective y q v}
  have hK : IsCompact K := by
    apply IsSeqCompact.isCompact
    intro v hv
    obtain ⟨φ,hφ,h | h | h⟩ := subsequence hn hy hq L v (fun j ↦ (hv j).1) (fun j ↦ (hv j).2)
    · obtain ⟨z,hz,ht⟩ := h
      have ht' := tendsto_nhdsWithin_iff.mpr ⟨ht, Eventually.of_forall fun j ↦ (hv (φ j)).1⟩
      have hobs := (objective_continuous hy hq z hz).tendsto.comp ht'
      exact ⟨z,⟨hz,ge_of_tendsto hobs (.of_forall fun j ↦ (hv (φ j)).2)⟩,φ,hφ,ht⟩
    · obtain ⟨r,hr,_,_,ht⟩ := h
      exact ((hG.trans_lt hwu).not_ge ((ge_of_tendsto ht (.of_forall fun j ↦ (hv (φ j)).2)).trans
        ((gamma_face_max hy hn hq).2 r hr).1)).elim
    · obtain ⟨r,hr,_,_,ht⟩ := h
      exact ((hW.trans_lt hwu).not_ge ((ge_of_tendsto ht (.of_forall fun j ↦ (hv (φ j)).2)).trans
        ((power_face_max hy hn).2 r hr).1)).elim
  obtain ⟨v,hv,hv'⟩ := hK.exists_isMaxOn ⟨u,hu,le_rfl⟩
    ((objective_continuous hy hq).mono fun _ h ↦ h.1)
  refine ⟨v,hv.1,fun z hz ↦ ?_⟩
  by_cases hh : L ≤ objective y q z
  · exact hv' ⟨hz,hh⟩
  · exact (le_of_not_ge hh).trans hv.2

private theorem power_is_beaten {y : Fin n → ℝ} (hn : 0 < n) (hy : ∀ i, 0 < y i)
    {q : ℝ} (hq : 1 < q) :
    ∃ v ∈ Ioi 0 ×ˢ Ioi 0, powerFace y ((n : ℝ) / ∑ i, y i) < objective y q v := by
  let r := (n : ℝ) / ∑ i, y i
  have hr : 0 < r := (power_face_max hy hn).1
  let x := fun i ↦ exp (-y i)
  have hx (i : Fin n) : x i ∈ Ioo 0 1 :=
    ⟨exp_pos _, exp_lt_one_iff.mpr (neg_neg_of_pos (hy i))⟩
  have hlog : (fun i ↦ log (1 / x i)) = y := by
    funext i
    simp [x, one_div, log_inv]
  have h := GBHeldScaleShape1.held_scale_power_face_beaten hn hx hq hr
  obtain ⟨a,ha,hA⟩ := ((eventually_gt_atTop (0 : ℝ)).and h).exists
  refine ⟨(r,a),⟨hr,ha⟩,?_⟩
  rw [GBEndpointTrace.endpoint_objective_eq (fun i ↦ (hx i).1) (M := 1) one_pos one_pos,
    hlog, div_self one_ne_zero, log_one] at hA
  have he : powerFace y r = (n : ℝ) * log r - r * (∑ i, y i) := by
    simp [powerFace, Finset.sum_sub_distrib, ← Finset.mul_sum, nsmul_eq_mul]
  rw [← he, sub_lt_sub_iff_right] at hA
  exact hA

private theorem faces_le_upper {y : Fin n → ℝ} (hn : 0 < n) (hy : ∀ i, 0 < y i) {q : ℝ}
    (hq : 0 < q) {C : ℝ}
    (hC : ∀ v ∈ Ioi 0 ×ˢ Ioi 0, objective y q v ≤ C) :
    gammaFace y q (n*q/∑ i, y i) ≤ C ∧ powerFace y (n/∑ i, y i) ≤ C := by
  let G := (n : ℝ)*q/∑ i, y i
  let W := (n : ℝ)/∑ i, y i
  have hG : 0 < G := (gamma_face_max hy hn hq).1
  have hW : 0 < W := (power_face_max hy hn).1
  have h₁ := gamma_trace hy hq hG (tendsto_const_nhds (x := G))
    (show Tendsto id (𝓝[>] (0 : ℝ)) (𝓝 0) from tendsto_id.mono_left nhdsWithin_le_nhds)
    ((show ∀ᶠ a : ℝ in 𝓝[>] 0, 0 < a from self_mem_nhdsWithin).mono fun a ha ↦ ⟨hG,ha⟩)
  have h₂ := power_trace hy hq hW (tendsto_const_nhds (x := W))
    (tendsto_id : Tendsto id atTop (atTop : Filter ℝ))
    ((eventually_gt_atTop (0 : ℝ)).mono fun a ha ↦ ⟨hW,ha⟩)
  exact ⟨le_of_tendsto h₁ ((show ∀ᶠ a : ℝ in 𝓝[>] 0, 0 < a from self_mem_nhdsWithin).mono
    fun a ha ↦ hC (G,a) ⟨hG,ha⟩), le_of_tendsto h₂
      ((eventually_gt_atTop (0 : ℝ)).mono fun a ha ↦ hC (W,a) ⟨hW,ha⟩)⟩

private theorem unit_value {y : Fin n → ℝ} {v : ℝ × ℝ} (hv : v ∈ Ioi 0 ×ˢ Ioi 0) :
    objective y 1 v = powerFace y v.1 := by
  have hp : 0 < v.1 / v.2 := div_pos hv.1 hv.2
  have hβ : -Beta.logBeta (v.1/v.2, 1) = log (v.1/v.2) := by
    rw [log_normalizer hp one_pos, Gamma_add_one hp.ne', Gamma_one,
      log_mul hp.ne' (Gamma_pos_of_pos hp).ne', log_one]
    ring
  unfold objective endpointObjective powerFace
  apply Finset.sum_congr rfl
  intro i _
  rw [sub_eq_add_neg (log v.2), hβ, log_div (ne_of_gt hv.1) (ne_of_gt hv.2),
    div_mul_cancel₀ _ (ne_of_gt hv.2)]
  ring

/-- The unit ridge includes constant data. At other held upper shapes
a stationary witness at the applicable face height suffices, including ties. -/
private theorem held_scale_shape2_comparison (hn : 0 < n) {y : Fin n → ℝ} (hy : ∀ i, 0 < y i)
    {q : ℝ} (hq : 0 < q) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let F := fun v : ℝ × ℝ ↦ endpointObjective y (v.1/v.2) q v.2 0
    let W := ∑ i, (log ((n : ℝ)/∑ j, y j) - ((n : ℝ)/∑ j, y j) * y i)
    let R := (n : ℝ)*q/∑ i, y i
    let G := ∑ i, (log R - R*y i - log (Gamma q) + (q-1)*log (R*y i))
    (q = 1 → (∃ v ∈ D, IsMaxOn F D v) ∧
      ∀ v ∈ D, IsMaxOn F D v ↔ v.1 = (n : ℝ)/∑ i, y i) ∧
    (q ≠ 1 → ((∃ v ∈ D, IsMaxOn F D v) ↔
      ∃ v ∈ D, fderiv ℝ F v = 0 ∧ G ≤ F v ∧ (q < 1 → W ≤ F v))) := by
  intro D F W R G
  let r := (n : ℝ)/∑ i, y i
  have hr : 0 < r := (power_face_max hy hn).1
  constructor
  · rintro rfl
    have hmax (v : ℝ × ℝ) (hv : v ∈ D) : IsMaxOn F D v ↔ v.1 = r := by
      have hvals := (power_face_max hy hn).2
      constructor
      · intro h
        have hle := h (show (r,1) ∈ D from ⟨hr,one_pos⟩)
        change objective y 1 (r,1) ≤ objective y 1 v at hle
        rw [unit_value (show (r,1) ∈ D from ⟨hr,one_pos⟩), unit_value hv] at hle
        exact (hvals _ hv.1).2.mp (le_antisymm (hvals _ hv.1).1 hle)
      · intro h w hw
        change objective y 1 w ≤ objective y 1 v
        rw [unit_value hw, unit_value hv, h]
        exact (hvals _ hw.1).1
    exact ⟨⟨(r,1),⟨hr,one_pos⟩,(hmax (r,1) ⟨hr,one_pos⟩).mpr rfl⟩,hmax⟩
  · intro hq₁
    constructor
    · rintro ⟨v,hv,hm⟩
      have hl : IsLocalMax F v :=
        hm.isLocalMax (IsOpen.mem_nhds (isOpen_Ioi.prod isOpen_Ioi) hv)
      have h := faces_le_upper hn hy hq (fun w hw ↦ hm hw)
      exact ⟨v,hv,hl.fderiv_eq_zero,h.1,fun _ ↦ h.2⟩
    · rintro ⟨v,hv,_,hG,hW⟩
      by_cases hql : q < 1
      · exact max_of_comparison hn hy hq hv hG (hW hql)
      · have hqg : 1 < q := lt_of_le_of_ne (le_of_not_gt hql) hq₁.symm
        obtain ⟨w,hw,hw'⟩ := power_is_beaten hn hy hqg
        rcases le_total (F w) (F v) with h | h
        · exact max_of_comparison hn hy hq hv hG (hw'.le.trans h)
        · exact max_of_comparison hn hy hq hw (hG.trans h) hw'.le

private theorem regular_free_bound (hn : 0 < n) {d : Fin n → ℝ} (hd : ∀ i, 0 ≤ d i)
    {q : ℝ} (hq : 1 < q) :
    ∃ C, ∀ r a s : ℝ, 0 < r → 0 < a → 0 < s →
      endpointObjective d (r/a) q a s ≤ (n : ℝ) * log r -
        r * ((n : ℝ)*s + ∑ i, d i)/2 + C := by
  obtain ⟨C,hC⟩ := correction_bounded (zero_lt_one.trans hq)
  let t := (2 * (q-1))⁻¹
  have ht : 0 < t := inv_pos.mpr (mul_pos (by norm_num) (sub_pos.mpr hq))
  have hcoef : (q - 1) * t = 1/2 := by dsimp [t]; field_simp <;> ring
  let B := C + (q-1) * (t-1-log t)
  refine ⟨(n : ℝ)*B, fun r a s hr ha hs ↦ ?_⟩
  let y := fun i ↦ s+d i
  have hy (i : Fin n) : 0 < y i := add_pos_of_pos_of_nonneg hs (hd i)
  have hh (z : ℝ) (hz : 0 ≤ z) :
      (q-1) * log (1+z) ≤ z/2 + (q-1) * (t-1-log t) := by
    have hz' : 0 < 1+z := by linarith
    have h := log_le_sub_one_of_pos (mul_pos ht hz')
    rw [log_mul ht.ne' hz'.ne'] at h
    have h' := mul_le_mul_of_nonneg_left h (sub_nonneg.mpr hq.le)
    nlinarith only [h', hcoef, congrArg (fun w : ℝ ↦ w*z) hcoef]
  rw [endpoint_shift]
  change endpointObjective y (r/a) q a 0 ≤ _
  rw [chart hy (zero_lt_one.trans hq) hr ha]
  calc
    _ ≤ ∑ i, (log r - r * y i / 2 + B) := by
      apply Finset.sum_le_sum
      intro i _
      have hb := gap_bounds hr ha (hy i)
      have hg : 0 < gap r a (y i) := (lt_min one_pos (mul_pos hr (hy i))).trans_le hb.1
      have hg' := mul_le_mul_of_nonneg_left (log_le_log hg hb.2) (sub_nonneg.mpr hq.le)
      have hc := hC (r/a) (div_pos hr ha)
      dsimp [B]
      linarith only [hh (r*y i) (mul_nonneg hr.le (hy i).le), hg', hc]
    _ = _ := by
      simp only [Finset.sum_add_distrib, Finset.sum_sub_distrib, Finset.sum_const,
        Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ← Finset.sum_div, ← Finset.mul_sum, y]
      <;> ring

/-- A finite superlevel with the upper shape held above one and the
endpoint free confines both the product rate and the endpoint slack.
The power and first shape can still move jointly. -/
theorem held_shape2_rate_slack_box (hn : 0 < n) {d : Fin n → ℝ} (hd : ∀ i, 0 ≤ d i)
    (hpos : ∃ i, 0 < d i) {q : ℝ} (hq : 1 < q) (L : ℝ) :
    ∃ δ M S, 0 < δ ∧ ∀ p a s : ℝ, 0 < p → 0 < a → 0 < s →
      L ≤ endpointObjective d p q a s → p*a ∈ Icc δ M ∧ s ≤ S := by
  obtain ⟨C,hC⟩ := regular_free_bound hn hd hq
  let D := ∑ i, d i
  have hD : 0 < D := Finset.sum_pos' (fun i _ ↦ hd i)
    (hpos.imp fun i hi ↦ ⟨Finset.mem_univ _,hi⟩)
  let N := (n : ℝ)
  have hN : 0 < N := Nat.cast_pos.mpr hn
  have hsmall : Tendsto (fun r : ℝ ↦ N * log r + C) (𝓝[>] 0) atBot :=
    tendsto_atBot_add_const_right _ _ (tendsto_log_nhdsGT_zero.const_mul_atBot hN)
  obtain ⟨δ,hδ,hδL⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp (hsmall.eventually_lt_atBot L)
  have ho : Tendsto (fun r : ℝ ↦ log r / r) atTop (𝓝 0) := by
    simpa using tendsto_pow_log_div_mul_add_atTop 1 0 1 one_ne_zero
  have hlarge : Tendsto (fun r : ℝ ↦ N * log r - r*D/2 + C) atTop atBot := by
    apply tendsto_atBot_mono' _ ?_
      (tendsto_atBot_add_const_right _ C
        (tendsto_id.const_mul_atTop_of_neg (show -(D/4) < 0 by linarith)))
    filter_upwards [eventually_gt_atTop (0 : ℝ),
      (ho.const_mul N).eventually (Iio_mem_nhds (show N * 0 < D/4 by linarith))] with r hr h
    change N * (log r/r) < D/4 at h
    rw [← mul_div_assoc] at h
    have h' := (div_lt_iff₀ hr).mp h
    change N * log r - r*D/2 + C ≤ -(D/4)*r + C
    linarith
  obtain ⟨M₀,hM₀⟩ := eventually_atTop.mp (hlarge.eventually_lt_atBot L)
  let M := max δ M₀
  have hM : 0 < M := hδ.trans_le (le_max_left _ _)
  let S := 2 * (N * log M + C - L)/(δ*N)
  refine ⟨δ,M,S,hδ,fun p a s hp ha hs hL ↦ ?_⟩
  let r := p*a
  have hr : 0 < r := mul_pos hp ha
  have hF : L ≤ N * log r - r*(N*s+D)/2 + C := by
    have hf := hC r a s hr ha hs
    rw [show r/a = p by dsimp [r]; exact mul_div_cancel_right₀ _ ha.ne'] at hf
    exact hL.trans hf
  have h₁ : δ ≤ r := by
    by_contra! h
    have hh : N * log r + C < L := hδL (show r ∈ Ioo 0 δ from ⟨hr,h⟩)
    linarith only [hF, hh, (mul_pos hr (add_pos (mul_pos hN hs) hD)).le]
  have h₂ : r ≤ M := by
    by_contra! h
    have hh := hM₀ r ((le_max_right _ _).trans h.le)
    change N * log r - r*D/2 + C < L at hh
    nlinarith only [hF, hh, (mul_pos hr (mul_pos hN hs)).le]
  refine ⟨⟨h₁,h₂⟩,?_⟩
  have hlog := mul_le_mul_of_nonneg_left (log_le_log hr h₂) hN.le
  have hmul := mul_le_mul_of_nonneg_right h₁ (mul_pos hN hs).le
  apply (le_div_iff₀ (mul_pos hδ hN)).mpr
  nlinarith only [hF,hlog,hmul,(mul_pos hr hD).le]

private noncomputable def logGap (t : ℝ) : ℝ := log (1-exp (-t))

private theorem logGap_deriv {t : ℝ} (ht : 0 < t) :
    HasDerivAt logGap (exp (-t)/(1-exp (-t))) t := by
  have h : 0 < 1 - exp (-t) := sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos ht))
  change HasDerivAt (fun y ↦ log (1-exp (-y))) _ _
  simpa only [Pi.neg_apply,id_eq,mul_neg,mul_one,neg_neg] using
    ((((hasDerivAt_id t).neg.exp).const_sub 1).log h.ne')

private theorem logGap_deriv' {t : ℝ} (ht : 0 < t) :
    HasDerivAt logGap ((exp t-1)⁻¹) t := by
  convert logGap_deriv ht using 1
  have h : 0 < exp t-1 := sub_pos.mpr (one_lt_exp_iff.mpr ht)
  rw [exp_neg]
  field_simp [h.ne', (exp_pos t).ne']

private theorem logGap_curvature {t : ℝ} (ht : 0 < t) :
    deriv (deriv logGap) t = -exp t / (exp t-1)^2 := by
  have he : 0 < exp t - 1 := sub_pos.mpr (one_lt_exp_iff.mpr ht)
  have H := ((hasDerivAt_exp t).sub_const 1).inv he.ne'
  have hEq : (fun u : ℝ ↦ (exp u-1)⁻¹) =ᶠ[𝓝 t] deriv logGap := by
    filter_upwards [Ioi_mem_nhds ht] with u hu
    exact (logGap_deriv' hu).deriv.symm
  exact (H.congr_of_eventuallyEq hEq.symm).deriv

private theorem logGap_strictConcave : StrictConcaveOn ℝ (Ioi 0) logGap := by
  apply strictConcaveOn_of_deriv2_neg' (convex_Ioi _)
    (fun t ht ↦ (logGap_deriv' ht).continuousAt.continuousWithinAt)
  intro t ht
  change deriv (deriv logGap) t < 0
  rw [logGap_curvature ht]
  exact div_neg_of_neg_of_pos (neg_neg_of_pos (exp_pos t))
    (sq_pos_of_pos (sub_pos.mpr (one_lt_exp_iff.mpr ht)))

private theorem logGap_div_deriv {t : ℝ} (ht : 0 < t) :
    HasDerivAt (fun u ↦ logGap u - log u) ((exp t-1)⁻¹-t⁻¹) t :=
  (logGap_deriv' ht).sub (hasDerivAt_log ht.ne')

private theorem logGap_div_strictConvex :
    StrictConvexOn ℝ (Ioi 0) (fun t ↦ logGap t - log t) := by
  apply strictConvexOn_of_deriv2_pos' (convex_Ioi _)
    (fun t ht ↦ (logGap_div_deriv ht).continuousAt.continuousWithinAt)
  intro t ht
  have ht' : 0 < t := ht
  have he : 0 < exp t-1 := sub_pos.mpr (one_lt_exp_iff.mpr ht')
  have H := (((hasDerivAt_exp t).sub_const 1).inv he.ne').sub (hasDerivAt_inv ht'.ne')
  have hEq : (fun u : ℝ ↦ (exp u-1)⁻¹-u⁻¹) =ᶠ[𝓝 t]
      deriv (fun u ↦ logGap u-log u) := by
    filter_upwards [Ioi_mem_nhds ht'] with u hu
    exact (logGap_div_deriv hu).deriv.symm
  change 0 < deriv (deriv (fun u ↦ logGap u - log u)) t
  rw [(H.congr_of_eventuallyEq hEq.symm).deriv]
  have h₁ : t * exp (t/2) < exp t-1 := by
    have hs := (self_lt_sinh_iff.mpr (half_pos ht'))
    rw [sinh_eq] at hs
    have hh := mul_lt_mul_of_pos_right hs (exp_pos (t/2))
    have hprod : exp (t/2) * exp (t/2) = exp t := by rw [← exp_add]; congr 1; ring
    have hprod' : exp (-(t/2)) * exp (t/2) = 1 := by rw [← exp_add]; simp
    nlinarith only [hh,hprod,hprod']
  have h₂ : t^2 * exp t < (exp t-1)^2 := by
    have hh := sq_lt_sq' (by linarith [mul_pos ht' (exp_pos (t/2))]) h₁
    have heq : exp (t/2)^2 = exp t := by rw [pow_two, ← exp_add]; congr 1; ring
    simpa only [mul_pow,heq] using hh
  have h₃ := (div_lt_div_iff₀ (sq_pos_of_pos he) (sq_pos_of_pos ht')).mpr
    (show exp t * t^2 < 1 * (exp t-1)^2 by simpa [mul_comm] using h₂)
  rw [neg_div, ← one_div (t^2)]
  linarith only [h₃]

private theorem above_tangent {f : ℝ → ℝ} (hc : StrictConvexOn ℝ (Ioi 0) f)
    {x v : ℝ} (hx : 0 < x) (hd : HasDerivAt f v x) :
    ∀ y > 0, y ≠ x → f x + v*(y-x) < f y := by
  intro y hy hne
  rcases lt_or_gt_of_ne hne with h | h
  · have h' := hc.slope_lt_of_hasDerivAt hy hx h hd
    rw [slope_def_field] at h'
    have h'' := (div_lt_iff₀ (sub_pos.mpr h)).mp h'
    linarith
  · have h' := hc.lt_slope_of_hasDerivAt hx hy h hd
    rw [slope_def_field] at h'
    linarith [(lt_div_iff₀ (sub_pos.mpr h)).mp h']

private theorem strict_integral {f g : ℝ → ℝ} {x : ℝ}
    (hf : IntegrableOn f (Ioi 0))
    (hg : Measurable g)
    (hgn : ∀ y > 0, 0 ≤ g y) (hle : ∀ y > 0, g y ≤ f y)
    (hlt : ∀ y > 0, y ≠ x → g y < f y) :
    (∫ y in Ioi (0 : ℝ), g y) < ∫ y in Ioi (0 : ℝ), f y := by
  have hg' : IntegrableOn g (Ioi 0) := hf.mono' hg.aestronglyMeasurable
    ((ae_restrict_mem measurableSet_Ioi).mono fun y hy ↦ by
      rw [Real.norm_eq_abs, abs_of_nonneg (hgn y hy)]
      exact hle y hy)
  have hpos : 0 < ∫ y in Ioi (0 : ℝ), (f y - g y) := by
    apply (integral_pos_iff_support_of_nonneg_ae
      ((ae_restrict_mem measurableSet_Ioi).mono fun y hy ↦ sub_nonneg.mpr (hle y hy))
      (hf.sub hg')).mpr
    have hsub : Ioo (max x 0) (max x 0+1) ⊆ Function.support (fun y ↦ f y - g y) := by
      intro y hy
      exact (sub_pos.mpr (hlt y ((le_max_right _ _).trans_lt hy.1)
        (ne_of_gt ((le_max_left _ _).trans_lt hy.1)))).ne'
    have hv : 0 < (volume.restrict (Ioi 0)) (Ioo (max x 0) (max x 0+1)) := by
      rw [Measure.restrict_apply measurableSet_Ioo,
        inter_eq_left.mpr (show Ioo (max x 0) (max x 0+1) ⊆ Ioi 0 from
          fun _ hy ↦ (le_max_right x 0).trans_lt hy.1),
        Real.volume_Ioo, show max x 0+1-max x 0 = 1 by ring, ENNReal.ofReal_one]
      exact zero_lt_one
    exact hv.trans_le (measure_mono hsub)
  rw [integral_sub hf hg'] at hpos
  exact sub_pos.mp hpos

private theorem normalized_tangent {f : ℝ → ℝ} {k x v : ℝ}
    (hk : 0 < k) (hx : 0 < x) (hv : v < 0)
    (hc : StrictConvexOn ℝ (Ioi 0) (fun y ↦ f y - (k-1)*log y))
    (hd : HasDerivAt (fun y ↦ f y - (k-1)*log y) v x)
    (hi : IntegrableOn (fun y ↦ exp (f y)) (Ioi 0))
    (hI : (∫ y in Ioi (0 : ℝ), exp (f y)) = 1) :
    f x < log (-v) - (-v)*x - log (Gamma k) + (k-1)*log ((-v)*x) := by
  let C := f x - (k-1)*log x - v*x
  let g := fun y : ℝ ↦ exp C * (y^(k-1) * exp (-((-v)*y)))
  have hg : Measurable g := by
    unfold g
    fun_prop
  have hgPos (y : ℝ) (hy : 0 < y) : 0 < g y :=
    mul_pos (exp_pos _) (mul_pos (rpow_pos_of_pos hy _) (exp_pos _))
  have hExp (y : ℝ) (hy : 0 < y) : g y = exp (C + (k-1)*log y + v*y) := by
    unfold g
    rw [rpow_def_of_pos hy, ← exp_add, ← exp_add]
    congr 1
    ring
  have hlt (y : ℝ) (hy : 0 < y) (hne : y ≠ x) : g y < exp (f y) := by
    rw [hExp y hy]
    exact exp_lt_exp.mpr (by
      have h := above_tangent hc hx hd y hy hne
      dsimp [C] at *
      linarith only [h])
  have hle (y : ℝ) (hy : 0 < y) : g y ≤ exp (f y) := by
    by_cases h : y = x
    · subst y
      rw [hExp x hx, show C+(k-1)*log x+v*x = f x by dsimp [C]; ring]
    · exact (hlt y hy h).le
  have hb := strict_integral hi hg (fun y hy ↦ (hgPos y hy).le) hle hlt
  rw [hI, show (∫ y in Ioi (0 : ℝ), g y) = exp C * ((1 / (-v))^k * Gamma k) by
    unfold g
    rw [integral_const_mul, integral_rpow_mul_exp_neg_mul_Ioi hk (neg_pos.mpr hv)]] at hb
  have hb' := log_lt_log (mul_pos (exp_pos C)
    (mul_pos (rpow_pos_of_pos (one_div_pos.mpr (neg_pos.mpr hv)) _) (Gamma_pos_of_pos hk))) hb
  have hV : 0 < -v := neg_pos.mpr hv
  have hK : 0 < Gamma k := Gamma_pos_of_pos hk
  rw [log_one,log_mul (exp_pos _).ne'
    (mul_ne_zero (rpow_pos_of_pos (by positivity : 0 < 1 / (-v)) _).ne' hK.ne'),log_exp,
    log_mul (rpow_pos_of_pos (by positivity : 0 < 1/(-v)) _).ne' hK.ne',
    log_rpow (by positivity : 0 < 1/(-v)),one_div,log_inv] at hb'
  rw [log_mul hV.ne' hx.ne']
  dsimp [C] at hb'
  linarith only [hb']

private theorem affine_convex {h : ℝ → ℝ} (hh : StrictConvexOn ℝ (Ioi 0) h)
    {a b : ℝ} (ha : 0 < a) (hb : 0 < b) (c d : ℝ) :
    StrictConvexOn ℝ (Ioi 0) (fun y ↦ c + d*y + b*h (a*y)) := by
  refine ⟨convex_Ioi _,?_⟩
  intro x hx y hy hxy u v hu hv huv
  have H := hh.2 (mul_pos ha hx) (mul_pos ha hy)
    (fun h ↦ hxy (mul_left_cancel₀ ha.ne' h)) hu hv huv
  change h (u*(a*x)+v*(a*y)) < u*h (a*x)+v*h (a*y) at H
  rw [show u*(a*x)+v*(a*y)=a*(u*x+v*y) by ring] at H
  simp only [smul_eq_mul]
  have H' := mul_lt_mul_of_pos_left H hb
  calc
    _ < c + d*(u*x+v*y) + b*(u*h (a*x)+v*h (a*y)) := by linarith only [H']
    _ = _ := by linear_combination -(c * huv)

private theorem constant_below_face {q p a x : ℝ} (hq : 0 < q) (hqu : q ≠ 1)
    (hp : 0 < p) (ha : 0 < a) (hx : 0 < x) :
    let k := if q < 1 then 1 else q
    ∃ r > 0, GB3Concentration.poweredBetaLogDensity p q a x <
      log r - r*x - log (Gamma k) + (k-1)*log (r*x) := by
  intro k
  let L := GB3Concentration.poweredBetaLogDensity p q a
  obtain ⟨hI,hn⟩ := GB3Concentration.powered_beta_normalized hp hq ha
  have hax := mul_pos ha hx
  have hE : 0 < exp (a*x)-1 := sub_pos.mpr (one_lt_exp_iff.mpr hax)
  by_cases h : q < 1
  · have hk : k = 1 := if_pos h
    let f := fun y ↦ -logGap y
    have hc : StrictConvexOn ℝ (Ioi 0) (fun y ↦ L y - (k-1)*log y) := by
      convert affine_convex logGap_strictConcave.neg ha (sub_pos.mpr h)
        (log a - Beta.logBeta (p,q)) (-p*a) using 1
      funext y
      rw [hk]
      simp only [L, GB3Concentration.poweredBetaLogDensity, logGap, Pi.neg_apply,
        sub_self, zero_mul, sub_zero]
      ring
    let v := -p*a - (1-q) * ((exp (a*x)-1)⁻¹ * a)
    have hv : v < 0 := by
      dsimp [v]
      nlinarith only [mul_pos hp ha, mul_pos (sub_pos.mpr h) (mul_pos (inv_pos.mpr hE) ha)]
    have hd : HasDerivAt (fun y ↦ L y - (k-1)*log y) v x := by
      have H := (((logGap_deriv' hax).comp x ((hasDerivAt_id x).const_mul a)).neg.const_mul (1-q))
      have H' := ((((hasDerivAt_id x).const_mul (-p*a)).const_add (log a - Beta.logBeta (p,q))).add H)
      convert H' using 1
      · funext y
        rw [hk]
        simp only [L, GB3Concentration.poweredBetaLogDensity, logGap, Function.comp_apply, id_eq,
          Pi.add_apply, Pi.neg_apply, sub_self, zero_mul, sub_zero]
        ring
      · dsimp [v]
        ring
    exact ⟨-v,neg_pos.mpr hv,normalized_tangent (by rw [hk]; exact one_pos) hx hv hc hd hI hn⟩
  · have hk : k = q := if_neg h
    have hqg : 1 < q := lt_of_le_of_ne (le_of_not_gt h) hqu.symm
    let t := fun y ↦ logGap y - log y
    let b := log a - Beta.logBeta (p,q) + (q-1)*log a
    have he : (fun y ↦ L y - (k-1)*log y) =ᶠ[𝓝 x]
        fun y ↦ b + (-p*a)*y + (q-1)*t (a*y) := by
      filter_upwards [Ioi_mem_nhds hx] with y hy
      rw [hk]
      simp only [L,GB3Concentration.poweredBetaLogDensity,t,b,logGap]
      rw [log_mul ha.ne' hy.ne']
      ring
    have hc : StrictConvexOn ℝ (Ioi 0) (fun y ↦ L y - (k-1)*log y) := by
      apply (affine_convex logGap_div_strictConvex ha (sub_pos.mpr hqg) b (-p*a)).congr
      intro y hy
      rw [hk]
      simp only [L,GB3Concentration.poweredBetaLogDensity,t,b,logGap]
      rw [log_mul ha.ne' (ne_of_gt hy)]
      ring
    let v := -p*a + (q-1) * (((exp (a*x)-1)⁻¹-(a*x)⁻¹)*a)
    have hv : v < 0 := by
      have hb : a*x < exp (a*x)-1 := by linarith [add_one_lt_exp hax.ne']
      have H := (inv_lt_inv₀ hE hax).mpr hb
      dsimp [v]
      nlinarith only [mul_pos hp ha,
        mul_neg_of_pos_of_neg (sub_pos.mpr hqg) (mul_neg_of_neg_of_pos (sub_neg.mpr H) ha)]
    have hd : HasDerivAt (fun y ↦ L y - (k-1)*log y) v x := by
      have H := ((logGap_div_deriv hax).comp x ((hasDerivAt_id x).const_mul a)).const_mul (q-1)
      have h' := (((hasDerivAt_id x).const_mul (-p*a)).const_add b).add H
      have hd' : HasDerivAt (fun y ↦ b + (-p*a)*y + (q-1)*t (a*y))
        (-p*a*1+(q-1)*(((exp (a*x)-1)⁻¹-(a*x)⁻¹)*(a*1))) x := by
        convert h' using 1
        funext y
        simp only [Pi.add_apply, Function.comp_apply, id_eq, t]
      convert hd'.congr_of_eventuallyEq he using 1
      ring
    exact ⟨-v,neg_pos.mpr hv,normalized_tangent (by rw [hk]; exact hq) hx hv hc hd hI hn⟩

private theorem constant_strict (hn : 0 < n) {x q : ℝ} (hx : 0 < x)
    (hq : 0 < q) (hqu : q ≠ 1) {v : ℝ × ℝ} (hv : v ∈ Ioi 0 ×ˢ Ioi 0) :
    let y : Fin n → ℝ := fun _ ↦ x
    let G := gammaFace y q ((n : ℝ)*q/∑ i, y i)
    let W := powerFace y ((n : ℝ)/∑ i, y i)
    objective y q v < if q < 1 then W else G := by
  intro y G W
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  obtain ⟨r,hr,h⟩ := constant_below_face hq hqu (div_pos hv.1 hv.2) hv.2 hx
  have hF : objective y q v = (n : ℝ)*GB3Concentration.poweredBetaLogDensity
      (v.1/v.2) q v.2 x := by
    simp only [objective,endpointObjective,GB3Concentration.poweredBetaLogDensity,y,add_zero,
      Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
  rw [hF]
  by_cases hql : q < 1
  · rw [if_pos hql] at h ⊢
    have he : powerFace y r = (n : ℝ)*(log r-r*x) := by simp only [powerFace,y,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
    simp only [Gamma_one,log_one,sub_self,zero_mul,sub_zero,add_zero] at h
    exact (show (n : ℝ)*GB3Concentration.poweredBetaLogDensity (v.1/v.2) q v.2 x <
        powerFace y r by
      simpa [he] using mul_lt_mul_of_pos_left h hN).trans_le ((power_face_max (fun _ ↦ hx) hn).2 r hr).1
  · rw [if_neg hql] at h ⊢
    have he : gammaFace y q r =
        (n : ℝ)*(log r-r*x-log (Gamma q)+(q-1)*log (r*x)) := by
      simp only [gammaFace,y,Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul]
    exact (show (n : ℝ)*GB3Concentration.poweredBetaLogDensity (v.1/v.2) q v.2 x <
        gammaFace y q r by
      simpa [he] using mul_lt_mul_of_pos_left h hN).trans_le
        ((gamma_face_max (fun _ ↦ hx) hn hq).2 r hr).1

/-- The held endpoint and upper shape criterion includes the entire
unit ridge, strict nonattainment on nonunit constants and the
stationary comparison with weak inequalities on nonconstant data. -/
theorem held_scale_shape2_criterion (hn : 0 < n) {y : Fin n → ℝ} (hy : ∀ i, 0 < y i)
    {q : ℝ} (hq : 0 < q) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let F := fun v : ℝ × ℝ ↦ endpointObjective y (v.1/v.2) q v.2 0
    let W := ∑ i, (log ((n : ℝ)/∑ j, y j) - ((n : ℝ)/∑ j, y j) * y i)
    let R := (n : ℝ)*q/∑ i, y i
    let G := ∑ i, (log R - R*y i - log (Gamma q) + (q-1)*log (R*y i))
    ((∃ v ∈ D, IsMaxOn F D v) ↔ q = 1 ∨
      ((∃ i j, y i ≠ y j) ∧
        ∃ v ∈ D, fderiv ℝ F v = 0 ∧ G ≤ F v ∧ (q < 1 → W ≤ F v))) ∧
    (q = 1 → ∀ v ∈ D, IsMaxOn F D v ↔ v.1 = (n : ℝ)/∑ i, y i) := by
  intro D F W R G
  have H := held_scale_shape2_comparison hn hy hq
  refine ⟨⟨?_,?_⟩,fun h ↦ (H.1 h).2⟩
  · intro hm
    by_cases h : q = 1
    · exact .inl h
    suffices hn' : ∃ i j, y i ≠ y j by exact .inr ⟨hn', (H.2 h).mp hm⟩
    by_contra! he
    let i₀ : Fin n := ⟨0,hn⟩
    have hey : y = fun _ ↦ y i₀ := funext fun i ↦ he i i₀
    obtain ⟨v,hv,hv'⟩ := hm
    have hh := constant_strict (v := v) hn (hy i₀) hq h hv
    have hc := faces_le_upper hn hy hq (fun w hw ↦ hv' hw)
    have hh' : F v < if q < 1 then W else G := by
      change objective y q v <
        if q < 1 then powerFace y ((n : ℝ)/∑ i, y i)
        else gammaFace y q ((n : ℝ)*q/∑ i, y i)
      rw [hey]
      exact hh
    by_cases hq' : q < 1
    · rw [if_pos hq'] at hh'
      exact hh'.not_ge hc.2
    · rw [if_neg hq'] at hh'
      exact hh'.not_ge hc.1
  · rintro (h | ⟨_,h⟩)
    · exact (H.1 h).1
    · by_cases he : q = 1
      · exact (H.1 he).1
      · exact (H.2 he).mpr h

private theorem bounded_objective (hn : 0 < n) {y : Fin n → ℝ} (hy : ∀ i, 0 < y i)
    {q : ℝ} (hq : 0 < q) :
    BddAbove (objective y q '' (Ioi 0 ×ˢ Ioi 0)) := by
  let G := gammaFace y q ((n : ℝ)*q/∑ i, y i)
  let W := powerFace y ((n : ℝ)/∑ i, y i)
  let face := fun B : ℝ ↦ B = G ∨ B = W
  apply SS3Sequence.bddAbove (face := face) (objective_continuous hy hq)
  intro v hv
  by_cases h : ∃ᶠ j in atTop, G ≤ objective y q (v j)
  · obtain ⟨φ,hφ,hval⟩ := extraction_of_frequently_atTop h
    obtain ⟨ψ,hψ,hcases⟩ := subsequence hn hy hq G (v ∘ φ)
      (fun j ↦ hv (φ j)) hval
    refine ⟨φ ∘ ψ,hφ.comp hψ,?_⟩
    rcases hcases with hz | hg | hw
    · exact .inl hz
    · obtain ⟨r,hr,_,_,ht⟩ := hg
      exact .inr ⟨G,.inl rfl,fun A hA ↦ ht.eventually
        (Iio_mem_nhds (((gamma_face_max hy hn hq).2 r hr).1.trans_lt hA))⟩
    · obtain ⟨r,hr,_,_,ht⟩ := hw
      exact .inr ⟨W,.inr rfl,fun A hA ↦ ht.eventually
        (Iio_mem_nhds (((power_face_max hy hn).2 r hr).1.trans_lt hA))⟩
  · exact ⟨id,strictMono_id,.inr ⟨G,.inl rfl,fun A hA ↦
      (not_frequently.mp h).mono fun _ hj ↦ (lt_of_not_ge hj).trans hA⟩⟩

private theorem constant_gamma_comparison (hn : 0 < n) {y : Fin n → ℝ}
    (hy : ∀ i, 0 < y i) (hc : ∀ i j, y i = y j) :
    StrictMonoOn (fun q ↦ gammaFace y q ((n : ℝ)*q/∑ i, y i)) (Ioi 0) := by
  let N := (n : ℝ)
  have hN : 0 < N := Nat.cast_pos.mpr hn
  let x := y ⟨0,hn⟩
  have hx : 0 < x := hy _
  have he (q : ℝ) (hq : 0 < q) :
      gammaFace y q ((n : ℝ)*q/∑ i, y i) =
        N*(q*log q-q-log (Gamma q)-log x) := by
    have hz : y = fun _ ↦ x := funext fun i ↦ hc i _
    have hsum : ∑ i, y i = N*x := by simp [hz,N,nsmul_eq_mul]
    have hr : N*q/(N*x) = q/x := by field_simp [hN.ne', hx.ne']
    unfold gammaFace
    rw [hsum,hr,hz]
    simp only [div_mul_cancel₀ _ hx.ne', Finset.sum_const, Finset.card_univ, Fintype.card_fin,
      nsmul_eq_mul, log_div hq.ne' hx.ne']
    ring
  have hD (q : ℝ) (hq : 0 < q) : HasDerivAt
      (fun t ↦ t * log t - t - log (Gamma t) - log x)
      (UnivariateML.Gamma.scoreGap q) q := by
    have h := (((hasDerivAt_id q).mul (hasDerivAt_log hq.ne')).sub (hasDerivAt_id q)).sub
      (((hasDerivAt_Gamma_of_pos hq).log (Gamma_pos_of_pos hq).ne').differentiableAt.hasDerivAt)
    convert h.sub_const (log x) using 1 <;>
      simp [UnivariateML.Gamma.scoreGap,UnivariateML.Gamma.digamma,Function.comp_def,
        Pi.sub_apply,Pi.mul_apply,id_eq,hq.ne']
  have hM : StrictMonoOn (fun t ↦ t * log t - t - log (Gamma t) - log x) (Ioi 0) := by
    apply strictMonoOn_of_deriv_pos (convex_Ioi _)
      (fun t ht ↦ (hD t ht).continuousAt.continuousWithinAt)
    rw [interior_Ioi]
    intro t ht
    rw [(hD t ht).deriv]
    have h := UnivariateML.Gamma.scoreGap_strictAnti ht (by
      exact add_pos ht one_pos) (lt_add_one t)
    have hh : 0 ≤ UnivariateML.Gamma.scoreGap (t+1) := by
      exact le_of_tendsto UnivariateML.Gamma.scoreGap_tendsto_atTop
        ((eventually_gt_atTop (t+1)).mono fun _ hv ↦
          (UnivariateML.Gamma.scoreGap_strictAnti (by exact add_pos ht one_pos)
            ((add_pos ht one_pos).trans hv) hv).le)
    exact hh.trans_lt h
  intro a ha b hb hab
  change gammaFace y a _ < gammaFace y b _
  rw [he a ha, he b hb]
  exact mul_lt_mul_of_pos_left (hM ha hb hab) hN

set_option maxHeartbeats 500000 in
-- One statement classifies both parameter ends and their equality cases.
/-- Every maximizing sequence at held endpoint and upper shape has
only a finite winning cluster or the stated fitted faces, after
subselection. Each fitted face realizes its sharp value. -/
theorem held_scale_shape2_failure (hn : 0 < n) {y : Fin n → ℝ} (hy : ∀ i, 0 < y i)
    {q : ℝ} (hq : 0 < q) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let F := fun v : ℝ × ℝ ↦ endpointObjective y (v.1/v.2) q v.2 0
    let P := (n : ℝ)/∑ i, y i
    let R := (n : ℝ)*q/∑ i, y i
    let G := ∑ i, (log R - R*y i - log (Gamma q) + (q-1)*log (R*y i))
    let W := ∑ i, (log P - P*y i)
    ∃ B, IsLUB (F '' D) B ∧
      Tendsto (fun a : ℝ ↦ F (R,a)) (𝓝[>] 0) (𝓝 G) ∧
      Tendsto (fun a : ℝ ↦ F (P,a)) atTop (𝓝 W) ∧
      (q = 1 → B = W ∧ ∀ v ∈ D, IsMaxOn F D v ↔ v.1 = P) ∧
      ((∀ i j, y i = y j) → q ≠ 1 → (∀ v ∈ D, F v < B) ∧
        (q < 1 → B = W ∧ G < W) ∧ (1 < q → B = G ∧ W < G)) ∧
      (∀ v : ℕ → ℝ × ℝ, (∀ j, v j ∈ D) → Tendsto (F ∘ v) atTop (𝓝 B) →
        ∃ φ : ℕ → ℕ, StrictMono φ ∧
          ((∃ z ∈ D, IsMaxOn F D z ∧ Tendsto (v ∘ φ) atTop (𝓝 z)) ∨
          (B = G ∧ Tendsto (fun j ↦ (v (φ j)).1) atTop (𝓝 R) ∧
            Tendsto (fun j ↦ (v (φ j)).2) atTop (𝓝 0)) ∨
          (q ≤ 1 ∧ B = W ∧ Tendsto (fun j ↦ (v (φ j)).1) atTop (𝓝 P) ∧
            Tendsto (fun j ↦ (v (φ j)).2) atTop atTop))) := by
  intro D F P R G W
  have hG := gamma_face_max hy hn hq
  have hW := power_face_max hy hn
  have hγ := gamma_trace hy hq hG.1 (tendsto_const_nhds (x := R))
    (show Tendsto id (𝓝[>] (0 : ℝ)) (𝓝 0) from tendsto_id.mono_left nhdsWithin_le_nhds)
    ((show ∀ᶠ a : ℝ in 𝓝[>] 0, 0 < a from self_mem_nhdsWithin).mono fun a ha ↦ ⟨hG.1,ha⟩)
  have hω := power_trace hy hq hW.1 (tendsto_const_nhds (x := P))
    (tendsto_id : Tendsto id atTop (atTop : Filter ℝ))
    ((eventually_gt_atTop (0 : ℝ)).mono fun a ha ↦ ⟨hW.1,ha⟩)
  let B := sSup (F '' D)
  have hB : IsLUB (F '' D) B :=
    isLUB_csSup ⟨F (1,1),mem_image_of_mem F ⟨one_pos,one_pos⟩⟩ (bounded_objective hn hy hq)
  have hall (v : ℝ × ℝ) (hv : v ∈ D) : F v ≤ B := hB.1 (mem_image_of_mem F hv)
  have hfaces : G ≤ B ∧ W ≤ B := faces_le_upper hn hy hq hall
  have hopen : 1 < q → W < B := by
    intro h
    obtain ⟨v,hv,hle⟩ := power_is_beaten hn hy h
    exact hle.trans_le (hall v hv)
  refine ⟨B,hB,hγ,hω,?_,?_,?_⟩
  · rintro rfl
    have hval (v : ℝ × ℝ) (hv : v ∈ D) : F v ≤ W := by
      change objective y 1 v ≤ powerFace y P
      rw [unit_value hv]
      exact (hW.2 v.1 hv.1).1
    exact ⟨le_antisymm (hB.2 (by rintro _ ⟨v,hv,rfl⟩; exact hval v hv)) hfaces.2,
      (held_scale_shape2_comparison hn hy one_pos).1 rfl |>.2⟩
  · intro hc hq₁
    let i₀ : Fin n := ⟨0,hn⟩
    have he : y = fun _ ↦ y i₀ := funext fun i ↦ hc i i₀
    have hf (v : ℝ × ℝ) (hv : v ∈ D) : F v < if q < 1 then W else G := by
      change objective y q v < if q < 1 then powerFace y P else gammaFace y q R
      dsimp [P,R]
      rw [he]
      exact constant_strict hn (hy i₀) hq hq₁ hv
    have hl : B = if q < 1 then W else G := by
      apply le_antisymm (hB.2 (by rintro _ ⟨v,hv,rfl⟩; exact (hf v hv).le))
      split_ifs
      · exact hfaces.2
      · exact hfaces.1
    have hmono := constant_gamma_comparison hn hy hc
    have heq : gammaFace y 1 ((n : ℝ)*1/∑ i, y i) = W := by
      simp [W,P,gammaFace,Gamma_one]
    exact ⟨fun v hv ↦ hl ▸ hf v hv,
      fun h ↦ ⟨by simpa [h] using hl,
        by
          have H := hmono hq one_pos h
          change gammaFace y q R < gammaFace y 1 _ at H
          rwa [heq] at H⟩,
      fun h ↦ ⟨by simpa [not_lt_of_gt h] using hl,
        by
          have H := hmono one_pos hq h
          change gammaFace y 1 _ < gammaFace y q R at H
          rwa [heq] at H⟩⟩
  · intro v hv hlim
    obtain ⟨ψ,hψ,hψ'⟩ := extraction_of_frequently_atTop
      ((hlim.eventually (Ioi_mem_nhds (sub_lt_self B zero_lt_one))).mono fun _ hj ↦ hj.le).frequently
    obtain ⟨φ,hφ,hcases⟩ := subsequence hn hy hq (B-1) (v ∘ ψ)
      (fun j ↦ hv (ψ j)) hψ'
    let ρ := ψ ∘ φ
    have hρ : StrictMono ρ := hψ.comp hφ
    have hlim' := hlim.comp hρ.tendsto_atTop
    refine ⟨ρ,hρ,?_⟩
    rcases hcases with hz | hg | hw
    · obtain ⟨z,hz,ht⟩ := hz
      have hc := (objective_continuous hy hq z hz).tendsto.comp
        (tendsto_nhdsWithin_iff.mpr ⟨ht,.of_forall fun j ↦ hv (ρ j)⟩)
      have he := tendsto_nhds_unique hc hlim'
      exact .inl ⟨z,hz,fun w hw ↦ by
        change F w ≤ objective y q z
        rw [he]
        exact hall w hw,ht⟩
    · obtain ⟨r,hr,hrt,hat,ht⟩ := hg
      have he := tendsto_nhds_unique ht hlim'
      have hmax := hG.2 r hr
      have he' : gammaFace y q r = G :=
        le_antisymm hmax.1 (hfaces.1.trans_eq he.symm)
      have hR' : r = R := hmax.2.mp he'
      exact .inr (.inl ⟨he.symm.trans he',hR' ▸ hrt,hat⟩)
    · obtain ⟨r,hr,hrt,hat,ht⟩ := hw
      have he := tendsto_nhds_unique ht hlim'
      have hmax := hW.2 r hr
      have he' : powerFace y r = W :=
        le_antisymm hmax.1 (hfaces.2.trans_eq he.symm)
      have hB' : B = W := he.symm.trans he'
      have hq' : q ≤ 1 := le_of_not_gt (fun h ↦ (hopen h).ne hB'.symm)
      have her : r = P := hmax.2.mp he'
      exact .inr (.inr ⟨hq',hB',by rw [← her]; exact hrt,hat⟩)

private theorem p_large {ι : Type*} {l : Filter ι} {r a : ι → ℝ} {R : ℝ}
    (hR : 0 < R) (hr : Tendsto r l (𝓝 R)) (ha : Tendsto a l (𝓝 0))
    (hdom : ∀ᶠ j in l, 0 < a j) : Tendsto (fun j ↦ r j/a j) l atTop := by
  rw [tendsto_atTop]
  intro M
  let M' := max M 1
  have hM : 0 < M' := one_pos.trans_le (le_max_right _ _)
  filter_upwards [hr.eventually (Ioi_mem_nhds (half_lt_self hR)),
    ha.eventually (Iio_mem_nhds (div_pos (half_pos hR) hM)), hdom] with j hj hj' h
  apply (le_max_left M 1).trans
  apply (le_div_iff₀ h).mpr
  change R/2 < r j at hj
  change a j < R/2/M' at hj'
  rw [mul_comm]
  exact ((lt_div_iff₀ hM).mp hj').le.trans hj.le

private theorem variable_gamma_trace {ι : Type*} {l : Filter ι} {d : Fin n → ℝ}
    (hd : ∀ i, 0 ≤ d i) {q R S : ℝ} (hq : 0 < q) (hR : 0 < R) (hS : 0 < S)
    {r a s : ι → ℝ} (hr : Tendsto r l (𝓝 R)) (ha : Tendsto a l (𝓝 0))
    (hs : Tendsto s l (𝓝 S)) (hdom : ∀ᶠ j in l, 0 < r j ∧ 0 < a j ∧ 0 < s j) :
    Tendsto (fun j ↦ endpointObjective d (r j/a j) q (a j) (s j)) l
      (𝓝 (gammaFace (fun i ↦ S+d i) q R)) := by
  have hdiv := p_large hR hr ha (hdom.mono fun _ h ↦ h.2.1)
  have hterm (i : Fin n) : Tendsto (fun j ↦ log (r j) - r j * (s j+d i) +
      correction q (r j/a j) + (q-1) * log (gap (r j) (a j) (s j+d i))) l
      (𝓝 (log R - R * (S+d i) - log (Gamma q) + (q-1)*log (R*(S+d i)))) := by
    have hY := hs.add_const (d i)
    have hYp : 0 < S+d i := add_pos_of_pos_of_nonneg hS (hd i)
    have hg := (ha.add hr).mul (GB3GammaRatio.normalized_exp_gap ha hY
      (hdom.mono fun _ h ↦ ⟨h.2.1,add_pos_of_pos_of_nonneg h.2.2 (hd i)⟩))
    simp only [zero_add] at hg
    have hg' : Tendsto (fun j ↦ gap (r j) (a j) (s j+d i)) l (𝓝 (R*(S+d i))) := by
      apply hg.congr'
      filter_upwards [hdom] with j hj
      unfold gap
      field_simp [hj.2.1.ne'] <;> ring
    simpa only [sub_eq_add_neg,Function.comp_apply] using (((hr.log hR.ne').sub (hr.mul hY)).add
      ((correction_large hq).comp hdiv)).add ((hg'.log (mul_pos hR hYp).ne').const_mul (q-1))
  apply (tendsto_finsetSum Finset.univ fun i _ ↦ hterm i).congr'
  filter_upwards [hdom] with j hj
  exact ((endpoint_shift d (r j/a j) q (a j) (s j)).trans
    (chart (fun i ↦ add_pos_of_pos_of_nonneg hj.2.2 (hd i)) hq hj.1 hj.2.1)).symm

private theorem variable_power_trace {ι : Type*} {l : Filter ι} {d : Fin n → ℝ}
    (hd : ∀ i, 0 ≤ d i) {q R S : ℝ} (hq : 0 < q) (hR : 0 < R)
    {r a s : ι → ℝ} {ell : Fin n → ℝ} (hell : ∀ i, 0 ≤ ell i ∧ ell i < 1)
    (hr : Tendsto r l (𝓝 R)) (ha : Tendsto a l atTop)
    (hs : Tendsto s l (𝓝 S)) (hdom : ∀ᶠ j in l, 0 < r j ∧ 0 < a j ∧ 0 < s j)
    (hexp : ∀ i, Tendsto (fun j ↦ exp (-(a j*(s j+d i)))) l (𝓝 (ell i))) :
    Tendsto (fun j ↦ endpointObjective d (r j/a j) q (a j) (s j)) l
      (𝓝 (∑ i, (log R - R*(S+d i)+(q-1)*log (1-ell i)))) := by
  have hp : Tendsto (fun j ↦ r j / a j) l (𝓝 0) := by
    simpa [div_eq_mul_inv] using hr.mul (tendsto_inv_atTop_zero.comp ha)
  have hp' : Tendsto (fun j ↦ r j / a j) l (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨hp, hdom.mono fun _ h ↦ div_pos h.1 h.2.1⟩
  have hterm (i : Fin n) : Tendsto (fun j ↦ log (r j) - r j * (s j+d i) +
      correction q (r j/a j) + (q-1) * log (gap (r j) (a j) (s j+d i))) l
      (𝓝 (log R - R*(S+d i)+(q-1)*log (1-ell i))) := by
    have hg : Tendsto (fun j ↦ gap (r j) (a j) (s j+d i)) l (𝓝 (1-ell i)) := by
      simpa [gap] using (hp.const_add 1).mul ((hexp i).const_sub 1)
    simpa using (((hr.log hR.ne').sub (hr.mul (hs.add_const (d i)))).add
      ((correction_small hq).comp hp')).add
      ((hg.log (sub_pos.mpr (hell i).2).ne').const_mul (q-1))
  apply (tendsto_finsetSum Finset.univ fun i _ ↦ hterm i).congr'
  filter_upwards [hdom] with j hj
  exact ((endpoint_shift d (r j/a j) q (a j) (s j)).trans
    (chart (fun i ↦ add_pos_of_pos_of_nonneg hj.2.2 (hd i)) hq hj.1 hj.2.1)).symm

/-- The regular free-endpoint likelihood has the shifted gamma trace
and the power trace with a separate penalty for every tied contact.
The penalty vanishes when the scaled slack diverges. -/
theorem held_shape2_regular_face_limits {ι : Type*} {l : Filter ι} {d : Fin n → ℝ}
    (hd : ∀ i, 0 ≤ d i) {q R : ℝ} (hq : 1 < q) (hR : 0 < R) {r a s : ι → ℝ}
    (hdom : ∀ᶠ j in l, 0 < r j ∧ 0 < a j ∧ 0 < s j) (hr : Tendsto r l (𝓝 R)) :
    let F := fun j ↦ endpointObjective d (r j/a j) q (a j) (s j)
    (∀ S > 0, Tendsto a l (𝓝 0) → Tendsto s l (𝓝 S) →
      Tendsto F l (𝓝 (∑ i, (log R - R*(S+d i) - log (Gamma q) +
        (q-1)*log (R*(S+d i)))))) ∧
    (∀ S > 0, Tendsto a l atTop → Tendsto s l (𝓝 S) →
      Tendsto F l (𝓝 (∑ i, (log R-R*(S+d i))))) ∧
    (∀ Z > 0, Tendsto a l atTop → Tendsto s l (𝓝 0) →
      Tendsto (fun j ↦ a j*s j) l (𝓝 Z) →
      Tendsto F l (𝓝 (∑ i, (log R-R*d i+(q-1)*log (1-(if d i = 0 then exp (-Z) else 0)))))) ∧
    (Tendsto a l atTop → Tendsto s l (𝓝 0) → Tendsto (fun j ↦ a j*s j) l atTop →
      Tendsto F l (𝓝 (∑ i, (log R-R*d i)))) := by
  intro F
  have hq' := zero_lt_one.trans hq
  refine ⟨fun S hS ha hs ↦ variable_gamma_trace hd hq' hR hS hr ha hs hdom,?_,?_,?_⟩
  · intro S hS ha hs
    have H (i : Fin n) : Tendsto (fun j ↦ a j*(s j+d i)) l atTop := by
      apply tendsto_atTop_mono' _ ?_ (ha.atTop_mul_const (half_pos hS))
      filter_upwards [hdom,hs.eventually (Ioi_mem_nhds (half_lt_self hS))] with j hj hj'
      exact mul_le_mul_of_nonneg_left (by linarith only [hj',hd i]) hj.2.1.le
    simpa using variable_power_trace hd hq' hR (ell := fun _ ↦ 0)
      (fun _ ↦ ⟨le_rfl,zero_lt_one⟩) hr ha hs hdom
      (fun i ↦ tendsto_exp_neg_atTop_nhds_zero.comp (H i))
  · intro Z hZ ha hs hprod
    let ell := fun i ↦ if d i = 0 then exp (-Z) else 0
    have hell (i : Fin n) : 0 ≤ ell i ∧ ell i < 1 := by
      unfold ell
      split_ifs
      · exact ⟨(exp_pos _).le,exp_lt_one_iff.mpr (neg_neg_of_pos hZ)⟩
      · exact ⟨le_rfl,zero_lt_one⟩
    have H (i : Fin n) : Tendsto (fun j ↦ exp (-(a j*(s j+d i)))) l (𝓝 (ell i)) := by
      by_cases hi : d i = 0
      · simpa [ell,hi] using (hprod.neg.rexp)
      · have hD : 0 < d i := (hd i).lt_of_ne (Ne.symm hi)
        have H := tendsto_exp_neg_atTop_nhds_zero.comp (ha.atTop_mul_const hD)
        have H' := (hprod.neg.rexp).mul H
        simp only [mul_zero] at H'
        rw [show ell i = 0 by simp [ell,hi]]
        exact H'.congr fun j ↦ by
          simp only [Function.comp_apply]
          rw [← exp_add]
          congr 1
          ring
    simpa [ell] using variable_power_trace hd hq' hR hell hr ha hs hdom H
  · intro ha hs hprod
    have H (i : Fin n) : Tendsto (fun j ↦ a j*(s j+d i)) l atTop := by
      apply tendsto_atTop_mono' _ ?_ hprod
      filter_upwards [hdom] with j hj
      exact mul_le_mul_of_nonneg_left (le_add_of_nonneg_right (hd i)) hj.2.1.le
    simpa using variable_power_trace hd hq' hR (ell := fun _ ↦ 0)
      (fun _ ↦ ⟨le_rfl,zero_lt_one⟩) hr ha hs hdom
      (fun i ↦ tendsto_exp_neg_atTop_nhds_zero.comp (H i))

private noncomputable def shiftedGamma (d : Fin n → ℝ) (q : ℝ) (v : ℝ × ℝ) : ℝ :=
  gammaFace (fun i ↦ v.2+d i) q v.1

private theorem shifted_gamma_fitted (hn : 0 < n) {d : Fin n → ℝ}
    (hd : ∀ i, 0 ≤ d i) (hzero : ∃ i, d i = 0) (hpos : ∃ i, 0 < d i)
    {q : ℝ} (hq : 1 < q) :
    ∃ v ∈ Ioi 0 ×ˢ Ioi 0, IsMaxOn (shiftedGamma d q) (Ioi 0 ×ˢ Ioi 0) v := by
  let N := (n : ℝ)
  let D := ∑ i, d i
  have hN : 0 < N := Nat.cast_pos.mpr hn
  have hD : 0 < D := Finset.sum_pos' (fun i _ ↦ hd i)
    (hpos.imp fun i hi ↦ ⟨Finset.mem_univ _,hi⟩)
  have hq' : 0 < q := zero_lt_one.trans hq
  let r := fun s : ℝ ↦ N*q/(N*s+D)
  let P := fun s : ℝ ↦ shiftedGamma d q (r s,s)
  have hr (s : ℝ) (hs : 0 ≤ s) : 0 < r s :=
    div_pos (mul_pos hN hq') (add_pos_of_nonneg_of_pos (mul_nonneg hN.le hs) hD)
  have hsum (s : ℝ) : (∑ i, (s+d i)) = N*s+D := by
    simp [N,D,Finset.sum_add_distrib,nsmul_eq_mul]
  have hfit (s : ℝ) (hs : 0 < s) (t : ℝ) (ht : 0 < t) : shiftedGamma d q (t,s) ≤ P s := by
    have H := gamma_face_max (y := fun i ↦ s+d i)
      (fun i ↦ add_pos_of_pos_of_nonneg hs (hd i)) hn hq'
    simpa [P,r,hsum,shiftedGamma,N] using (H.2 t ht).1
  have hrc {s : ℝ} (hs : 0 ≤ s) : ContinuousAt r s :=
    continuousAt_const.div ((continuousAt_id.const_mul N).add_const D)
      (add_pos_of_nonneg_of_pos (mul_nonneg hN.le hs) hD).ne'
  have hPc : ContinuousOn P (Ioi 0) := by
    intro s hs
    have ht (i : Fin n) : ContinuousAt (fun s ↦ log (r s) - r s*(s+d i) - log (Gamma q) +
        (q-1)*log (r s*(s+d i))) s := by
      have hr' := hrc hs.le
      have dg := hr'.mul (continuousAt_id.add_const (d i))
      have hh := mul_pos (hr s hs.le) (add_pos_of_pos_of_nonneg hs (hd i))
      exact (((hr'.log (hr s hs.le).ne').sub dg).sub_const _).add ((dg.log hh.ne').const_mul _)
    exact (tendsto_finsetSum Finset.univ fun i _ ↦ (ht i).tendsto).mono_left nhdsWithin_le_nhds
  have hP_inf : Tendsto P atTop atBot := by
    obtain ⟨C,hC⟩ := regular_free_bound hn hd hq
    have hbound (s : ℝ) (hs : 0 < s) :
        P s ≤ N*(-1-log (s/2))+C := by
      have H := variable_gamma_trace hd hq' (hr s hs.le) hs
        (tendsto_const_nhds (x := r s)) (show Tendsto id (𝓝[>] (0 : ℝ)) (𝓝 0) from tendsto_id.mono_left nhdsWithin_le_nhds)
        (tendsto_const_nhds (x := s))
        ((show ∀ᶠ a : ℝ in 𝓝[>] 0, 0 < a from self_mem_nhdsWithin).mono fun a ha ↦ ⟨hr s hs.le,ha,hs⟩)
      have hU : P s ≤ N*log (r s)-r s*(N*s+D)/2+C :=
        le_of_tendsto H ((show ∀ᶠ a : ℝ in 𝓝[>] 0, 0 < a from self_mem_nhdsWithin).mono
          fun a ha ↦ hC (r s) a s (hr s hs.le) ha hs)
      have h := log_le_sub_one_of_pos (mul_pos (hr s hs.le) (half_pos hs))
      rw [log_mul (hr s hs.le).ne' (half_pos hs).ne'] at h
      nlinarith only [hU,mul_le_mul_of_nonneg_left h hN.le,mul_nonneg (hr s hs.le).le hD.le]
    have h := tendsto_log_atTop.comp (tendsto_id.atTop_div_const (by norm_num : 0 < (2 : ℝ)))
    have H : Tendsto (fun s : ℝ ↦ N*(-1-log (s/2))+C) atTop atBot := by
      apply (tendsto_atBot_add_const_right _ C ((tendsto_atTop_add_const_left atTop
        (1 : ℝ) h).const_mul_atTop_of_neg (show -N < 0 from neg_neg_of_pos hN))).congr
      intro s
      change -N*(1+log (s/2))+C = _
      ring
    exact tendsto_atBot_mono' _ ((eventually_gt_atTop (0 : ℝ)).mono fun s hs ↦ hbound s hs) H
  have hP₀ : Tendsto P (𝓝[>] 0) atBot := by
    obtain ⟨j,hj⟩ := hzero
    let r₀ := r 0
    have hr₀ : 0 < r₀ := hr 0 le_rfl
    have hR : Tendsto r (𝓝[>] 0) (𝓝 r₀) := (hrc le_rfl).tendsto.mono_left nhdsWithin_le_nhds
    have hs : Tendsto id (𝓝[>] (0 : ℝ)) (𝓝 0) := tendsto_id.mono_left nhdsWithin_le_nhds
    have hprod : Tendsto (fun s ↦ r s*s) (𝓝[>] 0) (𝓝 0) := by simpa using hR.mul hs
    have hd' : Tendsto (fun s ↦ r s*s) (𝓝[>] 0) (𝓝[>] 0) := tendsto_nhdsWithin_iff.mpr
      ⟨hprod,(show ∀ᶠ s : ℝ in 𝓝[>] 0, 0 < s from self_mem_nhdsWithin).mono
        fun s hs ↦ mul_pos (hr s hs.le) hs⟩
    have hlog := (tendsto_log_nhdsGT_zero.comp hd').const_mul_atBot (sub_pos.mpr hq)
    let B := N*(log (r₀+1)-log (Gamma q)+(q-1)*log (1+(r₀+1)*(1+D)))
    apply tendsto_atBot_mono' _ ?_ (tendsto_atBot_add_const_right _ B hlog)
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ)),hR.eventually (Iio_mem_nhds (lt_add_one r₀)),
      hs.eventually (Iio_mem_nhds (show (0 : ℝ) < 1 from zero_lt_one))] with s hs' hsR hs₁
    have hU (i : Fin n) : r s*(s+d i) ≤ 1+(r₀+1)*(1+D) := by
      have hi : d i ≤ D := Finset.single_le_sum (s := Finset.univ) (fun k _ ↦ hd k) (Finset.mem_univ _)
      have ha : s+d i ≤ 1+D := add_le_add hs₁.le hi
      exact (mul_le_mul (le_of_lt hsR) ha (add_pos_of_pos_of_nonneg hs' (hd i)).le
        (by positivity : 0 ≤ r₀+1)).trans (by linarith)
    change P s ≤ (q-1)*log (r s*s)+B
    unfold P shiftedGamma gammaFace
    have hsum' : ∀ i, log (r s)-r s*(s+d i)-log (Gamma q)+(q-1)*log (r s*(s+d i)) ≤
        log (r₀+1)-log (Gamma q)+(q-1)*log (1+(r₀+1)*(1+D)) +
          (if i = j then (q-1)*log (r s*s) else 0) := by
      intro i
      have hlo := log_le_log (hr s hs'.le) hsR.le
      have hnon := mul_pos (hr s hs'.le) (add_pos_of_pos_of_nonneg hs' (hd i))
      by_cases hi : i = j
      · subst i
        rw [hj,add_zero,if_pos rfl]
        have H : 0 ≤ (q-1)*log (1+(r₀+1)*(1+D)) :=
          mul_nonneg (sub_nonneg.mpr hq.le) (log_nonneg (le_add_of_nonneg_right
            (mul_nonneg (add_nonneg hr₀.le zero_le_one) (add_nonneg zero_le_one hD.le))))
        have H' := mul_pos (hr s hs'.le) hs'
        linarith only [hlo,H'.le,H]
      · rw [if_neg hi,add_zero]
        have H := mul_le_mul_of_nonneg_left (log_le_log hnon (hU i)) (sub_nonneg.mpr hq.le)
        linarith only [hlo,hnon.le,H]
    calc
      _ ≤ ∑ i, (log (r₀+1)-log (Gamma q)+(q-1)*log (1+(r₀+1)*(1+D)) +
          (if i = j then (q-1)*log (r s*s) else 0)) :=
        Finset.sum_le_sum (fun i _ ↦ hsum' i)
      _ = _ := by simp [Finset.sum_add_distrib,nsmul_eq_mul,B,N,add_comm] <;> ring
  have hL : ∀ᶠ s in 𝓝[>] (0 : ℝ), P s < P 1 := hP₀.eventually_lt_atBot _
  obtain ⟨δ,hδ,hδ'⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp hL
  obtain ⟨M,hM⟩ := eventually_atTop.mp (hP_inf.eventually_lt_atBot (P 1))
  let K := Icc (min δ 1) (max M 1)
  have h1 : (1 : ℝ) ∈ K := ⟨min_le_right _ _,le_max_right _ _⟩
  have hsub : K ⊆ Ioi (0 : ℝ) := fun s hs ↦ (lt_min hδ one_pos).trans_le hs.1
  obtain ⟨s,hs,hsmax⟩ := (isCompact_Icc (a := min δ 1) (b := max M 1)).exists_isMaxOn
    ⟨1,h1⟩ (hPc.mono hsub)
  have hSP (t : ℝ) (ht : 0 < t) : P t ≤ P s := by
    by_cases hk : t ∈ K
    · exact hsmax hk
    · by_cases h : t < min δ 1
      · exact (hδ' (show t ∈ Ioo 0 δ from ⟨ht,h.trans_le (min_le_left _ _)⟩)).le.trans (hsmax h1)
      · have ht' : max M 1 < t := lt_of_not_ge fun ht' ↦ hk ⟨le_of_not_gt h,ht'⟩
        exact (hM t ((le_max_left _ _).trans ht'.le)).le.trans (hsmax h1)
  exact ⟨(r s,s),⟨hr s (hsub hs).le,hsub hs⟩,fun w hw ↦ (hfit w.2 hw.2 w.1 hw.1).trans (hSP w.2 hw.2)⟩

private theorem gapzero_loss {ι : Type*} {l : Filter ι} {d : Fin n → ℝ}
    (hd : ∀ i, 0 ≤ d i) (hzero : ∃ i, d i = 0) {q R S : ℝ} (hq : 1 < q)
    (hR : 0 < R) (hS : 0 ≤ S) {r a s : ι → ℝ}
    (hr : Tendsto r l (𝓝 R)) (hs : Tendsto s l (𝓝 S))
    (hdom : ∀ᶠ j in l, 0 < r j ∧ 0 < a j ∧ 0 < s j)
    (hz : Tendsto (fun j ↦ gap (r j) (a j) (s j)) l (𝓝 0)) :
    Tendsto (fun j ↦ endpointObjective d (r j/a j) q (a j) (s j)) l atBot := by
  obtain ⟨i,hi⟩ := hzero
  obtain ⟨C,hC⟩ := correction_bounded (zero_lt_one.trans hq)
  let R' := R+1
  let S' := S+1
  let B := fun k ↦ log R' + C + (q-1)*log (1+R'*(S'+d k))
  have hR' : 0 < R' := by dsimp [R']; positivity
  have hS' : 0 < S' := by dsimp [S']; positivity
  have hz' : Tendsto (fun j ↦ gap (r j) (a j) (s j)) l (𝓝[>] 0) :=
    tendsto_nhdsWithin_iff.mpr ⟨hz,hdom.mono fun j h ↦
      (lt_min one_pos (mul_pos h.1 h.2.2)).trans_le (gap_bounds h.1 h.2.1 h.2.2).1⟩
  have h := (tendsto_log_nhdsGT_zero.comp hz').const_mul_atBot (sub_pos.mpr hq)
  apply tendsto_atBot_mono' _ ?_ (tendsto_atBot_add_const_right _ (∑ k, B k) h)
  filter_upwards [hdom,hr.eventually (Iio_mem_nhds (lt_add_one R)),
    hs.eventually (Iio_mem_nhds (lt_add_one S))] with j hj hjr hjs
  rw [endpoint_shift d (r j/a j) q (a j) (s j), chart (fun k ↦ add_pos_of_pos_of_nonneg hj.2.2 (hd k))
      (zero_lt_one.trans hq) hj.1 hj.2.1]
  have hU (k : Fin n) : log (r j) - r j*(s j+d k) + correction q (r j/a j) +
      (q-1)*log (gap (r j) (a j) (s j+d k)) ≤ B k +
        (if k = i then (q-1)*log (gap (r j) (a j) (s j)) else 0) := by
    have hY : 0 < s j+d k := add_pos_of_pos_of_nonneg hj.2.2 (hd k)
    have hG := gap_bounds hj.1 hj.2.1 hY
    have hgp := (lt_min one_pos (mul_pos hj.1 hY)).trans_le hG.1
    have hL := log_le_log hj.1 hjr.le
    have hβ := hC _ (div_pos hj.1 hj.2.1)
    have hgp' : gap (r j) (a j) (s j+d k) ≤ 1+R'*(S'+d k) :=
      hG.2.trans (add_le_add le_rfl (mul_le_mul hjr.le (add_le_add hjs.le le_rfl)
        hY.le hR'.le))
    by_cases he : k = i
    · subst k
      rw [hi,add_zero,if_pos rfl]
      have hG' : 0 ≤ (q-1)*log (1+R'*(S'+d i)) :=
        mul_nonneg (sub_nonneg.mpr hq.le) (log_nonneg
          (le_add_of_nonneg_right (mul_nonneg hR'.le (add_nonneg hS'.le (hd i)))))
      dsimp [B,R'] at *
      linarith only [hL,hβ,hG',(mul_pos hj.1 hj.2.2).le]
    · rw [if_neg he,add_zero]
      have h := mul_le_mul_of_nonneg_left (log_le_log hgp hgp') (sub_nonneg.mpr hq.le)
      dsimp [B,R'] at *
      linarith only [hL,hβ,h,(mul_pos hj.1 hY).le]
  calc
    _ ≤ ∑ k, (B k + if k = i then (q-1)*log (gap (r j) (a j) (s j)) else 0) :=
      Finset.sum_le_sum (fun k _ ↦ hU k)
    _ = _ := by simp [Finset.sum_add_distrib, add_comm]

private def freeDomain : Set (ℝ × ℝ × ℝ) := Ioi 0 ×ˢ (Ioi 0 ×ˢ Ioi 0)

private noncomputable def freeObjective (d : Fin n → ℝ) (q : ℝ) (v : ℝ × ℝ × ℝ) : ℝ :=
  endpointObjective d (v.1/v.2.1) q v.2.1 v.2.2

private theorem freeObjective_trace {ι : Type*} {l : Filter ι} {d : Fin n → ℝ}
    (hd : ∀ i, 0 ≤ d i) {q : ℝ} (hq : 0 < q)
    {v : ι → ℝ × ℝ × ℝ} {z : ℝ × ℝ × ℝ} (hz : z ∈ freeDomain)
    (hdom : ∀ᶠ j in l, v j ∈ freeDomain) (ht : Tendsto v l (𝓝 z)) :
    Tendsto (fun j ↦ freeObjective d q (v j)) l (𝓝 (freeObjective d q z)) := by
  let r := fun j ↦ (v j).1
  let a := fun j ↦ (v j).2.1
  let s := fun j ↦ (v j).2.2
  have hr : Tendsto r l (𝓝 z.1) := (continuous_fst.tendsto z).comp ht
  have ha : Tendsto a l (𝓝 z.2.1) := ((continuous_fst.comp continuous_snd).tendsto z).comp ht
  have hs : Tendsto s l (𝓝 z.2.2) := ((continuous_snd.comp continuous_snd).tendsto z).comp ht
  have hp : Tendsto (fun j ↦ r j/a j) l (𝓝 (z.1/z.2.1)) := hr.div ha (ne_of_gt hz.2.1)
  have hb := (correction_continuous hq _ (div_pos hz.1 hz.2.1)).tendsto.comp
    (tendsto_nhdsWithin_iff.mpr ⟨hp,hdom.mono fun j hj ↦ div_pos hj.1 hj.2.1⟩)
  have hterm (i : Fin n) : Tendsto (fun j ↦ log (r j)-r j*(s j+d i) +
      correction q (r j/a j)+(q-1)*log (gap (r j) (a j) (s j+d i))) l
      (𝓝 (log z.1-z.1*(z.2.2+d i) + correction q (z.1/z.2.1) +
        (q-1)*log (gap z.1 z.2.1 (z.2.2+d i)))) := by
    have hY := hs.add_const (d i)
    have hYp := add_pos_of_pos_of_nonneg hz.2.2 (hd i)
    have hgap : Tendsto (fun j ↦ gap (r j) (a j) (s j+d i)) l
        (𝓝 (gap z.1 z.2.1 (z.2.2+d i))) := by
      simpa only [gap] using (hp.const_add 1).mul (((ha.mul hY).neg.rexp).const_sub 1)
    have hgp := (lt_min one_pos (mul_pos hz.1 hYp)).trans_le (gap_bounds hz.1 hz.2.1 hYp).1
    exact (((hr.log (ne_of_gt hz.1)).sub (hr.mul hY)).add hb).add ((hgap.log hgp.ne').const_mul _)
  rw [freeObjective, endpoint_shift d (z.1/z.2.1) q z.2.1 z.2.2,
    chart (fun i ↦ add_pos_of_pos_of_nonneg hz.2.2 (hd i)) hq hz.1 hz.2.1]
  apply (tendsto_finsetSum Finset.univ fun i _ ↦ hterm i).congr'
  filter_upwards [hdom] with j hj
  exact ((endpoint_shift d (r j/a j) q (a j) (s j)).trans
    (chart (fun i ↦ add_pos_of_pos_of_nonneg hj.2.2 (hd i)) hq hj.1 hj.2.1)).symm

private noncomputable def powerTrace (d : Fin n → ℝ) (q R S u : ℝ) : ℝ :=
  ∑ i, (log R-R*(S+d i)+(q-1)*log (1-(if d i = 0 then u else 0)))

private theorem regular_free_subsequence (hn : 0 < n) {d : Fin n → ℝ} (hd : ∀ i, 0 ≤ d i)
    (hzero : ∃ i, d i = 0) (hpos : ∃ i, 0 < d i) {q : ℝ} (hq : 1 < q)
    (L : ℝ) (v : ℕ → ℝ × ℝ × ℝ) (hv : ∀ j, v j ∈ freeDomain)
    (hL : ∀ j, L ≤ freeObjective d q (v j)) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ z ∈ freeDomain, Tendsto (v ∘ φ) atTop (𝓝 z)) ∨
        (∃ R > 0, ∃ S > 0,
          Tendsto (fun j ↦ (v (φ j)).1) atTop (𝓝 R) ∧
          Tendsto (fun j ↦ (v (φ j)).2.1) atTop (𝓝 0) ∧
          Tendsto (fun j ↦ (v (φ j)).2.2) atTop (𝓝 S) ∧
          Tendsto (fun j ↦ freeObjective d q (v (φ j))) atTop (𝓝 (shiftedGamma d q (R,S)))) ∨
        (∃ R > 0, ∃ S ≥ 0, ∃ u ∈ Ico (0 : ℝ) 1,
          Tendsto (fun j ↦ (v (φ j)).1) atTop (𝓝 R) ∧
          Tendsto (fun j ↦ (v (φ j)).2.1) atTop atTop ∧
          Tendsto (fun j ↦ (v (φ j)).2.2) atTop (𝓝 S) ∧
          Tendsto (fun j ↦ exp (-((v (φ j)).2.1*(v (φ j)).2.2))) atTop (𝓝 u) ∧
          Tendsto (fun j ↦ freeObjective d q (v (φ j))) atTop (𝓝 (powerTrace d q R S u)))) := by
  have hq' := zero_lt_one.trans hq
  obtain ⟨δ,M,S,hδ,hbox⟩ := held_shape2_rate_slack_box hn hd hpos hq L
  let w : ℕ → ℝ × EReal × ℝ × ℝ := fun j ↦
    ((v j).1,(v j).2.1,(v j).2.2,exp (-((v j).2.1*(v j).2.2)))
  have hK : IsCompact (Icc δ M ×ˢ ((univ : Set EReal) ×ˢ (Icc 0 S ×ˢ Icc (0 : ℝ) 1))) :=
    isCompact_Icc.prod (isCompact_univ.prod (isCompact_Icc.prod isCompact_Icc))
  have hmem (j : ℕ) : w j ∈ Icc δ M ×ˢ ((univ : Set EReal) ×ˢ (Icc 0 S ×ˢ Icc (0 : ℝ) 1)) := by
    have hp := div_pos (hv j).1 (hv j).2.1
    obtain ⟨hb₁,hb₂⟩ := hbox _ _ _ hp (hv j).2.1 (hv j).2.2 (hL j)
    rw [div_mul_cancel₀ _ (ne_of_gt (hv j).2.1)] at hb₁
    exact ⟨hb₁,mem_univ _,⟨(hv j).2.2.le,hb₂⟩,(exp_pos _).le,
      (exp_lt_one_iff.mpr (neg_neg_of_pos (mul_pos (hv j).2.1 (hv j).2.2))).le⟩
  obtain ⟨z,hz,φ,hφ,ht⟩ := hK.tendsto_subseq hmem
  let r := fun j ↦ (v (φ j)).1
  let a := fun j ↦ (v (φ j)).2.1
  let s := fun j ↦ (v (φ j)).2.2
  let u := fun j ↦ exp (-(a j*s j))
  have hR : 0 < z.1 := hδ.trans_le hz.1.1
  have hS : 0 ≤ z.2.2.1 := hz.2.2.1.1
  have hr : Tendsto r atTop (𝓝 z.1) := (continuous_fst.tendsto z).comp ht
  have hs : Tendsto s atTop (𝓝 z.2.2.1) :=
    ((continuous_fst.comp (continuous_snd.comp continuous_snd)).tendsto z).comp ht
  have hu : Tendsto u atTop (𝓝 z.2.2.2) :=
    ((continuous_snd.comp (continuous_snd.comp continuous_snd)).tendsto z).comp ht
  have ha : Tendsto (fun j ↦ (a j : EReal)) atTop (𝓝 z.2.1) :=
    ((continuous_fst.comp continuous_snd).tendsto z).comp ht
  have hdom : ∀ᶠ j in atTop, 0 < r j ∧ 0 < a j ∧ 0 < s j := .of_forall fun j ↦ hv (φ j)
  have hbad (H : Tendsto (fun j ↦ gap (r j) (a j) (s j)) atTop (𝓝 0)) : False := by
    have h := gapzero_loss hd hzero hq hR hS hr hs hdom H
    obtain ⟨j,hj⟩ := (h.eventually_lt_atBot L).exists
    exact hj.not_ge (hL (φ j))
  refine ⟨φ,hφ,?_⟩
  generalize z.2.1 = A at ha
  cases A using EReal.rec with
  | bot =>
    obtain ⟨j,hj,hb⟩ := (hdom.and
      ((EReal.tendsto_coe_nhds_bot_iff.mp ha).eventually_le_atBot 0)).exists
    exact (hj.2.1.not_ge hb).elim
  | top =>
    have ha' := EReal.tendsto_coe_nhds_top_iff.mp ha
    have hpu : Tendsto (fun j ↦ r j/a j) atTop (𝓝 0) := by
      simpa [div_eq_mul_inv] using hr.mul (tendsto_inv_atTop_zero.comp ha')
    have hU : z.2.2.2 < 1 := by
      by_contra! H
      have hu' : z.2.2.2 = 1 := le_antisymm hz.2.2.2.2 H
      exact hbad (by simpa [gap,hu'] using (hpu.const_add 1).mul (hu.const_sub 1))
    let ell := fun i ↦ if d i = 0 then z.2.2.2 else 0
    have hell (i : Fin n) : 0 ≤ ell i ∧ ell i < 1 := by
      unfold ell
      split_ifs
      · exact ⟨hz.2.2.2.1,hU⟩
      · exact ⟨le_rfl,zero_lt_one⟩
    have hE (i : Fin n) : Tendsto (fun j ↦ exp (-(a j*(s j+d i)))) atTop (𝓝 (ell i)) := by
      by_cases he : d i = 0
      · simpa [ell,he] using hu
      · have hdi : 0 < d i := (hd i).lt_of_ne (Ne.symm he)
        have H := hu.mul (tendsto_exp_neg_atTop_nhds_zero.comp (ha'.atTop_mul_const hdi))
        simp only [mul_zero] at H
        rw [show ell i = 0 by simp [ell,he]]
        exact H.congr fun j ↦ by
          simp only [Function.comp_apply,u]
          rw [← exp_add]
          congr 1
          ring
    exact .inr (.inr ⟨_,hR,_,hS,_,⟨hz.2.2.2.1,hU⟩,hr,ha',hs,hu,
      variable_power_trace hd hq' hR hell hr ha' hs hdom hE⟩)
  | coe A =>
    have ha' := EReal.tendsto_coe.mp ha
    rcases (ge_of_tendsto ha' (hdom.mono fun _ h ↦ h.2.1.le)).lt_or_eq with ha₀ | ha₀
    · rcases hS.lt_or_eq with hs₀ | hs₀
      · exact .inl ⟨(z.1,A,z.2.2.1),⟨hR,ha₀,hs₀⟩,hr.prodMk_nhds (ha'.prodMk_nhds hs)⟩
      · have H := ((hr.div ha' ha₀.ne').const_add 1).mul (((ha'.mul hs).neg.rexp).const_sub 1)
        exact (hbad (by simpa [gap,← hs₀] using H)).elim
    · subst A
      rcases hS.lt_or_eq with hs₀ | hs₀
      · exact .inr (.inl ⟨_,hR,_,hs₀,hr,ha',hs,variable_gamma_trace hd hq' hR hs₀ hr ha' hs hdom⟩)
      · have H := (ha'.add hr).mul (GB3GammaRatio.normalized_exp_gap ha' hs
          (hdom.mono fun _ h ↦ ⟨h.2.1,h.2.2⟩))
        simp only [← hs₀,mul_zero] at H
        apply (hbad _).elim
        apply H.congr'
        filter_upwards [hdom] with j hj
        unfold gap
        field_simp [hj.2.1.ne'] <;> ring

private theorem free_power_opt (hn : 0 < n) {d : Fin n → ℝ} (hd : ∀ i, 0 ≤ d i)
    (hpos : ∃ i, 0 < d i) :
    let R := (n : ℝ)/∑ i, d i
    0 < R ∧ ∀ r > 0, powerFace d r ≤ powerFace d R ∧
      (powerFace d r = powerFace d R ↔ r = R) := by
  intro R
  let n' := (n : ℝ)
  let D := ∑ i, d i
  have hn' : 0 < n' := Nat.cast_pos.mpr hn
  have hD : 0 < D := Finset.sum_pos' (fun i _ ↦ hd i)
    (hpos.imp fun i hi ↦ ⟨Finset.mem_univ _,hi⟩)
  have hR : 0 < R := div_pos hn' hD
  have hRD : R*D = n' := div_mul_cancel₀ _ hD.ne'
  have hf (r : ℝ) : powerFace d r = n'*log r-r*D := by
    simp [powerFace,n',D,Finset.sum_sub_distrib,← Finset.mul_sum,nsmul_eq_mul]
  refine ⟨hR,fun r hr ↦ ?_⟩
  rw [hf,hf]
  have H : n'*(r/R-1) = r*D-R*D := by rw [← hRD]; field_simp <;> ring
  have h := log_le_sub_one_of_pos (div_pos hr hR)
  rw [log_div hr.ne' hR.ne'] at h
  refine ⟨by linarith only [mul_le_mul_of_nonneg_left h hn'.le,H],?_⟩
  constructor
  · intro he
    by_contra h
    have hne : r/R ≠ 1 := fun hn ↦ h (by simpa using (div_eq_iff hR.ne').mp hn)
    have hh := log_lt_sub_one_of_pos (div_pos hr hR) hne
    rw [log_div hr.ne' hR.ne'] at hh
    linarith only [mul_lt_mul_of_pos_left hh hn',H,he]
  · rintro rfl
    rfl

private theorem power_trace_max (hn : 0 < n) {d : Fin n → ℝ} (hd : ∀ i, 0 ≤ d i)
    (hzero : ∃ i, d i = 0) (hpos : ∃ i, 0 < d i)
    {q r s u : ℝ} (hq : 1 < q) (hr : 0 < r) (hs : 0 ≤ s) (hu : u ∈ Ico (0 : ℝ) 1) :
    let R := (n : ℝ)/∑ i, d i
    powerTrace d q r s u ≤ powerFace d R ∧
      (powerTrace d q r s u = powerFace d R ↔ r = R ∧ s = 0 ∧ u = 0) := by
  intro R
  have h := (free_power_opt hn hd hpos).2 r hr
  let K := ∑ i, (log (1 - (if d i = 0 then u else 0)))
  have hK : K ≤ 0 := by
    apply Finset.sum_nonpos
    intro i _
    split_ifs
    · exact log_nonpos (sub_nonneg.mpr hu.2.le) (by linarith [hu.1])
    · simp
  have hK' : 0 < u → K < 0 := by
    intro hu'
    obtain ⟨i,hi⟩ := hzero
    apply Finset.sum_neg'
    · intro j _
      split_ifs
      · exact log_nonpos (sub_nonneg.mpr hu.2.le) (by linarith [hu.1])
      · simp
    · refine ⟨i,Finset.mem_univ _,?_⟩
      have hlt : 1-u < 1 := by linarith
      simpa [hi] using (log_neg (sub_pos.mpr hu.2) hlt)
  have he : powerTrace d q r s u = powerFace d r - (n : ℝ)*r*s+(q-1)*K := by
    unfold powerTrace powerFace
    simp only [Finset.sum_add_distrib,Finset.sum_sub_distrib,← Finset.mul_sum,
      Finset.sum_const,Finset.card_univ,Fintype.card_fin,nsmul_eq_mul,K,mul_add]
    ring
  have hN := (Nat.cast_pos.mpr hn : 0 < (n : ℝ))
  have hS := mul_nonneg (mul_pos hN hr).le hs
  have H := mul_nonpos_of_nonneg_of_nonpos (sub_nonneg.mpr hq.le) hK
  refine ⟨by linarith only [he,h.1,hS,H],?_⟩
  constructor
  · intro hEq
    have heR := h.2.mp (by linarith only [he,h.1,hS,H,hEq])
    have hS' : (n : ℝ)*r*s = 0 := by linarith only [he,h.1,hS,H,hEq]
    have hu' : u = 0 := by
      by_contra hn
      have hpen := mul_neg_of_pos_of_neg (sub_pos.mpr hq) (hK' (hu.1.lt_of_ne (Ne.symm hn)))
      linarith only [he,h.1,hS,hpen,hEq]
    exact ⟨heR,(mul_eq_zero.mp hS').resolve_left (mul_pos hN hr).ne',hu'⟩
  · rintro ⟨rfl,rfl,rfl⟩
    simp [he,K]

private theorem free_gamma_reachable {d : Fin n → ℝ} (hd : ∀ i, 0 ≤ d i)
    {q : ℝ} (hq : 1 < q) {g : ℝ × ℝ} (hg : g ∈ Ioi 0 ×ˢ Ioi 0) :
    Tendsto (fun a : ℝ ↦ freeObjective d q (g.1,a,g.2)) (𝓝[>] 0) (𝓝 (shiftedGamma d q g)) :=
  variable_gamma_trace hd (zero_lt_one.trans hq) hg.1 hg.2 tendsto_const_nhds nhdsWithin_le_nhds
    tendsto_const_nhds
    ((show ∀ᶠ a : ℝ in 𝓝[>] 0, 0 < a from self_mem_nhdsWithin).mono fun _ ha ↦ ⟨hg.1,ha,hg.2⟩)

private theorem free_power_reachable (hn : 0 < n) {d : Fin n → ℝ} (hd : ∀ i, 0 ≤ d i)
    (hpos : ∃ i, 0 < d i) {q : ℝ} (hq : 1 < q) :
    let R := (n : ℝ)/∑ i, d i
    Tendsto (fun a : ℝ ↦ freeObjective d q (R,a,log a/a)) atTop (𝓝 (powerFace d R)) := by
  intro R
  have hr : 0 < R := (free_power_opt hn hd hpos).1
  have hs : Tendsto (fun a ↦ log a/a) atTop (𝓝 0) := by
    simpa using tendsto_pow_log_div_mul_add_atTop 1 0 1 one_ne_zero
  have hdom : ∀ᶠ a : ℝ in atTop, 0 < R ∧ 0 < a ∧ 0 < log a/a :=
    (eventually_gt_atTop (1 : ℝ)).mono fun _ ha ↦
      ⟨hr,one_pos.trans ha,div_pos (log_pos ha) (one_pos.trans ha)⟩
  have hp : Tendsto (fun a : ℝ ↦ a*(log a/a)) atTop atTop := by
    apply tendsto_log_atTop.congr'
    filter_upwards [eventually_gt_atTop (0 : ℝ)] with a ha
    field_simp
  exact (held_shape2_regular_face_limits hd hq hr hdom tendsto_const_nhds).2.2.2
    tendsto_id hs hp

private theorem free_regular_exhausts (hn : 0 < n) {d : Fin n → ℝ} (hd : ∀ i, 0 ≤ d i)
    (hzero : ∃ i, d i = 0) (hpos : ∃ i, 0 < d i) {q : ℝ} (hq : 1 < q)
    {g : ℝ × ℝ} (hgm : IsMaxOn (shiftedGamma d q) (Ioi 0 ×ˢ Ioi 0) g) :
    SS3Sequence.Exhausts freeDomain (freeObjective d q)
      (fun B ↦ B = shiftedGamma d q g ∨ B = powerFace d ((n : ℝ)/∑ i, d i)) := by
  intro v hv
  let G := shiftedGamma d q g
  let W := powerFace d ((n : ℝ)/∑ i, d i)
  by_cases h : ∃ᶠ j in atTop, G ≤ freeObjective d q (v j)
  · obtain ⟨φ,hφ,hval⟩ := extraction_of_frequently_atTop h
    obtain ⟨ψ,hψ,hcases⟩ := regular_free_subsequence hn hd hzero hpos hq G (v ∘ φ)
      (fun j ↦ hv (φ j)) hval
    refine ⟨φ ∘ ψ,hφ.comp hψ,?_⟩
    rcases hcases with hz | hg | hw
    · exact .inl hz
    · obtain ⟨r,hr,s,hs,_,_,_,ht⟩ := hg
      exact .inr ⟨G,.inl rfl,fun A hA ↦ ht.eventually
        (Iio_mem_nhds ((hgm (show (r,s) ∈ Ioi 0 ×ˢ Ioi 0 from ⟨hr,hs⟩)).trans_lt hA))⟩
    · obtain ⟨r,hr,s,hs,u,hu,_,_,_,_,ht⟩ := hw
      exact .inr ⟨W,.inr rfl,fun A hA ↦ ht.eventually
        (Iio_mem_nhds ((power_trace_max hn hd hzero hpos hq hr hs hu).1.trans_lt hA))⟩
  · exact ⟨id,strictMono_id,.inr ⟨G,.inl rfl,fun A hA ↦
      (not_frequently.mp h).mono fun _ hj ↦ (lt_of_not_ge hj).trans hA⟩⟩

private theorem free_regular_comparison (hn : 0 < n) {d : Fin n → ℝ} (hd : ∀ i, 0 ≤ d i)
    (hzero : ∃ i, d i = 0) (hpos : ∃ i, 0 < d i) {q : ℝ} (hq : 1 < q)
    {g : ℝ × ℝ} (hg : g ∈ Ioi 0 ×ˢ Ioi 0)
    (hgm : IsMaxOn (shiftedGamma d q) (Ioi 0 ×ˢ Ioi 0) g) :
    let R := (n : ℝ)/∑ i, d i
    ((∃ v ∈ freeDomain, IsMaxOn (freeObjective d q) freeDomain v) ↔
      ∃ v ∈ freeDomain, fderiv ℝ (freeObjective d q) v = 0 ∧
        max (shiftedGamma d q g) (powerFace d R) ≤ freeObjective d q v) := by
  intro R
  let F := freeObjective d q
  have hC : ContinuousOn F freeDomain := by
    intro v hv
    exact freeObjective_trace hd (zero_lt_one.trans hq) hv self_mem_nhdsWithin nhdsWithin_le_nhds
  have hY := free_gamma_reachable hd hq hg
  have hW := free_power_reachable hn hd hpos hq
  have hR : 0 < R := (free_power_opt hn hd hpos).1
  constructor
  · rintro ⟨v,hv,hm⟩
    have hder := (hm.isLocalMax ((isOpen_Ioi.prod (isOpen_Ioi.prod isOpen_Ioi)).mem_nhds hv)).fderiv_eq_zero
    refine ⟨v,hv,hder,max_le ?_ ?_⟩
    · exact le_of_tendsto hY ((show ∀ᶠ a : ℝ in 𝓝[>] 0, 0 < a from self_mem_nhdsWithin).mono fun a ha ↦
        hm (show (g.1,a,g.2) ∈ freeDomain from ⟨hg.1,ha,hg.2⟩))
    · exact le_of_tendsto hW ((eventually_gt_atTop (1 : ℝ)).mono fun a ha ↦
        hm (show (R,a,log a/a) ∈ freeDomain from
          ⟨hR,one_pos.trans ha,div_pos (log_pos ha) (one_pos.trans ha)⟩))
  · rintro ⟨v,hv,_,hval⟩
    apply SS3Sequence.max_of_witness hC (free_regular_exhausts hn hd hzero hpos hq hgm) hv
    rintro _ (rfl | rfl)
    · exact (le_max_left _ _).trans hval
    · exact (le_max_right _ _).trans hval

private theorem rate_chart_max_iff {d : Fin n → ℝ} {q : ℝ} (hq : 1 < q) :
    let U := Ioi (0 : ℝ) ×ˢ (Ioi (0 : ℝ) ×ˢ (if q = 1 then Ici 0 else Ioi 0))
    let F := fun v : ℝ × ℝ × ℝ ↦ endpointObjective d v.1 q v.2.1 v.2.2
    (∃ v ∈ U, IsMaxOn F U v) ↔
      ∃ v ∈ freeDomain, IsMaxOn (freeObjective d q) freeDomain v := by
  dsimp only
  rw [if_neg (ne_of_gt hq)]
  let U := freeDomain
  let F := fun v : ℝ × ℝ × ℝ ↦ endpointObjective d v.1 q v.2.1 v.2.2
  change (∃ v ∈ U, IsMaxOn F U v) ↔
    ∃ v ∈ U, IsMaxOn (freeObjective d q) U v
  let toRate (v : ℝ × ℝ × ℝ) := (v.1*v.2.1,v.2.1,v.2.2)
  let toShape (v : ℝ × ℝ × ℝ) := (v.1/v.2.1,v.2.1,v.2.2)
  have h₁ (v : ℝ × ℝ × ℝ) (hv : v ∈ U) : toRate v ∈ U :=
    ⟨mul_pos hv.1 hv.2.1,hv.2⟩
  have h₂ (v : ℝ × ℝ × ℝ) (hv : v ∈ U) : toShape v ∈ U :=
    ⟨div_pos hv.1 hv.2.1,hv.2⟩
  have h₃ (v : ℝ × ℝ × ℝ) (hv : v ∈ U) : freeObjective d q (toRate v) = F v := by
    dsimp [toRate,freeObjective,F]
    rw [mul_div_cancel_right₀ _ (ne_of_gt hv.2.1)]
  have h₄ (v : ℝ × ℝ × ℝ) : F (toShape v) = freeObjective d q v := rfl
  constructor
  · rintro ⟨v,hv,hm⟩
    refine ⟨toRate v,h₁ v hv,fun w hw ↦ ?_⟩
    change freeObjective d q w ≤ freeObjective d q (toRate v)
    rw [h₃ v hv,← h₄]
    exact hm (h₂ w hw)
  · rintro ⟨v,hv,hm⟩
    refine ⟨toShape v,h₂ v hv,fun w hw ↦ ?_⟩
    change F w ≤ F (toShape v)
    rw [h₄,← h₃ w hw]
    exact hm (h₁ w hw)

set_option maxHeartbeats 450000 in
-- The single criterion includes the three upper-shape regimes.
/-- At held upper shape below one the endpoint spike prevents a
finite fit. At unit shape only nonconstant data attain. Above one a
nonconstant sample attains exactly when a stationary value reaches
both optimized faces. -/
theorem held_shape2_criterion (hn : 0 < n) {d : Fin n → ℝ}
    (hd : ∀ i, 0 ≤ d i) (hzero : ∃ i, d i = 0) {q : ℝ} (hq : 0 < q) :
    let D := Ioi (0 : ℝ) ×ˢ (Ioi (0 : ℝ) ×ˢ (if q = 1 then Ici 0 else Ioi 0))
    let F := fun v : ℝ × ℝ × ℝ ↦ endpointObjective d v.1 q v.2.1 v.2.2
    let U := Ioi (0 : ℝ) ×ˢ (Ioi (0 : ℝ) ×ˢ Ioi 0)
    let L := fun v : ℝ × ℝ × ℝ ↦ endpointObjective d (v.1/v.2.1) q v.2.1 v.2.2
    let J := Ioi (0 : ℝ) ×ˢ Ioi 0
    let G := fun z : ℝ × ℝ ↦ ∑ i, (log z.1-z.1*(z.2+d i)-log (Gamma q) +
      (q-1)*log (z.1*(z.2+d i)))
    let R := (n : ℝ)/∑ i, d i
    let W := ∑ i, (log R-R*d i)
    ((∃ v ∈ D, IsMaxOn F D v) ↔ (∃ i, 0 < d i) ∧
      (q = 1 ∨ (1 < q ∧ ∃ z ∈ J, IsMaxOn G J z ∧
        ∃ v ∈ U, fderiv ℝ L v = 0 ∧ max (G z) W ≤ L v))) ∧
    (q = 1 → (∃ i, 0 < d i) →
      ∀ v ∈ D, IsMaxOn F D v ↔ v.2.2 = 0 ∧ v.1*v.2.1 = R) := by
  intro D F U L J G R W
  obtain ⟨_,hsub,hunit,hconst⟩ := GB3EndpointBound.held_shape2_singular_unit_constant hn hd hzero hq
  have hno (hu : ¬ BddAbove (F '' D)) : ¬ ∃ v ∈ D, IsMaxOn F D v := by
    rintro ⟨v,_,hm⟩
    exact hu ⟨F v,by rintro _ ⟨w,hw,rfl⟩; exact hm hw⟩
  refine ⟨⟨?_,?_⟩,fun h hp ↦ (hunit h hp).2.1⟩
  · intro hm
    have hreg : 1 ≤ q := le_of_not_gt fun h ↦ hno (hsub h).1 hm
    have hpos : ∃ i, 0 < d i := by
      by_contra! hc
      exact hno (hconst (fun i ↦ le_antisymm (hc i) (hd i)) hreg).1 hm
    refine ⟨hpos,?_⟩
    rcases hreg.lt_or_eq with h | h
    · obtain ⟨z,hz,hzm⟩ := shifted_gamma_fitted hn hd hzero hpos h
      exact .inr ⟨h,z,hz,hzm,(free_regular_comparison hn hd hzero hpos h hz hzm).mp
        ((rate_chart_max_iff h).mp hm)⟩
    · exact .inl h.symm
  · rintro ⟨hpos,h | ⟨h,z,hz,hm,v,hv,hd',hV⟩⟩
    · exact (hunit h hpos).1
    · exact (rate_chart_max_iff h).mpr ((free_regular_comparison hn hd hzero hpos h hz hm).mpr
        ⟨v,hv,hd',hV⟩)

private theorem regular_maximizing_limits (hn : 0 < n) {d : Fin n → ℝ} (hd : ∀ i, 0 ≤ d i)
    (hzero : ∃ i, d i = 0) (hpos : ∃ i, 0 < d i) {q : ℝ} (hq : 1 < q) :
    let R := (n : ℝ)/∑ i, d i
    ∃ B, IsLUB (freeObjective d q '' freeDomain) B ∧
      (∃ g ∈ Ioi 0 ×ˢ Ioi 0, IsMaxOn (shiftedGamma d q) (Ioi 0 ×ˢ Ioi 0) g ∧
        Tendsto (fun a : ℝ ↦ freeObjective d q (g.1,a,g.2)) (𝓝[>] 0) (𝓝 (shiftedGamma d q g))) ∧
      Tendsto (fun a : ℝ ↦ freeObjective d q (R,a,log a/a)) atTop (𝓝 (powerFace d R)) ∧
      ∀ v : ℕ → ℝ × ℝ × ℝ, (∀ j, v j ∈ freeDomain) →
        Tendsto (fun j ↦ freeObjective d q (v j)) atTop (𝓝 B) →
        ∃ φ : ℕ → ℕ, StrictMono φ ∧
          ((∃ z ∈ freeDomain, IsMaxOn (freeObjective d q) freeDomain z ∧
            Tendsto (v ∘ φ) atTop (𝓝 z)) ∨
          (∃ g ∈ Ioi 0 ×ˢ Ioi 0, IsMaxOn (shiftedGamma d q) (Ioi 0 ×ˢ Ioi 0) g ∧
            B = shiftedGamma d q g ∧
            Tendsto (fun j ↦ ((v (φ j)).1,(v (φ j)).2.2)) atTop (𝓝 g) ∧
            Tendsto (fun j ↦ (v (φ j)).2.1) atTop (𝓝 0)) ∨
          (B = powerFace d R ∧
            Tendsto (fun j ↦ (v (φ j)).1) atTop (𝓝 R) ∧
            Tendsto (fun j ↦ (v (φ j)).2.2) atTop (𝓝 0) ∧
            Tendsto (fun j ↦ (v (φ j)).2.1) atTop atTop ∧
            Tendsto (fun j ↦ (v (φ j)).2.1*(v (φ j)).2.2) atTop atTop)) := by
  intro R
  obtain ⟨g,hg,hgm⟩ := shifted_gamma_fitted hn hd hzero hpos hq
  let F := freeObjective d q
  let G := shiftedGamma d q
  let W := powerFace d R
  have hC : ContinuousOn F freeDomain := by
    intro v hv
    exact freeObjective_trace hd (zero_lt_one.trans hq) hv self_mem_nhdsWithin nhdsWithin_le_nhds
  have hbdd := SS3Sequence.bddAbove hC (free_regular_exhausts hn hd hzero hpos hq hgm)
  let B := sSup (F '' freeDomain)
  have hB : IsLUB (F '' freeDomain) B :=
    isLUB_csSup ⟨F (1,1,1),mem_image_of_mem F ⟨one_pos,one_pos,one_pos⟩⟩ hbdd
  have hupper (v : ℝ × ℝ × ℝ) (hv : v ∈ freeDomain) : F v ≤ B := hB.1 (mem_image_of_mem F hv)
  have hY := free_gamma_reachable hd hq hg
  have hW := free_power_reachable hn hd hpos hq
  have hG' : G g ≤ B := le_of_tendsto hY ((show ∀ᶠ a : ℝ in 𝓝[>] 0, 0 < a from self_mem_nhdsWithin).mono
    fun a ha ↦ hupper (g.1,a,g.2) ⟨hg.1,ha,hg.2⟩)
  have hR : 0 < R := (free_power_opt hn hd hpos).1
  have hW' : W ≤ B := le_of_tendsto hW ((eventually_gt_atTop (1 : ℝ)).mono
    fun a ha ↦ hupper (R,a,log a/a) ⟨hR,one_pos.trans ha,div_pos (log_pos ha) (one_pos.trans ha)⟩)
  refine ⟨B,hB,⟨g,hg,hgm,hY⟩,hW,?_⟩
  intro v hv ht
  obtain ⟨ψ,hψ,hlim⟩ := extraction_of_frequently_atTop
    (((ht.eventually (Ioi_mem_nhds (sub_lt_self B zero_lt_one))).mono fun j hj ↦ hj.le).frequently)
  obtain ⟨φ,hφ,hcases⟩ := regular_free_subsequence hn hd hzero hpos hq
    (B-1) (v ∘ ψ) (fun j ↦ hv (ψ j)) hlim
  let ρ := ψ ∘ φ
  have hρ : StrictMono ρ := hψ.comp hφ
  have ht' := ht.comp hρ.tendsto_atTop
  refine ⟨ρ,hρ,?_⟩
  rcases hcases with hz | hG | hP
  · obtain ⟨z,hz,hz'⟩ := hz
    have h := freeObjective_trace hd (zero_lt_one.trans hq) hz (.of_forall fun j ↦ hv (ρ j)) hz'
    have he := tendsto_nhds_unique h ht'
    exact .inl ⟨z,hz,fun w hw ↦ he ▸ hupper w hw,hz'⟩
  · obtain ⟨r,hr,s,hs,hr',ha',hs',hJ⟩ := hG
    let w := (r,s)
    have hw : w ∈ Ioi 0 ×ˢ Ioi 0 := ⟨hr,hs⟩
    have hEq : B = G w := (tendsto_nhds_unique hJ ht').symm
    have hEq' : G w = G g := (le_antisymm (hgm hw) (hG'.trans_eq hEq))
    have hm : IsMaxOn G (Ioi 0 ×ˢ Ioi 0) w := fun z hz ↦ hEq' ▸ hgm hz
    exact .inr (.inl ⟨w,hw,hm,hEq,hr'.prodMk_nhds hs',ha'⟩)
  · obtain ⟨r,hr,s,hs,u,hu,hr',ha',hs',hu',hJ⟩ := hP
    have H := power_trace_max hn hd hzero hpos hq hr hs hu
    have he := (tendsto_nhds_unique hJ ht').symm
    have hEq : powerTrace d q r s u = W := le_antisymm H.1 (hW'.trans_eq he)
    obtain ⟨rfl,rfl,rfl⟩ := H.2.mp hEq
    have hp : Tendsto (fun j ↦ (v (ρ j)).2.1*(v (ρ j)).2.2) atTop atTop := by
      rw [tendsto_atTop]
      intro L
      filter_upwards [hu'.eventually (Iio_mem_nhds (exp_pos (-L)))] with j hj
      exact (neg_lt_neg_iff.mp (exp_lt_exp.mp hj)).le
    exact .inr (.inr ⟨he.trans hEq,hr',hs',ha',hp⟩)

set_option maxHeartbeats 600000 in
-- The joined theorem keeps the contact, ridge and regular faces in one statement.
/-- Failure at held upper shape consists of subunit spike paths,
constant regular collapse, the attained unit ridge, or a fitted
regular gamma or power face on nonconstant samples. -/
theorem held_shape2_failure (hn : 0 < n) {d : Fin n → ℝ}
    (hd : ∀ i, 0 ≤ d i) (hzero : ∃ i, d i = 0) {q : ℝ} (hq : 0 < q) :
    let D := Ioi (0 : ℝ) ×ˢ (Ioi (0 : ℝ) ×ˢ (if q = 1 then Ici 0 else Ioi 0))
    let F := fun v : ℝ × ℝ × ℝ ↦ endpointObjective d v.1 q v.2.1 v.2.2
    (∀ p a s, 0 < p → (GBEndpointTrace.endpointExtended d p q a s = ⊤ ↔ 0 < a ∧ s = 0 ∧ q < 1)) ∧
    (q < 1 → ¬ BddAbove (F '' D) ∧
      ∀ {l : Filter ℕ} {p a s : ℕ → ℝ}, (∀ᶠ j in l, (p j,a j,s j) ∈ D) →
        (Tendsto (fun j ↦ F (p j,a j,s j)) l atTop ↔ Tendsto s l (𝓝 0) ∧
          Tendsto (fun j ↦ GBEndpointTrace.endpointTrace d (p j) q (a j) (s j)) l atTop)) ∧
    (q = 1 → (∃ i, 0 < d i) →
      (∃ v ∈ D, IsMaxOn F D v) ∧
      (∀ v ∈ D, IsMaxOn F D v ↔ v.2.2 = 0 ∧
        v.1*v.2.1 = (n : ℝ)/∑ i, d i) ∧
      (∀ a > 0, IsMaxOn F D (((n : ℝ)/∑ i, d i)/a,a,0)) ∧
      let r := (n : ℝ)/∑ i, d i
      Tendsto (fun a : ℝ ↦ F (r/a,a,0)) (𝓝[>] 0) (𝓝 (F (r,1,0))) ∧
      Tendsto (fun a : ℝ ↦ F (r/a,a,0)) atTop (𝓝 (F (r,1,0)))) ∧
    ((∀ i, d i = 0) → 1 ≤ q →
      ¬ BddAbove (F '' D) ∧ ∀ {l : Filter ℕ} {p a s : ℕ → ℝ},
        (∀ᶠ j in l, (p j,a j,s j) ∈ D) →
        let rate := fun j ↦ log (a j) - Beta.logBeta (p j,q) - p j*a j*s j +
          (q-1)*log (1-exp (-(a j*s j)))
        (Tendsto (fun j ↦ F (p j,a j,s j)) l atTop ↔ Tendsto rate l atTop) ∧
        (Tendsto rate l atTop → ∀ ε > 0, Tendsto (fun j ↦
          ∫ y in (if q = 1 then Ici 0 else Ioi 0) ∩ {y | ε ≤ |y-s j|},
            exp (log (a j) - Beta.logBeta (p j,q) - p j*a j*y +
              (q-1)*log (1-exp (-(a j*y))))) l (𝓝 0))) ∧
    (1 < q → (∃ i, 0 < d i) →
      let U := Ioi (0 : ℝ) ×ˢ (Ioi (0 : ℝ) ×ˢ Ioi 0)
      let L := fun v : ℝ × ℝ × ℝ ↦ endpointObjective d (v.1/v.2.1) q v.2.1 v.2.2
      let J := Ioi (0 : ℝ) ×ˢ Ioi 0
      let G := fun v : ℝ × ℝ ↦ ∑ i, (log v.1 - v.1*(v.2+d i) - log (Gamma q) +
        (q-1)*log (v.1*(v.2+d i)))
      let R := (n : ℝ)/∑ i, d i
      let W := ∑ i, (log R-R*d i)
      ∃ B, IsLUB (L '' U) B ∧
        (∃ g ∈ J, IsMaxOn G J g ∧
          Tendsto (fun a : ℝ ↦ L (g.1,a,g.2)) (𝓝[>] 0) (𝓝 (G g))) ∧
        Tendsto (fun a : ℝ ↦ L (R,a,log a/a)) atTop (𝓝 W) ∧
        ∀ v : ℕ → ℝ × ℝ × ℝ, (∀ j, v j ∈ U) →
          Tendsto (fun j ↦ L (v j)) atTop (𝓝 B) →
          ∃ φ : ℕ → ℕ, StrictMono φ ∧
            ((∃ z ∈ U, IsMaxOn L U z ∧ Tendsto (v ∘ φ) atTop (𝓝 z)) ∨
            (∃ g ∈ J, IsMaxOn G J g ∧ B = G g ∧
              Tendsto (fun j ↦ ((v (φ j)).1,(v (φ j)).2.2)) atTop (𝓝 g) ∧
              Tendsto (fun j ↦ (v (φ j)).2.1) atTop (𝓝 0)) ∨
            (B = W ∧ Tendsto (fun j ↦ (v (φ j)).1) atTop (𝓝 R) ∧
              Tendsto (fun j ↦ (v (φ j)).2.2) atTop (𝓝 0) ∧
              Tendsto (fun j ↦ (v (φ j)).2.1) atTop atTop ∧
              Tendsto (fun j ↦ (v (φ j)).2.1*(v (φ j)).2.2) atTop atTop))) := by
  intro D F
  obtain ⟨hc,hs,hu,hconst⟩ := GB3EndpointBound.held_shape2_singular_unit_constant hn hd hzero hq
  refine ⟨hc,hs,?_,hconst,fun h hp ↦ regular_maximizing_limits hn hd hzero hp h⟩
  intro h hp
  obtain ⟨hex,hridge,ha⟩ := hu h hp
  let r := (n : ℝ)/∑ i, d i
  have hr : 0 < r := (free_power_opt hn hd hp).1
  have hv (a : ℝ) (ha : 0 < a) : (r/a,a,0) ∈ D :=
    ⟨div_pos hr ha,ha,by simp [h]⟩
  have he (a : ℝ) (hA : 0 < a) : F (r/a,a,0) = F (r,1,0) := by
    have h₁ := ha a hA
    have h₂ := ha 1 one_pos
    simp only [div_one] at h₂
    exact le_antisymm (h₂ (hv a hA)) (h₁ (by simpa only [div_one] using hv 1 one_pos))
  refine ⟨hex,hridge,ha,?_,?_⟩
  · exact tendsto_const_nhds.congr' ((show ∀ᶠ a : ℝ in 𝓝[>] 0, 0 < a from self_mem_nhdsWithin).mono
      fun a ha ↦ (he a ha).symm)
  · exact tendsto_const_nhds.congr' ((eventually_gt_atTop (0 : ℝ)).mono fun a ha ↦ (he a ha).symm)

end UnivariateML.GB3HeldScaleShape2

end
