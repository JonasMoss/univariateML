module

public import UnivariateML.Family.LocScaleGPD
public import UnivariateML.Generic.AE7Envelope

import Mathlib.Tactic

set_option linter.style.header false

@[expose] public section

open Set Filter Real MeasureTheory ContinuousLinearMap
open scoped Topology

namespace UnivariateML.J3GPD

open GPD LocScaleGPD

variable {n : ℕ}

private theorem positive_domain {y : Fin n → ℝ} (hy : ∀ i, 0 ≤ y i)
    {ξ : ℝ} (hξ : 0 < ξ) : scaleDomain y ξ = Ioi 0 := by
  ext s
  refine ⟨fun h ↦ h.1, fun hs ↦ ⟨hs, fun i ↦ ⟨hy i, ?_⟩⟩⟩
  rw [ite_eq_right (by linarith : ξ ≠ -1)]
  exact add_pos_of_pos_of_nonneg hs (mul_nonneg hξ.le (hy i))

/-- Atlas gpd, mu+xi, failure: all-zero excesses and negative exponents diverge
at zero scale, while the zero exponent has a finite strictly unattained limit. -/
theorem held_shape_failure (hn : 0 < n) (y : Fin n → ℝ) (hy : ∀ i, 0 ≤ y i)
    (ξ : ℝ) :
    let f := fun s ↦ logLik y s ξ
    let A := collapseExponent y ξ
    let H := ∑ i, if y i = 0 then (0 : ℝ) else -(1 + 1 / ξ) * log (ξ * y i)
    ((∀ i, y i = 0) → (∀ s > 0, s ∈ scaleDomain y ξ) ∧ Tendsto f (𝓝[>] 0) atTop) ∧
    ((∃ i, 0 < y i) → 0 < ξ → A = 0 →
      Tendsto f (𝓝[>] 0) (𝓝 H) ∧ IsLUB (f '' scaleDomain y ξ) H ∧
        ∀ s ∈ scaleDomain y ξ, f s < H) ∧
    (0 < ξ → A < 0 → Tendsto f (𝓝[>] 0) atTop) := by
  dsimp only
  refine ⟨fun hz ↦ ?_, fun hp hξ hA ↦ ?_, fun hξ ↦ held_positive_shape_negative_exponent y hy hξ⟩
  · rw [show y = fun _ ↦ 0 from funext hz]
    exact constant_fixed_shape_collapse hn ξ
  · rw [positive_domain hy hξ]
    refine ⟨?_, held_positive_shape_critical_face y hy hp hξ hA⟩
    have h := held_positive_shape_collapse_trace y hy hξ
    change Tendsto (fun s ↦ logLik y s ξ - collapseExponent y ξ * log s) _ _ at h
    simpa only [hA, zero_mul, sub_zero] using h

private theorem no_max_of_divergence {D : Set ℝ} {f : ℝ → ℝ} (hD : Ioi 0 ⊆ D)
    (h : Tendsto f (𝓝[>] 0) atTop) : ¬ ∃ s ∈ D, IsMaxOn f D s := by
  rintro ⟨s, _, hs⟩
  obtain ⟨t, ht, hgt⟩ := (Filter.Eventually.and (f := 𝓝[>] (0 : ℝ)) self_mem_nhdsWithin
    (h.eventually_gt_atTop (f s))).exists
  exact hgt.not_ge (hs (hD ht))

private theorem uniform_fit (hn : 0 < n) (y : Fin n → ℝ) (hy : ∀ i, 0 ≤ y i)
    {j : Fin n} (hj : ∀ i, y i ≤ y j) (hp : 0 < y j) :
    {s ∈ scaleDomain y (-1) | IsMaxOn (fun t ↦ logLik y t (-1)) (scaleDomain y (-1)) s}
      = {y j} := by
  have hD (s : ℝ) : s ∈ scaleDomain y (-1) ↔ y j ≤ s := by
    refine ⟨fun hs ↦ ?_, fun hs ↦ ⟨hp.trans_le hs, fun i ↦ ⟨hy i, ?_⟩⟩⟩
    · simpa using (hs.2 j).2
    · simpa using (hj i).trans hs
  have hL (s : ℝ) : logLik y s (-1) = -(n : ℝ) * log s := by
    simp [logLik, logDensity, nsmul_eq_mul, neg_mul]
  have hN : 0 < (n : ℝ) := by exact_mod_cast hn
  ext s
  change (s ∈ scaleDomain y (-1) ∧ IsMaxOn (fun t ↦ logLik y t (-1))
    (scaleDomain y (-1)) s) ↔ s = y j
  constructor
  · rintro ⟨hs, hm⟩
    apply ((hD s).mp hs).antisymm'
    by_contra! h
    have he := hm ((hD (y j)).mpr le_rfl)
    change logLik y (y j) (-1) ≤ logLik y s (-1) at he
    rw [hL, hL] at he
    exact (not_le_of_gt (mul_lt_mul_of_neg_left (log_lt_log hp h) (neg_neg_of_pos hN))) he
  · rintro rfl
    refine ⟨(hD _).mpr le_rfl, fun s hs ↦ ?_⟩
    change logLik y s (-1) ≤ logLik y (y j) (-1)
    rw [hL, hL]
    exact mul_le_mul_of_nonpos_left (log_le_log hp ((hD s).mp hs)) (neg_nonpos.mpr hN.le)

private noncomputable def scaleScore (y : Fin n → ℝ) (ξ σ : ℝ) : ℝ :=
  (∑ i, (1 + ξ) * y i / (σ + ξ * y i)) - n

private theorem scale_deriv {y : Fin n → ℝ} {ξ σ : ℝ}
    (hσ : 0 < σ) (hs : ∀ i, 0 < σ + ξ * y i) :
    HasDerivAt (fun s ↦ logLik y s ξ) (scaleScore y ξ σ / σ) σ := by
  have hd (i : Fin n) : HasDerivAt (fun s ↦ logDensity s ξ (y i))
      (((1 + ξ) * y i / (σ + ξ * y i) - 1) / σ) σ := by
    have hl := (hasDerivAt_log hσ.ne').neg
    have hq := (hasDerivAt_const σ (y i)).div (hasDerivAt_id σ) hσ.ne'
    by_cases hz : ξ = 0
    · subst ξ
      convert hl.sub hq using 1
      · ext s
        simp [logDensity, logRatio]
      · simp only [id_eq, zero_mul, mul_one]
        field_simp [hσ.ne']
        ring
    · have hp : 0 < 1 + ξ * (y i / σ) := by
        convert div_pos (hs i) hσ using 1
        field_simp
      have hlog := ((hq.const_mul ξ).const_add 1).log hp.ne'
      convert hl.sub (hlog.const_mul (1 + 1 / ξ)) using 1
      · ext s
        change logDensity s ξ (y i) = -log s - (1 + 1 / ξ) * log (1 + ξ * (y i / s))
        simp only [logDensity, logRatio, ite_eq_right hz]
        field_simp
        ring
      · dsimp
        rw [show 1 + ξ * (y i / σ) = (σ + ξ * y i) / σ by field_simp]
        field_simp [(hs i).ne']
        ring
  convert HasDerivAt.sum (u := Finset.univ) (fun i _ ↦ hd i) using 1
  · ext s
    simp [logLik, Finset.sum_apply]
  · unfold scaleScore
    simp [sub_div, Finset.sum_sub_distrib, Finset.sum_div]
    exact div_eq_mul_inv _ _

private theorem winner_scale_score {y : Fin n → ℝ} {ξ s : ℝ} (hξ : -1 < ξ)
    (hs : s ∈ scaleDomain y ξ)
    (hm : IsMaxOn (fun t ↦ logLik y t ξ) (scaleDomain y ξ) s) :
    (∑ i, (1 + ξ) * y i / (s + ξ * y i)) = n := by
  have hpos (i : Fin n) : 0 < s + ξ * y i := by
    simpa only [ite_eq_right hξ.ne'] using (hs.2 i).2
  have he : scaleDomain y ξ ∈ 𝓝 s := by
    have hh : ∀ᶠ t in 𝓝 s, ∀ i, 0 < t + ξ * y i := by
      rw [eventually_all]
      intro i
      exact (continuousAt_id.add continuousAt_const).eventually (Ioi_mem_nhds (hpos i))
    filter_upwards [Ioi_mem_nhds hs.1, hh] with t ht hts
    exact ⟨ht, fun i ↦ ⟨(hs.2 i).1, by simpa only [ite_eq_right hξ.ne'] using hts i⟩⟩
  have hz := (hm.isLocalMax he).hasDerivAt_eq_zero (scale_deriv hs.1 hpos)
  exact sub_eq_zero.mp ((div_eq_zero_iff.mp hz).resolve_right hs.1.ne')

private theorem scale_score_strict {y : Fin n → ℝ} {ξ : ℝ} (hξ : -1 < ξ)
    (hp : ∃ i, 0 < y i) : StrictAntiOn (scaleScore y ξ) (scaleDomain y ξ) := by
  intro a ha b hb hab
  have hdena i : 0 < a + ξ * y i := by simpa only [ite_eq_right hξ.ne'] using (ha.2 i).2
  have hdenb i : 0 < b + ξ * y i := by simpa only [ite_eq_right hξ.ne'] using (hb.2 i).2
  unfold scaleScore
  apply sub_lt_sub_right
  apply Finset.sum_lt_sum
  · intro i _
    apply div_le_div_of_nonneg_left (mul_nonneg (by linarith) (ha.2 i).1)
      (hdena i) (by linarith)
  · obtain ⟨i, hi⟩ := hp
    exact ⟨i, Finset.mem_univ _, div_lt_div_of_pos_left (mul_pos (by linarith) hi)
      (hdena i) (by linarith)⟩

/-- Atlas gpd, mu+xi, criterion and uniqueness: compatibility, positive
maximum and the exponent test give the exact finite attainment criterion.
Whenever attained the winner is unique, with the tight scale at the uniform. -/
theorem held_shape (hn : 0 < n) (y : Fin n → ℝ) {ξ : ℝ} (hξ : -1 ≤ ξ) :
    let D := scaleDomain y ξ
    let W := {s ∈ D | IsMaxOn (fun t ↦ logLik y t ξ) D s}
    (W.Nonempty ↔ (∀ i, 0 ≤ y i) ∧ (∃ i, 0 < y i) ∧
      (ξ ≤ 0 ∨ 0 < collapseExponent y ξ)) ∧
    (∀ s t, s ∈ W → t ∈ W → s = t) ∧
    (ξ = -1 → (∀ i, 0 ≤ y i) → ∀ j, (∀ i, y i ≤ y j) → 0 < y j → W = {y j}) ∧
    (-1 < ξ → W.Nonempty → ∀ s ∈ D,
      s ∈ W ↔ (∑ i, (1 + ξ) * y i / (s + ξ * y i)) = n) := by
  dsimp only
  have necessary (s : ℝ) (hs : s ∈ scaleDomain y ξ)
      (hm : IsMaxOn (fun t ↦ logLik y t ξ) (scaleDomain y ξ) s) :
      (∀ i, 0 ≤ y i) ∧ (∃ i, 0 < y i) ∧ (ξ ≤ 0 ∨ 0 < collapseExponent y ξ) := by
    have hy : ∀ i, 0 ≤ y i := fun i ↦ (hs.2 i).1
    have hp : ∃ i, 0 < y i := by
      by_contra hp
      have hz i : y i = 0 := (le_of_not_gt fun hi ↦ hp ⟨i, hi⟩).antisymm (hy i)
      have h := (held_shape_failure hn y hy ξ).1 hz
      exact no_max_of_divergence (fun _ ht ↦ h.1 _ ht) h.2 ⟨s, hs, hm⟩
    refine ⟨hy, hp, ?_⟩
    by_contra he
    push Not at he
    have hpos : 0 < ξ := he.1
    rcases he.2.lt_or_eq with hlt | heq
    · exact no_max_of_divergence (positive_domain hy hpos).ge
        (held_positive_shape_negative_exponent y hy hpos hlt) ⟨s, hs, hm⟩
    · obtain ⟨_, hL, hlt⟩ := (held_shape_failure hn y hy ξ).2.1 hp hpos heq
      exact (not_le_of_gt (hlt s hs)) (hL.2 (by
        rintro _ ⟨t, ht, rfl⟩
        exact hm ht))
  refine ⟨?_, ?_, ?_, ?_⟩
  · constructor
    · rintro ⟨s, hs, hm⟩
      exact necessary s hs hm
    · rintro ⟨hy, hp, he⟩
      rcases hξ.eq_or_lt with rfl | hξ
      · let : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
        obtain ⟨j, _, hj⟩ := Finset.exists_max_image Finset.univ y Finset.univ_nonempty
        obtain ⟨i, hi⟩ := hp
        rw [uniform_fit hn y hy (fun k ↦ hj k (Finset.mem_univ k))
          (hi.trans_le (hj i (Finset.mem_univ i)))]
        exact ⟨_, mem_singleton _⟩
      · exact (held_nonuniform_scale_criterion hn y hy hp hξ).mpr he |>.exists
  · intro s t hs ht
    obtain ⟨hy, hp, he⟩ := necessary s hs.1 hs.2
    rcases hξ.eq_or_lt with rfl | hξ
    · let : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
      obtain ⟨j, _, hj⟩ := Finset.exists_max_image Finset.univ y Finset.univ_nonempty
      obtain ⟨i, hi⟩ := hp
      have he := uniform_fit hn y hy (fun k ↦ hj k (Finset.mem_univ k))
        (hi.trans_le (hj i (Finset.mem_univ i)))
      rw [he] at hs ht
      exact (mem_singleton_iff.mp hs).trans (mem_singleton_iff.mp ht).symm
    · obtain ⟨w, _, hw⟩ := (held_nonuniform_scale_criterion hn y hy hp hξ).mpr he
      exact (hw _ hs).trans (hw _ ht).symm
  · rintro rfl hy j hj hp
    exact uniform_fit hn y hy hj hp

  · rintro hξ ⟨t, ht⟩ s hs
    refine ⟨fun hw ↦ winner_scale_score hξ hs hw.2, fun h ↦ ?_⟩
    have ht' := winner_scale_score hξ ht.1 ht.2
    have he : scaleScore y ξ s = scaleScore y ξ t := by simp [scaleScore, h, ht']
    have hst := (scale_score_strict hξ (necessary t ht.1 ht.2).2.1).injOn hs ht.1 he
    simpa only [hst] using ht

private def interiorSupport : Set ((ℝ × ℝ) × ℝ) :=
  {z | 0 < z.1.1 ∧ -1 < z.1.2 ∧ 0 < z.2 ∧ 0 < z.1.1 + z.1.2 * z.2}

private noncomputable def density (z : (ℝ × ℝ) × ℝ) : ℝ :=
  logDensity z.1.1 z.1.2 z.2

private noncomputable def sampleScore (z : (ℝ × ℝ) × ℝ) : ℝ :=
  -(1 + z.1.2) / (z.1.1 + z.1.2 * z.2)

private theorem interior_open : IsOpen interiorSupport := by
  let P := (ℝ × ℝ) × ℝ
  have h₁ : Continuous (fun z : P ↦ z.1.1) := by fun_prop
  have h₂ : Continuous (fun z : P ↦ z.1.2) := by fun_prop
  have h₃ : Continuous (fun z : P ↦ z.1.1 + z.1.2 * z.2) := by fun_prop
  exact (isOpen_lt continuous_const h₁).inter
    ((isOpen_lt continuous_const h₂).inter
      ((isOpen_lt continuous_const continuous_snd).inter (isOpen_lt continuous_const h₃)))

private theorem ratio_one_continuous {v : ℝ} (hv : 0 < 1 + v) :
    ContinuousAt (logRatio 1) v := by
  by_cases h : v = 0
  · subst v
    have hd : HasDerivAt (fun t : ℝ ↦ log (1 + t)) 1 0 := by
      simpa using ((hasDerivAt_id (0 : ℝ)).const_add 1).log (by simp)
    apply continuousAt_iff_punctured_nhds.mpr
    rw [show logRatio 1 0 = 1 by simp [logRatio]]
    have ht : Tendsto (fun t : ℝ ↦ log (1 + t) / t) (𝓝[≠] 0) (𝓝 1) := by
      simpa [smul_eq_mul, div_eq_mul_inv, mul_comm] using hd.tendsto_slope_zero
    apply ht.congr'
    filter_upwards [self_mem_nhdsWithin] with t ht
    simp [logRatio, show t ≠ 0 from ht]
  · have hc : ContinuousAt (fun t : ℝ ↦ log (1 + t) / t) v :=
      ((continuousAt_const.add continuousAt_id).log hv.ne').div continuousAt_id h
    apply hc.congr
    filter_upwards [isOpen_compl_singleton.mem_nhds (show v ∈ {0}ᶜ from h)] with t ht
    simp [logRatio, show t ≠ 0 from ht]

private theorem density_continuous : ContinuousOn density interiorSupport := by
  intro ⟨⟨s, ξ⟩, t⟩ h
  have hs := h.1
  have ht := h.2.2.1
  have hz : 0 < 1 + ξ * (t / s) := by
    rw [show 1 + ξ * (t / s) = (s + ξ * t) / s by field_simp]
    exact div_pos h.2.2.2 hs
  have he (u v : ℝ) (hu : 0 < u) : logRatio u v = u * logRatio 1 (v * u) := by
    by_cases hv : v = 0
    · simp [hv, logRatio]
    · simp only [logRatio, hv, ite_false, mul_one, mul_ne_zero hv hu.ne']
      field_simp
  let z : (ℝ × ℝ) × ℝ := ((s, ξ), t)
  have hu : ContinuousAt (fun q : (ℝ × ℝ) × ℝ ↦ q.2 / q.1.1) z :=
    continuousAt_snd.div (continuousAt_fst.comp continuousAt_fst) hs.ne'
  have hv : ContinuousAt (fun q : (ℝ × ℝ) × ℝ ↦ q.1.2) z :=
    continuousAt_snd.comp continuousAt_fst
  have hS : ContinuousAt (fun q : (ℝ × ℝ) × ℝ ↦ q.1.1) z :=
    continuousAt_fst.comp continuousAt_fst
  have hR : ContinuousAt (fun q : (ℝ × ℝ) × ℝ ↦ logRatio 1 (q.1.2 * (q.2 / q.1.1))) z := by
    have hV : ContinuousAt (fun q : (ℝ × ℝ) × ℝ ↦ q.1.2 * (q.2 / q.1.1)) z :=
      hv.fun_mul hu
    exact (ratio_one_continuous hz).comp (x := z) hV
  have hC : ContinuousAt (fun q : (ℝ × ℝ) × ℝ ↦
      -log q.1.1 - (1 + q.1.2) * (q.2 / q.1.1 *
        logRatio 1 (q.1.2 * (q.2 / q.1.1)))) z :=
    ((hS.log hs.ne').neg.fun_sub ((continuousAt_const.fun_add hv).fun_mul (hu.fun_mul hR)))
  apply ContinuousAt.continuousWithinAt
  apply hC.congr
  filter_upwards [hu.eventually (Ioi_mem_nhds (div_pos ht hs))] with q hq
  unfold density logDensity
  rw [he _ _ hq]

private theorem score_continuous : ContinuousOn sampleScore interiorSupport := by
  intro z hz
  have h₁ : ContinuousAt (fun q : (ℝ × ℝ) × ℝ ↦ -(1 + q.1.2)) z := by fun_prop
  have h₂ : ContinuousAt (fun q : (ℝ × ℝ) × ℝ ↦ q.1.1 + q.1.2 * q.2) z := by fun_prop
  exact (h₁.div h₂ hz.2.2.2.ne').continuousWithinAt

private theorem density_score (p : ℝ × ℝ) (t : ℝ) (h : (p,t) ∈ interiorSupport) :
    HasDerivAt (fun r ↦ density (p,r)) (sampleScore (p,t)) t := by
  rcases p with ⟨s, ξ⟩
  have hs := h.1
  have hpos : 0 < 1 + ξ * (t / s) := by
    rw [show 1 + ξ * (t / s) = (s + ξ * t) / s by field_simp]
    exact div_pos h.2.2.2 hs
  have hd := (hasDerivAt_id t).div_const s
  by_cases hξ : ξ = 0
  · subst ξ
    simpa [density, sampleScore, logDensity, logRatio, neg_div] using
      (hasDerivAt_const t (-log s)).fun_sub hd
  · have hlog := ((hd.const_mul ξ).const_add 1).log hpos.ne'
    have H := (hasDerivAt_const t (-log s)).sub ((hlog.div_const ξ).const_mul (1 + ξ))
    convert H using 1
    · ext r
      simp [density, logDensity, logRatio, hξ]
    · dsimp [sampleScore]
      rw [show 1 + ξ * (t / s) = (s + ξ * t) / s by field_simp]
      field_simp [hξ, hs.ne', h.2.2.2.ne']
      ring

private theorem scores_identify {p q : ℝ × ℝ} {u v : ℝ} (huv : u ≠ v)
    (hpu : (p,u) ∈ interiorSupport) (hpv : (p,v) ∈ interiorSupport)
    (hqu : (q,u) ∈ interiorSupport) (hqv : (q,v) ∈ interiorSupport)
    (hu : sampleScore (p,u) = sampleScore (q,u))
    (hv : sampleScore (p,v) = sampleScore (q,v)) : p = q := by
  have hu' := (div_eq_div_iff hpu.2.2.2.ne' hqu.2.2.2.ne').mp hu
  have hv' := (div_eq_div_iff hpv.2.2.2.ne' hqv.2.2.2.ne').mp hv
  have h : (p.2 - q.2) * (u - v) = 0 := by
    dsimp at hu' hv'
    linear_combination hu' - hv'
  have hshape : p.2 = q.2 :=
    sub_eq_zero.mp ((mul_eq_zero.mp h).resolve_right (sub_ne_zero.mpr huv))
  have hscale : (1 + q.2) * (p.1 - q.1) = 0 := by
    dsimp at hu'
    rw [hshape] at hu'
    linear_combination hu'
  exact Prod.ext (sub_eq_zero.mp ((mul_eq_zero.mp hscale).resolve_left (by
    have := hqu.2.1
    linarith))) hshape

private theorem ae_interior_unique (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    ∀ᵐ x : Fin n → ℝ ∂volume, (∃ i j, x i ≠ x j) →
      ∀ p q, UniqueAE.Winner (AE3WeightedChart.domain interiorSupport)
        (AE3WeightedChart.likelihood density (fun _ ↦ 0) w) x p →
      UniqueAE.Winner (AE3WeightedChart.domain interiorSupport)
        (AE3WeightedChart.likelihood density (fun _ ↦ 0) w) x q → p = q := by
  apply AE3WeightedChart.ae_winning_class interior_open density_continuous score_continuous
    continuousOn_const density_score w hw id
  filter_upwards [] with x hx p q hp hq he
  obtain ⟨i, j, hij⟩ := hx
  exact scores_identify hij (hp.1 i) (hp.1 j) (hq.1 i) (hq.1 j) (he i) (he j)

private theorem ae_uniform_comparison (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (j : Fin n) :
    ∀ᵐ x : Fin n → ℝ ∂volume, 0 < x j → (∃ i, i ≠ j) → ∀ p,
      UniqueAE.Winner (AE3WeightedChart.domain interiorSupport)
        (AE3WeightedChart.likelihood density (fun _ ↦ 0) w) x p →
      AE3WeightedChart.likelihood density (fun _ ↦ 0) w p x ≠
        ∑ i, (w i : ℝ) * (-log (x j)) := by
  let C : ℝ := ∑ i, (w i : ℝ)
  let W : Set (Fin n → ℝ) := {x | 0 < x j}
  let G : (Fin n → ℝ) → ℝ := fun x ↦ C * (-log (x j))
  let B : (Fin n → ℝ) → (Fin n → ℝ) →L[ℝ] ℝ :=
    fun x ↦ (C * (-(x j)⁻¹)) • ContinuousLinearMap.proj j
  have ho : IsOpen W := isOpen_lt continuous_const (ContinuousLinearMap.proj j : (Fin n → ℝ) →L[ℝ] ℝ).continuous
  have hg (x : Fin n → ℝ) (hx : x ∈ W) : HasFDerivAt G (B x) x := by
    have hl : HasDerivAt (fun t : ℝ ↦ C * (-log t)) (C * (-(x j)⁻¹)) (x j) :=
      (hasDerivAt_log (show 0 < x j from hx).ne').neg.const_mul C
    have h := hl.comp_hasFDerivAt x
      (ContinuousLinearMap.proj j : (Fin n → ℝ) →L[ℝ] ℝ).hasFDerivAt
    exact h
  have hc : ContinuousOn G W := fun x hx ↦ (hg x hx).continuousAt.continuousWithinAt
  have hb : ContinuousOn B W := by
    have hproj := (ContinuousLinearMap.proj j : (Fin n → ℝ) →L[ℝ] ℝ).continuous
    have hconst : ContinuousOn (fun _ : Fin n → ℝ ↦
        (ContinuousLinearMap.proj j : (Fin n → ℝ) →L[ℝ] ℝ)) W := continuousOn_const
    have hm : ContinuousOn (fun x : Fin n → ℝ ↦ C * (-(x j)⁻¹)) W :=
      continuousOn_const.fun_mul ((hproj.continuousOn.inv₀ (fun x hx ↦
        (show 0 < x j from hx).ne')).neg)
    exact hm.fun_smul hconst
  have H := AE7Envelope.ae_cross_height interior_open density_continuous score_continuous
    (c := fun _ ↦ 0) continuousOn_const density_score w ho hc hb hg
  filter_upwards [H] with x hx hj ⟨i, hi⟩ p hp he
  have he' : AE3WeightedChart.likelihood density (fun _ ↦ 0) w p x = G x := by
    rw [he]
    change _ = (∑ i, (w i : ℝ)) * (-log (x j))
    rw [Finset.sum_mul]
  have heq := hx hj p hp he' i
  have hzero : B x (Pi.single i 1) = 0 := by
    simp [B, Pi.single_eq_of_ne hi.symm]
  rw [hzero] at heq
  have hwt : (0 : ℝ) < w i := by exact_mod_cast hw i
  have hsc : sampleScore (p, x i) < 0 :=
    div_neg_of_neg_of_pos (by have := (hp.1 i).2.1; linarith) (hp.1 i).2.2.2
  exact (mul_neg_of_pos_of_neg hwt hsc).ne heq

private theorem optimum_uniform_scale {x : Fin n → ℝ} (w : Fin n → ℕ) (hw : ∀ i, 0 < w i)
    {s : ℝ} {j : Fin n} (hj : ∀ i, x i ≤ x j) (hx : ∀ i, 0 < x i)
    (hs : s ∈ scaleDomain x (-1))
    (hm : ∀ t ∈ scaleDomain x (-1),
      (∑ i, (w i : ℝ) * logDensity t (-1) (x i)) ≤
        ∑ i, (w i : ℝ) * logDensity s (-1) (x i)) : s = x j := by
  have hD : x j ∈ scaleDomain x (-1) := ⟨hx j, fun i ↦ ⟨(hx i).le, by simpa using hj i⟩⟩
  have hle : x j ≤ s := by simpa using (hs.2 j).2
  apply hle.antisymm'
  by_contra! hlt
  have hlt' := log_lt_log (hx j) hlt
  have hsum : (0 : ℝ) < ∑ i, (w i : ℝ) := by
    apply Finset.sum_pos' (fun i _ ↦ Nat.cast_nonneg _)
    exact ⟨j, Finset.mem_univ _, by exact_mod_cast hw j⟩
  have he := hm _ hD
  simp only [logDensity, add_neg_cancel, zero_mul, sub_zero, ← Finset.sum_mul] at he
  exact (not_le_of_gt (mul_lt_mul_of_pos_left (neg_lt_neg hlt') hsum)) he

/-- Atlas gpd, mu, uniqueness: almost-everywhere uniqueness in the positive
fixed-count chart on at least two levels, together with the exact uniform/interior tie. -/
theorem held_threshold (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) :
    (∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) → (∃ i j, x i ≠ x j) →
      let D := {p : ℝ × ℝ | -1 ≤ p.2 ∧ p.1 ∈ scaleDomain x p.2}
      let L := fun p : ℝ × ℝ ↦ ∑ i, (w i : ℝ) * logDensity p.1 p.2 (x i)
      ∀ p q, p ∈ D → q ∈ D → IsMaxOn L D p → IsMaxOn L D q → p = q) ∧
    (∃ k ∈ Ioi (-1 : ℝ), k ≠ 0 ∧ a k ∈ Ioo (0 : ℝ) 1 ∧
      IsMaxOn a (Ioi (-1)) k ∧
      exp (-1 - k) ∈ scaleDomain (tieSample (a k)) k ∧
      (1 : ℝ) ∈ scaleDomain (tieSample (a k)) (-1) ∧
      logLik (tieSample (a k)) (exp (-1 - k)) k = 0 ∧
      logLik (tieSample (a k)) 1 (-1) = 0 ∧
      ∀ ξ ≥ -1, ∀ s ∈ scaleDomain (tieSample (a k)) ξ,
        logLik (tieSample (a k)) s ξ ≤ 0) := by
  refine ⟨?_, exact_joint_tie⟩
  filter_upwards [ae_interior_unique w hw, ae_all_iff.mpr (ae_uniform_comparison w hw)]
    with x hI hU hx hnon
  dsimp only
  intro p q hp hq hmp hmq
  obtain ⟨i, k, hik⟩ := hnon
  let : Nonempty (Fin n) := ⟨i⟩
  obtain ⟨j, _, hmax⟩ := Finset.exists_max_image Finset.univ x Finset.univ_nonempty
  have hj (i : Fin n) := hmax i (Finset.mem_univ i)
  have hne : ∃ i, i ≠ j := by
    by_contra! h
    exact hik (congrArg x ((h i).trans (h k).symm))
  let D := {p : ℝ × ℝ | -1 ≤ p.2 ∧ p.1 ∈ scaleDomain x p.2}
  let L := fun p : ℝ × ℝ ↦ ∑ i, (w i : ℝ) * logDensity p.1 p.2 (x i)
  have hchart (r : ℝ × ℝ) :
      (r, x) ∈ AE3WeightedChart.domain interiorSupport ↔
        -1 < r.2 ∧ r.1 ∈ scaleDomain x r.2 := by
    constructor
    · intro h
      refine ⟨(h i).2.1, (h i).1, fun k ↦ ⟨(hx k).le, ?_⟩⟩
      simpa only [ite_eq_right (ne_of_gt (h i).2.1)] using (h k).2.2.2
    · rintro ⟨ha, hb⟩ k
      exact ⟨hb.1, ha, hx k, by simpa only [ite_eq_right ha.ne'] using (hb.2 k).2⟩
  have hL (r : ℝ × ℝ) : AE3WeightedChart.likelihood density (fun _ ↦ 0) w r x = L r := by
    simp [AE3WeightedChart.likelihood, density, L]
  have hwin (r : ℝ × ℝ) (hr : r ∈ D) (hm : IsMaxOn L D r) (ha : -1 < r.2) :
      UniqueAE.Winner (AE3WeightedChart.domain interiorSupport)
        (AE3WeightedChart.likelihood density (fun _ ↦ 0) w) x r := by
    refine ⟨(hchart _).mpr ⟨ha, hr.2⟩, fun t ht ↦ ?_⟩
    rw [hL, hL]
    exact hm ⟨((hchart _).mp ht).1.le, ((hchart _).mp ht).2⟩
  have huni (r : ℝ × ℝ) (hr : r ∈ D) (hm : IsMaxOn L D r) (ha : r.2 = -1) :
      r = (x j, -1) := by
    have hs : r.1 ∈ scaleDomain x (-1) := ha ▸ hr.2
    apply Prod.ext _ ha
    apply optimum_uniform_scale w hw hj hx hs
    intro t ht
    have he := hm (show (t, -1) ∈ D from ⟨le_rfl, ht⟩)
    simpa [L, ha] using he
  have hmix (r : ℝ × ℝ) (hr : r ∈ D) (ha : -1 < r.2) (hm : IsMaxOn L D r)
      (he : L r = L (x j, -1)) : False := by
    apply hU j (hx j) hne r (hwin r hr hm ha)
    rw [hL, he]
    simp [L, logDensity]
  rcases hp.1.eq_or_lt with hpe | hpl <;> rcases hq.1.eq_or_lt with hqe | hql
  · exact (huni p hp hmp hpe.symm).trans (huni q hq hmq hqe.symm).symm
  · exact (hmix q hq hql hmq ((le_antisymm (hmp hq) (hmq hp)).trans
      (congrArg L (huni p hp hmp hpe.symm)))).elim
  · exact (hmix p hp hpl hmp ((le_antisymm (hmq hp) (hmp hq)).trans
      (congrArg L (huni q hq hmq hqe.symm)))).elim
  · exact hI ⟨i, k, hik⟩ p q (hwin p hp hmp hpl) (hwin q hq hmq hql)

end UnivariateML.J3GPD

end
