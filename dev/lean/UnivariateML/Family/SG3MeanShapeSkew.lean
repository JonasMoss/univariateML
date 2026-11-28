module

public import UnivariateML.Family.TwoPieceSGED

/-!
# SGED scale uniqueness under held mean, shape and skew

The finite coefficients use inverse total width and the left weight
\(w=1/(1+\xi^2)\).
-/

@[expose] public section

open Set Real Filter Topology

namespace UnivariateML.SG3MeanShapeSkew

private theorem penalty_nonneg {w r p : ℝ} (hw : w ∈ Ioo (0 : ℝ) 1) :
    0 ≤ TwoPieceSGED.powerPenalty p w r := by
  unfold TwoPieceSGED.powerPenalty
  split
  · exact rpow_nonneg (div_nonneg (abs_nonneg _) hw.1.le) _
  · exact rpow_nonneg (div_nonneg (abs_nonneg _) (sub_nonneg.mpr hw.2.le)) _

private noncomputable def ratio (t : ℝ) : ℝ := log (1+t^2)/t

private theorem ratio_atTop : Tendsto ratio atTop (𝓝 0) := by
  have hlog : Tendsto (fun t : ℝ ↦ log t/t) atTop (𝓝 0) :=
    isLittleO_log_id_atTop.tendsto_div_nhds_zero
  have hc : Tendsto (fun t : ℝ ↦ log 2/t) atTop (𝓝 0) := by
    simpa only [div_eq_mul_inv, mul_zero] using tendsto_inv_atTop_zero.const_mul (log 2)
  have hb : Tendsto (fun t : ℝ ↦ (log 2 + 2*log t)/t) atTop (𝓝 0) := by
    simpa only [add_div, mul_div_assoc, mul_zero, add_zero] using
      hc.add (hlog.const_mul 2)
  apply squeeze_zero' _ _ hb
  · filter_upwards [eventually_ge_atTop (1 : ℝ)] with t ht
    exact div_nonneg (log_nonneg (by nlinarith [sq_nonneg t])) (by linarith)
  · filter_upwards [eventually_ge_atTop (1 : ℝ)] with t ht
    unfold ratio
    apply div_le_div_of_nonneg_right _ (by linarith)
    have ht' : 0 < t := by linarith
    have h2 : 1+t^2 ≤ 2*t^2 := by nlinarith [mul_nonneg (sub_nonneg.mpr ht) (show 0 ≤ t+1 by linarith)]
    have hl := log_le_log (show 0 < 1+t^2 by positivity) h2
    rw [log_mul (by norm_num : (2 : ℝ) ≠ 0) (pow_ne_zero 2 ht'.ne'), log_pow] at hl
    exact hl

private theorem ratio_attains :
    ∃ t > 0, 0 < ratio t ∧ ∀ v > 0, ratio v ≤ ratio t := by
  have h1 : ratio 1 = log 2 := by norm_num [ratio]
  have hp : 0 < ratio 1 := h1 ▸ log_pos (by norm_num)
  let lo := min 1 (ratio 1)
  have hlo : 0 < lo := lt_min one_pos hp
  have hs (v : ℝ) (hv : 0 < v) (hvl : v ≤ lo) : ratio v ≤ ratio 1 := by
    unfold ratio at ⊢
    rw [show log (1+(1:ℝ)^2)/1 = ratio 1 by rfl]
    have hl : log (1+v^2) ≤ v^2 := by
      linarith only [log_le_sub_one_of_pos (show 0 < 1+v^2 by positivity)]
    have hle : log (1+v^2)/v ≤ v := (div_le_iff₀ hv).mpr (by simpa [pow_two] using hl)
    exact hle.trans (hvl.trans (min_le_right _ _))
  obtain ⟨r,hr⟩ := eventually_atTop.mp (ratio_atTop.eventually (gt_mem_nhds hp))
  let hi := max 1 r
  have hi1 : 1 ≤ hi := le_max_left _ _
  have hh (v : ℝ) (hv : hi ≤ v) : ratio v ≤ ratio 1 :=
    (hr v ((le_max_right _ _).trans hv)).le
  have hI : (1 : ℝ) ∈ Icc lo hi := ⟨min_le_left _ _,hi1⟩
  have hc : ContinuousOn ratio (Icc lo hi) := by
    intro v hv
    have hv' := hlo.trans_le hv.1
    unfold ratio
    exact (((continuousAt_const.add (continuousAt_id.pow 2)).log
      (by simp only [id_eq]; positivity : (1 : ℝ) + (id v)^2 ≠ 0)).div
      continuousAt_id hv'.ne').continuousWithinAt
  obtain ⟨t,ht,hm⟩ := isCompact_Icc.exists_isMaxOn ⟨1,hI⟩ hc
  refine ⟨t,hlo.trans_le ht.1,hp.trans_le (hm hI),?_⟩
  intro v hv
  by_cases hv' : v ∈ Icc lo hi
  · exact hm hv'
  · by_cases hvl : lo ≤ v
    · exact (hh v (le_of_not_ge (fun hvh ↦ hv' ⟨hvl,hvh⟩))).trans (hm hI)
    · exact (hs v hv (le_of_not_ge hvl)).trans (hm hI)

/-- At shape at least one the scale is unique whenever attained. At shape
one half the sample consisting of minus one admits two global scale
maximizers with mean zero and a suitable fixed interior skew. -/
theorem unique_when_attained_and_subunit_tie :
    (∀ {n : ℕ} (_hn : 0 < n) (x : Fin n → ℝ) {μ p w : ℝ},
      1 ≤ p → w ∈ Ioo (0 : ℝ) 1 →
      (∃ u ∈ Ioi (0 : ℝ), IsMaxOn (TwoPieceSGED.heldMeanSkew x μ p w) (Ioi 0) u) →
      ∃! u, u ∈ Ioi (0 : ℝ) ∧ IsMaxOn (TwoPieceSGED.heldMeanSkew x μ p w) (Ioi 0) u) ∧
    (∃ t > 0, (∀ v > 0, log (1 + v ^ 2) / v ≤ log (1 + t ^ 2) / t) ∧
      let A := log (1 + t ^ 2) / t
      let w := 1 / (1 + sqrt (1 + A ^ 2 / 6) ^ 2)
      w ∈ Ioo (0 : ℝ) 1 ∧ ∃ u₁ u₂ : ℝ, 0 < u₁ ∧ u₁ < u₂ ∧
        IsMaxOn (TwoPieceSGED.heldMeanSkew (fun _ : Fin 1 ↦ -1) 0 (1/2) w) (Ioi 0) u₁ ∧
        IsMaxOn (TwoPieceSGED.heldMeanSkew (fun _ : Fin 1 ↦ -1) 0 (1/2) w) (Ioi 0) u₂) := by
  constructor
  · intro n hn x μ p w hp hw h
    exact TwoPieceSGED.heldMeanSkew_unique hn hp hw
      ((TwoPieceSGED.heldMeanSkew_attains_iff hn (zero_lt_one.trans_le hp) hw).mp h)
  · obtain ⟨t,ht,hα,hmax⟩ := ratio_attains
    refine ⟨t, ht, hmax, ?_⟩
    let α := ratio t
    let k := TwoPieceSGED.halfMoment (1/2)
    let w := k/(α^2+2*k)
    let δ := k*(1-2*w)
    have hkval : k = 6 := by
      norm_num [k, TwoPieceSGED.halfMoment, show Gamma (4 : ℝ) = 6 by
        norm_num, show Gamma (2 : ℝ) = 1 by
        simp]
    have hk : 0 < k := by rw [hkval]; norm_num
    have hweight : w = 1 / (1 + sqrt (1 + ratio t ^ 2 / 6) ^ 2) := by
      rw [sq_sqrt (by positivity)]
      unfold w
      rw [hkval]
      change 6 / (α ^ 2 + 2 * 6) = 1 / (1 + (1 + α ^ 2 / 6))
      field_simp
      ring
    have hden : 0 < α^2+2*k := by positivity
    have hw : w ∈ Ioo (0 : ℝ) 1 := ⟨div_pos hk hden,
      (div_lt_iff₀ hden).mpr (by nlinarith [sq_nonneg α])⟩
    have hd : δ = w*α^2 := by
      change k*(1-2*(k/(α^2+2*k))) = (k/(α^2+2*k))*α^2
      field_simp
      ring
    have hδ : 0 < δ := hd.symm ▸ mul_pos hw.1 (sq_pos_of_pos hα)
    let f := TwoPieceSGED.heldMeanSkew (fun _ : Fin 1 ↦ -1) 0 (1/2) w
    let C := log (Gamma (1+1/(1/2 : ℝ)))
    have hf (u : ℝ) : f u = log u-C-TwoPieceSGED.powerPenalty (1/2) w (δ-u) := by
      simp only [f, TwoPieceSGED.heldMeanSkew, Nat.cast_one, one_mul, Fin.sum_univ_one, sub_zero, neg_one_mul,
        C, δ, k]
      ring_nf
    have hbase : f δ = log δ-C := by
      rw [hf, sub_self]
      simp [TwoPieceSGED.powerPenalty]
    have hpos (u : ℝ) (hu : δ < u) :
        f u - f δ = log (u/δ) - α * sqrt (u/δ-1) := by
      rw [hf, hbase, log_div (hδ.trans hu).ne' hδ.ne']
      have hs : δ-u < 0 := sub_neg.mpr hu
      have he : -(δ-u)/w = α^2 * (u/δ-1) := by
        have h := congrArg (fun z : ℝ ↦ (u-δ)*z) hd
        field_simp [hw.1.ne', hδ.ne']
        nlinarith only [h]
      rw [TwoPieceSGED.powerPenalty, ite_eq_left hs, abs_of_neg hs, he, ← sqrt_eq_rpow,
        sqrt_mul (sq_nonneg α), sqrt_sq hα.le]
      ring
    have hm₁ : IsMaxOn f (Ioi 0) δ := by
      intro u hu
      change f u ≤ f δ
      rcases lt_trichotomy u δ with h | h | h
      · change 0 < u at hu
        have hlog := log_lt_log hu h
        rw [hf, hbase]
        linarith [penalty_nonneg (r := δ-u) (p := 1/2) hw]
      · rw [h]
      · let v := sqrt (u/δ-1)
        have hq : 0 < u/δ-1 := sub_pos.mpr ((lt_div_iff₀ hδ).mpr (by simpa using h))
        have hv : 0 < v := sqrt_pos.2 hq
        have he : 1+v^2 = u/δ := by unfold v; rw [sq_sqrt hq.le]; ring
        have hh := hmax v hv
        unfold ratio at hh
        rw [he] at hh
        have hh' := (div_le_iff₀ hv).mp hh
        have hpos' := hpos u h
        change log (u/δ) ≤ α*v at hh'
        change f u - f δ = log (u/δ) - α*v at hpos'
        linarith
    let u := δ*(1+t^2)
    have hu : δ < u := by unfold u; nlinarith only [mul_pos hδ (sq_pos_of_pos ht)]
    have hEq : f u = f δ := by
      have he : u/δ = 1+t^2 := by unfold u; field_simp
      have hf' := hpos u hu
      rw [he, add_sub_cancel_left, sqrt_sq ht.le] at hf'
      have hαeq : α*t = log (1+t^2) := by unfold α ratio; field_simp
      linarith
    have hm₂ : IsMaxOn f (Ioi 0) u := by
      intro r hr
      change f r ≤ f u
      rw [hEq]
      exact hm₁ hr
    let q := 1 / (1 + sqrt (1 + ratio t ^ 2 / 6) ^ 2)
    let G (y : ℝ) := TwoPieceSGED.heldMeanSkew (fun _ : Fin 1 ↦ -1) 0 (1/2) y
    change q ∈ Ioo 0 1 ∧ ∃ u₁ u₂ : ℝ, 0 < u₁ ∧ u₁ < u₂ ∧
      IsMaxOn (G q) (Ioi 0) u₁ ∧ IsMaxOn (G q) (Ioi 0) u₂
    rw [show q = w from hweight.symm]
    exact ⟨hw, δ, u, hδ, hu, hm₁, hm₂⟩

end UnivariateML.SG3MeanShapeSkew

end
