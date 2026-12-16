module

public import Asymptotics.Families.EdgeShapeMix
public import Asymptotics.Families.EdgeShapeConsistent
public import Asymptotics.Families.EdgeShapeConfine
import Asymptotics.Confine.Joint

set_option linter.style.header false

/-! # Global localization with free shape and two widths

The softened likelihood has strictly negative expectation away from
the true density. Compact exclusion and the common tail estimate
give a uniform gap per observation outside any neighborhood of truth.

## Deviations

Identification is required on the closed reciprocal-shape chart.
Trials assigning zero density to a sample point are excluded from
the comparison, since the real logarithm is total in Lean.
-/

public section

open Set Filter Topology MeasureTheory Real

namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {K : ℝ → ℝ → ℝ} {m : ℝ} {L φ : ℝ → ℝ} {c v : ℝ}

private theorem raw_gap (h : RadialLoss L φ c) (s : IIDSample P (halfLaw L c))
    {n : ℕ} (hn : 0 < n) {ω : Ω} {δ : ℝ} {z z₀ : ShapeTrial} (hne : z ≠ z₀)
    (hq : ∀ i : Fin n, 0 < shapeDensity K (s.obs i ω) z)
    (hg : δ < meanGap s (shapeMix K L c z₀) z₀ n ω z) :
    ∑ i : Fin n, log (shapeDensity K (s.obs i ω) z / halfDensity L c (s.obs i ω)) <
      -(n : ℝ) * (2 * δ) := by
  have hi (i : Fin n) :
      log (shapeDensity K (s.obs i ω) z / halfDensity L c (s.obs i ω)) ≤
        2 * shapeMix K L c z₀ (s.obs i ω) z := by
    let y := shapeDensity K (s.obs i ω) z / halfDensity L c (s.obs i ω)
    have hy : 0 < y := div_pos (hq i) (mul_pos h.peak (exp_pos _))
    have hb := log_le_log hy (show y ≤ ((1 + y) / 2)^2 by nlinarith [sq_nonneg (1 - y)])
    rw [shapeMix, ite_eq_right hne, mixLog]
    simpa only [log_pow, Nat.cast_ofNat] using hb
  refine lt_of_le_of_lt (Finset.sum_le_sum (fun i _ ↦ hi i)) ?_
  rw [← Finset.mul_sum, Fin.sum_univ_eq_sum_range (fun i ↦ shapeMix K L c z₀ (s.obs i ω) z)]
  have ht (x : ℝ) : shapeMix K L c z₀ x z₀ = 0 := by simp [shapeMix]
  simp only [meanGap, empiricalMean, ht, Finset.sum_const_zero, mul_zero,
    smul_eq_mul, zero_sub] at hg
  have hn' : 0 < (n : ℝ) := by positivity
  have hh := mul_lt_mul_of_pos_left hg hn'
  rw [mul_neg, mul_inv_cancel_left₀ hn'.ne'] at hh
  linarith only [hh]

variable [IsProbabilityMeasure P]

theorem ShapeKernel.separation (k : ShapeKernel K m) (h : RadialLoss L φ c)
    (s : IIDSample P (halfLaw L c))
    (hid : ∀ {z}, ValidShape m z → (fun x ↦ shapeDensity K x z) =ᵐ[volume]
      (fun x ↦ if 0 < x then halfDensity L c x else 0) → z = (0, 0, 1, v⁻¹))
    {A : Set ShapeTrial} (hA : IsCompact A) (hv : ∀ z ∈ A, ValidShape m z)
    (hne : (0, 0, 1, v⁻¹) ∉ A) :
    ∃ γ > (0 : ℝ), Tendsto (fun n : ℕ ↦ P {ω | ¬ ∀ z ∈ A,
      (∀ i : Fin n, 0 < shapeDensity K (s.obs i ω) z) →
      ∑ i : Fin n, log (shapeDensity K (s.obs i ω) z / halfDensity L c (s.obs i ω)) <
        -(n : ℝ) * γ}) atTop (𝓝 0) := by
  let z₀ : ShapeTrial := (0, 0, 1, v⁻¹)
  change z₀ ∉ A at hne
  have ht (x : ℝ) : shapeMix K L c z₀ x z₀ = 0 := by simp [shapeMix]
  obtain ⟨g, hg, hb, hi⟩ := k.mix_envelope h hA hv hne
  have hu := k.mix_usc h hv hne
  have hn (z) (hz : z ∈ A) : z ≠ z₀ := fun e ↦ hne (e ▸ hz)
  have hs (z) (hz : z ∈ A) : (∫ x, shapeMix K L c z₀ x z ∂halfLaw L c) <
      ∫ x, shapeMix K L c z₀ x z₀ ∂halfLaw L c := by
    simp only [shapeMix, ite_eq_right (hn z hz), ↓reduceIte, integral_zero]
    obtain ⟨hq, hmass⟩ := k.density_mass (hv z hz)
    exact h.strict_mix (fun x ↦ (k.density_bounds (hv z hz) x).1) hq hmass
      (fun e ↦ hn z hz (hid (hv z hz) e))
  obtain ⟨δ, hδ, G, hG, hg'⟩ := compact_excludes_of_joint_usc s (F := shapeMix K L c z₀)
    hA hne (by simp only [ht]; exact measurable_const)
    (by simp only [ht]; exact integrable_zero _ _ _) hu hi hg hb hs
  refine ⟨2 * δ, by positivity, tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds
    hG (Eventually.of_forall fun _ ↦ bot_le) ?_⟩
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn'
  exact measure_mono fun ω hbad hw ↦ hbad fun z hz hq ↦
    raw_gap h s hn' (hn z hz) hq (hg' n ω hw z hz)

theorem ShapeKernel.localize (k : ShapeKernel K m) (h : RadialLoss L φ c)
    (s : IIDSample P (halfLaw L c))
    (hid : ∀ {z}, ValidShape m z → (fun x ↦ shapeDensity K x z) =ᵐ[volume]
      (fun x ↦ if 0 < x then halfDensity L c x else 0) → z = (0, 0, 1, v⁻¹)) :
    ShapeLocalized s K v m := by
  intro U hU ht
  obtain ⟨M, H, _, _, hc⟩ := k.confine h s
  let B : Set ShapeTrial := Icc (-M) M ×ˢ Icc 0 (exp H) ×ˢ Icc 0 (exp H) ×ˢ Icc 0 m⁻¹
  let A := (B ∩ {z : ShapeTrial | exp (-H) ≤ z.2.1 + z.2.2.1}) \ U
  have hB : IsCompact B := isCompact_Icc.prod
    (isCompact_Icc.prod (isCompact_Icc.prod isCompact_Icc))
  have hA : IsCompact A :=
    (hB.inter_right (isClosed_le continuous_const (by fun_prop))).inter_right hU.isClosed_compl
  have hv (z) (hz : z ∈ A) : ValidShape m z :=
    ⟨hz.1.1.2.1.1, hz.1.1.2.2.1.1, (exp_pos _).trans_le hz.1.2, hz.1.1.2.2.2⟩
  obtain ⟨δ, hδ, hs⟩ := k.separation h s hid hA hv (fun hz ↦ hz.2 ht)
  refine ⟨min 1 δ, by positivity, tendsto_of_tendsto_of_tendsto_of_le_of_le
    tendsto_const_nhds (by simpa only [add_zero] using hc.add hs)
    (fun _ ↦ bot_le) ?_⟩
  intro n
  refine le_trans (measure_mono ?_) (measure_union_le _ _)
  intro ω hbad
  by_contra hw
  simp only [mem_union, mem_ofPred_eq, not_or, not_not] at hw
  apply hbad
  intro z hz hq hg
  have hn : -(n : ℝ) ≤ 0 := by simp
  have hb := hw.1 z hz hq
    ((show -(n : ℝ) ≤ -(n : ℝ) * min 1 δ by
      simpa using mul_le_mul_of_nonpos_left (min_le_left 1 δ) hn).trans hg)
  by_contra hnu
  have hm := abs_le.mp hb.2
  have hlo := (exp_le_exp.mpr hm.1).trans_eq (exp_log hz.2.2.1)
  have hup := (exp_log hz.2.2.1).ge.trans (exp_le_exp.mpr hm.2)
  have ha : z ∈ A := ⟨⟨⟨abs_le.mp hb.1, ⟨hz.1, by linarith [hz.2.1]⟩,
    ⟨hz.2.1, by linarith [hz.1]⟩, hz.2.2.2⟩, hlo⟩, hnu⟩
  exact (hw.2 z ha hq).not_ge
    ((mul_le_mul_of_nonpos_left (min_le_right 1 δ) hn).trans hg)

end Asymptotics.ThinEdge
