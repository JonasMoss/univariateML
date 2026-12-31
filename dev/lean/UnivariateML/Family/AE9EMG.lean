module

public import UnivariateML.Family.AE1EMG
public import UnivariateML.Family.LocScaleEMG
public import UnivariateML.Generic.AE6Counts
public import UnivariateML.Generic.AE6Compete
public import UnivariateML.Generic.AE4Gaussian

import Mathlib.Analysis.SpecialFunctions.Complex.Analytic

set_option linter.style.header false

/-!
# Fixed-center and fixed-scale EMG

## Deviations

The finite stationary inventory remains open. The constant positive residual
singleton is proved in `AE14EMG.held_mu_sigma`.
-/

@[expose] public section

namespace UnivariateML.AE9EMG

open Set Filter MeasureTheory Real
open UnivariateML.SkewLSGaussian (Φ cdf_pos φ phi_pos phi_add_mul_cdf_pos cdf_hasDerivAt phi_formula)
open UnivariateML.SkewLSEMG (density)

noncomputable section

variable {n : ℕ}

private theorem product_eq (w : Fin n → ℕ) (x : Fin n → ℝ)
    {r : ℝ} (hr : 0 < r) (m s : ℝ) :
    (∏ i, density r m s (AE5Lomax.expanded w x i)) =
      exp (AE1EMG.logLik w m s r x) := by
  have hpos (t : ℝ) : 0 < density r m s t :=
    mul_pos (mul_pos hr (exp_pos _)) (cdf_pos _)
  symm
  rw [← exp_log (Finset.prod_pos (fun i _ ↦ hpos (AE5Lomax.expanded w x i)))]
  congr 1
  rw [Real.log_prod (fun i _ ↦ (hpos (AE5Lomax.expanded w x i)).ne'),
    AE6Counts.sum_expanded w x (fun t ↦ log (density r m s t))]
  unfold AE1EMG.logLik
  apply Finset.sum_congr rfl
  intro i _
  unfold density
  rw [log_mul (mul_ne_zero hr.ne' (exp_pos _).ne') (cdf_pos _).ne',
    log_mul hr.ne' (exp_pos _).ne', log_exp]
  ring

private def finiteKernel (m s : ℝ) (z : ℝ × ℝ) : ℝ :=
  log z.1 + (z.1 * s) ^ 2 / 2 - z.1 * (z.2 - m) +
    log (Φ ((z.2 - m) / s - z.1 * s))

private def normalKernel (m s : ℝ) (z : ℝ × ℝ) : ℝ :=
  log (1 / sqrt (2 * π)) - log s - ((z.2 - m) / s) ^ 2 / 2

private theorem finite_analytic (m s : ℝ) :
    AnalyticOnNhd ℝ (finiteKernel m s) (Ioi 0 ×ˢ (univ : Set ℝ)) := by
  intro z hz
  unfold finiteKernel
  have hr : AnalyticAt ℝ Prod.fst z := analyticAt_fst
  have hR : AnalyticAt ℝ (fun v : ℝ × ℝ ↦ log v.1) z :=
    (analyticAt_log (show 0 < z.1 from hz.1)).comp hr
  have hd : AnalyticAt ℝ (fun v : ℝ × ℝ ↦ v.2 - m) z :=
    analyticAt_snd.sub analyticAt_const
  have hrs : AnalyticAt ℝ (fun v : ℝ × ℝ ↦ v.1 * s) z := hr.mul analyticAt_const
  let g (v : ℝ × ℝ) := (v.2 - m) / s - v.1 * s
  have harg : AnalyticAt ℝ g z := hd.div_const.sub hrs
  have hΦ : AnalyticAt ℝ (fun v ↦ log (Φ (g v))) z :=
    ((analyticAt_log (cdf_pos (g z))).comp (AE4Gaussian.analyticAt_Phi _)).comp harg
  have hpol : AnalyticAt ℝ (fun v : ℝ × ℝ ↦ (v.1 * s) ^ 2 / 2) z :=
    (hrs.pow 2).div_const
  exact (((hR.add hpol).sub (hr.mul hd)).add hΦ)

private theorem normal_analytic (m s : ℝ) :
    AnalyticOnNhd ℝ (normalKernel m s) univ := by
  intro z _
  have hd : AnalyticAt ℝ (fun v : ℝ × ℝ ↦ (v.2 - m) / s) z :=
    (analyticAt_snd.sub analyticAt_const).div_const
  exact analyticAt_const.sub ((hd.pow 2).div_const)

private theorem separation (m : ℝ) {s r x : ℝ} (hs : 0 < s) (hr : 0 < r) :
    AE5Weighted.score (normalKernel m s) (0 : ℝ) x <
      AE5Weighted.score (finiteKernel m s) r x := by
  let u := (x - m) / s - r * s
  have h := ((hasDerivAt_id x).sub_const m).div_const s
  have he := ((cdf_hasDerivAt u).comp x (h.sub_const (r * s))).log (cdf_pos u).ne'
  have hf : HasDerivAt (fun t ↦ finiteKernel m s (r, t))
      (-r + (φ u / Φ u) / s) x := by
    convert ((((hasDerivAt_const x (log r + (r*s)^2/2)).sub
      (((hasDerivAt_id x).sub_const m).const_mul r)).add he)) using 1
    · rfl
    · change -r + (φ u / Φ u) / s = 0 - r * 1 + φ u * (1/s) / Φ u
      ring
  have hg : HasDerivAt (fun t ↦ normalKernel m s ((0 : ℝ), t))
      (-(x-m) / s ^ 2) x := by
    convert (h.pow 2 |>.div_const 2 |>.const_sub (log (1 / sqrt (2 * π)) - log s)) using 1
    · rfl
    · simp only [id_eq, Nat.reduceSub, pow_one, Nat.cast_ofNat]
      ring
  have chartDeriv {f : ℝ × ℝ → ℝ} {p : ℝ} (ha : AnalyticAt ℝ f (p,x)) :
      HasDerivAt (fun t ↦ f (p,t)) (AE5Weighted.score f p x) x :=
    ha.differentiableAt.hasFDerivAt.comp_hasDerivAt x
      ((hasDerivAt_const x p).prodMk (hasDerivAt_id x))
  rw [← (chartDeriv (normal_analytic m s _ (mem_univ _))).deriv, hg.deriv,
    ← (chartDeriv (finite_analytic m s _ ⟨hr,trivial⟩)).deriv, hf.deriv]
  have hp := div_pos (phi_add_mul_cdf_pos u) (cdf_pos u)
  rw [add_div, mul_div_cancel_right₀ _ (cdf_pos u).ne'] at hp
  apply sub_pos.mp
  have E : -r + (φ u / Φ u) / s - (-(x - m) / s ^ 2) = (φ u / Φ u + u) / s := by
    change -r + (φ u / Φ u) / s - (-(x - m) / s ^ 2) =
      (φ u / Φ u + ((x - m) / s - r * s)) / s
    field_simp [hs.ne']; ring
  rw [E]
  exact div_pos hp hs

private theorem normal_product (w : Fin n → ℕ) (x : Fin n → ℝ) (m : ℝ)
    {s : ℝ} (hs : 0 < s) :
    (∏ j, φ ((AE5Lomax.expanded w x j - m) / s) / s) =
      exp (AE3WeightedChart.likelihood (normalKernel m s) (fun _ ↦ 0) w (0 : ℝ) x) := by
  have hpos (t : ℝ) : 0 < φ ((t-m)/s)/s := div_pos (phi_pos _) hs
  symm
  rw [← exp_log (Finset.prod_pos (fun j _ ↦ hpos (AE5Lomax.expanded w x j)))]
  congr 1
  rw [Real.log_prod (fun j _ ↦ (hpos (AE5Lomax.expanded w x j)).ne'),
    AE6Counts.sum_expanded w x (fun t ↦ log (φ ((t-m)/s)/s))]
  unfold AE3WeightedChart.likelihood normalKernel
  apply Finset.sum_congr rfl
  intro i _
  rw [zero_add, log_div (phi_pos _).ne' hs.ne', phi_formula,
    log_mul (by positivity) (exp_pos _).ne', log_exp]
  ring

/-- The fixed-count finite rate is almost everywhere unique whenever it is
attained, with the exact matched-normal nonattainment and supremum test. -/
theorem held_mu_sigma (w : Fin n → ℕ) (hw : ∀ i, 0 < w i) (hn : 0 < n)
    (m : ℝ) {s : ℝ} (hs : 0 < s) :
    let z := AE5Lomax.expanded w
    let S := Ioi (0 : ℝ)
    let L := fun (x : Fin n → ℝ) (r : ℝ) ↦ ∏ j, density r m s (z x j)
    let B := fun x ↦ ∏ j, φ ((z x j - m) / s) / s
    (∀ x, (¬ ∃ r ∈ S, IsMaxOn (L x) S r) ↔
      (∀ r ∈ S, L x r < B x) ∧
      IsLUB (L x '' S) (B x)) ∧
    (∀ x, (∀ i, x i ≤ m) → (∀ r ∈ S, L x r < B x) ∧ IsLUB (L x '' S) (B x)) ∧
    (∀ᵐ x : Fin n → ℝ ∂volume,
      ((∃! r, r ∈ S ∧ IsMaxOn (L x) S r) ↔ ∃ r ∈ S, IsMaxOn (L x) S r) ∧
      ∀ r ∈ S, IsMaxOn (L x) S r → B x < L x r) := by
  intro z S L B
  refine ⟨fun x ↦ LocScaleEMG.held_location_scale_nonattainment
    (AE6Counts.expanded_card_pos hw hn) (z x) hs, ?_, ?_⟩
  · intro x hx
    have h := SkewLSEMG.held_location_scale_normal_supremum
      (AE6Counts.expanded_card_pos hw hn) (z x) hs (fun _ ↦ hx _)
    exact ⟨h.2, h.1⟩
  ·
    have cross := AE6Compete.ae_weighted_cross_scores
      (isOpen_Ioi.prod isOpen_univ) (finite_analytic m s)
      isOpen_univ (normal_analytic m s) w hw
    filter_upwards [AE1EMG.held_mu_sigma_ae_unique w hw hn m hs, cross] with x H HC
    have transfer (r : ℝ) (hr : r ∈ S) (hm : IsMaxOn (L x) S r) :
        IsMaxOn (fun t ↦ AE1EMG.logLik w m s t x) S r := by
      intro t ht
      apply exp_le_exp.mp
      rw [← product_eq w x ht, ← product_eq w x hr]
      exact hm ht
    refine ⟨AE6Counts.existsUnique_iff_exists
      (fun p q hp hq ↦ H p hp.1 q hq.1 (transfer p hp.1 hp.2) (transfer q hq.1 hq.2)), ?_⟩
    intro r hr hm
    have hb : B x ≤ L x r := by
      apply le_of_tendsto (LocScaleEMG.held_location_scale_rate_ends
        (AE6Counts.expanded_card_pos hw hn) (z x) hs).2
      exact (eventually_gt_atTop 0).mono (fun _ ht ↦ hm ht)
    refine lt_of_le_of_ne hb ?_
    intro e
    have F (p : ℝ) :
        AE3WeightedChart.likelihood (finiteKernel m s) (fun _ ↦ 0) w p x =
          AE1EMG.logLik w m s p x := by
      simp only [AE3WeightedChart.likelihood, zero_add, finiteKernel, AE1EMG.logLik]
    have fw : UniqueAE.Winner (AE3WeightedChart.domain (Ioi 0 ×ˢ (univ : Set ℝ)))
        (AE3WeightedChart.likelihood (finiteKernel m s) (fun _ ↦ 0) w) x r := by
      refine ⟨fun _ ↦ ⟨hr,trivial⟩, fun q hq ↦ ?_⟩
      rw [F,F]
      exact transfer r hr hm ((hq ⟨0, hn⟩).1)
    have nw : UniqueAE.Winner (AE3WeightedChart.domain (univ : Set (ℝ × ℝ)))
        (AE3WeightedChart.likelihood (normalKernel m s) (fun _ ↦ 0) w) x (0 : ℝ) :=
      ⟨fun _ ↦ trivial, fun _ _ ↦ le_rfl⟩
    have E : AE3WeightedChart.likelihood (finiteKernel m s) (fun _ ↦ 0) w r x =
        AE3WeightedChart.likelihood (normalKernel m s) (fun _ ↦ 0) w (0 : ℝ) x := by
      apply exp_injective
      rw [F, ← product_eq w x hr, ← normal_product w x m hs]
      exact e.symm
    let i : Fin n := ⟨0, hn⟩
    exact (separation m hs hr (x := x i)).ne (HC r 0 fw nw E i).symm

end

end UnivariateML.AE9EMG

end
