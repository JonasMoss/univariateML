module

public import UnivariateML.Family.GBHeldScaleShape1
public import UnivariateML.Generic.MC2TrigammaIntegral

import Mathlib.Analysis.Calculus.SmoothSeries
import Mathlib.Analysis.Calculus.InverseFunctionTheorem.Deriv
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.MeanInequalities
import Mathlib.Tactic.Ring
import Mathlib.Analysis.PSeries
import Mathlib.Analysis.SpecialFunctions.Gamma.BohrMollerup
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.Push

/-!
# Generalized beta uniqueness with scale and first shape held

Every nonconstant sample strictly inside the held endpoint has exactly one
maximizing pair of second shape and power, for any positive held first shape. The
profile over the second shape is strictly concave in the power.

## Deviations

Observations at the endpoint and constant samples are excluded.
-/

@[expose] public section

open Set Filter Real
open scoped Topology

namespace UnivariateML.MC2GeneralizedBeta

open MC2TrigammaIntegral
open Endpoint2GeneralizedBeta (logLik unitData)

private theorem reciprocal_difference_bound {q t : ℝ} (hq : 0 < q) (ht : 0 < t)
    (j : ℕ) :
    |(q+j)⁻¹ - (t+j)⁻¹| ≤ |t-q| * (1/(min q t+j)^2) := by
  have hqj : 0 < q+(j : ℝ) := by positivity
  have htj : 0 < t+(j : ℝ) := by positivity
  have hm : 0 < min q t+(j : ℝ) := add_pos_of_pos_of_nonneg (lt_min hq ht) (by positivity)
  have hdiff : (q+j)⁻¹ - (t+j)⁻¹ = (t-q)/((q+j)*(t+j)) := by
    field_simp
    <;> ring
  rw [hdiff, abs_div, abs_of_pos (mul_pos hqj htj), mul_one_div]
  apply div_le_div_of_nonneg_left (abs_nonneg _) (sq_pos_of_pos hm)
  rw [pow_two]
  exact mul_le_mul (add_le_add_left (min_le_left q t) (j : ℝ)) (add_le_add_left (min_le_right q t) (j : ℝ))
    hm.le hqj.le

private theorem summable_reciprocal_difference {q t : ℝ} (hq : 0 < q) (ht : 0 < t) :
    Summable (fun j : ℕ ↦ (q+j)⁻¹ - (t+j)⁻¹) := by
  apply Summable.of_norm_bounded ((summable_shifted_inv_pow (lt_min hq ht) (k := 2)
    (by decide)).mul_left |t-q|)
  intro j
  simpa only [Real.norm_eq_abs] using reciprocal_difference_bound hq ht j

private theorem logRatio_term_deriv {q p : ℝ} (hq : 0 < q) (hp : 0 < p) (j : ℕ) :
    HasDerivAt (fun y : ℝ ↦ log (y+j) - log (y+p+j))
      ((q+j)⁻¹ - (q+p+j)⁻¹) q := by
  have hj : 0 < q+(j : ℝ) := by positivity
  have hj' : 0 < q+p+(j : ℝ) := by positivity
  have H := (((hasDerivAt_id q).add_const (j : ℝ)).log hj.ne').sub
    ((((hasDerivAt_id q).add_const p).add_const (j : ℝ)).log hj'.ne')
  convert H using 1
  · rfl
  · simp [id_eq, one_div]

/-- The upper beta shape score is the convergent difference of reciprocal
series. This identifies the score without introducing separate divergent
series for the two individual digamma values. -/
theorem neg_logBeta_second_shape_hasDerivAt {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    HasDerivAt (fun y ↦ -Beta.logBeta (p,y))
      (∑' j : ℕ, ((q+j)⁻¹ - (q+p+j)⁻¹)) q := by
  let f (j : ℕ) (y : ℝ) := log (y+j) - log (y+p+j) - (log (q+j) - log (q+p+j))
  let G (y : ℝ) := log (Gamma (y+p)) - log (Gamma y)
  let u (j : ℕ) := p * (1/(q/2+j)^2)
  have hu : Summable u :=
    (summable_shifted_inv_pow (half_pos hq) (k := 2) (by decide)).mul_left p
  have hdom : Ioi (q/2) ∈ 𝓝 q := Ioi_mem_nhds (half_lt_self hq)
  have hmem : q ∈ Ioi (q/2) := half_lt_self hq
  have hd (j : ℕ) (y : ℝ) (hy : y ∈ Ioi (q/2)) :
      HasDerivAt (f j) ((y+j)⁻¹ - (y+p+j)⁻¹) y :=
    (logRatio_term_deriv ((half_pos hq).trans hy) hp j).sub_const _
  have hb (j : ℕ) (y : ℝ) (hy : y ∈ Ioi (q/2)) :
      ‖(y+j)⁻¹ - (y+p+j)⁻¹‖ ≤ u j := by
    have hy' : 0 < y := (half_pos hq).trans hy
    have H := reciprocal_difference_bound hy' (add_pos hy' hp) j
    rw [min_eq_left (by linarith), show y+p-y=p by ring, abs_of_pos hp] at H
    rw [Real.norm_eq_abs]
    exact H.trans (mul_le_mul_of_nonneg_left
      (div_le_div_of_nonneg_left zero_le_one (by positivity)
        (pow_le_pow_left₀ (by positivity) (add_le_add_left hy.le (j : ℝ)) 2)) hp.le)
  have h0 : Summable (fun j ↦ f j q) := by simp [f]
  have hsum (y : ℝ) (hy : y ∈ Ioi (q/2)) : Summable (fun j ↦ f j y) :=
    summable_of_summable_hasDerivAt_of_isPreconnected hu isOpen_Ioi
      (convex_Ioi _).isPreconnected hd hb hmem h0 hy
  have heq : (fun y ↦ ∑' j, f j y) =ᶠ[𝓝 q] fun y ↦ G y - G q := by
    filter_upwards [hdom] with y hy
    have hy' : 0 < y := (half_pos hq).trans hy
    have H := (((BohrMollerup.tendsto_log_gamma (add_pos hy' hp)).sub
      (BohrMollerup.tendsto_log_gamma hy')).sub
      ((BohrMollerup.tendsto_log_gamma (add_pos hq hp)).sub
        (BohrMollerup.tendsto_log_gamma hq)))
    have H' : Tendsto (fun N : ℕ ↦ ∑ j ∈ Finset.range (N+1), f j y)
        atTop (𝓝 (G y - G q)) := by
      apply H.congr
      intro N
      simp only [G, BohrMollerup.logGammaSeq, f, Finset.sum_sub_distrib]
      ring
    exact tendsto_nhds_unique
      ((hsum y hy).hasSum.tendsto_sum_nat.comp (tendsto_add_atTop_nat 1)) H'
  have hs := (hasDerivAt_tsum_of_isPreconnected hu isOpen_Ioi (convex_Ioi _).isPreconnected
    hd hb hmem h0 hmem).congr_of_eventuallyEq heq.symm
  have H : (fun y ↦ G y - G q + (G q - log (Gamma p))) =ᶠ[𝓝 q]
      fun y ↦ -Beta.logBeta (p,y) := by
    filter_upwards [Ioi_mem_nhds hq] with y hy
    unfold G Beta.logBeta Beta.normalizer
    dsimp
    rw [log_div (mul_pos (Gamma_pos_of_pos hp) (Gamma_pos_of_pos hy)).ne'
      (Gamma_pos_of_pos (add_pos hp hy)).ne',
      log_mul (Gamma_pos_of_pos hp).ne' (Gamma_pos_of_pos hy).ne', add_comm p y]
    ring
  exact (hs.add_const _).congr_of_eventuallyEq H.symm

private noncomputable def shapeScore (p q : ℝ) : ℝ :=
  ∑' j : ℕ, ((q+j)⁻¹ - (q+p+j)⁻¹)

private theorem shapeScore_first_deriv {p q : ℝ} (hq : 0 < q) (ht : 0 < q+p) :
    HasDerivAt (fun y ↦ shapeScore y q) (trigamma (q+p)) p := by
  let ε := (q+p)/2
  let S : Set ℝ := Ioi (ε-q)
  have hε : 0 < ε := half_pos ht
  have hp : p ∈ S := by change ε-q < p; dsimp [ε]; linarith
  have hpos (y : ℝ) (hy : y ∈ S) : ε < q+y := by
    have : ε-q < y := hy
    linarith
  refine hasDerivAt_tsum_of_isPreconnected
    (g := fun (j : ℕ) (y : ℝ) ↦ (q+j)⁻¹ - (q+y+j)⁻¹)
    (g' := fun (j : ℕ) (y : ℝ) ↦ 1/(q+y+j)^2)
    (summable_shifted_inv_pow hε (k := 2) (by decide)) isOpen_Ioi
    (convex_Ioi _).isPreconnected ?_ ?_ hp (summable_reciprocal_difference hq ht) hp
  · intro j y hy
    have h : 0 < q+y+(j : ℝ) := by linarith [hpos y hy, Nat.cast_nonneg (α := ℝ) j]
    have H := (((hasDerivAt_id y).const_add q).add_const (j : ℝ)).inv h.ne'
    convert H.const_sub ((q+j)⁻¹) using 1
    · rfl
    · simp [id_eq, one_div, neg_div]
  · intro j y hy
    have h : ε+(j : ℝ) ≤ q+y+j := add_le_add_left (hpos y hy).le (j : ℝ)
    rw [Real.norm_eq_abs, abs_of_nonneg (by positivity)]
    exact div_le_div_of_nonneg_left zero_le_one (by positivity)
      (pow_le_pow_left₀ (by positivity) h 2)

private theorem shapeScore_second_deriv {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    HasDerivAt (shapeScore p) (trigamma (q+p) - trigamma q) q := by
  let ε := q/2
  have hε : 0 < ε := half_pos hq
  have hqε : q ∈ Ioi ε := half_lt_self hq
  have hs (q : ℝ) (hq : 0 < q) : Summable (fun j : ℕ ↦ 1/(q+j)^2) :=
    summable_shifted_inv_pow hq (by decide)
  rw [trigamma, trigamma, ← (hs (q+p) (add_pos hq hp)).tsum_sub (hs q hq)]
  refine hasDerivAt_tsum_of_isPreconnected
    (g := fun (j : ℕ) (y : ℝ) ↦ (y+j)⁻¹ - (y+p+j)⁻¹)
    (g' := fun (j : ℕ) (y : ℝ) ↦ 1/(y+p+j)^2 - 1/(y+j)^2)
    ((hs ε hε).mul_left 2) isOpen_Ioi
    (convex_Ioi _).isPreconnected ?_ ?_ hqε
    (summable_reciprocal_difference hq (add_pos hq hp)) hqε
  · intro j y hy
    have H : 0 < y := hε.trans hy
    have h₁ : 0 < y+(j : ℝ) := by positivity
    have h₂ : 0 < y+p+(j : ℝ) := by positivity
    have HH := (((hasDerivAt_id y).add_const (j : ℝ)).inv h₁.ne').sub
      ((((hasDerivAt_id y).add_const p).add_const (j : ℝ)).inv h₂.ne')
    convert HH using 1
    · rfl
    · simp only [id_eq]
      ring
  · intro j y hy
    have hy' : ε < y := hy
    let b := 1/(ε+(j : ℝ))^2
    have H (z : ℝ) (hz : ε ≤ z) : 1/(z+(j : ℝ))^2 ≤ b :=
      div_le_div_of_nonneg_left zero_le_one (by positivity)
        (pow_le_pow_left₀ (by positivity) (add_le_add_left hz (j : ℝ)) 2)
    rw [Real.norm_eq_abs]
    apply (abs_sub _ _).trans
    rw [abs_of_nonneg (by positivity : 0 ≤ 1/(y+p+(j : ℝ))^2),
      abs_of_nonneg (by positivity : 0 ≤ 1/(y+(j : ℝ))^2)]
    exact (add_le_add (H (y+p) (by linarith)) (H y hy'.le)).trans_eq (by ring)

private theorem curvature_bound {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    1 - exp (-shapeScore p q) < q * (trigamma q - trigamma (q+p)) := by
  let A (z : ℝ) := shapeScore z q
  have hD (z : ℝ) (hz : 0 ≤ z) : HasDerivAt A (trigamma (q+z)) z :=
    shapeScore_first_deriv hq (by linarith)
  have ha0 : A 0 = 0 := by simp [A, shapeScore]
  let g (z : ℝ) := A z - log ((q+z)/q)
  have hlog (z : ℝ) (hz : 0 ≤ z) :
      HasDerivAt (fun y ↦ log ((q+y)/q)) (1/(q+z)) z := by
    have hm : 0 < q+z := by linarith
    convert (((hasDerivAt_id z).const_add q).div_const q).log (div_pos hm hq).ne' using 1
    · rfl
    · simp only [id_eq]
      field_simp
  have hg (z : ℝ) (hz : 0 ≤ z) :
      HasDerivAt g (trigamma (q+z) - 1/(q+z)) z := (hD z hz).sub (hlog z hz)
  have hgm : StrictMonoOn g (Ici 0) := by
    apply strictMonoOn_of_deriv_pos (convex_Ici _)
      (fun z hz ↦ (hg z hz).continuousAt.continuousWithinAt)
    intro z hz
    rw [interior_Ici] at hz
    rw [(hg z hz.le).deriv]
    exact sub_pos.mpr (inv_lt_trigamma (by linarith [show 0 < z from hz]))
  have hA (z : ℝ) (hz : 0 < z) : exp (-A z) < q/(q+z) := by
    have H := hgm (show (0 : ℝ) ∈ Ici 0 by simp) hz.le hz
    have H₀ : g 0 = 0 := by simp [g, ha0, hq.ne']
    have hm : 0 < q+z := add_pos hq hz
    rw [H₀] at H
    have hp' : log ((q+z)/q) < A z := sub_pos.mp H
    rw [exp_neg, ← one_div]
    have H' := exp_lt_exp.mpr hp'
    rw [exp_log (div_pos hm hq)] at H'
    exact (one_div_lt_one_div_of_lt (div_pos hm hq) H').trans_eq (by field_simp)
  let G (z : ℝ) := q * (trigamma q - trigamma (q+z)) - (1-exp (-A z))
  have hG (z : ℝ) (hz : 0 ≤ z) :
      HasDerivAt G (-q * deriv trigamma (q+z) - exp (-A z) * trigamma (q+z)) z := by
    have hm : 0 < q+z := by linarith
    have H := (trigamma_deriv_lt hm).1.hasDerivAt.comp z ((hasDerivAt_id z).const_add q)
    convert ((H.const_sub (trigamma q)).const_mul q).sub
      (((hD z hz).neg.exp).const_sub 1) using 1
    · funext u
      simp only [G, Pi.sub_apply, Function.comp_apply, Pi.neg_apply]
    · simp only [Pi.neg_apply]
      ring
  have hGm : StrictMonoOn G (Ici 0) := by
    apply strictMonoOn_of_deriv_pos (convex_Ici _)
      (fun z hz ↦ (hG z hz).continuousAt.continuousWithinAt)
    intro z hz
    rw [interior_Ici] at hz
    have hz' : 0 < z := hz
    have hm : 0 < q+z := add_pos hq hz'
    rw [(hG z hz'.le).deriv]
    have ht := (trigamma_deriv_lt hm).2
    have htp : 0 < trigamma (q+z) := (one_div_pos.mpr hm).trans (inv_lt_trigamma hm)
    have H := mul_lt_mul_of_pos_right (hA z hz') htp
    have H' := mul_lt_mul_of_pos_left ht hq
    rw [div_mul_eq_mul_div] at H
    simp only [mul_neg, div_eq_mul_inv] at H' H
    nlinarith only [H, H']
  have H := hGm (show (0 : ℝ) ∈ Ici 0 by simp) hp.le hp
  have H₀ : G 0 = 0 := by simp [G, ha0]
  rw [H₀] at H
  exact sub_pos.mp H

private theorem trigamma_anti : StrictAntiOn trigamma (Ioi 0) := by
  apply strictAntiOn_of_deriv_neg (convex_Ioi _)
    (fun t ht ↦ (trigamma_deriv_lt ht).1.continuousAt.continuousWithinAt)
  intro t ht
  rw [isOpen_Ioi.interior_eq] at ht
  exact (trigamma_deriv_lt ht).2.trans (neg_neg_of_pos
    (div_pos ((one_div_pos.mpr ht).trans (inv_lt_trigamma ht)) ht))

private theorem shapeScore_lt {p : ℝ} (hp : 0 < p) :
    StrictAntiOn (shapeScore p) (Ioi 0) := by
  apply strictAntiOn_of_deriv_neg (convex_Ioi _)
    (fun t ht ↦ (shapeScore_second_deriv hp ht).continuousAt.continuousWithinAt)
  intro t ht
  rw [isOpen_Ioi.interior_eq] at ht
  rw [(shapeScore_second_deriv hp ht).deriv]
  exact sub_neg.mpr (trigamma_anti ht (add_pos ht hp) (lt_add_of_pos_right t hp))

private theorem shapeScore_inv_comp {p : ℝ} (hp : 0 < p)
    {Q R : ℝ → ℝ} (hq : ∀ a > 0, 0 < Q a)
    (he : ∀ a > 0, shapeScore p (Q a) = R a)
    {a r : ℝ} (ha : 0 < a) (hr : HasDerivAt R r a) :
    HasDerivAt Q (r/(trigamma (Q a + p) - trigamma (Q a))) a := by
  let q := Q a
  let d := fun t : ℝ ↦ trigamma (t+p) - trigamma t
  have hs : HasStrictDerivAt (shapeScore p) (d q) q := by
    have hE : ∀ᶠ t in 𝓝 q, t ∈ Ioi (0 : ℝ) := Ioi_mem_nhds (hq a ha)
    apply hasStrictDerivAt_of_hasDerivAt_of_continuousAt
      (hE.mono fun y hy ↦ shapeScore_second_deriv hp hy)
    have hC : ContinuousAt (fun t : ℝ ↦ trigamma (t+p)) q :=
      (trigamma_deriv_lt (add_pos (hq a ha) hp)).1.continuousAt.comp
        (f := fun t : ℝ ↦ t+p) (by fun_prop)
    exact hC.sub (trigamma_deriv_lt (hq a ha)).1.continuousAt
  have hqa : 0 < q := hq a ha
  have hd : d q ≠ 0 := (sub_neg.mpr
    (trigamma_anti hqa (add_pos hqa hp) (lt_add_of_pos_right q hp))).ne
  let J := hs.localInverse (shapeScore p) (d q) q hd
  have heq : shapeScore p q = R a := he a ha
  have hJq : J (R a) = q := by
    rw [← heq]
    exact hs.eventually_left_inverse hd |>.self_of_nhds
  have hj : HasDerivAt J (d q)⁻¹ (R a) := heq ▸ (hs.to_localInverse hd).hasDerivAt
  have hevent : (fun u ↦ J (R u)) =ᶠ[𝓝 a] Q := by
    have hpos : ∀ᶠ u in 𝓝 a, 0 < J (R u) :=
      (hj.continuousAt.comp hr.continuousAt).eventually (by
        change Ioi 0 ∈ 𝓝 (J (R a))
        rw [hJq]
        exact Ioi_mem_nhds (hq a ha))
    have hInv : ∀ᶠ u in 𝓝 a, shapeScore p (J (R u)) = R u :=
      hr.continuousAt.eventually (heq ▸ hs.eventually_right_inverse hd)
    filter_upwards [Ioi_mem_nhds ha, hpos, hInv] with u hu hpos hright
    exact (shapeScore_lt hp).injOn hpos (hq u hu) (hright.trans (he u hu).symm)
  simpa only [d, q, div_eq_mul_inv, mul_comm] using
    (hj.comp a hr).congr_of_eventuallyEq hevent.symm

variable {n : ℕ}

private noncomputable def penalty (y : Fin n → ℝ) (a : ℝ) : ℝ :=
  -(∑ i, log (1 - exp (-(a * y i)))) / n

private noncomputable def avg (y : Fin n → ℝ) : ℝ := (∑ i, y i) / n

private noncomputable def objective (y : Fin n → ℝ) (p : ℝ) (v : ℝ × ℝ) :=
  log v.2 - p * v.2 * avg y + (1 - v.1) * penalty y v.2 -
    Beta.logBeta (p, v.1)

private theorem chart_identity (hn : 0 < n) {x : Fin n → ℝ} {b p : ℝ}
    (hb : 0 < b) (hx : ∀ i, 0 < x i) (v : ℝ × ℝ) :
    logLik x b p v.1 v.2 =
      (n : ℝ) * objective (fun i ↦ log (b / x i)) p v - ∑ i, log (x i) := by
  have hN : (n : ℝ) ≠ 0 := (Nat.cast_pos.mpr hn).ne'
  have hunit (i : Fin n) :
      unitData x b v.2 i = exp (-(v.2 * log (b / x i))) := by
    rw [unitData, rpow_def_of_pos (div_pos (hx i) hb),
      log_div (hx i).ne' hb.ne', log_div hb.ne' (hx i).ne']
    congr 1
    ring
  simp only [logLik, hunit, log_exp, Finset.sum_add_distrib, Finset.sum_sub_distrib,
    ← Finset.mul_sum, Finset.sum_neg_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul, objective, avg, penalty]
  field_simp
  ring

private theorem deriv2_neg_of_calculation {f score : ℝ → ℝ}
    (hf : ∀ a > 0, HasDerivAt f (score a) a)
    (hs : ∀ a > 0, ∃ v < 0, HasDerivAt score v a) :
    StrictConcaveOn ℝ (Ioi 0) f := by
  apply strictConcaveOn_of_deriv2_neg' (convex_Ioi 0)
    (fun a ha ↦ (hf a ha).continuousAt.continuousWithinAt)
  intro a ha
  obtain ⟨v, hv, hd⟩ := hs a ha
  have he : deriv f =ᶠ[𝓝 a] score :=
    (show ∀ᶠ y in 𝓝 a, y ∈ Ioi (0 : ℝ) from Ioi_mem_nhds ha).mono fun y hy ↦ (hf y hy).deriv
  change deriv (deriv f) a < 0
  rwa [he.deriv_eq, hd.deriv]

private noncomputable def pen₁ (y : Fin n → ℝ) (a : ℝ) : ℝ :=
  avg (fun i ↦ -y i * exp (-(a*y i))/(1-exp (-(a*y i))))

private noncomputable def pen₂ (y : Fin n → ℝ) (a : ℝ) : ℝ :=
  avg (fun i ↦ (y i)^2 * exp (-(a*y i))/(1-exp (-(a*y i)))^2)

private theorem gap_pos {v : ℝ} (hv : 0 < v) : 0 < 1-exp (-v) :=
  sub_pos.mpr (exp_lt_one_iff.mpr (neg_neg_of_pos hv))

private theorem pen_deriv {y : Fin n → ℝ} (hy : ∀ i, 0 < y i)
    {a : ℝ} (ha : 0 < a) : HasDerivAt (penalty y) (pen₁ y a) a := by
  have H (i : Fin n) : HasDerivAt (fun z ↦ -log (1-exp (-(z*y i))))
      (-y i * exp (-(a*y i))/(1-exp (-(a*y i)))) a := by
    have hd := ((((hasDerivAt_id a).mul_const (y i)).neg.exp).const_sub 1).log
      (gap_pos (mul_pos ha (hy i))).ne'
    convert hd.neg using 1
    · rfl
    · simp only [Pi.neg_apply,id_eq]
      ring
  convert (HasDerivAt.fun_sum (u := Finset.univ) (fun i _ ↦ H i)).div_const (n : ℝ)
    using 1
  · funext z
    simp only [penalty, Finset.sum_neg_distrib]
  · rfl

private theorem pen₁_deriv {y : Fin n → ℝ} (hy : ∀ i, 0 < y i)
    {a : ℝ} (ha : 0 < a) : HasDerivAt (pen₁ y) (pen₂ y a) a := by
  have H (i : Fin n) : HasDerivAt (fun z ↦ -y i * exp (-(z*y i))/(1-exp (-(z*y i))))
      ((y i)^2 * exp (-(a*y i))/(1-exp (-(a*y i)))^2) a := by
    have he := ((hasDerivAt_id a).mul_const (y i)).neg.exp
    convert (he.const_mul (-y i)).div (he.const_sub 1) (gap_pos (mul_pos ha (hy i))).ne'
      using 1
    · rfl
    · simp only [Pi.neg_apply,id_eq]
      ring
  exact (HasDerivAt.fun_sum (u := Finset.univ) (fun i _ ↦ H i)).div_const (n : ℝ)

private theorem pen₂_bound (hn : 0 < n) {y : Fin n → ℝ} (hy : ∀ i, 0 < y i)
    {a : ℝ} (ha : 0 < a) : 0 < pen₂ y a ∧ pen₂ y a < 1/a^2 := by
  let : Nonempty (Fin n) := ⟨⟨0, hn⟩⟩
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hterm (s : ℝ) (hs : 0 < s) :
      s^2*exp (-(a*s))/(1-exp (-(a*s)))^2 < 1/a^2 := by
    let u := a*s/2
    have hu : 0 < u := by positivity
    have H := self_lt_sinh_iff.mpr hu
    rw [sinh_eq] at H
    have hE := exp_pos (-u)
    have hE2 : exp (-(a*s)) = (exp (-u))^2 := by
      rw [pow_two, ← exp_add]
      congr 1
      dsimp [u]
      ring
    have hcancel : exp (-u)*exp u = 1 := by rw [← exp_add, neg_add_cancel, exp_zero]
    have hprod := mul_lt_mul_of_pos_left H hE
    have H' : a*s*exp (-u) < 1-exp (-u)^2 := by
      dsimp [u] at hprod hcancel ⊢
      nlinarith only [hprod, hcancel]
    have hsq := pow_lt_pow_left₀ H' (by positivity : 0 ≤ a*s*exp (-u)) (by decide : 2 ≠ 0)
    rw [div_lt_div_iff₀ (sq_pos_of_pos (gap_pos (mul_pos ha hs))) (sq_pos_of_pos ha), hE2]
    convert hsq using 1 <;> ring
  have hsum := Finset.sum_lt_sum_of_nonempty Finset.univ_nonempty
    (fun i _ ↦ hterm (y i) (hy i))
  have H : 0 < ∑ i, (y i)^2 * exp (-(a*y i))/(1-exp (-(a*y i)))^2 := by
    exact Finset.sum_pos (fun i _ ↦ div_pos (mul_pos (sq_pos_of_pos (hy i)) (exp_pos _))
      (sq_pos_of_pos (gap_pos (mul_pos ha (hy i))))) Finset.univ_nonempty
  refine ⟨div_pos H hN, (div_lt_iff₀ hN).mpr ?_⟩
  simpa [nsmul_eq_mul, mul_comm] using hsum

private theorem pen_cauchy_jensen (hn : 0 < n) {y : Fin n → ℝ} (hy : ∀ i, 0 < y i)
    {a : ℝ} (ha : 0 < a) : pen₁ y a ^ 2 ≤ pen₂ y a * (1-exp (-penalty y a)) := by
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  let E (i : Fin n) := exp (-(a*y i))
  let U (i : Fin n) := -y i * E i/(1-E i)
  let V (i : Fin n) := (y i)^2 * E i/(1-E i)^2
  have hE (i : Fin n) : 0 < E i := exp_pos _
  have hgap (i : Fin n) : 0 < 1-E i := gap_pos (mul_pos ha (hy i))
  have hV (i : Fin n) : 0 ≤ V i :=
    div_nonneg (mul_nonneg (sq_nonneg _) (hE i).le) (sq_nonneg _)
  have hsq := Finset.sum_sq_le_sum_mul_sum_of_sq_le_mul Finset.univ
    (g := E) (r := U) (fun i _ ↦ hV i) (fun i _ ↦ (hE i).le)
    (fun i _ ↦ by dsimp [U,V]; rw [div_pow]; ring_nf; exact le_rfl)
  have hCS : (avg U)^2 ≤ avg V * avg E := by
    unfold avg
    rw [div_pow, div_mul_div_comm, ← pow_two, div_le_div_iff_of_pos_right (sq_pos_of_pos hN)]
    exact hsq
  have hw (i : Fin n) (_ : i ∈ Finset.univ) : 0 ≤ (n : ℝ)⁻¹ := by positivity
  have hwSum : (∑ i : Fin n, (n : ℝ)⁻¹) = 1 := by simp [hN.ne']
  have hs := strictConcaveOn_log_Ioi.concaveOn.le_map_sum (t := Finset.univ)
    (p := fun i : Fin n ↦ 1-E i) hw hwSum (fun i _ ↦ hgap i)
  simp only [smul_eq_mul, ← Finset.mul_sum] at hs
  have hsum : (n : ℝ)⁻¹ * (∑ i, (1-E i)) = 1-avg E := by
    rw [Finset.sum_sub_distrib]
    simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, mul_one, avg]
    field_simp
  have hlog : -penalty y a ≤ log (1-avg E) := by
    rw [hsum] at hs
    simpa [penalty, E, div_eq_mul_inv, mul_comm] using hs
  have hSpos : 0 < 1-avg E := by
    rw [← hsum]
    exact mul_pos (inv_pos.mpr hN) (Finset.sum_pos (fun i _ ↦ hgap i)
      ⟨⟨0, hn⟩, Finset.mem_univ _⟩)
  have hJ := exp_le_exp.mpr hlog
  rw [exp_log hSpos] at hJ
  exact hCS.trans (mul_le_mul_of_nonneg_left (by linarith only [hJ])
    (div_nonneg (Finset.sum_nonneg (fun i _ ↦ hV i)) hN.le))

private theorem objective_shape_derivative (y : Fin n → ℝ) {p q : ℝ}
    (hp : 0 < p) (hq : 0 < q) (a : ℝ) :
    HasDerivAt (fun q' ↦ objective y p (q',a))
      (shapeScore p q - penalty y a) q := by
  have H := ((hasDerivAt_id q).const_sub 1).mul_const (penalty y a)
  have J := (H.const_add (log a - p*a*avg y)).add
    (neg_logBeta_second_shape_hasDerivAt hp hq)
  convert J using 1
  · funext u
    simp only [objective, id_eq, Pi.add_apply]
    ring
  · unfold shapeScore
    ring

private theorem power_profile_strictConcave {y : Fin n → ℝ} (hn : 0 < n)
    (hy : ∀ i, 0 < y i) {p : ℝ} (hp : 0 < p)
    {Q : ℝ → ℝ} (hq : ∀ a > 0, 0 < Q a)
    (he : ∀ a > 0, shapeScore p (Q a) = penalty y a) :
    StrictConcaveOn ℝ (Ioi 0) (fun a ↦ objective y p (Q a,a)) := by
  let I (a : ℝ) := trigamma (Q a) - trigamma (Q a+p)
  let S (a : ℝ) := a⁻¹ - p*avg y + (1-Q a)*pen₁ y a
  have hQ (a : ℝ) (ha : 0 < a) :
      HasDerivAt Q (-pen₁ y a/I a) a := by
    have H := shapeScore_inv_comp hp hq he ha (pen_deriv hy ha)
    rw [show I a = -(trigamma (Q a+p)-trigamma (Q a)) by simp [I]] 
    simpa only [div_neg, neg_div, neg_neg] using H
  apply deriv2_neg_of_calculation (score := S)
  · intro a ha
    have HM := (hasDerivAt_log ha.ne').sub ((hasDerivAt_id a).mul_const (p*avg y))
    have H₁ := ((hQ a ha).const_sub 1).mul (pen_deriv hy ha)
    have H₂ := (neg_logBeta_second_shape_hasDerivAt hp (hq a ha)).comp a (hQ a ha)
    have HD := (HM.add H₁).add H₂
    rw [show (∑' j : ℕ, ((Q a+j)⁻¹-(Q a+p+j)⁻¹)) = penalty y a from he a ha] at HD
    convert HD using 1
    · funext z
      simp only [objective, Function.comp_apply, id_eq, Pi.add_apply, Pi.sub_apply, Pi.mul_apply]
      ring
    · dsimp [S]
      ring
  · intro a ha
    have hd := (((hasDerivAt_inv ha.ne').sub_const (p*avg y)).add
      (((hQ a ha).const_sub 1).mul (pen₁_deriv hy ha)))
    have hval : HasDerivAt S (-(1/a^2)+(1-Q a)*pen₂ y a+(pen₁ y a)^2/I a) a := by
      convert hd using 1 <;> simp [S, Pi.add_apply, Pi.mul_apply, Pi.sub_apply] <;> ring
    refine ⟨_, ?_, hval⟩
    have hI : 0 < I a := sub_pos.mpr
      (trigamma_anti (hq a ha) (add_pos (hq a ha) hp) (lt_add_of_pos_right (Q a) hp))
    have H := curvature_bound hp (hq a ha)
    rw [he a ha] at H
    have hB := pen₂_bound hn hy ha
    have H' := (pen_cauchy_jensen hn hy ha).trans_lt
      (mul_lt_mul_of_pos_left H hB.1)
    have H'' : (pen₁ y a)^2/I a < Q a * pen₂ y a := (div_lt_iff₀ hI).mpr (by
      change (pen₁ y a)^2 < Q a * pen₂ y a * I a
      nlinarith only [H'])
    nlinarith only [H'', hB.2]

/-- With the scale and any positive first beta shape held, the unique
conditional upper shape gives a strictly concave power profile.
Every nonconstant interior sample therefore has one maximizing pair. -/
theorem held_scale_first_shape_unique (hn : 0 < n) {x : Fin n → ℝ} {b p : ℝ}
    (hx : ∀ i, x i ∈ Ioo (0 : ℝ) b) (hp : 0 < p) (hne : ∃ i j, x i ≠ x j) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let L := fun v : ℝ × ℝ ↦ logLik x b p v.1 v.2
    (∃ v ∈ D, {w ∈ D | IsMaxOn L D w} = {v}) ∧
    ∃ Q : ℝ → ℝ,
      (∀ a > 0, Q a ∈ Ioi (0 : ℝ) ∧
        IsMaxOn (fun q ↦ L (q,a)) (Ioi 0) (Q a) ∧
        ∀ q > 0, IsMaxOn (fun q ↦ L (q,a)) (Ioi 0) q → q = Q a) ∧
      StrictConcaveOn ℝ (Ioi (0 : ℝ)) (fun a ↦ L (Q a,a)) := by
  intro D L
  let y (i : Fin n) := log (b / x i)
  have hy (i : Fin n) : 0 < y i := log_pos ((one_lt_div (hx i).1).mpr (hx i).2)
  have hb : 0 < b := (hx ⟨0, hn⟩).1.trans (hx ⟨0, hn⟩).2
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hchart (v : ℝ × ℝ) :
      L v = (n : ℝ) * objective y p v - ∑ i, log (x i) :=
    chart_identity hn hb (fun i ↦ (hx i).1) v
  have hcmp (v w : ℝ × ℝ) :
      L v ≤ L w ↔ objective y p v ≤ objective y p w := by
    rw [hchart, hchart, sub_le_sub_iff_right, mul_le_mul_iff_right₀ hN]
  have hslice (a : ℝ) (ha : 0 < a) :
      ∃ q > 0, IsMaxOn (fun q' ↦ L (q',a)) (Ioi 0) q := by
    let K := {v ∈ D | L (1,a) ≤ L v} ∩ {v : ℝ × ℝ | v.2 = a}
    have hK : IsCompact K :=
      IsCompact.inter_right
        (GBHeldScaleShape1.held_scale_shape1_compact_superlevels hn hx hp hne (L (1,a)))
        (isClosed_eq continuous_snd continuous_const)
    let T := Prod.fst '' K
    have hT : IsCompact T := hK.image continuous_fst
    have h1K : ((1 : ℝ),a) ∈ K := ⟨⟨⟨zero_lt_one,ha⟩,le_rfl⟩,rfl⟩
    have hcont : ContinuousOn (fun q ↦ L (q,a)) T := by
      intro q hq
      have hq' : 0 < q := by
        obtain ⟨w, hw, rfl⟩ := hq
        exact hw.1.1.1
      have H := objective_shape_derivative y hp hq' a
      have H' := (H.const_mul (n : ℝ)).sub_const (∑ i, log (x i))
      exact (H'.continuousAt.congr (Eventually.of_forall fun u ↦ (hchart (u,a)).symm)).continuousWithinAt
    have h1 : (1 : ℝ) ∈ T := ⟨(1,a),h1K,rfl⟩
    obtain ⟨q, hq, hm⟩ := hT.exists_isMaxOn ⟨1,h1⟩ hcont
    obtain ⟨w, hw, rfl⟩ := hq
    refine ⟨w.1, hw.1.1.1, fun u hu ↦ ?_⟩
    by_cases hU : L (1,a) ≤ L (u,a)
    · exact hm ⟨(u,a), ⟨⟨⟨hu,ha⟩,hU⟩,rfl⟩, rfl⟩
    · exact (le_of_not_ge hU).trans (hm h1)
  let Q (a : ℝ) := if ha : 0 < a then (hslice a ha).choose else 1
  have hQ (a : ℝ) (ha : 0 < a) :
      0 < Q a ∧ IsMaxOn (fun q ↦ L (q,a)) (Ioi 0) (Q a) := by
    simpa only [Q, dif_pos ha] using (hslice a ha).choose_spec
  have hroot {a q : ℝ} (hq : 0 < q)
      (hm : IsMaxOn (fun q ↦ L (q,a)) (Ioi 0) q) : shapeScore p q = penalty y a := by
    have H : IsMaxOn (fun q ↦ objective y p (q,a)) (Ioi 0) q :=
      fun u hu ↦ (hcmp (u,a) (q,a)).mp (hm hu)
    exact sub_eq_zero.mp ((H.isLocalMax (Ioi_mem_nhds hq)).hasDerivAt_eq_zero
      (objective_shape_derivative y hp hq a))
  have hqu (a : ℝ) (ha : 0 < a) (q : ℝ) (hq : 0 < q)
      (hm : IsMaxOn (fun q ↦ L (q,a)) (Ioi 0) q) : q = Q a :=
    (shapeScore_lt hp).injOn hq (hQ a ha).1
      ((hroot hq hm).trans (hroot (hQ a ha).1 (hQ a ha).2).symm)
  have hprofile := power_profile_strictConcave hn hy hp (fun a ha ↦ (hQ a ha).1)
    (fun a ha ↦ hroot (hQ a ha).1 (hQ a ha).2)
  have hprof : StrictConcaveOn ℝ (Ioi (0 : ℝ)) (fun a ↦ L (Q a,a)) := by
    simp_rw [hchart]
    refine ⟨convex_Ioi _, ?_⟩
    intro u hu v hv huv c d hc hd hcd
    have H := hprofile.2 hu hv huv hc hd hcd
    simp only [smul_eq_mul] at H ⊢
    nlinarith only [mul_lt_mul_of_pos_left H hN, congrArg (fun t : ℝ ↦ t * (∑ i, log (x i))) hcd]
  refine ⟨?_, Q, fun a ha ↦ ⟨(hQ a ha).1, (hQ a ha).2, hqu a ha⟩, hprof⟩
  obtain ⟨v, hv, hm⟩ := (GBHeldScaleShape1.held_scale_shape1_criterion hn hx hp).mpr hne
  refine ⟨v, hv, Set.ext fun w ↦ ⟨?_, ?_⟩⟩
  · rintro ⟨hw, hwm⟩
    have hjoin (z : ℝ × ℝ) (hz : z ∈ D) (hzm : IsMaxOn L D z) :
        z.1 = Q z.2 ∧ IsMaxOn (fun a ↦ L (Q a,a)) (Ioi 0) z.2 := by
      have hzq : z.1 = Q z.2 :=
        hqu z.2 hz.2 z.1 hz.1 (fun u hu ↦ hzm (a := (u,z.2)) ⟨hu,hz.2⟩)
      refine ⟨hzq, fun a ha ↦ ?_⟩
      have H := hzm (a := (Q a,a)) ⟨(hQ a ha).1,ha⟩
      change L (Q a,a) ≤ L (Q z.2,z.2)
      rw [← hzq]
      exact H
    have he := hprof.eq_of_isMaxOn (hjoin w hw hwm).2 (hjoin v hv hm).2 hw.2 hv.2
    exact Set.mem_singleton_iff.mpr (Prod.ext
      ((hjoin w hw hwm).1.trans ((congrArg Q he).trans (hjoin v hv hm).1.symm)) he)
  · intro hw
    have he : w = v := hw
    subst w
    exact ⟨hv,hm⟩

end UnivariateML.MC2GeneralizedBeta
end
