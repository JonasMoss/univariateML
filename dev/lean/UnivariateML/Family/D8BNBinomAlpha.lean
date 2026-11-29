module

public import UnivariateML.Family.D7BNBinom
public import UnivariateML.Family.TiesBNBinom
import Mathlib.Analysis.SpecialFunctions.Gamma.BohrMollerup
import Mathlib.Analysis.SpecialFunctions.Gamma.Beta
import Mathlib.Analysis.Calculus.Deriv.MeanValue
import Mathlib.Tactic.FunProp
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.FieldSimp

set_option linter.style.header false

/-!
## Deviations

This module treats the binary case and the two-observation tie.
The golden histogram is a separate comparison.
-/

@[expose] public section

open Real Set Filter
open scoped Topology BigOperators

namespace UnivariateML.D8BNBinomAlpha

open Base8bBNBinom

private noncomputable def summand (a : ℝ) (j : ℕ) (t : ℝ) :=
  log (1 + t^2/((a+j)*(a+j+2*t)))

private noncomputable def coord (a t : ℝ) := log (t^2/(a+2*t))

private theorem gammaMass_pos (k : ℕ) {r a b : ℝ}
    (hr : 0 < r) (ha : 0 < a) (hb : 0 < b) : 0 < gammaMass k r a b := by
  unfold gammaMass
  exact mul_pos (by positivity) (Finset.prod_pos fun _ _ ↦ by positivity)

private theorem sum_limit {a t : ℝ} (ha : 0 < a) (ht : 0 < t) :
    Tendsto (fun n : ℕ ↦ ∑ j ∈ Finset.range (n+1), summand a j t) atTop
      (𝓝 (-log (gammaMass 0 t a t))) := by
  have hΓ (z : ℝ) (hz : 0 < z) := Gamma_pos_of_pos hz
  have hd : 0 < Gamma (a+t)*Gamma (a+t) :=
    mul_pos (hΓ _ (by positivity)) (hΓ _ (by positivity))
  have H := ((GammaSeq_tendsto_Gamma a).mul (GammaSeq_tendsto_Gamma (a+t+t))).div
    ((GammaSeq_tendsto_Gamma (a+t)).mul (GammaSeq_tendsto_Gamma (a+t))) hd.ne'
  have H' : Tendsto (fun n : ℕ ↦ ∏ j ∈ Finset.range (n+1),
      (1 + t^2/((a+(j : ℝ))*(a+t+t+(j : ℝ))))) atTop
      (𝓝 (Gamma a * Gamma (a+t+t) / (Gamma (a+t)*Gamma (a+t)))) := by
    apply H.congr'
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
    have hprod (z : ℝ) (hz : 0 < z) :
        0 < ∏ j ∈ Finset.range (n+1), (z+(j : ℝ)) :=
      Finset.prod_pos fun j _ ↦ by positivity
    have he (j : ℕ) :
        1 + t^2/((a+j)*(a+t+t+j)) =
          ((a+t+j)*(a+t+j))/((a+j)*(a+t+t+j)) := by
      field_simp
      ring
    simp only [Pi.div_apply]
    simp_rw [he, Finset.prod_div_distrib, Finset.prod_mul_distrib, GammaSeq]
    have hp : (n : ℝ)^a * (n : ℝ)^(a+t+t) = (n : ℝ)^(a+t) * (n : ℝ)^(a+t) := by
      rw [← rpow_add hn', ← rpow_add hn']
      congr 1
      ring
    field_simp [(hprod a ha).ne', (hprod (a+t+t) (by positivity)).ne',
      (hprod (a+t) (by positivity)).ne']
    simpa only [pow_two] using hp
  have hm : Gamma a * Gamma (a+t+t) / (Gamma (a+t)*Gamma (a+t)) =
      (gammaMass 0 t a t)⁻¹ := by simp [gammaMass, inv_div, add_assoc, add_comm, add_left_comm]
  rw [hm] at H'
  have Hp := H'.log (inv_ne_zero (gammaMass_pos 0 ht ha ht).ne')
  rw [log_inv] at Hp
  apply Hp.congr'
  filter_upwards with n
  rw [log_prod (s := Finset.range (n+1)) (fun j _ ↦
    (show 0 < 1+t^2/((a+(j : ℝ))*(a+t+t+(j : ℝ))) by positivity).ne')]
  apply Finset.sum_congr rfl
  intro j _
  unfold summand
  rw [show a + t + t + (j : ℝ) = a + (j : ℝ) + 2*t by ring]

private theorem weighted_summand_gap {a x y z : ℝ} (ha : 0 < a)
    (hx : 0 < x) (hxy : x < y) (hyz : y < z) (j : ℕ) :
    0 < (coord a z-coord a y)*summand a j x +
      (coord a y-coord a x)*summand a j z -
      (coord a z-coord a x)*summand a j y := by
  let g := summand a j
  let h := coord a
  have hy := hx.trans hxy
  have hc : 0 < a + (j : ℝ) := by positivity
  have H := D7BNBinom.diagonal_summand_score ha hc
  dsimp only at H
  have hd (t : ℝ) (ht : 0 < t) : 0 < deriv h t := (H.1 t ht).1
  have hg : DifferentiableOn ℝ g (Ioi 0) := by
    intro t ht
    have ht' : 0 < t := ht
    unfold g summand
    fun_prop (disch := positivity)
  have hh : DifferentiableOn ℝ h (Ioi 0) := by
    intro t ht
    have ht' : 0 < t := ht
    unfold h coord
    fun_prop (disch := positivity)
  have hmono : StrictMonoOn h (Ioi 0) :=
    strictMonoOn_of_deriv_pos (convex_Ioi 0) hh.continuousOn
      (by simpa [interior_Ioi] using hd)
  have hl : 0 < h y-h x := sub_pos.mpr (hmono hx hy hxy)
  have hr : 0 < h z-h y := sub_pos.mpr (hmono hy (hy.trans hyz) hyz)
  have sec {u v : ℝ} (hu : 0 < u) (huv : u < v) :
      ∃ c ∈ Ioo u v, (g v-g u)/(h v-h u) = deriv g c / deriv h c := by
    have hsub : Icc u v ⊆ Ioi (0 : ℝ) := fun t ht ↦ hu.trans_le ht.1
    obtain ⟨c,hc',he⟩ := exists_ratio_deriv_eq_ratio_slope g huv
      (hg.continuousOn.mono hsub) (hg.mono (Ioo_subset_Icc_self.trans hsub)) h
      (hh.continuousOn.mono hsub) (hh.mono (Ioo_subset_Icc_self.trans hsub))
    have hd' := hd c (hu.trans hc'.1)
    exact ⟨c,hc', (div_eq_div_iff (sub_pos.mpr (hmono hu (hu.trans huv) huv)).ne'
      hd'.ne').mpr (by linarith only [he])⟩
  obtain ⟨u,hu,he₁⟩ := sec hx hxy
  obtain ⟨v,hv,he₂⟩ := sec hy hyz
  have hs : (g y-g x)/(h y-h x) < (g z-g y)/(h z-h y) := by
    rw [he₁, he₂]
    have hu' := hx.trans hu.1
    have hv' := hy.trans hv.1
    have he (t : ℝ) (ht : 0 < t) :
        deriv g t / deriv h t = t/(a+j+t)*(t/(a+j+2*t))*((a+2*t)/(a+t)) :=
      (H.1 t ht).2
    rw [he u hu', he v hv']
    exact H.2 hu' hv' (hu.2.trans hv.1)
  have hs' := (div_lt_div_iff₀ hl hr).mp hs
  change 0 < (h z-h y)*g x+(h y-h x)*g z-(h z-h x)*g y
  nlinarith only [hs']

private theorem weighted_mass_gap {a x y z : ℝ} (ha : 0 < a)
    (hx : 0 < x) (hxy : x < y) (hyz : y < z) :
    0 < (coord a z-coord a y)*(-log (gammaMass 0 x a x)) +
      (coord a y-coord a x)*(-log (gammaMass 0 z a z)) -
      (coord a z-coord a x)*(-log (gammaMass 0 y a y)) := by
  let A := coord a z-coord a y
  let B := coord a y-coord a x
  let C := coord a z-coord a x
  let F j := A*summand a j x+B*summand a j z-C*summand a j y
  have hF j : 0 < F j := weighted_summand_gap ha hx hxy hyz j
  have H : Tendsto (fun n : ℕ ↦ ∑ j ∈ Finset.range (n+1), F j) atTop
      (𝓝 (A*(-log (gammaMass 0 x a x)) + B*(-log (gammaMass 0 z a z)) -
        C*(-log (gammaMass 0 y a y)))) := by
    simpa only [F, Finset.sum_sub_distrib, Finset.sum_add_distrib, Finset.mul_sum] using
      (((sum_limit ha hx).const_mul A).add ((sum_limit ha (hx.trans (hxy.trans hyz))).const_mul B)).sub
        ((sum_limit ha (hx.trans hxy)).const_mul C)
  apply (hF 0).trans_le
  apply ge_of_tendsto H
  filter_upwards with n
  exact Finset.single_le_sum (fun j _ ↦ (hF j).le) (Finset.mem_range.mpr (by omega))

private theorem first_terms_le {a t : ℝ} (ha : 0 < a) (ht : 0 < t)
    (m : ℕ) :
    ∑ j ∈ Finset.range m, summand a j t ≤ -log (gammaMass 0 t a t) := by
  apply ge_of_tendsto (sum_limit ha ht)
  filter_upwards [eventually_ge_atTop m] with n hn
  exact Finset.sum_le_sum_of_subset_of_nonneg
    (Finset.range_mono (hn.trans (Nat.le_succ n))) fun j _ _ ↦
      Real.log_nonneg (le_add_of_nonneg_right (by positivity))

private theorem diagonal_one {a t : ℝ} :
    gammaMass 1 t a t = gammaMass 0 t a t * (t^2/(a+2*t)) := by
  simp [gammaMass, pow_two, two_mul, add_assoc]

private theorem zero_mul_bound {a t : ℝ} (ha : 0 < a) (ht : 0 < t) (m : ℕ) :
    gammaMass 0 t a t *
      (∏ j ∈ Finset.range m, (1 + t^2/((a+j)*(a+j+2*t)))) ≤ 1 := by
  have hm := first_terms_le ha ht m
  have hP (j : ℕ) : 0 < 1 + t^2/((a+j)*(a+j+2*t)) := by positivity
  have hprod := Finset.prod_pos fun j (_ : j ∈ Finset.range m) ↦ hP j
  apply (log_le_log_iff (mul_pos (gammaMass_pos 0 ht ha ht) hprod) one_pos).mp
  rw [log_one, log_mul (gammaMass_pos 0 ht ha ht).ne' hprod.ne',
    log_prod (fun j _ ↦ (hP j).ne')]
  unfold summand at hm
  linarith only [hm]

private theorem diagonal_binary_limits {a : ℝ} (ha : 0 < a) :
    Tendsto (fun t ↦ gammaMass 1 t a t) (𝓝[>] 0) (𝓝 0) ∧
    Tendsto (fun t ↦ gammaMass 0 t a t) atTop (𝓝 0) ∧
    Tendsto (fun t ↦ gammaMass 1 t a t) atTop (𝓝 0) := by
  have hzero {t : ℝ} (ht : 0 < t) : gammaMass 0 t a t ≤ 1 := by
    simpa using zero_mul_bound ha ht 0
  have hsmall : Tendsto (fun t : ℝ ↦ t^2/(a+2*t)) (𝓝[>] 0) (𝓝 0) := by
    have hh : ContinuousAt (fun t : ℝ ↦ t^2/(a+2*t)) 0 := by
      fun_prop (disch := positivity)
    have H : Tendsto (fun t : ℝ ↦ t^2/(a+2*t)) (𝓝[>] 0)
        (𝓝 ((0 : ℝ)^2/(a+2*0))) := hh.continuousWithinAt
    simpa using H
  have htail {t : ℝ} (ht : 0 < t) (hT : a+1 ≤ t) :
      gammaMass 0 t a t ≤ 9*a*(a+1)/t^2 := by
    let f (c : ℝ) := 1 + t^2/(c*(c+2*t))
    have hle {c : ℝ} (hc : 0 < c) (hct : c ≤ t) : t/(3*c) ≤ f c := by
      have hdiv := (div_le_div_iff₀ (show 0 < 3*c by positivity)
        (show 0 < c*(c+2*t) by positivity)).mpr
        (show t*(c*(c+2*t)) ≤ t^2*(3*c) by
          nlinarith only [mul_nonneg (mul_nonneg ht.le hc.le) (sub_nonneg.mpr hct)])
      exact hdiv.trans (le_add_of_nonneg_left zero_le_one)
    have hB : gammaMass 0 t a t * (f a*f (a+1)) ≤ 1 := by
      simpa [f, Finset.prod_range_succ, add_assoc] using zero_mul_bound ha ht 2
    have hP := mul_le_mul (hle ha (by linarith)) (hle (by positivity : 0 < a+1) hT)
      (by positivity : 0 ≤ t/(3*(a+1))) (show 0 ≤ f a by unfold f; positivity)
    have hM := (mul_le_mul_of_nonneg_left hP (gammaMass_pos 0 ht ha ht).le).trans hB
    apply (le_div_iff₀ (sq_pos_of_pos ht)).mpr
    have he : (t/(3*a))*(t/(3*(a+1))) = t^2/(9*a*(a+1)) := by
      field_simp [ha.ne', (show 0 < a+1 by positivity).ne'] <;> ring
    rw [he, ← mul_div_assoc, div_le_iff₀ (by positivity)] at hM
    simpa using hM
  have htop : Tendsto (fun t : ℝ ↦ t⁻¹) atTop (𝓝 0) := tendsto_inv_atTop_zero
  refine ⟨?_, ?_, ?_⟩
  · apply squeeze_zero' _ _ hsmall
    · filter_upwards [self_mem_nhdsWithin (a := (0 : ℝ)) (s := Ioi 0)] with t ht
      exact (gammaMass_pos 1 ht ha ht).le
    · filter_upwards [self_mem_nhdsWithin (a := (0 : ℝ)) (s := Ioi 0)] with t ht
      rw [diagonal_one]
      exact mul_le_of_le_one_left (div_nonneg (sq_nonneg _) (by linarith [show 0 < t from ht])) (hzero ht)
  · apply squeeze_zero' _ _ (show Tendsto (fun t : ℝ ↦ 9*a*(a+1)/t^2) atTop (𝓝 0) by
      simpa [div_eq_mul_inv, inv_pow] using (htop.pow 2).const_mul (9*a*(a+1)))
    · filter_upwards [eventually_gt_atTop (0 : ℝ)] with t ht
      exact (gammaMass_pos 0 ht ha ht).le
    · filter_upwards [eventually_gt_atTop (0 : ℝ), eventually_ge_atTop (a+1)] with t ht hT
      exact htail ht hT
  · apply squeeze_zero' _ _ (show Tendsto (fun t : ℝ ↦ (9*a*(a+1)/2)/t) atTop (𝓝 0) by
      simpa only [div_eq_mul_inv, mul_zero] using htop.const_mul (9*a*(a+1)/2))
    · filter_upwards [eventually_gt_atTop (0 : ℝ)] with t ht
      exact (gammaMass_pos 1 ht ha ht).le
    · filter_upwards [eventually_gt_atTop (0 : ℝ), eventually_ge_atTop (a+1)] with t ht hT
      rw [diagonal_one]
      calc
        _ ≤ (9*a*(a+1)/t^2)*(t^2/(a+2*t)) :=
          mul_le_mul_of_nonneg_right (htail ht hT) (by positivity)
        _ = (9*a*(a+1))/(a+2*t) := by
          field_simp [ht.ne', (show 0 < a+2*t by positivity).ne']
        _ ≤ (9*a*(a+1)/2)/t := by
          rw [div_div]
          exact div_le_div_of_nonneg_left (by positivity) (by positivity) (by linarith)

private theorem gamma_continuous_at_pos {z : ℝ} (hz : 0 < z) :
    ContinuousAt Gamma z :=
  (differentiableAt_Gamma (fun j ↦ by
    have : (0 : ℝ) ≤ j := Nat.cast_nonneg _
    linarith)).continuousAt

private theorem diagonal_zero_continuous {a t : ℝ} (ha : 0 < a) (ht : 0 ≤ t) :
    ContinuousAt (fun s ↦ gammaMass 0 s a s) t := by
  have h1 : ContinuousAt (fun s : ℝ ↦ Gamma (a+s)) t :=
    (gamma_continuous_at_pos (show 0 < a+t by positivity)).comp
      ((continuous_const.add continuous_id).continuousAt)
  have hinner : ContinuousAt (fun s : ℝ ↦ a+s+s) t := by fun_prop
  have h2 : ContinuousAt (fun s : ℝ ↦ Gamma (a+s+s)) t :=
    (gamma_continuous_at_pos (show 0 < a+t+t by positivity)).comp
      (f := fun s : ℝ ↦ a+s+s) hinner
  simp only [gammaMass, Finset.range_zero, Finset.prod_empty, mul_one]
  exact (h1.mul h1).div (continuousAt_const.mul h2)
    (mul_ne_zero (Gamma_pos_of_pos ha).ne' (Gamma_pos_of_pos (by positivity)).ne')

private theorem binary_attains_diagonal {n : ℕ} (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ 1) (hpos : ∃ i, 0 < x i) {a : ℝ} (ha : 0 < a) :
    ∃ t > 0, IsMaxOn (fun t ↦ ∏ i, gammaMass (x i) t a t) (Ioi 0) t := by
  let L (t : ℝ) := ∏ i, gammaMass (x i) t a t
  have h₁ : 0 < L 1 := Finset.prod_pos fun i _ ↦ gammaMass_pos (x i) one_pos ha one_pos
  have h0 := diagonal_zero_continuous ha (le_refl (0 : ℝ))
  have ht0 : Tendsto L (𝓝[>] 0) (𝓝 0) := by
    have H (i : Fin n) : Tendsto (fun t ↦ gammaMass (x i) t a t) (𝓝[>] 0)
        (𝓝 (if x i = 0 then gammaMass 0 0 a 0 else 0)) := by
      obtain hi | hi : x i = 0 ∨ x i = 1 := by have := hx i; omega
      · simpa [hi] using (show Tendsto (fun t ↦ gammaMass 0 t a t) (𝓝[>] 0)
          (𝓝 (gammaMass 0 0 a 0)) from h0.continuousWithinAt)
      · simpa [hi] using (diagonal_binary_limits ha).1
    obtain ⟨i,hi⟩ := hpos
    have hprod : (∏ j, if x j = 0 then gammaMass 0 0 a 0 else 0) = 0 :=
      Finset.prod_eq_zero (Finset.mem_univ i) (ite_eq_right hi.ne')
    simpa only [L,hprod] using tendsto_finsetProd Finset.univ (fun i _ ↦ H i)
  have htTop : Tendsto L atTop (𝓝 0) := by
    have H (i : Fin n) : Tendsto (fun t ↦ gammaMass (x i) t a t) atTop (𝓝 0) := by
      obtain hi | hi : x i = 0 ∨ x i = 1 := by have := hx i; omega
      · simpa [hi] using (diagonal_binary_limits ha).2.1
      · simpa [hi] using (diagonal_binary_limits ha).2.2
    obtain ⟨i,_⟩ := hpos
    have hprod : (∏ _ : Fin n, (0 : ℝ)) = 0 := Finset.prod_eq_zero (Finset.mem_univ i) rfl
    simpa only [L,hprod] using tendsto_finsetProd Finset.univ (fun i _ ↦ H i)
  obtain ⟨l,hl,hlo⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp (ht0.eventually (gt_mem_nhds h₁))
  obtain ⟨u,hu⟩ := eventually_atTop.mp (htTop.eventually (gt_mem_nhds h₁))
  let l' := min l 1
  let u' := max u 1
  have hl' : 0 < l' := lt_min hl one_pos
  have h1 : (1 : ℝ) ∈ Icc l' u' := ⟨min_le_right _ _, le_max_right _ _⟩
  have hc : ContinuousOn L (Icc l' u') := by
    intro t ht
    have ht' := hl'.trans_le ht.1
    have H (i : Fin n) : ContinuousAt (fun t ↦ gammaMass (x i) t a t) t := by
      obtain hi | hi : x i = 0 ∨ x i = 1 := by have := hx i; omega
      · simpa [hi] using diagonal_zero_continuous ha ht'.le
      · simp only [hi, diagonal_one]
        exact (diagonal_zero_continuous ha ht'.le).mul (by fun_prop (disch := positivity))
    exact (show ContinuousAt L t from tendsto_finsetProd Finset.univ
      (fun i _ ↦ H i)).continuousWithinAt
  obtain ⟨t,ht,hM⟩ := isCompact_Icc.exists_isMaxOn ⟨1,h1⟩ hc
  refine ⟨t,hl'.trans_le ht.1,fun s hs ↦ ?_⟩
  by_cases hS : s ∈ Icc l' u'
  · exact hM hS
  · apply le_trans _ (hM h1)
    by_cases hsl : s < l'
    · exact (hlo ⟨hs,hsl.trans_le (min_le_left _ _)⟩).le
    · have hsu : u' < s := lt_of_not_ge fun h ↦ hS ⟨le_of_not_gt hsl,h⟩
      exact (hu s ((le_max_left _ _).trans hsu.le)).le

/-- Positive binary samples have a unique held-alpha maximizer, on the
size-beta seam. The all-zero sample has no finite maximizer. -/
theorem binary_maximizers {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ)
    (hx : ∀ i, x i ≤ 1) {a : ℝ} (ha : 0 < a) :
    let D : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
    let L := fun q : ℝ × ℝ ↦ ∏ i, gammaMass (x i) q.1 a q.2
    ((∀ i, x i = 0) → ¬ ∃ q ∈ D, IsMaxOn L D q) ∧
    ((∃ i, 0 < x i) → ∃ t > 0, ∀ q ∈ D, IsMaxOn L D q ↔ q = (t,t)) := by
  intro D L
  constructor
  · rintro hz ⟨q,hq,hM⟩
    have hp : ∀ t > 0, gammaMass 0 t a t < 1 := by
      intro t ht
      have H := zero_mul_bound ha ht 1
      have hf : 1 < 1+t^2/(a*(a+2*t)) := lt_add_of_pos_right _ (by positivity)
      have hg := mul_lt_mul_of_pos_left hf (gammaMass_pos 0 ht ha ht)
      have H' : gammaMass 0 t a t * (1+t^2/(a*(a+2*t))) ≤ 1 := by
        simpa [Finset.prod_range_succ] using H
      simpa using hg.trans_le H'
    have htend : Tendsto (fun t ↦ L (t,t)) (𝓝[>] 0) (𝓝 1) := by
      have H := diagonal_zero_continuous ha (le_refl (0 : ℝ))
      have H' : Tendsto (fun t ↦ gammaMass 0 t a t) (𝓝[>] 0) (𝓝 1) := by
        simpa [gammaMass, (Gamma_pos_of_pos ha).ne'] using
          (show Tendsto (fun t ↦ gammaMass 0 t a t) (𝓝[>] 0)
            (𝓝 (gammaMass 0 0 a 0)) from H.continuousWithinAt)
      simpa [L,hz] using H'.pow n
    have hseam : q.1 = q.2 := by
      by_contra hne
      obtain ⟨t,ht,_,hstrict⟩ := held_alpha_binary_diagonal hn x hx ha hq.1 hq.2 hne
      exact hstrict.not_ge (hM (a := (t,t)) ⟨ht,ht⟩)
    have hL : L q < 1 := by
      have hq' : q = (q.1,q.1) := Prod.ext rfl hseam.symm
      rw [hq']
      simpa [L,hz] using pow_lt_one₀ (gammaMass_pos 0 hq.1 ha hq.1).le
        (hp q.1 hq.1) hn.ne'
    exact hL.not_ge (le_of_tendsto htend <| by
      filter_upwards [self_mem_nhdsWithin (a := (0 : ℝ)) (s := Ioi 0)] with t ht
      exact hM (a := (t,t)) ⟨ht,ht⟩)
  intro hpos
  have seam {q : ℝ × ℝ} (hq : q ∈ D) (hM : IsMaxOn L D q) : q.1 = q.2 := by
    by_contra hnq
    obtain ⟨t,ht,_,hstrict⟩ := held_alpha_binary_diagonal hn x hx ha hq.1 hq.2 hnq
    exact hstrict.not_ge (hM (a := (t,t)) ⟨ht,ht⟩)
  obtain ⟨u,hu,hU⟩ := binary_attains_diagonal x hx hpos ha
  let q : ℝ × ℝ := (u,u)
  have hq : q ∈ D := ⟨hu,hu⟩
  have hM' : IsMaxOn L D q := by
    intro p hp
    by_cases he : p.1 = p.2
    · have hp' : p = (p.1,p.1) := Prod.ext rfl he.symm
      rw [hp']
      exact hU hp.1
    · obtain ⟨t,ht,_,hstrict⟩ := held_alpha_binary_diagonal hn x hx ha hp.1 hp.2 he
      exact hstrict.le.trans (hU ht)
  have hq' : q = (q.1,q.1) := rfl
  refine ⟨q.1,hq.1,fun p hp ↦ ⟨fun hP ↦ ?_, fun h ↦ h.trans hq'.symm ▸ hM'⟩⟩
  have hdiag {s : ℝ} (hs : 0 < s) :
      log (L (s,s)) = n * log (gammaMass 0 s a s) + (∑ i, (x i : ℝ))*coord a s := by
    change log (∏ i, gammaMass (x i) s a s) = _
    rw [log_prod (fun i _ ↦ (gammaMass_pos (x i) hs ha hs).ne')]
    have H (i : Fin n) :
        log (gammaMass (x i) s a s) = log (gammaMass 0 s a s) + (x i : ℝ)*coord a s := by
      obtain hi | hi : x i = 0 ∨ x i = 1 := by have := hx i; omega
      · simp [hi]
      · rw [hi]
        rw [diagonal_one, log_mul (gammaMass_pos 0 hs ha hs).ne' (by positivity)]
        simp [coord]
    simp_rw [H, Finset.sum_add_distrib]
    rw [← Finset.sum_mul]
    simp
  have no_two {u v : ℝ} (hu : 0 < u) (hv : 0 < v) (huv : u < v)
      (hU : IsMaxOn L D (u,u)) (hV : IsMaxOn L D (v,v)) : False := by
    let t := (u+v)/2
    have hut : u < t := by dsimp [t]; linarith
    have htv : t < v := by dsimp [t]; linarith
    have ht := hu.trans hut
    have hEq : L (u,u) = L (v,v) := le_antisymm (hV (a := (u,u)) ⟨hu,hu⟩)
      (hU (a := (v,v)) ⟨hv,hv⟩)
    have hLe := log_le_log (show 0 < L (t,t) from Finset.prod_pos
      (fun i _ ↦ gammaMass_pos (x i) ht ha ht)) (hU (a := (t,t)) ⟨ht,ht⟩)
    have hLog := congrArg log hEq
    rw [hdiag hu, hdiag hv] at hLog
    rw [hdiag ht, hdiag hu] at hLe
    have hgap := mul_pos (Nat.cast_pos.mpr hn)
      (weighted_mass_gap ha hu hut htv)
    have hcoords := D7BNBinom.diagonal_summand_score ha ha
    have hh : DifferentiableOn ℝ (coord a) (Ioi 0) := by
      intro s hs
      have hs' : 0 < s := hs
      unfold coord
      fun_prop (disch := positivity)
    have hmono : StrictMonoOn (coord a) (Ioi 0) :=
      strictMonoOn_of_deriv_pos (convex_Ioi 0) hh.continuousOn (by
        rw [interior_Ioi]
        exact fun s hs ↦ (hcoords.1 s hs).1)
    have hbad := mul_nonneg (sub_nonneg.mpr (hmono hu hv huv).le) (sub_nonneg.mpr hLe)
    have hid := congrArg (fun z : ℝ ↦ (coord a t-coord a u) * z) hLog
    nlinarith only [hgap, hbad, hid]
  have hp' : p = (p.1,p.1) := Prod.ext rfl (seam hp hP).symm
  rw [hp']
  rcases lt_trichotomy p.1 q.1 with h | h | h
  · exact False.elim (no_two hp.1 hq.1 h (hp' ▸ hP) (hq' ▸ hM'))
  · rw [h]
  · exact False.elim (no_two hq.1 hp.1 h (hq' ▸ hM') (hp' ▸ hP))

/-- The held-alpha golden witness has an exact rational mass at every cell. -/
theorem golden_witness_mass (k : ℕ) :
    gammaMass k 1 2 5 = 60 / ((5+(k : ℝ))*(6+k)*(7+k)) := by
  induction k with
  | zero =>
    norm_num [gammaMass, show Gamma (7 : ℝ) = 720 by norm_num [Nat.factorial],
      show Gamma (8 : ℝ) = 5040 by norm_num [Nat.factorial], show Gamma (3 : ℝ) = 2 by simp]
  | succ k ih =>
    have h : gammaMass (k+1) 1 2 5 =
        gammaMass k 1 2 5 * ((5+(k : ℝ))/(8+k)) := by
      simp only [gammaMass, Finset.prod_range_succ]
      rw [mul_assoc]
      congr 1
      have hk : (0 : ℝ) ≤ k := Nat.cast_nonneg _
      field_simp [show (1 : ℝ)+(k : ℝ) ≠ 0 by positivity,
        show (k : ℝ)+1 ≠ 0 by positivity, show (8 : ℝ)+(k : ℝ) ≠ 0 by positivity]
      ring
    rw [h, ih]
    push_cast
    have hk : (0 : ℝ) ≤ k := Nat.cast_nonneg _
    field_simp
    ring

/-- Binary uniqueness and the exact two-observation failure of general
label uniqueness at held alpha. -/
theorem binary_and_two_count_tie :
    (∀ {n : ℕ} (hn : 0 < n) (x : Fin n → ℕ) (hx : ∀ i, x i ≤ 1) {a : ℝ} (ha : 0 < a),
      let D : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
      let L := fun q : ℝ × ℝ ↦ ∏ i, gammaMass (x i) q.1 a q.2
      ((∀ i, x i = 0) → ¬ ∃ q ∈ D, IsMaxOn L D q) ∧
      ((∃ i, 0 < x i) → ∃ t > 0, ∀ q ∈ D, IsMaxOn L D q ↔ q = (t,t))) ∧
    (let mass (r b : ℝ) (k : ℕ) :=
      (Gamma (2 + r) * Gamma (2 + b) * Gamma (r + k) * Gamma (b + k)) /
        (Gamma (2 + r + b + k) * Gamma r * Gamma b * k.factorial)
     let S : Set (ℝ × ℝ) := Ioi 0 ×ˢ Ioi 0
     let f := fun p : ℝ × ℝ ↦ mass p.1 p.2 0 * mass p.1 p.2 200
     ∃ p ∈ S, p.1 ≠ p.2 ∧ IsMaxOn f S p ∧ p.swap ∈ S ∧ IsMaxOn f S p.swap) :=
  ⟨fun hn x hx _ ha ↦ binary_maximizers hn x hx ha, TiesBNBinom.explicit_labeled_global_tie⟩

end UnivariateML.D8BNBinomAlpha
end
