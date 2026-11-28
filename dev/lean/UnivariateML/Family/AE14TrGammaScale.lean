module

public import UnivariateML.Family.AE8TrGamma

import Mathlib.Analysis.Analytic.IsolatedZeros
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic
import Mathlib.NumberTheory.Harmonic.GammaDeriv
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.LinearCombination
import Mathlib.Tactic.NormNum
import Mathlib.Tactic.Positivity
import Mathlib.Tactic.Ring

set_option linter.style.header false

/-! Finiteness of the stationary power list at held scale. -/

@[expose] public section

open Set Filter MeasureTheory Real
open scoped Topology

namespace UnivariateML.AE14TrGammaScale

noncomputable section

private theorem logGamma_analytic {k : ℝ} (hk : 0 < k) :
    AnalyticAt ℝ (log ∘ Real.Gamma) k := by
  have h : AnalyticAt ℂ Complex.Gamma (k : ℂ) := by
    apply Complex.analyticAt_iff_eventually_differentiableAt.mpr
    filter_upwards [Complex.continuous_re.continuousAt (Ioi_mem_nhds
      (show 0 < (k : ℂ).re from hk))] with z hz
    apply Complex.differentiableAt_Gamma
    intro i hi
    have he := congrArg Complex.re hi
    simp only [Complex.neg_re, Complex.natCast_re] at he
    exact (not_lt_of_ge (show z.re ≤ 0 by rw [he]; exact neg_nonpos.mpr (Nat.cast_nonneg i))) hz
  exact h.re_ofReal.log (Gamma_pos_of_pos hk)

private theorem digamma_analytic {k : ℝ} (hk : 0 < k) :
    AnalyticAt ℝ Gamma.digamma k := (logGamma_analytic hk).deriv

private theorem logGamma_step {k : ℝ} (hk : 0 < k) :
    log (Real.Gamma (k + 1)) = log k + log (Real.Gamma k) := by
  rw [Real.Gamma_add_one hk.ne', log_mul hk.ne' (Gamma_pos_of_pos hk).ne']

private theorem digamma_step {k : ℝ} (hk : 0 < k) :
    Gamma.digamma (k + 1) = k⁻¹ + Gamma.digamma k := by
  have h := (logGamma_analytic (show 0 < k + 1 from add_pos hk one_pos)).differentiableAt
    |>.hasDerivAt.comp k ((hasDerivAt_id k).add_const 1)
  have h' := (hasDerivAt_log hk.ne').add (logGamma_analytic hk).differentiableAt.hasDerivAt
  have he : (fun t ↦ log t + (log ∘ Real.Gamma) t) =ᶠ[𝓝 k]
      (log ∘ Real.Gamma) ∘ (fun t ↦ t + 1) :=
    Filter.Eventually.mono (Ioi_mem_nhds hk) (fun _ ht ↦ (logGamma_step ht).symm)
  simpa [Gamma.digamma] using h.unique (h'.congr_of_eventuallyEq he.symm)

private theorem digamma_upper {k : ℝ} (hk : 0 < k) : Gamma.digamma k ≤ log k := by
  have h := convexOn_log_Gamma.deriv_le_slope hk (add_pos hk one_pos) (lt_add_one k)
    (logGamma_analytic hk).differentiableAt
  simpa only [Gamma.digamma, slope_def_field, Function.comp_apply, logGamma_step hk,
    show k + 1 - k = 1 by ring, div_one, add_sub_cancel_right] using h

private theorem digamma_lower {k : ℝ} (hk : 1 < k) : log (k - 1) ≤ Gamma.digamma k := by
  have hk' : 0 < k - 1 := sub_pos.mpr hk
  have h := convexOn_log_Gamma.slope_le_deriv hk' (zero_lt_one.trans hk)
    (sub_lt_self _ one_pos) (logGamma_analytic (zero_lt_one.trans hk)).differentiableAt
  have he := logGamma_step hk'
  rw [sub_add_cancel] at he
  simpa only [Gamma.digamma, slope_def_field, Function.comp_apply,
    show k - (k - 1) = 1 by ring, div_one, he, add_sub_cancel_right] using h

private theorem digamma_one_neg : Gamma.digamma 1 < 0 := by
  have h := (Real.hasDerivAt_Gamma_one.log (by simp)).deriv
  have he : Gamma.digamma 1 = -Real.eulerMascheroniConstant := by
    simpa [Gamma.digamma, Function.comp_def] using h
  rw [he]
  exact neg_neg_of_pos (by linarith [Real.one_half_lt_eulerMascheroniConstant])

private theorem digamma_atTop : Tendsto Gamma.digamma atTop atTop := by
  apply tendsto_atTop.2
  intro b
  filter_upwards [eventually_ge_atTop (exp b + 1)] with k hk
  have h₁ : 1 < k := by linarith [exp_pos b]
  apply (show b ≤ log (k - 1) by
    simpa using log_le_log (exp_pos b) (show exp b ≤ k - 1 by linarith)).trans
  exact digamma_lower h₁

private theorem digamma_atZero : Tendsto Gamma.digamma (𝓝[>] 0) atBot := by
  apply tendsto_atBot.2
  intro b
  filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ)),
    tendsto_log_nhdsGT_zero.eventually (eventually_le_atBot b)] with k hk hb
  exact (digamma_upper hk).trans hb

private theorem digamma_has_zero : ∃ k > 0, Gamma.digamma k = 0 := by
  obtain ⟨b, hb, hbψ⟩ := ((eventually_gt_atTop (1 : ℝ)).and
    (digamma_atTop.eventually (eventually_ge_atTop 0))).exists
  have hcont : ContinuousOn Gamma.digamma (Icc 1 b) :=
    fun k hk ↦ (digamma_analytic (zero_lt_one.trans_le hk.1)).continuousAt.continuousWithinAt
  obtain ⟨k, hk, hz⟩ := intermediate_value_Icc hb.le hcont ⟨digamma_one_neg.le, hbψ⟩
  exact ⟨k, zero_lt_one.trans_le hk.1, hz⟩

private theorem finite_compact_zeros {f : ℝ → ℝ} (hf : AnalyticOnNhd ℝ f (Ioi 0))
    (h : ∃ k > 0, f k ≠ 0) {a b : ℝ} (ha : 0 < a) :
    ((Icc a b) ∩ {k | f k = 0}).Finite := by
  let Z := {k | f k = 0}
  have hsub : Icc a b ⊆ Ioi 0 := fun _ hk ↦ ha.trans_le hk.1
  have hc : IsClosed ((Icc a b) ∩ Z) :=
    (hf.continuousOn.mono hsub).preimage_isClosed_of_isClosed isClosed_Icc isClosed_singleton
  have hZ : Zᶜ ∈ codiscreteWithin (Ioi (0 : ℝ)) := by
    rcases hf.eqOn_zero_or_eventually_ne_zero_of_preconnected (convex_Ioi _).isPreconnected with hz | hz
    · obtain ⟨k, hk, hne⟩ := h
      exact (hne (hz hk)).elim
    · exact hz
  have hd := isDiscrete_of_codiscreteWithin hZ
  exact (isCompact_Icc.of_isClosed_subset hc inter_subset_left).finite
    (hd.mono (fun k hk ↦ ⟨hk.2, hsub hk.1⟩))

private def moment {n : ℕ} (z : Fin n → ℝ) (p : ℝ) : ℝ :=
  Gamma.avg (fun i ↦ z i * exp (p * z i))

private def negativeMoment {n : ℕ} (z : Fin n → ℝ) (p : ℝ) : ℝ :=
  Gamma.avg (fun i ↦ if z i < 0 then -z i * exp (p * z i) else 0)

private theorem negativeMoment_le {n : ℕ} (z : Fin n → ℝ) {p : ℝ} (hp : 0 ≤ p) :
    negativeMoment z p ≤ Gamma.avg (fun i ↦ |z i|) := by
  unfold negativeMoment Gamma.avg
  apply div_le_div_of_nonneg_right _ (Nat.cast_nonneg n)
  apply Finset.sum_le_sum
  intro i _
  split_ifs with h
  · rw [abs_of_neg h]
    exact mul_le_of_le_one_right (neg_nonneg.mpr h.le)
      (exp_le_one_iff.mpr (mul_nonpos_of_nonneg_of_nonpos hp h.le))
  · exact abs_nonneg _

private theorem moment_ge_neg {n : ℕ} (z : Fin n → ℝ) (p : ℝ) :
    0 ≤ moment z p + negativeMoment z p := by
  unfold moment negativeMoment Gamma.avg
  rw [← add_div, ← Finset.sum_add_distrib]
  apply div_nonneg _ (Nat.cast_nonneg n)
  apply Finset.sum_nonneg
  intro i _
  split_ifs with h
  · linarith only [show -z i * exp (p * z i) = -(z i * exp (p * z i)) by ring]
  · rw [add_zero]
    exact mul_nonneg (le_of_not_gt h) (exp_pos _).le

private theorem moment_ge_one {n : ℕ} (z : Fin n → ℝ) (j : Fin n) (hj : 0 < z j) (p : ℝ) :
    z j * exp (p * z j) / n ≤ moment z p + negativeMoment z p := by
  unfold moment negativeMoment Gamma.avg
  rw [← add_div, ← Finset.sum_add_distrib]
  apply div_le_div_of_nonneg_right _ (Nat.cast_nonneg n)
  have he : z j * exp (p * z j) =
      z j * exp (p * z j) + (if z j < 0 then -z j * exp (p * z j) else 0) := by
    rw [ite_eq_right (not_lt_of_ge hj.le), add_zero]
  rw [he]
  apply Finset.single_le_sum _ (Finset.mem_univ j)
  intro i _
  split_ifs with h
  · linarith only [show -z i * exp (p * z i) = -(z i * exp (p * z i)) by ring]
  · rw [add_zero]
    exact mul_nonneg (le_of_not_gt h) (exp_pos _).le

private theorem negativeMoment_atTop {n : ℕ} (z : Fin n → ℝ) :
    Tendsto (fun p ↦ p^2 * negativeMoment z p) atTop (𝓝 0) := by
  have hterm (i : Fin n) : Tendsto (fun p ↦ p^2 *
      (if z i < 0 then -z i * exp (p * z i) else 0)) atTop (𝓝 0) := by
    by_cases hi : z i < 0
    · let t := -z i
      have ht : 0 < t := neg_pos.mpr hi
      have h := ((tendsto_pow_mul_exp_neg_atTop_nhds_zero 2).comp
        (tendsto_id.atTop_mul_const ht)).const_mul (1 / t)
      simp only [mul_zero] at h
      refine h.congr (fun p ↦ ?_)
      rw [ite_eq_left hi]
      change 1 / t * ((p * t)^2 * exp (-(p * t))) = p^2 * (t * exp (p * z i))
      rw [show -(p * t) = p * z i by dsimp [t]; ring]
      field_simp [ht.ne']
    · simp [hi]
  have h := (tendsto_finsetSum Finset.univ (fun i _ ↦ hterm i)).div_const (n : ℝ)
  simp only [Finset.sum_const_zero, zero_div] at h
  refine h.congr fun p ↦ ?_
  dsimp [negativeMoment, Gamma.avg]
  rw [← Finset.mul_sum, mul_div_assoc]

private def powerAt (m k : ℝ) : ℝ := Gamma.digamma k / m

private def cleared {n : ℕ} (z : Fin n → ℝ) (m k : ℝ) : ℝ :=
  1 + powerAt m k * m * k - powerAt m k * moment z (powerAt m k)

private theorem cleared_analytic {n : ℕ} (z : Fin n → ℝ) (m : ℝ) :
    AnalyticOnNhd ℝ (cleared z m) (Ioi 0) := by
  intro k hk
  have hp : AnalyticAt ℝ (powerAt m) k := (digamma_analytic hk).div_const
  have hu : AnalyticAt ℝ (fun k ↦ moment z (powerAt m k)) k := by
    unfold moment Gamma.avg
    apply AnalyticAt.div_const
    apply Finset.analyticAt_fun_sum
    intro i _
    have hi : AnalyticAt ℝ (fun _ : ℝ ↦ z i) k := analyticAt_const
    exact hi.mul (hp.mul hi).rexp'
  exact (analyticAt_const.add ((hp.mul analyticAt_const).mul analyticAt_id)).sub (hp.mul hu)

private theorem powerAt_top {m : ℝ} (hm : 0 < m) : Tendsto (powerAt m) atTop atTop :=
  digamma_atTop.atTop_div_const hm

private theorem powerAt_zero {m : ℝ} (hm : m < 0) :
    Tendsto (powerAt m) (𝓝[>] 0) atTop := by
  refine (digamma_atZero.const_mul_atBot_of_neg (inv_lt_zero'.mpr hm)).congr fun k ↦ ?_
  unfold powerAt
  ring

private theorem cleared_top_of_pos {n : ℕ} (hn : 0 < n) (z : Fin n → ℝ)
    {m : ℝ} (hm : 0 < m) (j : Fin n) (hj : m < z j) :
    ∀ᶠ k in atTop, cleared z m k < 0 := by
  have hnR : 0 < (n : ℝ) := by exact_mod_cast hn
  let C := Gamma.avg (fun i ↦ |z i|)
  have hj0 : 0 < z j := hm.trans hj
  let f (p : ℝ) := (m + 1 + C) * exp (-(p * z j)) + m * exp (p * (m - z j))
  have hf : Tendsto f atTop (𝓝 0) := by
    have h₁ := (tendsto_exp_atBot.comp
      (tendsto_id.atTop_mul_const_of_neg (neg_neg_of_pos hj0))).const_mul (m + 1 + C)
    have h₂ := (tendsto_exp_atBot.comp
      (tendsto_id.atTop_mul_const_of_neg (sub_neg.mpr hj))).const_mul m
    have ht := h₁.add h₂
    simpa only [f, Function.comp_def, id_eq, mul_neg, mul_zero, add_zero] using ht
  have hsmall := (powerAt_top hm).eventually
    (hf.eventually (Iio_mem_nhds (div_pos hj0 hnR)))
  filter_upwards [eventually_gt_atTop (1 : ℝ),
    (powerAt_top hm).eventually (eventually_ge_atTop 1), hsmall] with k hk hp hsmall
  let p := powerAt m k
  change 1 ≤ p at hp
  change f p < z j / n at hsmall
  have hp0 : 0 < p := zero_lt_one.trans_le hp
  have hK : k ≤ exp (p * m) + 1 := by
    have h := digamma_lower hk
    have he : p * m = Gamma.digamma k := div_mul_cancel₀ _ hm.ne'
    rw [← he] at h
    have hx := exp_le_exp.mpr h
    rw [exp_log (sub_pos.mpr hk)] at hx
    linarith
  have hrow := mul_lt_mul_of_pos_right hsmall (exp_pos (p * z j))
  have hrow' : m + 1 + C + m * exp (p * m) < z j / n * exp (p * z j) := by
    unfold f at hrow
    rw [add_mul, mul_assoc, ← exp_add, neg_add_cancel, exp_zero, mul_one,
      mul_assoc, ← exp_add, show p * (m - z j) + p * z j = p * m by ring] at hrow
    exact hrow
  have hmoment := moment_ge_one z j hj0 p
  have hneg : negativeMoment z p ≤ C := negativeMoment_le z hp0.le
  have hmul := mul_le_mul_of_nonneg_left hK hm.le
  have hrecip : 1 / p ≤ 1 := (div_le_one hp0).mpr hp
  have hS : 1 / p + m * k - moment z p < 0 := by
    rw [div_mul_eq_mul_div] at hrow'
    linarith only [hrow', hmoment, hneg, hmul, hrecip]
  have h := mul_neg_of_pos_of_neg hp0 hS
  rw [mul_sub, mul_add, mul_one_div_cancel hp0.ne', ← mul_assoc] at h
  exact h

private theorem cleared_zero_of_neg {n : ℕ} (z : Fin n → ℝ) {m : ℝ} (hm : m < 0) :
    ∀ᶠ k in 𝓝[>] 0, cleared z m k < 0 := by
  have hk0 : Tendsto (fun k : ℝ ↦ k) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have hψ : Tendsto (fun k ↦ Gamma.digamma (k + 1)) (𝓝[>] 0) (𝓝 (Gamma.digamma 1)) :=
    (digamma_analytic one_pos).continuousAt.tendsto.comp (by simpa using hk0.add_const 1)
  have he (k : ℝ) (hk : 0 < k) : powerAt m k * k = (k * Gamma.digamma (k + 1) - 1) / m := by
    rw [digamma_step hk]
    unfold powerAt
    field_simp [hm.ne, hk.ne']
    ring
  have hkP : Tendsto (fun k ↦ powerAt m k * k) (𝓝[>] 0) (𝓝 (-1 / m)) := by
    have h := (((hk0.mul hψ).sub_const 1).div_const m)
    simp only [zero_mul, zero_sub] at h
    refine h.congr' ?_
    filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with k hk
    exact (he k hk).symm
  have hp := powerAt_zero hm
  have hK : Tendsto (fun k ↦ powerAt m k ^ 2 * negativeMoment z (powerAt m k) /
      (powerAt m k * k)) (𝓝[>] 0) (𝓝 0) := by
    have h := ((negativeMoment_atTop z).comp hp).div hkP (div_ne_zero (by norm_num) hm.ne)
    simp only [zero_div] at h
    exact h
  have hl : Tendsto (fun k ↦ Gamma.digamma (k + 1) +
      powerAt m k ^ 2 * negativeMoment z (powerAt m k) / (powerAt m k * k))
      (𝓝[>] 0) (𝓝 (Gamma.digamma 1)) := by simpa only [add_zero] using hψ.add hK
  filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ)), hp.eventually (eventually_gt_atTop 0),
    hl.eventually (Iio_mem_nhds digamma_one_neg)] with k hk hp h
  let p := powerAt m k
  change 0 < p at hp
  have eq : 1 + p * m * k = k * Gamma.digamma (k + 1) := by
    rw [digamma_step hk]
    unfold p powerAt
    field_simp [hm.ne, (show 0 < k from hk).ne']
  have hs : k * (Gamma.digamma (k + 1) +
      p ^ 2 * negativeMoment z p / (p * k)) =
      k * Gamma.digamma (k + 1) + p * negativeMoment z p := by
    field_simp [hp.ne', (show 0 < k from hk).ne']
  have hbase := mul_neg_of_pos_of_neg hk h
  change k * (Gamma.digamma (k + 1) + p^2 * negativeMoment z p / (p * k)) < 0 at hbase
  rw [hs] at hbase
  have hmoment := mul_nonneg hp.le (moment_ge_neg z p)
  unfold cleared
  change 1 + p * m * k - p * moment z p < 0
  rw [eq]
  linarith only [hbase, hmoment]

private def roots {n : ℕ} (z : Fin n → ℝ) (m : ℝ) : Set ℝ :=
  {p | 0 < p ∧ ∃ k > 0, Gamma.digamma k = p * m ∧
    1 + p * m * k - p * moment z p = 0}

private theorem moment_mono {n : ℕ} (z : Fin n → ℝ) : Monotone (moment z) := by
  intro p q hpq
  unfold moment Gamma.avg
  apply div_le_div_of_nonneg_right _ (Nat.cast_nonneg n)
  apply Finset.sum_le_sum
  intro i _
  by_cases hi : 0 ≤ z i
  · exact mul_le_mul_of_nonneg_left (exp_le_exp.mpr (mul_le_mul_of_nonneg_right hpq hi)) hi
  · have hi' := le_of_not_ge hi
    exact mul_le_mul_of_nonpos_left (exp_le_exp.mpr (mul_le_mul_of_nonpos_right hpq hi')) hi'

private theorem roots_finite_zero {n : ℕ} (z : Fin n → ℝ) : (roots z 0).Finite := by
  apply Set.Subsingleton.finite
  have eqn {p : ℝ} (hp : p ∈ roots z 0) : 0 < p ∧ 1 / p = moment z p := by
    obtain ⟨hp, k, hk, hψ, hs⟩ := hp
    refine ⟨hp, (div_eq_iff hp.ne').2 ?_⟩
    simp only [mul_zero, zero_mul, add_zero] at hs
    linarith only [hs, mul_comm (moment z p) p]
  have eq_of_le {p q : ℝ} (hp : p ∈ roots z 0) (hq : q ∈ roots z 0) (hpq : p ≤ q) :
      p = q := by
    by_contra hne
    have hlt := one_div_lt_one_div_of_lt (eqn hp).1 (lt_of_le_of_ne hpq hne)
    rw [(eqn hq).2, (eqn hp).2] at hlt
    exact hlt.not_ge (moment_mono z hpq)
  intro p hp q hq
  exact (le_total p q).elim (eq_of_le hp hq) (fun h ↦ (eq_of_le hq hp h).symm)

private theorem roots_finite_of_collars {n : ℕ} (z : Fin n → ℝ) {m : ℝ} (hm : m ≠ 0)
    (hsmall : ∀ᶠ k in 𝓝[>] 0, ¬ (0 < powerAt m k ∧ cleared z m k = 0))
    (hlarge : ∀ᶠ k in atTop, ¬ (0 < powerAt m k ∧ cleared z m k = 0)) :
    (roots z m).Finite := by
  obtain ⟨a, ha, hlow⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp hsmall
  obtain ⟨b, hb⟩ := eventually_atTop.mp hlarge
  have hnz : ∃ k > 0, cleared z m k ≠ 0 := by
    obtain ⟨k, hk, hψ⟩ := digamma_has_zero
    refine ⟨k, hk, ?_⟩
    simp [cleared, powerAt, hψ]
  apply ((finite_compact_zeros (cleared_analytic z m) hnz (b := b) ha).image (powerAt m)).subset
  rintro p ⟨hp, k, hk, hψ, hs⟩
  have he : powerAt m k = p := (div_eq_iff hm).mpr hψ
  have hz : cleared z m k = 0 := by unfold cleared; rw [he]; exact hs
  have hnp : 0 < powerAt m k ∧ cleared z m k = 0 := ⟨he.symm ▸ hp, hz⟩
  refine ⟨k, ⟨⟨le_of_not_gt ?_, le_of_not_gt ?_⟩, hz⟩, he⟩
  · intro hka
    exact (hlow ⟨hk, hka⟩) hnp
  · intro hbk
    exact (hb k hbk.le) hnp

private theorem roots_finite {n : ℕ} (hn : 0 < n) (z : Fin n → ℝ) (m : ℝ)
    (hb : 0 < m → ∃ j, m < z j) : (roots z m).Finite := by
  rcases lt_trichotomy m 0 with hm | rfl | hm
  · apply roots_finite_of_collars z hm.ne
    · exact (cleared_zero_of_neg z hm).mono (fun _ hk h ↦ hk.ne h.2)
    · filter_upwards [digamma_atTop.eventually (eventually_ge_atTop (0 : ℝ))] with k hk
      exact fun h ↦ (div_nonpos_of_nonneg_of_nonpos hk hm.le).not_gt h.1
  · exact roots_finite_zero z
  · obtain ⟨j, hj⟩ := hb hm
    apply roots_finite_of_collars z hm.ne'
    · filter_upwards [digamma_atZero.eventually (eventually_le_atBot (0 : ℝ))] with k hk
      exact fun h ↦ (div_nonpos_of_nonpos_of_nonneg hk hm.le).not_gt h.1
    · exact (cleared_top_of_pos hn z hm j hj).mono (fun _ hk h ↦ hk.ne h.2)

private theorem exists_gt_mean {n : ℕ} (hn : 0 < n) (z : Fin n → ℝ)
    (h : ∃ i, z i ≠ Gamma.avg z) : ∃ j, Gamma.avg z < z j := by
  let M := Gamma.avg z
  have hnR : 0 < (n : ℝ) := by exact_mod_cast hn
  by_contra! hle
  obtain ⟨i, hi⟩ := h
  have hlt : z i < M := lt_of_le_of_ne (hle i) hi
  have hsum : (∑ i, z i) < ∑ _i : Fin n, M :=
    Finset.sum_lt_sum (fun j _ ↦ hle j) ⟨i, Finset.mem_univ _, hlt⟩
  have he : (∑ _i : Fin n, M) = ∑ i, z i := by
    simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
    unfold M Gamma.avg
    field_simp
  exact (lt_irrefl _ (he ▸ hsum))

private def kernel {n : ℕ} (z : Fin n → ℝ) (J k p : ℝ) : ℝ :=
  log p - log (Real.Gamma k) - J - Gamma.avg (fun i ↦ exp (p * z i)) + k * p * Gamma.avg z

private theorem kernel_eq {n : ℕ} (z : Fin n → ℝ) (J k p : ℝ) :
    log p - log (Real.Gamma k) - J - Gamma.avg (fun i ↦ TransformedGamma.loss k (p * z i)) =
      kernel z J k p := by
  simp only [kernel, Gamma.avg, TransformedGamma.loss, Finset.sum_sub_distrib, ← mul_assoc,
    ← Finset.mul_sum]
  ring

private theorem kernel_shape_deriv {n : ℕ} (z : Fin n → ℝ) (J p : ℝ) {k : ℝ} (hk : 0 < k) :
    HasDerivAt (fun k ↦ kernel z J k p) (p * Gamma.avg z - Gamma.digamma k) k := by
  have h := ((hasDerivAt_const k (log p)).sub (logGamma_analytic hk).differentiableAt.hasDerivAt)
    |>.sub_const J |>.sub_const (Gamma.avg (fun i ↦ exp (p * z i)))
  have hs := h.add (((hasDerivAt_id k).mul_const p).mul_const (Gamma.avg z))
  convert hs using 1
  · rfl
  · simp only [Gamma.digamma, zero_sub, one_mul]
    ring

private theorem kernel_power_deriv {n : ℕ} (z : Fin n → ℝ) (J k : ℝ) {p : ℝ} (hp : 0 < p) :
    HasDerivAt (kernel z J k) (1 / p + k * Gamma.avg z - moment z p) p := by
  have he (i : Fin n) : HasDerivAt (fun p ↦ exp (p * z i)) (z i * exp (p * z i)) p := by
    simpa only [id_eq, one_mul, mul_one, mul_comm] using ((hasDerivAt_id p).mul_const (z i)).exp
  have hM : HasDerivAt (fun p ↦ Gamma.avg (fun i ↦ exp (p * z i))) (moment z p) p := by
    unfold Gamma.avg moment
    exact (HasDerivAt.fun_sum (fun i (_ : i ∈ Finset.univ) ↦ he i)).div_const (n : ℝ)
  have h := ((hasDerivAt_log hp.ne').sub_const (log (Real.Gamma k))).sub_const J
  have hs := (h.sub hM).add (((hasDerivAt_id p).const_mul k).mul_const (Gamma.avg z))
  convert hs using 1
  · rfl
  · simp only [one_div, mul_one]
    ring

private theorem kernel_stationary {n : ℕ} (z : Fin n → ℝ) (J : ℝ) {k p : ℝ}
    (hk : 0 < k) (hp : 0 < p)
    (hshape : deriv (fun k ↦ kernel z J k p) k = 0)
    (hpower : deriv (kernel z J k) p = 0) :
    p ∈ roots z (Gamma.avg z) := by
  rw [(kernel_shape_deriv z J p hk).deriv] at hshape
  rw [(kernel_power_deriv z J k hp).deriv] at hpower
  refine ⟨hp, k, hk, by linarith only [hshape], ?_⟩
  have e := congrArg (p * ·) hpower
  rw [mul_sub, mul_add, mul_one_div_cancel hp.ne', mul_zero] at e
  linear_combination e

private theorem admissible_direct {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∀ i, 0 < x i) {a : ℝ} (ha : 0 < a) (hb : ¬ ∃ v ≥ a, ∀ i, x i = v) :
    ∀ m, m = Gamma.avg (fun i ↦ log (x i) - log a) →
      0 < m → ∃ j, m < log (x j) - log a := by
  rintro m rfl hm
  apply exists_gt_mean hn
  by_contra! hc
  let i : Fin n := ⟨0, hn⟩
  have hpos : 0 < log (x i) - log a := by rw [hc i]; exact hm
  refine hb ⟨x i, (log_le_log_iff ha (hx i)).mp (sub_nonneg.mp hpos.le), fun j ↦ ?_⟩
  apply log_injOn_pos (hx j) (hx i)
  have he := (hc j).trans (hc i).symm
  linarith only [he]

private theorem admissible_inverse {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ)
    (hx : ∀ i, 0 < x i) {a : ℝ} (ha : 0 < a) (hb : ¬ ∃ v ≤ a, ∀ i, x i = v) :
    ∀ m, m = Gamma.avg (fun i ↦ log a - log (x i)) →
      0 < m → ∃ j, m < log a - log (x j) := by
  rintro m rfl hm
  apply exists_gt_mean hn
  by_contra! hc
  let i : Fin n := ⟨0, hn⟩
  have hpos : 0 < log a - log (x i) := by rw [hc i]; exact hm
  refine hb ⟨x i, (log_le_log_iff (hx i) ha).mp (sub_nonneg.mp hpos.le), fun j ↦ ?_⟩
  apply log_injOn_pos (hx j) (hx i)
  have he := (hc j).trans (hc i).symm
  linarith only [he]


/-- At positive held scale, bounded positive samples have a finite stationary
power set with a unique conditional shape at each power. The centered
singleton and the three-level a.e. singleton retain their physical scope. -/
theorem trgamma_held_scale (a : ℝ) (ha : 0 < a) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      let L := fun p : ℝ × ℝ ↦ TransformedGamma.logLik x p.1 p.2 a
      ((∃ p ∈ Gamma.domain, IsMaxOn L Gamma.domain p) ↔
        ¬ ∃ v ≥ a, ∀ i, x i = v) ∧
      ((∃ i, x i ≠ a) → Gamma.avg (fun i ↦ log (x i) - log a) = 0 →
        ∃! p, p ∈ Gamma.domain ∧ IsMaxOn L Gamma.domain p) ∧
      ((¬ ∃ v ≥ a, ∀ i, x i = v) →
        ({t : ℝ | 0 < t ∧ ∃ k > 0,
          deriv (fun q ↦ L (q, t)) k = 0 ∧ deriv (fun q ↦ L (k, q)) t = 0} : Set ℝ).Finite)) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      ∀ t > 0, ∃! k, k ∈ Ioi (0 : ℝ) ∧
        IsMaxOn (fun q ↦ TransformedGamma.logLik x q t a) (Ioi 0) k) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let L := fun p : ℝ × ℝ ↦ TransformedGamma.logLik (AE5Lomax.expanded w x) p.1 p.2 a
        (∃ p ∈ Gamma.domain, IsMaxOn L Gamma.domain p) →
        ∃! p, p ∈ Gamma.domain ∧ IsMaxOn L Gamma.domain p) := by
  have h := AE8TrGamma.trgamma_held_scale a ha
  refine ⟨?_, h.2.1, h.2.2.2⟩
  intro n x hn hx L
  refine ⟨(h.1 x hn hx).1, (h.1 x hn hx).2, ?_⟩
  intro hb
  let z (i : Fin n) := log (x i) - log a
  let J := Gamma.avgLog x
  have hL (k t : ℝ) : L (k, t) = kernel z J k t := kernel_eq z J k t
  apply (roots_finite hn z (Gamma.avg z) (admissible_direct hn x hx ha hb _ rfl)).subset
  rintro t ⟨ht, k, hk, hshape, hpower⟩
  simp_rw [hL] at hshape hpower
  exact kernel_stationary z J hk ht hshape hpower

/-- At positive held scale, bounded positive samples have a finite stationary
power set with a unique conditional shape at each power. The centered
singleton and the three-level a.e. singleton retain their physical scope. -/
theorem invtrgamma_held_scale (a : ℝ) (ha : 0 < a) :
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      let L := fun p : ℝ × ℝ ↦ InverseTransformedGamma.logLik x p.1 p.2 a
      ((∃ p ∈ Gamma.domain, IsMaxOn L Gamma.domain p) ↔
        ¬ ∃ v ≤ a, ∀ i, x i = v) ∧
      ((∃ i, x i ≠ a) → Gamma.avg (fun i ↦ log a - log (x i)) = 0 →
        ∃! p, p ∈ Gamma.domain ∧ IsMaxOn L Gamma.domain p) ∧
      ((¬ ∃ v ≤ a, ∀ i, x i = v) →
        ({t : ℝ | 0 < t ∧ ∃ k > 0,
          deriv (fun q ↦ L (q, t)) k = 0 ∧ deriv (fun q ↦ L (k, q)) t = 0} : Set ℝ).Finite)) ∧
    (∀ {n : ℕ} (x : Fin n → ℝ), 0 < n → (∀ i, 0 < x i) →
      ∀ t > 0, ∃! k, k ∈ Ioi (0 : ℝ) ∧
        IsMaxOn (fun q ↦ InverseTransformedGamma.logLik x q t a) (Ioi 0) k) ∧
    (∀ {n : ℕ} (w : Fin n → ℕ), (∀ i, 0 < w i) →
      ∀ᵐ x : Fin n → ℝ ∂volume, (∀ i, 0 < x i) →
        (∃ i j k, x i < x j ∧ x j < x k) →
        let L := fun p : ℝ × ℝ ↦ InverseTransformedGamma.logLik (AE5Lomax.expanded w x) p.1 p.2 a
        (∃ p ∈ Gamma.domain, IsMaxOn L Gamma.domain p) →
        ∃! p, p ∈ Gamma.domain ∧ IsMaxOn L Gamma.domain p) := by
  have h := AE8TrGamma.invtrgamma_held_scale a ha
  refine ⟨?_, h.2.1, h.2.2.2⟩
  intro n x hn hx L
  refine ⟨(h.1 x hn hx).1, (h.1 x hn hx).2, ?_⟩
  intro hb
  let z (i : Fin n) := log a - log (x i)
  let J := Gamma.avgLog x
  have hL (k t : ℝ) : L (k, t) = kernel z J k t := kernel_eq z J k t
  apply (roots_finite hn z (Gamma.avg z) (admissible_inverse hn x hx ha hb _ rfl)).subset
  rintro t ⟨ht, k, hk, hshape, hpower⟩
  simp_rw [hL] at hshape hpower
  exact kernel_stationary z J hk ht hshape hpower

end

end UnivariateML.AE14TrGammaScale

end
