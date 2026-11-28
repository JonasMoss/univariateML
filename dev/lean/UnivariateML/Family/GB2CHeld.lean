module

public import UnivariateML.Family.GBTGB2
public import Mathlib.Topology.Sequences
public import Mathlib.Analysis.Calculus.LocalExtr.Basic
public import Mathlib.Topology.Instances.EReal.Lemmas

import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint power and shape bounds with one GB2 beta shape held

## Deviations

The likelihood is expressed on the log-observation coordinate. The trace
statements cover nonempty nonconstant samples on a positive likelihood
superlevel and permit ties. They identify sample traces and finite
parameter limits. The stationary test is in the unprofiled chart and uses
globally optimized face values. The fixed-scale constant branch proves
unbounded likelihood. Concentration along arbitrary constant maximizing
sequences is treated separately in the modal chart.
-/

@[expose] public section

open Real Filter Set
open scoped Topology

namespace UnivariateML.GB2CHeld

noncomputable section

private def logPeakFactor (p q : ℝ) : ℝ :=
  GBTGB2.logDensity (-log (p / q)) 1 p q 0

private theorem peak_eq (v : ℝ) {a p q : ℝ} (ha : 0 < a) :
    GBTGB2.logDensity v a p q (v + log (p / q) / a) =
      log a + logPeakFactor p q := by
  unfold logPeakFactor GBTGB2.logDensity
  rw [show a * (v + log (p / q) / a - v) = log (p / q) by field_simp; ring]
  simp
  ring

private theorem factor_atTop {p : ℝ} (hp : 0 < p) :
    Tendsto (logPeakFactor p) atTop (𝓝 (p * log p - log (Real.Gamma p) - p)) := by
  change Tendsto (fun q ↦ GBTGB2.logDensity (-log (p / q)) 1 p q 0) atTop _
  simpa using
    (GBTGB2.held_lower_gamma_trace (fun _ : Fin 1 ↦ (0 : ℝ)) hp one_pos
      (a := fun _ : ℝ ↦ 1) (q := id) (m := fun _ ↦ 0)
      tendsto_const_nhds tendsto_id tendsto_const_nhds)

private theorem differentiableAt_beta_fixed {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    DifferentiableAt ℝ (fun t : ℝ ↦ Beta.logBeta (p, t)) q := by
  have hg (x : ℝ) (hx : 0 < x) : DifferentiableAt ℝ Real.Gamma x :=
    Real.differentiableAt_Gamma (fun n ↦ by
      have := Nat.cast_nonneg (α := ℝ) n
      linarith)
  unfold Beta.logBeta Beta.normalizer
  have hs : DifferentiableAt ℝ (fun t : ℝ ↦ p + t) q := by fun_prop
  have hc : DifferentiableAt ℝ (fun _ : ℝ ↦ Real.Gamma p) q := by fun_prop
  exact ((hc.mul (hg q hq)).div
    ((hg (p + q) (add_pos hp hq)).comp q hs)
    (Gamma_pos_of_pos (add_pos hp hq)).ne').log
      (div_pos (mul_pos (Gamma_pos_of_pos hp) (Gamma_pos_of_pos hq))
        (Gamma_pos_of_pos (add_pos hp hq))).ne'

private theorem continuousAt_beta_fixed {p q : ℝ} (hp : 0 < p) (hq : 0 < q) :
    ContinuousAt (fun t : ℝ ↦ Beta.logBeta (p, t)) q :=
  (differentiableAt_beta_fixed hp hq).continuousAt

private theorem continuous_factor {p : ℝ} (hp : 0 < p) :
    ContinuousOn (logPeakFactor p) (Ioi 0) := by
  intro q hq
  have hpos : 0 < q := hq
  have hβ := continuousAt_beta_fixed hp hpos
  have harg : ContinuousAt (fun t : ℝ ↦ 1 * (0 - -log (p / t))) q := by
    exact continuousAt_const.mul (continuousAt_const.sub
      (((continuousAt_const.div continuousAt_id hpos.ne').log
        (div_pos hp hpos).ne').neg))
  have hu := (continuous_sigmoid.continuousAt.comp harg)
  unfold logPeakFactor GBTGB2.logDensity
  refine ((continuousAt_const.sub hβ).add
    (continuousAt_const.mul (hu.log (sigmoid_pos _).ne')) |>.add
    (continuousAt_id.mul ((continuousAt_const.sub hu).log
      (sub_pos.mpr (sigmoid_lt_one _)).ne'))).continuousWithinAt

private theorem factor_lower_bound {p δ : ℝ} (hp : 0 < p) (hδ : 0 < δ) :
    ∃ L : ℝ, ∀ q ≥ δ, L ≤ logPeakFactor p q := by
  let K := p * log p - log (Real.Gamma p) - p - 1
  have he : ∀ᶠ q in atTop, K ≤ logPeakFactor p q :=
    (factor_atTop hp).eventually (Ici_mem_nhds (by dsimp [K]; linarith))
  obtain ⟨T, hT⟩ := eventually_atTop.mp he
  have hc := isCompact_Icc (a := δ) (b := max δ T)
  obtain ⟨z, -, hz⟩ := hc.exists_isMinOn ⟨δ, le_rfl, le_max_left _ _⟩
    ((continuous_factor hp).mono fun t ht ↦ hδ.trans_le ht.1)
  refine ⟨min K (logPeakFactor p z), fun q hq ↦ ?_⟩
  by_cases hqT : T ≤ q
  · exact (min_le_left _ _).trans (hT _ hqT)
  · exact (min_le_right _ _).trans (hz ⟨hq, (le_of_not_ge hqT).trans (le_max_right _ _)⟩)

private theorem normalizer_at_zero {p : ℝ} (hp : 0 < p) :
    Tendsto (fun q : ℝ ↦ -Beta.logBeta (p, q) - log q) (𝓝[>] 0) (𝓝 0) := by
  apply (Endpoint3GammaRatio.log_gamma_ratio_at_zero hp).congr'
  filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with q hq
  change 0 < q at hq
  rw [Beta.logBeta, Beta.normalizer,
    log_div (mul_pos (Gamma_pos_of_pos hp) (Gamma_pos_of_pos hq)).ne'
      (Gamma_pos_of_pos (add_pos hp hq)).ne',
    log_mul (Gamma_pos_of_pos hp).ne' (Gamma_pos_of_pos hq).ne']
  ring

private theorem softplus_form (v a p q y : ℝ) :
    GBTGB2.logDensity v a p q y =
      log a - Beta.logBeta (p, q) - (a * q) * (y - v) -
        (p + q) * log (1 + exp (-(a * (y - v)))) := by
  let z := a * (y - v)
  have he : 1 + exp z = (1 + exp (-z)) * exp z := by
    rw [add_mul, one_mul, ← exp_add, neg_add_cancel, exp_zero, add_comm]
  have hs : log (1 - sigmoid z) = -log (1 + exp z) := by
    rw [← sigmoid_neg, sigmoid_def, neg_neg, log_inv]
  unfold GBTGB2.logDensity
  change log a - Beta.logBeta (p, q) + p * log (sigmoid z) +
    q * log (1 - sigmoid z) = _
  rw [hs, he, log_mul (by positivity) (exp_pos _).ne', log_exp,
    sigmoid_def, log_inv]
  dsimp [z]
  ring

private theorem factor_at_zero {p : ℝ} (hp : 0 < p) :
    Tendsto (fun q : ℝ ↦ logPeakFactor p q - log q) (𝓝[>] 0) (𝓝 0) := by
  have hq : Tendsto (id : ℝ → ℝ) (𝓝[>] 0) (𝓝 0) := nhdsWithin_le_nhds
  have hlog : Tendsto (fun q : ℝ ↦ log q * q) (𝓝[>] 0) (𝓝 0) := by
    simpa only [rpow_one] using tendsto_log_mul_rpow_nhdsGT_zero (r := 1) zero_lt_one
  have hpen := ((hq.div_const p).const_add 1).log (by norm_num)
  have h := ((normalizer_at_zero hp).sub
    ((hq.const_mul (log p)).sub hlog)).sub ((hq.const_add p).mul hpen)
  simp only [mul_zero, sub_zero, add_zero, log_one, zero_div] at h
  apply h.congr'
  filter_upwards [self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with q hq'
  change 0 < q at hq'
  have hdiv : 0 < p / q := div_pos hp hq'
  rw [logPeakFactor, softplus_form, log_one, one_mul, sub_neg_eq_add,
    zero_add, one_mul, exp_neg, exp_log hdiv, inv_div, log_div hp.ne' hq'.ne']
  simp only [id_eq]
  ring

/-- On a fixed nonconstant log-sample superlevel, arbitrarily large
power forces the unheld upper beta shape to zero when the lower shape
is fixed. The bound is uniform over log scale. -/
theorem held_lower_large_power_shape {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {p : ℝ} (hp : 0 < p) (c : ℝ) {δ : ℝ}
    (hδ : 0 < δ) :
    ∀ᶠ a : ℝ in atTop, ∀ (v : ℝ) (q : ℝ), 0 < q →
      c ≤ (∑ i, GBTGB2.logDensity v a p q (y i)) / n → q < δ := by
  obtain ⟨B, _, hB⟩ := GBTGB2.log_sample_superlevel hn y hne c
  obtain ⟨L, hL⟩ := factor_lower_bound hp hδ
  filter_upwards [eventually_gt_atTop (max 0 (B / exp L))] with a ha v q hq hlevel
  have ha₀ := (le_max_left _ _).trans_lt ha
  by_contra! hδq
  have hb := (hB v ha₀ hp hq hlevel).2.1
  rw [peak_eq v ha₀, exp_add, exp_log ha₀] at hb
  exact (not_le.mpr ((div_lt_iff₀ (exp_pos L)).mp ((le_max_right _ _).trans_lt ha)))
    ((mul_le_mul_of_nonneg_left (exp_le_exp.mpr (hL q hδq)) ha₀.le).trans hb)

/-- The free upper tail rate is confined to a positive compact interval
on large-power nonconstant superlevels, uniformly over log scale. -/
theorem held_lower_large_power_rate {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {p : ℝ} (hp : 0 < p) (c : ℝ) :
    ∃ B : ℝ, ∀ᶠ a : ℝ in atTop, ∀ (v : ℝ) (q : ℝ), 0 < q →
      c ≤ (∑ i, GBTGB2.logDensity v a p q (y i)) / n →
      exp c ≤ a * q ∧ a * q ≤ B := by
  obtain ⟨H, _, hH⟩ := GBTGB2.log_sample_superlevel hn y hne c
  have he := (factor_at_zero hp).eventually (Ioi_mem_nhds (by norm_num : (-1 : ℝ) < 0))
  rw [eventually_nhdsWithin_iff] at he
  obtain ⟨δ, hδ, hball⟩ := Metric.eventually_nhds_iff.mp he
  refine ⟨H / exp (-1), ?_⟩
  filter_upwards [eventually_gt_atTop (0 : ℝ),
    held_lower_large_power_shape hn y hne hp c hδ] with a ha hsmall v q hq hlevel
  refine ⟨(GBTGB2.superlevel_tail_rates hn y ha hp hq hlevel).2, ?_⟩
  have hqδ := hsmall v q hq hlevel
  have hqball : dist q 0 < δ := by simpa [Real.dist_eq, abs_of_pos hq] using hqδ
  have h := hball hqball (show q ∈ Ioi (0 : ℝ) from hq)
  change -1 < logPeakFactor p q - log q at h
  have hf : q * exp (-1) ≤ exp (logPeakFactor p q) := by
    rw [show q * exp (-1) = exp (log q + -1) by rw [exp_add, exp_log hq]]
    exact exp_le_exp.mpr (by linarith)
  have hpeak := (hH v ha hp hq hlevel).2.1
  rw [peak_eq v ha, exp_add, exp_log ha] at hpeak
  apply (le_div_iff₀ (exp_pos _)).mpr
  rw [mul_assoc]
  exact (mul_le_mul_of_nonneg_left hf ha.le).trans hpeak

private theorem normalizer_trace {ι : Type*} {l : Filter ι} {p D : ℝ}
    (hp : 0 < p) (hD : 0 < D) {a q : ι → ℝ}
    (ha : ∀ᶠ j in l, 0 < a j) (hq : Tendsto q l (𝓝[>] 0))
    (hr : Tendsto (fun j ↦ a j * q j) l (𝓝 D)) :
    Tendsto (fun j ↦ log (a j) - Beta.logBeta (p, q j)) l (𝓝 (log D)) := by
  have ht := (hr.log hD.ne').add ((normalizer_at_zero hp).comp hq)
  rw [add_zero] at ht
  apply ht.congr'
  filter_upwards [ha, (tendsto_nhdsWithin_iff.mp hq).2] with j haj hqj
  change 0 < q j at hqj
  dsimp
  rw [log_mul haj.ne' hqj.ne']
  ring

/-- Along a large-power sequence with positive finite upper rate and
finite scaled distance from a contact, the contact log density has the
softplus penalty. The same limit applies to every copy of that contact. -/
theorem held_lower_finite_contact {ι : Type*} {l : Filter ι} {p D t y : ℝ}
    (hp : 0 < p) (hD : 0 < D) {a q v : ι → ℝ}
    (ha : Tendsto a l atTop) (hq : Tendsto q l (𝓝[>] 0))
    (hr : Tendsto (fun j ↦ a j * q j) l (𝓝 D))
    (hv : Tendsto v l (𝓝 y))
    (ht : Tendsto (fun j ↦ a j * (y - v j)) l (𝓝 t)) :
    Tendsto (fun j ↦ GBTGB2.logDensity (v j) (a j) p (q j) y) l
      (𝓝 (log D - p * log (1 + exp (-t)))) := by
  have hn := normalizer_trace hp hD (ha.eventually (eventually_gt_atTop 0)) hq hr
  have hq₀ := (tendsto_nhdsWithin_iff.mp hq).1
  have hpen := (((ht.neg.rexp).const_add 1).log (by positivity))
  have h := (hn.sub (hr.mul (hv.const_sub y))).sub ((hq₀.const_add p).mul hpen)
  simpa only [sub_self, mul_zero, sub_zero, add_zero, softplus_form] using h

/-- The large-power density trace takes the limiting sigmoid value at
each observation. This includes zero, full and penalized contacts. -/
theorem held_lower_cutoff_trace {ι : Type*} {l : Filter ι} {p D μ y u : ℝ}
    (hp : 0 < p) (hD : 0 < D) {a q v : ι → ℝ}
    (ha : Tendsto a l atTop) (hq : Tendsto q l (𝓝[>] 0))
    (hr : Tendsto (fun j ↦ a j * q j) l (𝓝 D))
    (hv : Tendsto v l (𝓝 μ))
    (hu : Tendsto (fun j ↦ sigmoid (a j * (y - v j))) l (𝓝 u)) :
    Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) p (q j) y)) l
      (𝓝 (exp (log D - D * (y - μ)) * u ^ p)) := by
  have hn := normalizer_trace hp hD (ha.eventually (eventually_gt_atTop 0)) hq hr
  have hq₀ := (tendsto_nhdsWithin_iff.mp hq).1
  have hpow := hu.rpow (hq₀.const_add p) (Or.inr (show 0 < p + 0 by simpa using hp))
  have h := ((hn.sub (hr.mul (hv.const_sub y))).rexp).mul hpow
  rw [add_zero] at h
  apply h.congr'
  apply Eventually.of_forall
  intro j
  dsimp only
  rw [softplus_form, Real.rpow_def_of_pos (sigmoid_pos _), sigmoid_def, log_inv]
  rw [← exp_add]
  congr 1
  ring

private theorem scaled_gap_atTop {ι : Type*} {l : Filter ι}
    {a g : ι → ℝ} {d : ℝ} (ha : Tendsto a l atTop)
    (hg : Tendsto g l (𝓝 d)) (hd : 0 < d) :
    Tendsto (fun j ↦ a j * g j) l atTop := by
  have hhalf : 0 < d / 2 := half_pos hd
  apply tendsto_atTop_mono' _ _ (ha.atTop_mul_const hhalf)
  filter_upwards [ha.eventually (eventually_ge_atTop 0),
    hg.eventually (Ici_mem_nhds (half_lt_self hd))] with j haj hgj
  exact mul_le_mul_of_nonneg_left hgj haj

/-- Away from the cutoff, the held-lower face trace is exponential on
the supported side and vanishes on the unsupported side. -/
theorem held_lower_off_contact {ι : Type*} {l : Filter ι} {p D μ y : ℝ}
    (hp : 0 < p) (hD : 0 < D) {a q v : ι → ℝ}
    (ha : Tendsto a l atTop) (hq : Tendsto q l (𝓝[>] 0))
    (hr : Tendsto (fun j ↦ a j * q j) l (𝓝 D))
    (hv : Tendsto v l (𝓝 μ)) :
    (μ < y → Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) p (q j) y)) l
      (𝓝 (exp (log D - D * (y - μ))))) ∧
    (y < μ → Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) p (q j) y)) l
      (𝓝 0)) := by
  constructor
  · intro h
    have ht := scaled_gap_atTop ha (hv.const_sub y) (sub_pos.mpr h)
    simpa only [one_rpow, mul_one] using
      held_lower_cutoff_trace hp hD ha hq hr hv (tendsto_sigmoid_atTop.comp ht)
  · intro h
    have ht := scaled_gap_atTop ha (hv.sub_const y) (sub_pos.mpr h)
    have ht' : Tendsto (fun j ↦ a j * (y - v j)) l atBot := by
      simpa only [Function.comp_def, ← mul_neg, neg_sub] using
        tendsto_neg_atTop_atBot.comp ht
    simpa only [zero_rpow hp.ne', mul_zero] using
      held_lower_cutoff_trace hp hD ha hq hr hv (tendsto_sigmoid_atBot.comp ht')

/-- Large-power superlevels admit simultaneous limits of the unheld
rate and the log scale, with strictly positive limiting rate. -/
theorem held_lower_large_power_subseq {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {p : ℝ} (hp : 0 < p) (c : ℝ)
    {a q v : ℕ → ℝ} (ha : Tendsto a atTop atTop)
    (ha₀ : ∀ j, 0 < a j) (hq₀ : ∀ j, 0 < q j)
    (hlevel : ∀ j, c ≤ (∑ i, GBTGB2.logDensity (v j) (a j) p (q j) (y i)) / n) :
    ∃ (φ : ℕ → ℕ) (D μ : ℝ), StrictMono φ ∧ 0 < D ∧
      Tendsto (q ∘ φ) atTop (𝓝[>] 0) ∧
      Tendsto (fun j ↦ a (φ j) * q (φ j)) atTop (𝓝 D) ∧
      Tendsto (v ∘ φ) atTop (𝓝 μ) := by
  let m (j : ℕ) := v j + log (p / q j) / a j
  obtain ⟨_, M, hM⟩ := GBTGB2.log_sample_superlevel hn y hne c
  obtain ⟨B, hB⟩ := held_lower_large_power_rate hn y hne hp c
  have hbox : ∀ᶠ j in atTop, (a j * q j, m j) ∈ Icc (exp c) B ×ˢ Icc (-M) M := by
    filter_upwards [ha.eventually hB] with j hj
    exact ⟨hj (v j) (q j) (hq₀ j) (hlevel j),
      abs_le.mp (hM (v j) (ha₀ j) hp (hq₀ j) (hlevel j)).2.2⟩
  obtain ⟨⟨D, μ⟩, hz, φ, hφ, ht⟩ :=
    (isCompact_Icc.prod isCompact_Icc).tendsto_subseq' hbox.frequently
  have hD := (exp_pos c).trans_le hz.1.1
  have hrate : Tendsto (fun j ↦ a (φ j) * q (φ j)) atTop (𝓝 D) := (continuous_fst.tendsto _).comp ht
  have hm : Tendsto (m ∘ φ) atTop (𝓝 μ) := (continuous_snd.tendsto _).comp ht
  have haq : Tendsto (a ∘ φ) atTop atTop := ha.comp hφ.tendsto_atTop
  have hq : Tendsto (q ∘ φ) atTop (𝓝[>] 0) := by
    apply tendsto_nhdsWithin_iff.mpr
    refine ⟨?_, .of_forall fun j ↦ hq₀ (φ j)⟩
    have h := hrate.div_atTop haq
    apply h.congr
    intro j
    dsimp
    field_simp [(ha₀ (φ j)).ne']
  refine ⟨φ, D, μ, hφ, hD, hq, hrate, ?_⟩
  have hratio : Tendsto (fun j ↦ p / (a (φ j) * q (φ j))) atTop (𝓝 (p / D)) :=
    tendsto_const_nhds.div hrate hD.ne'
  have hlograte := (hratio.log (div_pos hp hD).ne').div_atTop haq
  have hlog : Tendsto (fun a : ℝ ↦ log a / a) atTop (𝓝 0) := by
    simpa using tendsto_pow_log_div_mul_add_atTop 1 0 1 one_ne_zero
  have hlogpower : Tendsto (fun j ↦ log (a (φ j)) / a (φ j)) atTop (𝓝 0) :=
    hlog.comp haq
  have hshift : Tendsto (fun j ↦ log (p / q (φ j)) / a (φ j)) atTop (𝓝 0) := by
    have h := hlograte.add hlogpower
    rw [add_zero] at h
    apply h.congr
    intro j
    dsimp
    have hea : 0 < a (φ j) := ha₀ _
    have heq : 0 < q (φ j) := hq₀ _
    rw [← add_div, ← log_mul (div_pos hp (mul_pos hea heq)).ne' hea.ne']
    rw [show p / (a (φ j) * q (φ j)) * a (φ j) = p / q (φ j) by
      field_simp [hea.ne', heq.ne']]
  have h := hm.sub hshift
  rw [sub_zero] at h
  apply h.congr
  intro j
  simp [m]

/-- Every large-power sequence in a nonconstant held-lower superlevel
has a Pareto subsequence. At a sampled cutoff the single factor (u^p)
applies to all copies of the cutoff. -/
theorem held_lower_large_power_limit {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {p : ℝ} (hp : 0 < p) (c : ℝ)
    {a q v : ℕ → ℝ} (ha : Tendsto a atTop atTop)
    (ha₀ : ∀ j, 0 < a j) (hq₀ : ∀ j, 0 < q j)
    (hlevel : ∀ j, c ≤ (∑ i, GBTGB2.logDensity (v j) (a j) p (q j) (y i)) / n) :
    ∃ (φ : ℕ → ℕ) (D μ u : ℝ), StrictMono φ ∧ 0 < D ∧ u ∈ Icc 0 1 ∧
      (∀ i, μ ≤ y i) ∧ (∀ i, y i = μ → 0 < u) ∧
      ∀ i, Tendsto
        (fun j ↦ exp (GBTGB2.logDensity (v (φ j)) (a (φ j)) p (q (φ j)) (y i))) atTop
        (𝓝 (exp (log D - D * (y i - μ)) * (if y i = μ then u ^ p else 1))) := by
  obtain ⟨φ, D, μ, hφ, hD, hq, hr, hv⟩ :=
    held_lower_large_power_subseq hn y hne hp c ha ha₀ hq₀ hlevel
  let w (j : ℕ) := sigmoid (a (φ j) * (μ - v (φ j)))
  obtain ⟨u, hu, ψ, hψ, hw⟩ := isCompact_Icc.tendsto_subseq (x := w)
    (fun j ↦ ⟨(sigmoid_pos _).le, (sigmoid_lt_one _).le⟩)
  let θ := φ ∘ ψ
  have hθ : StrictMono θ := hφ.comp hψ
  have ha' := ha.comp hθ.tendsto_atTop
  have hq' := hq.comp hψ.tendsto_atTop
  have hr' := hr.comp hψ.tendsto_atTop
  have hv' := hv.comp hψ.tendsto_atTop
  let f (i : Fin n) (j : ℕ) :=
    exp (GBTGB2.logDensity (v (θ j)) (a (θ j)) p (q (θ j)) (y i))
  let g (i : Fin n) :=
    if y i < μ then 0
    else exp (log D - D * (y i - μ)) * (if y i = μ then u ^ p else 1)
  have ht (i : Fin n) : Tendsto (f i) atTop (𝓝 (g i)) := by
    rcases lt_trichotomy (y i) μ with h | h | h
    · simpa only [f, g, θ, Function.comp_def, h, ite_true] using
        (held_lower_off_contact hp hD ha' hq' hr' hv').2 h
    · simpa [f, g, θ, Function.comp_def, h] using
        held_lower_cutoff_trace (y := μ) hp hD ha' hq' hr' hv' hw
    · simpa [f, g, θ, Function.comp_def, h.not_gt, h.ne'] using
        (held_lower_off_contact hp hD ha' hq' hr' hv').1 h
  have hprod := tendsto_finsetProd Finset.univ (fun i _ ↦ ht i)
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hpos : 0 < ∏ i, g i := by
    refine (exp_pos (c * n)).trans_le (ge_of_tendsto hprod (.of_forall fun j ↦ ?_))
    simp only [f, ← exp_sum]
    exact exp_le_exp.mpr ((le_div_iff₀ hn').mp (hlevel (θ j)))
  have hsupport (i : Fin n) : μ ≤ y i := by
    by_contra! h
    have hz : g i = 0 := ite_eq_left h
    exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
  refine ⟨θ, D, μ, u, hθ, hD, hu, hsupport, ?_, fun i ↦ ?_⟩
  · intro i hi
    by_contra! hb
    have hu₀ : u = 0 := le_antisymm hb hu.1
    have hz : g i = 0 := by simp [g, hi, hu₀, zero_rpow hp.ne']
    exact hpos.ne' (Finset.prod_eq_zero (Finset.mem_univ i) hz)
  · simpa only [g, not_lt.mpr (hsupport i), ite_false] using ht i

/-- A nonconstant held-lower superlevel with bounded power has a
subsequence converging at finite parameters or at the transformed-gamma
face. Both limiting power and any finite limiting upper shape are positive. -/
theorem held_lower_bounded_power_limit {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {p : ℝ} (hp : 0 < p) (c : ℝ)
    {a q v : ℕ → ℝ} {a₀ : ℝ} (ha : Tendsto a atTop (𝓝 a₀))
    (ha₀ : ∀ j, 0 < a j) (hq₀ : ∀ j, 0 < q j)
    (hlevel : ∀ j, c ≤ (∑ i, GBTGB2.logDensity (v j) (a j) p (q j) (y i)) / n) :
    0 < a₀ ∧ ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ q₀ > 0, ∃ v₀ : ℝ, Tendsto (q ∘ φ) atTop (𝓝 q₀) ∧
        Tendsto (v ∘ φ) atTop (𝓝 v₀)) ∨
      ∃ m₀ : ℝ, Tendsto (q ∘ φ) atTop atTop ∧
        Tendsto (fun j ↦ ∑ i, GBTGB2.logDensity (v (φ j)) (a (φ j)) p (q (φ j)) (y i))
          atTop (𝓝 (∑ i, (log a₀ + p * log p - log (Real.Gamma p) +
            p * a₀ * (y i - m₀) - p * exp (a₀ * (y i - m₀)))))) := by
  let m (j : ℕ) := v j + log (p / q j) / a j
  have hrate (j : ℕ) := GBTGB2.superlevel_tail_rates hn y (ha₀ j) hp (hq₀ j) (hlevel j)
  have hapos : 0 < a₀ := pos_of_mul_pos_left
    ((exp_pos c).trans_le (ge_of_tendsto (ha.mul_const p) (.of_forall fun j ↦ (hrate j).1)))
    hp.le
  obtain ⟨_, M, hM⟩ := GBTGB2.log_sample_superlevel hn y hne c
  let z (j : ℕ) : EReal × ℝ := (q j, m j)
  have hz (j : ℕ) : z j ∈ Ici (0 : EReal) ×ˢ Icc (-M) M :=
    ⟨by change (0 : EReal) ≤ (q j : EReal); exact_mod_cast (hq₀ j).le,
      abs_le.mp (hM (v j) (ha₀ j) hp (hq₀ j) (hlevel j)).2.2⟩
  obtain ⟨⟨Q, m₀⟩, hlim, φ, hφ, ht⟩ :=
    (isClosed_Ici.isCompact.prod isCompact_Icc).tendsto_subseq hz
  refine ⟨hapos, φ, hφ, ?_⟩
  have haq := ha.comp hφ.tendsto_atTop
  have hm : Tendsto (m ∘ φ) atTop (𝓝 m₀) := (continuous_snd.tendsto _).comp ht
  have hQ : Tendsto (fun j ↦ (q (φ j) : EReal)) atTop (𝓝 Q) := (continuous_fst.tendsto _).comp ht
  cases Q using EReal.rec with
  | bot => exact ((by norm_num : ¬ (0 : EReal) ≤ ⊥) hlim.1).elim
  | top =>
    have hq := EReal.tendsto_coe_nhds_top_iff.mp hQ
    refine Or.inr ⟨m₀, hq, ?_⟩
    apply (GBTGB2.held_lower_gamma_trace y hp hapos haq hq hm).congr
    intro j
    simp [m]
  | coe q₀ =>
    have hq := EReal.tendsto_coe.mp hQ
    have hqpos : 0 < q₀ := pos_of_mul_pos_right
      ((exp_pos c).trans_le (ge_of_tendsto (haq.mul hq) (.of_forall fun j ↦ (hrate (φ j)).2)))
      hapos.le
    have hratio : Tendsto (fun j ↦ p / q (φ j)) atTop (𝓝 (p / q₀)) :=
      tendsto_const_nhds.div hq hqpos.ne'
    have ht := hm.sub ((hratio.log (div_pos hp hqpos).ne').div haq hapos.ne')
    refine Or.inl ⟨q₀, hqpos, m₀ - log (p / q₀) / a₀, hq, ht.congr ?_⟩
    intro j
    simp [m]

private theorem logDensity_reflect (v a p q y : ℝ) :
    GBTGB2.logDensity (-v) a q p (-y) = GBTGB2.logDensity v a p q y := by
  have hbeta : Beta.logBeta (q, p) = Beta.logBeta (p, q) := by
    simp [Beta.logBeta, Beta.normalizer, mul_comm, add_comm]
  unfold GBTGB2.logDensity
  rw [show a * (-y - -v) = -(a * (y - v)) by ring, sigmoid_neg, hbeta]
  ring_nf

/-- With the upper beta shape fixed, large power on a nonconstant
superlevel forces the lower shape to zero. -/
theorem held_upper_large_power_shape {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {q : ℝ} (hq : 0 < q) (c : ℝ) {δ : ℝ}
    (hδ : 0 < δ) :
    ∀ᶠ a : ℝ in atTop, ∀ (v : ℝ) (p : ℝ), 0 < p →
      c ≤ (∑ i, GBTGB2.logDensity v a p q (y i)) / n → p < δ := by
  have hne' : ∃ i j, -y i ≠ -y j := by
    obtain ⟨i, j, hij⟩ := hne
    exact ⟨i, j, fun h ↦ hij (neg_injective h)⟩
  filter_upwards [held_lower_large_power_shape hn (fun i ↦ -y i) hne' hq c hδ]
    with a ha v p hp hlevel
  exact ha (-v) p hp (by simpa only [logDensity_reflect] using hlevel)

/-- With the upper beta shape fixed, the lower tail rate stays in a
positive compact interval on large-power nonconstant superlevels. -/
theorem held_upper_large_power_rate {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {q : ℝ} (hq : 0 < q) (c : ℝ) :
    ∃ B : ℝ, ∀ᶠ a : ℝ in atTop, ∀ (v : ℝ) (p : ℝ), 0 < p →
      c ≤ (∑ i, GBTGB2.logDensity v a p q (y i)) / n →
      exp c ≤ a * p ∧ a * p ≤ B := by
  have hne' : ∃ i j, -y i ≠ -y j := by
    obtain ⟨i, j, hij⟩ := hne
    exact ⟨i, j, fun h ↦ hij (neg_injective h)⟩
  obtain ⟨B, hB⟩ := held_lower_large_power_rate hn (fun i ↦ -y i) hne' hq c
  refine ⟨B, ?_⟩
  filter_upwards [hB] with a ha v p hp hlevel
  exact ha (-v) p hp (by simpa only [logDensity_reflect] using hlevel)

/-- The upper-cutoff contact has the reflected softplus penalty, with
the same log-density limit at every tied copy of the cutoff. -/
theorem held_upper_finite_contact {ι : Type*} {l : Filter ι} {q A t y : ℝ}
    (hq : 0 < q) (hA : 0 < A) {a p v : ι → ℝ}
    (ha : Tendsto a l atTop) (hp : Tendsto p l (𝓝[>] 0))
    (hr : Tendsto (fun j ↦ a j * p j) l (𝓝 A))
    (hv : Tendsto v l (𝓝 y))
    (ht : Tendsto (fun j ↦ a j * (v j - y)) l (𝓝 t)) :
    Tendsto (fun j ↦ GBTGB2.logDensity (v j) (a j) (p j) q y) l
      (𝓝 (log A - q * log (1 + exp (-t)))) := by
  have ht' : Tendsto (fun j ↦ a j * (-y - -v j)) l (𝓝 t) := by
    simpa only [sub_neg_eq_add, neg_add_eq_sub] using ht
  simpa only [logDensity_reflect] using
    held_lower_finite_contact (y := -y) hq hA ha hp hr hv.neg ht'

/-- Reflection transports the full large-power density trace to the
power face when the upper beta shape is held. -/
theorem held_upper_cutoff_trace {ι : Type*} {l : Filter ι} {q A μ y u : ℝ}
    (hq : 0 < q) (hA : 0 < A) {a p v : ι → ℝ}
    (ha : Tendsto a l atTop) (hp : Tendsto p l (𝓝[>] 0))
    (hr : Tendsto (fun j ↦ a j * p j) l (𝓝 A))
    (hv : Tendsto v l (𝓝 μ))
    (hu : Tendsto (fun j ↦ sigmoid (a j * (v j - y))) l (𝓝 u)) :
    Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) (p j) q y)) l
      (𝓝 (exp (log A - A * (μ - y)) * u ^ q)) := by
  have hu' : Tendsto (fun j ↦ sigmoid (a j * (-y - -v j))) l (𝓝 u) := by
    simpa only [sub_neg_eq_add, neg_add_eq_sub] using hu
  simpa only [logDensity_reflect, neg_sub_neg] using
    held_lower_cutoff_trace (y := -y) hq hA ha hp hr hv.neg hu'

/-- Away from the upper cutoff, the reflected face has its left-side
exponential density on support and zero density above it. -/
theorem held_upper_off_contact {ι : Type*} {l : Filter ι} {q A μ y : ℝ}
    (hq : 0 < q) (hA : 0 < A) {a p v : ι → ℝ}
    (ha : Tendsto a l atTop) (hp : Tendsto p l (𝓝[>] 0))
    (hr : Tendsto (fun j ↦ a j * p j) l (𝓝 A))
    (hv : Tendsto v l (𝓝 μ)) :
    (y < μ → Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) (p j) q y)) l
      (𝓝 (exp (log A - A * (μ - y))))) ∧
    (μ < y → Tendsto (fun j ↦ exp (GBTGB2.logDensity (v j) (a j) (p j) q y)) l
      (𝓝 0)) := by
  simpa only [logDensity_reflect, neg_sub_neg, neg_lt_neg_iff] using
    held_lower_off_contact (y := -y) hq hA ha hp hr hv.neg

/-- Every large-power sequence in a nonconstant held-upper superlevel
has a power-face subsequence, including a common factor at tied contacts. -/
theorem held_upper_large_power_limit {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {q : ℝ} (hq : 0 < q) (c : ℝ)
    {a p v : ℕ → ℝ} (ha : Tendsto a atTop atTop)
    (ha₀ : ∀ j, 0 < a j) (hp₀ : ∀ j, 0 < p j)
    (hlevel : ∀ j, c ≤ (∑ i, GBTGB2.logDensity (v j) (a j) (p j) q (y i)) / n) :
    ∃ (φ : ℕ → ℕ) (A μ u : ℝ), StrictMono φ ∧ 0 < A ∧ u ∈ Icc 0 1 ∧
      (∀ i, y i ≤ μ) ∧ (∀ i, y i = μ → 0 < u) ∧
      ∀ i, Tendsto
        (fun j ↦ exp (GBTGB2.logDensity (v (φ j)) (a (φ j)) (p (φ j)) q (y i))) atTop
        (𝓝 (exp (log A - A * (μ - y i)) * (if y i = μ then u ^ q else 1))) := by
  have hne' : ∃ i j, -y i ≠ -y j := by
    obtain ⟨i, j, hij⟩ := hne
    exact ⟨i, j, fun h ↦ hij (neg_injective h)⟩
  obtain ⟨φ, A, ν, u, hφ, hA, hu, hsup, hcontact, ht⟩ :=
    held_lower_large_power_limit hn (fun i ↦ -y i) hne' hq c ha ha₀ hp₀
      (v := fun j ↦ -v j) (by simpa only [logDensity_reflect] using hlevel)
  refine ⟨φ, A, -ν, u, hφ, hA, hu, fun i ↦ ?_, fun i hi ↦ ?_, fun i ↦ ?_⟩
  · simpa only [neg_neg] using neg_le_neg (hsup i)
  · exact hcontact i (by simp [hi])
  · have he : -y i = ν ↔ y i = -ν := by constructor <;> intro h <;> linarith
    have hd : -y i - ν = -ν - y i := by ring
    simpa only [logDensity_reflect, hd, he] using ht i

/-- At finite limiting power, the held-upper superlevel has a finite
subsequence or converges to the reflected transformed-gamma face. -/
theorem held_upper_bounded_power_limit {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {q : ℝ} (hq : 0 < q) (c : ℝ)
    {a p v : ℕ → ℝ} {a₀ : ℝ} (ha : Tendsto a atTop (𝓝 a₀))
    (ha₀ : ∀ j, 0 < a j) (hp₀ : ∀ j, 0 < p j)
    (hlevel : ∀ j, c ≤ (∑ i, GBTGB2.logDensity (v j) (a j) (p j) q (y i)) / n) :
    0 < a₀ ∧ ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ p₀ > 0, ∃ v₀ : ℝ, Tendsto (p ∘ φ) atTop (𝓝 p₀) ∧
        Tendsto (v ∘ φ) atTop (𝓝 v₀)) ∨
      ∃ m₀ : ℝ, Tendsto (p ∘ φ) atTop atTop ∧
        Tendsto (fun j ↦ ∑ i, GBTGB2.logDensity (v (φ j)) (a (φ j)) (p (φ j)) q (y i))
          atTop (𝓝 (∑ i, (log a₀ + q * log q - log (Real.Gamma q) +
            q * a₀ * (m₀ - y i) - q * exp (a₀ * (m₀ - y i)))))) := by
  have hne' : ∃ i j, -y i ≠ -y j := by
    obtain ⟨i, j, hij⟩ := hne
    exact ⟨i, j, fun h ↦ hij (neg_injective h)⟩
  obtain ⟨hapos, φ, hφ, ⟨p₀, hp₀', ν, hp, hv⟩ | ⟨m, hp, ht⟩⟩ :=
    held_lower_bounded_power_limit hn (fun i ↦ -y i) hne' hq c ha ha₀ hp₀
      (v := fun j ↦ -v j) (by simpa only [logDensity_reflect] using hlevel)
  · exact ⟨hapos, φ, hφ, Or.inl ⟨p₀, hp₀', -ν, hp,
      by simpa only [neg_neg, Function.comp_def] using hv.neg⟩⟩
  · have he (i : Fin n) : -y i - m = -m - y i := by ring
    exact ⟨hapos, φ, hφ, Or.inr ⟨-m, hp,
      by simpa only [logDensity_reflect, he] using ht⟩⟩

/-- The joint held-lower chart has three positive subsequence limits:
finite parameters, transformed gamma, and a Pareto trace. -/
theorem held_lower_joint_exhaustion {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {p : ℝ} (hp : 0 < p) (c : ℝ)
    {a q v : ℕ → ℝ} (ha₀ : ∀ j, 0 < a j) (hq₀ : ∀ j, 0 < q j)
    (hlevel : ∀ j, c ≤ (∑ i, GBTGB2.logDensity (v j) (a j) p (q j) (y i)) / n) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ a₀ > 0, ∃ q₀ > 0, ∃ v₀ : ℝ, Tendsto (a ∘ φ) atTop (𝓝 a₀) ∧
        Tendsto (q ∘ φ) atTop (𝓝 q₀) ∧ Tendsto (v ∘ φ) atTop (𝓝 v₀)) ∨
      (∃ a₀ > 0, ∃ m₀ : ℝ, Tendsto (a ∘ φ) atTop (𝓝 a₀) ∧
        Tendsto (q ∘ φ) atTop atTop ∧
        Tendsto (fun j ↦ ∑ i, GBTGB2.logDensity (v (φ j)) (a (φ j)) p (q (φ j)) (y i))
          atTop (𝓝 (∑ i, (log a₀ + p * log p - log (Real.Gamma p) +
            p * a₀ * (y i - m₀) - p * exp (a₀ * (y i - m₀)))))) ∨
      (∃ D > 0, ∃ μ u : ℝ, Tendsto (a ∘ φ) atTop atTop ∧ u ∈ Icc 0 1 ∧
        (∀ i, μ ≤ y i) ∧ (∀ i, y i = μ → 0 < u) ∧
        ∀ i, Tendsto
          (fun j ↦ exp (GBTGB2.logDensity (v (φ j)) (a (φ j)) p (q (φ j)) (y i))) atTop
          (𝓝 (exp (log D - D * (y i - μ)) * (if y i = μ then u ^ p else 1))))) := by
  obtain ⟨A, φ, hφ, hA⟩ := CompactSpace.tendsto_subseq (fun j ↦ (a j : EReal))
  have hge : (0 : EReal) ≤ A := ge_of_tendsto hA
    (.of_forall fun j ↦ by
      change (0 : EReal) ≤ (a (φ j) : EReal)
      exact_mod_cast (ha₀ (φ j)).le)
  have hf (j : ℕ) := hlevel (φ j)
  cases A using EReal.rec with
  | bot => exact ((by norm_num : ¬ (0 : EReal) ≤ ⊥) hge).elim
  | top =>
    have ha := EReal.tendsto_coe_nhds_top_iff.mp hA
    obtain ⟨ψ, D, μ, u, hψ, hD, hu, hs, hc, ht⟩ :=
      held_lower_large_power_limit hn y hne hp c ha
        (fun j ↦ ha₀ (φ j)) (fun j ↦ hq₀ (φ j)) hf
    exact ⟨φ ∘ ψ, hφ.comp hψ, Or.inr (Or.inr
      ⟨D, hD, μ, u, ha.comp hψ.tendsto_atTop, hu, hs, hc, ht⟩)⟩
  | coe a₀ =>
    have ha := EReal.tendsto_coe.mp hA
    obtain ⟨hapos, ψ, hψ, hlim⟩ :=
      held_lower_bounded_power_limit hn y hne hp c ha
        (fun j ↦ ha₀ (φ j)) (fun j ↦ hq₀ (φ j)) hf
    refine ⟨φ ∘ ψ, hφ.comp hψ, ?_⟩
    have ha' := ha.comp hψ.tendsto_atTop
    rcases hlim with ⟨q₀, hq, v₀, hq', hv⟩ | ⟨m₀, hq, ht⟩
    · exact Or.inl ⟨a₀, hapos, q₀, hq, v₀, ha', hq', hv⟩
    · exact Or.inr (Or.inl ⟨a₀, hapos, m₀, ha', hq, ht⟩)

/-- The joint held-upper chart gives the finite, inverse transformed-gamma,
and power alternatives on reflected log observations. -/
theorem held_upper_joint_exhaustion {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {q : ℝ} (hq : 0 < q) (c : ℝ)
    {a p v : ℕ → ℝ} (ha₀ : ∀ j, 0 < a j) (hp₀ : ∀ j, 0 < p j)
    (hlevel : ∀ j, c ≤ (∑ i, GBTGB2.logDensity (v j) (a j) (p j) q (y i)) / n) :
    ∃ φ : ℕ → ℕ, StrictMono φ ∧
      ((∃ a₀ > 0, ∃ p₀ > 0, ∃ v₀ : ℝ, Tendsto (a ∘ φ) atTop (𝓝 a₀) ∧
        Tendsto (p ∘ φ) atTop (𝓝 p₀) ∧ Tendsto (v ∘ φ) atTop (𝓝 v₀)) ∨
      (∃ a₀ > 0, ∃ m₀ : ℝ, Tendsto (a ∘ φ) atTop (𝓝 a₀) ∧
        Tendsto (p ∘ φ) atTop atTop ∧
        Tendsto (fun j ↦ ∑ i, GBTGB2.logDensity (v (φ j)) (a (φ j)) (p (φ j)) q (y i))
          atTop (𝓝 (∑ i, (log a₀ + q * log q - log (Real.Gamma q) +
            q * a₀ * (m₀ - y i) - q * exp (a₀ * (m₀ - y i)))))) ∨
      (∃ A > 0, ∃ μ u : ℝ, Tendsto (a ∘ φ) atTop atTop ∧ u ∈ Icc 0 1 ∧
        (∀ i, y i ≤ μ) ∧ (∀ i, y i = μ → 0 < u) ∧
        ∀ i, Tendsto
          (fun j ↦ exp (GBTGB2.logDensity (v (φ j)) (a (φ j)) (p (φ j)) q (y i))) atTop
          (𝓝 (exp (log A - A * (μ - y i)) * (if y i = μ then u ^ q else 1))))) := by
  have hne' : ∃ i j, -y i ≠ -y j := by
    obtain ⟨i, j, hij⟩ := hne
    exact ⟨i, j, fun h ↦ hij (neg_injective h)⟩
  obtain ⟨φ, hφ, ht⟩ :=
    held_lower_joint_exhaustion hn (fun i ↦ -y i) hne' hq c ha₀ hp₀
      (v := fun j ↦ -v j) (by simpa only [logDensity_reflect] using hlevel)
  refine ⟨φ, hφ, ?_⟩
  rcases ht with ⟨a₀, ha₀', p₀, hp₀', ν, ha, hp, hv⟩ |
    ⟨a₀, ha₀', m, ha, hp, hsum⟩ | ⟨A, hA, ν, u, ha, hu, hs, hc, ht⟩
  · exact Or.inl ⟨a₀, ha₀', p₀, hp₀', -ν, ha, hp,
      by simpa only [Function.comp_def, neg_neg] using hv.neg⟩
  · have he (i : Fin n) : -y i - m = -m - y i := by ring
    exact Or.inr (Or.inl ⟨a₀, ha₀', -m, ha, hp,
      by simpa only [logDensity_reflect, he] using hsum⟩)
  · refine Or.inr (Or.inr ⟨A, hA, -ν, u, ha, hu, fun i ↦ ?_, fun i hi ↦ ?_, fun i ↦ ?_⟩)
    · simpa only [neg_neg] using neg_le_neg (hs i)
    · exact hc i (by simp [hi])
    · have he : -y i = ν ↔ y i = -ν := by constructor <;> intro h <;> linarith
      have hd : -y i - ν = -ν - y i := by ring
      simpa only [logDensity_reflect, he, hd] using ht i

private theorem mean_min_pos {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (j : Fin n) (hj : ∀ i, y j ≤ y i) :
    0 < Gamma.avg y - y j := by
  have hstrict : ∃ i, y j < y i := by
    by_contra! h
    obtain ⟨i, k, hik⟩ := hne
    exact hik ((le_antisymm (h i) (hj i)).trans (le_antisymm (h k) (hj k)).symm)
  have hsum := Finset.sum_lt_sum (s := Finset.univ) (fun i _ ↦ hj i)
    (by obtain ⟨i, hi⟩ := hstrict; exact ⟨i, Finset.mem_univ _, hi⟩)
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at hsum
  unfold Gamma.avg
  exact sub_pos.mpr ((lt_div_iff₀ hn').mpr (by simpa only [mul_comm] using hsum))

/-- The supported lower cutoff has an optimal rate and cutoff. Its
full contact value is the fitted Pareto height on log observations. -/
theorem held_lower_cutoff_optimum {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (j : Fin n) (hj : ∀ i, y j ≤ y i) :
    let Δ := Gamma.avg y - y j
    0 < Δ ∧
      (∀ D > 0, ∀ μ, (∀ i, μ ≤ y i) →
        log D - D * (Gamma.avg y - μ) ≤ -1 - log Δ) ∧
      log Δ⁻¹ - Δ⁻¹ * (Gamma.avg y - y j) = -1 - log Δ := by
  intro Δ
  have hΔ : 0 < Δ := mean_min_pos hn y hne j hj
  refine ⟨hΔ, ?_, ?_⟩
  · intro D hD μ hμ
    have h := log_le_sub_one_of_pos (mul_pos hD hΔ)
    rw [log_mul hD.ne' hΔ.ne'] at h
    have hgap : Δ ≤ Gamma.avg y - μ := sub_le_sub_left (hμ j) _
    linarith only [h, mul_le_mul_of_nonneg_left hgap hD.le]
  · change log Δ⁻¹ - Δ⁻¹ * Δ = _
    rw [log_inv, inv_mul_cancel₀ hΔ.ne']
    ring

/-- The supported upper cutoff attains the fitted power height at the
maximum observation and the reciprocal mean gap. -/
theorem held_upper_cutoff_optimum {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (j : Fin n) (hj : ∀ i, y i ≤ y j) :
    let Δ := y j - Gamma.avg y
    0 < Δ ∧
      (∀ A > 0, ∀ μ, (∀ i, y i ≤ μ) →
        log A - A * (μ - Gamma.avg y) ≤ -1 - log Δ) ∧
      log Δ⁻¹ - Δ⁻¹ * (y j - Gamma.avg y) = -1 - log Δ := by
  have hne' : ∃ i j, -y i ≠ -y j := by
    obtain ⟨i, j, hij⟩ := hne
    exact ⟨i, j, fun h ↦ hij (neg_injective h)⟩
  have havg : Gamma.avg (fun i ↦ -y i) = -Gamma.avg y := by
    simp only [Gamma.avg, Finset.sum_neg_distrib, neg_div]
  have h := held_lower_cutoff_optimum hn (fun i ↦ -y i) hne' j
    (fun i ↦ neg_le_neg (hj i))
  dsimp only at h ⊢
  rw [havg, neg_sub_neg] at h
  refine ⟨h.1, fun A hA μ hμ ↦ ?_, h.2.2⟩
  simpa only [neg_sub_neg] using h.2.1 A hA (-μ) (fun i ↦ neg_le_neg (hμ i))


/-- In the held-lower chart the free coordinates are log scale, power,
and upper beta shape, in that order. -/
def heldDomain : Set (ℝ × ℝ × ℝ) :=
  {z | 0 < z.2.1 ∧ 0 < z.2.2}

/-- Mean log likelihood in the held-lower chart. -/
def heldObjective {n : ℕ} (y : Fin n → ℝ) (p : ℝ) (z : ℝ × ℝ × ℝ) : ℝ :=
  (∑ i, GBTGB2.logDensity z.1 z.2.1 p z.2.2 (y i)) / n

/-- Mean log likelihood on the transformed-gamma face in modal coordinates. -/
def gammaFace {n : ℕ} (y : Fin n → ℝ) (p a m : ℝ) : ℝ :=
  (∑ i, (log a + p * log p - log (Real.Gamma p) +
    p * a * (y i - m) - p * exp (a * (y i - m)))) / n

private theorem held_differentiableAt {n : ℕ} (y : Fin n → ℝ) {p : ℝ} (hp : 0 < p)
    {z : ℝ × ℝ × ℝ} (hz : z ∈ heldDomain) :
    DifferentiableAt ℝ (heldObjective y p) z := by
  have dv : DifferentiableAt ℝ (fun w : ℝ × ℝ × ℝ ↦ w.1) z := by fun_prop
  have da : DifferentiableAt ℝ (fun w : ℝ × ℝ × ℝ ↦ w.2.1) z := by fun_prop
  have dq : DifferentiableAt ℝ (fun w : ℝ × ℝ × ℝ ↦ w.2.2) z := by fun_prop
  have ha : 0 < z.2.1 := hz.1
  have hq : 0 < z.2.2 := hz.2
  have hbeta : DifferentiableAt ℝ (fun w : ℝ × ℝ × ℝ ↦ Beta.logBeta (p, w.2.2)) z :=
    DifferentiableAt.comp (g := fun t : ℝ ↦ Beta.logBeta (p, t)) z
      (differentiableAt_beta_fixed hp hq) dq
  unfold heldObjective
  simp only [div_eq_mul_inv]
  apply DifferentiableAt.mul_const
  apply DifferentiableAt.fun_sum
  intro i _
  have hu := differentiableAt_sigmoid.comp z (da.mul (dv.const_sub (y i)))
  unfold GBTGB2.logDensity
  exact (((da.log ha.ne').sub hbeta).add ((hu.log (sigmoid_pos _).ne').const_mul p)).add
    (dq.mul ((hu.const_sub 1).log (sub_pos.mpr (sigmoid_lt_one _)).ne'))

private theorem held_continuous {n : ℕ} (y : Fin n → ℝ) {p : ℝ} (hp : 0 < p) :
    ContinuousOn (heldObjective y p) heldDomain :=
  fun _ hz ↦ (held_differentiableAt y hp hz).continuousAt.continuousWithinAt

private theorem held_open : IsOpen heldDomain :=
  (isOpen_lt continuous_const continuous_snd.fst).inter
    (isOpen_lt continuous_const continuous_snd.snd)

private theorem sum_cutoff {n : ℕ} (y : Fin n → ℝ) (D μ : ℝ) :
    (∑ i, (log D - D * (y i - μ))) =
      (n : ℝ) * (log D - D * (Gamma.avg y - μ)) := by
  by_cases hn : n = 0
  · subst n
    simp [Gamma.avg]
  have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn
  simp only [Finset.sum_sub_distrib, ← Finset.mul_sum, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul, Gamma.avg]
  field_simp

/-- Above every transformed-gamma height and the fitted Pareto height,
a closed nonconstant held-lower superlevel is compact in finite parameters. -/
theorem held_lower_superlevel_compact {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (j : Fin n) (hj : ∀ i, y j ≤ y i)
    {p : ℝ} (hp : 0 < p) {c : ℝ}
    (hG : ∀ a > 0, ∀ m, gammaFace y p a m < c)
    (hE : -1 - log (Gamma.avg y - y j) < c) :
    IsCompact {z ∈ heldDomain | c ≤ heldObjective y p z} := by
  apply IsSeqCompact.isCompact
  intro z hz
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  obtain ⟨φ, hφ, hbranch⟩ := held_lower_joint_exhaustion hn y hne hp c
    (a := fun k ↦ (z k).2.1) (q := fun k ↦ (z k).2.2) (v := fun k ↦ (z k).1)
    (fun k ↦ (hz k).1.1) (fun k ↦ (hz k).1.2) (fun k ↦ (hz k).2)
  rcases hbranch with ⟨a, ha, q, hq, v, ha', hq', hv'⟩ |
    ⟨a, ha, m, _, _, hlim⟩ | ⟨D, hD, μ, u, _, hu, hs, _, ht⟩
  · have hmem : (v, a, q) ∈ heldDomain := ⟨ha, hq⟩
    have hlim : Tendsto (z ∘ φ) atTop (𝓝 (v, a, q)) := hv'.prodMk_nhds (ha'.prodMk_nhds hq')
    have hh := (held_continuous y hp _ hmem).tendsto.comp
      (tendsto_nhdsWithin_iff.mpr ⟨hlim, .of_forall fun k ↦ (hz (φ k)).1⟩)
    exact ⟨(v, a, q), ⟨hmem, ge_of_tendsto hh (.of_forall fun k ↦ (hz (φ k)).2)⟩, φ, hφ, hlim⟩
  · have hh : c ≤ gammaFace y p a m :=
      ge_of_tendsto (hlim.div_const (n : ℝ)) (.of_forall fun k ↦ (hz (φ k)).2)
    exact ((hG a ha m).not_ge hh).elim
  · let f (i : Fin n) := exp (log D - D * (y i - μ)) * (if y i = μ then u ^ p else 1)
    have hL : exp (c * n) ≤ ∏ i, f i := by
      apply ge_of_tendsto (tendsto_finsetProd Finset.univ (fun i _ ↦ ht i))
      apply Eventually.of_forall
      intro k
      rw [← exp_sum]
      exact exp_le_exp.mpr ((le_div_iff₀ hn').mp (hz (φ k)).2)
    have hu' : 0 ≤ u ^ p ∧ u ^ p ≤ 1 :=
      ⟨rpow_nonneg hu.1 _, rpow_le_one hu.1 hu.2 hp.le⟩
    have hU : (∏ i, f i) ≤ exp (∑ i, (log D - D * (y i - μ))) := by
      rw [exp_sum]
      apply Finset.prod_le_prod₀
      · intro i _
        change 0 ≤ exp _ * (if y i = μ then u ^ p else 1)
        refine mul_nonneg (exp_pos _).le ?_
        split
        · exact hu'.1
        · norm_num
      · intro i _
        have hpen : (if y i = μ then u ^ p else 1) ≤ 1 := by
          split
          · exact hu'.2
          · exact le_rfl
        calc
          f i ≤ exp (log D - D * (y i - μ)) * 1 :=
            mul_le_mul_of_nonneg_left hpen (exp_pos _).le
          _ = _ := mul_one _
    have hh := exp_le_exp.mp (hL.trans hU)
    rw [sum_cutoff] at hh
    have hc : c ≤ log D - D * (Gamma.avg y - μ) := by
      apply (mul_le_mul_iff_right₀ hn').mp
      simpa only [mul_comm] using hh
    exact (hE.not_ge (hc.trans
      ((held_lower_cutoff_optimum hn y hne j hj).2.1 D hD μ hs))).elim

private theorem gamma_reachable {n : ℕ} (y : Fin n → ℝ) {p a : ℝ}
    (hp : 0 < p) (ha : 0 < a) (m M : ℝ)
    (hM : ∀ z ∈ heldDomain, heldObjective y p z ≤ M) :
    gammaFace y p a m ≤ M := by
  have ht := (GBTGB2.held_lower_gamma_trace y hp ha (q := id) (a := fun _ : ℝ ↦ a)
    (m := fun _ ↦ m) tendsto_const_nhds tendsto_id tendsto_const_nhds).div_const (n : ℝ)
  apply le_of_tendsto ht
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with q hq
  exact hM (m - log (p / q) / a, a, q) ⟨ha, hq⟩

private theorem cutoff_reachable {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (j : Fin n) (hj : ∀ i, y j ≤ y i)
    {p : ℝ} (hp : 0 < p) (M : ℝ)
    (hM : ∀ z ∈ heldDomain, heldObjective y p z ≤ M) :
    -1 - log (Gamma.avg y - y j) ≤ M := by
  let D := (Gamma.avg y - y j)⁻¹
  have hopt := held_lower_cutoff_optimum hn y hne j hj
  have hD : 0 < D := inv_pos.mpr hopt.1
  have hN : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have ht := (GBTGB2.pareto_cutoff_path y hp hD hj).div_const (n : ℝ)
  rw [sum_cutoff, mul_div_cancel_left₀ _ hN, hopt.2.2] at ht
  apply le_of_tendsto ht
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with a ha
  exact hM (y j - log a / a, a, D / a) ⟨ha, div_pos hD ha⟩

/-- At a held lower shape, a finite global maximum exists exactly when
some finite stationary likelihood reaches the fitted Pareto height and
majorizes the entire transformed-gamma face. Equality is allowed. -/
theorem held_lower_stationary_criterion {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (j : Fin n) (hj : ∀ i, y j ≤ y i)
    {p : ℝ} (hp : 0 < p) :
    let F := heldObjective y p
    let E := -1 - log (Gamma.avg y - y j)
    (∃ z ∈ heldDomain, IsMaxOn F heldDomain z) ↔
      ∃ z ∈ heldDomain, fderiv ℝ F z = 0 ∧ E ≤ F z ∧
        ∀ a > 0, ∀ m, gammaFace y p a m ≤ F z := by
  intro F E
  constructor
  · rintro ⟨z, hz, hm⟩
    exact ⟨z, hz, (hm.isLocalMax (held_open.mem_nhds hz)).fderiv_eq_zero,
      cutoff_reachable hn y hne j hj hp _ (fun _ hw ↦ hm hw),
      fun a ha m ↦ gamma_reachable y hp ha m _ (fun _ hw ↦ hm hw)⟩
  · rintro ⟨z, hz, _, hE, hG⟩
    by_cases hm : IsMaxOn F heldDomain z
    · exact ⟨z, hz, hm⟩
    · rw [IsMaxOn, IsMaxFilter, eventually_principal] at hm
      push Not at hm
      obtain ⟨w, hw, hzw⟩ := hm
      have hK := held_lower_superlevel_compact hn y hne j hj hp
        (c := F w) (fun a ha m ↦ (hG a ha m).trans_lt hzw) (hE.trans_lt hzw)
      obtain ⟨b, hb, hmax⟩ := hK.exists_isMaxOn ⟨w, hw, le_rfl⟩
        ((held_continuous y hp).mono fun _ h ↦ h.1)
      refine ⟨b, hb.1, fun t ht ↦ ?_⟩
      by_cases hwt : F w ≤ F t
      · exact hmax ⟨ht, hwt⟩
      · exact (le_of_not_ge hwt).trans hb.2

/-- At a held upper shape, the finite stationary comparison uses the
fitted power height and every inverse transformed-gamma height. The
free log-scale coordinate in this statement is the negative log scale. -/
theorem held_upper_stationary_criterion {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) (j : Fin n) (hj : ∀ i, y i ≤ y j)
    {q : ℝ} (hq : 0 < q) :
    let y' := fun i ↦ -y i
    let F := heldObjective y' q
    let E := -1 - log (y j - Gamma.avg y)
    (∃ z ∈ heldDomain, IsMaxOn F heldDomain z) ↔
      ∃ z ∈ heldDomain, fderiv ℝ F z = 0 ∧ E ≤ F z ∧
        ∀ a > 0, ∀ m, gammaFace y' q a m ≤ F z := by
  have hne' : ∃ i j, -y i ≠ -y j := by
    obtain ⟨i, j, hij⟩ := hne
    exact ⟨i, j, fun h ↦ hij (neg_injective h)⟩
  have havg : Gamma.avg (fun i ↦ -y i) = -Gamma.avg y := by
    simp only [Gamma.avg, Finset.sum_neg_distrib, neg_div]
  simpa only [havg, neg_sub_neg] using
    held_lower_stationary_criterion hn (fun i ↦ -y i) hne' j
      (fun i ↦ neg_le_neg (hj i)) hq

private def expMean {n : ℕ} (y : Fin n → ℝ) (a : ℝ) : ℝ :=
  Gamma.avg (fun i ↦ exp (a * y i))

private theorem expMean_pos {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) (a : ℝ) :
    0 < expMean y a := by
  unfold expMean Gamma.avg
  apply div_pos _ (by exact_mod_cast hn)
  exact Finset.sum_pos (fun i _ ↦ exp_pos _) ⟨⟨0, hn⟩, Finset.mem_univ _⟩

private theorem expMean_lower {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) (a : ℝ) (i : Fin n) :
    a * y i - log (n : ℝ) ≤ log (expMean y a) := by
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have h := Finset.single_le_sum (s := Finset.univ) (f := fun j ↦ exp (a * y j))
    (fun j _ ↦ (exp_pos _).le) (Finset.mem_univ i)
  have ht := log_le_log (div_pos (exp_pos _) hn') (div_le_div_of_nonneg_right h hn'.le)
  rw [log_div (exp_pos _).ne' hn'.ne', log_exp] at ht
  exact ht

private def gammaProfile {n : ℕ} (y : Fin n → ℝ) (p a : ℝ) : ℝ :=
  log a + p * log p - log (Real.Gamma p) - p +
    p * (a * Gamma.avg y - log (expMean y a))

private theorem gammaFace_identity {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) (p a m : ℝ) :
    gammaFace y p a m = log a + p * log p - log (Real.Gamma p) +
      p * a * (Gamma.avg y - m) - p * (exp (-a * m) * expMean y a) := by
  have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have he (i : Fin n) : exp (a * (y i - m)) = exp (-a * m) * exp (a * y i) := by
    rw [← exp_add]
    congr 1
    ring
  unfold gammaFace expMean Gamma.avg
  simp only [he, Finset.sum_sub_distrib, Finset.sum_add_distrib, ← Finset.mul_sum,
    Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul]
  field_simp

private theorem gamma_profile_spec {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    {p a : ℝ} (hp : 0 < p) (ha : 0 < a) :
    (∀ m, gammaFace y p a m ≤ gammaProfile y p a) ∧
      gammaFace y p a (log (expMean y a) / a) = gammaProfile y p a := by
  have hS := expMean_pos hn y a
  constructor
  · intro m
    rw [gammaFace_identity hn]
    have hu := log_le_sub_one_of_pos (mul_pos (exp_pos (-a*m)) hS)
    rw [log_mul (exp_pos _).ne' hS.ne', log_exp] at hu
    have h := mul_le_mul_of_nonneg_left hu hp.le
    unfold gammaProfile
    nlinarith only [h]
  · rw [gammaFace_identity hn]
    have hm : a * (log (expMean y a) / a) = log (expMean y a) := by field_simp
    rw [show -a * (log (expMean y a) / a) = -log (expMean y a) by linarith only [hm],
      exp_neg, exp_log hS, inv_mul_cancel₀ hS.ne']
    unfold gammaProfile
    linear_combination -p * hm

private theorem some_gt_mean {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) : ∃ i, Gamma.avg y < y i := by
  by_contra! h
  have hstrict : ∃ i, y i < Gamma.avg y := by
    by_contra! hh
    obtain ⟨i, j, hij⟩ := hne
    exact hij ((le_antisymm (h i) (hh i)).trans (le_antisymm (h j) (hh j)).symm)
  have hsum := Finset.sum_lt_sum (s := Finset.univ) (fun i _ ↦ h i)
    (by obtain ⟨i, hi⟩ := hstrict; exact ⟨i, Finset.mem_univ _, hi⟩)
  have hn' : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul,
    Gamma.avg] at hsum
  rw [mul_comm (n : ℝ), div_mul_cancel₀ _ hn'] at hsum
  exact (lt_irrefl _ hsum)

private theorem profile_attains {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {p : ℝ} (hp : 0 < p) :
    ∃ a ∈ Ioi 0, IsMaxOn (gammaProfile y p) (Ioi 0) a := by
  obtain ⟨i, hi⟩ := some_gt_mean hn y hne
  let K := p * (y i - Gamma.avg y)
  let C := p * log p - log (Real.Gamma p) - p + p * log (n : ℝ)
  let F := gammaProfile y p
  have hK : 0 < K := mul_pos hp (sub_pos.mpr hi)
  have hbound (a : ℝ) : F a ≤ log a + C - K * a := by
    have h := mul_le_mul_of_nonneg_left (expMean_lower hn y a i) hp.le
    dsimp [F, gammaProfile, C, K]
    nlinarith only [h]
  have he₀ : ∀ᶠ a : ℝ in 𝓝[>] 0, F a < F 1 := by
    filter_upwards [tendsto_log_nhdsGT_zero.eventually (eventually_lt_atBot (F 1 - C)),
      self_mem_nhdsWithin (s := Ioi (0 : ℝ))] with a ha hpos
    change 0 < a at hpos
    exact (hbound a).trans_lt (by
      linarith only [ha, mul_nonneg hK.le hpos.le])
  have heTop : ∀ᶠ a : ℝ in atTop, F a < F 1 := by
    have hlog : Tendsto (fun a : ℝ ↦ log a / a) atTop (𝓝 0) := by
      simpa using tendsto_pow_log_div_mul_add_atTop 1 0 1 one_ne_zero
    have hlinear : Tendsto (fun a : ℝ ↦ (K / 2) * a) atTop atTop :=
      tendsto_id.const_mul_atTop (half_pos hK)
    filter_upwards [hlog.eventually (Iio_mem_nhds (half_pos hK)), eventually_gt_atTop (0 : ℝ),
      hlinear.eventually (eventually_gt_atTop (C - F 1))] with a hlog' ha hlin
    exact (hbound a).trans_lt (by
      have hh := (div_lt_iff₀ ha).mp hlog'
      linarith only [hh, hlin])
  rw [eventually_nhdsWithin_iff] at he₀
  obtain ⟨δ, hδ, hball⟩ := Metric.eventually_nhds_iff.mp he₀
  obtain ⟨R, hR⟩ := eventually_atTop.mp heTop
  let l := min δ 1
  let u := max R 1
  have hl : 0 < l := lt_min hδ one_pos
  have hc : ContinuousOn F (Icc l u) := by
    have hS : Continuous (expMean y) := by
      unfold expMean Gamma.avg
      fun_prop
    intro a ha
    have hlog := continuousAt_log ((hl.trans_le ha.1).ne')
    have hM := hS.continuousAt.log (expMean_pos hn y a).ne'
    have hterm := ((continuousAt_id.mul_const (Gamma.avg y)).sub hM).const_mul p
    unfold F gammaProfile
    exact (((hlog.add continuousAt_const).sub continuousAt_const).sub
      continuousAt_const |>.add hterm).continuousWithinAt
  obtain ⟨a, ha, hmax⟩ := isCompact_Icc.exists_isMaxOn
    (show (Icc l u).Nonempty from ⟨1, min_le_right _ _, le_max_right _ _⟩) hc
  refine ⟨a, hl.trans_le ha.1, fun b hb ↦ ?_⟩
  by_cases hmem : b ∈ Icc l u
  · exact hmax hmem
  · have hb₁ : F b < F 1 := by
      by_cases hbl : l ≤ b
      · exact hR b ((le_max_left _ _).trans (lt_of_not_ge fun hbu ↦ hmem ⟨hbl, hbu⟩).le)
      · apply hball _ hb
        simpa [Real.dist_eq, abs_of_pos (show 0 < b from hb)] using
          (lt_of_not_ge hbl).trans_le (min_le_left _ _)
    exact hb₁.le.trans (hmax ⟨min_le_right _ _, le_max_right _ _⟩)

/-- The held-shape transformed-gamma face has a greatest finite height
on every nonconstant log sample. Reflection gives the inverse face. -/
theorem held_lower_gamma_optimum {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    (hne : ∃ i j, y i ≠ y j) {p : ℝ} (hp : 0 < p) :
    ∃ a > 0, ∃ m, ∀ b > 0, ∀ t, gammaFace y p b t ≤ gammaFace y p a m := by
  obtain ⟨a, ha, hmax⟩ := profile_attains hn y hne hp
  refine ⟨a, ha, log (expMean y a) / a, fun b hb t ↦ ?_⟩
  rw [(gamma_profile_spec hn y hp ha).2]
  exact ((gamma_profile_spec hn y hp hb).1 t).trans (hmax hb)

private theorem held_constant_unbounded {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ)
    {p : ℝ} (hp : 0 < p) (hc : ∀ i j, y i = y j) :
    ∀ M : ℝ, ∃ z ∈ heldDomain, M < heldObjective y p z := by
  let v := y ⟨0, hn⟩
  let C := -Beta.logBeta (p, p) + p * log (sigmoid 0) + p * log (1 - sigmoid 0)
  intro M
  let a := exp (M + 1 - C)
  have hN : (n : ℝ) ≠ 0 := by exact_mod_cast hn.ne'
  have hy : y = fun _ ↦ v := funext fun i ↦ hc i ⟨0, hn⟩
  refine ⟨(v, a, p), ⟨exp_pos _, hp⟩, ?_⟩
  unfold heldObjective
  rw [hy]
  simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul,
    mul_div_cancel_left₀ _ hN, GBTGB2.logDensity, sub_self, mul_zero, a, log_exp, C]
  linarith

/-- At held shape3, constant samples have unbounded likelihood. On a
nonconstant sample the finite stationary comparison is against the
optimized gamma and full-contact Pareto heights, including equality. -/
theorem shape3_criterion {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) {p : ℝ}
    (hp : 0 < p) :
    let F := heldObjective y p
    ((∀ i j, y i = y j) → ∀ M : ℝ, ∃ z ∈ heldDomain, M < F z) ∧
    ((∃ i j, y i ≠ y j) →
      ∃ j : Fin n, (∀ i, y j ≤ y i) ∧
        ∃ a > 0, ∃ m, (∀ b > 0, ∀ t, gammaFace y p b t ≤ gammaFace y p a m) ∧
          ((∃ z ∈ heldDomain, IsMaxOn F heldDomain z) ↔
            ∃ z ∈ heldDomain, HasFDerivAt (𝕜 := ℝ) F 0 z ∧
              -1 - log (Gamma.avg y - y j) ≤ F z ∧ gammaFace y p a m ≤ F z)) := by
  intro F
  refine ⟨held_constant_unbounded hn y hp, fun hne ↦ ?_⟩
  obtain ⟨j, _, hj⟩ := Finset.exists_min_image Finset.univ y ⟨⟨0, hn⟩, Finset.mem_univ _⟩
  have hj' (i : Fin n) : y j ≤ y i := hj i (Finset.mem_univ _)
  obtain ⟨a, ha, m, hmax⟩ := held_lower_gamma_optimum hn y hne hp
  refine ⟨j, hj', a, ha, m, hmax, (held_lower_stationary_criterion hn y hne j hj' hp).trans ?_⟩
  constructor
  · rintro ⟨z, hz, hzero, hE, hG⟩
    have hd := (held_differentiableAt y hp hz).hasFDerivAt
    change fderiv ℝ (heldObjective y p) z = 0 at hzero
    rw [hzero] at hd
    exact ⟨z, hz, hd, hE, hG a ha m⟩
  · rintro ⟨z, hz, hzero, hE, hG⟩
    exact ⟨z, hz, hzero.fderiv, hE, fun b hb t ↦ (hmax b hb t).trans hG⟩

/-- At held shape1, constants give unbounded likelihood and the two
optimized values on nonconstant data are inverse transformed gamma
and the full-contact power face. The finite chart uses negative log scale. -/
theorem shape1_criterion {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) {q : ℝ}
    (hq : 0 < q) :
    let y' := fun i ↦ -y i
    let F := heldObjective y' q
    ((∀ i j, y i = y j) → ∀ M : ℝ, ∃ z ∈ heldDomain, M < F z) ∧
    ((∃ i j, y i ≠ y j) →
      ∃ j : Fin n, (∀ i, y i ≤ y j) ∧
        ∃ a > 0, ∃ m, (∀ b > 0, ∀ t, gammaFace y' q b t ≤ gammaFace y' q a m) ∧
          ((∃ z ∈ heldDomain, IsMaxOn F heldDomain z) ↔
            ∃ z ∈ heldDomain, HasFDerivAt (𝕜 := ℝ) F 0 z ∧
              -1 - log (y j - Gamma.avg y) ≤ F z ∧ gammaFace y' q a m ≤ F z)) := by
  have havg : Gamma.avg (fun i ↦ -y i) = -Gamma.avg y := by
    simp only [Gamma.avg, Finset.sum_neg_distrib, neg_div]
  have hne (a b : ℝ) : -a ≠ -b ↔ a ≠ b :=
    not_congr (show -a = -b ↔ a = b from neg_inj)
  simpa only [havg, neg_sub_neg, neg_le_neg_iff, neg_inj, hne] using
    shape3_criterion hn (fun i ↦ -y i) hq

end
end UnivariateML.GB2CHeld
end
