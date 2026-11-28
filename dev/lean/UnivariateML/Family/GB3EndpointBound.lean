module

public import UnivariateML.Family.GBEndpointTrace
public import UnivariateML.Family.GBHeldScaleShape1
public import UnivariateML.Family.Endpoint3GeneralizedBetaHeldPower
public import UnivariateML.Generic.GB3Concentration
public import Mathlib.MeasureTheory.Function.JacobianOneDim
public import Mathlib.Analysis.Convex.SpecificFunctions.Basic

import Mathlib.Tactic

/-!
# Generalized beta with a free endpoint

## Deviations

The singular branch classifies joint likelihood rates. It does not
enumerate the weak limits available on that branch. Regular collapse is
expressed as vanishing tail probability on the log-distance scale.
The held upper-shape join here covers the subunit, unit and constant
branches of the free-endpoint problem.
-/

@[expose] public section

open Set Real MeasureTheory Filter
open scoped Topology

namespace UnivariateML.GB3EndpointBound

open GBEndpointTrace (endpointObjective endpointTrace endpointExtended)

open GB3Concentration (powered_beta_normalized)

private noncomputable abbrev logDensity := GB3Concentration.poweredBetaLogDensity

private theorem sample_bound {n : ℕ} {d : Fin n → ℝ}
    (hd : ∀ i, 0 ≤ d i) (hzero : ∃ i, d i = 0) (hpos : ∃ i, 0 < d i) :
    ∃ C, ∀ p q a s : ℝ, 0 < p → 1 ≤ q → 0 < a → 0 < s →
      endpointObjective d p q a s ≤ C := by
  obtain ⟨i, hi⟩ := hzero
  obtain ⟨j, hj⟩ := hpos
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr (Nat.zero_lt_of_lt i.isLt)
  let t := (2 * (n : ℝ))⁻¹
  have ht : 0 < t := by positivity
  have hn : 1 ≤ (n : ℝ) := by exact_mod_cast Nat.succ_le_of_lt (Nat.zero_lt_of_lt i.isLt)
  have ht₁ : t ≤ 1 := (inv_le_one₀ (by positivity)).mpr (by linarith)
  have htN : t * (n : ℝ) = 1 / 2 := by dsimp [t]; field_simp [hN.ne']
  let δ := t * d j / 2
  have hδ : 0 < δ := by dsimp [δ]; positivity
  refine ⟨max 0 (2 * (n : ℝ) * log δ⁻¹), ?_⟩
  intro p q a s hp hq ha hs
  let f := logDensity p q a
  let y (k : Fin n) := d k + s
  have hy (k) : 0 < y k := add_pos_of_nonneg_of_pos (hd k) hs
  have hsum : endpointObjective d p q a s = ∑ k, f (y k) := rfl
  rw [hsum]
  by_cases hS : 0 ≤ ∑ k, f (y k)
  swap
  · exact (le_of_not_ge hS).trans (le_max_left _ _)
  obtain ⟨k, _, hk⟩ := Finset.exists_max_image Finset.univ (fun k ↦ f (y k))
    ⟨i, Finset.mem_univ _⟩
  let H := f (y k)
  have hk' (l : Fin n) : f (y l) ≤ H := hk l (Finset.mem_univ _)
  have hUpper : ∑ l, f (y l) ≤ (n : ℝ) * H := by
    simpa [nsmul_eq_mul] using Finset.sum_le_sum (s := Finset.univ) (fun l _ ↦ hk' l)
  have hH : 0 ≤ H := nonneg_of_mul_nonneg_right (hS.trans hUpper) hN
  have hlower (l : Fin n) : (1 - (n : ℝ)) * H ≤ f (y l) := by
    have h := Finset.single_le_sum (s := Finset.univ)
      (f := fun m : Fin n ↦ H - f (y m)) (fun m _ ↦ sub_nonneg.mpr (hk' m)) (Finset.mem_univ l)
    rw [Finset.sum_sub_distrib] at h
    simp only [Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] at h
    linarith
  have hdist : ∃ l, d j / 2 ≤ |y l - y k| := by
    by_cases h : d j / 2 ≤ |y i - y k|
    · exact ⟨i,h⟩
    · refine ⟨j, ?_⟩
      have h₁ := le_abs_self (y k - y i)
      rw [abs_sub_comm] at h₁
      have h₂ := le_abs_self (y j - y k)
      simp only [y, hi, zero_add] at h₁ h₂ h
      linarith
  obtain ⟨l, hl⟩ := hdist
  have hne : y l - y k ≠ 0 := by
    intro h
    rw [h, abs_zero] at hl
    linarith
  let b := y k + t * (y l - y k)
  let S := Icc (min (y k) b) (max (y k) b)
  have hb : 0 < b := by
    dsimp [b]
    rw [show y k + t * (y l - y k) = (1-t) * y k + t * y l by ring]
    exact add_pos_of_nonneg_of_pos (mul_nonneg (sub_nonneg.mpr ht₁) (hy k).le) (mul_pos ht (hy l))
  have hsub : S ⊆ Ioi 0 := fun _ hz ↦ (lt_min (hy k) hb).trans_le hz.1
  have hpoint (z : ℝ) (hz : z ∈ S) : exp (H / 2) ≤ exp (f z) := by
    let u := (z - y k) / (y l - y k)
    have hu : 0 ≤ u ∧ u ≤ t := by
      rcases lt_or_gt_of_ne hne with h | h
      · have hb' : b ≤ y k := by dsimp [b]; linarith [mul_neg_of_pos_of_neg ht h]
        have hz' : b ≤ z ∧ z ≤ y k := by simpa [S, min_eq_right hb', max_eq_left hb'] using hz
        exact ⟨div_nonneg_of_nonpos (sub_nonpos.mpr hz'.2) h.le,
          (div_le_iff_of_neg h).mpr (by dsimp [b] at hz'; linarith [hz'.1])⟩
      · have hb' : y k ≤ b := by dsimp [b]; linarith [mul_pos ht h]
        have hz' : y k ≤ z ∧ z ≤ b := by simpa [S, min_eq_left hb', max_eq_right hb'] using hz
        exact ⟨div_nonneg (sub_nonneg.mpr hz'.1) h.le,
          (div_le_iff₀ h).mpr (by dsimp [b] at hz'; linarith [hz'.2])⟩
    have he : (1 - u) * y k + u * y l = z := by dsimp [u]; field_simp [hne] <;> ring
    have h := (GB3Concentration.powered_beta_log_concave (p := p) hq ha).2 (hy k) (hy l)
      (sub_nonneg.mpr (hu.2.trans ht₁)) hu.1 (by ring : 1-u+u=1)
    change (1-u)*H + u*f (y l) ≤ f ((1-u)*y k+u*y l) at h
    rw [he] at h
    apply exp_le_exp.mpr
    have h₁ := mul_le_mul_of_nonneg_left (hlower l) hu.1
    have h₂ := mul_le_mul_of_nonneg_right hu.2 hN.le
    have h₃ := mul_le_mul_of_nonneg_right (h₂.trans (le_of_eq htN)) hH
    nlinarith only [h, h₁, h₃]
  obtain ⟨hI,hNorm⟩ := powered_beta_normalized hp (zero_lt_one.trans_le hq) ha
  have hle := setIntegral_mono_on (μ := volume)
    (integrableOn_const (by simp [S] : volume S ≠ ⊤))
    (hI.mono_set hsub) measurableSet_Icc hpoint
  have hmass := setIntegral_mono_set hI (ae_of_all _ fun z ↦ (exp_pos (f z)).le)
    (ae_of_all _ hsub)
  have hmass' := hle.trans (hmass.trans_eq hNorm)
  have hlen : max (y k) b - min (y k) b = t * |y l - y k| := by
    rw [max_sub_min_eq_abs]
    rw [show b - y k = t * (y l - y k) by dsimp [b]; ring, abs_mul, abs_of_pos ht]
  rw [setIntegral_const, measureReal_def, volume_Icc,
    ENNReal.toReal_ofReal (sub_nonneg.mpr (le_trans (min_le_left _ _) (le_max_left _ _))),
    hlen, smul_eq_mul] at hmass'
  have hδ' : δ ≤ t * |y l - y k| := by
    simpa [δ, mul_div_assoc] using mul_le_mul_of_nonneg_left hl ht.le
  have hExp : exp (H / 2) ≤ δ⁻¹ := by
    rw [← one_div, le_div_iff₀ hδ]
    exact (mul_le_mul_of_nonneg_left hδ' (exp_pos _).le).trans (by
      simpa only [mul_comm] using hmass')
  have hLog := log_le_log (exp_pos _) hExp
  rw [log_exp] at hLog
  exact hUpper.trans ((show (n : ℝ) * H ≤ 2 * (n : ℝ) * log δ⁻¹ by
    nlinarith [mul_le_mul_of_nonneg_left hLog hN.le]).trans (le_max_right _ _))

private theorem unit_density (p a y : ℝ) :
    logDensity p 1 a y = log a - Beta.logBeta (p, 1) - p*a*y := by
  simp [logDensity, GB3Concentration.poweredBetaLogDensity]

private theorem unit_shift {n : ℕ} (d : Fin n → ℝ) {p a : ℝ}
    (hp : 0 < p) (ha : 0 < a) :
    endpointObjective d p 1 a 0 = endpointObjective d p 1 a (p*a)⁻¹ + n := by
  have he (i : Fin n) :
      logDensity p 1 a (d i + 0) = logDensity p 1 a (d i + (p*a)⁻¹) + 1 := by
    simp only [unit_density, add_zero, mul_add, mul_inv_cancel₀ (mul_ne_zero hp.ne' ha.ne')]
    ring
  change (∑ i, logDensity p 1 a (d i + 0)) = (∑ i, logDensity p 1 a (d i + (p*a)⁻¹)) + n
  simp_rw [he]
  simp [Finset.sum_add_distrib, nsmul_eq_mul]

private theorem regular_upper {n : ℕ} {d : Fin n → ℝ} (hd : ∀ i, 0 ≤ d i)
    (hzero : ∃ i, d i = 0) (hpos : ∃ i, 0 < d i) :
    ∃ C, ∀ p q a s : ℝ, 0 < p → 1 ≤ q → 0 < a →
      (0 < s ∨ (s = 0 ∧ q = 1)) → endpointObjective d p q a s ≤ C := by
  obtain ⟨C,hC⟩ := sample_bound hd hzero hpos
  refine ⟨C + n, fun p q a s hp hq ha hs ↦ ?_⟩
  rcases hs with h | ⟨rfl,rfl⟩
  · exact (hC p q a s hp hq ha h).trans (le_add_of_nonneg_right (Nat.cast_nonneg _))
  · rw [unit_shift d hp ha]
    exact add_le_add (hC p 1 a (p*a)⁻¹ hp le_rfl ha (by positivity)) le_rfl

private theorem regular_divergence_collapse {n : ℕ} (hn : 0 < n)
    {ι : Type*} {l : Filter ι} {p q a s : ι → ℝ}
    (hdom : ∀ᶠ j in l, 0 < p j ∧ 1 ≤ q j ∧ 0 < a j ∧
      (0 < s j ∨ (s j = 0 ∧ q j = 1)))
    (hdiv : Tendsto (fun j ↦ endpointObjective (fun _ : Fin n ↦ 0)
      (p j) (q j) (a j) (s j)) l atTop) :
    ∀ ε > 0, Tendsto (fun j ↦ ∫ y in
      (if q j = 1 then Ici 0 else Ioi 0) ∩ {y | ε ≤ |y - s j|},
        exp (logDensity (p j) (q j) (a j) y)) l (𝓝 0) := by
  let f := fun j ↦ logDensity (p j) (q j) (a j)
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hL : Tendsto (fun j ↦ f j (s j)) l atTop := by
    apply (tendsto_const_mul_atTop_of_pos hN).mp
    simpa only [endpointObjective, f, logDensity, GB3Concentration.poweredBetaLogDensity, zero_add,
      Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] using hdiv
  intro ε hε
  have hH : Tendsto (fun j ↦ exp ((f j (s j) + log ε)/2)) l atTop :=
    tendsto_exp_atTop.comp
      ((tendsto_atTop_add_const_right _ (log ε) hL).atTop_div_const (by norm_num))
  have hlim : Tendsto (fun j ↦ 2 / exp ((f j (s j) + log ε)/2)) l (𝓝 0) := by
    simpa [div_eq_mul_inv] using (tendsto_inv_atTop_zero.comp hH).const_mul (2 : ℝ)
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hlim
  · exact .of_forall fun j ↦ setIntegral_nonneg_of_ae_restrict
      (ae_of_all _ fun _ ↦ (exp_pos _).le)
  · filter_upwards [hdom, (tendsto_exp_atTop.comp hL).eventually_gt_atTop ε⁻¹] with j hj hj'
    let D := if q j = 1 then Ici (0 : ℝ) else Ioi 0
    have hD : MeasurableSet D := by unfold D; split_ifs <;> measurability
    have hs : s j ∈ D := by
      unfold D
      split_ifs with h
      · rcases hj.2.2.2 with h | h
        · exact h.le
        · exact h.1.ge
      · exact hj.2.2.2.resolve_right (fun hs ↦ h hs.2)
    have hnrm := powered_beta_normalized hj.1 (zero_lt_one.trans_le hj.2.1) hj.2.2.1
    have hC : ConcaveOn ℝ D (f j) := by
      unfold D
      split_ifs with h
      · refine ⟨convex_Ici _, ?_⟩
        intro x hx y hy b c hb hc hbc
        dsimp [f]
        simp only [h, unit_density, smul_eq_mul]
        calc
          _ = (b+c) * (log (a j) - Beta.logBeta (p j, 1)) -
              p j * a j * (b*x+c*y) := by ring
          _ ≤ _ := by rw [hbc, one_mul]
      · exact GB3Concentration.powered_beta_log_concave hj.2.1 hj.2.2.1
    have hI : IntegrableOn (fun y ↦ exp (f j y)) D := by
      unfold D
      split_ifs
      · exact (integrableOn_Ici_iff_integrableOn_Ioi (by finiteness)).mpr hnrm.1
      · exact hnrm.1
    have hNorm : (∫ y in D, exp (f j y)) = 1 := by
      unfold D
      split_ifs
      · rw [integral_Ici_eq_integral_Ioi]
        exact hnrm.2
      · exact hnrm.2
    exact GB3Concentration.tail_bound hD hC hs hε hI hNorm hj'

private theorem subunit_necessary {n : ℕ} {d : Fin n → ℝ} (hd : ∀ i, 0 ≤ d i)
    (hzero : ∃ i, d i = 0) (hpos : ∃ i, 0 < d i) {ι : Type*} {l : Filter ι}
    {p q a s : ι → ℝ}
    (hdom : ∀ᶠ j in l, 0 < p j ∧ 0 < q j ∧ 0 < a j ∧
      (0 < s j ∨ (s j = 0 ∧ q j = 1))) :
    Tendsto (fun j ↦ endpointObjective d (p j) (q j) (a j) (s j)) l atTop ↔
      (∀ᶠ j in l, q j < 1) ∧ Tendsto s l (𝓝 0) ∧
      Tendsto (fun j ↦ endpointTrace d (p j) (q j) (a j) (s j)) l atTop := by
  have hf (hq : ∀ᶠ j in l, q j < 1) :=
    GBEndpointTrace.subunit_endpoint_divergence_iff hd (by
      filter_upwards [hdom,hq] with j h hq
      exact ⟨h.1,h.2.1,hq,h.2.2.1,h.2.2.2.resolve_right (fun h ↦ hq.ne h.2)⟩)
  constructor
  · intro h
    obtain ⟨C,hC⟩ := regular_upper hd hzero hpos
    have hq : ∀ᶠ j in l, q j < 1 := by
      filter_upwards [hdom,h.eventually_gt_atTop C] with j hj hL
      exact lt_of_not_ge fun h ↦ hL.not_ge (hC _ _ _ _ hj.1 h hj.2.2.1 hj.2.2.2)
    exact ⟨hq,(hf hq).mp h⟩
  · exact fun ⟨hq,hr⟩ ↦ (hf hq).mpr hr

private theorem constant_divergence_iff {n : ℕ} (hn : 0 < n)
    {ι : Type*} {l : Filter ι} {p q a s : ι → ℝ} :
    Tendsto (fun j ↦ endpointObjective (fun _ : Fin n ↦ 0) (p j) (q j) (a j) (s j))
      l atTop ↔ Tendsto (fun j ↦ logDensity (p j) (q j) (a j) (s j)) l atTop := by
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  simpa only [endpointObjective, logDensity, GB3Concentration.poweredBetaLogDensity, zero_add,
    Finset.sum_const, Finset.card_univ, Fintype.card_fin, nsmul_eq_mul] using
    (tendsto_const_mul_atTop_of_pos (f := fun j ↦ logDensity (p j) (q j) (a j) (s j)) hN)

private theorem fixed_power_unit_collapse {n : ℕ} (hn : 0 < n) {a : ℝ} (ha : 0 < a) :
    Tendsto (fun p : ℝ ↦ endpointObjective (fun _ : Fin n ↦ 0) p 1 a 0) atTop atTop := by
  apply (constant_divergence_iff hn).mpr
  have h := tendsto_log_atTop.comp (tendsto_id.atTop_mul_const ha)
  apply h.congr'
  filter_upwards [eventually_gt_atTop (0 : ℝ)] with p hp
  have hβ : Beta.logBeta (p, 1) = -log p := by
    unfold Beta.logBeta Beta.normalizer
    dsimp
    rw [Gamma_one, mul_one, Gamma_add_one hp.ne',
      log_div (Gamma_pos_of_pos hp).ne' (mul_ne_zero hp.ne' (Gamma_pos_of_pos hp).ne'),
      log_mul hp.ne' (Gamma_pos_of_pos hp).ne']
    ring
  simp [unit_density, hβ, log_mul hp.ne' ha.ne', add_comm]

private theorem fixed_power_regular_collapse {n : ℕ} (hn : 0 < n) {a q : ℝ}
    (ha : 0 < a) (hq : 1 ≤ q) :
    Tendsto (fun p : ℝ ↦ endpointObjective (fun _ : Fin n ↦ 0)
      p q a (-log (1-p⁻¹)/a)) atTop atTop := by
  have H := Endpoint3GeneralizedBetaHeldPower.constant_first_shape_path hn
    (v := 1) one_pos (zero_lt_one.trans_le hq) ha
  apply H.congr'
  filter_upwards [eventually_gt_atTop (1 : ℝ)] with p hp
  have hp' : 0 < p := one_pos.trans hp
  have hz : 0 < 1-p⁻¹ := sub_pos.mpr ((inv_lt_one₀ hp').mpr hp)
  let b := 1/(1-p⁻¹)^a⁻¹
  have hb : 0 < b := div_pos one_pos (rpow_pos_of_pos hz _)
  have he : log b = -log (1-p⁻¹)/a := by
    dsimp [b]
    rw [one_div,log_inv,log_rpow hz]
    ring
  change Endpoint2GeneralizedBeta.logLik (fun _ : Fin n ↦ 1) b p q a = _
  rw [GBEndpointTrace.endpoint_objective_eq (M := 1) (fun _ ↦ one_pos) one_pos hb]
  simp [he]

/-- Holding the first shape allows the subunit contact spike on every
sample and regular concentration on constants. The strict-support
likelihood test is joint in the moving upper shape, power and slack. -/
theorem held_shape1_failure (hn : 0 < n) {d : Fin n → ℝ} (hd : ∀ i, 0 ≤ d i)
    (hzero : ∃ i, d i = 0) {p : ℝ} (hp : 0 < p) :
    (∀ q > 0, ∀ a s, endpointExtended d p q a s = ⊤ ↔ 0 < a ∧ s = 0 ∧ q < 1) ∧
    (∀ q ∈ Ioo 0 1, ∀ a > 0, Tendsto (endpointObjective d p q a) (𝓝[>] 0) atTop) ∧
    (∀ {l : Filter ℕ} {q a s : ℕ → ℝ},
      (∀ᶠ j in l, 0 < q j ∧ q j < 1 ∧ 0 < a j ∧ 0 < s j) →
      (Tendsto (fun j ↦ endpointObjective d p (q j) (a j) (s j)) l atTop ↔
        Tendsto s l (𝓝 0) ∧ Tendsto (fun j ↦ endpointTrace d p (q j) (a j) (s j)) l atTop)) ∧
    ((∃ i, 0 < d i) → ∀ {l : Filter ℕ} {q a s : ℕ → ℝ},
      (∀ᶠ j in l, 0 < q j ∧ 0 < a j ∧ (0 < s j ∨ (s j = 0 ∧ q j = 1))) →
      (Tendsto (fun j ↦ endpointObjective d p (q j) (a j) (s j)) l atTop ↔
        (∀ᶠ j in l, q j < 1) ∧ Tendsto s l (𝓝 0) ∧
        Tendsto (fun j ↦ endpointTrace d p (q j) (a j) (s j)) l atTop)) ∧
    ((∀ i, d i = 0) →
      (∀ q ≥ 1, Tendsto (fun a : ℝ ↦ endpointObjective d p q a a⁻¹) atTop atTop) ∧
      ∀ {l : Filter ℕ} {q a s : ℕ → ℝ},
        (∀ᶠ j in l, 1 ≤ q j ∧ 0 < a j ∧ (0 < s j ∨ (s j = 0 ∧ q j = 1))) →
        let rate := fun j ↦ log (a j) - Beta.logBeta (p,q j) - p*a j*s j +
          (q j-1)*log (1-exp (-(a j*s j)))
        (Tendsto (fun j ↦ endpointObjective d p (q j) (a j) (s j)) l atTop ↔
          Tendsto rate l atTop) ∧
        (Tendsto rate l atTop → ∀ ε > 0, Tendsto (fun j ↦
          ∫ y in (if q j = 1 then Ici 0 else Ioi 0) ∩ {y | ε ≤ |y-s j|},
            exp (log (a j) - Beta.logBeta (p,q j) - p*a j*y +
              (q j-1)*log (1-exp (-(a j*y))))) l (𝓝 0))) := by
  refine ⟨fun q hq ↦ (GBEndpointTrace.fixed_beta_shapes_failure hn hd hzero hp hq).1,
    fun q hq ↦ ((GBEndpointTrace.fixed_beta_shapes_failure hn hd hzero hp hq.1).2.1 hq.2).1,
    ?_, ?_, ?_⟩
  · intro l q a s hdom
    exact GBEndpointTrace.subunit_endpoint_divergence_iff hd
      (hdom.mono fun _ h ↦ ⟨hp,h⟩)
  · intro hpos l q a s hdom
    exact subunit_necessary hd hzero hpos (hdom.mono fun _ h ↦ ⟨hp,h⟩)
  · intro hc
    refine ⟨fun q hq ↦ ((GBEndpointTrace.fixed_beta_shapes_failure hn hd hzero hp
      (zero_lt_one.trans_le hq)).2.2 hq).2 hc |>.1, ?_⟩
    intro l q a s hdom rate
    rw [show d = fun _ ↦ 0 from funext hc]
    have hiff := constant_divergence_iff (l := l) (p := fun _ ↦ p) (q := q) (a := a) (s := s) hn
    exact ⟨hiff, fun h ↦ regular_divergence_collapse hn
      (hdom.mono fun _ h ↦ ⟨hp,h⟩) (hiff.mpr h)⟩

/-- Holding the power leaves the subunit contact spike as the only
divergence on nonconstant samples. Constants also have a regular
concentration path and a joint rate test. -/
theorem held_shape3_failure (hn : 0 < n) {d : Fin n → ℝ} (hd : ∀ i, 0 ≤ d i)
    (hzero : ∃ i, d i = 0) {a : ℝ} (ha : 0 < a) :
    (∀ p > 0, ∀ q > 0, ∀ s, endpointExtended d p q a s = ⊤ ↔ s = 0 ∧ q < 1) ∧
    (∀ p > 0, ∀ q ∈ Ioo 0 1, Tendsto (endpointObjective d p q a) (𝓝[>] 0) atTop) ∧
    (∀ {l : Filter ℕ} {p q s : ℕ → ℝ},
      (∀ᶠ j in l, 0 < p j ∧ 0 < q j ∧ q j < 1 ∧ 0 < s j) →
      (Tendsto (fun j ↦ endpointObjective d (p j) (q j) a (s j)) l atTop ↔
        Tendsto s l (𝓝 0) ∧ Tendsto (fun j ↦ endpointTrace d (p j) (q j) a (s j)) l atTop)) ∧
    ((∃ i, 0 < d i) → ∀ {l : Filter ℕ} {p q s : ℕ → ℝ},
      (∀ᶠ j in l, 0 < p j ∧ 0 < q j ∧ (0 < s j ∨ (s j = 0 ∧ q j = 1))) →
      (Tendsto (fun j ↦ endpointObjective d (p j) (q j) a (s j)) l atTop ↔
        (∀ᶠ j in l, q j < 1) ∧ Tendsto s l (𝓝 0) ∧
        Tendsto (fun j ↦ endpointTrace d (p j) (q j) a (s j)) l atTop)) ∧
    ((∀ i, d i = 0) →
      Tendsto (fun p : ℝ ↦ endpointObjective d p 1 a 0) atTop atTop ∧
      (∀ q ≥ 1, Tendsto (fun p : ℝ ↦ endpointObjective d p q a (-log (1-p⁻¹)/a)) atTop atTop) ∧
      ∀ {l : Filter ℕ} {p q s : ℕ → ℝ},
        (∀ᶠ j in l, 0 < p j ∧ 1 ≤ q j ∧ (0 < s j ∨ (s j = 0 ∧ q j = 1))) →
        let rate := fun j ↦ log a - Beta.logBeta (p j,q j) - p j*a*s j +
          (q j-1)*log (1-exp (-(a*s j)))
        (Tendsto (fun j ↦ endpointObjective d (p j) (q j) a (s j)) l atTop ↔
          Tendsto rate l atTop) ∧
        (Tendsto rate l atTop → ∀ ε > 0, Tendsto (fun j ↦
          ∫ y in (if q j = 1 then Ici 0 else Ioi 0) ∩ {y | ε ≤ |y-s j|},
            exp (log a - Beta.logBeta (p j,q j) - p j*a*y +
              (q j-1)*log (1-exp (-(a*y))))) l (𝓝 0))) := by
  refine ⟨?_, ?_, ?_, ?_, ?_⟩
  · intro p hp q hq s
    simpa [ha] using (GBEndpointTrace.fixed_beta_shapes_failure hn hd hzero hp hq).1 a s
  · intro p hp q hq
    exact ((GBEndpointTrace.fixed_beta_shapes_failure hn hd hzero hp hq.1).2.1 hq.2).1 a ha
  · intro l p q s hdom
    exact GBEndpointTrace.subunit_endpoint_divergence_iff hd
      (hdom.mono fun _ h ↦ ⟨h.1,h.2.1,h.2.2.1,ha,h.2.2.2⟩)
  · intro hpos l p q s hdom
    exact subunit_necessary hd hzero hpos (hdom.mono fun _ h ↦ ⟨h.1,h.2.1,ha,h.2.2⟩)
  · intro hc
    rw [show d = fun _ ↦ 0 from funext hc]
    refine ⟨fixed_power_unit_collapse hn ha, fun q hq ↦
      fixed_power_regular_collapse hn ha hq, ?_⟩
    intro l p q s hdom rate
    have hiff := constant_divergence_iff (l := l) (p := p) (q := q) (a := fun _ ↦ a) (s := s) hn
    exact ⟨hiff, fun h ↦ regular_divergence_collapse hn
      (hdom.mono fun _ h ↦ ⟨h.1,h.2.1,ha,h.2.2⟩) (hiff.mpr h)⟩

open Endpoint2GeneralizedBeta (logLik)

/-- The constant stratum has an unbounded feasible path and an exact joint
rate test. Each finite superlevel on the nonconstant stratum is compact. -/
theorem held_scale_shape1_failure (hn : 0 < n) {x : Fin n → ℝ} {b p : ℝ}
    (hx : ∀ i, x i ∈ Ioo (0 : ℝ) b) (hp : 0 < p) :
    let D := Ioi (0 : ℝ) ×ˢ Ioi (0 : ℝ)
    let L := fun v : ℝ × ℝ ↦ logLik x b p v.1 v.2
    ((∀ c : ℝ, IsCompact {v ∈ D | c ≤ L v}) ↔ ∃ i j, x i ≠ x j) ∧
    ∀ z, (∀ i, x i = z) →
      let y := log (b / z)
      Tendsto (fun a : ℝ ↦ L (p * exp (a * y), a)) atTop atTop ∧
      ∀ {l : Filter ℕ} {q a : ℕ → ℝ},
        (∀ᶠ j in l, (q j, a j) ∈ D) →
        (Tendsto (fun j ↦ L (q j, a j)) l atTop ↔
          Tendsto q l atTop ∧ Tendsto a l atTop ∧
          Tendsto (fun j ↦ log (a j) + p * log (q j * exp (-(a j * y))) -
            log (Gamma p) + (q j - 1) * log (1 - exp (-(a j * y)))) l atTop) ∧
        (Tendsto (fun j ↦ L (q j, a j)) l atTop → ∀ ε > 0,
          Tendsto (fun j ↦ ∫ u in Ioi (0 : ℝ) ∩ {u | ε ≤ |u-y|},
            exp (log (a j) - Beta.logBeta (p,q j) - p*a j*u +
              (q j-1)*log (1-exp (-(a j*u))))) l (𝓝 0)) := by
  intro D L
  let i₀ : Fin n := ⟨0, hn⟩
  have hray (z : ℝ) (hz : ∀ i, x i = z) :
      Tendsto (fun a : ℝ ↦ L (p * exp (a * log (b / z)), a)) atTop atTop := by
    have h := hx i₀
    rw [hz i₀] at h
    have he : x = fun _ ↦ z := funext hz
    simpa [L, he] using
      Endpoint3GeneralizedBeta.held_scale_first_shape_constant_path hn h.1 h.2 hp
  refine ⟨⟨?_, fun h c ↦ GBHeldScaleShape1.held_scale_shape1_compact_superlevels
    hn hx hp h c⟩, ?_⟩
  · intro h
    by_contra! he
    let z := x i₀
    let path := fun a : ℝ ↦ (p * exp (a * log (b / z)), a)
    have hmem : ∀ᶠ a in atTop, path a ∈ {v ∈ D | (0 : ℝ) ≤ L v} := by
      filter_upwards [eventually_gt_atTop (0 : ℝ),
        (hray z (fun i ↦ he i i₀)).eventually_ge_atTop 0] with a ha hL
      exact ⟨⟨mul_pos hp (exp_pos _), ha⟩, hL⟩
    have hk := (h 0).image (continuous_snd : Continuous (Prod.snd : ℝ × ℝ → ℝ))
    obtain ⟨M, hM⟩ := hk.bddAbove
    obtain ⟨a, ha, ham⟩ := (hmem.and (eventually_gt_atTop M)).exists
    exact ham.not_ge (hM ⟨path a, ha, rfl⟩)
  · intro z hz y
    refine ⟨hray z hz, ?_⟩
    intro l q a hdom
    have h := hx i₀
    rw [hz i₀] at h
    have he : x = fun _ ↦ z := funext hz
    have hiff := GBHeldScaleShape1.held_scale_shape1_constant_rate hn h.1 h.2 hp hdom
    refine ⟨by simpa [L, he, y] using hiff, ?_⟩
    intro hdiv ε hε
    have hy : 0 < y := log_pos ((one_lt_div h.1).mpr h.2)
    have hq : Tendsto q l atTop := ((hiff.mp (by simpa [L, he] using hdiv))).1
    have hchart (j : ℕ) : L (q j,a j) =
        endpointObjective (fun _ : Fin n ↦ 0) p (q j) (a j) y - (n : ℝ) * log z := by
      have hb : 0 < b := h.1.trans h.2
      simpa [L, he, y, nsmul_eq_mul, h.1.ne'] using
        GBEndpointTrace.endpoint_objective_eq (x := fun _ : Fin n ↦ z)
          (fun _ ↦ h.1) h.1 hb (p := p) (q := q j) (a := a j)
    have hdiv' : Tendsto (fun j ↦ endpointObjective (fun _ : Fin n ↦ 0)
        p (q j) (a j) y) l atTop :=
      (tendsto_atTop_add_const_right _ ((n : ℝ) * log z) hdiv).congr
        (fun j ↦ by rw [hchart, sub_add_cancel])
    have hreg : ∀ᶠ j in l, 0 < p ∧ 1 ≤ q j ∧ 0 < a j ∧
        (0 < y ∨ (y = 0 ∧ q j = 1)) := by
      filter_upwards [hdom, hq.eventually_ge_atTop 1] with j hj hq'
      exact ⟨hp,hq',hj.2,.inl hy⟩
    have H := regular_divergence_collapse hn hreg hdiv' ε hε
    apply H.congr'
    filter_upwards [hq.eventually_gt_atTop 1] with j hj
    simp only [if_neg (ne_of_gt hj), logDensity, GB3Concentration.poweredBetaLogDensity]

set_option maxHeartbeats 500000 in
-- The restricted branches share the same feasible chart and contact convention.
/-- For held upper shape the subunit branch is unbounded on every
sample. The attained unit ridge exhausts the finite unit winners on
nonconstant samples. A constant sample has a regular collapsing ray
at every held upper shape at least one. -/
theorem held_shape2_singular_unit_constant (hn : 0 < n) {d : Fin n → ℝ}
    (hd : ∀ i, 0 ≤ d i) (hzero : ∃ i, d i = 0) {q : ℝ} (hq : 0 < q) :
    let D := Ioi (0 : ℝ) ×ˢ (Ioi (0 : ℝ) ×ˢ (if q = 1 then Ici 0 else Ioi 0))
    let F := fun v : ℝ × ℝ × ℝ ↦ endpointObjective d v.1 q v.2.1 v.2.2
    (∀ p a s, 0 < p → (endpointExtended d p q a s = ⊤ ↔ 0 < a ∧ s = 0 ∧ q < 1)) ∧
    (q < 1 → ¬ BddAbove (F '' D) ∧
      ∀ {l : Filter ℕ} {p a s : ℕ → ℝ}, (∀ᶠ j in l, (p j,a j,s j) ∈ D) →
        (Tendsto (fun j ↦ F (p j,a j,s j)) l atTop ↔ Tendsto s l (𝓝 0) ∧
          Tendsto (fun j ↦ endpointTrace d (p j) q (a j) (s j)) l atTop)) ∧
    (q = 1 → (∃ i, 0 < d i) →
      (∃ v ∈ D, IsMaxOn F D v) ∧
      (∀ v ∈ D, IsMaxOn F D v ↔ v.2.2 = 0 ∧
        v.1*v.2.1 = (n : ℝ)/∑ i, d i) ∧
      ∀ a > 0, IsMaxOn F D (((n : ℝ)/∑ i, d i)/a,a,0)) ∧
    ((∀ i, d i = 0) → 1 ≤ q →
      ¬ BddAbove (F '' D) ∧ ∀ {l : Filter ℕ} {p a s : ℕ → ℝ},
        (∀ᶠ j in l, (p j,a j,s j) ∈ D) →
        let rate := fun j ↦ log (a j) - Beta.logBeta (p j,q) - p j*a j*s j +
          (q-1)*log (1-exp (-(a j*s j)))
        (Tendsto (fun j ↦ F (p j,a j,s j)) l atTop ↔ Tendsto rate l atTop) ∧
        (Tendsto rate l atTop → ∀ ε > 0, Tendsto (fun j ↦
          ∫ y in (if q = 1 then Ici 0 else Ioi 0) ∩ {y | ε ≤ |y-s j|},
            exp (log (a j) - Beta.logBeta (p j,q) - p j*a j*y +
              (q-1)*log (1-exp (-(a j*y))))) l (𝓝 0))) := by
  intro D F
  refine ⟨fun p a s hp ↦ (GBEndpointTrace.fixed_beta_shapes_failure hn hd hzero hp hq).1 a s,
    ?_, ?_, ?_⟩
  · intro hlt
    have hq' : q ≠ 1 := ne_of_lt hlt
    refine ⟨?_,?_⟩
    · rintro ⟨M,hM⟩
      have hray := ((GBEndpointTrace.fixed_beta_shapes_failure hn hd hzero one_pos hq).2.1 hlt).1
        1 one_pos
      obtain ⟨s,hs,hLs⟩ := ((show ∀ᶠ s : ℝ in 𝓝[>] 0, 0 < s from self_mem_nhdsWithin).and
        (hray.eventually_gt_atTop M)).exists
      have hDs : (1,1,s) ∈ D := ⟨one_pos,one_pos,by simpa [hq'] using hs⟩
      exact hLs.not_ge (hM ⟨(1,1,s),hDs,rfl⟩)
    · intro l p a s hmem
      exact GBEndpointTrace.subunit_endpoint_divergence_iff hd (hmem.mono fun j hj ↦
        ⟨hj.1,hq,hlt,hj.2.1,by simpa [hq'] using hj.2.2⟩)
  · rintro rfl hpos
    have hR : 0 < (n : ℝ)/∑ i, d i := div_pos (Nat.cast_pos.mpr hn)
      (Finset.sum_pos' (fun i _ ↦ hd i) (hpos.imp fun i hi ↦ ⟨Finset.mem_univ _,hi⟩))
    have H (v : ℝ × ℝ × ℝ) (hv : v ∈ D) : IsMaxOn F D v ↔
        v.2.2 = 0 ∧ v.1*v.2.1 = (n : ℝ)/∑ i, d i := by
      simpa [D, F] using GBEndpointTrace.unit_endpoint_ridge hn hd hpos v
        ⟨hv.1,hv.2.1,by simpa using hv.2.2⟩
    have Hw (a : ℝ) (ha : 0 < a) :
        (((n : ℝ)/∑ i, d i)/a,a,0) ∈ D ∧
        IsMaxOn F D (((n : ℝ)/∑ i, d i)/a,a,0) := by
      have hmem : (((n : ℝ)/∑ i, d i)/a,a,0) ∈ D :=
        ⟨div_pos hR ha,ha,by simp⟩
      exact ⟨hmem,(H _ hmem).mpr ⟨rfl,div_mul_cancel₀ _ ha.ne'⟩⟩
    exact ⟨⟨_,(Hw 1 one_pos).1,(Hw 1 one_pos).2⟩,H,fun a ha ↦ (Hw a ha).2⟩
  · intro hconst hreg
    have hray := ((GBEndpointTrace.fixed_beta_shapes_failure hn hd hzero one_pos hq).2.2
      hreg).2 hconst |>.1
    refine ⟨?_,?_⟩
    · rintro ⟨M,hM⟩
      obtain ⟨a,ha,hLa⟩ := ((eventually_gt_atTop (0 : ℝ)).and (hray.eventually_gt_atTop M)).exists
      have hDa : (1,a,a⁻¹) ∈ D := by
        refine ⟨one_pos,ha,?_⟩
        by_cases h : q = 1
        · simpa [h] using (inv_pos.mpr ha).le
        · simpa [h] using inv_pos.mpr ha
      exact hLa.not_ge (hM ⟨(1,a,a⁻¹),hDa,rfl⟩)
    · intro l p a s hdom rate
      have he : d = fun _ ↦ 0 := funext hconst
      have hiff := constant_divergence_iff (l := l) (p := p) (q := fun _ ↦ q) (a := a) (s := s) hn
      have hdom' : ∀ᶠ j in l, 0 < p j ∧ 1 ≤ q ∧ 0 < a j ∧
          (0 < s j ∨ (s j = 0 ∧ q = 1)) := by
        filter_upwards [hdom] with j hj
        refine ⟨hj.1,hreg,hj.2.1,?_⟩
        by_cases h : q = 1
        · have hsj : 0 ≤ s j := by simpa [h] using hj.2.2
          rcases hsj.lt_or_eq with hs | hs
          · exact .inl hs
          · exact .inr ⟨hs.symm,h⟩
        · exact .inl (by simpa [h] using hj.2.2)
      change (Tendsto (fun j ↦ endpointObjective d (p j) q (a j) (s j)) l atTop ↔ _) ∧ _
      rw [he]
      exact ⟨hiff,fun h ↦ regular_divergence_collapse hn hdom' (hiff.mpr h)⟩

end UnivariateML.GB3EndpointBound

end
