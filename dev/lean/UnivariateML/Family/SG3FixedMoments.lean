module

public import UnivariateML.Family.TwoPieceSGED
public import UnivariateML.Generic.SG3Interval
public import UnivariateML.Generic.SG3HalfTrace
public import Mathlib.Analysis.SpecialFunctions.Gamma.BohrMollerup
public import Mathlib.Analysis.Calculus.Deriv.MeanValue
public import Mathlib.Topology.Order.IntermediateValue

/-!
# SGED contact with fixed mean, scale and shape

The moment chart uses the signed weight difference. The right endpoint
calculation applies to the left endpoint by reflecting the observations.
-/

@[expose] public section

open Set Filter Topology Real
open scoped BigOperators

namespace UnivariateML.SG3FixedMoments

private noncomputable def width (v D z : ℝ) : ℝ := sqrt (v + D * z ^ 2)

private theorem width_sq {v D z : ℝ} (hv : 0 < v) (hE : 0 < v + D)
    (hz : z ∈ Icc (0 : ℝ) 1) : width v D z ^ 2 = v + D * z ^ 2 := by
  apply sq_sqrt
  have hz' : z ^ 2 ≤ 1 := by nlinarith [mul_nonneg hz.1 (sub_nonneg.mpr hz.2)]
  have h := add_nonneg (mul_nonneg hv.le (sub_nonneg.mpr hz'))
    (mul_nonneg hE.le (sq_nonneg z))
  linarith

/-- Each observation at a supported right half-GED contact has the
positive power penalty in the fixed-moment half trace. -/
theorem right_contact_penalty {k v D p : ℝ}
    (hk : 0 < k) (hv : 0 < v) (hE : 0 < v + D) (hp : 0 < p) :
    Tendsto (fun z : ℝ ↦
      TwoPieceSGED.powerPenalty p ((1 - z) / 2)
        (k * (z - sqrt (v + D * z ^ 2) / sqrt (v + D))))
      (𝓝[<] (1 : ℝ)) (𝓝 ((2 * k * v / (v + D)) ^ p)) := by
  let W := width v D
  let B := sqrt (v + D)
  have hB : 0 < B := sqrt_pos.mpr hE
  have hBs : B ^ 2 = v + D := sq_sqrt hE.le
  have h1 : W 1 = B := by simp [W, width, B]
  let g : ℝ → ℝ := fun z ↦ 2 * k * v * (1 + z) / (B ^ 2 * (W z / B + z))
  have hg : ContinuousAt g 1 := by
    apply ContinuousAt.div (by fun_prop)
    · unfold W width
      fun_prop
    · change B ^ 2 * (W 1 / B + 1) ≠ 0
      rw [h1, div_self hB.ne']
      positivity
  have hg1 : g 1 = 2 * k * v / (v + D) := by
    simp only [g, h1, div_self hB.ne', hBs]
    field_simp [hE.ne']
  rw [← hg1]
  apply ((hg.tendsto.mono_left nhdsWithin_le_nhds).rpow_const (Or.inr hp.le)).congr'
  have hz0 : ∀ᶠ z in 𝓝[<] (1 : ℝ), 0 < z :=
    mem_nhdsWithin_of_mem_nhds (Ioi_mem_nhds zero_lt_one)
  filter_upwards [hz0, self_mem_nhdsWithin] with z hz hz1
  change z < 1 at hz1
  have hWs := width_sq hv hE ⟨hz.le, hz1.le⟩
  have hW0 : 0 ≤ W z := sqrt_nonneg _
  have hsum : 0 < W z / B + z := by positivity
  have hfac : (W z / B - z) * (B ^ 2 * (W z / B + z)) = v * (1 - z ^ 2) := by
    calc
      _ = W z ^ 2 - B ^ 2 * z ^ 2 := by field_simp [hB.ne']; ring
      _ = _ := by rw [show W z ^ 2 = _ from hWs, hBs]; ring
  have hdiff : 0 < W z / B - z := by
    have hh : 0 < v * (1 - z ^ 2) :=
      mul_pos hv (by nlinarith [mul_pos (sub_pos.mpr hz1) (show 0 < 1 + z by linarith)])
    exact pos_of_mul_pos_left (hfac.symm ▸ hh) (by positivity)
  have hsign : k * (z - W z / B) < 0 := mul_neg_of_pos_of_neg hk (by linarith)
  have hzden : 0 < 1 - z := sub_pos.mpr hz1
  change (g z) ^ p = TwoPieceSGED.powerPenalty p ((1 - z) / 2) (k * (z - W z / B))
  rw [TwoPieceSGED.powerPenalty, ite_eq_left hsign, abs_of_neg hsign]
  congr 1
  rw [div_div_eq_mul_div, mul_comm _ (2 : ℝ)]
  unfold g
  apply (div_eq_div_iff (by positivity) hzden.ne').mpr
  calc
    _ = 2 * k * (v * (1 - z ^ 2)) := by ring
    _ = _ := by rw [← hfac]; ring

private theorem gamma_gap {a d : ℝ} (ha : 0 < a) (hd : 0 < d) :
    Gamma (a + d) ^ 2 < Gamma a * Gamma (a + 2 * d) := by
  have h1 := Gamma_pos_of_pos ha
  have h2 := Gamma_pos_of_pos (show 0 < a + d by positivity)
  have h3 := Gamma_pos_of_pos (show 0 < a + 2 * d by positivity)
  obtain ⟨_, hconv⟩ := convexOn_log_Gamma
  have hshift := hconv
    (show a + 1 ∈ Ioi (0 : ℝ) by simpa using add_pos ha one_pos)
    (show a + 2*d + 1 ∈ Ioi (0 : ℝ) by simp; positivity)
    (a := (1/2 : ℝ)) (b := (1/2 : ℝ)) (by norm_num) (by norm_num) (by norm_num)
  simp only [Function.comp_apply, smul_eq_mul] at hshift
  rw [show 1/2 * (a + 1) + 1/2 * (a + 2*d + 1) = a+d+1 by ring,
    Gamma_add_one ha.ne'] at hshift
  obtain ⟨_, hconc⟩ := strictConcaveOn_log_Ioi
  have hlog := hconc
    (show a ∈ Ioi (0 : ℝ) from ha) (show a+2*d ∈ Ioi (0 : ℝ) by simp; positivity)
    (show a ≠ a+2*d by linarith) (a := (1/2 : ℝ)) (b := (1/2 : ℝ))
    (by norm_num) (by norm_num) (by norm_num)
  simp only [smul_eq_mul] at hlog
  rw [show 1/2 * a + 1/2 * (a+2*d) = a+d by ring] at hlog
  rw [Gamma_add_one (show a+d ≠ 0 by positivity),
    Gamma_add_one (show a+2*d ≠ 0 by positivity),
    log_mul (show a+d ≠ 0 by positivity) h2.ne', log_mul ha.ne' h1.ne',
    log_mul (show a+2*d ≠ 0 by positivity) h3.ne'] at hshift
  apply (log_lt_log_iff (by positivity) (mul_pos h1 h3)).mp
  rw [log_pow, log_mul h1.ne' h3.ne']
  push_cast
  linarith

private theorem half_variance_pos {t : ℝ} (ht : 0 < t) :
    (Gamma (2 * t) / Gamma t) ^ 2 < Gamma (3 * t) / Gamma t := by
  have h := gamma_gap ht ht
  rw [show t+t=2*t by ring, show t+2*t=3*t by ring] at h
  have h1 := Gamma_pos_of_pos ht
  rw [div_pow, div_lt_iff₀ (sq_pos_of_pos h1)]
  convert h using 1
  field_simp [h1.ne']

private noncomputable def factor (p k v D r z : ℝ) : ℝ :=
  exp (-TwoPieceSGED.powerPenalty p ((1 - z) / 2) (r * width v D z + k * z))

private noncomputable def halfFactor (p k v D r : ℝ) : ℝ :=
  let q := r * sqrt (v + D) + k
  if q < 0 then 0 else if q = 0 then exp (-((2 * k * v / (v + D)) ^ p))
  else exp (-(q ^ p))

private theorem right_factor_trace {p k v D r : ℝ} (hp : 0 < p) (hk : 0 < k)
    (hv : 0 < v) (hE : 0 < v + D) :
    Tendsto (factor p k v D r) (𝓝[<] 1) (𝓝 (halfFactor p k v D r)) := by
  let B := sqrt (v + D)
  let q : ℝ → ℝ := fun z ↦ r * width v D z + k * z
  have hB := sqrt_pos.mpr hE
  have hq1 : q 1 = r * B + k := by simp [q, width, B]
  have hq : Tendsto q (𝓝[<] (1 : ℝ)) (𝓝 (q 1)) :=
    (show ContinuousAt q 1 by unfold q width; fun_prop).tendsto.mono_left nhdsWithin_le_nhds
  have hw : Tendsto (fun z : ℝ ↦ (1 - z) / 2) (𝓝[<] 1) (𝓝[>] 0) := by
    apply tendsto_inf.mpr
    refine ⟨?_, tendsto_principal.mpr ?_⟩
    · have h : Continuous (fun z : ℝ ↦ (1 - z) / 2) := by fun_prop
      simpa using h.continuousAt (x := (1 : ℝ)) |>.tendsto.mono_left
        (nhdsWithin_le_nhds (s := Iio (1 : ℝ)))
    · filter_upwards [self_mem_nhdsWithin (s := Iio (1 : ℝ))] with z hz
      change 0 < (1 - z) / 2
      exact div_pos (sub_pos.mpr hz) (by norm_num)
  change Tendsto _ _ (𝓝 (if r * B + k < 0 then 0 else
    if r * B + k = 0 then exp (-((2 * k * v / (v + D)) ^ p))
    else exp (-((r * B + k) ^ p))))
  rw [← hq1]
  rcases lt_trichotomy (q 1) 0 with h | h | h
  · rw [ite_eq_left h]
    have hinv := tendsto_inv_nhdsGT_zero.comp hw
    have hratio : Tendsto (fun z ↦ -q z / ((1-z)/2)) (𝓝[<] 1) atTop := by
      simpa only [div_eq_mul_inv, Function.comp_def] using
        hinv.atTop_mul_pos (neg_pos.mpr h) hq.neg |>.congr (fun z ↦ mul_comm _ _)
    apply (tendsto_exp_atBot.comp
      (tendsto_neg_atTop_atBot.comp ((tendsto_rpow_atTop hp).comp hratio))).congr'
    filter_upwards [hq.eventually (gt_mem_nhds h)] with z hz
    simp [Function.comp_def, factor, TwoPieceSGED.powerPenalty, q, hz, abs_of_neg hz]
  · rw [h, ite_eq_right (lt_irrefl _), ite_eq_left rfl]
    have hr : r = -k / B := (eq_div_iff hB.ne').mpr (by linarith only [hq1, h])
    apply (continuous_exp.continuousAt.tendsto.comp
      (right_contact_penalty hk hv hE hp).neg).congr
    intro z
    change exp (-TwoPieceSGED.powerPenalty p ((1-z)/2)
      (k * (z - width v D z / B))) = factor p k v D r z
    unfold factor
    apply congrArg (fun y : ℝ ↦ exp (-TwoPieceSGED.powerPenalty p ((1-z)/2) y))
    rw [hr]
    ring
  · rw [ite_eq_right h.not_gt, ite_eq_right h.ne']
    have hcont : ContinuousAt (fun z : ℝ ↦ 1 - (1 - z) / 2) 1 := by fun_prop
    have hd : Tendsto (fun z : ℝ ↦ 1 - (1 - z) / 2) (𝓝[<] 1) (𝓝 1) := by
      simpa using hcont.tendsto.mono_left (nhdsWithin_le_nhds (s := Iio (1 : ℝ)))
    have hratio := hq.div hd (one_ne_zero' ℝ)
    rw [div_one] at hratio
    apply (continuous_exp.continuousAt.tendsto.comp
      (hratio.rpow_const (Or.inr hp.le)).neg).congr'
    filter_upwards [hq.eventually (lt_mem_nhds h)] with z hz
    simp [factor, TwoPieceSGED.powerPenalty, q, hz.not_gt, abs_of_pos hz]

private noncomputable def vOf (p : ℝ) : ℝ := Gamma (3 / p) / Gamma (1 / p)

private noncomputable def dOf (p : ℝ) : ℝ :=
  3 * vOf p - 4 * (TwoPieceSGED.halfMoment p) ^ 2

private theorem dOf_pos {p : ℝ} (hp : 0 < p) : 0 < dOf p := by
  let t := 1 / p
  have ht : 0 < t := one_div_pos.mpr hp
  have h := gamma_gap (show 0 < t+1 by positivity) ht
  rw [show t+1+t=2*t+1 by ring, show t+1+2*t=3*t+1 by ring,
    Gamma_add_one (show 2*t ≠ 0 by positivity),
    Gamma_add_one (show 3*t ≠ 0 by positivity), Gamma_add_one ht.ne'] at h
  have he : 4 * Gamma (2*t)^2 < 3 * Gamma t * Gamma (3*t) := by
    apply (mul_lt_mul_iff_right₀ (sq_pos_of_pos ht)).mp
    nlinarith only [h]
  unfold dOf vOf TwoPieceSGED.halfMoment
  rw [show 3/p=3*t by dsimp [t]; ring, show 2/p=2*t by dsimp [t]; ring]
  change 0 < 3 * (Gamma (3*t) / Gamma t) - 4 * (Gamma (2*t) / Gamma t)^2
  have hg := Gamma_pos_of_pos ht
  rw [sub_pos, div_pow, ← mul_div_assoc, div_lt_iff₀ (sq_pos_of_pos hg)]
  convert he using 1
  field_simp [hg.ne']

private theorem moments_pos {p : ℝ} (hp : 0 < p) :
    0 < TwoPieceSGED.halfMoment p ∧ 0 < vOf p ∧ 0 < vOf p + dOf p := by
  have h := half_variance_pos (one_div_pos.mpr hp)
  simp only [mul_one_div] at h
  refine ⟨?_, ?_, ?_⟩
  · unfold TwoPieceSGED.halfMoment
    exact div_pos (Gamma_pos_of_pos (by positivity)) (Gamma_pos_of_pos (by positivity))
  · unfold vOf
    exact div_pos (Gamma_pos_of_pos (by positivity)) (Gamma_pos_of_pos (by positivity))
  · change 0 < vOf p + (3 * vOf p - 4 * (TwoPieceSGED.halfMoment p) ^ 2)
    change (TwoPieceSGED.halfMoment p) ^ 2 < vOf p at h
    linarith

private noncomputable def peak (p σ z : ℝ) : ℝ :=
  width (vOf p) (dOf p) z / (2 * σ * Gamma (1 + 1 / p))

/-- Product likelihood in the fixed-moment signed skew chart. -/
@[no_expose] noncomputable def height {n : ℕ} (x : Fin n → ℝ) (μ p σ z : ℝ) : ℝ :=
  peak p σ z ^ n *
    ∏ i, factor p (TwoPieceSGED.halfMoment p) (vOf p) (dOf p) ((x i - μ) / (2 * σ)) z

/-- The right half-envelope in likelihood units. An unsupported
observation gives zero. Every contact contributes its own multiplier. -/
@[no_expose] noncomputable def rightHalfHeight {n : ℕ} (x : Fin n → ℝ) (μ p σ : ℝ) : ℝ :=
  peak p σ 1 ^ n *
    ∏ i, halfFactor p (TwoPieceSGED.halfMoment p) (vOf p) (dOf p) ((x i - μ) / (2 * σ))

private theorem factor_reflect (p k v D r : ℝ) {z : ℝ} (_hz : z ∈ Ioo (-1 : ℝ) 1) :
    factor p k v D (-r) (-z) = factor p k v D r z := by
  have hw : width v D (-z) = width v D z := by simp [width]
  unfold factor
  rw [hw]
  have hq : -r * width v D z + k * -z = -(r * width v D z + k * z) := by ring
  rw [hq]
  generalize r * width v D z + k * z = q
  rcases lt_trichotomy q 0 with h | rfl | h
  · rw [TwoPieceSGED.powerPenalty, TwoPieceSGED.powerPenalty,
      ite_eq_left h, ite_eq_right (by linarith : ¬ -q < 0), abs_neg]
    congr 3
    ring
  · simp [TwoPieceSGED.powerPenalty]
  · rw [TwoPieceSGED.powerPenalty, TwoPieceSGED.powerPenalty,
      ite_eq_right h.not_gt, ite_eq_left (neg_lt_zero.mpr h), abs_neg]
    congr 3
    ring

private theorem height_reflect {n : ℕ} (x : Fin n → ℝ) (μ p σ : ℝ)
    {z : ℝ} (hz : z ∈ Ioo (-1 : ℝ) 1) :
    height (fun i ↦ -x i) (-μ) p σ (-z) = height x μ p σ z := by
  unfold height
  have hpk : peak p σ (-z) = peak p σ z := by simp [peak, width]
  rw [hpk]
  congr 1
  apply Finset.prod_congr rfl
  intro i _
  rw [show (-x i - -μ) / (2 * σ) = -((x i - μ) / (2 * σ)) by ring]
  exact factor_reflect _ _ _ _ _ hz

private theorem right_trace {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p σ : ℝ} (hp : 0 < p) :
    Tendsto (height x μ p σ) (𝓝[<] 1) (𝓝 (rightHalfHeight x μ p σ)) := by
  obtain ⟨hk, hv, hE⟩ := moments_pos hp
  have hc : Continuous (peak p σ) := by unfold peak width; fun_prop
  unfold height rightHalfHeight
  exact ((hc.continuousAt.tendsto.mono_left nhdsWithin_le_nhds).pow n).mul
    (tendsto_finsetProd Finset.univ fun i _ ↦
      right_factor_trace hp hk hv hE (r := (x i - μ) / (2 * σ)))

/-- The two excluded skew endpoints have the half-GED traces, including
the fixed-shape contact penalty and zero likelihood outside support. -/
theorem boundary_traces {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p σ : ℝ} (hp : 0 < p) :
    Tendsto (height x μ p σ) (𝓝[<] 1) (𝓝 (rightHalfHeight x μ p σ)) ∧
    Tendsto (height x μ p σ) (𝓝[>] (-1)) (𝓝 (rightHalfHeight (fun i ↦ -x i) (-μ) p σ)) := by
  refine ⟨right_trace x μ hp, ?_⟩
  have href : Tendsto (fun z : ℝ ↦ -z) (𝓝[>] (-1 : ℝ)) (𝓝[<] 1) := by
    simpa using (tendsto_neg_nhdsGT_neg (a := (1 : ℝ)))
  apply ((right_trace (fun i ↦ -x i) (-μ) hp (σ := σ)).comp href).congr'
  filter_upwards [Ioo_mem_nhdsGT (show (-1 : ℝ) < 1 by norm_num)] with z hz
  exact height_reflect x μ p σ hz

private theorem factor_continuousOn {p : ℝ} (hp : 0 < p) (k v D r : ℝ) :
    ContinuousOn (factor p k v D r) (Ioo (-1 : ℝ) 1) := by
  let q : ℝ → ℝ := fun z ↦ r * width v D z + k * z
  let w : ℝ → ℝ := fun z ↦ (1-z)/2
  have hq : Continuous q := by unfold q width; fun_prop
  have hw : Continuous w := by unfold w; fun_prop
  have hA : ContinuousOn (fun z ↦ exp (-((max 0 (-q z) / w z) ^ p))) (Ioo (-1) 1) := by
    apply continuous_exp.comp_continuousOn
    apply ContinuousOn.neg
    exact ((continuous_const.max hq.neg).continuousOn.div hw.continuousOn
      (fun z hz ↦ by dsimp [w]; linarith [hz.2])).rpow_const (fun _ _ ↦ Or.inr hp.le)
  have hB : ContinuousOn (fun z ↦ exp (-((max 0 (q z) / (1-w z)) ^ p))) (Ioo (-1) 1) := by
    apply continuous_exp.comp_continuousOn
    apply ContinuousOn.neg
    exact ((continuous_const.max hq).continuousOn.div
      (continuous_const.sub hw).continuousOn
      (fun z hz ↦ by dsimp [w]; linarith [hz.1])).rpow_const (fun _ _ ↦ Or.inr hp.le)
  apply (hA.mul hB).congr
  intro z _
  change exp (-TwoPieceSGED.powerPenalty p (w z) (q z)) = _
  rcases lt_or_ge (q z) 0 with h | h
  · simp [TwoPieceSGED.powerPenalty, h, abs_of_neg h, max_eq_left h.le,
      max_eq_right (neg_nonneg.mpr h.le), hp.ne']
  · simp [TwoPieceSGED.powerPenalty, h.not_gt, abs_of_nonneg h, max_eq_right h,
      max_eq_left (neg_nonpos.mpr h), hp.ne']

private theorem height_continuousOn {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p σ : ℝ}
    (hp : 0 < p) : ContinuousOn (height x μ p σ) (Ioo (-1 : ℝ) 1) := by
  have hpk : Continuous (peak p σ) := by unfold peak width; fun_prop
  exact (hpk.pow n).continuousOn.mul (continuousOn_finsetProd Finset.univ fun i _ ↦
      factor_continuousOn hp _ _ _ ((x i - μ) / (2 * σ)))

/-- Attainment at fixed positive shape and fixed moments is equivalent
to an interior skew reaching the height of each half envelope. -/
theorem attained_iff {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p σ : ℝ}
    (hp : 0 < p) (_hσ : 0 < σ) :
    (∃ z ∈ Ioo (-1 : ℝ) 1, IsMaxOn (height x μ p σ) (Ioo (-1) 1) z) ↔
    ∃ z ∈ Ioo (-1 : ℝ) 1, rightHalfHeight x μ p σ ≤ height x μ p σ z ∧
      rightHalfHeight (fun i ↦ -x i) (-μ) p σ ≤ height x μ p σ z := by
  obtain ⟨hR, hL⟩ := boundary_traces x μ hp (σ := σ)
  simpa only [and_comm] using
    SG3Interval.attained_iff (by norm_num) (height_continuousOn x μ hp) hL hR

/-- On nonattainment the best half trace is the supremum, and every
convergent maximizing sequence ends at a half orientation with that trace. -/
theorem unattained_escape {n : ℕ} (x : Fin n → ℝ) (μ : ℝ) {p σ : ℝ}
    (hp : 0 < p) (_hσ : 0 < σ)
    (hno : ¬ ∃ z ∈ Ioo (-1 : ℝ) 1, IsMaxOn (height x μ p σ) (Ioo (-1) 1) z) :
    let L := rightHalfHeight (fun i ↦ -x i) (-μ) p σ
    let R := rightHalfHeight x μ p σ
    sSup (height x μ p σ '' Ioo (-1 : ℝ) 1) = max L R ∧
      ∀ (z : ℕ → ℝ) (z₀ : ℝ),
        (∀ᶠ i in atTop, z i ∈ Ioo (-1 : ℝ) 1) → Tendsto z atTop (𝓝 z₀) →
        Tendsto (height x μ p σ ∘ z) atTop (𝓝 (max L R)) →
        (z₀ = -1 ∧ L = max L R) ∨ (z₀ = 1 ∧ R = max L R) := by
  obtain ⟨hR, hL⟩ := boundary_traces x μ hp (σ := σ)
  obtain ⟨hs, he⟩ :=
    SG3Interval.unattained_escape (by norm_num) (height_continuousOn x μ hp) hL hR hno
  exact ⟨hs, fun _ _ ↦ he⟩

private noncomputable def centeredResidual (σ : ℝ) (x c : ℝ) : ℝ := (x - c) / (2 * σ)

/-- Joint likelihood and the half-envelope at fixed shape and sd with
a free join. The pair consists of join and signed skew. -/
@[no_expose] noncomputable def freeMeanHeight {n : ℕ}
    (x : Fin n → ℝ) (p σ : ℝ) (cz : ℝ × ℝ) : ℝ :=
  peak p σ cz.2 ^ n *
    ∏ i : Fin n × Bool, SG3HalfTrace.side p
      ((if i.2 then 1 else -1) * centeredResidual σ (x i.1) cz.1 *
        width (vOf p) (dOf p) cz.2)
      ((1 + (if i.2 then 1 else -1) * cz.2) / 2)

private theorem freeMeanHeight_usc {n : ℕ} (x : Fin n → ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) (K : Set (ℝ × ℝ)) :
    UpperSemicontinuousOn (freeMeanHeight x p σ) K := by
  unfold freeMeanHeight
  apply SG3HalfTrace.upperSemicontinuousOn_product hp
  · unfold peak width
    fun_prop
  · intro z _
    unfold peak width
    exact pow_nonneg (div_nonneg (sqrt_nonneg _)
      (mul_nonneg (by positivity) (Gamma_pos_of_pos (by positivity)).le)) _
  · intro i
    unfold centeredResidual width
    fun_prop
  · intro i
    fun_prop

private theorem width_nonneg (p z : ℝ) : 0 ≤ width (vOf p) (dOf p) z := sqrt_nonneg _

private theorem clamp_height {n : ℕ} {x : Fin n → ℝ} {p σ l h c z : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) (hx : ∀ i, x i ∈ Icc l h) :
    freeMeanHeight x p σ (c, z) ≤ freeMeanHeight x p σ (min h (max l c), z) := by
  unfold freeMeanHeight
  apply mul_le_mul_of_nonneg_left _ (pow_nonneg
    (div_nonneg (width_nonneg p z)
      (mul_nonneg (by positivity) (Gamma_pos_of_pos (by positivity)).le)) _)
  apply Finset.prod_le_prod₀
  · intro i _
    exact SG3HalfTrace.side_nonneg _ _ _
  · rintro ⟨i, b⟩ _
    dsimp only
    let m := min h (max l c)
    have hdiv : 0 < 2 * σ := by positivity
    have hW := width_nonneg p z
    rcases lt_trichotomy c l with hl | he | hh
    · have hml : m = l := by dsimp [m]; rw [max_eq_left hl.le,
        min_eq_right ((hx i).1.trans (hx i).2)]
      cases b
      · change SG3HalfTrace.side p ((-1 : ℝ) * centeredResidual σ (x i) c * _) _ ≤
          SG3HalfTrace.side p ((-1 : ℝ) * centeredResidual σ (x i) m * _) _
        have hnat : 0 ≤ centeredResidual σ (x i) c :=
          div_nonneg (sub_nonneg.mpr (hl.le.trans (hx i).1)) hdiv.le
        have hmat : 0 ≤ centeredResidual σ (x i) m :=
          div_nonneg (sub_nonneg.mpr (hml ▸ (hx i).1)) hdiv.le
        rw [SG3HalfTrace.side_eq_one hp (mul_nonpos_of_nonpos_of_nonneg (by linarith) hW),
          SG3HalfTrace.side_eq_one hp (mul_nonpos_of_nonpos_of_nonneg (by linarith) hW)]
      · change SG3HalfTrace.side p ((1 : ℝ) * centeredResidual σ (x i) c * _) _ ≤
          SG3HalfTrace.side p ((1 : ℝ) * centeredResidual σ (x i) m * _) _
        apply SG3HalfTrace.side_antitone hp
        simp only [one_mul]
        apply mul_le_mul_of_nonneg_right _ hW
        exact div_le_div_of_nonneg_right (by rw [hml]; linarith) hdiv.le
    · have he' : m = c := by dsimp [m]; rw [he, max_self,
        min_eq_right ((hx i).1.trans (hx i).2)]
      change SG3HalfTrace.side p (_ * centeredResidual σ (x i) c * _) _ ≤
        SG3HalfTrace.side p (_ * centeredResidual σ (x i) m * _) _
      rw [he']
    · rcases le_or_gt c h with hc | hc
      · have he' : m = c := by dsimp [m]; rw [max_eq_right hh.le, min_eq_right hc]
        change SG3HalfTrace.side p (_ * centeredResidual σ (x i) c * _) _ ≤
          SG3HalfTrace.side p (_ * centeredResidual σ (x i) m * _) _
        rw [he']
      · have hmh : m = h := by dsimp [m]; rw [max_eq_right hh.le, min_eq_left hc.le]
        cases b
        · change SG3HalfTrace.side p ((-1 : ℝ) * centeredResidual σ (x i) c * _) _ ≤
            SG3HalfTrace.side p ((-1 : ℝ) * centeredResidual σ (x i) m * _) _
          apply SG3HalfTrace.side_antitone hp
          simp only [neg_one_mul]
          apply mul_le_mul_of_nonneg_right _ hW
          apply neg_le_neg
          exact div_le_div_of_nonneg_right (by rw [hmh]; linarith) hdiv.le
        · change SG3HalfTrace.side p ((1 : ℝ) * centeredResidual σ (x i) c * _) _ ≤
            SG3HalfTrace.side p ((1 : ℝ) * centeredResidual σ (x i) m * _) _
          have hnat : centeredResidual σ (x i) c ≤ 0 :=
            div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr ((hx i).2.trans hc.le)) hdiv.le
          have hmat : centeredResidual σ (x i) m ≤ 0 :=
            div_nonpos_of_nonpos_of_nonneg (sub_nonpos.mpr (hmh ▸ (hx i).2)) hdiv.le
          simp only [one_mul]
          rw [SG3HalfTrace.side_eq_one hp (mul_nonpos_of_nonpos_of_nonneg hnat hW),
            SG3HalfTrace.side_eq_one hp (mul_nonpos_of_nonpos_of_nonneg hmat hW)]

private theorem freeMeanHeight_nonneg {n : ℕ} (x : Fin n → ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) (cz : ℝ × ℝ) : 0 ≤ freeMeanHeight x p σ cz := by
  unfold freeMeanHeight peak
  exact mul_nonneg (pow_nonneg (div_nonneg (width_nonneg p cz.2)
    (mul_nonneg (by positivity) (Gamma_pos_of_pos (by positivity)).le)) _)
    (Finset.prod_nonneg fun _ _ ↦ SG3HalfTrace.side_nonneg _ _ _)

private theorem freeMeanHeight_reflect {n : ℕ} (x : Fin n → ℝ) (p σ c z : ℝ) :
    freeMeanHeight (fun i ↦ -x i) p σ (-c, -z) = freeMeanHeight x p σ (c, z) := by
  unfold freeMeanHeight
  have hW : width (vOf p) (dOf p) (-z) = width (vOf p) (dOf p) z := by simp [width]
  have hP : peak p σ (-z) = peak p σ z := by unfold peak; rw [hW]
  simp only [hP]
  congr 1
  rw [Fintype.prod_prod_type, Fintype.prod_prod_type]
  apply Finset.prod_congr rfl
  intro i _
  rw [Fintype.prod_bool, Fintype.prod_bool]
  simp only [Bool.false_eq_true, reduceIte, one_mul, neg_one_mul, neg_neg, hW]
  have hres : centeredResidual σ (-x i) (-c) = -centeredResidual σ (x i) c := by
    unfold centeredResidual
    ring
  rw [hres, neg_neg, mul_comm]

private theorem freeMean_right_best {n : ℕ} (x : Fin n → ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) (l : Fin n) (hl : ∀ i, x l ≤ x i)
    (c : ℝ) : freeMeanHeight x p σ (c, 1) ≤ freeMeanHeight x p σ (x l, 1) := by
  by_cases hc : c ≤ x l
  · unfold freeMeanHeight
    apply mul_le_mul_of_nonneg_left _ (pow_nonneg
      (div_nonneg (width_nonneg p 1)
        (mul_nonneg (by positivity) (Gamma_pos_of_pos (by positivity)).le)) _)
    apply Finset.prod_le_prod₀
    · intro i _
      exact SG3HalfTrace.side_nonneg _ _ _
    · rintro ⟨i, b⟩ _
      cases b
      · simp only [Bool.false_eq_true, reduceIte, neg_one_mul, mul_one, add_neg_cancel, zero_div]
        have hnonneg (q : ℝ) (hq : q ≤ x i) :
            0 ≤ centeredResidual σ (x i) q := div_nonneg (sub_nonneg.mpr hq) (by positivity)
        rw [SG3HalfTrace.side_eq_one hp
              (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (hnonneg _ (hc.trans (hl i))))
                (width_nonneg p 1)),
            SG3HalfTrace.side_eq_one hp
              (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr (hnonneg _ (hl i)))
                (width_nonneg p 1))]
      · simp only [ite_true, one_mul]
        apply SG3HalfTrace.side_antitone hp
        apply mul_le_mul_of_nonneg_right _ (width_nonneg p 1)
        exact div_le_div_of_nonneg_right (sub_le_sub_left hc _) (by positivity)
  · have hz : freeMeanHeight x p σ (c, 1) = 0 := by
      unfold freeMeanHeight
      apply mul_eq_zero_of_right
      apply Finset.prod_eq_zero (Finset.mem_univ (l, false))
      simp only [Bool.false_eq_true, reduceIte, neg_one_mul, mul_one, add_neg_cancel, zero_div]
      have hW : 0 < width (vOf p) (dOf p) 1 := by
        simpa [width] using sqrt_pos.mpr (moments_pos hp).2.2
      have hh : centeredResidual σ (x l) c < 0 :=
        div_neg_of_neg_of_pos (sub_neg.mpr (lt_of_not_ge hc)) (by positivity)
      simp [SG3HalfTrace.side, mul_neg_of_neg_of_pos hh hW]
    rw [hz]
    exact freeMeanHeight_nonneg x hp hσ _

private theorem freeMean_right_trace {n : ℕ} (x : Fin n → ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) {c : ℝ} (hc : ∀ i, c ≤ x i) :
    Tendsto (fun z ↦ freeMeanHeight x p σ (c, z))
      (𝓝[<] (1 : ℝ)) (𝓝 (freeMeanHeight x p σ (c, 1))) := by
  unfold freeMeanHeight
  have hpcont : Continuous (peak p σ) := by unfold peak width; fun_prop
  apply ((hpcont.continuousAt.tendsto.mono_left nhdsWithin_le_nhds).pow n).mul
  apply tendsto_finsetProd Finset.univ
  rintro ⟨i, b⟩ _
  have hnonneg : 0 ≤ centeredResidual σ (x i) c :=
    div_nonneg (sub_nonneg.mpr (hc i)) (by positivity)
  cases b
  · simp only [Bool.false_eq_true, reduceIte, neg_one_mul]
    have he (z : ℝ) := SG3HalfTrace.side_eq_one (w := (1 + -z) / 2) hp
      (mul_nonpos_of_nonpos_of_nonneg (neg_nonpos.mpr hnonneg) (width_nonneg p z))
    simp_rw [he]
    exact tendsto_const_nhds
  · simp only [ite_true, one_mul]
    let g : ℝ → ℝ := fun z ↦ exp (-((max (centeredResidual σ (x i) c *
      width (vOf p) (dOf p) z) 0 / ((1 + z) / 2)) ^ p))
    have hg : ContinuousAt g 1 := by
      unfold g width
      apply continuous_exp.continuousAt.comp
      apply ContinuousAt.neg
      apply ContinuousAt.rpow_const _ (Or.inr hp.le)
      apply ContinuousAt.div (by fun_prop) (by fun_prop)
      norm_num
    rw [SG3HalfTrace.side, ite_eq_left (by norm_num : (0 : ℝ) < (1 + 1) / 2)]
    apply (hg.tendsto.mono_left nhdsWithin_le_nhds).congr'
    filter_upwards [mem_nhdsWithin_of_mem_nhds (Ioi_mem_nhds (show (-1 : ℝ) < 1 by norm_num))]
      with z hz
    have hz' : 0 < (1 + z) / 2 := by have h : -1 < z := hz; linarith
    simp [g, SG3HalfTrace.side, hz']

private theorem freeMean_left_best {n : ℕ} (x : Fin n → ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) (h : Fin n) (hh : ∀ i, x i ≤ x h)
    (c : ℝ) : freeMeanHeight x p σ (c, -1) ≤ freeMeanHeight x p σ (x h, -1) := by
  rw [← freeMeanHeight_reflect x p σ c (-1), ← freeMeanHeight_reflect x p σ (x h) (-1)]
  simpa only [neg_neg] using
    freeMean_right_best (fun i ↦ -x i) hp hσ h (fun i ↦ neg_le_neg (hh i)) (-c)

private theorem freeMean_left_trace {n : ℕ} (x : Fin n → ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) {c : ℝ} (hc : ∀ i, x i ≤ c) :
    Tendsto (fun z ↦ freeMeanHeight x p σ (c, z))
      (𝓝[>] (-1 : ℝ)) (𝓝 (freeMeanHeight x p σ (c, -1))) := by
  have h := (freeMean_right_trace (fun i ↦ -x i) hp hσ (fun i ↦ neg_le_neg (hc i))).comp
    (tendsto_neg_nhdsGT_neg (a := (1 : ℝ)))
  rw [show freeMeanHeight (fun i ↦ -x i) p σ (-c, 1) = freeMeanHeight x p σ (c, -1) by
    simpa only [neg_neg] using freeMeanHeight_reflect x p σ c (-1)] at h
  exact h.congr fun z ↦ freeMeanHeight_reflect x p σ c z

/-- At fixed shape and sd with free mean, attainment is equivalent to
a finite witness reaching both half heights at the two sample extremes. -/
theorem freeMean_attained_iff {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) :
    ∃ l h : Fin n, (∀ i, x i ∈ Icc (x l) (x h)) ∧
      let D : Set (ℝ × ℝ) := univ ×ˢ Ioo (-1 : ℝ) 1
      let F := freeMeanHeight x p σ
      (∃ y ∈ D, IsMaxOn F D y) ↔
        ∃ y ∈ D, F (x l, 1) ≤ F y ∧ F (x h, -1) ≤ F y := by
  let i : Fin n := ⟨0, hn⟩
  obtain ⟨l, _, hl⟩ := Finset.exists_min_image Finset.univ x ⟨i, Finset.mem_univ _⟩
  obtain ⟨h, _, hh⟩ := Finset.exists_max_image Finset.univ x ⟨i, Finset.mem_univ _⟩
  have hx (j : Fin n) : x j ∈ Icc (x l) (x h) :=
    ⟨hl j (Finset.mem_univ _), hh j (Finset.mem_univ _)⟩
  refine ⟨l, h, hx, ?_⟩
  intro D F
  have hR := freeMean_right_trace x hp hσ (fun j ↦ (hx j).1)
  have hL := freeMean_left_trace x hp hσ (fun j ↦ (hx j).2)
  constructor
  · rintro ⟨y, hy, hm⟩
    refine ⟨y, hy, le_of_tendsto hR ?_, le_of_tendsto hL ?_⟩
    · filter_upwards [Ioo_mem_nhdsLT (show (-1 : ℝ) < 1 by norm_num)] with z hz
      exact hm (show (x l, z) ∈ D from ⟨mem_univ _, hz⟩)
    · filter_upwards [Ioo_mem_nhdsGT (show (-1 : ℝ) < 1 by norm_num)] with z hz
      exact hm (show (x h, z) ∈ D from ⟨mem_univ _, hz⟩)
  · rintro ⟨y, hy, hr, hl⟩
    let K := Icc (x l) (x h) ×ˢ Icc (-1 : ℝ) 1
    let clamp (c : ℝ) := min (x h) (max (x l) c)
    have hcl (c : ℝ) : clamp c ∈ Icc (x l) (x h) :=
      ⟨le_min (hx l).2 (le_max_left _ _), min_le_left _ _⟩
    have hcp : IsCompact K := isCompact_Icc.prod isCompact_Icc
    have hne : K.Nonempty := ⟨(x l, 0), hx l, by norm_num⟩
    obtain ⟨m, hm, hmax⟩ := UpperSemicontinuousOn.exists_isMaxOn hne hcp
      (freeMeanHeight_usc x hp hσ K)
    have hall {a} (ha : a ∈ D) : F a ≤ F m := by
      exact (clamp_height hp hσ hx).trans
        (hmax (show (clamp a.1, a.2) ∈ K from ⟨hcl _, Ioo_subset_Icc_self ha.2⟩))
    rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hm.2 with hc | hc | hc
    · have hle : F m ≤ F (x h, -1) := by
        have he : m = (m.1, -1) := Prod.ext rfl hc
        rw [he]
        exact freeMean_left_best x hp hσ h (fun j ↦ (hx j).2) _
      exact ⟨y, hy, fun _ ha ↦ (hall ha).trans (hle.trans hl)⟩
    · have hle : F m ≤ F (x l, 1) := by
        have he : m = (m.1, 1) := Prod.ext rfl hc
        rw [he]
        exact freeMean_right_best x hp hσ l (fun j ↦ (hx j).1) _
      exact ⟨y, hy, fun _ ha ↦ (hall ha).trans (hle.trans hr)⟩
    · exact ⟨m, ⟨mem_univ _, hc⟩, fun _ ha ↦ hall ha⟩

/-- At fixed positive shape and sd, a constant sample attains its
closure maximum at both half orientations and has no finite maximizer. -/
theorem freeMean_constants {n : ℕ} (hn : 0 < n) (a : ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) :
    let F := freeMeanHeight (fun _ : Fin n ↦ a) p σ
    F (a, -1) = F (a, 1) ∧ ∀ c z : ℝ, z ∈ Ioo (-1 : ℝ) 1 → F (c, z) < F (a, 1) := by
  intro F
  have hG : 0 < 2 * σ * Gamma (1 + 1/p) := mul_pos (by positivity)
    (Gamma_pos_of_pos (by positivity))
  have hpeak₀ (z : ℝ) : 0 ≤ peak p σ z := div_nonneg (width_nonneg p z) hG.le
  have he (z : ℝ) : F (a, z) = peak p σ z ^ n := by
    unfold F freeMeanHeight centeredResidual
    simp [SG3HalfTrace.side_eq_one hp (r := 0) le_rfl]
  refine ⟨?_, ?_⟩
  · rw [he, he]
    simp [peak, width]
  intro c z hz
  have hsgn : 0 < 1 + z := by linarith [hz.1]
  have hsq : z ^ 2 < 1 := by nlinarith [mul_pos (sub_pos.mpr hz.2) hsgn]
  have hW : width (vOf p) (dOf p) z < width (vOf p) (dOf p) 1 := by
    unfold width
    apply sqrt_lt_sqrt
    · exact add_nonneg (moments_pos hp).2.1.le
        (mul_nonneg (dOf_pos hp).le (sq_nonneg z))
    · simpa using add_lt_add_left (mul_lt_mul_of_pos_left hsq (dOf_pos hp)) (vOf p)
  have hpz : peak p σ z < peak p σ 1 := div_lt_div_of_pos_right hW hG
  have hcap : F (c,z) ≤ peak p σ z ^ n := by
    unfold F freeMeanHeight
    conv_rhs => rw [← mul_one (peak p σ z ^ n)]
    apply mul_le_mul_of_nonneg_left _ (pow_nonneg (hpeak₀ z) _)
    exact Finset.prod_le_one₀ (fun _ _ ↦ SG3HalfTrace.side_nonneg _ _ _)
      (fun _ _ ↦ SG3HalfTrace.side_le_one _ _ _)
  rw [he]
  exact hcap.trans_lt (pow_lt_pow_left₀ hpz (hpeak₀ z) hn.ne')

/-- If the free-mean fixed-shape and fixed-sd supremum is unattained,
it is the larger optimized half height. Every finite limit of maximizing
parameters is a winning half orientation in the joint chart. -/
theorem freeMean_unattained_escape {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {p σ : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) :
    ∃ l h : Fin n, (∀ i, x i ∈ Icc (x l) (x h)) ∧
      let D : Set (ℝ × ℝ) := univ ×ˢ Ioo (-1 : ℝ) 1
      let F := freeMeanHeight x p σ
      let L := F (x h, -1)
      let R := F (x l, 1)
      (¬ ∃ y ∈ D, IsMaxOn F D y) →
      sSup (F '' D) = max L R ∧
        ∀ (y : ℕ → ℝ × ℝ) (b : ℝ × ℝ),
          (∀ᶠ i in atTop, y i ∈ D) → Tendsto y atTop (𝓝 b) →
          Tendsto (F ∘ y) atTop (𝓝 (max L R)) →
          (b.2 = -1 ∧ F b = max L R ∧ L = max L R) ∨
          (b.2 = 1 ∧ F b = max L R ∧ R = max L R) := by
  obtain ⟨l, h, hx, hc⟩ := freeMean_attained_iff hn x hp hσ
  refine ⟨l, h, hx, ?_⟩
  intro D F L R hno
  have hstrict (y : ℝ × ℝ) (hy : y ∈ D) : F y < max L R := by
    by_contra! hb
    exact hno (hc.mpr ⟨y, hy, (le_max_right L R).trans hb, (le_max_left L R).trans hb⟩)
  have hB : BddAbove (F '' D) := ⟨max L R, by
    rintro _ ⟨y, hy, rfl⟩
    exact (hstrict y hy).le⟩
  have hs : sSup (F '' D) = max L R := by
    apply le_antisymm
    · exact csSup_le ⟨F (0,0), mem_image_of_mem F ⟨mem_univ _, by norm_num⟩⟩
        (by rintro _ ⟨y, hy, rfl⟩; exact (hstrict y hy).le)
    · apply max_le
      · apply le_of_tendsto (freeMean_left_trace x hp hσ (fun j ↦ (hx j).2))
        filter_upwards [Ioo_mem_nhdsGT (show (-1 : ℝ) < 1 by norm_num)] with z hz
        exact le_csSup hB (mem_image_of_mem F ⟨mem_univ _, hz⟩)
      · apply le_of_tendsto (freeMean_right_trace x hp hσ (fun j ↦ (hx j).1))
        filter_upwards [Ioo_mem_nhdsLT (show (-1 : ℝ) < 1 by norm_num)] with z hz
        exact le_csSup hB (mem_image_of_mem F ⟨mem_univ _, hz⟩)
  refine ⟨hs, ?_⟩
  intro y b hy ht hv
  let K : Set (ℝ × ℝ) := univ ×ˢ Icc (-1 : ℝ) 1
  have hK : IsClosed K := isClosed_univ.prod isClosed_Icc
  have hyK : ∀ᶠ i in atTop, y i ∈ K :=
    hy.mono fun _ hi ↦ ⟨mem_univ _, Ioo_subset_Icc_self hi.2⟩
  have hbK := hK.mem_of_tendsto ht hyK
  have htw : Tendsto y atTop (𝓝[K] b) := tendsto_inf.mpr ⟨ht, tendsto_principal.mpr hyK⟩
  have hval : max L R ≤ F b := by
    by_contra! hh
    have hu := upperSemicontinuousWithinAt_iff.mp (freeMeanHeight_usc x hp hσ K b hbK)
    obtain ⟨t, ht₁, ht₂⟩ := exists_between hh
    have hev := htw.eventually (hu t ht₁)
    exact ht₂.not_ge (le_of_tendsto hv (hev.mono fun _ hi ↦ hi.le))
  rcases eq_endpoints_or_mem_Ioo_of_mem_Icc hbK.2 with hb | hb | hb
  · have hb' : b = (b.1, -1) := Prod.ext rfl hb
    have hle : F b ≤ L := by
      rw [hb']
      exact freeMean_left_best x hp hσ h (fun j ↦ (hx j).2) _
    exact Or.inl ⟨hb, le_antisymm (hle.trans (le_max_left L R)) hval,
      le_antisymm (le_max_left L R) (hval.trans hle)⟩
  · have hb' : b = (b.1, 1) := Prod.ext rfl hb
    have hle : F b ≤ R := by
      rw [hb']
      exact freeMean_right_best x hp hσ l (fun j ↦ (hx j).1) _
    exact Or.inr ⟨hb, le_antisymm (hle.trans (le_max_right L R)) hval,
      le_antisymm (le_max_right L R) (hval.trans hle)⟩
  · exact False.elim ((hstrict b ⟨mem_univ _, hb⟩).not_ge hval)

/-- A single residual bounds the joint fixed-sd likelihood uniformly
over all skews, including the two closed endpoints. -/
theorem freeMean_join_bound {n : ℕ} (x : Fin n → ℝ) (i : Fin n) {p σ c z : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) (hz : z ∈ Icc (-1 : ℝ) 1) :
    freeMeanHeight x p σ (c, z) ≤ freeMeanHeight (fun _ : Fin n ↦ c) p σ (c, 1) *
      exp (-((|x i - c| * sqrt (Gamma (3/p) / Gamma (1/p)) / (2 * σ)) ^ p)) := by
  let A := |x i - c| * sqrt (vOf p) / (2 * σ)
  have hA : 0 ≤ A := by unfold A; positivity
  have hG : 0 < 2 * σ * Gamma (1 + 1/p) := mul_pos (by positivity)
    (Gamma_pos_of_pos (by positivity))
  have hzsgn : 0 ≤ 1 + z := by linarith [hz.1]
  have hzsq : z^2 ≤ 1 := by nlinarith [mul_nonneg (sub_nonneg.mpr hz.2) hzsgn]
  have hwidth : sqrt (vOf p) ≤ width (vOf p) (dOf p) z := by
    unfold width
    exact sqrt_le_sqrt (le_add_of_nonneg_right (mul_nonneg (dOf_pos hp).le (sq_nonneg z)))
  have hwidth' : width (vOf p) (dOf p) z ≤ width (vOf p) (dOf p) 1 := by
    unfold width
    apply sqrt_le_sqrt
    simpa using add_le_add_left (mul_le_mul_of_nonneg_left hzsq (dOf_pos hp).le) (vOf p)
  have hP : peak p σ z ^ n ≤ peak p σ 1 ^ n :=
    pow_le_pow_left₀ (div_nonneg (width_nonneg p z) hG.le)
      (div_le_div_of_nonneg_right hwidth' hG.le) _
  have hP' : freeMeanHeight (fun _ : Fin n ↦ c) p σ (c, 1) = peak p σ 1 ^ n := by
    unfold freeMeanHeight centeredResidual
    simp [SG3HalfTrace.side_eq_one hp (r := 0) le_rfl]
  rw [hP']
  change freeMeanHeight x p σ (c,z) ≤ peak p σ 1 ^ n * exp (-(A ^ p))
  unfold freeMeanHeight
  let g : Fin n × Bool → ℝ := fun j ↦ SG3HalfTrace.side p
    ((if j.2 then 1 else -1) * centeredResidual σ (x j.1) c * width (vOf p) (dOf p) z)
    ((1 + (if j.2 then 1 else -1) * z) / 2)
  change peak p σ z ^ n * (∏ j, g j) ≤ _
  apply mul_le_mul hP _ (Finset.prod_nonneg fun _ _ ↦ SG3HalfTrace.side_nonneg _ _ _)
    (pow_nonneg (div_nonneg (width_nonneg p 1) hG.le) _)
  let j : Fin n × Bool := (i, decide (c ≤ x i))
  have hg : (∏ j, g j) ≤ g j := by
    rw [← Finset.mul_prod_erase Finset.univ g (Finset.mem_univ j)]
    exact mul_le_of_le_one_right (SG3HalfTrace.side_nonneg _ _ _)
      (Finset.prod_le_one₀ (fun _ _ ↦ SG3HalfTrace.side_nonneg _ _ _)
        (fun _ _ ↦ SG3HalfTrace.side_le_one _ _ _))
  refine hg.trans ?_
  let r := (if j.2 then 1 else -1) * centeredResidual σ (x i) c *
    width (vOf p) (dOf p) z
  let w := (1 + (if j.2 then 1 else -1) * z) / 2
  change SG3HalfTrace.side p r w ≤ _
  have hw : w ≤ 1 := by
    unfold w
    split
    · simp only [one_mul]; linarith [hz.2]
    · simp only [neg_one_mul]; linarith [hz.1]
  have hr : r = |x i-c| / (2*σ) * width (vOf p) (dOf p) z := by
    by_cases hh : c ≤ x i
    · simp [r, j, hh, centeredResidual, abs_of_nonneg (sub_nonneg.mpr hh)]
    · simp [r, j, hh, centeredResidual, abs_of_neg (sub_neg.mpr (lt_of_not_ge hh))]
      ring
  have hRA : A ≤ r := by
    rw [hr]
    unfold A
    rw [mul_div_right_comm]
    exact mul_le_mul_of_nonneg_left hwidth (by positivity)
  exact (SG3HalfTrace.side_le_power hp (hA.trans hRA) hw).trans
    (exp_le_exp.mpr (neg_le_neg (rpow_le_rpow hA hRA hp.le)))

/-- Every positive superlevel of the held-shape and held-sd joint
envelope lies in a bounded interval of joins, uniformly in skew. -/
theorem freeMean_join_localized {n : ℕ} (hn : 0 < n) (x : Fin n → ℝ) {p σ ε : ℝ}
    (hp : 0 < p) (hσ : 0 < σ) (hε : 0 < ε) :
    ∃ C > 0, ∀ c z : ℝ, z ∈ Icc (-1 : ℝ) 1 →
      ε ≤ freeMeanHeight x p σ (c,z) → |c| ≤ C := by
  let i : Fin n := ⟨0, hn⟩
  let a := sqrt (vOf p) / (2 * σ)
  let B := peak p σ 1 ^ n
  have ha : 0 < a := div_pos (sqrt_pos.mpr (moments_pos hp).2.1) (by positivity)
  have hB (c : ℝ) : freeMeanHeight (fun _ : Fin n ↦ c) p σ (c, 1) = B := by
    unfold freeMeanHeight centeredResidual B
    simp [SG3HalfTrace.side_eq_one hp (r := 0) le_rfl]
  have ht : Tendsto (fun r : ℝ ↦ B * exp (-((a * r) ^ p))) atTop (𝓝 0) := by
    have hscale : Tendsto (fun r : ℝ ↦ a*r) atTop atTop :=
      tendsto_id.const_mul_atTop ha
    simpa only [mul_zero, Function.comp_def] using
      (tendsto_exp_atBot.comp (tendsto_neg_atTop_atBot.comp
        ((tendsto_rpow_atTop hp).comp hscale))).const_mul B
  obtain ⟨b, hb⟩ := eventually_atTop.mp (ht.eventually (gt_mem_nhds hε))
  let C := max b 0 + |x i| + 1
  refine ⟨C, by unfold C; positivity, ?_⟩
  intro c z hz hfit
  by_contra! hh
  have ht' := abs_sub_le c (x i) 0
  rw [sub_zero, sub_zero, abs_sub_comm c (x i)] at ht'
  have hbig : b ≤ |x i - c| := by unfold C at hh; linarith [le_max_left b 0]
  have hu := freeMean_join_bound x i (c := c) hp hσ hz
  rw [hB c] at hu
  have he : |x i - c| * sqrt (Gamma (3 / p) / Gamma (1 / p)) / (2 * σ) =
      a * |x i - c| := by unfold a vOf; ring
  rw [he] at hu
  exact (hb _ hbig).not_ge (hfit.trans hu)

private noncomputable def pairProfile (r : ℝ) : ℝ :=
  2 * log r - ((11/5)*r - 4*r^2 + 2) / (1-r^2)

private noncomputable def pairScore (r : ℝ) : ℝ := 10*r^4 - 11*r^3 - 11*r + 10

private theorem pairScore_anti : StrictAntiOn pairScore (Icc (0 : ℝ) 1) := by
  apply strictAntiOn_of_deriv_neg (convex_Icc _ _)
  · unfold pairScore
    fun_prop
  intro r hr
  rw [interior_Icc] at hr
  have h₁ := ((hasDerivAt_id r).pow 4).const_mul (10 : ℝ)
  have h₂ := ((hasDerivAt_id r).pow 3).const_mul (11 : ℝ)
  have h₃ := (hasDerivAt_id r).const_mul (11 : ℝ)
  have he : HasDerivAt pairScore (40*r^3 - 33*r^2 - 11) r := by
    unfold pairScore
    convert ((h₁.sub h₂).sub h₃).add_const 10 using 1
    · funext t
      simp only [Pi.sub_apply, Pi.pow_apply, id_eq]
    · norm_num
      ring
  rw [he.deriv]
  have hmul := mul_nonneg (sq_nonneg r) (sub_nonneg.mpr hr.2.le)
  have hsq : r^2 ≤ 1 := by nlinarith [mul_nonneg hr.1.le (sub_nonneg.mpr hr.2.le)]
  linarith (config := {exfalso := false}) only [show r^3 ≤ r^2 by nlinarith, hsq]

private theorem pairProfile_deriv {r : ℝ} (hr : r ∈ Ioo (0 : ℝ) 1) :
    HasDerivAt pairProfile (pairScore r / (5*r*(1-r^2)^2)) r := by
  have hd : 0 < 1-r^2 := by
    have hs : 0 < 1+r := by linarith [hr.1]
    nlinarith [mul_pos (sub_pos.mpr hr.2) hs]
  have hl := (hasDerivAt_log hr.1.ne').const_mul (2 : ℝ)
  have h₁ : HasDerivAt (fun y : ℝ ↦ (11/5)*y-4*y^2+2) ((11/5)-8*r) r := by
    convert ((((hasDerivAt_id r).const_mul (11/5 : ℝ)).sub
      (((hasDerivAt_id r).pow 2).const_mul (4 : ℝ))).add_const 2) using 1
    · funext t
      simp only [Pi.sub_apply, Pi.pow_apply, id_eq]
    · norm_num
      ring
  have h₂ : HasDerivAt (fun y : ℝ ↦ 1-y^2) (-2*r) r := by
    convert (hasDerivAt_const r (1 : ℝ)).sub ((hasDerivAt_id r).pow 2) using 1
    · funext t
      rfl
    · norm_num
  unfold pairProfile
  convert hl.sub (h₁.div h₂ hd.ne') using 1
  unfold pairScore
  field_simp [hd.ne', hr.1.ne']
  ring

private theorem pairProfile_unique :
    ∃ rₘ ∈ Ioo (sqrt (1/2 : ℝ)) 1,
      ∀ r ∈ Ico (sqrt (1/2 : ℝ)) 1, r ≠ rₘ → pairProfile r < pairProfile rₘ := by
  let r₀ := sqrt (1/2 : ℝ)
  have h₀ : 0 < r₀ := by unfold r₀; positivity
  have h₀sq : r₀^2 = 1/2 := sq_sqrt (by norm_num)
  have h₀' : r₀ < 3/4 := by nlinarith
  have hsign₀ : 0 < pairScore r₀ := by
    unfold pairScore
    have h₃ : r₀^3 = r₀/2 := by calc
      _ = r₀^2*r₀ := by ring
      _ = _ := by rw [h₀sq]; ring
    rw [show r₀^4=(r₀^2)^2 by ring, h₀sq, h₃]
    linarith
  have hsign₁ : pairScore 1 < 0 := by norm_num [pairScore]
  have hc : Continuous pairScore := by unfold pairScore; fun_prop
  have hab : r₀ ≤ 1 := by linarith
  obtain ⟨rₘ, hm, hm₀⟩ := intermediate_value_Icc' hab hc.continuousOn
    (show 0 ∈ Icc (pairScore 1) (pairScore r₀) from ⟨hsign₁.le, hsign₀.le⟩)
  have hm' : rₘ ∈ Ioo r₀ 1 := by
    refine ⟨lt_of_le_of_ne hm.1 ?_, lt_of_le_of_ne hm.2 ?_⟩
    · intro h
      rw [← h] at hm₀
      exact hsign₀.ne' hm₀
    · intro h
      rw [h] at hm₀
      exact hsign₁.ne hm₀
  have hd (r : ℝ) (hr : r ∈ Ico r₀ 1) : r ∈ Ioo (0 : ℝ) 1 := ⟨h₀.trans_le hr.1, hr.2⟩
  have hcone : ContinuousOn pairProfile (Ico r₀ 1) :=
    fun r hr ↦ (pairProfile_deriv (hd r hr)).continuousAt.continuousWithinAt
  have hinc : StrictMonoOn pairProfile (Icc r₀ rₘ) := by
    apply strictMonoOn_of_deriv_pos (convex_Icc _ _) (hcone.mono (fun r hr ↦
      ⟨hr.1, hr.2.trans_lt hm'.2⟩))
    intro r hr
    rw [interior_Icc] at hr
    have hmem : r ∈ Ioo (0 : ℝ) 1 := ⟨h₀.trans hr.1, hr.2.trans hm'.2⟩
    rw [(pairProfile_deriv hmem).deriv]
    apply div_pos
    · rw [← hm₀]
      exact pairScore_anti ⟨hmem.1.le,hmem.2.le⟩ ⟨(h₀.trans hm'.1).le,hm'.2.le⟩ hr.2
    · have hne : 1-r^2 ≠ 0 := by
        have hs : 0 < 1 + r := by linarith [hmem.1]
        nlinarith [mul_pos (sub_pos.mpr hmem.2) hs]
      exact mul_pos (mul_pos (by norm_num) hmem.1) (sq_pos_of_ne_zero hne)
  have hdec : StrictAntiOn pairProfile (Ico rₘ 1) := by
    apply strictAntiOn_of_deriv_neg (convex_Ico _ _) (hcone.mono (fun r hr ↦
      ⟨hm'.1.le.trans hr.1, hr.2⟩))
    intro r hr
    rw [interior_Ico] at hr
    have hmem : r ∈ Ioo (0 : ℝ) 1 := ⟨h₀.trans (hm'.1.trans hr.1), hr.2⟩
    rw [(pairProfile_deriv hmem).deriv]
    apply div_neg_of_neg_of_pos
    · rw [← hm₀]
      exact pairScore_anti ⟨(h₀.trans hm'.1).le,hm'.2.le⟩ ⟨hmem.1.le,hmem.2.le⟩ hr.1
    · have hne : 1-r^2 ≠ 0 := by
        have hs : 0 < 1 + r := by linarith [hmem.1]
        nlinarith [mul_pos (sub_pos.mpr hmem.2) hs]
      exact mul_pos (mul_pos (by norm_num) hmem.1) (sq_pos_of_ne_zero hne)
  refine ⟨rₘ, hm', ?_⟩
  intro r hr hne
  rcases lt_or_gt_of_ne hne with h | h
  · exact hinc ⟨hr.1,h.le⟩ ⟨hm'.1.le,le_rfl⟩ h
  · exact hdec ⟨le_rfl,hm'.2⟩ ⟨h.le,hr.2⟩ h

private noncomputable def pairData (i : Fin 2) : ℝ :=
  if i = 0 then -11/10 else 11/10

private noncomputable def pairRadius (z : ℝ) : ℝ := sqrt ((1+z^2)/2)

private theorem pairRadius_sq (z : ℝ) : pairRadius z^2 = (1+z^2)/2 := by
  unfold pairRadius
  exact sq_sqrt (by positivity)

private theorem pairHeight_formula {z : ℝ} (hz : z ∈ Ioo (-1 : ℝ) 1) :
    height pairData 0 1 1 z = exp (pairProfile (pairRadius z)) := by
  let r := pairRadius z
  have hr : 0 < r := by unfold r pairRadius; positivity
  have hrsq : r^2 = (1+z^2)/2 := pairRadius_sq z
  have hsgn : 0 < 1 + z := by linarith [hz.1]
  have hzsq : z^2 < 1 := by nlinarith [mul_pos hsgn (sub_pos.mpr hz.2)]
  have hrz : |z| < r := by
    by_contra! h
    have hh := mul_nonneg (sub_nonneg.mpr h) (add_nonneg hr.le (abs_nonneg z))
    rw [show (|z| - r) * (r + |z|) = |z|^2 - r^2 by ring, sq_abs] at hh
    linarith
  have hm : z < 11/10*r := by
    have h := (le_abs_self z).trans_lt hrz
    linarith
  have hp : -(11/10*r) < z := by
    have h := (neg_le_abs z).trans_lt hrz
    linarith
  have hk : TwoPieceSGED.halfMoment 1 = 1 := by norm_num [TwoPieceSGED.halfMoment]
  have hv : vOf 1 = 2 := by norm_num [vOf, show Gamma (3 : ℝ) = 2 by norm_num]
  have hd : dOf 1 = 2 := by norm_num [dOf, hv, hk]
  have hw : width (vOf 1) (dOf 1) z = 2*r := by
    rw [hv, hd, width, show (2 : ℝ) + 2*z^2 = (2*r)^2 by nlinarith]
    exact sqrt_sq (by positivity)
  have hpk : peak 1 1 z = r := by unfold peak; rw [hw]; norm_num
  have he : exp (2 * log r) = r^2 := by
    have hl : log (r^2) = 2 * log r := by simp
    rw [← hl, exp_log (pow_pos hr 2)]
  have hrden : 0 < 1-r^2 := by linarith
  have hiden : 1-z^2 = 2*(1-r^2) := by linarith
  have halg : (11/10*r-z)/((1-z)/2) + (11/10*r+z)/(1-(1-z)/2) =
      ((11/5)*r-4*r^2+2)/(1-r^2) := by
    calc
      _ = (2*(11/10*r-z)*(1+z) + 2*(11/10*r+z)*(1-z)) / (1-z^2) := by
        rw [show 1-(1-z)/2 = (1+z)/2 by ring]
        field_simp [hsgn.ne', (sub_pos.mpr hz.2).ne', (sub_pos.mpr hzsq).ne']
        ring
      _ = _ := by
        rw [hiden]
        field_simp [hrden.ne']
        linarith only [hrsq]
  unfold height factor pairData pairProfile
  rw [hpk, Fin.prod_univ_two, hw, hk]
  simp only [ite_true, ite_eq_right (by decide : (1 : Fin 2) ≠ 0), sub_zero, mul_one, one_mul]
  rw [show (-11 / 10 : ℝ) / 2 * (2*r) + z = -(11/10*r) + z by ring,
    show (11 / 10 : ℝ) / 2 * (2*r) + z = 11/10*r + z by ring]
  rw [TwoPieceSGED.powerPenalty, TwoPieceSGED.powerPenalty,
    ite_eq_left (show -(11/10*r)+z < 0 by linarith),
    ite_eq_right (show ¬ 11/10*r+z < 0 by linarith),
    abs_of_neg (show -(11/10*r)+z < 0 by linarith),
    abs_of_pos (show 0 < 11/10*r+z by linarith), rpow_one, rpow_one]
  rw [show -(-(11/10*r)+z) = 11/10*r-z by ring, ← exp_add, ← neg_add, halg]
  change r^2 * _ = exp (2 * log r - _)
  conv_rhs => rw [exp_sub, he, div_eq_mul_inv, ← exp_neg]

/-- For the exact pair at `±11/10` with mean zero, shape one and sd one,
the finite maximizing signed skews are exactly a nonzero opposite pair. -/
theorem exact_reciprocal_pair :
    let x : Fin 2 → ℝ := fun i ↦ if i = 0 then -11/10 else 11/10
    let I := Ioo (-1 : ℝ) 1
    ∃ a ∈ Ioo (0 : ℝ) 1, ∀ z ∈ I,
      IsMaxOn (height x 0 1 1) I z ↔ z = a ∨ z = -a := by
  intro x I
  obtain ⟨r, hr, hmax⟩ := pairProfile_unique
  have h₀ : 0 < sqrt (1/2 : ℝ) := by positivity
  have hr₀ := h₀.trans hr.1
  have hrsq : 1/2 < r^2 := by
    have h := pow_lt_pow_left₀ hr.1 h₀.le (show (2 : ℕ) ≠ 0 by decide)
    rwa [sq_sqrt (by norm_num : (0 : ℝ) ≤ 1/2)] at h
  have hrsq' : r^2 < 1 := by
    simpa using pow_lt_pow_left₀ hr.2 hr₀.le (show (2 : ℕ) ≠ 0 by decide)
  let a := sqrt (2*r^2-1)
  have ha : a ∈ Ioo (0 : ℝ) 1 := by
    refine ⟨sqrt_pos.mpr (by linarith), ?_⟩
    rw [← sqrt_one]
    exact sqrt_lt_sqrt (by linarith) (by linarith)
  have hasq : a^2 = 2*r^2-1 := sq_sqrt (by linarith)
  have hay : a ∈ I := ⟨(by norm_num : (-1 : ℝ) < 0).trans ha.1, ha.2⟩
  have hrad {z : ℝ} : pairRadius z = r ↔ z = a ∨ z = -a := by
    have hpz : 0 ≤ pairRadius z := sqrt_nonneg _
    constructor
    · intro h
      have hsq := pairRadius_sq z
      rw [h] at hsq
      have hh : (z-a)*(z+a) = 0 := by nlinarith
      exact (mul_eq_zero.mp hh).imp (sub_eq_zero.mp) (eq_neg_of_add_eq_zero_left)
    · rintro (rfl | rfl)
      · unfold pairRadius
        rw [hasq, show (1 + (2*r^2-1))/2 = r^2 by ring, sqrt_sq hr₀.le]
      · unfold pairRadius
        rw [neg_sq, hasq, show (1 + (2*r^2-1))/2 = r^2 by ring, sqrt_sq hr₀.le]
  have hbest (z : ℝ) (hz : z ∈ I) (hne : pairRadius z ≠ r) :
      height x 0 1 1 z < height x 0 1 1 a := by
    change height pairData 0 1 1 z < height pairData 0 1 1 a
    rw [pairHeight_formula hz, pairHeight_formula hay, hrad.mpr (Or.inl rfl)]
    apply exp_lt_exp.mpr (hmax _ _ hne)
    unfold pairRadius
    refine ⟨sqrt_le_sqrt (by nlinarith [sq_nonneg z]), ?_⟩
    have hh : 0 < 1 + z := by linarith [hz.1]
    calc
      _ < sqrt 1 := sqrt_lt_sqrt (by positivity) (by nlinarith [mul_pos hh (sub_pos.mpr hz.2)])
      _ = 1 := sqrt_one
  have he (z : ℝ) (hz : z ∈ I) (hrz : pairRadius z = r) :
      height x 0 1 1 z = height x 0 1 1 a := by
    change height pairData 0 1 1 z = height pairData 0 1 1 a
    rw [pairHeight_formula hz, pairHeight_formula hay, hrz, hrad.mpr (Or.inl rfl)]
  refine ⟨a, ha, fun z hz ↦ ⟨?_, ?_⟩⟩
  · intro h
    by_contra! hn
    apply (hbest z hz ?_).not_ge (h hay)
    intro hEq
    exact (hrad.mp hEq).elim hn.1 hn.2
  · intro h
    have hval := he z hz (hrad.mpr h)
    intro y hy
    change height x 0 1 1 y ≤ height x 0 1 1 z
    rw [hval]
    by_cases hr' : pairRadius y = r
    · exact (he y hy hr').le
    · exact (hbest y hy hr').le

end UnivariateML.SG3FixedMoments

end
