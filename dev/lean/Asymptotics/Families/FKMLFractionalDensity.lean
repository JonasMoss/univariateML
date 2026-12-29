module

public import Asymptotics.Families.FKMLWindows
import all Asymptotics.Families.FKMLWindows
public import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Linarith
import Mathlib.Tactic.Ring
import Mathlib.Tactic.Positivity

set_option linter.style.header false

/-!
# FKML log likelihood at a fractional endpoint

The normalized inward distance is measured in units of σ / t. Reflection
interchanges the shapes and replaces p by the survival probability. The
scale term −log σ cancels from a shift at fixed shape and scale.

## Deviations
The likelihood comparisons use probability arguments in the feasible interior.
They control individual marks. Passing to a random sum of marks, centering,
uniform stochastic tails and optimizing the likelihood require separate steps.
-/

@[expose] public section
noncomputable section

open Real Filter Topology Set Asymptotics.FKMLWindows

namespace Asymptotics.FKMLFractionalDensity

/-- Distance to the active endpoint, in units of σ / t. -/
def gap (t r p : ℝ) : ℝ := p ^ t + t * opposite r p

/-- Standardized log density at the quantile with tail probability p. -/
def logDensity (t r p : ℝ) : ℝ := -log (p ^ (t-1) + (1-p) ^ (r-1))

variable {t r p : ℝ}

theorem gap_lower_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) : p ^ t ≤ gap t r p := by
  have ho := (opposite_bounds hr.1 hr.2 hp.1.le hp.2).1
  exact le_add_of_nonneg_right (mul_nonneg (by linarith [ht.1]) (hp.1.le.trans ho))

theorem gap_lower (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hp : p ∈ Ioo (0 : ℝ) 1) : p ^ t ≤ gap t r p :=
  gap_lower_closed ⟨ht.1.le, ht.2⟩ hr hp

/-- Relative errors of the leading terms of the quantile gap and derivative. -/
theorem factor_bounds_positive (ht : t ∈ Ioo (0 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hp : p ∈ Ioc (0 : ℝ) (1 / 2)) :
    t * opposite r p / p ^ t ∈ Icc 0 (2 * p ^ (1-t)) ∧
    (1-p) ^ (r-1) / p ^ (t-1) ∈ Icc 0 (4 * p ^ (1-t)) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hp0 := hp.1
  have hv : 0 < 1 - p := by linarith [hp.2]
  have ⟨hol, hou⟩ := opposite_bounds hr.1 hr.2 hp0.le (by linarith)
  have ho : 0 ≤ opposite r p := hp0.le.trans hol
  have hv4 : (1-p) ^ (r-1) ≤ 4 := by
    refine (rpow_le_rpow_of_exponent_ge hv (by linarith) (show (-2:ℝ) ≤ r-1 by
      linarith [hr.1])).trans ?_
    rw [rpow_neg hv.le, rpow_two, inv_eq_one_div, div_le_iff₀ (by positivity)]
    nlinarith [hp.2, sq_nonneg (p-1 / 2)]
  constructor
  · refine ⟨by positivity, ?_⟩
    rw [rpow_sub hp0, rpow_one, ← mul_div_assoc]
    refine div_le_div_of_nonneg_right ?_ (by positivity)
    calc
      t * opposite r p ≤ opposite r p := mul_le_of_le_one_left ho ht.2.le
      _ ≤ p / (1-p) := hou
      _ ≤ 2*p := (div_le_iff₀ hv).mpr (by nlinarith [hp.2])
  · refine ⟨by positivity, ?_⟩
    rw [show t-1 = -(1-t) by ring, rpow_neg hp0.le, div_inv_eq_mul]
    exact mul_le_mul_of_nonneg_right hv4 (by positivity)

theorem factor_bounds_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hp : p ∈ Ioc (0 : ℝ) (1 / 2)) :
    t * opposite r p / p ^ t ∈ Icc 0 (2 * p ^ (1-t)) ∧
    (1-p) ^ (r-1) / p ^ (t-1) ∈ Icc 0 (4 * p ^ (1-t)) :=
  factor_bounds_positive ⟨by linarith [ht.1], ht.2⟩ hr hp

theorem factor_bounds (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hp : p ∈ Ioc (0 : ℝ) (1 / 2)) :
    t * opposite r p / p ^ t ∈ Icc 0 (2 * p ^ (1-t)) ∧
    (1-p) ^ (r-1) / p ^ (t-1) ∈ Icc 0 (4 * p ^ (1-t)) :=
  factor_bounds_closed ⟨ht.1.le, ht.2⟩ hr hp

/-- A uniform finite error bound for the fractional log-density pole. -/
theorem log_error (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    (hp : p ∈ Ioc (0 : ℝ) (1 / 2)) :
    |logDensity t r p - (1/t-1) * log (gap t r p)| ≤ 6 * gap t r p ^ (1/t-1) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hp0 := hp.1
  have hβ : 0 < 1/t-1 := sub_pos.mpr ((lt_div_iff₀ ht0).mpr (by linarith [ht.2]))
  have hβ' : 1/t-1 ≤ 1 := by
    rw [sub_le_iff_le_add, div_le_iff₀ ht0]
    linarith [ht.1]
  let u := t * opposite r p / p ^ t
  let v := (1-p) ^ (r-1) / p ^ (t-1)
  have hu : u ∈ Icc 0 (2 * p ^ (1-t)) := (factor_bounds ht hr hp).1
  have hv : v ∈ Icc 0 (4 * p ^ (1-t)) := (factor_bounds ht hr hp).2
  have hp1 : p ^ (1-t) ≤ gap t r p ^ (1/t-1) := by
    have h := rpow_le_rpow (rpow_nonneg hp0.le t)
      (gap_lower ht hr ⟨hp0, by linarith [hp.2]⟩) hβ.le
    rwa [← rpow_mul hp0.le, show t * (1/t-1) = 1-t by field_simp] at h
  have hu' : 0 < 1+u := by linarith [hu.1]
  have hv' : 0 < 1+v := by linarith [hv.1]
  have heu : gap t r p = p ^ t * (1+u) := by
    unfold gap u
    rw [mul_add, mul_one, mul_div_cancel₀ _ (by positivity)]
  have hev : p ^ (t-1) + (1-p) ^ (r-1) = p ^ (t-1) * (1+v) := by
    unfold v
    rw [mul_add, mul_one, mul_div_cancel₀ _ (by positivity)]
  have he : logDensity t r p - (1/t-1)*log (gap t r p) =
      -log (1+v) - (1/t-1)*log (1+u) := by
    unfold logDensity
    rw [heu, hev, log_mul (by positivity) hv'.ne', log_mul (by positivity) hu'.ne',
        log_rpow hp0, log_rpow hp0]
    field_simp
    ring
  have hlu := log_nonneg (show 1 ≤ 1+u by linarith [hu.1])
  have hlv := log_nonneg (show 1 ≤ 1+v by linarith [hv.1])
  rw [he, abs_of_nonpos (by linarith [mul_nonneg hβ.le hlu])]
  linarith [mul_le_of_le_one_left hlu hβ', log_le_sub_one_of_pos hu',
    log_le_sub_one_of_pos hv', hu.2, hv.2]

/-- Exact power approximation for the log density ratio between two marks.
The opposite shape may also change. -/
theorem ratio_error {q s : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Icc (-1 : ℝ) 1) (hs : s ∈ Icc (-1 : ℝ) 1)
    (hp : p ∈ Ioc (0 : ℝ) (1 / 2)) (hq : q ∈ Ioc (0 : ℝ) (1 / 2)) :
    |(logDensity t s q - logDensity t r p) - (1/t-1) * log (gap t s q / gap t r p)| ≤
      6 * gap t s q ^ (1/t-1) + 6 * gap t r p ^ (1/t-1) := by
  have hp' := (rpow_pos_of_pos hp.1 t).trans_le
    (gap_lower ht hr ⟨hp.1, by linarith [hp.2]⟩)
  have hq' := (rpow_pos_of_pos hq.1 t).trans_le
    (gap_lower ht hs ⟨hq.1, by linarith [hq.2]⟩)
  rw [log_div hq'.ne' hp'.ne', mul_sub, sub_sub_sub_comm]
  simpa only [sub_zero, zero_sub, abs_neg] using
    (abs_sub_le (logDensity t s q - (1/t-1) * log (gap t s q)) 0
    (logDensity t r p - (1/t-1) * log (gap t r p))).trans
      (add_le_add (by simpa only [sub_zero] using log_error ht hs hq)
        (by simpa only [zero_sub, abs_neg] using log_error ht hr hp))

/-- A positive scaled mark ensures a probability in the left half eventually. -/
theorem mark_small {p r : ℕ → ℝ} {Y : ℝ}
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hp : ∀ᶠ n in atTop, p n ∈ Ioo 0 1 ∧ r n ∈ Icc (-1) 1)
    (hy : Tendsto (fun n : ℕ ↦ (n : ℝ) ^ t * gap t (r n) (p n)) atTop (𝓝 Y)) :
    Tendsto (fun n ↦ gap t (r n) (p n)) atTop (𝓝 0) ∧
    ∀ᶠ n in atTop, p n ∈ Ioc (0 : ℝ) (1 / 2) := by
  have hf := (tendsto_rpow_atTop (show 0 < t by linarith [ht.1])).comp
    (tendsto_natCast_atTop_atTop (R := ℝ))
  have h0 : Tendsto (fun n ↦ gap t (r n) (p n)) atTop (𝓝 0) := by
    refine (hy.div_atTop hf).congr' ?_
    filter_upwards [eventually_gt_atTop 0] with n hn
    simp only [Function.comp_apply]
    exact mul_div_cancel_left₀ _ (by positivity)
  refine ⟨h0, ?_⟩
  filter_upwards [hp, h0.eventually (gt_mem_nhds (by norm_num : (0 : ℝ) < 1 / 2))]
    with n hn hx
  have h := rpow_le_rpow_of_exponent_ge hn.1.1 hn.1.2.le ht.2.le
  rw [rpow_one] at h
  exact ⟨hn.1.1, h.trans ((gap_lower ht hn.2 hn.1).trans hx.le)⟩

/-- A shift of the scaled inward gap from Y to Y + z has the individual
Poisson log likelihood increment β log(1+z/Y). -/
theorem mark_limit {p q r s : ℕ → ℝ} {Y z : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hp : ∀ᶠ n in atTop, p n ∈ Ioo 0 1 ∧ r n ∈ Icc (-1) 1)
    (hq : ∀ᶠ n in atTop, q n ∈ Ioo 0 1 ∧ s n ∈ Icc (-1) 1)
    (hY : 0 < Y) (hz : 0 < Y + z)
    (hy : Tendsto (fun n : ℕ ↦ (n : ℝ) ^ t * gap t (r n) (p n)) atTop (𝓝 Y))
    (hx : Tendsto (fun n : ℕ ↦ (n : ℝ) ^ t * gap t (s n) (q n)) atTop (𝓝 (Y + z))) :
    Tendsto (fun n ↦ logDensity t (s n) (q n) - logDensity t (r n) (p n))
      atTop (𝓝 ((1/t-1) * log (1+z/Y))) := by
  obtain ⟨hp0, hp'⟩ := mark_small ht hp hy
  obtain ⟨hq0, hq'⟩ := mark_small ht hq hx
  have ht0 : 0 < t := by linarith [ht.1]
  have hb : 0 < 1/t-1 := sub_pos.mpr ((lt_div_iff₀ ht0).mpr (by linarith [ht.2]))
  have hsmall := ((hq0.rpow_const (.inr hb.le)).const_mul 6).add
    ((hp0.rpow_const (.inr hb.le)).const_mul 6)
  rw [zero_rpow hb.ne', mul_zero, add_zero] at hsmall
  have hratio : Tendsto (fun n ↦ gap t (s n) (q n) / gap t (r n) (p n))
      atTop (𝓝 ((Y + z)/Y)) := by
    refine (hx.div hy hY.ne').congr' ?_
    filter_upwards [eventually_gt_atTop 0] with n hn
    simp only [Pi.div_apply]
    exact mul_div_mul_left _ _ (by positivity)
  have hlog := (hratio.log (div_pos hz hY).ne').const_mul (1/t-1)
  rw [add_div, div_self hY.ne'] at hlog
  have herr : Tendsto (fun n ↦ (logDensity t (s n) (q n) - logDensity t (r n) (p n))
      - (1/t-1) * log (gap t (s n) (q n) / gap t (r n) (p n))) atTop (𝓝 0) := by
    rw [tendsto_zero_iff_abs_tendsto_zero]
    refine squeeze_zero' (Eventually.of_forall (fun _ ↦ abs_nonneg _)) ?_ hsmall
    filter_upwards [hp, hq, hp', hq'] with n a b c d
    exact ratio_error ht a.2 b.2 c d
  simpa only [sub_add_cancel, zero_add] using herr.add hlog

/-- The spatial score −D'/(tD²) in normalized distance units. -/
def score (t r p : ℝ) : ℝ :=
  ((1-t)*p ^ (t-2) - (1-r)*(1-p) ^ (r-2)) / (t * (p ^ (t-1) + (1-p) ^ (r-1))^2)

/-- Parametric derivative identity justifying the score convention.
The denominator is positive at every feasible interior mark. -/
theorem score_derivative (ht : 0 < t) (hp : p ∈ Ioo (0 : ℝ) 1) :
    let d := t * (p ^ (t-1) + (1-p) ^ (r-1))
    0 < d ∧ HasDerivAt (gap t r) d p ∧
      HasDerivAt (logDensity t r) (score t r p * d) p := by
  have ha := hp.1
  have hb := sub_pos.mpr hp.2
  have hid := hasDerivAt_id' p
  have hv := hid.const_sub 1
  have hop : HasDerivAt (opposite r) ((1-p) ^ (r-1)) p := by
    by_cases h : r = 0
    · subst r
      convert (hv.log hb.ne').neg using 1
      · ext y
        simp [opposite]
      · simp [rpow_neg_one, neg_div]
    · have he := ((hv.rpow_const (p := r) (.inl hb.ne')).const_sub 1).div_const r
      simp only [neg_mul, one_mul, neg_neg, mul_div_cancel_left₀ _ h] at he
      convert he using 1
      ext y
      simp [opposite, h]
  have hden : 0 < p ^ (t-1) + (1-p) ^ (r-1) := by positivity
  refine ⟨by positivity, ?_, ?_⟩
  · have hg := (hid.rpow_const (p := t) (.inl ha.ne')).add (hop.const_mul t)
    convert hg using 1
    · rfl
    · ring
  · have hd := (hid.rpow_const (p := t-1) (.inl ha.ne')).add
      (hv.rpow_const (p := r-1) (.inl hb.ne'))
    have he := (hd.log hden.ne').neg
    simp only [one_mul, neg_mul, Pi.add_apply, show t-1-1 = t-2 by ring,
      show r-1-1 = r-2 by ring] at he
    dsimp only [score]
    convert he using 1
    · rfl
    field_simp
    ring

theorem score_factor (hp : 0 < p) :
    gap t r p * score t r p =
      (1 + t * opposite r p / p ^ t) *
      ((1-t) - (1-r)*(1-p) ^ (r-2) / p ^ (t-2)) /
      (t * (1 + (1-p) ^ (r-1) / p ^ (t-1))^2) := by
  have h1 : p ^ (t-1) + (1-p) ^ (r-1) =
      p ^ (t-1) * (1 + (1-p) ^ (r-1) / p ^ (t-1)) := by
    rw [mul_add, mul_one, mul_div_cancel₀ _ (by positivity)]
  have h2 : (1-t)*p ^ (t-2) - (1-r)*(1-p) ^ (r-2) =
      p ^ (t-2) * ((1-t) - (1-r)*(1-p) ^ (r-2) / p ^ (t-2)) := by
    rw [mul_sub, mul_div_cancel₀ _ (by positivity), mul_comm (1-t)]
  have h3 : gap t r p = p ^ t * (1 + t * opposite r p / p ^ t) := by
    unfold gap
    rw [mul_add, mul_one, mul_div_cancel₀ _ (by positivity)]
  have h4 : p ^ t * p ^ (t-2) = (p ^ (t-1)) ^ 2 := by
    rw [← rpow_add hp, sq, ← rpow_add hp]
    congr 1
    ring
  unfold score
  rw [h1, h2, h3, ← mul_div_assoc, mul_mul_mul_comm, h4, mul_pow,
    mul_left_comm t, mul_div_mul_left _ _ (by positivity)]

/-- The normalized spatial score has the required pole coefficient. -/
theorem pole_limit {p r : ℕ → ℝ} {Y : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hp : ∀ᶠ n in atTop, p n ∈ Ioo 0 1 ∧ r n ∈ Icc (-1) 1)
    (hy : Tendsto (fun n : ℕ ↦ (n : ℝ) ^ t * gap t (r n) (p n)) atTop (𝓝 Y)) :
    Tendsto (fun n ↦ gap t (r n) (p n) * score t (r n) (p n))
      atTop (𝓝 (1/t-1)) := by
  obtain ⟨hg, hp'⟩ := mark_small ht hp hy
  have ht0 : 0 < t := by linarith [ht.1]
  have hp0 : Tendsto p atTop (𝓝 0) := by
    refine squeeze_zero' (hp.mono fun _ hn ↦ hn.1.1.le) ?_ hg
    filter_upwards [hp] with n hn
    have h := rpow_le_rpow_of_exponent_ge hn.1.1 hn.1.2.le ht.2.le
    rw [rpow_one] at h
    exact h.trans (gap_lower ht hn.2 hn.1)
  have hpow := hp0.rpow_const (p := 1-t) (.inr (by linarith [ht.2]))
  rw [zero_rpow (by linarith [ht.2])] at hpow
  have hu : Tendsto (fun n ↦ t * opposite (r n) (p n) / p n ^ t) atTop (𝓝 0) := by
    have h := hpow.const_mul 2
    rw [mul_zero] at h
    exact squeeze_zero' ((hp.and hp').mono fun _ hn ↦ (factor_bounds ht hn.1.2 hn.2).1.1)
      ((hp.and hp').mono fun _ hn ↦ (factor_bounds ht hn.1.2 hn.2).1.2) h
  have hv : Tendsto (fun n ↦ (1-p n) ^ (r n-1) / p n ^ (t-1)) atTop (𝓝 0) := by
    have h := hpow.const_mul 4
    rw [mul_zero] at h
    exact squeeze_zero' ((hp.and hp').mono fun _ hn ↦ (factor_bounds ht hn.1.2 hn.2).2.1)
      ((hp.and hp').mono fun _ hn ↦ (factor_bounds ht hn.1.2 hn.2).2.2) h
  have hw : Tendsto (fun n ↦ (1-r n)*(1-p n) ^ (r n-2) / p n ^ (t-2))
      atTop (𝓝 0) := by
    have h := hv.const_mul 2
    rw [mul_zero] at h
    refine squeeze_zero' ?_ ?_ h
    · filter_upwards [hp] with n hn
      have h1 := hn.1.1
      have h2 := sub_pos.mpr hn.1.2
      have h3 := sub_nonneg.mpr hn.2.2
      positivity
    · filter_upwards [hp, hp'] with n hn hn'
      have h1 := hn.1.1
      have h2 := sub_pos.mpr hn.1.2
      rw [show r n-2 = (r n-1)-1 by ring, show t-2 = (t-1)-1 by ring,
        rpow_sub h2, rpow_sub h1, rpow_one, rpow_one]
      have aux : (1-r n)*p n ≤ 2*(1-p n) := by nlinarith [hn.2.1, hn'.2]
      field_simp
      nlinarith
  have h := ((hu.const_add 1).mul (hw.const_sub (1-t))).div
    (((hv.const_add 1).pow 2).const_mul t) (by simpa using ht0.ne')
  simp only [add_zero, one_mul, sub_zero, one_pow, mul_one, sub_div, div_self ht0.ne'] at h
  refine h.congr' ?_
  filter_upwards [hp] with n hn
  simp only [Pi.div_apply]
  exact (score_factor hn.1.1).symm

/-- Dividing by the endpoint rate gives the pole used for compensation. -/
theorem scaled_score {p r : ℕ → ℝ} {Y : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hp : ∀ᶠ n in atTop, p n ∈ Ioo 0 1 ∧ r n ∈ Icc (-1) 1)
    (hY : 0 < Y)
    (hy : Tendsto (fun n : ℕ ↦ (n : ℝ) ^ t * gap t (r n) (p n)) atTop (𝓝 Y)) :
    Tendsto (fun n : ℕ ↦ score t (r n) (p n) / (n : ℝ) ^ t)
      atTop (𝓝 ((1/t-1)/Y)) := by
  refine ((pole_limit ht hp hy).div hy hY.ne').congr' ?_
  filter_upwards [hp] with n hn
  have hg := (rpow_pos_of_pos hn.1.1 t).trans_le (gap_lower ht hn.2 hn.1)
  simp only [Pi.div_apply]
  rw [mul_comm ((n : ℝ) ^ t), mul_div_mul_left _ _ hg.ne']

/-- The exact centered single-mark shift converges to the nonlinear term
of the compensated Poisson likelihood, including varying shift probes. -/
theorem compensated_mark {p q r s u : ℕ → ℝ} {Y z : ℝ}
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hp : ∀ᶠ n in atTop, p n ∈ Ioo 0 1 ∧ r n ∈ Icc (-1) 1)
    (hq : ∀ᶠ n in atTop, q n ∈ Ioo 0 1 ∧ s n ∈ Icc (-1) 1)
    (hY : 0 < Y) (hz : 0 < Y + z)
    (hy : Tendsto (fun n : ℕ ↦ (n : ℝ) ^ t * gap t (r n) (p n)) atTop (𝓝 Y))
    (hu : Tendsto u atTop (𝓝 z))
    (hshift : ∀ᶠ n in atTop, gap t (s n) (q n) =
      gap t (r n) (p n) + u n / (n : ℝ) ^ t) :
    Tendsto (fun n : ℕ ↦ logDensity t (s n) (q n) - logDensity t (r n) (p n) -
        u n * (score t (r n) (p n) / (n : ℝ) ^ t))
      atTop (𝓝 ((1/t-1)*(log (1+z/Y) - z/Y))) := by
  have hx : Tendsto (fun n : ℕ ↦ (n : ℝ) ^ t * gap t (s n) (q n)) atTop (𝓝 (Y + z)) := by
    refine (hy.add hu).congr' ?_
    filter_upwards [hshift, eventually_gt_atTop 0] with n hs hn
    rw [hs, mul_add, mul_div_cancel₀ _ (by positivity)]
  have h := (mark_limit ht hp hq hY hz hy hx).sub (hu.mul (scaled_score ht hp hY hy))
  rw [mul_sub, ← mul_div_assoc, mul_comm (1/t-1) z, mul_div_assoc]
  exact h

end Asymptotics.FKMLFractionalDensity
