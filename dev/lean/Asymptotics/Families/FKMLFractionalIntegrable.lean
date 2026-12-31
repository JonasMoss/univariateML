module

public import Asymptotics.Families.FKMLFractionalPair
public import Asymptotics.Families.FKMLFractionalDerivative
public import Asymptotics.Families.FKMLFractionalRemainder
import all Asymptotics.Families.FKMLWindows
import Mathlib.Analysis.SpecialFunctions.ImproperIntegrals
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Moments after subtracting the fractional endpoint pole

The other endpoint contributes a bounded term by reflection. At the target
endpoint the remainder grows at most as p^(1-2t), permitting a moment above 1 / t.

## Deviations
The opposite shape may equal 1/2. The centering constant is arbitrary
and the moment bound alone does not imply a centered score.
-/

@[expose] public section
noncomputable section
open MeasureTheory Real Set Filter
namespace Asymptotics.FKMLFractional

variable {t r p : ℝ}

private theorem power_moment {f : ℝ → ℝ} {K a q : ℝ} (hf : Measurable f)
    (hK : 0 ≤ K) (hq : 0 ≤ q) (ha : -1 < a * q)
    (hb : ∀ p ∈ Ioo (0 : ℝ) 1, |f p| ≤ K * p ^ a) :
    Integrable (fun p ↦ |f p| ^ q) unitLaw := by
  have hi : Integrable (fun p : ℝ ↦ p ^ (a * q)) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff one_pos).mpr ha
  refine (hi.const_mul (K ^ q)).mono' (by fun_prop) ?_
  unfold unitLaw
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  rw [Real.norm_eq_abs, abs_of_nonneg (by positivity), Real.rpow_mul hp.1.le,
    ← Real.mul_rpow hK (Real.rpow_nonneg hp.1.le _)]
  exact Real.rpow_le_rpow (abs_nonneg _) (hb p hp) hq

/-- Every nonnegative moment strictly below the tail index exists. -/
theorem gap_inv_moment (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (1 / 2 : ℝ) 1)
    {q : ℝ} (hq : 0 ≤ q) (hqt : t * q < 1) :
    Integrable (fun p ↦ |(gap t r p)⁻¹| ^ q) unitLaw := by
  refine power_moment (f := fun p ↦ (gap t r p)⁻¹) (a := -t) (K := 1)
    (measurable_gap t r).inv zero_le_one hq (by linarith) ?_
  intro p hp
  have hb := power_le_gap (t := t) (r := r) (p := p) (by linarith [ht.1])
    ⟨by linarith [hr.1], hr.2.le⟩ ⟨hp.1.le, hp.2⟩
  have hpow := Real.rpow_pos_of_pos hp.1 t
  have hg := hpow.trans_le hb
  rw [one_mul, Real.rpow_neg hp.1.le, abs_of_pos (inv_pos.mpr hg)]
  exact (inv_le_inv₀ hg hpow).mpr hb

open FKMLFractionalDensity in
private theorem pole_bounded (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (1 / 2 : ℝ) 1)
    (hp : p ∈ Ioc (0 : ℝ) (1 / 2)) :
    |FKMLFractionalDensity.gap t r p * score t r p + 1| ≤ 58 := by
  have hb := pole_error_closed (r := r) ht ⟨by linarith [hr.1], hr.2.le⟩ hp
  have ht0 : 0 < t := by linarith [ht.1]
  have hc : 1 / t ≤ 2 := (div_le_iff₀ ht0).mpr (by linarith [ht.1])
  have hd := Real.rpow_le_one hp.1.le (by linarith [hp.2]) (sub_nonneg.mpr ht.2.le)
  rw [abs_le] at hb ⊢
  constructor <;> linarith [one_div_pos.mpr ht0]

private theorem reflected_score (ht : 0 < t) (hr : 0 < r) (hp : p ∈ Ioo (0 : ℝ) 1) :
    endpointScore t r p =
      -(gap r t (1 - p) * FKMLFractionalDensity.score r t (1 - p) + 1) := by
  have h1 := hp.1
  have h2 := sub_pos.mpr hp.2
  unfold endpointScore gap FKMLFractionalDensity.score
  simp only [FKMLWindows.opposite, ite_eq_right hr.ne', ite_eq_right ht.ne', sub_sub_cancel,
    add_comm ((1 - p) ^ (r - 1))]
  field_simp
  ring

/-- Uniform quantile envelope for the difference of the score and its pole. -/
theorem remainder_bound_wide (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (1 / 2 : ℝ) 1)
    (m : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) :
    |endpointScore t r p / (1 + t / r) - (1 / t - 1) * ((gap t r p)⁻¹ - m)| ≤
      (120 + |m|) * p ^ (1 - 2 * t) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr0 : 0 < r := by linarith [hr.1]
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨by linarith, hr.2.le⟩
  have hS : 1 ≤ 1 + t / r := le_add_of_nonneg_right (by positivity)
  have hS0 := zero_lt_one.trans_le hS
  have hc : 1 / t ≤ 2 := (div_le_iff₀ ht0).mpr (by linarith [ht.1])
  have hc0 : 0 ≤ 1 / t - 1 := sub_nonneg.mpr ((le_div_iff₀ ht0).mpr (by linarith [ht.2]))
  have hm : |(1 / t - 1) * m| ≤ |m| := by
    rw [abs_mul, abs_of_nonneg hc0]
    exact mul_le_of_le_one_left (abs_nonneg _) (by linarith)
  have hpow : 1 ≤ p ^ (1 - 2 * t) := by
    simpa using Real.rpow_le_rpow_of_exponent_ge hp.1 hp.2.le
      (show 1 - 2 * t ≤ 0 by linarith [ht.1])
  have hmp := le_mul_of_one_le_right (abs_nonneg m) hpow
  have hb := power_le_gap (p := p) ht0 hr' ⟨hp.1.le, hp.2⟩
  have hpt := Real.rpow_pos_of_pos hp.1 t
  have hg := hpt.trans_le hb
  have hdiv (x : ℝ) (hx : |x| ≤ 58) : |x / (1 + t / r)| ≤ 58 := by
    rw [abs_div, abs_of_pos hS0]
    exact (div_le_self (abs_nonneg _) hS).trans hx
  let s := FKMLFractionalDensity.score t r p
  rcases le_total p (1 / 2) with hl | hu
  · have hsmall : |gap t r p * s - (1 / t - 1)| ≤ 56 * p ^ (1 - t) :=
      FKMLFractionalDensity.pole_error_closed ht hr' ⟨hp.1, hl⟩
    have hd := hdiv (gap t r p * s + 1) (pole_bounded ht hr ⟨hp.1, hl⟩)
    have he : |s - (1 / t - 1) / gap t r p| ≤ 56 * p ^ (1 - 2 * t) := by
      rw [show s - (1 / t - 1) / gap t r p =
          (gap t r p * s - (1 / t - 1)) / gap t r p by field_simp,
        abs_div, abs_of_pos hg, show 1 - 2 * t = 1 - t - t by ring,
        Real.rpow_sub hp.1, ← mul_div_assoc]
      exact (div_le_div_of_nonneg_right hsmall hg.le).trans
        (div_le_div_of_nonneg_left ((abs_nonneg _).trans hsmall) hpt hb)
    rw [show endpointScore t r p / (1 + t / r) - (1 / t - 1) * ((gap t r p)⁻¹ - m) =
        (s - (1 / t - 1) / gap t r p) - (gap t r p * s + 1) / (1 + t / r) +
        (1 / t - 1) * m by unfold endpointScore s; field_simp; ring]
    rw [abs_le] at hd he hm ⊢
    constructor <;> linarith
  · have hx : |endpointScore t r p| ≤ 58 := by
      rw [reflected_score ht0 hr0 hp, abs_neg]
      exact pole_bounded hr ht ⟨sub_pos.mpr hp.2, by linarith⟩
    have hd := hdiv _ hx
    have hlu : p ≤ p ^ t := by
      simpa using Real.rpow_le_rpow_of_exponent_ge hp.1 hp.2.le ht.2.le
    have he : |(1 / t - 1) / gap t r p| ≤ 2 := by
      rw [abs_of_nonneg (div_nonneg hc0 hg.le), div_le_iff₀ hg]
      linarith
    rw [mul_sub, ← div_eq_mul_inv]
    rw [abs_le] at hd he hm ⊢
    constructor <;> linarith

theorem remainder_bound (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (m : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) :
    |endpointScore t r p / (1 + t / r) - (1 / t - 1) * ((gap t r p)⁻¹ - m)| ≤
      (120 + |m|) * p ^ (1 - 2 * t) :=
  remainder_bound_wide ⟨ht.1.le, ht.2⟩ ⟨hr.1.le, hr.2⟩ m hp

/-- The pole-subtracted score has a moment strictly above the fractional tail index. -/
theorem remainder_moment_wide (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (1 / 2 : ℝ) 1)
    (m : ℝ) :
    ∃ q ∈ Icc (1 : ℝ) 2, 1 < t * q ∧
      Integrable (fun p ↦ |endpointScore t r p / (1 + t / r) -
        (1 / t - 1) * ((gap t r p)⁻¹ - m)| ^ q) unitLaw := by
  have ht0 : 0 < t := by linarith [ht.1]
  have h1 : 1 < 1 / t := (lt_div_iff₀ ht0).mpr (by linarith [ht.2])
  have h2 : 1 / t < 2 := (div_lt_iff₀ ht0).mpr (by linarith [ht.1])
  have ht' : 0 < 2 * t - 1 := by linarith [ht.1]
  have h3 : 1 / t < 1 / (2 * t - 1) := by
    rw [div_lt_div_iff₀ ht0 ht']
    linarith [ht.2]
  obtain ⟨q, hl, hu⟩ := exists_between (lt_min h2 h3)
  obtain ⟨hq, hq'⟩ := lt_min_iff.mp hu
  rw [lt_div_iff₀ ht'] at hq'
  refine ⟨q, ⟨(h1.trans hl).le, hq.le⟩, by rwa [mul_comm, ← div_lt_iff₀ ht0], ?_⟩
  refine power_moment (f := fun p ↦ endpointScore t r p / (1 + t / r) -
      (1 / t - 1) * ((gap t r p)⁻¹ - m)) (K := 120 + |m|) (a := 1 - 2 * t)
      ?_ (by positivity) (by linarith) (by linarith) (fun _ ↦ remainder_bound_wide ⟨ht.1.le, ht.2⟩ hr m)
  have hg := measurable_gap t r
  unfold endpointScore FKMLFractionalDensity.score
  fun_prop

theorem remainder_moment (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1)
    (m : ℝ) :
    ∃ q ∈ Icc (1 : ℝ) 2, 1 < t * q ∧
      Integrable (fun p ↦ |endpointScore t r p / (1 + t / r) -
        (1 / t - 1) * ((gap t r p)⁻¹ - m)| ^ q) unitLaw :=
  remainder_moment_wide ht ⟨hr.1.le, hr.2⟩ m

end Asymptotics.FKMLFractional
