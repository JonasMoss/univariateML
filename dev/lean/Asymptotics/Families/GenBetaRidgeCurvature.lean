module

public import Asymptotics.Families.GenBetaRidgeTilt
public import Asymptotics.Families.GenBetaRidgeCoercive
public import Asymptotics.Families.GenBetaRidgeJensen
public import Asymptotics.Families.GenBetaRidgeLocalize
public import Asymptotics.Families.GenBetaRidgeResult

set_option linter.style.header false

/-! # Likelihood curvature at bounded positive powers

The absolute first moment of every normalized score direction stays
positive all the way down to zero power. A lower bound for the exponential
moment converts this into quadratic likelihood curvature. The argument
avoids any uniform bounds on derivatives of the log gamma normalizer.

## Deviations

The gamma endpoint is used in the compactness argument. The likelihood
inequality here covers positive powers only.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

open ProbabilityTheory
open scoped ENNReal

open Face
variable {A a c u v R : ℝ} {n : ℕ}

private theorem log_lower {k t : ℝ} (hk : 0 < k) (ht : 0 ≤ t) (ht' : t ≤ 1) :
    k / (1 + k) * t ≤ log (1 + k * t) := by
  have h := log_le_sub_one_of_pos (inv_pos.mpr (show 0 < 1 + k * t by positivity))
  rw [Real.log_inv] at h
  refine le_trans ?_ (show 1 - (1 + k * t)⁻¹ ≤ log (1 + k * t) by linarith)
  rw [div_mul_eq_mul_div, show 1 - (1 + k * t)⁻¹ = k * t / (1 + k * t) by field_simp; ring]
  exact div_le_div_of_nonneg_left (by positivity) (by positivity) (by nlinarith)

def Curvature (A c : ℝ) : Prop :=
  ∀ a ∈ Ioc 0 A, ∀ u v : ℝ, 0 < 1 + u → 0 < 1 + v → |u| + |v| ≤ 1 →
    c * (|u| + |v|)^2 ≤ cost a u v

theorem compact_curvature (hA : 0 < A) : ∃ c > (0 : ℝ), Curvature A c := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  obtain ⟨k, hk, hd⟩ := direction_lower hA
  let d := k^2 / 8
  have hp : 0 < d := by unfold d; positivity
  refine ⟨d / (1 + d), by positivity, ?_⟩
  intro a ha u v hu hv h
  obtain ⟨hi, hm⟩ := tilt_eq ha.1 hu hv
  have he := exp_quadratic (direction_integrable ha.1.le u v)
    (direction_centered ha.1.le u v) hi
  have hsq := pow_le_pow_left₀ (by positivity) (hd a ⟨ha.1.le, ha.2⟩ u v) 2
  rw [mul_pow] at hsq
  refine (log_lower hp (sq_nonneg _) (by nlinarith [abs_nonneg u, abs_nonneg v])).trans ?_
  rw [Real.log_le_iff_le_exp (by positivity), ← hm]
  exact le_trans (by unfold d; linarith only [hsq]) he

private theorem compact_gain (x : Fin n → ℝ) (hn : 0 < n)
    (h : Curvature A c) (ha : a ∈ Ioc 0 A)
    (hz : |bulk x| ≤ R) (hs : |shapeSum x a / sqrt n| ≤ R)
    (hu : 0 < 1 + u) (hv : 0 < 1 + v) (hb : |u| + |v| ≤ 1) :
    let r := (|u| + |v|) * sqrt n
    gain x a (1 + u) (1 + v) ≤ R * r - c * r^2 := by
  have hn' : 0 < (n : ℝ) := by positivity
  have hs' : 0 < sqrt n := by positivity
  unfold bulk at hz
  rw [abs_div, abs_of_pos hs', div_le_iff₀ hs'] at hz hs
  have h₁ := (le_abs_self (u * rateSum x)).trans (by
    rw [abs_mul]; exact mul_le_mul_of_nonneg_left hz (abs_nonneg u) :
      |u * rateSum x| ≤ |u| * (R * sqrt n))
  have h₂ := (le_abs_self (v * shapeSum x a)).trans (by
    rw [abs_mul]; exact mul_le_mul_of_nonneg_left hs (abs_nonneg v) :
      |v * shapeSum x a| ≤ |v| * (R * sqrt n))
  dsimp only
  rw [gain_cost x ha.1, mul_pow, sq_sqrt hn'.le]
  linarith only [h₁, h₂, mul_le_mul_of_nonneg_left (h a ha u v hu hv hb) hn'.le]

private theorem compact_bound (x : Fin n → ℝ) (hn : 0 < n) (hc : 0 < c)
    (h : Curvature A c) (ha : a ∈ Ioc 0 A)
    (hz : |bulk x| ≤ R) (hs : |shapeSum x a / sqrt n| ≤ R)
    (hr : R < c * sqrt n) (hr' : R ^ 2 ≤ c * (radius n / 2))
    {l q : ℝ} (hl : 0 < l) (hq : 0 < q) :
    gain x a l q ≤ radius n / 2 := by
  have hn' : 0 < (n : ℝ) := by positivity
  have hpos : 0 < sqrt n := by positivity
  by_cases hw : 0 ≤ gain x a l q
  · have hedge (u v : ℝ) (hu : 0 < 1 + u) (hv : 0 < 1 + v) (hb : |u| + |v| = 1) :
        gain x a (1 + u) (1 + v) < 0 := by
      refine lt_of_le_of_lt (compact_gain x hn h ha hz hs hu hv hb.le) ?_
      rw [hb, one_mul]
      nlinarith [mul_lt_mul_of_pos_right hr hpos]
    have ht := compact_localize x ha.1 hedge hl hq hw
    have hu := compact_gain x hn h ha hz hs (u := l - 1) (v := q - 1)
      (by linarith) (by linarith) ht.le
    rw [add_sub_cancel, add_sub_cancel] at hu
    refine hu.trans ?_
    generalize (|l - 1| + |q - 1|) * sqrt n = d
    apply le_of_mul_le_mul_left _ hc
    nlinarith [sq_nonneg (R - c * d), sq_nonneg (c * d), sq_nonneg R]
  exact (le_of_not_ge hw).trans (nonneg_of_mul_nonneg_right
    ((sq_nonneg R).trans hr') hc)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem compact_limit (s : IIDSample P (expMeasure 1)) (hA : 0 < A) :
    ∀ᶠ i in highProbability P, let x := fun j : Fin i.1 ↦ s.obs j i.2
      ∀ a ∈ Ioc 0 A, ∀ l q : ℝ, 0 < l → 0 < q → gain x a l q - baseline x ≤ radius i.1 / 2 := by
  obtain ⟨c, hc, h⟩ := compact_curvature hA
  let R (n : ℕ) := min (c * sqrt n / 2) (sqrt (c * (radius n / 2)))
  have ht : Tendsto R atTop atTop := by
    have h₁ := (Real.tendsto_sqrt_atTop.comp
      (tendsto_natCast_atTop_atTop (R := ℝ))).const_mul_atTop hc
    have h₂ := Real.tendsto_sqrt_atTop.comp
      ((radius_atTop.atTop_div_const (by norm_num : (0 : ℝ) < 2)).const_mul_atTop hc)
    refine tendsto_atTop.2 fun r ↦ ?_
    filter_upwards [(h₁.atTop_div_const (by norm_num : (0 : ℝ) < 2)).eventually
      (eventually_ge_atTop r), h₂.eventually (eventually_ge_atTop r)] with n h₃ h₄
    exact le_min h₃ h₄
  filter_upwards [bulk_bound s ht, compact_shape_small s hA ht, bulk_small s,
    highProbability_atTop P (central_window info_pos)] with i hz hs hb hw
  intro x a ha l q hl hq
  obtain ⟨⟨t, ht⟩, hr, hr', hh⟩ := hw
  have hn := (hh t ht).sample
  have hn' : 0 < (i.1 : ℝ) := by positivity
  have hbase : 0 ≤ baseline x := by
    have hx := baseline_sum_pos x (hh t ht) hr hr' hb
    simpa [gain_one] using baseline_max x hx a 1 one_pos
  refine (sub_le_self _ hbase).trans (compact_bound x hn hc h ha (R := R i.1)
    (hz.trans (by linarith [abs_nonneg (bulk x)])) (hs a ha) ?_ ?_ hl hq)
  · exact lt_of_le_of_lt (min_le_left _ _) (half_lt_self (by positivity))
  · have hpos := zero_lt_one.trans_le hr
    refine (pow_le_pow_left₀ (by positivity) (min_le_right _ _) 2).trans ?_
    exact (sq_sqrt (by positivity)).le

end
end Asymptotics.GenBetaRidge
end
