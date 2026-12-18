module

public import Asymptotics.Families.ParetoJointTransfer
import all Asymptotics.Families.LocalRootDensityRatio

set_option linter.style.header false

/-!
# Exterior likelihood bounds for a free location and scale

The height bound costs one negative log scale per observation. A gap
bounded away from zero instead earns a positive multiple of log scale
from the upper tail. A sufficiently small fraction of observations
near the minimum therefore rules out collapse of the scale.

## Deviations

Both exponents are fixed. We use a lower exponent above one. These
deterministic bounds require a count condition on the sample.
-/

public section

open Real Set MeasureTheory
namespace Asymptotics.ParetoScaleGlobal

open ParetoClanMoving
open ParetoJointTransfer (region)

variable {p : GB2.Parameter}

@[expose] noncomputable def constantTerm (p : GB2.Parameter) :=
  log (p 0) - UnivariateML.Beta.logBeta (p 1, p 2)

@[expose] noncomputable def tailPower (p : GB2.Parameter) := p 2 * p 0

theorem tail_pos (hp : p ∈ GB2.domain) : 0 < tailPower p :=
  mul_pos hp.2.2.1 hp.1

private theorem pointwise (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    {x u b : ℝ} (hx : u < x) :
    let f := log (density u b (p 0) (p 1) (p 2) x)
    f ≤ constantTerm p - log b ∧ f ≤ constantTerm p - log (x - u) ∧
      f ≤ constantTerm p + tailPower p * log b - (tailPower p + 1) * log (x - u) := by
  dsimp only [constantTerm, tailPower]
  have hd : 0 < density u b (p 0) (p 1) (p 2) x := density_pos hx
  have h := log_le_log hd (density_edge_bound hx hp.2.1 hp.2.2.1)
  have k := log_le_log hd (density_tail_bound hx hp.2.1 hp.2.2.1)
  rw [Real.rpow_def_of_pos (sub_pos.mpr hx), ← exp_add, log_exp] at h k
  have ht := mul_pos hp.2.2.1 hp.1
  refine ⟨?_, ?_, by linarith only [k]⟩
  all_goals
    rcases le_total (log (x - u)) (log b) with he | he
    · linarith only [h, he, mul_nonneg (sub_nonneg.mpr ha.le) (sub_nonneg.mpr he)]
    · linarith only [k, he, mul_nonneg ht.le (sub_nonneg.mpr he)]

private theorem total_bound {n : ℕ} {d : ℕ → ℝ} {u b : ℝ} {B : ℝ}
    (h : (∀ i ∈ Finset.range n, u < d i) →
      ∑ i ∈ Finset.range n, log (density u b (p 0) (p 1) (p 2) (d i)) ≤ B) :
    ∑ i ∈ Finset.range n, criterion p (d i) (u,b) ≤ (B : EReal) := by
  by_cases hv : ∀ i ∈ Finset.range n, u < d i
  · let g (i : ℕ) := log (density u b (p 0) (p 1) (p 2) (d i))
    have he : ∀ i ∈ Finset.range n, criterion p (d i) (u,b) = (g i : EReal) :=
      fun i hi ↦ ite_eq_left (show 0 < density u b (p 0) (p 1) (p 2) (d i) from
        density_pos (hv i hi))
    rw [Finset.sum_congr rfl he]
    exact (map_sum Real.toERealAddHom g (Finset.range n)).symm.le.trans
      (EReal.coe_le_coe_iff.mpr (h hv))
  push Not at hv
  obtain ⟨i, hi, hx⟩ := hv
  have he : criterion p (d i) (u,b) = ⊥ := by
    change LocalRootExtended.densityLog (density u b (p 0) (p 1) (p 2) (d i)) = _
    simp [LocalRootExtended.densityLog, density, not_lt.mpr hx]
  rw [← Finset.add_sum_erase _ _ hi, he, EReal.bot_add]
  exact bot_le

private theorem collapse_sum {n : ℕ} {d : ℕ → ℝ} {u b t δ : ℝ}
    (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (hv : ∀ i ∈ Finset.range n, u < d i)
    (hu : u ≤ t + δ) (hδ : 0 < δ) (hb : log b ≤ 0)
    (hcount : (∑ i ∈ Finset.range n, if d i ≤ t + 2 * δ then (1 : ℝ) else 0) ≤
      (n : ℝ) * (tailPower p / (2 * (tailPower p + 1)))) :
    ∑ i ∈ Finset.range n, log (density u b (p 0) (p 1) (p 2) (d i)) ≤
      (n : ℝ) * (constantTerm p + (tailPower p + 1) * |log δ| + tailPower p / 2 * log b) := by
  let k := tailPower p
  let C := constantTerm p + (k + 1) * |log δ|
  have hk : 0 < k := tail_pos hp
  have hk1 : 0 < k + 1 := by positivity
  have h0 : 0 ≤ -((k + 1) * log b) := neg_nonneg.mpr (mul_nonpos_of_nonneg_of_nonpos hk1.le hb)
  calc
    _ ≤ ∑ i ∈ Finset.range n, ((C + k * log b) +
        (if d i ≤ t + 2 * δ then (1 : ℝ) else 0) * -((k + 1) * log b)) := by
      apply Finset.sum_le_sum
      intro i hi
      obtain ⟨h1, _, h2⟩ := pointwise hp ha (b := b) (hv i hi)
      change _ ≤ constantTerm p + k * log b - (k + 1) * log (d i - u) at h2
      unfold C
      split_ifs with h
      · linarith only [h1, mul_nonneg hk1.le (abs_nonneg (log δ))]
      · have he := log_le_log hδ (show δ ≤ d i - u by linarith)
        linarith only [h2, mul_le_mul_of_nonneg_left ((neg_abs_le _).trans he) hk1.le]
    _ ≤ (n : ℝ) * (C + k * log b) + (n : ℝ) * (k / (2 * (k + 1))) *
        -((k + 1) * log b) := by
      rw [Finset.sum_add_distrib, ← Finset.sum_mul, Finset.sum_const, Finset.card_range,
        nsmul_eq_mul]
      exact add_le_add le_rfl (mul_le_mul_of_nonneg_right hcount h0)
    _ = (n : ℝ) * (C + k / 2 * log b) := by field_simp; ring

/-- A single sample count and a true support condition suffice to bound
every exterior trial, including trials violating the fitted support. -/
theorem exterior_box (hp : p ∈ GB2.domain) (ha : 1 < p 0 * p 1)
    (t B : ℝ) {δ : ℝ} (hδ : 0 < δ) :
    ∃ K : Set (ℝ × ℝ), IsCompact K ∧ K ⊆ region ∧ (t, p 3) ∈ K ∧
    ∀ n (d : ℕ → ℝ), (∀ i, t < d i) → (∃ i ∈ Finset.range n, d i ≤ t + δ) →
      (∑ i ∈ Finset.range n, if d i ≤ t + 2 * δ then (1 : ℝ) else 0) ≤
        (n : ℝ) * (tailPower p / (2 * (tailPower p + 1))) →
      ∀ z ∈ region \ K, ∑ i ∈ Finset.range n, criterion p (d i) z ≤
        (((n : ℝ) * B : ℝ) : EReal) := by
  let k := tailPower p
  have hk : 0 < k := tail_pos hp
  have hb := hp.2.2.2
  let R := exp (constantTerm p - B)
  have hR : 0 < R := exp_pos _
  let C := constantTerm p + (k + 1) * |log δ|
  let r := exp (min 0 ((B - C) / (k / 2)))
  have hr : 0 < r := exp_pos _
  refine ⟨Icc (t - R) (t + δ) ×ˢ Icc (min (p 3) r) (max (p 3) R),
    isCompact_Icc.prod isCompact_Icc, fun z hz ↦ lt_of_lt_of_le (lt_min hb hr) hz.2.1,
    ⟨⟨sub_le_self _ hR.le, le_add_of_nonneg_right hδ.le⟩,
      min_le_left _ _, le_max_left _ _⟩, ?_⟩
  rintro n d hd ⟨j,hj,hmin⟩ hcount ⟨u,b⟩ ⟨hpos,hbad⟩
  apply total_bound
  intro hv
  have hu := (hv j hj).le.trans hmin
  have hsum (h : ∀ i ∈ Finset.range n, log (density u b (p 0) (p 1) (p 2) (d i)) ≤ B) :
      ∑ i ∈ Finset.range n, log (density u b (p 0) (p 1) (p 2) (d i)) ≤ (n : ℝ) * B := by
    simpa using Finset.sum_le_sum h
  by_cases hlow : t - R ≤ u
  · by_cases hs : min (p 3) r ≤ b
    · have hlarge : max (p 3) R < b :=
        lt_of_not_ge fun h ↦ hbad ⟨⟨hlow, hu⟩, hs, h⟩
      have he := (lt_log_iff_exp_lt (show 0 < b from hpos)).mpr
        (show exp (constantTerm p - B) < b from (le_max_right _ _).trans_lt hlarge)
      apply hsum
      exact fun i hi ↦ (pointwise hp ha (b := b) (hv i hi)).1.trans (by linarith only [he])
    · have hr' := (log_lt_iff_lt_exp (show 0 < b from hpos)).mpr
        (show b < exp (min 0 ((B - C) / (k / 2))) from
          (lt_of_not_ge hs).trans_le (min_le_right _ _))
      obtain ⟨hb0, hb1⟩ := lt_min_iff.mp hr'
      refine (collapse_sum hp ha hv hu hδ hb0.le hcount).trans ?_
      apply mul_le_mul_of_nonneg_left _ (Nat.cast_nonneg n)
      change C + k / 2 * log b ≤ B
      linarith only [(lt_div_iff₀ (half_pos hk)).mp hb1]
  · apply hsum
    intro i hi
    have he : constantTerm p - B < log (d i - u) :=
      (lt_log_iff_exp_lt (sub_pos.mpr (hv i hi))).mpr
        (show R < d i - u by linarith [hd i])
    exact (pointwise hp ha (b := b) (hv i hi)).2.1.trans (by linarith only [he])

end Asymptotics.ParetoScaleGlobal
end
