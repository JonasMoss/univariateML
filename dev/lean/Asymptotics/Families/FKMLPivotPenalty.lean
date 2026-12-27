module

import all Asymptotics.Families.FKMLPivotPath
public import Asymptotics.Families.FKMLPivotPath
import all Asymptotics.Families.FKMLShiftPenalty
import all Asymptotics.Families.FKMLStretchLeft
import all Asymptotics.Families.FKMLRegularRemainder
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A uniform endpoint penalty with a free fast shape

## Deviations
Issue #114. The slow shape is held fixed. The coefficient is uniform in
a neighborhood of the true fractional shape.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

open Asymptotics.FKMLFractionalDensity (curvature logDensity)

variable {q : Chart} {a t r m b x p u : ℝ}

private theorem uniform_curvature (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ c > (0 : ℝ), ∃ d ∈ Ioo (0 : ℝ) 1, ∀ a : ℝ, |a - t| ≤ d →
      a ∈ Ioo (1 / 2 : ℝ) 1 ∧ ∀ p ∈ Ioo (0 : ℝ) d,
      curvature a r p + 2 * c / (gap a r p) ^ 2 ≤ 0 := by
  have ht₀ : 0 < t := by linarith [ht.1]
  have hb : 0 < 1 / t - 1 := sub_pos.mpr ((one_lt_div ht₀).mpr ht.2)
  let B (z : ℝ × ℝ) := (z.2 ^ z.1 + z.1 * (2 * z.2)) ^ (1 / z.1 - 1)
  have hB : B (t,0) = 0 := by
    simp only [B, zero_rpow ht₀.ne', mul_zero, add_zero, zero_rpow hb.ne']
  have h : ContinuousAt B (t,0) := by
    exact ((continuousAt_snd.rpow continuousAt_fst (.inr ht₀)).add
      (continuousAt_fst.mul (continuousAt_const.mul continuousAt_snd))).rpow
      ((continuousAt_const.div continuousAt_fst ht₀.ne').sub continuousAt_const) (.inr hb)
  have hf : ContinuousAt (fun z : ℝ × ℝ ↦ 1 / z.1 - 1) (t,0) :=
    (continuousAt_const.div continuousAt_fst ht₀.ne').sub continuousAt_const
  have hU : ∀ᶠ z : ℝ × ℝ in 𝓝 (t, 0), z.1 ∈ Ioo (1 / 2 : ℝ) 1 ∧
      B z < (1 / t - 1) / 29600 ∧ (1 / t - 1) / 2 < 1 / z.1 - 1 :=
    (continuousAt_fst.eventually (Ioo_mem_nhds ht.1 ht.2)).and
      ((h.tendsto.eventually_lt_const (by rw [hB]; positivity)).and
        (hf.tendsto.eventually_const_lt (half_lt_self hb)))
  obtain ⟨D,hD,hsub⟩ := Metric.eventually_nhds_iff.mp hU
  let d := min (D / 2) (1 / 2)
  have hd : 0 < d := by unfold d; positivity
  have hd' : d ≤ 1 / 2 := min_le_right _ _
  have hdD : d < D := (min_le_left _ _).trans_lt (half_lt_self hD)
  refine ⟨(1 / t - 1) / 8, by positivity, d, ⟨hd,by linarith⟩, ?_⟩
  intro a ha
  have hsub' (p : ℝ) (hp : |p| ≤ d) := hsub (y := (a,p)) (by
    rw [Prod.dist_eq, Real.dist_eq, Real.dist_eq, sub_zero]
    exact max_lt (ha.trans_lt hdD) (hp.trans_lt hdD))
  have hat : a ∈ Ioo (1 / 2 : ℝ) 1 := (hsub' 0 (by simpa using hd.le)).1
  refine ⟨hat, fun p hp ↦ ?_⟩
  have ha₀ : 0 < a := by linarith [hat.1]
  have hp' := hp.2.trans_le hd'
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  have hg := (rpow_pos_of_pos hp.1 a).trans_le
    (power_le_gap ha₀ hr' ⟨hp.1.le, by linarith⟩)
  obtain ⟨h₁,h₂⟩ := (hsub' p (by rw [abs_of_pos hp.1]; exact hp.2.le)).2
  change (1 / t - 1) / 2 < 1 / a - 1 at h₂
  have hbd : gap a r p ^ (1 / a - 1) < (1 / t - 1) / 29600 :=
    (rpow_le_rpow hg.le (gap_le_power_add ha₀ hr' ⟨hp.1.le, hp'.le⟩)
      (by linarith)).trans_lt h₁
  have hh : curvature a r p + (1 / a - 1) / (gap a r p) ^ 2 ≤
      7400 * gap a r p ^ (1 / a - 3) :=
    (le_abs_self _).trans (FKMLFractionalDensity.curvature_error hat hr' ⟨hp.1,hp'.le⟩)
  rw [show 1 / a - 3 = 1 / a - 1 - 2 by ring, rpow_sub hg, rpow_two,
    ← mul_div_assoc] at hh
  have h₃ := div_le_div_of_nonneg_right
    (show 7400 * gap a r p ^ (1 / a - 1) ≤ 1 / a - 1 - 2 * ((1 / t - 1) / 8) by
      linarith only [hbd, h₂]) (sq_nonneg (gap a r p))
  rw [sub_div (1 / a - 1)] at h₃
  linarith only [h₃, hh]

private theorem pivot_log (k : Bool) (hq : q ∈ domain) (ht : 0 < q.2.1)
    (hm : 0 < 1 + m) (ha : 0 < q.2.1 + x) (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : gap (q.2.1 + x) q.2.2 u = (if k then 1 else (q.2.1 + x) / q.2.1) *
      pivotGap k (gap q.2.1 q.2.2 p) m) :
    logAt q p (pivotStep k q.2.1 m x) =
      logDensity (q.2.1 + x) q.2.2 u - log q.1.2 -
      (if k then log (1 + m) + log (1 + x / q.2.1) else 0) := by
  have h := pivot_physical k ht hm ha he
  rw [pivotChart, add_sub_cancel_left] at h
  rw [log_at_formula hq.1 hu h]
  cases k <;> simp [pivotStep, scaleAxisSS, locAxis, fastAxisBoth, logDensity, slopeQ] <;> ring

private theorem loc_charge {g U V : ℝ} (ht : 0 < t) (ha : 0 < a)
    (hu : U = a / t * (g + b)) (hv : V = a / t * (g + m)) (hu₀ : 0 < U) :
    ((m - b) / (g + |m| + |b|)) ^ 2 ≤ 64 * ((V - U) / max V U) ^ 2 := by
  have h₁ : max V U ≤ (a / t) * (g + |m| + |b|) := by
    rw [hu, hv, max_le_iff]
    constructor <;> apply mul_le_mul_of_nonneg_left _ (by positivity : 0 ≤ a / t) <;>
      linarith [le_abs_self m, le_abs_self b, abs_nonneg m, abs_nonneg b]
  have h₂ := hu₀.trans_le (le_max_right V U)
  have h₃ := h₂.trans_le h₁
  have he : (m - b) / (g + |m| + |b|) =
      (V - U) / (a / t * (g + |m| + |b|)) := by
    rw [hv, hu, ← mul_sub, add_sub_add_left_eq_sub, mul_div_mul_left _ _ (by positivity)]
  rw [he, div_pow, div_pow]
  refine le_trans (div_le_div_of_nonneg_left (sq_nonneg _) (sq_pos_of_pos h₂)
    (pow_le_pow_left₀ h₂.le h₁ 2)) ?_
  exact le_mul_of_one_le_left (by positivity) (by norm_num)

theorem pivot_penalty (k : Bool) (hq : q ∈ domain) (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ C > (0 : ℝ), ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) d,
      ∀ m b x : ℝ, |m| ≤ d → |b| ≤ d → |x| ≤ d →
      0 < gap q.2.1 q.2.2 p + m → 0 < gap q.2.1 q.2.2 p + b →
      ∀ u ∈ Ioo (0 : ℝ) 1, gap (q.2.1 + x) q.2.2 u =
        (if k then 1 else (q.2.1 + x) / q.2.1) * pivotGap k (gap q.2.1 q.2.2 p) b →
      logAt q p (pivotStep k q.2.1 m x) - logAt q p (pivotStep k q.2.1 b x) -
        pivotFactor k q.2.1 m b * pivotRef k (q.2.1 + x) q.2.2 u +
        C * charge q.2.1 q.2.2 p m b ≤ 0 := by
  have ht₀ : 0 < q.2.1 := by linarith [ht.1]
  obtain ⟨c,hc,e,he,hcurv⟩ := uniform_curvature ht hr
  obtain ⟨d,hd,hpath⟩ := pivot_path k hq ht hr e he
  obtain ⟨f,hf,hf',hsmall⟩ := path_radius ht hr he
  refine ⟨c / 64, by positivity, min d f, lt_min hd hf.1, ?_⟩
  intro p hp m b x hm hb hx hgm hgb u hu hu'
  have hp' : p ∈ Ioo (0 : ℝ) d := ⟨hp.1, (lt_min_iff.mp hp.2).1⟩
  have hm' := (le_min_iff.mp hm).2.trans hf'
  have hb' := (le_min_iff.mp hb).2.trans hf'
  have hm₀ : 0 < 1 + m := by linarith [(abs_le.mp hm').1]
  have hb₀ : 0 < 1 + b := by linarith [(abs_le.mp hb').1]
  let a := q.2.1 + x
  have hx' : |a - q.2.1| ≤ min d f := by simpa only [a, add_sub_cancel_left] using hx
  obtain ⟨ha,hcv⟩ := hcurv a ((le_min_iff.mp hx').2.trans hf.2)
  have ha₀ : 0 < a := by linarith [ha.1]
  obtain ⟨v,hv⟩ := hpath p hp' m (le_min_iff.mp hm).1 hgm
  obtain ⟨hv',hv₁,_⟩ := hv a (le_min_iff.mp hx').1
  have hv₂ : v a ∈ Ioo (0 : ℝ) 1 := ⟨hv'.1, hv'.2.trans he.2⟩
  obtain ⟨w,hw⟩ := hpath p hp' b (le_min_iff.mp hb).1 hgb
  obtain ⟨hw',hw₁,_⟩ := hw a (le_min_iff.mp hx').1
  have hue : u ∈ Ioo (0 : ℝ) e := by
    have heq : u = w a := (gap_strictMonoOn ha₀ q.2.2).injOn hu
      ⟨hw'.1,hw'.2.trans he.2⟩ (hu'.trans hw₁.symm)
    rwa [heq]
  have hpen := tangent_bound ha₀ hq.2.2 hc he.2 hcv hue hv'
  dsimp only at hpen
  have hU := (rpow_pos_of_pos hu.1 a).trans_le (power_le_gap ha₀ hq.2.2 ⟨hu.1.le,hu.2⟩)
  rw [pivot_log k hq ht₀ hm₀ ha₀ hv₂ hv₁, pivot_log k hq ht₀ hb₀ ha₀ hu hu', charge]
  cases k
  · simp only [pivotFactor, pivotRef, pivotGap, Bool.false_eq_true, ↓reduceIte] at hu' hv₁ ⊢
    have hc' := mul_le_mul_of_nonneg_left (loc_charge ht₀ ha₀ hu' hv₁ hU) hc.le
    have heq : FKMLFractionalDensity.score a q.2.2 u *
        (gap a q.2.2 (v a) - gap a q.2.2 u) =
        -(m - b) / q.2.1 * locationScore a q.2.2 u := by
      rw [shift_eq, hv₁, hu']
      field_simp
      ring
    rw [heq] at hpen
    unfold a at *
    linarith only [hc', hpen]
  simp only [pivotFactor, pivotRef, pivotGap, ↓reduceIte, one_mul] at hu' hv₁ ⊢
  have hub := ((eq_div_iff hb₀.ne').mp hu').symm
  have hvm := ((eq_div_iff hm₀.ne').mp hv₁).symm
  rw [mul_comm] at hub hvm
  have hV := (rpow_pos_of_pos hv₂.1 a).trans_le (power_le_gap ha₀ hq.2.2 ⟨hv₂.1.le,hv₂.2⟩)
  have hs := (lt_min_iff.mp (hsmall p ⟨hp.1,(lt_min_iff.mp hp.2).2⟩)).2
  have hU' : gap a q.2.2 u ≤ 1 / 2 := by
    unfold a
    rw [hu', div_le_iff₀ hb₀]
    linarith only [hs, (abs_le.mp hb').1, (le_abs_self b).trans (le_min_iff.mp hb).2]
  have hc' := mul_le_mul_of_nonneg_left (stretch_charge hub hvm hm' hb' hU hU' hV) hc.le
  have htang : FKMLFractionalDensity.score a q.2.2 u *
      (gap a q.2.2 (v a) - gap a q.2.2 u) =
      (m - b) / (1 + m) * (scaleScore a q.2.2 u + 1) := by
    have h := scale_gap ha₀ q.2.2 u
    change scaleScore a q.2.2 u + locationScore a q.2.2 u / a = _ at h
    rw [gap_diff hm₀ hub hvm, shift_eq]
    rw [shift_eq] at h
    linear_combination (-(m - b) / (1 + m)) * h
  rw [htang] at hpen
  unfold a at *
  linarith only [hc', hpen, stretch_log_lower hm₀ hb₀]

end Asymptotics.FKMLMixed
