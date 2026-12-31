module

public import Asymptotics.Families.FKMLMultiChart
public import Asymptotics.Families.FKMLPivotPenalty
import all Asymptotics.Families.FKMLPivotPenalty
import all Asymptotics.Families.FKMLShiftLeft
import all Asymptotics.Families.FKMLPivotPath
public import Asymptotics.Families.FKMLPivotPath
import all Asymptotics.Families.FKMLShiftPenalty
import all Asymptotics.Families.FKMLStretchLeft
import all Asymptotics.Families.FKMLRegularRemainder
import Mathlib.Tactic

set_option linter.style.header false

/-!
# A uniform endpoint penalty with vector perturbations

## Deviations
Issue #114. Both shapes may vary. The coefficient is uniform in
a neighborhood of the true fractional shape.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

open Asymptotics.FKMLFractionalDensity (curvature logDensity)

variable {q : Chart} {m b p u : ℝ} {x : V}

def multiGap (k : Bool) (t g m : ℝ) (x : V) :=
  if k then (g + m) / (1 + m) else (t + x 1) / (t * exp (x 0)) * (g + m)

def multiRef (k : Bool) (t r : ℝ) (x : V) (u : ℝ) :=
  if k then scaleScore (t + x 1) (r + x 2) u
  else locationScore (t + x 1) (r + x 2) u / exp (x 0)

theorem multi_physical (k : Bool) (ht : 0 < q.2.1)
    (hm : 0 < 1 + m) (ha : 0 < q.2.1 + x 1)
    (he : gap (q.2.1 + x 1) (q.2.2 + x 2) u =
      multiGap k q.2.1 (gap q.2.1 q.2.2 p) m x) :
    physical (multiChart k q m x) u = physical q p := by
  have hx : 0 < (multiChart k q m x).2.1 := by
    rw [multiChart, multiStep_move k ht hm ha]
    exact ha
  rw [gap_physical hx, gap_physical ht, multiChart, multiStep_lower k ht hm ha,
    multiStep_move k ht hm ha, unit, unit]
  cases k <;> simp only [multiGap, Bool.false_eq_true, ↓reduceIte] at he ⊢ <;>
    rw [he] <;> field_simp <;> ring

theorem multi_log (k : Bool) (hq : q ∈ domain) (ht : 0 < q.2.1)
    (hm : 0 < 1 + m) (ha : 0 < q.2.1 + x 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (he : gap (q.2.1 + x 1) (q.2.2 + x 2) u =
      multiGap k q.2.1 (gap q.2.1 q.2.2 p) m x) :
    logAt q p (multiStep k q.2.1 m (x 0) (x 1) (x 2)) =
      logDensity (q.2.1 + x 1) (q.2.2 + x 2) u - log q.1.2 -
      (if k then log (1 + m) + log ((q.2.1 + x 1) / q.2.1) else x 0) := by
  have h := multi_physical k ht hm ha he
  unfold multiChart at h
  rw [log_at_formula hq.1 hu h]
  simp [multiStep, logDensity, slopeQ]
  ring

private theorem curvature_near {t : ℝ} (ht : t ∈ Ico (1/2:ℝ) 1) :
    ∃ c > (0 : ℝ), ∃ d ∈ Ioo (0 : ℝ) 1, ∀ a : ℝ, |a - t| ≤ d →
      a ∈ Ioo (0 : ℝ) 1 ∧ ∀ r ∈ Icc (-1 : ℝ) 1, ∀ p ∈ Ioo (0 : ℝ) d,
      curvature a r p + 2 * c / (gap a r p) ^ 2 ≤ 0 := by
  have ht₀ : 0 < t := by linarith [ht.1]
  have hb := sub_pos.mpr ht.2
  have h := power_zero (half_pos hb)
  obtain ⟨D,hD,hsub⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp
    (h.eventually_lt_const (show 0 < (1-t)/16 by positivity))
  let d := min D (min (t/2) ((1-t)/2))
  change 0 < D at hD
  have hd : 0 < d := by unfold d; positivity
  have hd' : d ≤ t/2 := (min_le_right _ _).trans (min_le_left _ _)
  have hd'' : d ≤ (1-t)/2 := (min_le_right _ _).trans (min_le_right _ _)
  refine ⟨(1-t)/64, by positivity, d, ⟨hd, by linarith [ht.2]⟩, fun a ha ↦ ?_⟩
  obtain ⟨hl,hu⟩ := abs_le.mp ha
  have ha' : a ∈ Ioo (0:ℝ) 1 := ⟨by linarith, by linarith⟩
  refine ⟨ha', fun r hr p hp ↦ ?_⟩
  have hp' : p < 1/2 := by linarith [hp.2, ht.2]
  have hx : p ^ ((1-t)/2) < (1-t)/16 := hsub ⟨hp.1,hp.2.trans_le (min_le_left _ _)⟩
  have hy := rpow_le_rpow_of_exponent_ge hp.1 (by linarith : p ≤ 1)
    (show (1-t)/2 ≤ 1-a by linarith)
  have hc := FKMLFractionalDensity.curvature_negative ha' hr ⟨hp.1,hp'.le⟩ (by linarith)
  have hg := (rpow_pos_of_pos hp.1 a).trans_le
    (power_le_gap ha'.1 hr ⟨hp.1.le, by linarith⟩)
  rw [← le_neg_iff_add_nonpos_right, ← neg_div, le_div_iff₀ (by positivity)]
  change gap a r p ^ 2 * curvature a r p ≤ -(1-a)/16 at hc
  linarith

theorem multi_small_gap (k : Bool) {t g d : ℝ} (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (ha : t + x 1 ∈ Ioo (0 : ℝ) 1) (hx : ‖x‖ ≤ 1 / 2)
    (hd : d ≤ 1 / 2) (hm : |m| ≤ d) (hg : 0 < g + m) :
    0 < multiGap k t g m x ∧ multiGap k t g m x ≤ 4 * (g + d) := by
  have ht₀ : 0 < t := by linarith [ht.1]
  have ha₀ : 0 < t + x 1 := by linarith [ha.1]
  have hmd := (le_abs_self m).trans hm
  have hm₀ : 1 / 2 ≤ 1 + m := by linarith [(abs_le.mp hm).1]
  cases k
  · have he : 1 / 2 ≤ exp (x 0) := by
      linarith [add_one_le_exp (x 0), (abs_le.mp ((PiLp.norm_apply_le x 0).trans hx)).1]
    have hf : (t + x 1) / (t * exp (x 0)) ≤ 4 := by
      rw [div_le_iff₀ (by positivity)]
      linarith [mul_le_mul ht.1 he (by norm_num) ht₀.le, ha.2]
    simp only [multiGap, Bool.false_eq_true, ↓reduceIte]
    exact ⟨mul_pos (div_pos ha₀ (mul_pos ht₀ (exp_pos _))) hg,
      mul_le_mul hf (by linarith) hg.le (by norm_num)⟩
  have hp : 0 < 1 + m := by linarith
  simp only [multiGap, ↓reduceIte, div_le_iff₀ hp]
  exact ⟨div_pos hg hp, by linarith [mul_le_mul_of_nonneg_left hm₀ (show 0 ≤ g + d by linarith)]⟩

/-- The same small probability neighborhood works for all the perturbed
shapes, including the lower constraint at the opposite end. -/
theorem multi_prob (k : Bool) {t r e : ℝ}
    (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))
    (he : e ∈ Ioo (0 : ℝ) 1) :
    ∃ d ∈ Ioc (0 : ℝ) e, d ≤ 1 / 2 ∧
    ∀ p ∈ Ioo (0 : ℝ) d, ∀ (x : V), ‖x‖ ≤ d →
    t + x 1 ∈ Ioo (0 : ℝ) 1 → r + x 2 ∈ Icc (-1 : ℝ) 1 →
    ∀ m : ℝ, |m| ≤ d → 0 < gap t r p + m →
    ∃ v ∈ Ioo (0 : ℝ) e, gap (t + x 1) (r + x 2) v = multiGap k t (gap t r p) m x ∧
      gap (t + x 1) (r + x 2) v ≤ 1 / 2 := by
  have h : e / 4 ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [he.1], by linarith [he.2]⟩
  obtain ⟨d, hd, hd', hsmall⟩ := path_radius_closed ht hr h
  refine ⟨d, ⟨hd.1, by linarith [hd.2,he.1]⟩, hd', ?_⟩
  intro p hp x hx ha hs m hm hg
  have ha₀ : 0 < t + x 1 := by linarith [ha.1]
  obtain ⟨hl, hu⟩ := multi_small_gap k ht ha (hx.trans hd') hd' hm hg
  have hb := (lt_min_iff.mp (hsmall p hp)).1
  have hlower : e ≤ gap (t + x 1) (r + x 2) e := by
    apply le_trans _ (power_le_gap ha₀ hs ⟨he.1.le, he.2⟩)
    simpa using rpow_le_rpow_of_exponent_ge he.1 he.2.le ha.2.le
  obtain ⟨v, hv, hv'⟩ := shifted_exists ha₀ (r + x 2) he hl (by linarith)
  exact ⟨v, hv, hv', by rw [hv']; linarith [he.2]⟩

theorem multi_penalty (k : Bool) (hq : q ∈ domain) (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ C > (0 : ℝ), ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) d,
      ∀ (m b : ℝ) (x : V), |m| ≤ d → |b| ≤ d → ‖x‖ ≤ d →
      q.2.2 + x 2 ∈ Icc (-1 : ℝ) 1 →
      0 < gap q.2.1 q.2.2 p + m → 0 < gap q.2.1 q.2.2 p + b →
      ∀ u ∈ Ioo (0 : ℝ) 1, gap (q.2.1 + x 1) (q.2.2 + x 2) u =
        multiGap k q.2.1 (gap q.2.1 q.2.2 p) b x →
      logAt q p (multiStep k q.2.1 m (x 0) (x 1) (x 2)) -
        logAt q p (multiStep k q.2.1 b (x 0) (x 1) (x 2)) -
        pivotFactor k q.2.1 m b * multiRef k q.2.1 q.2.2 x u +
        C * charge q.2.1 q.2.2 p m b ≤ 0 := by
  have ht₀ : 0 < q.2.1 := by linarith [ht.1]
  obtain ⟨c,hc,e,he,hcurv⟩ := curvature_near ht
  obtain ⟨d,hd,hd',hprob⟩ := multi_prob k ht hr he
  refine ⟨c / 64, by positivity, d, hd.1, ?_⟩
  intro p hp m b x hm hb hx hs hgm hgb u hu hu'
  have hm' := hm.trans hd'
  have hb' := hb.trans hd'
  have hm₀ : 0 < 1 + m := by linarith [(abs_le.mp hm').1]
  have hb₀ : 0 < 1 + b := by linarith [(abs_le.mp hb').1]
  let a := q.2.1 + x 1
  let r := q.2.2 + x 2
  have ha' : |a - q.2.1| ≤ e := by
    simpa [a] using (PiLp.norm_apply_le x 1).trans (hx.trans hd.2)
  obtain ⟨ha,hcv⟩ := hcurv a ha'
  have ha₀ : 0 < a := by linarith [ha.1]
  obtain ⟨v,hv,hv₁,_⟩ := hprob p hp x hx ha hs m hm hgm
  obtain ⟨w,hw,hw₁,hw₂⟩ := hprob p hp x hx ha hs b hb hgb
  have heq : u = w := (gap_strictMonoOn ha₀ r).injOn hu
    ⟨hw.1,hw.2.trans he.2⟩ (hu'.trans hw₁.symm)
  subst w
  have hpen := tangent_bound ha₀ hs hc he.2 (hcv _ hs) hw hv
  dsimp only at hpen
  have hU := (rpow_pos_of_pos hu.1 a).trans_le (power_le_gap ha₀ hs ⟨hu.1.le,hu.2⟩)
  have hv₂ : v ∈ Ioo (0 : ℝ) 1 := ⟨hv.1,hv.2.trans he.2⟩
  rw [multi_log k hq ht₀ hm₀ ha₀ hv₂ hv₁, multi_log k hq ht₀ hb₀ ha₀ hu hu', charge]
  cases k
  · simp only [pivotFactor, multiRef, multiGap, Bool.false_eq_true, ↓reduceIte] at hu' hv₁ ⊢
    have hc' := mul_le_mul_of_nonneg_left
      (loc_charge (mul_pos ht₀ (exp_pos (x 0))) ha₀ hu' hv₁ hU) hc.le
    have htan : FKMLFractionalDensity.score a r u * (gap a r v - gap a r u) =
        -(m - b) / q.2.1 * (locationScore a r u / exp (x 0)) := by
      rw [shift_eq, hv₁, hu']
      unfold a at ha₀ ⊢
      field_simp
      ring
    rw [htan] at hpen
    unfold a r at *
    linarith only [hc', hpen]
  simp only [pivotFactor, multiRef, multiGap, ↓reduceIte] at hu' hv₁ ⊢
  have hub := ((eq_div_iff hb₀.ne').mp hu').symm
  have hvm := ((eq_div_iff hm₀.ne').mp hv₁).symm
  rw [mul_comm] at hub hvm
  have hV := (rpow_pos_of_pos hv₂.1 a).trans_le (power_le_gap ha₀ hs ⟨hv₂.1.le,hv₂.2⟩)
  have hc' := mul_le_mul_of_nonneg_left (stretch_charge hub hvm hm' hb' hU hw₂ hV) hc.le
  have htang : FKMLFractionalDensity.score a r u * (gap a r v - gap a r u) =
      (m - b) / (1 + m) * (scaleScore a r u + 1) := by
    have h := scale_gap ha₀ r u
    change scaleScore a r u + locationScore a r u / a = _ at h
    rw [gap_diff hm₀ hub hvm, shift_eq]
    rw [shift_eq] at h
    linear_combination (-(m - b) / (1 + m)) * h
  rw [htang] at hpen
  unfold a r at *
  linarith only [hc', hpen, stretch_log_lower hm₀ hb₀]

end Asymptotics.FKMLMixed
