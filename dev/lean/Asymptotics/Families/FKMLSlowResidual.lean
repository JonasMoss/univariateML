module

public import Asymptotics.Families.FKMLSlowBasic
import all Asymptotics.Families.FKMLRegularRemainder
import all Asymptotics.Families.FKMLRegularBartlett
import all Asymptotics.Families.FKMLRegularLikelihood
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Likelihood and flux bounds when only the slow FKML shape varies

## Deviations
Issue #114. The fast endpoint is on the left. The inverse estimate uses
only the cost of the right tail, since the left quantile term is fixed.
The two bounds below use the same observation-dependent radius.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLRegular

variable {q : Chart} {p s : ℝ}

private theorem slow_inverse_error {a b u E : ℝ} {h : ScoreSpace}
    (hl₀ : h 1 = 0) (hx : h 2 = 0)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (ha : |a - 1| ≤ 2) (hb : |b - 1| ≤ 2)
    (ht : trial a b (h 0) (h 1) (h 2) (h 3) u = quantile a b p)
    (hl : |log u - log p| ≤ E) (hr : |log (1 - u) - log (1 - p)| ≤ E)
    (hL : ‖h‖ * (1 + |log p|) ≤ E) (hR : ‖h‖ * (1 + |log (1 - p)|) ≤ E)
    (he : E ≤ 1 / 100)
    (hc : ‖h‖ * cost b (1 - p) ≤ E * min p (1 - p) * slopeQ a b p) :
    |u - p - speed a b p h * displacement a b p| ≤ 17 * E ^ 2 * min p (1 - p) := by
  have hp' : 1 - p ∈ Ioo (0 : ℝ) 1 := ⟨sub_pos.mpr hp.2, sub_lt_self _ hp.1⟩
  have hu' := sub_pos.mpr hu.2
  have hn := (abs_nonneg _).trans hl
  have hD := slopeQ_pos a b hp
  have hi : E ≤ 1 := by linarith
  have hh (i : Fin 4) : |h i| ≤ ‖h‖ := PiLp.norm_apply_le h i
  have h₁ : |exp (h 1) * tail (a + h 2) p - tail a p -
      h 1 * tail a p + h 2 * velocity a p| ≤ 0 := by simp [hl₀, hx]
  have h₂ := fixed_tail_error hp' b (hh 1) (hh 3) hR hi
  have h₃ := moving_tail hp.1 hu.1 ha (hh 1) (hh 2) hL he hl
  have h₄ := moving_tail hp'.1 hu' hb (hh 1) (hh 3) hR he hr
  have hm : |u - p| ≤ 2 * E * min p (1 - p) := by
    have ht' := (rel_exp hp'.1 hu' hr hi).1
    rw [show 1 - u - (1 - p) = -(u - p) by ring, abs_neg] at ht'
    rcases le_total p (1 - p) with H|H
    · rw [min_eq_left H]; exact (rel_exp hp.1 hu.1 hl hi).1
    rw [min_eq_right H]; exact ht'
  rw [show 1 - u - (1 - p) = -(u - p) by ring, abs_neg] at h₄
  have hc' := mul_le_mul_of_nonneg_left hc hn
  have hm' := mul_le_mul_of_nonneg_left hm (show 0 ≤ 8 * E * slopeQ a b p by positivity)
  have hw : |(u - p) * slopeQ a b p + speed a b p h| ≤
      17 * E ^ 2 * min p (1 - p) * slopeQ a b p := by
    unfold trial quantile at ht
    unfold speed quantile
    unfold slopeQ at hc' hm' ⊢
    rw [abs_le] at h₁ h₂ h₃ h₄ ⊢
    constructor <;> linarith only [ht, h₁, h₂, h₃, h₄, hc', hm']
  rw [displacement, mul_neg, sub_neg_eq_add, ← div_eq_mul_inv]
  change |u - p + speed a b p h / slopeQ a b p| ≤ _
  rwa [add_div' _ _ _ hD.ne', abs_div, abs_of_pos hD, div_le_iff₀ hD]

variable (hs : 0 < q.1.2) (ha : q.2.1 ∈ Ioc (1 / 2 : ℝ) 1)
    (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hp : p ∈ Ioo (0 : ℝ) 1) (hpos : 0 < s) (hr : SlowReady q p s)
include hs ha hb hp hpos hr

private theorem slow_step (h : ScoreSpace) (hm : h 0 = 0) (hl : h 1 = 0) (hx : h 2 = 0)
    (he : ‖h‖ / s ≤ 1 / 100) :
    ∃ u ∈ Ioo (0 : ℝ) 1, physical (move q h) u = physical q p ∧
      |log u - log p| ≤ ‖h‖ / s ∧ |log (1 - u) - log (1 - p)| ≤ ‖h‖ / s ∧
      |u - p - speed q.2.1 q.2.2 p h * displacement q.2.1 q.2.2 p| ≤
        17 * (‖h‖ / s) ^ 2 * min p (1 - p) := by
  obtain ⟨u, hu, heq, huL, huR⟩ :=
    hr.2.2.2 h hm hl hx ((div_le_one hpos).mp (by linarith))
  refine ⟨u, hu, heq, huL, huR, ?_⟩
  have aux (z : ℝ) (hz : s * z ≤ 1) : ‖h‖ * z ≤ ‖h‖ / s := by
    rw [le_div_iff₀ hpos]
    linarith only [mul_le_mul_of_nonneg_left hz (norm_nonneg h)]
  have ht : trial q.2.1 q.2.2 (h 0) (h 1) (h 2) (h 3) u = quantile q.2.1 q.2.2 p := by
    apply mul_left_cancel₀ hs.ne'
    simp only [physical, move] at heq
    unfold trial quantile
    linarith only [heq]
  refine slow_inverse_error hl hx hp hu ?_ ?_ ht huL huR (aux _ hr.1) (aux _ hr.2.1) he ?_
  · rw [abs_le]; constructor <;> linarith [ha.1, ha.2]
  · rw [abs_le]; constructor <;> linarith [hb.1, hb.2]
  rw [div_mul_eq_mul_div, div_mul_eq_mul_div, le_div_iff₀ hpos]
  linarith only [mul_le_mul_of_nonneg_left hr.2.2.1 (norm_nonneg h)]

/-- The first-order log likelihood remainder for a slow shape step. -/
theorem slow_residual (h : ScoreSpace) (hm : h 0 = 0) (hl : h 1 = 0) (hx : h 2 = 0)
    (he : ‖h‖ / s ≤ 1 / 100) :
    |residual q h p| ≤ 181 * (‖h‖ / s) ^ 2 := by
  obtain ⟨u, hu, heq, huL, huR, hinv⟩ := slow_step hs ha hb hp hpos hr h hm hl hx he
  have aux (z : ℝ) (hz : s * z ≤ 1) : ‖h‖ * z ≤ ‖h‖ / s := by
    rw [le_div_iff₀ hpos]
    linarith only [mul_le_mul_of_nonneg_left hz (norm_nonneg h)]
  have ha' : |q.2.1 - 1| ≤ 2 := by rw [abs_le]; constructor <;> linarith [ha.1, ha.2]
  have hb' : |q.2.2 - 1| ≤ 2 := by rw [abs_le]; constructor <;> linarith [hb.1, hb.2]
  let E := ‖h‖ / s
  let d := speed q.2.1 q.2.2 p h * displacement q.2.1 q.2.2 p
  have hleft := slope_error (d := d) hp.1 hu.1 ha' (PiLp.norm_apply_le h 2)
    (aux _ hr.1) he huL
    (hinv.trans (mul_le_mul_of_nonneg_left (min_le_left _ _) (by positivity)))
  have hd : |1 - u - (1 - p) - -d| ≤ 17 * E ^ 2 * (1 - p) := by
    rw [show 1 - u - (1 - p) - -d = -(u - p - d) by ring, abs_neg]
    exact hinv.trans (mul_le_mul_of_nonneg_left (min_le_right _ _) (by positivity))
  have hright := slope_error (sub_pos.mpr hp.2) (sub_pos.mpr hu.2) hb'
    (PiLp.norm_apply_le h 3) (aux _ hr.2.1) he huR hd
  let D := slopeQ q.2.1 q.2.2 p
  let T := slopeQ (q.2.1 + h 2) (q.2.2 + h 3) u
  let V := slopeSpeed q.2.1 q.2.2 p h d
  have hD : 0 < D := slopeQ_pos _ _ hp
  have hT : 0 < T := slopeQ_pos _ _ hu
  obtain ⟨hl₁, hl₂⟩ := hleft
  obtain ⟨hr₁, hr₂⟩ := hright
  rw [abs_le] at hl₁ hl₂ hr₁ hr₂
  have htd : |T - D| ≤ 8 * E * D := by
    unfold T D slopeQ
    rw [abs_le]
    constructor <;> linarith only [hl₁, hr₁]
  have hv : |(T - D) / D - V / D| ≤ 53 * E ^ 2 := by
    rw [← sub_div, abs_div, abs_of_pos hD, div_le_iff₀ hD, abs_le]
    unfold V slopeSpeed T D slopeQ
    unfold linearSlope at hl₂ hr₂
    constructor <;> linarith only [hl₂, hr₂]
  have H := log_ratio hD hT he htd
  have hz := log_at_formula (h := 0) (p := p) hs hp (by simp)
  simp only [PiLp.zero_apply, add_zero] at hz
  rw [residual, log_at_formula hs hu heq, hz, ← score_formula]
  change |-(log q.1.2 + h 1) - log T - (-log q.1.2 - log D) - (-h 1 - V / D)| ≤ _
  rw [abs_le] at H hv ⊢
  constructor <;> linarith only [H, hv]

/-- The flux in the slow direction, controlled by the same inverse estimate. -/
theorem slow_flux_bound (v : ScoreSpace) (hm : v 0 = 0) (hl : v 1 = 0) (hx : v 2 = 0) :
    |flux q v p| ≤ 2 * (17 * (‖v‖ / s) ^ 2 * min p (1 - p)) := by
  have hA := (transport_local hs hp).1
  have hc : Tendsto (fun t : ℝ ↦ (t • v, p)) (𝓝 0) (𝓝 ((0 : ScoreSpace), p)) := by
    simpa using (show Continuous (fun t : ℝ ↦ (t • v, p)) by fun_prop).tendsto 0
  refine curvature_bound (f := fun t : ℝ ↦ transport q (t • v, p)) ?_
    (line_deriv (analytic_direction hA (v, 0)) v) ?_
  · filter_upwards [hc.eventually ((isOpen_analyticAt ℝ (transport q)).mem_nhds hA)] with t ht
    have hd : HasDerivAt (fun r : ℝ ↦ r • v) v t :=
      ((hasDerivAt_id' t).smul_const v).congr_deriv (by simp)
    exact ht.differentiableAt.hasFDerivAt.comp_hasDerivAt t (hd.prodMk (hasDerivAt_const t p))
  have hlim : Tendsto (fun t : ℝ ↦ ‖t • v‖ / s) (𝓝 0) (𝓝 0) := by
    simpa using (show Continuous (fun t : ℝ ↦ ‖t • v‖ / s) by fun_prop).tendsto 0
  filter_upwards [hlim.eventually_lt_const (by norm_num : (0 : ℝ) < 1 / 100)] with t ht
  let h := t • v
  have he : ‖h‖ / s ≤ 1 / 100 := ht.le
  obtain ⟨u, hu, heq, _, _, H⟩ := slow_step hs ha hb hp hpos hr h
    (by simp [h, hm]) (by simp [h, hl]) (by simp [h, hx]) he
  have hspeed : speed q.2.1 q.2.2 p h = t * speed q.2.1 q.2.2 p v := by
    simp [speed, h]
    ring
  rw [zero_smul, transport_eq (z := (t • v, p)) hs hu heq, (transport_local hs hp).2.1,
    transport_speed hs hp]
  rw [hspeed, mul_assoc] at H
  refine H.trans_eq ?_
  rw [show h = t • v from rfl, norm_smul, Real.norm_eq_abs, div_pow, mul_pow, sq_abs]
  ring

end Asymptotics.FKMLRegular
