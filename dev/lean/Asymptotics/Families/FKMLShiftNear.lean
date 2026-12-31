module

public import Asymptotics.Families.FKMLSlowResidual
import all Asymptotics.Families.FKMLSlowInverse
import all Asymptotics.Families.FKMLRegularInverse
import all Asymptotics.Families.FKMLRegularRemainder
import all Asymptotics.Families.FKMLRegularLikelihood
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Slow-shape expansion up to the fast FKML endpoint

## Deviations
Issue #114. Only the right shape varies in these coordinates. The left
shape, location and scale are held fixed. The size of the allowed
increment is independent of the distance to the left endpoint.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLRegular

variable {q : Chart} {p : ℝ} {h : ScoreSpace}

/-- The opposite tail cost is negligible even without a shrinking step. -/
private theorem shift_cost (b : ℝ) {a : ℝ} (ha : a < 1) :
    Tendsto (fun p : ℝ ↦ p ^ (-a) * cost b (1 - p)) (𝓝[>] 0) (𝓝 0) := by
  have hc := slow_cost b (show (a + 1) / 2 ≤ 1 by linarith)
    (show 0 < (1 - a) / 2 by linarith)
  rwa [show (1 - a) / 2 - (a + 1) / 2 = -a by ring] at hc

private theorem shift_inverse (ha : q.2.1 < 1) :
    ∀ᶠ p : ℝ in 𝓝[>] 0, p ∈ Ioo (0 : ℝ) 1 ∧
      1 + |log (1 - p)| ≤ 2 ∧
      cost q.2.2 (1 - p) ≤ min p (1 - p) * slopeQ q.2.1 q.2.2 p ∧
      ∀ h : ScoreSpace, h 0 = 0 → h 1 = 0 → h 2 = 0 → ‖h‖ ≤ 1 / 2 →
        inverseAt q h p (2 * ‖h‖) := by
  have hC : ContinuousAt (fun t : ℝ ↦ 1 + |log (1 - t)|) 0 := by
    fun_prop (disch := norm_num)
  have ht := hC.tendsto.mono_left (nhdsWithin_le_nhds (s := Ioi 0))
  have hL := slopeFloor_pos q.2.1
  filter_upwards [self_mem_nhdsWithin, eventually_nhdsWithin_of_eventually_nhds
    (gt_mem_nhds (by norm_num : (0 : ℝ) < 1 / 2)),
    ht.eventually_lt_const (show 1 + |log (1 - (0 : ℝ))| < 2 by norm_num),
    (shift_cost q.2.2 ha).eventually_lt_const (lt_min zero_lt_one hL)]
    with p (hp : 0 < p) hp' hlog hd
  have hp₁ : 0 < 1 - p := by linarith
  rw [lt_min_iff, rpow_neg hp.le, inv_mul_lt_iff₀ (by positivity),
    inv_mul_lt_iff₀ (by positivity)] at hd
  refine ⟨⟨hp, by linarith⟩, hlog.le, ?_, ?_⟩
  · rw [min_eq_left (by linarith : p ≤ 1 - p), slopeQ, mul_add, rpow_sub_one hp.ne',
      mul_div_cancel₀ _ hp.ne']
    exact (hd.1.le.trans_eq (mul_one _)).trans (le_add_of_nonneg_right (by positivity))
  intro h hm hl hx hr
  have h2 : 2 * p < 1 := by linarith
  have h₂ : ‖h‖ * (1 + |log (1 - p)|) ≤ 1 := by
    linarith only [hr, mul_le_mul_of_nonneg_left hlog.le (norm_nonneg h)]
  have hD : |trial q.2.1 q.2.2 0 0 0 (h 3) p - quantile q.2.1 q.2.2 p| ≤
      ‖h‖ * cost q.2.2 (1 - p) := by
    have hi := scaled_tail (p := 1 - p) ⟨hp₁, sub_lt_self _ hp⟩ q.2.2
      (l := 0) (by rw [abs_zero]; exact norm_nonneg h) (PiLp.norm_apply_le h 3) h₂
    simpa [trial, quantile] using hi
  let L := slopeFloor q.2.1 * p ^ (q.2.1 - 1)
  have hpos : 0 < L := by unfold L; positivity
  have ht' : ‖h‖ * cost q.2.2 (1 - p) ≤ L * (‖h‖ * p) := by
    refine (mul_le_mul_of_nonneg_left hd.2.le (norm_nonneg h)).trans_eq ?_
    unfold L
    rw [rpow_sub_one hp.ne']
    field_simp
  have hzero : |(0 : ℝ)| ≤ 0 := abs_zero.le
  obtain ⟨u, hu, hu', hub⟩ := bracket hp hpos hD
    (ht'.trans (mul_le_mul_of_nonneg_left (by nlinarith) hpos.le))
    (fun _ h ↦ (trial_deriv _ _ _ _ _ _
      ⟨(half_pos hp).trans_le h.1, h.2.trans_lt h2⟩).continuousAt.continuousWithinAt)
    (fun _ _ ↦ trial_gap hp h2 (by simpa using ha.le) hzero hzero (by simp) q.2.2 0 (h 3))
  have hue : u ∈ Ioo (0 : ℝ) 1 := ⟨(half_pos hp).trans_le hu.1, hu.2.trans_lt h2⟩
  have hum := le_of_mul_le_mul_left (hub.trans ht') hpos
  have hv : |1 - u - (1 - p)| ≤ ‖h‖ * (1 - p) := by
    rw [show 1 - u - (1 - p) = -(u - p) by ring, abs_neg]
    exact hum.trans (mul_le_mul_of_nonneg_left (by linarith) (norm_nonneg h))
  refine ⟨u, hue, ?_, log_relative hp hue.1 (norm_nonneg h) hr hum,
    log_relative hp₁ (sub_pos.mpr hue.2) (norm_nonneg h) hr hv⟩
  unfold trial quantile at hu'
  simp only [physical, move, hm, hl, hx]
  linear_combination q.1.2 * hu'

private theorem shift_inverse_error {a b u E : ℝ} {h : ScoreSpace}
    (hl₀ : h 1 = 0) (hx : h 2 = 0)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hu : u ∈ Ioo (0 : ℝ) 1)
    (ha : |a - 1| ≤ 2) (hb : |b - 1| ≤ 2)
    (ht : trial a b (h 0) (h 1) (h 2) (h 3) u = quantile a b p)
    (hl : |log u - log p| ≤ E) (hr : |log (1 - u) - log (1 - p)| ≤ E)
    (hR : ‖h‖ * (1 + |log (1 - p)|) ≤ E)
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
  have h₃ := moving_tail hp.1 hu.1 ha
    (show |h 1| ≤ 0 by simp [hl₀]) (show |h 2| ≤ 0 by simp [hx]) (by simpa using hn) he hl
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


private theorem shift_error {E : ℝ} (hs : 0 < q.1.2) (hp : p ∈ Ioo (0 : ℝ) 1)
    (ha' : |q.2.1 - 1| ≤ 2) (hb' : |q.2.2 - 1| ≤ 2)
    (hl : h 1 = 0) (hx : h 2 = 0)
    (hR : ‖h‖ * (1 + |log (1 - p)|) ≤ E) (he : E ≤ 1 / 100)
    (hc : ‖h‖ * cost q.2.2 (1 - p) ≤ E * min p (1 - p) * slopeQ q.2.1 q.2.2 p)
    (hi : inverseAt q h p E) :
    |residual q h p| ≤ 181 * E ^ 2 ∧ 0 < density (physical q p) (move q h) := by
  obtain ⟨u, hu, heq, huL, huR⟩ := hi
  constructor
  case right =>
    have hσ : 0 < (move q h).1.2 := mul_pos hs (exp_pos _)
    rw [← heq, density_formula hσ hu, FKMLGlobal.weight]
    exact inv_pos.mpr (mul_pos hσ (slopeQ_pos _ _ hu))
  have ht : trial q.2.1 q.2.2 (h 0) (h 1) (h 2) (h 3) u = quantile q.2.1 q.2.2 p := by
    apply mul_left_cancel₀ hs.ne'
    simp only [physical, move] at heq
    unfold trial quantile
    linarith only [heq]
  have hinv := shift_inverse_error hl hx hp hu ha' hb' ht huL huR hR he hc
  let d := speed q.2.1 q.2.2 p h * displacement q.2.1 q.2.2 p
  have hleft := slope_error (d := d) hp.1 hu.1 ha' (show |h 2| ≤ 0 by simp [hx])
    (by simpa using (abs_nonneg _).trans huL) he huL
    (hinv.trans (mul_le_mul_of_nonneg_left (min_le_left _ _) (by positivity)))
  have hd : |1 - u - (1 - p) - -d| ≤ 17 * E ^ 2 * (1 - p) := by
    rw [show 1 - u - (1 - p) - -d = -(u - p - d) by ring, abs_neg]
    exact hinv.trans (mul_le_mul_of_nonneg_left (min_le_right _ _) (by positivity))
  have hright := slope_error (sub_pos.mpr hp.2) (sub_pos.mpr hu.2) hb'
    (PiLp.norm_apply_le h 3) hR he huR hd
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

/-- A uniform slow-shape Taylor bound and support guarantee for all
observations sufficiently close to the fast endpoint. -/
theorem shift_near (hs : 0 < q.1.2) (ha : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ C > (0 : ℝ), ∀ᶠ p : ℝ in 𝓝[>] 0, ∀ x : ℝ, |x| ≤ C⁻¹ →
      |residual q (x • slowAxis) p| ≤ C * x ^ 2 ∧
      0 < density (physical q p) (move q (x • slowAxis)) := by
  refine ⟨724, by norm_num, ?_⟩
  filter_upwards [shift_inverse (q := q) ha.2] with p h x hx
  obtain ⟨hp, hl, hc, hi⟩ := h
  let v := x • slowAxis
  have hn : ‖v‖ = |x| := by rw [show v = x • slowAxis from rfl, norm_smul, norm_slowAxis,
    mul_one, Real.norm_eq_abs]
  have h₁ : v 1 = 0 := by simp [v, slowAxis]
  have h₂ : v 2 = 0 := by simp [v, slowAxis]
  have hv := hi v (by simp [v, slowAxis]) h₁ h₂ (by linarith)
  have hR : ‖v‖ * (1 + |log (1 - p)|) ≤ 2 * ‖v‖ := by
    rw [mul_comm 2]
    exact mul_le_mul_of_nonneg_left hl (norm_nonneg v)
  have hcost : ‖v‖ * cost q.2.2 (1 - p) ≤ 2 * ‖v‖ * min p (1 - p) * slopeQ q.2.1 q.2.2 p := by
    have hp0 : 0 < min p (1 - p) := lt_min hp.1 (sub_pos.mpr hp.2)
    have hQ := slopeQ_pos q.2.1 q.2.2 hp
    linarith only [mul_le_mul_of_nonneg_left hc (norm_nonneg v),
      mul_nonneg (norm_nonneg v) (mul_pos hp0 hQ).le]
  have ha' : |q.2.1 - 1| ≤ 2 := by rw [abs_le]; constructor <;> linarith [ha.1, ha.2]
  have hb' : |q.2.2 - 1| ≤ 2 := by rw [abs_le]; constructor <;> linarith [hb.1, hb.2]
  obtain ⟨herr, hpos⟩ := shift_error hs hp ha' hb' h₁ h₂ hR (by linarith) hcost hv
  refine ⟨herr.trans_eq ?_, hpos⟩
  rw [hn, mul_pow, sq_abs]
  ring

end Asymptotics.FKMLRegular
