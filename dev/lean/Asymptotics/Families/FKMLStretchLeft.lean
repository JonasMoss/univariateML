module

public import Asymptotics.Families.FKMLShiftLeft
public import Asymptotics.Families.FKMLStretchBasic
import all Asymptotics.Families.FKMLShiftLeft
import all Asymptotics.Families.FKMLShiftNear
import all Asymptotics.Families.FKMLRegularRemainder
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Comparing nearby scale and slow-shape fits at the fast FKML end

## Deviations
Issue #114. Location and fast shape are fixed at truth. The scale
increment is relative to the true scale. The left endpoint penalty
is compared to the displacement of the two fitted gaps.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {t r p u v m b x : ℝ}

private theorem stretch_radius (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ico (-1 : ℝ) (1 / 2)) {e : ℝ} (he : e ∈ Ioo (0 : ℝ) 1) :
    ∃ d ∈ Ioc (0 : ℝ) e, d ≤ 1 / 2 ∧ ∀ p ∈ Ioo (0 : ℝ) d,
      2 * (gap t r p + d) < min (gap t r e) (1 / 2) := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  have hg := (rpow_pos_of_pos he.1 t).trans_le (power_le_gap ht0 hr' ⟨he.1.le, he.2⟩)
  let M := min (gap t r e) (1 / 2) / 4
  have hM : 0 < M := div_pos (lt_min hg (by norm_num)) (by norm_num)
  have hl : Tendsto (fun p : ℝ ↦ p ^ t + t * (2 * p)) (𝓝 0) (𝓝 0) := by
    have h : Continuous (fun p : ℝ ↦ p ^ t + t * (2 * p)) :=
      (continuous_rpow_const ht0.le).add (continuous_const.mul (continuous_const.mul continuous_id))
    simpa [zero_rpow ht0.ne'] using h.tendsto 0
  obtain ⟨δ, hδ, h⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp
    (eventually_nhdsWithin_of_eventually_nhds (hl.eventually_lt_const hM))
  let d := min e (min δ M)
  have hd : d ≤ M := (min_le_right _ _).trans (min_le_right _ _)
  refine ⟨d, ⟨lt_min he.1 (lt_min hδ hM), min_le_left _ _⟩, ?_, ?_⟩
  · apply hd.trans
    unfold M
    linarith [min_le_right (gap t r e) (1 / 2 : ℝ)]
  intro p hp
  have hpδ := hp.2.trans_le ((min_le_right e _).trans (min_le_left δ M))
  have hpM := hp.2.trans_le hd
  have hp2 : p ≤ 1 / 2 := by
    unfold M at hpM
    linarith [min_le_right (gap t r e) (1 / 2 : ℝ)]
  have hgap := (gap_le_power_add ht0 hr' ⟨hp.1.le, hp2⟩).trans_lt
    (h (show p ∈ Ioo 0 δ from ⟨hp.1, hpδ⟩))
  unfold M at hgap hd
  linarith only [hgap, hd]

private theorem gap_diff {g U V : ℝ} (hm : 0 < 1 + m)
    (hu : g + b = (1 + b) * U) (hv : g + m = (1 + m) * V) :
    V - U = (m - b) / (1 + m) * (1 - U) := by
  rw [div_mul_eq_mul_div, eq_div_iff hm.ne']
  linarith only [hu, hv]

private theorem stretch_charge {g U V : ℝ} (hu : g + b = (1 + b) * U)
    (hv : g + m = (1 + m) * V) (hm : |m| ≤ 1 / 2) (hb : |b| ≤ 1 / 2)
    (hu0 : 0 < U) (hu1 : U ≤ 1 / 2) (hv0 : 0 < V) :
    ((m - b) / (g + |m| + |b|)) ^ 2 ≤ 64 * ((V - U) / max V U) ^ 2 := by
  have ht : 0 < 1 + m := by linarith [(abs_le.mp hm).1]
  have hM : 0 < max V U := lt_max_of_lt_left hv0
  have hupper : max V U ≤ 2 * (g + |m| + |b|) := by
    have hm' := mul_le_mul_of_nonneg_right (abs_le.mp hm).1 hv0.le
    have hb' := mul_le_mul_of_nonneg_right (abs_le.mp hb).1 hu0.le
    rw [max_le_iff]
    constructor <;> linarith only [hu, hv, hm', hb', le_abs_self m, le_abs_self b,
      abs_nonneg m, abs_nonneg b]
  have hD : 0 < g + |m| + |b| := by linarith
  have hdiff : |m - b| ≤ 4 * |V - U| := by
    rw [gap_diff ht hu hv, abs_mul, abs_div, abs_of_pos ht,
      abs_of_nonneg (show 0 ≤ 1 - U by linarith), div_mul_eq_mul_div, ← mul_div_assoc,
      le_div_iff₀ ht]
    linarith only [mul_le_mul_of_nonneg_left
      (show 1 + m ≤ 4 * (1 - U) by linarith [(abs_le.mp hm).2]) (abs_nonneg (m - b))]
  have hratio : |(m - b) / (g + |m| + |b|)| ≤ 8 * |(V - U) / max V U| := by
    rw [abs_div, abs_div, abs_of_pos hM, abs_of_pos hD, ← mul_div_assoc,
      div_le_div_iff₀ hD hM]
    linarith only [mul_le_mul_of_nonneg_right hdiff hM.le,
      mul_le_mul_of_nonneg_left hupper (abs_nonneg (V - U))]
  have h := pow_le_pow_left₀ (abs_nonneg _) hratio 2
  rw [mul_pow, sq_abs, sq_abs] at h
  norm_num at h
  exact h

private theorem stretch_log (hs : 0 < q.1.2) (ht : 0 < q.2.1)
    (hm : 0 < 1 + m) (hv : gap q.2.1 q.2.2 p + m = (1 + m) * gap q.2.1 q.2.2 v)
    {B : ℝ} (hi : inverseAt q (x • slowAxis) v B) :
    logAt q p (stepSS m x) = logAt q v (x • slowAxis) - log (1 + m) := by
  obtain ⟨u, hu, heq, _⟩ := hi
  have hv' : physical q p = q.1.1 + (1 + m) * (physical q v - q.1.1) := by
    rw [gap_physical ht, gap_physical ht, lower, unit]
    field_simp
    linear_combination q.1.2 * hv
  have hu' : physical (move q (stepSS m x)) u = physical q p := by
    rw [stepSS_move q m x hm, hv', ← heq]
    simp [physical, move, slowAxis]
    ring
  rw [log_at_formula hs hu hu', log_at_formula hs hu heq]
  simp [stepSS, scaleAxisSS, slowAxis]
  ring

private theorem stretch_tangent (ht : 0 < t) (hm : 0 < 1 + m)
    (hu : gap t r p + b = (1 + b) * gap t r u)
    (hv : gap t r p + m = (1 + m) * gap t r v) :
    FKMLFractionalDensity.score t r u * (gap t r v - gap t r u) =
      (m - b) / (1 + m) * (scaleScore t r u + 1) := by
  have h := scale_gap ht r u
  change scaleScore t r u + locationScore t r u / t = _ at h
  rw [gap_diff hm hu hv, shift_eq]
  rw [shift_eq] at h
  linear_combination (-(m - b) / (1 + m)) * h

private theorem stretch_shape {C L : ℝ} (hC : 0 < C) (hL : 0 < L)
    (hv : gap t r p + m = (1 + m) * gap t r v)
    (hv₀ : 0 < gap t r v) (hv₁ : gap t r v ≤ 1 / 2)
    (hslope : |rightScore t r v - rightScore t r p| ≤ L * |gap t r v - gap t r p|)
    {A D : ℝ} (hres : |A - D - x * rightScore t r v| ≤ C * x ^ 2) :
    |A - D - x * rightScore t r p| ≤ (C + L) * (m ^ 2 + x ^ 2) := by
  have hd : |gap t r v - gap t r p| ≤ |m| := by
    rw [show gap t r v - gap t r p = m * (1 - gap t r v) by linarith only [hv],
      abs_mul, abs_of_nonneg (by linarith : 0 ≤ 1 - gap t r v)]
    exact mul_le_of_le_one_right (abs_nonneg _) (by linarith)
  have hSL := hslope.trans (mul_le_mul_of_nonneg_left hd hL.le)
  have hx : |x * (rightScore t r v - rightScore t r p)| ≤ L * (m ^ 2 + x ^ 2) := by
    rw [abs_mul]
    apply (mul_le_mul_of_nonneg_left hSL (abs_nonneg _)).trans
    rw [mul_left_comm]
    apply mul_le_mul_of_nonneg_left _ hL.le
    have h := sq_nonneg (|x| - |m|)
    rw [sub_sq, sq_abs, sq_abs] at h
    linarith [sq_nonneg m, sq_nonneg x]
  rw [abs_le] at hres hx ⊢
  constructor <;> linarith only [hres, hx, mul_nonneg hC.le (sq_nonneg m)]

/-- When scale and slow shape vary together, the negative tangent
remainder retains a fixed fraction of the endpoint penalty. -/
theorem stretch_left (hq : q ∈ domain) (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ c > (0 : ℝ), ∃ K > (0 : ℝ), ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) d,
      ∀ u ∈ Ioo (0 : ℝ) 1, ∀ m b x : ℝ, |m| ≤ d → |b| ≤ d → |x| ≤ d →
      gap q.2.1 q.2.2 p + b = (1 + b) * gap q.2.1 q.2.2 u →
      0 < gap q.2.1 q.2.2 p + m →
      stretchNet q p u m b x + c * charge q.2.1 q.2.2 p m b ≤ K * (m ^ 2 + b ^ 2 + x ^ 2) ∧
      -stretchNet q p u b b x ≤ K * (b ^ 2 + x ^ 2) := by
  have ht0 : 0 < q.2.1 := by linarith [ht.1]
  obtain ⟨c, hc, a, ha, hpen⟩ := shift_penalty hq ht hr
  obtain ⟨L, hL, l, hl, hslope⟩ := shift_slope ht hr
  obtain ⟨C, hC, hnear⟩ := shift_near hq.1 ht hr
  obtain ⟨k, hk, hkin⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp
    (hnear.and (shift_inverse (q := q) ht.2))
  let e := min (min a l) (min k (1 / 2))
  have he : e ∈ Ioo (0 : ℝ) 1 := by
    exact ⟨lt_min (lt_min ha hl) (lt_min hk (by norm_num)),
      (min_le_right _ _).trans_lt ((min_le_right _ _).trans_lt (by norm_num))⟩
  obtain ⟨δ, hδ, hδ₂, hsmall⟩ := stretch_radius ht hr he
  refine ⟨c / 64, by positivity, C + L, by positivity,
    min δ C⁻¹, lt_min hδ.1 (inv_pos.mpr hC), ?_⟩
  intro p hp u hu m b x hm hb hx heq hpos
  have hpδ : p ∈ Ioo (0 : ℝ) δ := ⟨hp.1, (lt_min_iff.mp hp.2).1⟩
  have hpe : p < e := hpδ.2.trans_le hδ.2
  have hmid := hsmall p hpδ
  let g := gap q.2.1 q.2.2
  have hupper (y : ℝ) (hy : |y| ≤ δ) (hgy : 0 < g p + y) :
      (g p + y) / (1 + y) < min (g e) (1 / 2) := by
    have h₁ : 1 / 2 ≤ 1 + y := by linarith [(abs_le.mp hy).1]
    apply lt_of_le_of_lt _ hmid
    rw [div_le_iff₀ (by linarith : 0 < 1 + y)]
    have hy' : y ≤ δ := (le_abs_self y).trans hy
    change g p + y ≤ 2 * (g p + δ) * (1 + y)
    linarith only [hy', mul_le_mul_of_nonneg_left h₁ (show 0 ≤ g p + δ by linarith)]
  have hm' := (le_min_iff.mp hm).1
  have hb' := (le_min_iff.mp hb).1
  have hm0 : 0 < 1 + m := by linarith [(abs_le.mp hm').1]
  have hb0 : 0 < 1 + b := by linarith [(abs_le.mp hb').1]
  have hgu := (rpow_pos_of_pos hu.1 q.2.1).trans_le
    (power_le_gap ht0 ⟨hr.1, by linarith [hr.2]⟩ ⟨hu.1.le, hu.2⟩)
  have hu' := hupper b hb' (heq.symm ▸ mul_pos hb0 hgu)
  unfold g at hu'
  rw [heq, mul_div_cancel_left₀ _ hb0.ne', lt_min_iff] at hu'
  have hue := (gap_strictMonoOn ht0 q.2.2).lt_iff_lt hu he |>.mp hu'.1
  have hv₀ := div_pos hpos hm0
  have hv' := lt_min_iff.mp (hupper m hm' hpos)
  obtain ⟨v, hv, hveq⟩ := shifted_exists ht0 q.2.2 he hv₀ hv'.1
  have hve := hv.2
  have hgv := hveq.trans_lt hv'.2
  have hvpos := hv₀.trans_eq hveq.symm
  have hev := ((eq_div_iff hm0.ne').mp hveq).symm
  rw [mul_comm] at hev
  simp only [e, lt_min_iff] at hpe hue hve
  have hi (w : ℝ) (hw : w ∈ Ioo (0 : ℝ) k) (y : ℝ) (hy : |y| ≤ 1 / 2) :
      inverseAt q (y • slowAxis) w (2 * ‖y • slowAxis‖) :=
    (hkin hw).2.2.2.2 _ (by simp [slowAxis]) (by simp [slowAxis]) (by simp [slowAxis])
      (by simpa [norm_smul, norm_slowAxis] using hy)
  have hres (w : ℝ) (hw : w ∈ Ioo (0 : ℝ) k) :
      |logAt q w (x • slowAxis) - logAt q w 0 - x * rightScore q.2.1 q.2.2 w| ≤ C * x ^ 2 := by
    have hh := ((hkin hw).1 x (le_min_iff.mp hx).2).1
    rwa [FKMLRegular.residual, real_inner_smul_right, slow_inner] at hh
  have huk : u ∈ Ioo (0 : ℝ) k := ⟨hu.1, hue.2.1⟩
  have hvk : v ∈ Ioo (0 : ℝ) k := ⟨hv.1, hve.2.1⟩
  have hx' := (le_min_iff.mp hx).1.trans hδ₂
  have htrial := stretch_shape hC hL hev hvpos hgv.le
    (hslope p ⟨hp.1, hpe.1.2⟩ v ⟨hv.1, hve.1.2⟩) (hres v hvk)
  have href := stretch_shape hC hL heq hgu hu'.2.le
    (hslope p ⟨hp.1, hpe.1.2⟩ u ⟨hu.1, hue.1.2⟩) (hres u huk)
  have h₀ := stretch_log hq.1 ht0 hb0 heq (hi u huk 0 (by norm_num))
  rw [zero_smul] at h₀
  constructor
  · have hcharge := mul_le_mul_of_nonneg_left
      (stretch_charge heq hev (hm'.trans hδ₂) (hb'.trans hδ₂) hgu hu'.2.le hvpos) hc.le
    have htang := hpen u ⟨hu.1, hue.1.1⟩ v ⟨hv.1, hve.1.1⟩
    dsimp only at htang
    rw [stretch_tangent ht0 hm0 heq hev] at htang
    rw [stretchNet, stretch_log hq.1 ht0 hm0 hev (hi v hvk x hx'), h₀, charge]
    linarith only [htang, hcharge, (abs_le.mp htrial).2, stretch_log_lower hm0 hb0,
      mul_nonneg (add_pos hC hL).le (sq_nonneg b)]
  rw [stretchNet, stretch_log hq.1 ht0 hb0 heq (hi u huk x hx'), h₀, sub_self,
    zero_div, zero_mul, sub_zero, sub_sub_sub_cancel_right]
  exact (neg_le_abs _).trans href

end Asymptotics.FKMLMixed
