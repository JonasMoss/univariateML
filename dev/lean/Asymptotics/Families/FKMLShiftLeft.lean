module

public import Asymptotics.Families.FKMLShiftBasic
public import Asymptotics.Families.FKMLShiftNear
public import Asymptotics.Families.FKMLShiftSlope
public import Asymptotics.Families.FKMLShiftPenalty
import all Asymptotics.Families.FKMLRegularLikelihood
import all Asymptotics.Families.FKMLWindows
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Comparing nearby FKML fits at the fast end

## Deviations
Issue #114. Location and the opposite shape can change. Both shifted
observations must lie strictly above the fractional left endpoint.
The upper estimate retains a quadratic penalty for moving that endpoint.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed

variable {q : Chart} {t r p u v m b x : ℝ}

private theorem translated (q : Chart) (hs : 0 < q.1.2) (z y : ℝ) :
    density (z + y) ((q.1.1 + y, q.1.2), q.2) = density z q := by
  let q' : Chart := ((q.1.1 + y, q.1.2), q.2)
  have he (u : ℝ) : physical q' u = z + y ↔ physical q u = z := by
    simp [physical, q', add_right_comm q.1.1 y]
  by_cases h : ∃ u ∈ Ioo (0 : ℝ) 1, physical q u = z
  · obtain ⟨u, hu, hz⟩ := h
    rw [← (he u).mpr hz, density_formula (q := q') hs hu, ← hz, density_formula hs hu]
    rfl
  have h' : ¬ ∃ u ∈ Ioo (0 : ℝ) 1, physical q' u = z + y := by simpa only [he] using h
  rw [density, dite_eq_right h', density, dite_eq_right h]
  simp only [contact, add_right_comm q.1.1 y, add_sub_right_comm q.1.1 y, add_left_inj]
  congr 1

private theorem log_shift (hs : 0 < q.1.2) (ht : 0 < q.2.1)
    (he : gap q.2.1 q.2.2 v = gap q.2.1 q.2.2 p - q.2.1 * m) (x : ℝ) :
    logAt q p (stepLS m x) = logAt q v (x • slowAxis) := by
  have hx : physical q p = physical q v + q.1.2 * m := by
    rw [gap_physical ht, gap_physical ht, he, unit]
    field_simp
    ring
  rw [logAt, logAt, hx, stepLS_move]
  simpa [move, slowAxis] using
    congrArg log (translated (move q (x • slowAxis)) (mul_pos hs (exp_pos _))
      (physical q v) (q.1.2 * m))

private theorem small_displacement (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (x : ℝ) :
    |t * x| ≤ |x| := by
  have ht0 : 0 < t := by linarith [ht.1]
  rw [abs_mul, abs_of_pos ht0]
  exact mul_le_of_le_one_left (abs_nonneg _) ht.2.le

private theorem left_radius (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ico (-1 : ℝ) (1 / 2))
    {e : ℝ} (he : e ∈ Ioo (0 : ℝ) 1) :
    ∃ d ∈ Ioc (0 : ℝ) e, ∀ p ∈ Ioo (0 : ℝ) d, ∀ m : ℝ, |m| ≤ d →
      gap t r p - t * m < gap t r e := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  have hg := (rpow_pos_of_pos he.1 t).trans_le (power_le_gap ht0 hr' ⟨he.1.le, he.2⟩)
  have hl : Tendsto (fun p : ℝ ↦ p ^ t + t * (2 * p)) (𝓝 0) (𝓝 0) := by
    have h : Continuous (fun p : ℝ ↦ p ^ t + t * (2 * p)) :=
      (continuous_rpow_const ht0.le).add (continuous_const.mul (continuous_const.mul continuous_id))
    simpa [zero_rpow ht0.ne'] using h.tendsto 0
  obtain ⟨δ, hδ, h⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp
    (eventually_nhdsWithin_of_eventually_nhds (hl.eventually_lt_const (half_pos hg)))
  refine ⟨min e (min δ (min (1 / 2) (gap t r e / 2))),
    ⟨lt_min he.1 (lt_min hδ (lt_min (by norm_num) (half_pos hg))), min_le_left _ _⟩, ?_⟩
  intro p hp m hm
  have hp' := (lt_min_iff.mp hp.2).2
  have hpδ := (lt_min_iff.mp hp').1
  have hp2 := (lt_min_iff.mp (lt_min_iff.mp hp').2).1
  have hgap := (gap_le_power_add ht0 hr' ⟨hp.1.le, hp2.le⟩).trans_lt
    (h (show p ∈ Ioo 0 δ from ⟨hp.1, hpδ⟩))
  simp only [le_min_iff] at hm
  linarith only [hgap, (abs_le.mp ((small_displacement ht m).trans hm.2.2.2)).1]

private theorem shifted_exists (ht : 0 < t) (r : ℝ) {e y : ℝ} (he : e ∈ Ioo (0 : ℝ) 1)
    (hy : 0 < y) (hy' : y < gap t r e) :
    ∃ v ∈ Ioo (0 : ℝ) e, gap t r v = y := by
  have hg : gap t r 0 = 0 := by
    simp [gap, FKMLWindows.opposite, zero_rpow ht.ne']
  have hc : ContinuousOn (gap t r) (Icc (0 : ℝ) e) := by
    intro p hp
    apply ContinuousAt.continuousWithinAt
    have hp1 : 1 - p ≠ 0 := (sub_pos.mpr (hp.2.trans_lt he.2)).ne'
    have ht' := ht.le
    unfold gap FKMLWindows.opposite
    split_ifs <;> fun_prop (disch := aesop)
  obtain ⟨v, hv, hv'⟩ := intermediate_value_Icc he.1.le hc
    (show y ∈ Icc (gap t r 0) (gap t r e) from ⟨hg.trans_le hy.le, hy'.le⟩)
  exact ⟨v, ⟨lt_of_le_of_ne hv.1 (by rintro rfl; linarith),
    lt_of_le_of_ne hv.2 (by rintro rfl; linarith)⟩, hv'⟩

private theorem shape_difference (hs : 0 < q.1.2) (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    {C L : ℝ} (hC : 0 < C) (hL : 0 < L)
    (hv : gap q.2.1 q.2.2 v = gap q.2.1 q.2.2 p - q.2.1 * m)
    (hslope : |rightScore q.2.1 q.2.2 v - rightScore q.2.1 q.2.2 p| ≤
      L * |gap q.2.1 q.2.2 v - gap q.2.1 q.2.2 p|)
    (hres : |FKMLRegular.residual q (x • slowAxis) v| ≤ C * x ^ 2) :
    |logAt q p (stepLS m x) - logAt q v 0 - x * rightScore q.2.1 q.2.2 p| ≤
      (C + L) * (m ^ 2 + x ^ 2) := by
  rw [log_shift hs (by linarith [ht.1]) hv]
  rw [FKMLRegular.residual, real_inner_smul_right, slow_inner] at hres
  rw [hv, sub_right_comm, sub_self, zero_sub, abs_neg] at hslope
  have hSL := hslope.trans (mul_le_mul_of_nonneg_left (small_displacement ht m) hL.le)
  have hx : |x * (rightScore q.2.1 q.2.2 v - rightScore q.2.1 q.2.2 p)| ≤
      L * (m ^ 2 + x ^ 2) := by
    rw [abs_mul]
    apply (mul_le_mul_of_nonneg_left hSL (abs_nonneg _)).trans
    rw [mul_left_comm]
    apply mul_le_mul_of_nonneg_left _ hL.le
    have h := sq_nonneg (|x| - |m|)
    rw [sub_sq, sq_abs, sq_abs] at h
    linarith [sq_nonneg m, sq_nonneg x]
  rw [abs_le] at hres hx ⊢
  constructor <;> linarith only [hres, hx, mul_nonneg hC.le (sq_nonneg m)]

private theorem penalty_charge (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hu : gap t r u = gap t r p - t * b) (hv : gap t r v = gap t r p - t * m)
    (hgu : 0 < gap t r u) :
    t ^ 2 * charge t r p m b ≤
      ((gap t r v - gap t r u) / max (gap t r v) (gap t r u)) ^ 2 := by
  have hpos := hgu.trans_le (le_max_right (gap t r v) _)
  have hmax : max (gap t r v) (gap t r u) ≤ gap t r p + |m| + |b| := by
    rw [hu, hv, max_le_iff]
    constructor <;> linarith only [(abs_le.mp (small_displacement ht m)).1,
      (abs_le.mp (small_displacement ht b)).1, abs_nonneg m, abs_nonneg b]
  rw [charge, ← mul_pow, ← mul_div_assoc, div_pow, div_pow,
    show gap t r v - gap t r u = -(t * (m - b)) by rw [hv, hu]; ring, neg_sq]
  exact div_le_div_of_nonneg_left (sq_nonneg _) (sq_pos_of_pos hpos)
    (pow_le_pow_left₀ hpos.le hmax 2)

/-- The location contrast keeps its quadratic endpoint penalty when the
slow shape varies. At the reference location the reverse comparison
controls the cost of moving the slow shape. -/
theorem shift_left (hq : q ∈ domain) (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) :
    ∃ c > (0 : ℝ), ∃ K > (0 : ℝ), ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) d,
      ∀ u ∈ Ioo (0 : ℝ) 1, ∀ m b x : ℝ, |m| ≤ d → |b| ≤ d → |x| ≤ d →
      gap q.2.1 q.2.2 u = gap q.2.1 q.2.2 p - q.2.1 * b →
      0 < gap q.2.1 q.2.2 p - q.2.1 * m →
      net q p u m b x + c * charge q.2.1 q.2.2 p m b ≤ K * (m ^ 2 + b ^ 2 + x ^ 2) ∧
      -net q p u b b x ≤ K * (b ^ 2 + x ^ 2) := by
  have ht0 : 0 < q.2.1 := by linarith [ht.1]
  obtain ⟨c, hc, a, ha, hpen⟩ := shift_penalty hq ht hr
  obtain ⟨L, hL, l, hl, hslope⟩ := shift_slope ht hr
  obtain ⟨C, hC, hnear⟩ := shift_near hq.1 ht hr
  obtain ⟨k, hk, hkin⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp hnear
  let e := min (min a l) (min k (1 / 2))
  have he : e ∈ Ioo (0 : ℝ) 1 := by
    exact ⟨lt_min (lt_min ha hl) (lt_min hk (by norm_num)),
      (min_le_right _ _).trans_lt ((min_le_right _ _).trans_lt (by norm_num))⟩
  obtain ⟨δ, hδ, hsmall⟩ := left_radius ht hr he
  refine ⟨c * q.2.1 ^ 2, by positivity, C + L, by positivity,
    min δ C⁻¹, lt_min hδ.1 (inv_pos.mpr hC), ?_⟩
  intro p hp u hu m b x hm hb hx heq hpos
  have hpδ : p ∈ Ioo (0 : ℝ) δ := ⟨hp.1, (lt_min_iff.mp hp.2).1⟩
  have hpe : p < e := hpδ.2.trans_le hδ.2
  have hue : u < e := by
    apply (gap_strictMonoOn ht0 q.2.2).lt_iff_lt hu he |>.mp
    rw [heq]
    exact hsmall p hpδ b (le_min_iff.mp hb).1
  obtain ⟨v, hv, hv'⟩ := shifted_exists ht0 q.2.2 he hpos
    (hsmall p hpδ m (le_min_iff.mp hm).1)
  have hve := hv.2
  simp only [e, lt_min_iff] at hpe hue hve
  have htrial := shape_difference hq.1 ht hC hL hv'
    (hslope p ⟨hp.1, hpe.1.2⟩ v ⟨hv.1, hve.1.2⟩)
    ((hkin (show v ∈ Ioo 0 k from ⟨hv.1, hve.2.1⟩)) x (le_min_iff.mp hx).2).1
  have href := shape_difference hq.1 ht hC hL heq
    (hslope p ⟨hp.1, hpe.1.2⟩ u ⟨hu.1, hue.1.2⟩)
    ((hkin (show u ∈ Ioo 0 k from ⟨hu.1, hue.2.1⟩)) x (le_min_iff.mp hx).2).1
  have hb₀ : logAt q p (stepLS b 0) = logAt q u 0 := by
    rw [log_shift hq.1 ht0 heq, zero_smul]
  simp only [net, hb₀]
  refine ⟨?_, by simpa only [sub_self, zero_mul, sub_zero] using (neg_le_abs _).trans href⟩
  have hgu := (rpow_pos_of_pos hu.1 q.2.1).trans_le
    (power_le_gap ht0 ⟨hr.1, by linarith [hr.2]⟩ ⟨hu.1.le, hu.2⟩)
  have hcharge := mul_le_mul_of_nonneg_left (penalty_charge ht heq hv' hgu) hc.le
  have htang := hpen u ⟨hu.1, hue.1.1⟩ v ⟨hv.1, hve.1.1⟩
  dsimp only at htang
  have heA : FKMLFractionalDensity.score q.2.1 q.2.2 u *
      (gap q.2.1 q.2.2 v - gap q.2.1 q.2.2 u) =
      (m - b) * locationScore q.2.1 q.2.2 u := by
    rw [shift_eq, hv', heq]
    field_simp
    ring
  rw [heA] at htang
  linarith only [htang, hcharge, (abs_le.mp htrial).2,
    mul_nonneg (add_pos hC hL).le (sq_nonneg b)]

end Asymptotics.FKMLMixed
