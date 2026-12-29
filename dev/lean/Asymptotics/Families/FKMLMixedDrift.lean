module

public import Asymptotics.Families.FKMLMixedCurvature
public import Asymptotics.Families.FKMLFractionalRemainder
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Controlling mixed FKML location drift by the inverse-gap increment

## Deviations
Issue #114. Scale and shapes are fixed. With a positive opposite shape,
the lower drift bound uses a one-sided window on the displacement.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face Asymptotics.FKMLRegular
open Asymptotics.FKMLFractionalDensity (curvature)
namespace Asymptotics.FKMLMixed

variable {t r p : ℝ}

private theorem exponent_closed (ht : t ∈ Ico (1 / 2 : ℝ) 1) :
    1 < 1/t ∧ 1/t ≤ 2 := by
  have ht0 : 0 < t := by linarith [ht.1]
  exact ⟨(one_lt_div ht0).mpr ht.2, (div_le_iff₀ ht0).mpr (by linarith [ht.1])⟩

private theorem far (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 0)
    (hp : p ∈ Ioo (0 : ℝ) 1) (hl : 1 / 2 ≤ p) :
    |curvature t r p + (1/t-1) / (gap t r p)^2| ≤ 400 := by
  have ht0 : 0 < t := by linarith [ht.1]
  have hx := hp.1
  have hy := sub_pos.mpr hp.2
  have hy' : 1-p ≤ 1 := by linarith
  have ha : p ^ (-t) ≤ 2 := by
    apply (rpow_le_rpow_of_exponent_ge hx hp.2.le (show (-1 : ℝ) ≤ -t by linarith [ht.2])).trans
    rw [rpow_neg_one, inv_le_iff_one_le_mul₀ hx]; linarith
  have hb := rpow_le_one hy.le hy' (neg_nonneg.mpr hr.2)
  have hs : |FKMLFractionalDensity.score t r p| ≤ 8 := by
    rw [shift_eq, abs_div, abs_neg, abs_of_pos ht0, div_le_iff₀ ht0, FKMLRegular.locationScore]
    refine (abs_sub _ _).trans ((add_le_add
      (FKMLRegular.contribution_bound (b := t) (show r < 1 by linarith [hr.2])
        (show 1-p ∈ Ioo (0 : ℝ) 1 from ⟨hy, by linarith⟩))
      (FKMLRegular.contribution_bound (b := r) ht.2 hp)).trans ?_)
    nlinarith [ht.1, ht.2, hr.1, hr.2]
  let D := p ^ (t-1) + (1-p) ^ (r-1)
  have hd : 1 ≤ D := by
    exact (one_le_rpow_of_pos_of_le_one_of_nonpos hx hp.2.le (sub_nonpos.mpr ht.2.le)).trans
      (le_add_of_nonneg_right (by positivity))
  have h3 : 1 ≤ D^3 := one_le_pow₀ hd
  have hu : p ^ (t-3) ≤ 8 := by
    apply (rpow_le_rpow_of_exponent_ge hx hp.2.le (show -(3 : ℝ) ≤ t-3 by linarith)).trans
    rw [rpow_neg hx.le, rpow_ofNat, inv_le_iff_one_le_mul₀ (by positivity)]
    have := pow_le_pow_left₀ (by norm_num) hl 3
    linarith
  have hv : (1-p) ^ (r-3) ≤ D^3 := by
    apply le_trans _ (pow_le_pow_left₀ (by positivity : 0 ≤ (1-p)^(r-1))
      (show (1-p)^(r-1) ≤ D from le_add_of_nonneg_left (by positivity)) 3)
    rw [← rpow_mul_natCast hy.le]
    apply rpow_le_rpow_of_exponent_ge hy hy'
    push_cast
    linarith [hr.2]
  have hn : (1-t)*(2-t)*p^(t-3) + (1-r)*(2-r)*(1-p)^(r-3) ≤ 22 * D^3 := by
    calc
      _ ≤ (1 : ℝ)*2*8 + 2*3*D^3 := by
        have := ht.2
        have := hr.2
        gcongr <;> linarith [hr.1]
      _ ≤ _ := by linarith
  have hg : 1 / 2 ≤ gap t r p := hl.trans ((self_le_rpow_of_le_one hx.le hp.2.le ht.2.le).trans
    (power_le_gap ht0 ⟨hr.1, by linarith [hr.2]⟩ ⟨hx.le,hp.2⟩))
  have he := exponent_closed ht
  have hβ : 0 < 1/t-1 := by linarith [he.1]
  have hg0 : 0 < gap t r p := by linarith
  have hc : (1/t-1) / (gap t r p)^2 ≤ 4 := by
    rw [div_le_iff₀ (by positivity)]
    nlinarith [he.2]
  unfold curvature
  apply (abs_add_le _ _).trans
  apply le_trans (add_le_add_left (abs_sub _ _) _)
  have ha' : 0 < 1-t := by linarith [ht.2]
  have hb' : 0 < 1-r := by linarith [hr.2]
  have ha'' : 0 < 2-t := by linarith
  have hb'' : 0 < 2-r := by linarith
  rw [abs_of_nonneg (by positivity), abs_of_nonneg (by positivity), abs_of_nonneg (by positivity)]
  have hs' := sq_le_sq.mpr (hs.trans (le_abs_self 8))
  refine (add_le_add (add_le_add (show 2 * _ ≤ (128 : ℝ) by nlinarith) ?_) hc).trans
    (show (128 : ℝ) + 88 + 4 ≤ 400 by norm_num)
  rw [div_le_iff₀ (by positivity)]
  apply hn.trans
  change 22 * D^3 ≤ 88 * (t^2 * D^3)
  nlinarith [mul_nonneg (show 0 ≤ t^2-1/4 by nlinarith [ht.1]) (show 0 ≤ D^3 by linarith)]

private theorem cutoff {b k : ℝ} (hb : 0 < b) (hk : 0 < k) :
    ∃ c ∈ Ioo (0 : ℝ) (1 / 2), c^b ≤ k := by
  have h : Tendsto (fun x : ℝ ↦ x^b) (𝓝[>] 0) (𝓝 0) := by
    simpa [zero_rpow hb.ne'] using
      (show Continuous (fun x : ℝ ↦ x^b) from Real.continuous_rpow_const hb.le).continuousAt
        (x := 0) |>.continuousWithinAt (s := Ioi 0) |>.tendsto
  exact ((eventually_mem_nhdsWithin.and
    (eventually_nhdsWithin_of_eventually_nhds (gt_mem_nhds (by norm_num : (0 : ℝ) < 1 / 2)))).and
    (h.eventually (ge_mem_nhds hk))).exists

private theorem envelope (ht : t ∈ Ico (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 1)
    {ε : ℝ} (hε : 0 < ε) :
    ∃ C ≥ (400 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, p ≤ 1 / 2 → |curvature t r p + (1/t-1) / (gap t r p)^2| ≤
      C + ε * ((1/t-1) / (gap t r p)^2) := by
  have he := exponent_closed ht
  have hb : 0 < 1/t-1 := sub_pos.mpr he.1
  obtain ⟨c,hc,hk⟩ := cutoff hb (show 0 < ε*(1/t-1)/7400 by positivity)
  have hc0 := hc.1
  refine ⟨400 + 7400*c^(1/t-3), le_add_of_nonneg_right (by positivity), fun p hp hl ↦ ?_⟩
  have ht0 : 0 < t := by linarith [ht.1]
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  have hg := (rpow_pos_of_pos hp.1 t).trans_le (power_le_gap ht0 hr' ⟨hp.1.le,hp.2⟩)
  apply (FKMLFractionalDensity.curvature_error_closed ht hr' ⟨hp.1,hl⟩).trans
  rcases le_total c (gap t r p) with h|h
  · exact (mul_le_mul_of_nonneg_left (rpow_le_rpow_of_nonpos hc0 h
      (show 1/t-3 ≤ 0 by linarith [he.2])) (by norm_num : (0 : ℝ) ≤ 7400)).trans
        ((le_add_of_nonneg_left (by norm_num)).trans (le_add_of_nonneg_right (by positivity)))
  apply le_add_of_nonneg_of_le (by positivity)
  change 7400 * gap t r p ^ (1/t-3) ≤ _
  rw [← mul_div_assoc, le_div_iff₀ (by positivity), mul_assoc, ← rpow_two, ← rpow_add hg,
    show 1/t-3+2 = 1/t-1 by ring]
  linarith [(rpow_le_rpow hg.le h hb.le).trans hk]

variable {q : Chart}


private theorem step (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Icc (-1 : ℝ) 1)
    {x y C ε a : ℝ} (hx : x ∈ Ioo (0 : ℝ) 1) (hy : y ∈ Ioo (0 : ℝ) 1)
    (hxy : x ≤ y) (hC : 0 ≤ C) (hε : 0 < ε)
    (h : ∀ v ∈ Icc x y, a * (curvature q.2.1 q.2.2 v + (1 / q.2.1 - 1) / (gap q.2.1 q.2.2 v) ^ 2)
      ≤ C + ε * ((1 / q.2.1 - 1) / (gap q.2.1 q.2.2 v) ^ 2)) :
    a * (regularPart q y - regularPart q x) ≤ C * |gap q.2.1 q.2.2 y - gap q.2.1 q.2.2 x| +
      ε * |basePole q.2.1 q.2.2 y - basePole q.2.1 q.2.2 x| := by
  let t := q.2.1
  let r := q.2.2
  let F := fun p ↦ C * gap t r p - ε * basePole t r p
  have hm : MonotoneOn (fun p ↦ F p - a * regularPart q p) (Icc x y) := by
    have hd (p : ℝ) (hp' : p ∈ Icc x y) :
        ∃ v ≥ (0 : ℝ), HasDerivAt (fun x ↦ F x - a * regularPart q x) v p := by
      have hp : p ∈ Ioo (0 : ℝ) 1 := ⟨hx.1.trans_le hp'.1, hp'.2.trans_lt hy.2⟩
      have ht0 : 0 < t := by dsimp [t]; linarith [ht.1]
      have hr' : r ∈ Icc (-1 : ℝ) 1 := hr
      have hg := (rpow_pos_of_pos hp.1 t).trans_le (power_le_gap ht0 hr' ⟨hp.1.le,hp.2⟩)
      have hj := gap_deriv (r := r) ht0 hp
      have hs : HasDerivAt (FKMLFractionalDensity.score t r) (curvature t r p * jac t r p) p :=
        FKMLFractionalDensity.curvature_derivative ht0 hp
      have hi := hj.inv hg.ne'
      have hb := (hi.sub_const (∫ x, x⁻¹ ∂gapLaw t r)).const_mul (1/t-1)
      refine ⟨_, ?_, by
        simp only [F, basePole, poleTerm, add_zero, regularPart]
        exact ((hj.const_mul C).sub (hb.const_mul ε)).sub
          ((hs.sub (hi.const_mul (1/t-1))).const_mul a)⟩
      have hu := h p hp'
      convert mul_nonneg (sub_nonneg.mpr hu) (jac_pos (r := r) ht0 hp).le using 1
      ring
    have hf : DifferentiableOn ℝ (fun p ↦ F p - a * regularPart q p) (Icc x y) :=
      fun p hp ↦ (hd p hp).choose_spec.2.differentiableAt.differentiableWithinAt
    apply monotoneOn_of_deriv_nonneg (convex_Icc _ _) hf.continuousOn (hf.mono interior_subset)
    intro p hp
    obtain ⟨v,hv,hv'⟩ := hd p (interior_subset hp)
    rwa [hv'.deriv]
  have he := hm (left_mem_Icc.mpr hxy) (right_mem_Icc.mpr hxy) hxy
  dsimp [F,t,r] at he
  linarith [mul_le_mul_of_nonneg_left (le_abs_self (gap q.2.1 q.2.2 y - gap q.2.1 q.2.2 x)) hC,
    mul_le_mul_of_nonneg_left (neg_le_abs (basePole q.2.1 q.2.2 y - basePole q.2.1 q.2.2 x)) hε.le]

def weight (r p : ℝ) := ((1-p)^(-r))^2

theorem signed_increment_closed (ht : q.2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) {ε : ℝ} (hε : 0 < ε) :
    ∃ C > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1, ∀ a : ℝ,
      (a = 1 ∨ a = -1) →
      (a = 1 ∨ q.2.2 ≤ 0 ∨ gap q.2.1 q.2.2 u - gap q.2.1 q.2.2 p ≤ (1-p)^q.2.2 / 2) →
      a * (regularPart q u - regularPart q p) ≤
        (C + 300 * weight q.2.2 p) * |gap q.2.1 q.2.2 u - gap q.2.1 q.2.2 p| +
        ε * |basePole q.2.1 q.2.2 u - basePole q.2.1 q.2.2 p| := by
  obtain ⟨C,hC,h⟩ := envelope ht ⟨hr.1, by linarith [hr.2]⟩ hε
  have hr' : q.2.2 ∈ Icc (-1 : ℝ) 1 := ⟨hr.1,by linarith [hr.2]⟩
  have ht0 : 0 < q.2.1 := by linarith [ht.1]
  have hc : 0 < C := by linarith
  refine ⟨C,hc,fun p hp u hu a ha hg ↦ ?_⟩
  have hw : 0 ≤ weight q.2.2 p := sq_nonneg _
  have H (v : ℝ) (hv : v ∈ Ioo (0 : ℝ) 1) (b : ℝ) (hb : b = 1 ∨ b = -1)
      (hg' : b = 1 ∨ q.2.2 ≤ 0 ∨ gap q.2.1 q.2.2 v - gap q.2.1 q.2.2 p ≤ (1-p)^q.2.2 / 2) :
      b * (curvature q.2.1 q.2.2 v + (1/q.2.1-1) / (gap q.2.1 q.2.2 v)^2) ≤
        C + 300 * weight q.2.2 p + ε * ((1/q.2.1-1) / (gap q.2.1 q.2.2 v)^2) := by
    rcases le_total v (1/2) with hl|hl
    · have hh := abs_le.mp (h v hv hl)
      rcases hb with rfl|rfl <;> linarith
    have he := sub_pos.mpr (exponent_closed ht).1
    have hd : 0 ≤ (1/q.2.1-1) / (gap q.2.1 q.2.2 v)^2 := by positivity
    apply le_add_of_le_of_nonneg _ (mul_nonneg hε.le hd)
    rcases le_or_gt q.2.2 0 with hr0|hr0
    · have hh := abs_le.mp (far ht ⟨hr.1,hr0⟩ hv hl)
      rcases hb with rfl|rfl <;> linarith
    have hr1 : q.2.2 ∈ Ioo (0 : ℝ) 1 := ⟨hr0,by linarith [hr.2]⟩
    rcases hb with rfl|rfl
    · have hv' := hl.trans ((self_le_rpow_of_le_one hv.1.le hv.2.le ht.2.le).trans
        (power_le_gap ht0 hr' ⟨hv.1.le,hv.2⟩))
      have hβ : (1/q.2.1-1) / (gap q.2.1 q.2.2 v)^2 ≤ 4 := by
        have : 0 < gap q.2.1 q.2.2 v := by linarith
        rw [div_le_iff₀ (by positivity)]
        nlinarith [(exponent_closed ht).2]
      linarith [curvature_nonpos ⟨ht0,ht.2⟩ hr1 hv]
    have hg'' := guard_opposite_closed ht ⟨hr0,hr.2⟩ hp hv hl
      ((hg'.resolve_left (by norm_num)).resolve_left hr0.not_ge)
    have hsq := pow_le_pow_left₀ (rpow_nonneg (sub_nonneg.mpr hv.2.le) _) hg'' 2
    unfold weight at *
    linarith [curvature_lower_closed ht hr1 hv hl]
  rcases le_total p u with hpu|hpu
  · apply step ht hr' hp hu hpu (by positivity) hε
    intro v hv
    have hv' : v ∈ Ioo (0 : ℝ) 1 := ⟨hp.1.trans_le hv.1,hv.2.trans_lt hu.2⟩
    exact H v hv' a ha (hg.imp_right fun h' ↦ h'.imp_right fun h'' ↦
      (sub_le_sub ((gap_strictMonoOn ht0 _).monotoneOn hv' hu hv.2) le_rfl).trans h'')
  rw [abs_sub_comm, abs_sub_comm (basePole _ _ u), ← neg_sub (regularPart q p), mul_neg,
    ← neg_mul]
  apply step ht hr' hu hp hpu (by positivity) hε
  intro v hv
  have hv' : v ∈ Ioo (0 : ℝ) 1 := ⟨hu.1.trans_le hv.1,hv.2.trans_lt hp.2⟩
  apply H v hv' (-a) (by rcases ha with rfl|rfl <;> norm_num)
  exact Or.inr (Or.inr ((sub_nonpos.mpr ((gap_strictMonoOn ht0 _).monotoneOn hv' hp hv.2)).trans
    (div_nonneg (rpow_nonneg (sub_nonneg.mpr hp.2.le) _) (by norm_num))))

theorem signed_increment (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) {ε : ℝ} (hε : 0 < ε) :
    ∃ C > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1, ∀ a : ℝ,
      (a = 1 ∨ a = -1) →
      (a = 1 ∨ q.2.2 ≤ 0 ∨ gap q.2.1 q.2.2 u - gap q.2.1 q.2.2 p ≤ (1-p)^q.2.2 / 2) →
      a * (regularPart q u - regularPart q p) ≤
        (C + 300 * weight q.2.2 p) * |gap q.2.1 q.2.2 u - gap q.2.1 q.2.2 p| +
        ε * |basePole q.2.1 q.2.2 u - basePole q.2.1 q.2.2 p| :=
  signed_increment_closed ⟨ht.1.le, ht.2⟩ hr hε

theorem regular_increment (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Icc (-1 : ℝ) 0)
    {ε : ℝ} (hε : 0 < ε) :
    ∃ C > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1,
      |regularPart q u - regularPart q p| ≤ C * |gap q.2.1 q.2.2 u - gap q.2.1 q.2.2 p| +
        ε * |basePole q.2.1 q.2.2 u - basePole q.2.1 q.2.2 p| := by
  obtain ⟨C,hC,h⟩ := signed_increment ht ⟨hr.1,by linarith [hr.2]⟩ hε
  refine ⟨C + 300,by positivity,fun p hp u hu ↦ ?_⟩
  have hw : weight q.2.2 p ≤ 1 := by
    have h₁ := sub_pos.mpr hp.2
    exact pow_le_one₀ (rpow_nonneg h₁.le _) (rpow_le_one h₁.le
      (by linarith [hp.1]) (neg_nonneg.mpr hr.2))
  apply le_trans _ (add_le_add_left (mul_le_mul_of_nonneg_right
    (show C + 300 * weight q.2.2 p ≤ C + 300 by linarith) (abs_nonneg _)) _)
  rw [abs_le]
  constructor
  · linarith [h p hp u hu (-1) (.inr rfl) (.inr (.inl hr.2))]
  · simpa only [one_mul] using h p hp u hu 1 (.inl rfl) (.inl rfl)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

private theorem band (s : IIDSample P unitLaw) {c : ℝ} (hc : c ∈ Ioo (0 : ℝ) (1 / 2)) :
    ∀ᵐ w ∂P, ∀ᶠ (n : ℕ) in atTop, (n : ℝ) * (c/2) ≤
      ∑ i ∈ Finset.range n, (Ioo 0 c).indicator (fun _ ↦ (1 : ℝ)) (s.obs i w) := by
  have hu : Ioo 0 c ⊆ Ioo (0 : ℝ) 1 := Ioo_subset_Ioo_right (by linarith [hc.2])
  have hi := (integrable_const (μ := unitLaw) (1 : ℝ)).indicator
    (measurableSet_Ioo (a := 0) (b := c))
  have h := s.empiricalMean_tendsto_ae (measurable_const.indicator measurableSet_Ioo) hi
  have he : unitLaw.restrict (Ioo 0 c) = volume.restrict (Ioo 0 c) :=
    Measure.restrict_restrict_of_subset hu
  rw [integral_indicator measurableSet_Ioo, he,
    integral_const, smul_eq_mul, mul_one, Measure.real, Measure.restrict_apply_univ,
    Real.volume_Ioo, sub_zero, ENNReal.toReal_ofReal hc.1.le] at h
  filter_upwards [h] with w hw
  filter_upwards [hw.eventually (le_mem_nhds (half_lt_self hc.1)), eventually_gt_atTop 0]
    with n hn hn'
  simpa [empiricalMean, smul_eq_mul, le_inv_mul_iff₀ (Nat.cast_pos.mpr hn' : (0 : ℝ) < n)] using hn

private theorem reciprocal_lower {x y h b A : ℝ} (hx : 0 < x) (hy : 0 < y)
    (hb : 0 < b) (he : y = x + h) (hu : x * y ≤ A) :
    b * |h| ≤ A * |b * y⁻¹ - b * x⁻¹| := by
  apply le_trans _ (mul_le_mul_of_nonneg_right hu (abs_nonneg _))
  rw [← abs_of_pos (mul_pos hx hy), ← abs_mul, ← abs_of_pos hb, ← abs_mul]
  apply le_of_eq
  rw [← abs_neg (b*h)]
  congr 1
  field_simp
  rw [abs_of_pos hb]
  linarith [congrArg (fun z ↦ b*z) he]

/-- A fixed band of observations controls the linear error uniformly over small
shifts. The bandwidth depends on the requested factor, not the sample size. -/
theorem pole_dominates (s : IIDSample P unitLaw) (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Icc (-1 : ℝ) 1) {M : ℝ} (hM : 0 < M) :
    ∃ δ > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ h : ℝ, |h| ≤ δ →
      Interior t r (fun i ↦ s.obs i w) n h →
      M * n * |h| ≤ ∑ i ∈ Finset.range n,
        |poleTerm t r (s.obs i w) h - basePole t r (s.obs i w)| := by
  have hb := sub_pos.mpr (exponent ht).1
  have ht0 : 0 < t := by linarith [ht.1]
  obtain ⟨c,hc,hk⟩ := cutoff (show 0 < 2*t-1 by linarith [ht.1])
    (show 0 < (1/t-1)/(24*M) by positivity)
  have hc0 := hc.1
  have hd := rpow_pos_of_pos hc0 t
  have hu : 24*M*(c^t)^2 ≤ (1/t-1)*c := by
    rw [le_div_iff₀ (by positivity)] at hk
    have hh := mul_le_mul_of_nonneg_right hk hc0.le
    rw [mul_right_comm, show c^(2*t-1)*c = (c^t)^2 by
      rw [← rpow_add_one hc0.ne', sub_add_cancel, ← rpow_mul_natCast hc0.le]
      push_cast
      ring_nf] at hh
    linarith
  refine ⟨c^t,hd,?_⟩
  filter_upwards [band s hc] with w hw
  filter_upwards [hw] with n hn h hh hi
  apply le_of_mul_le_mul_left _ (show 0 < 12*(c^t)^2 by positivity)
  calc
    _ ≤ ((1/t-1)*|h|) * ((n : ℝ)*(c/2)) := by
      nlinarith only [mul_le_mul_of_nonneg_right hu (show 0 ≤ (n : ℝ)*|h| by positivity)]
    _ ≤ _ := mul_le_mul_of_nonneg_left hn (by positivity)
    _ ≤ _ := by
      rw [Finset.mul_sum, Finset.mul_sum]
      refine Finset.sum_le_sum fun i hi' ↦ ?_
      rw [Set.indicator]
      split
      · rename_i hp
        have hx := hi i (Finset.mem_range.mp hi')
        have hg : gap t r (s.obs i w) ≤ 3*c^t := by
          apply (gap_le_power_add ht0 hr ⟨hp.1.le,hp.2.le.trans hc.2.le⟩).trans
          nlinarith [rpow_le_rpow hp.1.le hp.2.le ht0.le,
            self_le_rpow_of_le_one hc0.le (show c ≤ 1 by linarith [hc.2]) ht.2.le,
            ht.2, hp.2, hp.1]
        have hy : gap t r (s.obs i w) + h ≤ 4*c^t := by linarith [le_abs_self h]
        simp only [mul_one, basePole, poleTerm, add_zero, mul_sub, sub_sub_sub_cancel_right]
        exact reciprocal_lower hx.1 hx.2 hb rfl (by
          nlinarith [mul_le_mul hg hy hx.2.le (by positivity)])
      · rw [mul_zero]; positivity


/-- Integrating over a whole truncated tail retains the logarithmic
divergence at the critical shape. The cutoff is fixed before sampling. -/
theorem inverse_band (s : IIDSample P unitLaw) {M : ℝ} (hM : 0 < M) :
    ∃ a > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ (n : ℕ) in atTop, M * n ≤
      ∑ i ∈ Finset.range n, (Ioo a (1/2)).indicator (fun p : ℝ ↦ p⁻¹) (s.obs i w) := by
  let a := (1/2 : ℝ) / exp (M + 1)
  have ha : 0 < a := by unfold a; positivity
  have ha' : a < 1/2 := div_lt_self (by norm_num) (one_lt_exp_iff.mpr (by linarith))
  refine ⟨a, ha, ?_⟩
  have hu : Ioo a (1/2) ⊆ Ioo (0 : ℝ) 1 := Ioo_subset_Ioo ha.le (by norm_num)
  have hc : ContinuousOn (fun x : ℝ ↦ x⁻¹) (Icc a (1/2)) :=
    continuousOn_id.inv₀ (fun _ hx ↦ (ha.trans_le hx.1).ne')
  have hi : IntegrableOn (fun x : ℝ ↦ x⁻¹) (Ioo a (1/2)) unitLaw := by
    rw [IntegrableOn, unitLaw, Measure.restrict_restrict_of_subset hu]
    exact hc.integrableOn_Icc.mono_set Ioo_subset_Icc_self
  have h := s.empiricalMean_tendsto_ae ((show Measurable (fun p : ℝ ↦ p⁻¹) by fun_prop).indicator measurableSet_Ioo)
    (hi.integrable_indicator measurableSet_Ioo)
  have he : (∫ p in Ioo a (1/2), p⁻¹ ∂unitLaw) = M + 1 := by
    rw [unitLaw, Measure.restrict_restrict_of_subset hu, ← integral_Ioc_eq_integral_Ioo,
      ← intervalIntegral.integral_of_le ha'.le, integral_inv_of_pos ha (by norm_num)]
    rw [show (1/2:ℝ) / a = exp (M+1) by unfold a; field_simp, log_exp]
  rw [integral_indicator measurableSet_Ioo, he] at h
  filter_upwards [h] with w hw
  filter_upwards [hw.eventually (le_mem_nhds (show M < M+1 by linarith)),
    eventually_gt_atTop 0] with n hn hn'
  simpa [empiricalMean, smul_eq_mul, le_inv_mul_iff₀ (Nat.cast_pos.mpr hn' : (0 : ℝ) < n),
    mul_comm] using hn

theorem critical_gap_upper (hr : r ∈ Icc (-1 : ℝ) 1) {p : ℝ}
    (hp : p ∈ Ioo (0 : ℝ) (1/2)) : gap (1/2) r p ≤ 3 * √p := by
  apply (gap_le_power_add (by norm_num : (0:ℝ) < 1/2) hr ⟨hp.1.le,hp.2.le⟩).trans
  rw [← sqrt_eq_rpow]
  nlinarith [Real.sqrt_nonneg p, Real.sq_sqrt hp.1.le, hp.1, hp.2]

theorem critical_pole_dominates (s : IIDSample P unitLaw)
    (hr : r ∈ Icc (-1 : ℝ) 1) {M : ℝ} (hM : 0 < M) :
    ∃ δ > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ h : ℝ, |h| ≤ δ →
      Interior (1/2) r (fun i ↦ s.obs i w) n h →
      M * n * |h| ≤ ∑ i ∈ Finset.range n,
        |poleTerm (1/2) r (s.obs i w) h - basePole (1/2) r (s.obs i w)| := by
  obtain ⟨a,ha,H⟩ := inverse_band s (show 0 < 12 * M by positivity)
  refine ⟨√a, sqrt_pos.mpr ha, ?_⟩
  filter_upwards [H] with w hw
  filter_upwards [hw] with n hn h hh hi
  apply le_of_mul_le_mul_left _ (by norm_num : (0:ℝ) < 12)
  rw [show 12 * (M * n * |h|) = |h| * (12 * M * n) by ring]
  refine (mul_le_mul_of_nonneg_left hn (abs_nonneg _)).trans ?_
  rw [Finset.mul_sum, Finset.mul_sum]
  refine Finset.sum_le_sum fun i hi' ↦ ?_
  rw [Set.indicator]
  split
  · rename_i hp
    have hx := hi i (Finset.mem_range.mp hi')
    have h0 := ha.trans hp.1
    have hg := critical_gap_upper hr ⟨h0, hp.2⟩
    have hy : gap (1/2) r (s.obs i w) + h ≤ 4 * √(s.obs i w) := by
      linarith [le_abs_self h, sqrt_le_sqrt hp.1.le]
    have hxy := mul_le_mul hg hy hx.2.le (by positivity)
    have hu := reciprocal_lower hx.1 hx.2 (by norm_num : 0 < 1/(1/2:ℝ)-1)
      rfl (show gap (1/2) r (s.obs i w) * (gap (1/2) r (s.obs i w) + h) ≤
        12 * s.obs i w by nlinarith [Real.sq_sqrt h0.le])
    simp only [basePole, poleTerm, add_zero, mul_sub, sub_sub_sub_cancel_right]
    rw [← div_eq_mul_inv, div_le_iff₀ h0]
    norm_num at hu ⊢
    linarith
  · rw [mul_zero]; positivity

theorem pole_dominates_closed (s : IIDSample P unitLaw) (ht : t ∈ Ico (1 / 2 : ℝ) 1)
    (hr : r ∈ Icc (-1 : ℝ) 1) {M : ℝ} (hM : 0 < M) :
    ∃ δ > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ h : ℝ, |h| ≤ δ →
      Interior t r (fun i ↦ s.obs i w) n h →
      M * n * |h| ≤ ∑ i ∈ Finset.range n,
        |poleTerm t r (s.obs i w) h - basePole t r (s.obs i w)| := by
  rcases ht.1.eq_or_lt with h|h
  · subst t; exact critical_pole_dominates s hr hM
  exact pole_dominates s ⟨h,ht.2⟩ hr hM

private theorem weight_control_closed (s : IIDSample P unitLaw) (hr : r < 1 / 2)
    (ht : t ∈ Ico (1 / 2 : ℝ) 1) {R C : ℝ} (hR : 0 < R) (hC : 0 < C) :
    ∃ K > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      (∑ i ∈ Finset.range n, (C + 300 * weight r (s.obs i w))) ≤ K * n ∧
      ∀ i < n, ∀ H : ℝ, (n : ℝ)^t * H ≤ R → H ≤ (1-s.obs i w)^r / 2 := by
  let f := fun v : ℝ ↦ (1-v)^(-r)
  have hm : Measurable f := by unfold f; fun_prop
  have hi : MemLp f 2 unitLaw := (power_memLp hr).comp_measurePreserving reflection
  let M := |∫ v, f v ^ 2 ∂unitLaw| + 1
  have hM : 0 < M := by unfold M; positivity
  refine ⟨C + 300*M,by positivity,?_⟩
  filter_upwards [s.empiricalMean_tendsto_ae (hm.pow_const 2) hi.integrable_sq,
    maximum_small s hm hi (show 0 < 1/(2*R) by positivity), sample_interior s] with w hw hg hp
  have hlt : (∫ v, f v ^ 2 ∂unitLaw) < M := by
    unfold M
    linarith [le_abs_self (∫ v, f v ^ 2 ∂unitLaw)]
  filter_upwards [hw.eventually (ge_mem_nhds hlt),hg,eventually_gt_atTop 0] with n hn hmax hn'
  have hn0 : (0 : ℝ) < n := Nat.cast_pos.mpr hn'
  constructor
  · rw [Finset.sum_add_distrib, Finset.sum_const, Finset.card_range, nsmul_eq_mul, ← Finset.mul_sum]
    simp only [empiricalMean,smul_eq_mul,inv_mul_le_iff₀ hn0] at hn
    unfold weight
    dsimp [f] at hn
    linarith
  intro i hi' H hH
  have hy := sub_pos.mpr (hp i).2
  have hmax' := (le_abs_self _).trans (hmax i hi').le
  dsimp [f] at hmax'
  rw [rpow_neg hy.le,one_div,inv_mul_eq_div,le_div_iff₀ (by positivity)] at hmax'
  have hs : sqrt (n : ℝ) ≤ (n : ℝ)^t := by
    rw [sqrt_eq_rpow]
    exact rpow_le_rpow_of_exponent_le (by exact_mod_cast hn') ht.1
  apply le_of_mul_le_mul_left _ (rpow_pos_of_pos hn0 t)
  rw [inv_mul_eq_div, div_le_iff₀ (by positivity)] at hmax'
  nlinarith [mul_le_mul_of_nonneg_right hs (rpow_pos_of_pos hy r).le]

private theorem weight_control (s : IIDSample P unitLaw) (hr : r < 1 / 2)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) {R C : ℝ} (hR : 0 < R) (hC : 0 < C) :
    ∃ K > (0 : ℝ), ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      (∑ i ∈ Finset.range n, (C + 300 * weight r (s.obs i w))) ≤ K * n ∧
      ∀ i < n, ∀ H : ℝ, (n : ℝ)^t * H ≤ R → H ≤ (1-s.obs i w)^r / 2 :=
  weight_control_closed s hr ⟨ht.1.le, ht.2⟩ hR hC

private theorem combine {n : ℕ} {D A B : ℕ → ℝ} {K h ε : ℝ} {W : ℕ → ℝ}
    (hε : 0 < ε)
    (hs : (∀ i < n, B i ≤ A i) ∨ (∀ i < n, A i ≤ B i))
    (hw : ∑ i ∈ Finset.range n, W i ≤ K * n)
    (hb : K / (ε / 2) * n * |h| ≤ ∑ i ∈ Finset.range n, |A i - B i|)
    (hd : ∀ i < n, D i ≤ W i * |h| + ε / 2 * |A i - B i|) :
    (∑ i ∈ Finset.range n, D i) ≤ ε * |(∑ i ∈ Finset.range n, A i) -
      ∑ i ∈ Finset.range n, B i| := by
  have he : |(∑ i ∈ Finset.range n, A i) - ∑ i ∈ Finset.range n, B i| =
      ∑ i ∈ Finset.range n, |A i - B i| := by
    rw [← Finset.sum_sub_distrib]
    rcases hs with hs|hs
    · have hp (i) (hi : i ∈ Finset.range n) := sub_nonneg.mpr (hs i (Finset.mem_range.mp hi))
      rw [abs_of_nonneg (Finset.sum_nonneg hp)]
      exact Finset.sum_congr rfl fun i hi ↦ (abs_of_nonneg (hp i hi)).symm
    have hp (i) (hi : i ∈ Finset.range n) := sub_nonpos.mpr (hs i (Finset.mem_range.mp hi))
    rw [abs_of_nonpos (Finset.sum_nonpos hp), ← Finset.sum_neg_distrib]
    exact Finset.sum_congr rfl fun i hi ↦ (abs_of_nonpos (hp i hi)).symm
  rw [he]
  apply (Finset.sum_le_sum (s := Finset.range n) fun i hi ↦ hd i (Finset.mem_range.mp hi)).trans
  rw [Finset.sum_add_distrib, ← Finset.sum_mul, ← Finset.mul_sum]
  rw [div_mul_eq_mul_div, div_mul_eq_mul_div, div_le_iff₀ (by positivity)] at hb
  linarith [mul_le_mul_of_nonneg_right hw (abs_nonneg h)]

variable [IsProbabilityMeasure P] {Q : ℕ → Ω → Chart}

/-- The upper bound holds for every fitted shift. The lower bound also holds
when the scaled shift is bounded above or the opposite endpoint is infinite. -/
theorem global_signed_drift_closed (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ico (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hf : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) Q)
    {ε R : ℝ} (hε : 0 < ε) (hR : 0 < R) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ a : ℝ, (a = 1 ∨ a = -1) →
      (a = 1 ∨ (orient d q).2.2 ≤ 0 ∨ scaledShift d q Q n w ≤ R) →
      a * driftSum d q (Q n w) (fun i ↦ s.obs i w) n ≤
        ε * |residualAt (gaps s d q) n w (scaledShift d q Q n w) -
          residualAt (gaps s d q) n w 0| := by
  let x := orient d q
  have hx := orient_domain d hq
  have ht0 : 0 < x.2.1 := by dsimp [x]; linarith [ht.1]
  have hd : 0 < unit x := div_pos hx.1 ht0
  have hk : q ∈ holds none (some q.1.2) (some q.2.1) (some q.2.2) := by simp [holds, allowed]
  have h₁ : q.2.1 < 1 ∧ q.2.2 < 1 := by
    have hr' : (orient d q).2.2 < 1 := by linarith [hr.2]
    cases d
    · exact ⟨ht.2, hr'⟩
    exact ⟨hr', ht.2⟩
  obtain ⟨C,hC,hinc⟩ := signed_increment_closed ht hr (half_pos hε)
  obtain ⟨K,hK,hweight⟩ := weight_control_closed (fromSide s d) hr.2 ht hR hC
  obtain ⟨δ,hδ,hband⟩ := pole_dominates_closed (fromSide s d) ht hx.2.2
    (show 0 < K / (ε / 2) by positivity)
  filter_upwards [global_stationary s hq h₁.1 h₁.2 hk hf, Strong.held_mle hq (observed s hq),
    hf, sample_interior s, hband, hweight] with w hs hc hw hi hb hW
  have hconv := (hc _ _ _ _ hk).2 (fun n ↦ Q n w) hw
  have hm : Tendsto (fun n ↦ |(x.1.1 - (orient d (Q n w)).1.1) / unit x|) atTop (𝓝 0) := by
    have ho : Continuous (fun z ↦ (orient d z).1.1) := by
      cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
    simpa [x, Function.comp_def] using
      (((tendsto_const_nhds (x := x.1.1)).sub ((ho.tendsto q).comp hconv)).div_const (unit x)).abs
  filter_upwards [hs,hw,hb,hW,hm.eventually (ge_mem_nhds hδ),eventually_gt_atTop 0]
    with n hu hz hb' hW' hh hn a ha hsafe
  let y := orient d (Q n w)
  have hy : y.1.2 = x.1.2 ∧ y.2 = x.2 := by
    have he : (Q n w).1.2 = q.1.2 ∧ (Q n w).2.1 = q.2.1 ∧ (Q n w).2.2 = q.2.2 :=
      ⟨hz.1.2.1.2,hz.1.2.2.1,hz.1.2.2.2⟩
    cases d <;> simp [x,y,orient,he.1,he.2.1,he.2.2,Prod.ext_iff]
  have hyu : unit y = unit x := by rw [unit,hy.1,hy.2]; rfl
  let H := shift x y
  have hH : |H| ≤ δ := by
    unfold H shift lower
    rw [hy.1,hy.2,sub_sub_sub_cancel_right]
    exact hh
  let p := fun i ↦ mark d (s.obs i w)
  let u := fun i ↦ mark d (fittedProb (Q n w) (physical q (s.obs i w)))
  have he (i) (hi' : i < n) : gap x.2.1 x.2.2 (p i) + H = gap x.2.1 x.2.2 (u i) := by
    have ha : 0 < y.2.1 := by rw [hy.2]; exact ht0
    have hf' : physical y (u i) = physical x (p i) := by
      unfold y x u p
      rw [orient_physical, orient_physical, (hu.1 i hi').2]
    rw [show H = shift x y from rfl, fit_gap hx ht0 ha hf',hyu,hy.2,mul_div_cancel_left₀ _ hd.ne']
  have hg {v : ℝ} (hv : v ∈ Ioo (0 : ℝ) 1) : 0 < gap x.2.1 x.2.2 v :=
    (rpow_pos_of_pos hv.1 _).trans_le (power_le_gap ht0 hx.2.2 ⟨hv.1.le,hv.2⟩)
  have hi' : Interior x.2.1 x.2.2 p n H := by
    intro i hil
    rw [he i hil]
    exact ⟨hg (mark_mem d (hi i)), hg (mark_mem d (hu.1 i hil).1)⟩
  simp_rw [fromSide_obs s d hi] at hb' hW'
  have hc' : coefficient x y = 1 := by
    rw [coefficient,hyu,hy.2,div_self hd.ne',one_mul,div_self (sub_pos.mpr (exponent_closed ht).1).ne']
  have hdiff (i) (hil : i < n) : a * drift x y (p i) (u i) ≤
      (C + 300 * weight x.2.2 (p i)) * |H| + ε / 2 *
      |poleTerm x.2.1 x.2.2 (p i) H - basePole x.2.1 x.2.2 (p i)| := by
    have hreg : regularPart y (u i) = regularPart x (u i) := by unfold regularPart; rw [hy.2]
    rw [drift,hc',one_mul,hreg]
    have h := hinc (p i) (mark_mem d (hi i)) (u i) (mark_mem d (hu.1 i hil).1)
    have hpole : basePole x.2.1 x.2.2 (u i) = poleTerm x.2.1 x.2.2 (p i) H := by
      rw [basePole,poleTerm,poleTerm,add_zero,he i hil]
    specialize h a ha
    rw [hpole,← he i hil,add_sub_cancel_left] at h
    exact h (hsafe.imp_right fun h' ↦ h'.imp_right (hW'.2 i hil H))
  have hn0 := (rpow_pos_of_pos (Nat.cast_pos.mpr hn : (0 : ℝ) < n) x.2.1)
  unfold driftSum residualAt scaledShift
  rw [score_identity _ hn w _ (p := p) (gaps_obs s d hi),
    score_identity _ hn w 0 (p := p) (gaps_obs s d hi), zero_div,
    mul_div_cancel_left₀ _ hn0.ne', ← sub_div, abs_div, ← mul_div_assoc, ← mul_div_assoc,
    Finset.mul_sum, abs_of_pos hn0]
  exact div_le_div_of_nonneg_right (combine hε (pole_sign_closed ht hi') hW'.1 (hb' H hH hi') hdiff)
    hn0.le

theorem global_signed_drift (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hf : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) Q)
    {ε R : ℝ} (hε : 0 < ε) (hR : 0 < R) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop, ∀ a : ℝ, (a = 1 ∨ a = -1) →
      (a = 1 ∨ (orient d q).2.2 ≤ 0 ∨ scaledShift d q Q n w ≤ R) →
      a * driftSum d q (Q n w) (fun i ↦ s.obs i w) n ≤
        ε * |residualAt (gaps s d q) n w (scaledShift d q Q n w) -
          residualAt (gaps s d q) n w 0| :=
  global_signed_drift_closed s d hq ⟨ht.1.le, ht.2⟩ hr hf hε hR

theorem global_relative_drift (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Icc (-1 : ℝ) 0)
    (hf : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) Q)
    {ε : ℝ} (hε : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      |driftSum d q (Q n w) (fun i ↦ s.obs i w) n| ≤
        ε * |residualAt (gaps s d q) n w (scaledShift d q Q n w) -
          residualAt (gaps s d q) n w 0| := by
  filter_upwards [global_signed_drift s d hq ht ⟨hr.1,by linarith [hr.2]⟩ hf hε zero_lt_one]
    with w hw
  filter_upwards [hw] with n hn
  rw [abs_le]
  constructor
  · linarith [hn (-1) (.inr rfl) (.inr (.inl hr.2))]
  · simpa only [one_mul] using hn 1 (.inl rfl) (.inl rfl)

end Asymptotics.FKMLMixed
