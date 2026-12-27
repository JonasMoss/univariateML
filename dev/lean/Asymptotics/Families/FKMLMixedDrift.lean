module

public import Asymptotics.Families.FKMLMixedJoint
public import Asymptotics.Families.FKMLFractionalRemainder
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Controlling mixed FKML location drift by the inverse-gap increment

## Deviations
Issue #114. Scale and shapes are fixed and the opposite shape is nonpositive.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face Asymptotics.FKMLRegular
open Asymptotics.FKMLFractionalDensity (curvature)
namespace Asymptotics.FKMLMixed

variable {t r p : ℝ}

private theorem far (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 0)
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
  have he := exponent ht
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

private theorem envelope (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1 : ℝ) 0)
    {ε : ℝ} (hε : 0 < ε) :
    ∃ C > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, |curvature t r p + (1/t-1) / (gap t r p)^2| ≤
      C + ε * ((1/t-1) / (gap t r p)^2) := by
  have he := exponent ht
  have hb : 0 < 1/t-1 := sub_pos.mpr he.1
  obtain ⟨c,hc,hk⟩ := cutoff hb (show 0 < ε*(1/t-1)/7400 by positivity)
  have hc0 := hc.1
  refine ⟨400 + 7400*c^(1/t-3), by positivity, fun p hp ↦ ?_⟩
  have ht0 : 0 < t := by linarith [ht.1]
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨hr.1, by linarith [hr.2]⟩
  have hg := (rpow_pos_of_pos hp.1 t).trans_le (power_le_gap ht0 hr' ⟨hp.1.le,hp.2⟩)
  rcases le_total (1 / 2) p with hl|hl
  · exact (far ht hr hp hl).trans ((le_add_of_nonneg_right (by positivity)).trans
      (le_add_of_nonneg_right (by positivity)))
  apply (FKMLFractionalDensity.curvature_error ht hr' ⟨hp.1,hl⟩).trans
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

theorem regular_increment (ht : q.2.1 ∈ Ioo (1 / 2 : ℝ) 1) (hr : q.2.2 ∈ Icc (-1 : ℝ) 0)
    {ε : ℝ} (hε : 0 < ε) :
    ∃ C > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, ∀ u ∈ Ioo (0 : ℝ) 1,
      |regularPart q u - regularPart q p| ≤ C * |gap q.2.1 q.2.2 u - gap q.2.1 q.2.2 p| +
        ε * |basePole q.2.1 q.2.2 u - basePole q.2.1 q.2.2 p| := by
  let t := q.2.1
  let r := q.2.2
  obtain ⟨C,hC,h⟩ := envelope ht hr hε
  let F := fun p ↦ C * gap t r p - ε * basePole t r p
  have hm (a : ℝ) (ha : |a| ≤ 1) :
      MonotoneOn (fun p ↦ F p - a * regularPart q p) (Ioo (0 : ℝ) 1) := by
    have hd (p : ℝ) (hp : p ∈ Ioo (0 : ℝ) 1) :
        ∃ v ≥ (0 : ℝ), HasDerivAt (fun x ↦ F x - a * regularPart q x) v p := by
      have ht0 : 0 < t := by dsimp [t]; linarith [ht.1]
      have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨hr.1,hr.2.trans zero_le_one⟩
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
      have hu : a * (curvature t r p + (1/t-1) / (gap t r p)^2) ≤
          C + ε * ((1/t-1) / (gap t r p)^2) := by
        apply (le_abs_self _).trans
        rw [abs_mul]
        exact (mul_le_of_le_one_left (abs_nonneg _) ha).trans (h p hp)
      convert mul_nonneg (sub_nonneg.mpr hu) (jac_pos (r := r) ht0 hp).le using 1
      ring
    have hf : DifferentiableOn ℝ (fun p ↦ F p - a * regularPart q p) (Ioo (0 : ℝ) 1) :=
      fun p hp ↦ (hd p hp).choose_spec.2.differentiableAt.differentiableWithinAt
    apply monotoneOn_of_deriv_nonneg (convex_Ioo _ _) hf.continuousOn (hf.mono interior_subset)
    intro p hp
    obtain ⟨v,hv,hv'⟩ := hd p (interior_subset hp)
    rwa [hv'.deriv]
  refine ⟨C,hC,fun p hp u hu ↦ ?_⟩
  have H (x y : ℝ) (hx : x ∈ Ioo (0 : ℝ) 1) (hy : y ∈ Ioo (0 : ℝ) 1) (hxy : x ≤ y) :
      |regularPart q y - regularPart q x| ≤ C * |gap t r y - gap t r x| +
        ε * |basePole t r y - basePole t r x| := by
    apply le_trans (b := F y - F x)
    · apply abs_le.mpr
      constructor <;> linarith [hm 1 (by norm_num) hx hy hxy, hm (-1) (by norm_num) hx hy hxy]
    dsimp [F]
    linarith [mul_le_mul_of_nonneg_left (le_abs_self (gap t r y - gap t r x)) hC.le,
      mul_le_mul_of_nonneg_left (neg_le_abs (basePole t r y - basePole t r x)) hε.le]
  rcases le_total p u with hl|hl
  · exact H p u hp hu hl
  rw [abs_sub_comm, abs_sub_comm (gap _ _ u), abs_sub_comm (basePole _ _ u)]
  exact H u p hu hp hl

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

private theorem combine {n : ℕ} {D A B : ℕ → ℝ} {C h ε : ℝ}
    (hε : 0 < ε)
    (hs : (∀ i < n, B i ≤ A i) ∨ (∀ i < n, A i ≤ B i))
    (hb : C / (ε / 2) * n * |h| ≤ ∑ i ∈ Finset.range n, |A i - B i|)
    (hd : ∀ i < n, |D i| ≤ C * |h| + ε / 2 * |A i - B i|) :
    |∑ i ∈ Finset.range n, D i| ≤ ε * |(∑ i ∈ Finset.range n, A i) -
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
  apply (Finset.abs_sum_le_sum_abs _ _).trans
  apply (Finset.sum_le_sum (s := Finset.range n) fun i hi ↦ hd i (Finset.mem_range.mp hi)).trans
  rw [Finset.sum_add_distrib, ← Finset.mul_sum, ← Finset.mul_sum,
    Finset.sum_const, Finset.card_range, nsmul_eq_mul]
  rw [div_mul_eq_mul_div, div_mul_eq_mul_div, div_le_iff₀ (by positivity)] at hb
  linarith

variable [IsProbabilityMeasure P] {Q : ℕ → Ω → Chart}

/-- With only location free, the aggregate drift is almost surely negligible
relative to the change in the pole score, including at zero displacement. -/
theorem global_relative_drift (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Icc (-1 : ℝ) 0)
    (hf : GlobalFit s hq (some q.1.2) (some q.2.1) (some q.2.2) Q)
    {ε : ℝ} (hε : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n in atTop,
      |driftSum d q (Q n w) (fun i ↦ s.obs i w) n| ≤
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
  obtain ⟨C,hC,hinc⟩ := regular_increment ht hr (half_pos hε)
  obtain ⟨δ,hδ,hband⟩ := pole_dominates (fromSide s d) ht hx.2.2
    (show 0 < C / (ε / 2) by positivity)
  filter_upwards [global_stationary s hq h₁.1 h₁.2 hk hf, Strong.held_mle hq (observed s hq),
    hf, sample_interior s, hband] with w hs hc hw hi hb
  have hconv := (hc _ _ _ _ hk).2 (fun n ↦ Q n w) hw
  have hm : Tendsto (fun n ↦ |(x.1.1 - (orient d (Q n w)).1.1) / unit x|) atTop (𝓝 0) := by
    have ho : Continuous (fun z ↦ (orient d z).1.1) := by
      cases d <;> simp only [orient, Bool.false_eq_true, ↓reduceIte] <;> fun_prop
    simpa [x, Function.comp_def] using
      (((tendsto_const_nhds (x := x.1.1)).sub ((ho.tendsto q).comp hconv)).div_const (unit x)).abs
  filter_upwards [hs,hw,hb,hm.eventually (ge_mem_nhds hδ),eventually_gt_atTop 0]
    with n hu hz hb' hh hn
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
  simp_rw [fromSide_obs s d hi] at hb'
  have hc' : coefficient x y = 1 := by
    rw [coefficient,hyu,hy.2,div_self hd.ne',one_mul,div_self (sub_pos.mpr (exponent ht).1).ne']
  have hdiff (i) (hil : i < n) : |drift x y (p i) (u i)| ≤ C * |H| + ε / 2 *
      |poleTerm x.2.1 x.2.2 (p i) H - basePole x.2.1 x.2.2 (p i)| := by
    have hreg : regularPart y (u i) = regularPart x (u i) := by unfold regularPart; rw [hy.2]
    rw [drift,hc',one_mul,hreg]
    have h := hinc (p i) (mark_mem d (hi i)) (u i) (mark_mem d (hu.1 i hil).1)
    have hpole : basePole x.2.1 x.2.2 (u i) = poleTerm x.2.1 x.2.2 (p i) H := by
      rw [basePole,poleTerm,poleTerm,add_zero,he i hil]
    rw [hpole,← he i hil,add_sub_cancel_left] at h
    exact h
  have hn0 := (rpow_pos_of_pos (Nat.cast_pos.mpr hn : (0 : ℝ) < n) x.2.1)
  unfold driftSum residualAt scaledShift
  rw [score_identity _ hn w _ (p := p) (gaps_obs s d hi),
    score_identity _ hn w 0 (p := p) (gaps_obs s d hi), zero_div,
    mul_div_cancel_left₀ _ hn0.ne', ← sub_div, abs_div, abs_div, ← mul_div_assoc]
  exact div_le_div_of_nonneg_right (combine hε (pole_sign ht hi') (hb' H hH hi') hdiff)
    (abs_nonneg _)

end Asymptotics.FKMLMixed
