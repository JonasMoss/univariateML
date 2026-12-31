module

public import Asymptotics.Families.FKMLRegularRemainder
import all Asymptotics.Families.FKMLRegularInverse
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Regular FKML Hessian integrability and full local quadratic expansion

## Deviations
Issue #114. The quadratic coefficient is the mean Hessian. This expansion
does not use an information identity or assert root-n localization of MLEs.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory RealInnerProductSpace
open Asymptotics.FKMLFractional
namespace Asymptotics.FKMLRegular

variable {a b α p s : ℝ} {q : Chart}

private def Ready (a b p s : ℝ) : Prop :=
  s * (1 + |log p|) ≤ 1 ∧ s * (1 + |log (1 - p)|) ≤ 1 ∧
  s * drift a b p ≤ min p (1 - p) * slopeQ a b p

private theorem Ready.reflect (h : Ready a b p s) : Ready b a (1 - p) s := by
  unfold Ready drift slopeQ at *
  rw [sub_sub_cancel, min_comm, add_comm ((1 - p) ^ (b - 1)),
    add_right_comm (1 : ℝ) (cost a p) (cost b (1 - p))]
  exact ⟨h.2.1, h.1, h.2.2⟩

private theorem ready_left (b : ℝ) (hα : 0 < α) (ha : a < α) :
    ∀ᶠ p : ℝ in 𝓝[>] 0, Ready a b p (p ^ α) := by
  have hc : ContinuousAt (fun t : ℝ ↦ 1 + |log (1 - t)|) 0 := by
    fun_prop (disch := norm_num)
  have ht := (power_zero hα).mul (hc.tendsto.mono_left (nhdsWithin_le_nhds (s := Ioi 0)))
  rw [zero_mul] at ht
  filter_upwards [self_mem_nhdsWithin, eventually_nhdsWithin_of_eventually_nhds
    (gt_mem_nhds (by norm_num : (0 : ℝ) < 1 / 2)),
    (power_log hα).eventually_lt_const zero_lt_one, ht.eventually_lt_const zero_lt_one,
    (drift_small b hα ha).eventually_lt_const zero_lt_one]
    with p (hp : 0 < p) hp' hlog hlog' hd
  refine ⟨hlog.le, hlog'.le, ?_⟩
  rw [rpow_sub hp, div_mul_eq_mul_div, div_lt_one (by positivity)] at hd
  rw [min_eq_left (by linarith : p ≤ 1 - p), slopeQ, mul_add, rpow_sub_one hp.ne',
    mul_div_cancel₀ _ hp.ne']
  have : 0 < 1 - p := by linarith
  exact hd.le.trans (le_add_of_nonneg_right (by positivity))

private theorem ready_error {h : ScoreSpace} {W : ℝ}
    (hs : 0 < q.1.2) (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2))
    (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2)) (hp : p ∈ Ioo (0 : ℝ) 1)
    (hpos : 0 < s) (hw : 100 / s ≤ |W|) (hh : ‖h‖ * |W| < 1)
    (hr : Ready q.2.1 q.2.2 p s)
    (hi : ∀ h : ScoreSpace, ‖h‖ ≤ s → inverseAt q h p (1 * (‖h‖ / s))) :
    |residual q h p| ≤ ‖h‖ ^ 2 * W ^ 2 := by
  have hsmall : 100 * (‖h‖ / s) ≤ ‖h‖ * |W| := by
    rw [show 100 * (‖h‖ / s) = ‖h‖ * (100 / s) by ring]
    exact mul_le_mul_of_nonneg_left hw (norm_nonneg _)
  have he : ‖h‖ / s ≤ 1 / 100 := by linarith
  have hv := hi h ((div_le_one hpos).mp (by linarith))
  rw [one_mul] at hv
  have aux (t : ℝ) (ht : s * t ≤ 1) : ‖h‖ * t ≤ ‖h‖ / s := by
    rw [le_div_iff₀ hpos]
    linarith only [mul_le_mul_of_nonneg_left ht (norm_nonneg h)]
  have hd : ‖h‖ * drift q.2.1 q.2.2 p ≤ ‖h‖ / s * min p (1 - p) * slopeQ q.2.1 q.2.2 p := by
    rw [div_mul_eq_mul_div, div_mul_eq_mul_div, le_div_iff₀ hpos]
    linarith only [mul_le_mul_of_nonneg_left hr.2.2 (norm_nonneg h)]
  have hab {t : ℝ} (ht : t ∈ Ico (-1 : ℝ) (1 / 2)) : |t - 1| ≤ 2 := by
    rw [abs_le]; constructor <;> linarith [ht.1, ht.2]
  refine (residual_bound hs hp (hab ha) (hab hb) hv (aux _ hr.1) (aux _ hr.2.1) he hd).trans ?_
  have hsq := pow_le_pow_left₀ (by positivity) hsmall 2
  rw [mul_pow, mul_pow, sq_abs] at hsq
  linarith only [hsq, sq_nonneg (‖h‖ / s)]

variable (hs : 0 < q.1.2) (ha : q.2.1 ∈ Ico (-1 : ℝ) (1 / 2))
    (hb : q.2.2 ∈ Ico (-1 : ℝ) (1 / 2))

include hs ha hb

/-- Explicit envelope on both tails, with any common slack exponent. -/
theorem quadratic_tails (hα : 0 < α) (hL : q.2.1 < α) (hR : q.2.2 < α) :
    ∃ d > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, p ∉ core d → ∀ h : ScoreSpace,
      ‖h‖ * |powerWeight α α 100 p| < 1 →
      |residual q h p| ≤ ‖h‖ ^ 2 * powerWeight α α 100 p ^ 2 := by
  have hl := (ready_left q.2.2 hα hL).and
    (inverse_left (q := q) (by linarith [ha.2]) hα hL zero_lt_one)
  have hr := (ready_left q.2.1 hα hR).and
    (inverse_right (q := q) (by linarith [hb.2]) hα hR zero_lt_one)
  obtain ⟨d, hd, hsub⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp (hl.and hr)
  refine ⟨d, hd, ?_⟩
  intro p hp ht h hh
  have hp0 := hp.1
  have hp1 := sub_pos.mpr hp.2
  have hw : powerWeight α α 100 p = 100 / p ^ α + 100 / (1 - p) ^ α := by
    rw [powerWeight, rpow_neg hp0.le, rpow_neg hp1.le, mul_add, div_eq_mul_inv, div_eq_mul_inv]
  by_cases hpd : p < d
  · have H := (hsub (show p ∈ Ioo 0 d from ⟨hp0, hpd⟩)).1
    apply ready_error hs ha hb hp (by positivity) _ hh H.1 H.2
    rw [hw]
    exact (le_add_of_nonneg_right (by positivity)).trans (le_abs_self _)
  have hpd' : 1 - p < d := by
    by_contra! hle
    exact ht ⟨le_of_not_gt hpd, by linarith⟩
  have H := (hsub (show 1 - p ∈ Ioo 0 d from ⟨hp1, hpd'⟩)).2
  have H₁ := H.1.reflect
  have H₂ := H.2
  rw [sub_sub_cancel] at H₁ H₂
  apply ready_error hs ha hb hp (by positivity) _ hh H₁ H₂
  rw [hw]
  exact (le_add_of_nonneg_left (by positivity)).trans (le_abs_self _)

/-- A square-integrable radius weight and an integrable quadratic bound
valid for every interior observation, with no assumed endpoint estimates. -/
theorem regular_envelopes :
    ∃ w B : ℝ → ℝ, Measurable w ∧ MemLp w 2 unitLaw ∧ Measurable B ∧
      Integrable B unitLaw ∧ (∀ p, 0 ≤ B p) ∧ TailBound q w B := by
  obtain ⟨c, hc, hc'⟩ := exists_between (max_lt (by norm_num : (0 : ℝ) < 1 / 2)
    (max_lt ha.2 hb.2))
  obtain ⟨hc0, hab⟩ := max_lt_iff.mp hc
  obtain ⟨hca, hcb⟩ := max_lt_iff.mp hab
  obtain ⟨d, hd, ht⟩ := quadratic_tails hs ha hb hc0 hca hcb
  obtain ⟨A, _, C, hC, bound⟩ := patch_tails hs hd
    (B := fun p ↦ powerWeight c c 100 p ^ 2) (fun _ ↦ sq_nonneg _) ht
  have hw := powerWeight_L2 hc' hc' 100
  have hm : Measurable (powerWeight c c 100) := by unfold powerWeight; fun_prop
  exact ⟨_, _, hm.norm.add measurable_const, hw.norm.add (memLp_const A),
    (hm.pow_const 2).add measurable_const, hw.integrable_sq.add (integrable_const C),
    fun p ↦ add_nonneg (sq_nonneg _) hC, bound⟩

theorem regular_hessian_integrable :
    Integrable (fun p ↦ jointHessian q (0, p)) unitLaw := by
  obtain ⟨_, _, _, _, _, hi, hn, bound⟩ := regular_envelopes hs ha hb
  exact bound.integrable hs hi hn

/-- Almost-sure quadratic expansion for the whole sample. All radii and
tolerances share one event, so the local shift may be chosen from the data. -/
theorem regular_expansion {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    (s : IIDSample P unitLaw) :
    ∀ᵐ ω ∂P, ∀ R : ℝ, 0 < R → ∀ ε : ℝ, 0 < ε → ∀ᶠ n : ℕ in atTop,
      ∀ h : ScoreSpace, ‖h‖ ≤ R / √(n : ℝ) →
        |(∑ i ∈ Finset.range n, residual q h (s.obs i ω)) -
          n * ⟪meanHessian q h, h⟫ / 2| ≤ ε := by
  obtain ⟨w, B, hw, hw', hm, hi, hn, bound⟩ := regular_envelopes hs ha hb
  obtain ⟨δ, _, hp, ht⟩ := exists_seq_strictAnti_tendsto (0 : ℝ)
  have H (j k : ℕ) := full_windows s hs hw hw' hm hi hn bound
    (bound.integrable hs hi hn) (show 0 < (j : ℝ) + 1 by positivity) (hp k)
  filter_upwards [ae_all_iff.mpr (fun j ↦ ae_all_iff.mpr (H j))] with ω hω R _ ε he
  obtain ⟨j, hj⟩ := exists_nat_gt R
  obtain ⟨k, hk⟩ := (ht.eventually_lt_const he).exists
  filter_upwards [hω j k] with n hN h hh
  exact (hN h (hh.trans (div_le_div_of_nonneg_right (by linarith : R ≤ (j : ℝ) + 1)
    (by positivity)))).trans hk.le

end Asymptotics.FKMLRegular
