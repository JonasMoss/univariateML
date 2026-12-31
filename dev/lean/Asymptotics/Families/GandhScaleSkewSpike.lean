module

public import Asymptotics.Families.GandhScaleSkewCollapse
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Unbounded Tukey likelihood at a noncentral spike

Choose skew exp t and a scale whose ratio to skew tends to c. Set the
latent coordinate for the observation −c to −2t exp(−t). Its log density
grows by t up to a logarithmic cost. Observations above −c lose at most
t up to constants. Those below −c have bounded costs.

## Deviations

This is a constructive sufficient condition for divergence. The complementary
escape estimates treat equality of the two multiplicities.
-/

@[expose] public section

open Real Set Filter Topology UnivariateML GQuantile
open UnivariateML.Gandh UnivariateML.GandhTail UnivariateML.GandhSkew

namespace Asymptotics.GandhScaleSkew

noncomputable section

variable {n : ℕ} {h v y σ z r c : ℝ}

def point (t : ℝ) := -2 * (t * exp (-t))
def ratio (h c t : ℝ) := c / (W h (point t) * (1 - exp (-2*t)))

theorem point_mul (t : ℝ) : exp t * point t = -2*t := by
  rw [point, exp_neg]
  field_simp

theorem point_zero : Tendsto point atTop (𝓝 0) := by
  unfold point
  simpa using
    (Real.tendsto_pow_mul_exp_neg_atTop_nhds_zero 1).const_mul (-2)

theorem ratio_tends (h c : ℝ) : Tendsto (ratio h c) atTop (𝓝 c) := by
  have hw : Continuous (W h) := by unfold W; fun_prop
  have ht : Tendsto (fun t : ℝ ↦ exp (-2*t)) atTop (𝓝 0) := by
    simpa [Function.comp_def] using Real.tendsto_exp_neg_atTop_nhds_zero.comp
      (tendsto_id.const_mul_atTop (show (0:ℝ) < 2 by norm_num))
  have hh : Tendsto (fun t ↦ W h (point t)) atTop (𝓝 1) := by
    simpa [W, Function.comp_def] using (hw.tendsto 0).comp point_zero
  have hu := hh.mul (tendsto_const_nhds (x := (1:ℝ)) |>.sub ht)
  unfold ratio
  simpa [Pi.div_def] using (tendsto_const_nhds (x := c)).div hu (by norm_num)

theorem reaches_point (h c : ℝ) {t : ℝ} (ht : 0 < t) :
    F h (exp t) (exp t * ratio h c t) (point t) = -c := by
  have hf : 0 < 1 - exp (-2*t) := sub_pos.mpr (exp_lt_one_iff.mpr (by linarith))
  have he : ratio h c t * (W h (point t) * (1 - exp (-2*t))) = c :=
    div_mul_cancel₀ _ (mul_pos (wpos _ _) hf).ne'
  have ha := scaled_eq (r := ratio h c t) (z := point t) (h := h) (exp_pos t) rfl
  rw [point_mul] at ha
  linarith

private def allowance (h c y : ℝ) := (log (cap h (2*c) y) - log (c/2)) / h

private theorem bounded (hh : 0 < h) (hc : 0 < c) (hv : 1 ≤ v)
    (hl : c / 2 < r) (hu : r < 2 * c) (hz : F h v (v * r) z = y) :
    z^2/2 ≤ allowance h c y ∧ h * |z| ≤ h * allowance h c y + h := by
  have hr := (half_pos hc).trans hl
  obtain ⟨h1, h2⟩ := latent_bound hh hv hr hu.le hz
  have he := log_le_log (half_pos hc) hl.le
  unfold allowance
  rw [le_div_iff₀ hh, mul_div_cancel₀ _ hh.ne']
  constructor <;> linarith

theorem peak_cost (hh : 0 < h) (hc : 0 < c) :
    ∃ A : ℝ, ∀ᶠ t : ℝ in atTop,
      t - log t - A ≤ L h (-c) (exp t) (exp t * ratio h c t) := by
  let C := cap h (2*c) (-c) + 2*h*c
  have hC : 0 < C := by
    have he := cap_ge h (-c) (by positivity : 0 < 2*c)
    unfold C
    positivity
  refine ⟨allowance h c (-c) + log C, ?_⟩
  filter_upwards [eventually_gt_atTop (1:ℝ),
    (ratio_tends h c).eventually (lt_mem_nhds (half_lt_self hc)),
    (ratio_tends h c).eventually (gt_mem_nhds (by linarith : c < 2*c))] with t ht hl hu
  have ht' := one_pos.trans ht
  have hv := one_le_exp_iff.mpr ht'.le
  have hr := (half_pos hc).trans hl
  have hs := mul_pos (exp_pos t) hr
  have hz := reaches_point h c ht'
  have he := (bounded hh hc hv hl hu hz).1
  have hj : J h (exp t) (exp t * ratio h c t) (point t) ≤ C * t * exp (-t) := by
    rw [jacobian hz, point_mul]
    have htv : exp t * exp (-2*t) = exp (-t) := by rw [← exp_add]; congr 1; ring
    have hk := (cap_bound hh hv hr hu.le hz).trans (le_mul_of_one_le_right
      (le_trans zero_le_one (cap_ge _ _ (by positivity : 0 < 2*c))) ht.le)
    calc
      _ = (ratio h c t * W h (point t) + 2*h*c*t) * exp (-t) := by
        rw [show exp t * ratio h c t * W h (point t) * exp (-2*t) =
          ratio h c t * W h (point t) * (exp t * exp (-2*t)) by ring, htv]
        unfold point
        ring
      _ ≤ _ := mul_le_mul_of_nonneg_right (by unfold C; linarith) (exp_pos _).le
  have hg := log_le_log (jpos hh hs _ _) hj
  rw [log_mul (mul_pos hC ht').ne' (exp_pos _).ne', log_mul hC.ne' ht'.ne', log_exp] at hg
  rw [log_at hh hs hz]
  linarith

theorem distant_cost (hh : 0 < h) (hc : 0 < c) (hy : y < -c) :
    ∃ A : ℝ, ∀ᶠ t : ℝ in atTop, -A ≤ L h y (exp t) (exp t * ratio h c t) := by
  have hn : y < 0 := by linarith
  have hy' : c < |y| := by rw [abs_of_neg hn]; linarith
  have hw : Tendsto (fun t ↦ c * W h t) (𝓝[>] 0) (𝓝 c) := by
    have hcon : Continuous (fun t ↦ c * W h t) := by unfold W; fun_prop
    simpa [W] using (hcon.tendsto 0).mono_left nhdsWithin_le_nhds
  have ht : ∀ᶠ t : ℝ in 𝓝[>] 0, 0 < t := self_mem_nhdsWithin
  obtain ⟨d, hd, hd'⟩ := (ht.and (hw.eventually (gt_mem_nhds hy'))).exists
  let C := cap h (2*c) y * (1/d) + (h * allowance h c y + h) * |y|
  refine ⟨allowance h c y + log C, ?_⟩
  filter_upwards [eventually_gt_atTop (0:ℝ),
    (ratio_tends h c).eventually (lt_mem_nhds (half_lt_self hc)),
    (ratio_tends h c).eventually (gt_mem_nhds (by linarith : c < 2*c)),
    ((ratio_tends h c).mul_const (W h d)).eventually (gt_mem_nhds hd')] with t ht hl hu hr'
  let v := exp t
  let r := ratio h c t
  have hv : 0 < v := exp_pos _
  have hv' : 1 ≤ v := one_le_exp_iff.mpr ht.le
  have hr : 0 < r := (half_pos hc).trans hl
  have hs := mul_pos hv hr
  let z := Z h y v (v * r)
  have hz : F h v (v * r) z = y := evaluate hh hs _ _
  have h1 := gap hh hv hr hz hn hd hr'.le
  rw [abs_of_neg (neg_side hh hs hz hn)] at h1
  have he : v * exp (v*z) ≤ 1/d := by
    rw [le_div_iff₀ hd]
    have h2 := mul_le_mul_of_nonneg_right (add_one_le_exp (-(v*z))) (exp_pos (v*z)).le
    rw [← exp_add, neg_add_cancel, exp_zero] at h2
    linarith [mul_le_mul_of_nonneg_left h1.le (mul_pos hv (exp_pos (v*z))).le,
      exp_pos (v*z)]
  obtain ⟨h3, h4⟩ := bounded hh hc hv' hl hu hz
  have hj : J h v (v * r) z ≤ C := by
    rw [jacobian hz]
    unfold C
    have h5 : h*z*y ≤ h * |z| * |y| := by
      rw [mul_assoc, mul_assoc h, ← abs_mul]
      exact mul_le_mul_of_nonneg_left (le_abs_self _) hh.le
    have hcap := cap_bound hh hv' hr hu.le hz
    have hpos := mul_pos hr (wpos h z)
    linarith only [h5, mul_le_mul_of_nonneg_right h4 (abs_nonneg y),
      mul_le_mul hcap he (mul_pos hv (exp_pos _)).le (hpos.le.trans hcap)]
  have hg := log_le_log (jpos hh hs _ _) hj
  change _ ≤ L h y v (v * r)
  rw [log_at hh hs hz]
  linarith

theorem nearby_cost (hh : 0 < h) (hc : 0 < c) (y : ℝ) :
    ∃ A : ℝ, ∀ᶠ t : ℝ in atTop, -t - A ≤ L h y (exp t) (exp t * ratio h c t) := by
  refine ⟨allowance h c y + log (cost h (2*c) y), ?_⟩
  filter_upwards [eventually_gt_atTop (0:ℝ),
    Real.tendsto_exp_atTop.eventually (eventually_gt_atTop (-log (c/2))),
    (ratio_tends h c).eventually (lt_mem_nhds (half_lt_self hc)),
    (ratio_tends h c).eventually (gt_mem_nhds (by linarith : c < 2*c))] with t ht ht' hl hu
  have hv := one_le_exp_iff.mpr ht.le
  have hr := (half_pos hc).trans hl
  have hs := mul_pos (exp_pos t) hr
  let z := Z h y (exp t) (exp t * ratio h c t)
  have hz : F h (exp t) (exp t * ratio h c t) z = y := evaluate hh hs _ _
  have he := (bounded hh hc hv hl hu hz).1
  have hk : -(exp t) ≤ log (ratio h c t) := by
    linarith [log_le_log (half_pos hc) hl.le]
  have hj := log_le_log (jpos hh hs _ _) (cost_bound hh hv hr hu.le hk hz)
  rw [log_mul (exp_pos t).ne' (cost_pos hh (by positivity) y).ne', log_exp] at hj
  rw [log_at hh hs hz]
  linarith

theorem spike_cell (hh : 0 < h) (hc : 0 < c) (y : ℝ) :
    ∃ A : ℝ, ∀ᶠ t : ℝ in atTop,
      edge c y * t - log t - A ≤ L h y (exp t) (exp t * ratio h c t) := by
  rcases lt_trichotomy y (-c) with hy|hy|hy
  · obtain ⟨A, hA⟩ := distant_cost hh hc hy
    refine ⟨A, ?_⟩
    filter_upwards [hA, eventually_gt_atTop 1] with t ht ht'
    rw [edge, ite_eq_right hy.ne, ite_eq_right (not_lt.mpr hy.le)]
    linarith [Real.log_nonneg ht'.le]
  · subst y
    simpa [edge] using peak_cost hh hc
  obtain ⟨A, hA⟩ := nearby_cost hh hc y
  refine ⟨A, ?_⟩
  filter_upwards [hA, eventually_gt_atTop 1] with t ht ht'
  rw [edge, ite_eq_right hy.ne', ite_eq_left hy]
  linarith [Real.log_nonneg ht'.le]

theorem spike {x : Fin n → ℝ} (hn : 0 < n) (hh : 0 < h) (hc : 0 < c)
    (hp : 0 < ∑ i, edge c (x i)) : Diverges h x := by
  intro b
  choose A hA using fun i ↦ spike_cell hh hc (x i)
  have hn' : (0 : ℝ) < n := by positivity
  obtain ⟨t, h1, h2, h3⟩ := ((eventually_all.mpr hA).and
    (((ratio_tends h c).eventually (lt_mem_nhds hc)).and
    (linear_gain hp hn' (b + ∑ i, A i)))).exists
  refine ⟨exp t, exp t * ratio h c t, mul_pos (exp_pos _) h2, ?_⟩
  have he := Finset.sum_le_sum (s := Finset.univ) fun i _ ↦ h1 i
  simp only [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ,
    Fintype.card_fin, nsmul_eq_mul, ← Finset.sum_mul] at he
  exact lt_of_lt_of_le (by linarith) he

end
end Asymptotics.GandhScaleSkew
end
