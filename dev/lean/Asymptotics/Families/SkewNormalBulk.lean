module

public import Asymptotics.Families.SkewNormalChart
import Mathlib.Analysis.Real.Pi.Bounds

set_option linter.style.header false

/-! # The profiled Gaussian contribution to the skew-normal edge

The two elementary logarithm bounds squeeze the profiled gain at moving
trials. The upper bound also works for displacements of order n.

## Deviations

The deterministic hypotheses are convergence of the minimum and the
first two raw moments. The uniform bound only concerns the local chart.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.SkewNormalBulk
open HalfNormalSelectionRate SkewNormalChart

variable {b : ℝ}

theorem var_margin (hb : 0 < b) :
    b^2/8 < b^2 - (HalfNormalProfileRate.m (sqrt 2 * b))^2 := by
  unfold HalfNormalProfileRate.m
  rw [div_pow, mul_pow, sq_sqrt (by norm_num : 0 ≤ (2:ℝ)), sq_sqrt pi_pos.le,
    lt_sub_comm, div_lt_iff₀ pi_pos]
  nlinarith [mul_pos (sq_pos_of_pos hb) (show 0 < 7*π-16 by linarith [pi_gt_three])]

private theorem log_bounds {n X Y : ℝ} (hn : 0 ≤ n) (hx : 0 < X) (hy : 0 < Y) :
    n/2*(X-Y)/X ≤ n/2*(log X-log Y) ∧
    n/2*(log X-log Y) ≤ n/2*(X-Y)/Y := by
  have h := log_le_sub_one_of_pos (div_pos hx hy)
  have h' := log_le_sub_one_of_pos (div_pos hy hx)
  rw [log_div hx.ne' hy.ne'] at h
  rw [log_div hy.ne' hx.ne'] at h'
  rw [mul_div_assoc, mul_div_assoc]
  constructor
  · apply mul_le_mul_of_nonneg_left _ (by positivity)
    rw [sub_div, div_self hx.ne']
    linarith
  · apply mul_le_mul_of_nonneg_left _ (by positivity)
    rw [sub_div, div_self hy.ne']
    exact h

private theorem diff (hb : 0 < b) {n : ℕ} (hn : 0 < n) (m a u d : ℝ) :
    (n:ℝ)/2 * (rss a u m - rss a u (m+d/(n*c b))) =
      d*((a-m-d/(n*c b)/2)/c b) := by
  unfold rss
  field_simp [show (n:ℝ) ≠ 0 by positivity, (c_pos hb).ne']
  ring

variable {m a u d : ℕ → ℝ}

theorem gain_limit (hb : 0 < b) {N : ℕ → ℕ} (hN : Tendsto N atTop atTop)
    {D : ℝ} (hm : Tendsto m atTop (𝓝 0))
    (ha : Tendsto a atTop (𝓝 (HalfNormalProfileRate.m (sqrt 2 * b))))
    (hu : Tendsto u atTop (𝓝 (b ^ 2))) (hd : Tendsto d atTop (𝓝 D)) :
    Tendsto (fun j ↦ gain b (N j) (m j) (a j) (u j) (d j)) atTop (𝓝 D) := by
  have hc := c_pos hb
  have hB := sq_pos_of_pos hb
  have hδ := hd.div_atTop (((tendsto_natCast_atTop_atTop (R := ℝ)).comp hN).atTop_mul_const hc)
  have he : HalfNormalProfileRate.m (sqrt 2 * b) / c b = b^2 := by
    have hp : 0 < HalfNormalProfileRate.m (sqrt 2 * b) := by
      unfold HalfNormalProfileRate.m
      positivity
    unfold c
    field_simp
  have hR {l : ℕ → ℝ} (hl : Tendsto l atTop (𝓝 0)) :
      Tendsto (fun j ↦ rss (a j) (u j) (l j)) atTop (𝓝 (b ^ 2)) := by
    simpa [rss] using (hu.sub ((hl.const_mul 2).mul ha)).add (hl.pow 2)
  have hX := hR hm
  have hY := hR (show Tendsto (fun j ↦ m j + d j/(N j*c b)) atTop (𝓝 0) by
    simpa using hm.add hδ)
  have hZ := hd.mul (((ha.sub hm).sub (hδ.div_const 2)).div_const (c b))
  simp only [zero_div, sub_zero, he] at hZ
  have h₁ := hZ.div hX hB.ne'
  have h₂ := hZ.div hY hB.ne'
  rw [mul_div_cancel_right₀ _ hB.ne'] at h₁ h₂
  have hf : b^2/8 < b^2 := by linarith
  have h : ∀ᶠ j in atTop,
      let X := rss (a j) (u j) (m j)
      let Y := rss (a j) (u j) (m j + d j/(N j*c b))
      let Z := d j*((a j-m j-d j/(N j*c b)/2)/c b)
      Z/X ≤ gain b (N j) (m j) (a j) (u j) (d j) ∧
      gain b (N j) (m j) (a j) (u j) (d j) ≤ Z/Y := by
    filter_upwards [hX.eventually (lt_mem_nhds hf), hY.eventually (lt_mem_nhds hf),
      hN.eventually (eventually_gt_atTop 0)] with j hx hy hn
    dsimp only
    unfold gain
    rw [max_eq_right hx.le, max_eq_right hy.le, ← diff hb hn _ _ (u j)]
    exact log_bounds (by positivity) (lt_trans (by positivity) hx) (lt_trans (by positivity) hy)
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le' h₁ h₂
    (h.mono fun _ h ↦ h.1) (h.mono fun _ h ↦ h.2)

theorem gain_bound (hb : 0 < b) (hm : Tendsto m atTop (𝓝 0))
    (ha : Tendsto a atTop (𝓝 (HalfNormalProfileRate.m (sqrt 2 * b))))
    (hu : Tendsto u atTop (𝓝 (b ^ 2))) :
    ∀ᶠ n : ℕ in atTop, ∀ d : ℝ, d ≤ n/40 →
      gain b n (m n) (a n) (u n) d ≤ 11/10 * max d 0 := by
  have hB := sq_pos_of_pos hb
  have hc := c_pos hb
  have hX : Tendsto (fun j ↦ rss (a j) (u j) (m j)) atTop (𝓝 (b ^ 2)) := by
    simpa [rss] using (hu.sub ((hm.const_mul 2).mul ha)).add (hm.pow 2)
  have hA := (ha.sub hm).div_const (c b)
  rw [sub_zero, show HalfNormalProfileRate.m (sqrt 2 * b) / c b = b^2 by
    have hp : 0 < HalfNormalProfileRate.m (sqrt 2 * b) := by
      unfold HalfNormalProfileRate.m
      positivity
    unfold c
    field_simp] at hA
  filter_upwards [hX.eventually (lt_mem_nhds (show 99/100*b^2 < b^2 by linarith)),
    hA.eventually (gt_mem_nhds (show b^2 < 101/100*b^2 by linarith)),
    hA.eventually (lt_mem_nhds hB), eventually_gt_atTop 0] with n hXn ha' hp hn d hd
  have hn' : (0:ℝ) < n := by exact_mod_cast hn
  let X := rss (a n) (u n) (m n)
  let Y := rss (a n) (u n) (m n + d/(n*c b))
  have hx : 99/100*b^2 < X := hXn
  have hf : b^2/8 ≤ X := by linarith
  have hdif : (n:ℝ)/2 * (X-Y) = d*((a n-m n-d/(n*c b)/2)/c b) := diff hb hn _ _ _ _
  unfold gain
  rw [max_eq_right hf]
  change (n:ℝ)/2 * (log X - log (max (b^2/8) Y)) ≤ _
  rcases le_total d 0 with h | h
  · have hd' := div_nonpos_of_nonpos_of_nonneg h (by positivity : 0 ≤ (n:ℝ)*c b)
    have hpos : 0 < a n - m n := (div_pos_iff_of_pos_right hc).mp hp
    have hz : 0 ≤ (a n-m n-d/(n*c b)/2)/c b := div_nonneg (by linarith) hc.le
    have hle : X ≤ Y := by
      have he := hdif.trans_le (mul_nonpos_of_nonpos_of_nonneg h hz)
      exact sub_nonpos.mp (nonpos_of_mul_nonpos_right he (by positivity))
    rw [max_eq_right h, mul_zero]
    exact mul_nonpos_of_nonneg_of_nonpos (by positivity)
      (sub_nonpos.mpr (log_le_log (by linarith) (hle.trans (le_max_right _ _))))
  have he : (n:ℝ)/2*(X-Y) ≤ d*(101/100*b^2) := by
    rw [hdif]
    apply mul_le_mul_of_nonneg_left _ h
    apply le_trans _ ha'.le
    exact div_le_div_of_nonneg_right (sub_le_self _ (by positivity)) hc.le
  have hy : 93/100*b^2 ≤ Y := by
    have hle := he.trans (mul_le_mul_of_nonneg_right hd (by positivity))
    have : X-Y ≤ 101/2000*b^2 := by
      apply le_of_mul_le_mul_left _ hn'
      linarith only [hle]
    linarith
  rw [max_eq_right (by linarith : b^2/8 ≤ Y), max_eq_left h]
  have hy' : 0 < Y := by linarith
  refine (log_bounds hn'.le (by linarith : 0 < X) hy').2.trans ((div_le_iff₀ hy').mpr ?_)
  apply he.trans
  rw [mul_comm (11/10:ℝ), mul_assoc]
  exact mul_le_mul_of_nonneg_left (by linarith) h

end Asymptotics.SkewNormalBulk
