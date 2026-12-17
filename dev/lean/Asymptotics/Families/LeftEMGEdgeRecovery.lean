module

public import Asymptotics.Families.LeftEMGEdge
import Asymptotics.Basic.SmoothingGap
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

/-!
# Translated exponential truth in the EMG closure

Write M for the sample minimum, c for the true rate, and N for the sample size.
Use m = c (mean − M), x = N c (μ + λ σ² − M), t = N c σ and a = λ / c.
The Gaussian penalty in these coordinates is independent of a. The exact
bulk profile is trapped between two linear terms up to a quadratic cost.

## Deviations

These are finite-sample identities and pathwise transfer results. The joint
limit of the minimum, regular score, and winning edge coordinates and the
global localization of the fit remain separate inputs.
-/

@[expose] public section
open Real Set Filter Topology
namespace Asymptotics.LeftEMGEdgeRecovery

noncomputable def bulk (u s a : ℝ) : ℝ := log a - a * u - (a * s) ^ 2 / 2

noncomputable def rate (u s : ℝ) : ℝ := 2 / (u + sqrt (u ^ 2 + 4 * s ^ 2))

theorem rate_pos {u : ℝ} (hu : 0 < u) (s : ℝ) : 0 < rate u s := by
  unfold rate
  positivity

theorem rate_score {u : ℝ} (hu : 0 < u) (s : ℝ) :
    rate u s * (u + rate u s * s ^ 2) = 1 := by
  have h : 0 < u + sqrt (u ^ 2 + 4 * s ^ 2) := by positivity
  unfold rate
  field_simp
  nlinarith only [sq_sqrt (show 0 ≤ u ^ 2 + 4 * s ^ 2 by positivity)]

@[simp] theorem rate_zero {u : ℝ} (hu : 0 < u) : rate u 0 = u⁻¹ := by
  apply eq_inv_of_mul_eq_one_left
  simpa using rate_score hu 0

theorem bulk_lt {u s a : ℝ} (hu : 0 < u) (ha : 0 < a) (hne : a ≠ rate u s) :
    bulk u s a < bulk u s (rate u s) := by
  let b := rate u s
  have hb : 0 < b := rate_pos hu s
  have hlog := log_lt_sub_one_of_pos (div_pos ha hb) (show a / b ≠ 1 by
    rwa [Ne, div_eq_one_iff_eq hb.ne'])
  rw [log_div ha.ne' hb.ne', div_eq_mul_inv,
    ← eq_inv_of_mul_eq_one_right (show b * (u + b * s ^ 2) = 1 from rate_score hu s)] at hlog
  change bulk u s a < bulk u s b
  unfold bulk
  nlinarith only [hlog, rate_score hu s, sq_nonneg ((a - b) * s)]

theorem bulk_max {u : ℝ} (hu : 0 < u) (s : ℝ) :
    IsMaxOn (bulk u s) (Ioi 0) (rate u s) := by
  intro a ha
  rcases eq_or_ne a (rate u s) with h|h
  · exact le_of_eq (congrArg _ h)
  exact (bulk_lt hu ha h).le

/-- Rate-profiled gain against the hard fit, before the Gaussian penalty. -/
noncomputable def gain (N m x t : ℝ) : ℝ :=
  N * (bulk (m - x / N) (t / N) (rate (m - x / N) (t / N)) - bulk m 0 m⁻¹)

theorem gain_le {N m x t : ℝ} (hN : 0 < N) (hm : 0 < m) (hu : 0 < m - x / N) :
    gain N m x t ≤ (m - x / N)⁻¹ * x := by
  let u := m - x / N
  let a := rate u (t / N)
  have ha : 0 < a := rate_pos hu _
  have h1 : bulk u (t / N) a ≤ bulk u 0 u⁻¹ := by
    have h := bulk_max hu 0 (mem_Ioi.mpr ha)
    rw [rate_zero hu] at h
    exact le_trans (show bulk u (t / N) a ≤ bulk u 0 a by
      unfold bulk
      nlinarith only [sq_nonneg (a * (t / N))]) h
  have h2 := bulk_max hm 0 (mem_Ioi.mpr (inv_pos.mpr hu))
  rw [rate_zero hm] at h2
  apply (mul_le_mul_of_nonneg_left (sub_le_sub h1 h2) hN.le).trans
  change N * (bulk (m - x / N) 0 (m - x / N)⁻¹ - bulk m 0 (m - x / N)⁻¹) ≤ _
  unfold bulk
  apply le_of_eq
  field_simp
  ring

theorem gain_ge {N m x t : ℝ} (hN : 0 < N) (hm : 0 < m) (hu : 0 < m - x / N) :
    m⁻¹ * x - (m⁻¹ * t) ^ 2 / (2 * N) ≤ gain N m x t := by
  have h := bulk_max hu (t / N) (mem_Ioi.mpr (inv_pos.mpr hm))
  refine le_trans ?_ (mul_le_mul_of_nonneg_left (sub_le_sub h (le_refl (bulk m 0 m⁻¹))) hN.le)
  unfold bulk
  apply le_of_eq
  field_simp
  ring

variable {ι : Type*} {F : Filter ι} {N m x t : ι → ℝ} {D A : ℝ}

theorem gap_limit (hN : Tendsto N F atTop) (hm : Tendsto m F (𝓝 1))
    (hx : Tendsto x F (𝓝 D)) :
    Tendsto (fun i ↦ m i - x i / N i) F (𝓝 1) := by
  simpa using hm.sub (hx.div_atTop hN)

theorem gain_limit (hN : Tendsto N F atTop) (hm : Tendsto m F (𝓝 1))
    (hx : Tendsto x F (𝓝 D)) (ht : Tendsto t F (𝓝 A)) :
    Tendsto (fun i ↦ gain (N i) (m i) (x i) (t i)) F (𝓝 D) := by
  have hu := gap_limit hN hm hx
  have hpos := ((hN.eventually (eventually_gt_atTop 0)).and
    (hm.eventually (Ioi_mem_nhds zero_lt_one))).and (hu.eventually (Ioi_mem_nhds zero_lt_one))
  have h1 := hm.inv₀ one_ne_zero
  have h2 := (((h1.mul ht).pow 2).div_atTop (hN.const_mul_atTop (by norm_num : (0 : ℝ) < 2)))
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le'
    (show Tendsto _ F (𝓝 D) by simpa using (h1.mul hx).sub h2)
    (show Tendsto _ F (𝓝 D) by simpa using (hu.inv₀ one_ne_zero).mul hx)
  · exact hpos.mono fun _ h ↦ gain_ge h.1.1 h.1.2 h.2
  · exact hpos.mono fun _ h ↦ gain_le h.1.1 h.1.2 h.2

/-- The location displacement relative to the minimum in physical coordinates,
multiplied by N c. -/
noncomputable def offset (N m x t : ℝ) : ℝ :=
  x - rate (m - x / N) (t / N) * t ^ 2 / N

theorem scaled_score {N m x t : ℝ} (hN : 0 < N) (hu : 0 < m - x / N) :
    sqrt N * (rate (m - x / N) (t / N) - 1) =
      rate (m - x / N) (t / N) * (sqrt N * (1 - m) + offset N m x t / sqrt N) := by
  let a := rate (m - x / N) (t / N)
  have he : a - 1 = a * ((1 - m) + offset N m x t / N) := by
    have h : a * (m - x / N + a * (t / N) ^ 2) = 1 := rate_score hu _
    change a - 1 = a * ((1 - m) + (x - a * t ^ 2 / N) / N)
    rw [show a - 1 = a - a * (m - x / N + a * (t / N) ^ 2) by rw [h]]
    ring
  rw [he]
  have hr : sqrt N / N = (sqrt N)⁻¹ := by
    field_simp
    exact sq_sqrt hN.le
  rw [show sqrt N * (a * ((1 - m) + offset N m x t / N)) =
      a * (sqrt N * (1 - m) + offset N m x t * (sqrt N / N)) by ring, hr, ← div_eq_mul_inv]

theorem rate_limit (hN : Tendsto N F atTop) (hm : Tendsto m F (𝓝 1))
    (hx : Tendsto x F (𝓝 D)) (ht : Tendsto t F (𝓝 A)) :
    Tendsto (fun i ↦ rate (m i - x i / N i) (t i / N i)) F (𝓝 1) := by
  have hu := gap_limit hN hm hx
  have hs := ht.div_atTop hN
  have hd := hu.add (((hu.pow 2).add ((hs.pow 2).const_mul 4)).sqrt)
  unfold rate
  convert (tendsto_const_nhds (x:=(2 : ℝ))).div hd (by norm_num) using 2
  norm_num

theorem mean_score_limit {y : ι → ℝ} {E Z : ℝ}
    (hN : Tendsto N F atTop) (hy : Tendsto y F (𝓝 E))
    (hz : Tendsto (fun i ↦ sqrt (N i) * (1 - (m i + y i / N i))) F (𝓝 Z)) :
    Tendsto (fun i ↦ sqrt (N i) * (1 - m i)) F (𝓝 Z) := by
  have hS := tendsto_sqrt_atTop.comp hN
  have h := hz.add (hy.div_atTop hS)
  rw [add_zero] at h
  refine h.congr' ?_
  filter_upwards [hN.eventually (eventually_gt_atTop 0)] with i hi
  simp only [Function.comp_apply]
  field_simp
  rw [sq_sqrt hi.le]
  ring

/-- Given the first depth y and the fitted edge coordinates, the physical
location shares the shifted-edge limit. The rate shares the centered negative
sample-mean fluctuation Z. Both statements include t = 0. -/
theorem recovery_limit {y : ι → ℝ} {E Z : ℝ}
    (hN : Tendsto N F atTop) (hm : Tendsto m F (𝓝 1))
    (hy : Tendsto y F (𝓝 E)) (hx : Tendsto x F (𝓝 D)) (ht : Tendsto t F (𝓝 A))
    (hz : Tendsto (fun i ↦ sqrt (N i) * (1 - (m i + y i / N i))) F (𝓝 Z)) :
    Tendsto (fun i ↦ (y i + offset (N i) (m i) (x i) (t i), t i,
      sqrt (N i) * (rate (m i - x i / N i) (t i / N i) - 1), y i)) F (𝓝 (E + D, A, Z, E)) := by
  have hR := rate_limit hN hm hx ht
  have hO : Tendsto (fun i ↦ offset (N i) (m i) (x i) (t i)) F (𝓝 D) := by
    simpa [offset] using hx.sub ((hR.mul (ht.pow 2)).div_atTop hN)
  have hS := tendsto_sqrt_atTop.comp hN
  have hZ := mean_score_limit hN hy hz
  have hL := hR.mul (hZ.add (hO.div_atTop hS))
  rw [add_zero, one_mul] at hL
  refine (hy.add hO).prodMk_nhds (ht.prodMk_nhds ((hL.congr' ?_).prodMk_nhds hy))
  filter_upwards [hN.eventually (eventually_gt_atTop 0),
    (gap_limit hN hm hx).eventually (Ioi_mem_nhds zero_lt_one)] with i hi hu
  exact (scaled_score hi hu).symm

open LeftEMGEdge EMGRegular UnivariateML.SkewLSGaussian

/-- The exact likelihood separates the normalized exponential-rate profile
from the Gaussian penalties evaluated at the sample depths above M. -/
theorem sample_bulk {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) {c M m a x t : ℝ}
    (hc : 0 < c) (ha : 0 < a) (ht : 0 < t)
    (hm : (∑ i, c * (y i - M)) = (n : ℝ) * m) :
    (∑ i, logDensity (y i) (edgeParam M (c * a) (x - a * t ^ 2 / n) t ((n : ℝ) * c))) =
      (n : ℝ) * (log c + bulk (m - x / n) (t / n) a) +
      ∑ i, log (Φ (((n : ℝ) * c * (y i - M) - x) / t)) := by
  have hn' : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have he (i : Fin n) :
      logDensity (y i) (edgeParam M (c * a) (x - a * t ^ 2 / n) t ((n : ℝ) * c)) =
      (log c + bulk (-x / n) (t / n) a) - a * (c * (y i - M)) +
      log (Φ (((n : ℝ) * c * (y i - M) - x) / t)) := by
    rw [edge_split (mul_pos hc ha) ht (mul_pos hn' hc), log_mul hc.ne' ha.ne']
    have hz : ((n : ℝ) * c * (y i - M) - (x - a * t ^ 2 / n)) / t - c * a * t / ((n : ℝ) * c) =
        ((n : ℝ) * c * (y i - M) - x) / t := by
      field_simp
      ring
    rw [hz]
    unfold bulk
    field_simp
    ring
  simp_rw [he]
  rw [Finset.sum_add_distrib, Finset.sum_sub_distrib, Finset.sum_const,
    Finset.card_univ, Fintype.card_fin, nsmul_eq_mul, ← Finset.mul_sum, hm]
  unfold bulk
  ring

theorem sample_profile {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) {c M m x t : ℝ}
    (hc : 0 < c) (ht : 0 < t) (hu : 0 < m - x / n)
    (hm : (∑ i, c * (y i - M)) = (n : ℝ) * m) :
    (∑ i, logDensity (y i) (edgeParam M (c * rate (m - x / n) (t / n))
      (offset n m x t) t ((n : ℝ) * c))) - n * (log c + bulk m 0 m⁻¹) =
      gain n m x t + ∑ i, log (Φ (((n : ℝ) * c * (y i - M) - x) / t)) := by
  unfold offset
  rw [sample_bulk hn y hc (rate_pos hu _) ht hm]
  unfold gain
  ring

/-- At fixed edge coordinates (x,t), every other positive rate loses strictly. -/
theorem sample_profile_strict {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) {c M m x t a : ℝ}
    (hc : 0 < c) (ht : 0 < t) (hu : 0 < m - x / n)
    (hm : (∑ i, c * (y i - M)) = (n : ℝ) * m)
    (ha : 0 < a) (hne : a ≠ rate (m - x / n) (t / n)) :
    (∑ i, logDensity (y i) (edgeParam M (c * a) (x - a * t ^ 2 / n) t ((n : ℝ) * c))) <
    ∑ i, logDensity (y i) (edgeParam M (c * rate (m - x / n) (t / n))
      (offset n m x t) t ((n : ℝ) * c)) := by
  unfold offset
  rw [sample_bulk hn y hc ha ht hm, sample_bulk hn y hc (rate_pos hu _) ht hm]
  exact add_lt_add_left (mul_lt_mul_of_pos_left
    (add_lt_add_right (bulk_lt hu ha hne) _) (Nat.cast_pos.mpr hn)) _

/-- Formula for a translated exponential with endpoint L at or below the minimum.
The same identity at L = e and a = 1 gives the likelihood at the true parameter. -/
theorem sharp_sample {n : ℕ} (y : Fin n → ℝ) {c M m a : ℝ} (L : ℝ)
    (hc : 0 < c) (ha : 0 < a) (hm : (∑ i, c * (y i - M)) = (n : ℝ) * m) :
    (∑ i, (log (c * a) - c * a * (y i - L))) =
      (n : ℝ) * (log c + bulk m 0 a + c * a * (L - M)) := by
  have he (i : Fin n) : log (c * a) - c * a * (y i - L) =
      log c + log a + c * a * (L - M) - a * (c * (y i - M)) := by
    rw [log_mul hc.ne' ha.ne']
    ring
  simp_rw [he]
  rw [Finset.sum_sub_distrib, Finset.sum_const, Finset.card_univ, Fintype.card_fin,
      nsmul_eq_mul, ← Finset.mul_sum, hm]
  unfold bulk
  ring

/-- Unique hard maximizer, assuming feasible endpoints are L ≤ M. -/
theorem sharp_max {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) {c M m a L : ℝ}
    (hc : 0 < c) (hu : 0 < m) (hm : (∑ i, c * (y i - M)) = (n : ℝ) * m)
    (ha : 0 < a) (hL : L ≤ M) :
    (∑ i, (log (c * a) - c * a * (y i - L))) ≤ n * (log c + bulk m 0 m⁻¹) ∧
    ((∑ i, (log (c * a) - c * a * (y i - L))) = n * (log c + bulk m 0 m⁻¹) ↔
      L = M ∧ a = m⁻¹) := by
  rw [sharp_sample y L hc ha hm]
  have h := bulk_max hu 0 (mem_Ioi.mpr ha)
  rw [rate_zero hu] at h
  change bulk m 0 a ≤ bulk m 0 m⁻¹ at h
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have hs := mul_nonpos_of_nonneg_of_nonpos (mul_pos hc ha).le (sub_nonpos.mpr hL)
  refine ⟨mul_le_mul_of_nonneg_left (by linarith) hN.le, ?_⟩
  rw [mul_right_inj' hN.ne']
  constructor
  · intro he
    constructor
    · by_contra hne
      have hlt := mul_neg_of_pos_of_neg (mul_pos hc ha) (sub_neg.mpr (lt_of_le_of_ne hL hne))
      linarith
    · by_contra hne
      have hlt := bulk_lt (s:=0) hu ha (by rwa [rate_zero hu])
      rw [rate_zero hu] at hlt
      linarith
  · rintro ⟨rfl, rfl⟩
    ring

/-- Exact log likelihood decomposition for any fitted value V. -/
theorem truth_gain {n : ℕ} (y : Fin n → ℝ) {c M m : ℝ} (e V : ℝ)
    (hc : 0 < c) (hm : (∑ i, c * (y i - M)) = (n : ℝ) * m) :
    V - (∑ i, (log c - c * (y i - e))) =
      (V - n * (log c + bulk m 0 m⁻¹)) + n * c * (M - e) +
      n * (bulk m 0 m⁻¹ - bulk m 0 1) := by
  have h := sharp_sample y e hc zero_lt_one hm
  simp only [mul_one] at h
  rw [h]
  ring

private theorem sharp_error {N m : ℝ} (hN : 0 < N) (hm : 0 < m) (hd : |1 - m| < 1) :
    |N * (bulk m 0 m⁻¹ - bulk m 0 1) - (sqrt N * (1 - m)) ^ 2 / 2| ≤
      (sqrt N * (1 - m)) ^ 2 * |1 - m| / (1 - |1 - m|) := by
  have h := abs_log_sub_add_sum_range_le hd 2
  norm_num [Finset.sum_range_succ] at h
  rw [mul_pow, sq_sqrt hN.le]
  have he : N * (bulk m 0 m⁻¹ - bulk m 0 1) - N * (1 - m) ^ 2 / 2 =
      -(N * (1 - m + (1 - m) ^ 2 / 2 + log m)) := by
    unfold bulk
    rw [log_inv, log_one, inv_mul_cancel₀ hm.ne']
    ring
  rw [he, abs_neg, abs_mul, abs_of_pos hN]
  apply (mul_le_mul_of_nonneg_left h hN.le).trans
  rw [pow_succ, sq_abs]
  exact le_of_eq (by ring)

/-- Twice the maximized gain over the fully specified truth splits into twice
the gain over hard, twice the first depth, and the squared regular score. -/
theorem likelihood_ratio_limit {y g : ι → ℝ} {E Z G : ℝ}
    (hN : Tendsto N F atTop) (hm : Tendsto m F (𝓝 1))
    (hy : Tendsto y F (𝓝 E)) (hg : Tendsto g F (𝓝 G))
    (hz : Tendsto (fun i ↦ sqrt (N i) * (1 - (m i + y i / N i))) F (𝓝 Z)) :
    Tendsto (fun i ↦ 2 * (g i + y i + N i * (bulk (m i) 0 (m i)⁻¹ - bulk (m i) 0 1)))
      F (𝓝 (2 * G + 2 * E + Z ^ 2)) := by
  have hZ := (mean_score_limit hN hy hz).pow 2
  have hd : Tendsto (fun i ↦ |1 - m i|) F (𝓝 0) := by
    simpa using (hm.const_sub 1).abs
  have hB := (hZ.mul hd).div (hd.const_sub 1) (by norm_num)
  rw [mul_zero, zero_div] at hB
  have hR : Tendsto (fun i ↦ N i * (bulk (m i) 0 (m i)⁻¹ - bulk (m i) 0 1) -
      (sqrt (N i) * (1 - m i)) ^ 2 / 2) F (𝓝 0) := by
    rw [tendsto_zero_iff_norm_tendsto_zero]
    apply squeeze_zero' (Eventually.of_forall fun _ ↦ norm_nonneg _) ?_ hB
    filter_upwards [hN.eventually (eventually_gt_atTop 0),
      hm.eventually (Ioi_mem_nhds zero_lt_one), hd.eventually (Iio_mem_nhds zero_lt_one)]
      with i hi hu hv
    rw [Real.norm_eq_abs]
    exact sharp_error hi hu hv
  have h := ((hg.add hy).add (hR.add (hZ.div_const 2))).const_mul 2
  rw [show 2 * (G + E + (0 + Z ^ 2 / 2)) = 2 * G + 2 * E + Z ^ 2 by ring] at h
  exact h.congr fun i ↦ by simp only [sub_add_cancel]

/-- One binding observation bounds the contrast of any smooth trial against
the best sharp fit, even when the shifted edge is beyond the sample mean. -/
theorem sample_bound {n : ℕ} (hn : 0 < n) (y : Fin n → ℝ) {c M m a x t : ℝ}
    (hc : 0 < c) (ha : 0 < a) (ht : 0 < t)
    (hu : 0 < m) (hm : (∑ i, c * (y i - M)) = (n : ℝ) * m) (hM : ∃ j, y j = M) :
    (∑ i, logDensity (y i) (edgeParam M (c * a) (x - a * t ^ 2 / n) t ((n : ℝ) * c))) -
      n * (log c + bulk m 0 m⁻¹) ≤ a * x + log (Φ (-x / t)) := by
  obtain ⟨j, hj⟩ := hM
  have hN : 0 < (n : ℝ) := Nat.cast_pos.mpr hn
  have h := bulk_max hu 0 (mem_Ioi.mpr ha)
  rw [rate_zero hu] at h
  change bulk m 0 a ≤ bulk m 0 m⁻¹ at h
  have hB : (n : ℝ) * (log c + bulk (m - x / n) (t / n) a) -
      n * (log c + bulk m 0 m⁻¹) ≤ a * x := by
    have h1 : bulk (m - x / n) (t / n) a ≤ bulk m 0 a + a * x / n := by
      unfold bulk
      rw [mul_div_assoc]
      nlinarith only [sq_nonneg (a * (t / n))]
    have h2 := mul_le_mul_of_nonneg_left (h1.trans (add_le_add_left h _)) hN.le
    rw [mul_add, mul_div_cancel₀ _ hN.ne'] at h2
    linarith
  let P (i : Fin n) := -log (Φ (((n : ℝ) * c * (y i - M) - x) / t))
  have hP (i : Fin n) : 0 ≤ P i :=
    neg_nonneg.mpr (log_nonpos (cdf_pos _).le (cdf_lt_one _).le)
  have hL := Finset.single_le_sum (fun i _ ↦ hP i) (Finset.mem_univ j)
  simp only [P, hj, sub_self, mul_zero, zero_sub, Finset.sum_neg_distrib] at hL
  rw [sample_bulk hn y hc ha ht hm]
  linarith only [hB, hL]

/-- A uniform width gap for all raw EMG trials whose fitted rate is at most b
times the true rate. No lower bound on the rate or window for x is needed. -/
theorem sample_width_gap {b : ℝ} (hb : 0 < b) :
    ∃ ε : ℝ, 0 < ε ∧ ∀ {n : ℕ}, 0 < n → ∀ (y : Fin n → ℝ) {c M m a x t : ℝ},
      0 < c → 0 < a → a ≤ b → 0 < t → t < ε →
      0 < m → (∑ i, c * (y i - M)) = (n : ℝ) * m → (∃ j, y j = M) →
      (∑ i, logDensity (y i) (edgeParam M (c * a) (x - a * t ^ 2 / n) t ((n : ℝ) * c))) <
        n * (log c + bulk m 0 m⁻¹) := by
  have hp (z : ℝ) : log (Φ z) < 0 := log_neg (cdf_pos z) (cdf_lt_one z)
  obtain ⟨r, hr, hlin⟩ := SmoothingGap.linear_of_convex
    (ψ:=fun z ↦ -log (Φ z)) (neg_pos.mpr (hp 0))
    (neg_lt_neg (log_lt_log (cdf_pos _) (cdf_strictMono zero_lt_one)))
    cdf_strictLogConcave.concaveOn.neg
  refine ⟨r / b, div_pos hr hb, ?_⟩
  intro n hn y c M m a x t hc ha hab ht hε hu hm hM
  apply sub_neg.mp
  refine lt_of_le_of_lt (sample_bound hn y hc ha ht hu hm hM) ?_
  rcases le_or_gt x 0 with hx|hx
  · exact add_neg_of_nonpos_of_neg (mul_nonpos_of_nonneg_of_nonpos ha.le hx) (hp _)
  have h1 : a * t < r := (mul_le_mul_of_nonneg_right hab ht.le).trans_lt
    (by rw [mul_comm]; exact (lt_div_iff₀ hb).mp hε)
  have h2 := mul_lt_mul_of_pos_right h1 (div_pos hx ht)
  rw [mul_assoc, mul_div_cancel₀ _ ht.ne'] at h2
  rw [neg_div]
  linarith only [h2.trans_le (hlin _ (div_pos hx ht).le)]

/-- The physical EMG parameter vector, including the hard branch at x = t = 0. -/
noncomputable def fitted (N c M m x t : ℝ) : Parameter :=
  edgeParam M (c * rate (m - x / N) (t / N)) (offset N m x t) t (N * c)

/-- Recovery in the original parameterization for any true rate and endpoint. -/
theorem physical_limit {c e E Z : ℝ} {M : ι → ℝ}
    (hc : 0 < c) (hN : Tendsto N F atTop) (hm : Tendsto m F (𝓝 1))
    (hy : Tendsto (fun i ↦ N i * c * (M i - e)) F (𝓝 E))
    (hx : Tendsto x F (𝓝 D)) (ht : Tendsto t F (𝓝 A))
    (hz : Tendsto (fun i ↦ sqrt (N i) * (1 - (m i + c * (M i - e)))) F (𝓝 Z)) :
    Tendsto (fun i ↦
      let p := fitted (N i) c (M i) (m i) (x i) (t i)
      (N i * c * (p 0 - e), N i * c * p 1,
        sqrt (N i) * (p 2 / c - 1), N i * c * (M i - e))) F (𝓝 (E + D, A, Z, E)) := by
  refine (recovery_limit hN hm hy hx ht (Z:=Z) (hz.congr' ?_)).congr' ?_
  · filter_upwards [hN.eventually (eventually_gt_atTop 0)] with i hi
    field_simp
  · filter_upwards [hN.eventually (eventually_gt_atTop 0)] with i hi
    change (_, _, _, _) = (N i * c * (M i + offset (N i) (m i) (x i) (t i) / (N i * c) - e),
      N i * c * (t i / (N i * c)),
      sqrt (N i) * (c * rate (m i - x i / N i) (t i / N i) / c - 1), N i * c * (M i - e))
    simp only [Prod.mk.injEq]
    refine ⟨?_, ?_, ?_, trivial⟩
    · field_simp
      ring
    · field_simp
    · field_simp

#print axioms sharp_max
#print axioms physical_limit
#print axioms sample_width_gap
#print axioms sample_profile_strict
#print axioms sample_profile
#print axioms recovery_limit
#print axioms gain_limit
#print axioms likelihood_ratio_limit
end Asymptotics.LeftEMGEdgeRecovery
