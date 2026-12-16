module

public import Asymptotics.Families.EdgeMomentShift
public import Asymptotics.Families.EdgeMomentSlope

set_option linter.style.header false

/-! # Exclusion of small positive winning widths with fixed mean and shape

Moving to hard contact now changes the broad scale. Its cost is absorbed
by the width margin and the join slope on the left. On the right of the
first observation we enlarge the Lipschitz constant in the first-mark
comparison.

## Deviations

The deterministic comparison uses a lower join slope, an upper envelope
from the first observation and a small scale slope. The radius is uniform
over samples satisfying these bounds, for sufficiently large sample sizes.
-/

public section

open Set Real Filter Topology
namespace Asymptotics.ThinEdge

variable {L : ℝ → ℝ → ℝ} {φ G : ℝ → ℝ} {ρ c H v k K d e : ℝ}

private theorem mean_bulk_margin {n : ℕ} {x : Fin n → ℝ} {D A t Y u : ℝ}
    (hc : 0 < c) (hH : 0 < H) (hk : 0 < k) (hn : 0 < n)
    (henv : JoinEnvelope φ ρ G) (hcon : JoinControl c ρ K G x)
    (hjoin : JoinSlope φ k d x) (hscale : ScaleSlope φ (min (1 / 16) (k * H / 4)) e x)
    (hy : IsLeast (range fun i ↦ c * n * x i) Y) (ha : 0 ≤ A)
    (hD : |D / (n * c)| ≤ d) (hY : |Y / (n * c)| ≤ min d e)
    (ht : |t| ≤ min d e) (hu : |u| ≤ e)
    (hb : 1 / 2 ≤ exp t) (hb' : 1 / 2 ≤ exp u)
    (he : exp t = meanScale c H n D A) (hf : exp u = meanScale c H n Y 0) :
    (∑ i, broadGain φ (x i) (D / (n * c)) t) - A / 8 -
      (∑ i, broadGain φ (x i) (Y / (n * c)) u) + k / (2 * c) * max (Y - D) 0 ≤
      (K + k / (2 * c)) * max (D - Y) 0 := by
  have hs := mean_scale_shift (μ := k / (2 * c)) (ε := min (1 / 16) (k * H / 4))
    hn hc hH ha hb hb' he hf (by positivity)
    (by linarith [min_le_left (1 / 16 : ℝ) (k * H / 4)])
    (by rw [show k / (2 * c) * (c * H) = k * H / 2 by field_simp]
        linarith [min_le_right (1 / 16 : ℝ) (k * H / 4)])
  have hs' := (le_abs_self _).trans ((hscale _ _ _ (le_min_iff.mp hY).2
    (le_min_iff.mp ht).2 hu).trans hs)
  have hn' : 0 < (n : ℝ) := by positivity
  rcases le_total D Y with hd|hd
  · have hlo := hjoin _ _ _ hD (le_min_iff.mp hY).1 (le_min_iff.mp ht).1
      (div_le_div_of_nonneg_right hd (by positivity))
    rw [show k * n * (Y / (n * c) - D / (n * c)) =
      2 * (k / (2 * c)) * (Y - D) by field_simp] at hlo
    rw [max_eq_left (sub_nonneg.mpr hd), max_eq_right (sub_nonpos.mpr hd)]
    rw [abs_sub_comm, abs_of_nonneg (sub_nonneg.mpr hd)] at hs'
    linarith only [hlo, hs']
  · obtain ⟨i, hi⟩ := hy.1
    have hnon : 0 ≤ Y := hi ▸ mul_nonneg (mul_nonneg hc.le hn'.le) (hcon.1 i).le
    have hup := henv.bound hn hc hcon.1 hnon hb (hcon.2.2 Y hy) hcon.2.1 D
    rw [min_eq_right hd, max_eq_left (sub_nonneg.mpr hd)] at hup
    rw [max_eq_right (sub_nonpos.mpr hd), max_eq_left (sub_nonneg.mpr hd)]
    rw [abs_of_nonneg (sub_nonneg.mpr hd)] at hs'
    linarith only [hup, hs']

private theorem small_log_window {δ r : ℝ} (hd : 0 < δ) (hr : 0 < r) (B : ℝ) :
    ∀ᶠ n : ℕ in atTop, ∀ z : ℝ, |z| ≤ B →
      |z / sqrt n| ≤ r ∧ 1 / 2 ≤ exp (z / sqrt n) ∧ exp (z / sqrt n) ≤ 1 + δ := by
  have ht : Tendsto (fun n : ℕ ↦ B / sqrt n) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have hp := log_pos (show (1 : ℝ) < 2 by norm_num)
  have hq := log_pos (show 1 < 1 + δ by linarith)
  filter_upwards [ht.eventually (gt_mem_nhds (lt_min hr (lt_min hp hq)))] with n hn z hz
  have ha : |z / sqrt n| < min r (min (log 2) (log (1 + δ))) := by
    rw [abs_div, abs_of_nonneg (sqrt_nonneg _)]
    exact (div_le_div_of_nonneg_right hz (sqrt_nonneg _)).trans_lt hn
  obtain ⟨hr',hb⟩ := lt_min_iff.mp ha
  obtain ⟨hl,hu⟩ := lt_min_iff.mp hb
  refine ⟨hr'.le, ?_, ?_⟩
  · rw [one_div, ← exp_log (by norm_num : (0:ℝ) < 2), ← exp_neg, exp_le_exp]
    linarith [(abs_lt.mp hl).1]
  exact (le_log_iff_exp_le (by positivity)).mp ((le_abs_self _).trans hu.le)

theorem Family.mean_margin (h : Family L c v) (hH : 0 < H)
    (hpos : ∀ t > 0, 0 < L v t) (henv : JoinEnvelope φ ρ G)
    (hK : 0 < K) (hk : 0 < k) (hd : 0 < d) (he : 0 < e)
    (B : ℝ) (_hB : 0 < B) :
    ∃ δ > 0, ∀ᶠ n : ℕ in atTop, ∀ x : Fin n → ℝ,
      JoinControl c ρ K G x → JoinSlope φ k d x →
      ScaleSlope φ (min (1 / 16) (k * H / 4)) e x →
      ∀ D A r Y : ℝ, MomentExact (L v) φ c (meanScale c H) x D A r →
        IsLeast (range fun i ↦ c * n * x i) Y → |D| ≤ B → |r| ≤ B →
        |Y| ≤ B → A ≤ δ → A = 0 ∧ D = Y := by
  have hc := h.peak
  let μ := k / (2 * c)
  have hμ : 0 < μ := by unfold μ; positivity
  obtain ⟨δ, hδ, hgap⟩ := h.first_gap hpos (add_pos hK hμ) (B + B)
  have hde := lt_min hd he
  refine ⟨δ, hδ, ?_⟩
  filter_upwards [eventually_gt_atTop 0, mean_contact_near hc hH hde B,
    small_log_window hδ hde B] with n hn hnear hwin x hcon hjoin hscale D A r Y
    hm hy hD hr hY ha
  have hn' : 0 < (n : ℝ) := by positivity
  have hs : 0 < sqrt n := by positivity
  obtain ⟨hy', hb', hu⟩ := hnear Y hY
  obtain ⟨ht, hb, hbδ⟩ := hwin r hr
  let u := log (meanScale c H n Y 0)
  have hf : exp u = meanScale c H n Y 0 := exp_log (by linarith only [hb'])
  have hu' : 1 / 2 ≤ exp u := hb'.trans_eq hf.symm
  have hbulk := mean_bulk_margin hc hH hk hn henv hcon hjoin hscale hy hm.1.1
    (le_min_iff.mp (hnear D hD).1).1 hy' ht (le_min_iff.mp hu).2 hb hu' hm.2.1 hf
  have hz : Admissible (fun i ↦ c * n * x i) Y 0 :=
    ⟨le_rfl, fun _ i ↦ hy.2 (mem_range_self i)⟩
  have heq : sqrt n * u / sqrt n = u := mul_div_cancel_left₀ _ hs.ne'
  have hfit := hm.2.2 Y 0 (sqrt n * u) hz (by rw [heq, hf])
  unfold heldGain at hfit
  rw [heq, sampleGain_zero (h.zero _ h.shape)] at hfit
  rcases hm.1.1.eq_or_lt with ha₀|ha₀
  · refine ⟨ha₀.symm, ?_⟩
    obtain ⟨i, hi⟩ := hy.1
    have hle : D ≤ Y := (hm.1.2 ha₀.symm i).trans_eq hi
    rw [← ha₀, sampleGain_zero (h.zero _ h.shape)] at hfit
    rw [← ha₀, max_eq_left (sub_nonneg.mpr hle), max_eq_right (sub_nonpos.mpr hle)] at hbulk
    apply hle.eq_or_lt.resolve_right
    intro hlt
    have hp : 0 < k / (2 * c) * (Y - D) := mul_pos hμ (sub_pos.mpr hlt)
    linarith only [hbulk, hfit, hp]
  · have hM : D - Y ≤ B + B := by linarith [(abs_le.mp hD).2, (abs_le.mp hY).1]
    have hA := ha.trans (le_mul_of_one_le_right hδ.le (Nat.one_le_cast.mpr hn))
    have hbase := le_trans (le_add_of_nonneg_right
      (mul_nonneg hμ.le (le_max_right (Y - D) 0))) hbulk
    have hbad := (hgap hy (by simpa only [sub_self, abs_zero] using hδ : |v - v| < δ)
      (Or.inr ⟨hM, ha⟩) (exp_pos _) hbδ ha₀ hA hbase).2
    rw [sampleGain_zero (h.zero _ h.shape), sampleGain] at hbad
    rw [sampleGain] at hfit
    exfalso
    linarith only [ha₀, hfit, hbad]

end Asymptotics.ThinEdge
