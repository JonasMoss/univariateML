module

public import Mathlib.Analysis.SpecialFunctions.Pow.Asymptotics

/-!
# Localization bounds for two-piece power kernels

A separated observation dominates the log peak as the width tends to zero.
These bounds apply pointwise across a family of shapes bounded below by a
positive number. No upper bound on the shapes is needed.
-/

@[expose] public section

open Filter Real Topology Set

namespace UnivariateML.SG3Localization

/-- In inverse-width coordinates the log peak minus a positive power
tends to minus infinity. -/
theorem log_peak_sub_power {N C d p : ℝ} (hd : 0 < d) (hp : 0 < p) :
    Tendsto (fun u : ℝ ↦ N * log u + C - (d * u) ^ p) atTop atBot := by
  have hd' : 0 < d ^ p := rpow_pos_of_pos hd _
  have hpower : Tendsto (fun u : ℝ ↦ (d ^ p / 2) * u ^ p) atTop atTop :=
    (tendsto_rpow_atTop hp).const_mul_atTop (by positivity)
  have hlog : Tendsto (fun u : ℝ ↦ log u / u ^ p) atTop (𝓝 0) :=
    (isLittleO_log_rpow_atTop hp).tendsto_div_nhds_zero
  have hratio : Tendsto (fun u : ℝ ↦ (N * log u + C) / u ^ p) atTop (𝓝 0) := by
    simpa only [add_div, mul_div_assoc, mul_zero, zero_add] using
      (hlog.const_mul N).add ((tendsto_rpow_atTop hp).const_div_atTop C)
  have hle : ∀ᶠ u : ℝ in atTop, N * log u + C - (d * u) ^ p ≤ -(d ^ p / 2 * u ^ p) := by
    filter_upwards [eventually_gt_atTop (0 : ℝ),
      hratio.eventually (gt_mem_nhds (show 0 < d ^ p / 2 by positivity))] with u hu hh
    have h := (div_lt_iff₀ (rpow_pos_of_pos hu p)).mp hh
    rw [mul_rpow hd.le hu.le]
    linarith
  exact tendsto_atBot_mono' atTop hle (tendsto_neg_atTop_atBot.comp hpower)

/-- If one observation remains at least distance `d` from the join,
a lower bound on shape alone gives a uniform power lower bound on its loss
when total width is small. -/
theorem separated_loss_lower {d u r w p₀ p : ℝ}
    (hd : 0 < d) (hu : 1 / d ≤ u) (hr : d ≤ |r|)
    (hw : 0 < w) (hw' : w ≤ 1) (hp₀ : 0 < p₀) (hp : p₀ ≤ p) :
    (d * u) ^ p₀ ≤ (|r| * u / w) ^ p := by
  have hdu : 1 ≤ d * u := by
    have := (div_le_iff₀ hd).mp hu
    simpa [mul_comm] using this
  have hu' : 0 ≤ u := (by positivity : 0 ≤ 1 / d).trans hu
  have hb : d * u ≤ |r| * u / w := by
    calc
      _ ≤ |r| * u := mul_le_mul_of_nonneg_right hr hu'
      _ ≤ _ := (le_div_iff₀ hw).mpr (by simpa only [mul_one] using ( 
        mul_le_mul_of_nonneg_left hw' (mul_nonneg (abs_nonneg r) hu')))
  exact (rpow_le_rpow_of_exponent_le hdu hp).trans
    (rpow_le_rpow (zero_le_one.trans hdu) hb (hp₀.trans_le hp).le)

/-- A nonconstant finite sample gives a fixed positive separation from
every candidate join, even for sequences of moving joins. -/
theorem separated_observation {n : ℕ} {x : Fin n → ℝ} (hx : ∃ i j, x i ≠ x j) :
    ∃ d > 0, ∀ c : ℝ, ∃ i, d ≤ |x i - c| := by
  obtain ⟨i, j, hij⟩ := hx
  refine ⟨|x i - x j| / 2, div_pos (abs_pos.mpr (sub_ne_zero.mpr hij)) (by norm_num), ?_⟩
  intro c
  by_contra! h
  have ht := abs_add_le (x i - c) (-(x j - c))
  rw [abs_neg, show x i - c + -(x j - c) = x i - x j by ring] at ht
  linarith [h i, h j]

/-- A joint collapse path with a separated residual has log likelihood
tending to minus infinity if the log peak has a uniform additive bound. -/
theorem collapse_excluded {ι : Type*} {l : Filter ι} {u f : ι → ℝ} {N C d p : ℝ}
    (hd : 0 < d) (hp : 0 < p) (hu : Tendsto u l atTop)
    (hbound : ∀ᶠ t in l, f t ≤ N * log (u t) + C - (d * u t) ^ p) :
    Tendsto f l atBot :=
  tendsto_atBot_mono' l hbound ((log_peak_sub_power hd hp).comp hu)

/-- Strict uniform containment makes a power loss vanish even with
moving residuals and a moving normalization. -/
theorem uniform_loss_inside {ι : Type*} {l : Filter ι} {r p : ι → ℝ} {a : ℝ}
    (ha : a < 1) (hr : Tendsto r l (𝓝 a)) (hp : Tendsto p l atTop)
    (hn : ∀ᶠ t in l, 0 ≤ r t) :
    Tendsto (fun t ↦ (r t) ^ (p t)) l (𝓝 0) := by
  obtain ⟨b, hb, hb₁⟩ := exists_between (max_lt zero_lt_one ha)
  have hb₀ := lt_of_le_of_lt (le_max_left 0 a) hb
  apply squeeze_zero' (hn.mono fun _ ht ↦ rpow_nonneg ht _) ?_
    ((tendsto_rpow_atTop_of_base_lt_one b (by linarith) hb₁).comp hp)
  · filter_upwards [hn, hp.eventually_ge_atTop 0,
      hr.eventually (gt_mem_nhds ((le_max_right 0 a).trans_lt hb))] with t ht ht₀ htb
    exact rpow_le_rpow ht htb.le ht₀

/-- A residual strictly outside the limiting uniform support contributes
a power loss tending to infinity. -/
theorem uniform_loss_outside {ι : Type*} {l : Filter ι} {r p : ι → ℝ} {a : ℝ}
    (ha : 1 < a) (hr : Tendsto r l (𝓝 a)) (hp : Tendsto p l atTop) :
    Tendsto (fun t ↦ (r t) ^ (p t)) l atTop := by
  obtain ⟨b, hb, hbₐ⟩ := exists_between ha
  apply tendsto_atTop_mono' l _ ((tendsto_rpow_atTop_of_base_gt_one b hb).comp hp)
  filter_upwards [hp.eventually_ge_atTop 0, hr.eventually (lt_mem_nhds hbₐ)] with t ht₀ htb
  exact rpow_le_rpow (zero_le_one.trans hb.le) htb.le ht₀

/-- The endpoint-only lower bound is strict at any pair of positive side
widths, even if one extreme coincides with the join. -/
theorem strict_extreme_power_bound {p A B m w a b : ℝ}
    (hp : 0 < p) (hm : 0 < m) (hA : m ≤ A) (hB : m ≤ B)
    (hw : w ∈ Ioo (0 : ℝ) 1) (ha : 0 ≤ a) (hb : 0 ≤ b)
    (hpos : 0 < w * a + (1 - w) * b) :
    m * (w*a + (1-w)*b)^p < A*a^p + B*b^p := by
  have hright {A B w a b : ℝ} (hA : m ≤ A) (hB : m ≤ B)
      (hw : w ∈ Ioo (0 : ℝ) 1) (ha : 0 ≤ a) (hb : 0 ≤ b)
      (hpos : 0 < w * a + (1 - w) * b) (hab : a ≤ b) :
      m*(w*a + (1-w)*b)^p < A*a^p+B*b^p := by
    have hle : w*a+(1-w)*b ≤ b := by
      nlinarith [mul_le_mul_of_nonneg_left hab hw.1.le]
    by_cases ha' : a = 0
    · subst a
      have hb' : 0 < b := hpos.trans_le hle
      have hlt : w*0+(1-w)*b < b := by nlinarith [mul_pos hw.1 hb']
      have h := mul_lt_mul_of_pos_left (rpow_lt_rpow hpos.le hlt hp) hm
      rw [zero_rpow hp.ne',mul_zero,zero_add]
      simpa [zero_rpow hp.ne'] using h.trans_le
        (mul_le_mul_of_nonneg_right hB (rpow_nonneg hb p))
    · have h := mul_le_mul_of_nonneg_left (rpow_le_rpow hpos.le hle hp.le) hm.le
      have h' := mul_le_mul_of_nonneg_right hB (rpow_nonneg hb p)
      have h'' := mul_pos (hm.trans_le hA) (rpow_pos_of_pos (lt_of_le_of_ne ha (Ne.symm ha')) p)
      linarith
  rcases le_total a b with hab | hba
  · exact hright hA hB hw ha hb hpos hab
  · have he : (1-w)*b + (1-(1-w))*a = w*a+(1-w)*b := by ring
    have hw' : 1-w ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [hw.2],by linarith [hw.1]⟩
    simpa only [he,add_comm (B*b^p)] using hright hB hA hw' hb ha (he.symm ▸ hpos) hba

/-- A positive superlevel under a power peak cap stays away from zero
inverse width. -/
theorem inverse_width_lower {n : ℕ} (hn : 0 < n) {g ε : ℝ} (hε : 0 < ε) :
    ∃ δ > 0, ∀ u ≥ 0, ε ≤ (u/g)^n → δ ≤ u := by
  have hc : Continuous (fun u : ℝ ↦ (u/g)^n) := by fun_prop
  have ht := hc.continuousAt (x := (0 : ℝ)) |>.tendsto
  rw [zero_div, zero_pow hn.ne'] at ht
  have h := ht.eventually (gt_mem_nhds hε)
  obtain ⟨δ,hδ,hb⟩ := Metric.mem_nhds_iff.mp h
  refine ⟨δ,hδ,?_⟩
  intro u hu hgt
  by_contra! hl
  have hm : u ∈ Metric.ball (0 : ℝ) δ := by
    rwa [Metric.mem_ball, Real.dist_eq, sub_zero, abs_of_nonneg hu]
  exact (hb hm).not_ge hgt

end UnivariateML.SG3Localization

end
