module

public import Asymptotics.Uniform.GammaLocal
public import Asymptotics.Uniform.GammaMean
public import Asymptotics.Uniform.LRExpFamily
import Mathlib.Tactic

set_option linter.style.header false

/-! # The uniform likelihood ratio cutoff for the shape of a gamma sample

The shape and the scale are both unknown and the truth can be any pair of positive numbers.

* `tendsto_stat_shape`: along every sequence of truths, `P (D > c)` tends to the `χ²₁` tail at `c`.
* `chiCutoff`: the upper `0.05` quantile of `χ²₁`. `chiSquare_chiCutoff` shows that it is a positive
  number with tail probability exactly `0.05`.
* `valid_shape`: this quantile is a uniformly valid cutoff at level `0.05`.
* `cStar_shape`: it is the sharp uniform cutoff.

This is Step 4 of `dev/research/uniform-wilks/gamma.md`.

## Deviations

The chapter expands the likelihood on a compact set of local shapes and uses concavity outside it.
Here the loss of the shape likelihood is compared with `h (α / α̂)` directly, which needs no
compact set.
-/

public section

open Filter Set MeasureTheory ProbabilityTheory Topology UnivariateML.Gamma
open scoped ENNReal NNReal

namespace Asymptotics.Uniform.GammaCorner

variable {n : ℕ}

/-! ## The `χ²₁` quantile -/

/-- The tail of `χ²₁` through the standard normal law. -/
theorem chiSquare_one_Ioi {c : ℝ} (hc : 0 ≤ c) :
    chiSquare 1 (Ioi c) = gaussianReal 0 1 {t | √c < |t|} := by
  have h1 := chiSquare_one_cdf (Real.sqrt_nonneg c)
  rw [Real.sq_sqrt hc] at h1
  have h2 : {t : ℝ | √c < |t|} = (Icc (-√c) √c)ᶜ := by
    ext t
    change √c < |t| ↔ ¬ (-√c ≤ t ∧ t ≤ √c)
    rw [← abs_le, not_le]
  rw [h2, ← compl_Iic, prob_compl_eq_one_sub measurableSet_Iic,
    prob_compl_eq_one_sub measurableSet_Icc, ← ofReal_measureReal, h1, ofReal_measureReal]

/-- The upper `0.05` quantile of the `χ²₁` law, as a value in `[0, ∞]`. -/
@[expose] noncomputable def chiCutoff : ℝ≥0∞ :=
  upperQuantile 20⁻¹ ((chiSquare 1).map ENNReal.ofReal)

private theorem map_ofReal_Ioi {c : ℝ} (hc : 0 ≤ c) :
    (chiSquare 1).map ENNReal.ofReal (Ioi (ENNReal.ofReal c)) = chiSquare 1 (Ioi c) := by
  rw [Measure.map_apply ENNReal.measurable_ofReal measurableSet_Ioi]
  congr 1
  ext t
  exact ENNReal.ofReal_lt_ofReal_iff_of_nonneg hc

theorem chiCutoff_ne_top : chiCutoff ≠ ∞ := by
  have h1 : Tendsto (fun n : ℕ ↦ chiSquare 1 (Ioi (n : ℝ))) atTop (𝓝 0) := by
    have h2 := tendsto_measure_iInter_atTop (μ := chiSquare 1) (s := fun n : ℕ ↦ Ioi (n : ℝ))
      (fun n ↦ measurableSet_Ioi.nullMeasurableSet)
      (fun m n hmn ↦ Ioi_subset_Ioi (by exact_mod_cast hmn)) ⟨0, measure_ne_top _ _⟩
    have h3 : ⋂ n : ℕ, Ioi (n : ℝ) = ∅ := by
      refine eq_empty_of_forall_notMem fun t ht ↦ ?_
      obtain ⟨n, hn⟩ := exists_nat_gt t
      exact (mem_iInter.mp ht n).not_gt hn
    rwa [h3, measure_empty] at h2
  obtain ⟨n, hn⟩ := (h1.eventually_le_const (show (0 : ℝ≥0∞) < 20⁻¹ by simp)).exists
  refine ne_top_of_le_ne_top ENNReal.ofReal_ne_top (sInf_le (?_ : ENNReal.ofReal n ∈ _))
  change (chiSquare 1).map ENNReal.ofReal (Ioi (ENNReal.ofReal n)) ≤ 20⁻¹
  rwa [map_ofReal_Ioi (Nat.cast_nonneg n)]

/-- The quantile is exact: `χ²₁` exceeds it with probability `0.05`. -/
theorem chiSquare_chiCutoff : 0 < chiCutoff ∧ chiSquare 1 (Ioi chiCutoff.toReal) = 20⁻¹ := by
  have hle : chiSquare 1 (Ioi chiCutoff.toReal) ≤ 20⁻¹ := by
    rw [← map_ofReal_Ioi ENNReal.toReal_nonneg, ENNReal.ofReal_toReal chiCutoff_ne_top]
    exact measure_Ioi_upperQuantile_le
  have hlow {c : ℝ} (hc : 0 ≤ c) (h : ENNReal.ofReal c < chiCutoff) :
      20⁻¹ ≤ chiSquare 1 (Ioi c) := by
    rw [← map_ofReal_Ioi hc]
    exact (lt_measure_of_lt_upperQuantile h).le
  have hpos : 0 < chiCutoff := by
    refine pos_iff_ne_zero.mpr fun h ↦ ?_
    rw [h, ENNReal.toReal_zero, chiSquare_one_Ioi le_rfl, Real.sqrt_zero] at hle
    have := nullSingletonClass_gaussianReal (μ := 0) (v := 1) one_ne_zero
    have h1 : {t : ℝ | 0 < |t|} = {0}ᶜ := by
      ext t
      simp
    rw [h1, prob_compl_eq_one_sub (measurableSet_singleton _), measure_singleton, tsub_zero,
      ENNReal.one_le_inv] at hle
    norm_num at hle
  refine ⟨hpos, hle.antisymm ?_⟩
  set q := chiCutoff.toReal with hq
  have hq0 : 0 < q := ENNReal.toReal_pos hpos.ne' chiCutoff_ne_top
  -- The tail at `q` is the tail on `[q, ∞)`, the limit of the tails from below.
  have h1 : chiSquare 1 (Ici q) = chiSquare 1 (Ioi q) := by
    rw [← Ioi_union_left]
    refine le_antisymm ((measure_union_le _ _).trans ?_) (measure_mono subset_union_left)
    rw [chiSquare_singleton 1 one_pos, add_zero]
  rw [← h1]
  obtain ⟨u, hu, hul, hut⟩ := exists_seq_strictMono_tendsto' hq0
  have h2 : Ici q = ⋂ n, Ioi (u n) := by
    ext t
    simp only [mem_Ici, mem_iInter, mem_Ioi]
    exact ⟨fun h n ↦ (hul n).2.trans_le h, fun h ↦ le_of_tendsto' hut fun n ↦ (h n).le⟩
  have h3 := tendsto_measure_iInter_atTop (μ := chiSquare 1) (s := fun n ↦ Ioi (u n))
    (fun n ↦ measurableSet_Ioi.nullMeasurableSet)
    (fun m n hmn ↦ Ioi_subset_Ioi (hu.monotone hmn)) ⟨0, measure_ne_top _ _⟩
  rw [h2]
  refine ge_of_tendsto' h3 fun n ↦ hlow (hul n).1.le ?_
  rw [← ENNReal.ofReal_toReal chiCutoff_ne_top]
  exact (ENNReal.ofReal_lt_ofReal_iff hq0).mpr (hul n).2

/-! ## The comparison on a good event -/

private theorem quad_bounds {N t m η G H M : ℝ} (hN : 0 ≤ N) (hη0 : 0 < η) (hη : η ≤ 1 / 8)
    (hm1 : 1 / 2 < m) (hm2 : m < 1) (hT2 : N * t ^ 2 ≤ M ^ 2)
    (hq1 : t ^ 2 / (2 * (1 + η)) ≤ H) (hq2 : H ≤ t ^ 2 / (2 * (1 - η)))
    (hg1 : (m - 2 * η) * H ≤ G) (hg2 : G ≤ (m + 2 * η) * H) :
    |2 * N * G - N * t ^ 2 * m| ≤ M ^ 2 * (4 * η) := by
  have hT : 0 ≤ N * t ^ 2 := by positivity
  have hη1 : 0 < 1 - η := by linarith
  have hup : 2 * N * G ≤ (N * t ^ 2) * ((m + 2 * η) / (1 - η)) := by
    have h1 := hg2.trans (mul_le_mul_of_nonneg_left hq2 (by linarith))
    refine (mul_le_mul_of_nonneg_left h1 (by positivity)).trans_eq ?_
    field_simp
  have hlow : (N * t ^ 2) * ((m - 2 * η) / (1 + η)) ≤ 2 * N * G := by
    have h1 := (mul_le_mul_of_nonneg_left hq1 (by linarith)).trans hg1
    refine le_of_eq_of_le ?_ (mul_le_mul_of_nonneg_left h1 (by positivity : 0 ≤ 2 * N))
    field_simp
  have h7 : (m + 2 * η) / (1 - η) ≤ m + 4 * η := by
    rw [div_le_iff₀ hη1]
    nlinarith
  have h8 : m - 4 * η ≤ (m - 2 * η) / (1 + η) := by
    rw [le_div_iff₀ (by linarith)]
    nlinarith
  have h9 := mul_le_mul_of_nonneg_left h7 hT
  have h10 := mul_le_mul_of_nonneg_left h8 hT
  have h11 := mul_le_mul_of_nonneg_right hT2 (show 0 ≤ 4 * η by positivity)
  rw [abs_le]
  constructor <;> linarith

/-- Twice the loss of the shape likelihood is close to the square of the normalized sum. -/
private theorem shape_compare (p : Truth) (hn : 0 < n) {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (hw : 0 < logRatio x) {M : ℝ} (hM : 0 < M) (hMn : M / √n ≤ 1 / 8)
    (h1 : |p.1.1 / shape (logRatio x) - 1| ≤ M / √n) (h2 : n * (p.1.1 * h (ratio p x)) ≤ M) :
    ∃ X : ℝ, |normalSum 0 1 p x - X| ≤ (4 * M ^ 2 + 2 * M) / √n ∧
      |2 * n * (prof (logRatio x) (shape (logRatio x)) - prof (logRatio x) p.1.1) - X ^ 2| ≤
        4 * M ^ 3 / √n := by
  have hα := p.shape_pos
  have hn' : (0 : ℝ) < n := by exact_mod_cast hn
  have hr := h_nonneg (ratio_pos p hn hx)
  have hlin := score_linear hα hw (by linarith) h1
  obtain ⟨hg1, hg2⟩ := prof_gap_local hα hw (by linarith) h1
  have hN := normalSum_eq 0 1 hn p hx
  set s := √(n : ℝ) with hs
  have hs0 : 0 < s := Real.sqrt_pos.mpr hn'
  have hs2 : s ^ 2 = n := Real.sq_sqrt hn'.le
  set w := logRatio x
  set t := p.1.1 / shape w - 1 with ht
  have hv : p.1.1 / shape w = 1 + t := by rw [ht]; ring
  rw [hv] at hg1 hg2
  obtain ⟨hq1, hq2⟩ := h_quadratic (by linarith) h1
  set m := curv p.1.1
  have hm1 : 1 / 2 < m := half_lt_curv hα
  have hm2 : m < 1 := curv_lt_one hα
  set η := M / s with hη
  have hη0 : 0 < η := div_pos hM hs0
  have hst : s * |t| ≤ M := by
    rw [hη, le_div_iff₀ hs0] at h1
    linarith
  have hsm0 : 1 / 2 < √m := by
    rw [Real.lt_sqrt (by norm_num)]
    linarith
  have hsm2 : √m ^ 2 = m := Real.sq_sqrt (by linarith)
  refine ⟨s * t * √m, ?_, ?_⟩
  · have e : normalSum 0 1 p x - s * t * √m =
        (s * (p.1.1 * (w - scoreGap p.1.1) - m * t) + s * (p.1.1 * h (ratio p x))) / √m := by
      rw [hN]
      field_simp
      rw [hsm2]
      ring
    rw [e, abs_div, abs_of_pos (show 0 < √m by linarith), div_le_iff₀ (by linarith)]
    have h3 : s * (p.1.1 * h (ratio p x)) ≤ M / s := by
      rw [le_div_iff₀ hs0]
      calc _ = s ^ 2 * (p.1.1 * h (ratio p x)) := by ring
        _ ≤ M := by rw [hs2]; exact h2
    have h4 : 0 ≤ s * (p.1.1 * h (ratio p x)) := by positivity
    have h5 : |s * (p.1.1 * (w - scoreGap p.1.1) - m * t)| ≤ 2 * M ^ 2 / s := by
      rw [abs_mul, abs_of_pos hs0]
      calc s * |p.1.1 * (w - scoreGap p.1.1) - m * t| ≤ s * (2 * η * |t|) := by gcongr
        _ = 2 * η * (s * |t|) := by ring
        _ ≤ 2 * η * M := by gcongr
        _ = _ := by rw [hη]; ring
    have h6 : 0 ≤ (4 * M ^ 2 + 2 * M) / s := by positivity
    calc _ ≤ |s * (p.1.1 * (w - scoreGap p.1.1) - m * t)| + |s * (p.1.1 * h (ratio p x))| :=
          abs_add_le _ _
      _ ≤ 2 * M ^ 2 / s + M / s := by rw [abs_of_nonneg h4]; exact add_le_add h5 h3
      _ = (4 * M ^ 2 + 2 * M) / s * (1 / 2) := by ring
      _ ≤ _ := by gcongr
  · have hT2 : n * t ^ 2 ≤ M ^ 2 := by
      calc n * t ^ 2 = (s * |t|) ^ 2 := by rw [mul_pow, sq_abs, hs2]
        _ ≤ M ^ 2 := by gcongr
    have e : (s * t * √m) ^ 2 = (n * t ^ 2) * m := by
      rw [mul_pow, mul_pow, hs2, hsm2]
    have e2 : 4 * M ^ 3 / s = M ^ 2 * (4 * η) := by rw [hη]; ring
    rw [e, e2]
    exact quad_bounds hn'.le hη0 hMn hm1 hm2 hT2 hq1 hq2 hg1 hg2

/-- The error of the truncation at level `M`. -/
@[expose] noncomputable def truncError (M : ℝ) : ℝ≥0∞ :=
  ENNReal.ofReal (8 / M ^ 2) + ENNReal.ofReal (Real.exp (-M))

theorem tendsto_truncError : Tendsto truncError atTop (𝓝 0) := by
  have h1 : Tendsto (fun M : ℝ ↦ 8 / M ^ 2) atTop (𝓝 0) :=
    tendsto_const_nhds.div_atTop (tendsto_pow_atTop two_ne_zero)
  have h2 := (ENNReal.tendsto_ofReal h1).add
    (ENNReal.tendsto_ofReal Real.tendsto_exp_neg_atTop_nhds_zero)
  rw [ENNReal.ofReal_zero, add_zero] at h2
  exact h2

/-- An event inclusion outside the two truncation events. -/
theorem measure_le_add_trunc (p : Truth) (hn : 2 ≤ n) {M : ℝ} (hM : 0 < M) {A B : Set (Fin n → ℝ)}
    (h : ∀ x, (∀ i, 0 < x i) → 0 < logRatio x → |p.1.1 / shape (logRatio x) - 1| ≤ M / √n →
      n * (p.1.1 * h (ratio p x)) ≤ M → x ∈ A → x ∈ B) :
    sampleLaw n p A ≤ sampleLaw n p B + truncError M := by
  have h1 := measure_far_shape p hn hM
  have h2 := measure_far_mean p (show 0 < n by omega) M
  calc sampleLaw n p A
      ≤ sampleLaw n p (B ∪ ({x | M / √n ≤ |p.1.1 / shape (logRatio x) - 1|} ∪
          {x | M < n * (p.1.1 * Asymptotics.Uniform.GammaCorner.h (ratio p x))})) := by
        refine measure_mono_ae ?_
        filter_upwards [ae_sample p hn] with x hx hA
        by_cases h3 : M / √n ≤ |p.1.1 / shape (logRatio x) - 1|
        · exact .inr (.inl h3)
        by_cases h4 : M < n * (p.1.1 * Asymptotics.Uniform.GammaCorner.h (ratio p x))
        · exact .inr (.inr h4)
        exact .inl (h x hx.1 hx.2 (not_le.mp h3).le (not_lt.mp h4) hA)
    _ ≤ _ := (measure_union_le _ _).trans (by
        gcongr
        exact (measure_union_le _ _).trans (add_le_add h1 h2))

private theorem tendsto_const_div_sqrt (c : ℝ) :
    Tendsto (fun n : ℕ ↦ c / √(n : ℝ)) atTop (𝓝 0) :=
  tendsto_const_nhds.div_atTop (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)

/-- **The uniform limit for the shape.** Along every sequence of truths the statistic of the shape
has the `χ²₁` tail in the limit. -/
theorem tendsto_stat_shape (p : ℕ → Truth) {c : ℝ} (hc : 0 ≤ c) :
    Tendsto (fun n ↦ sampleLaw n (p n) {x | ENNReal.ofReal c < stat Prod.fst n (p n) x}) atTop
      (𝓝 (chiSquare 1 (Ioi c))) := by
  have hT := tendsto_normalSum (p := p) (e := fun _ ↦ 0) (g := fun _ ↦ 1) (by simp) (by simp)
  rw [chiSquare_one_Ioi hc]
  have hlimε (M : ℝ) := tendsto_const_div_sqrt (4 * M ^ 3)
  have hlimδ (M : ℝ) := tendsto_const_div_sqrt (4 * M ^ 2 + 2 * M)
  have hsmall (M : ℝ) : ∀ᶠ n : ℕ in atTop, M / √(n : ℝ) ≤ 1 / 8 :=
    (tendsto_const_div_sqrt M).eventually_le_const (by norm_num)
  refine tendsto_of_le_liminf_of_limsup_le ?_ ?_
  · refine le_of_forall_lt fun β hβ ↦ ?_
    obtain ⟨β', hβ', hβ''⟩ := exists_between hβ
    refine hβ'.trans_le (le_liminf_of_le (by isBoundedDefault)
      (eventually_le_of_approx tendsto_truncError (fun M hM ↦ ?_) hβ''))
    have hs : Tendsto (fun n : ℕ ↦ √(c + 4 * M ^ 3 / √(n : ℝ)) +
        (4 * M ^ 2 + 2 * M) / √(n : ℝ)) atTop (𝓝 √c) := by
      have h1 := (Real.continuous_sqrt.tendsto _).comp ((hlimε M).const_add c)
      simpa [Function.comp_def] using h1.add (hlimδ M)
    refine ⟨_, tendsto_measure_lt_abs hT hs, ?_⟩
    filter_upwards [hsmall M, eventually_ge_atTop 2] with n h1 hn
    refine measure_le_add_trunc (p n) hn hM fun x hx hw h2 h3 (h4 : _ < |_|) ↦ ?_
    obtain ⟨X, h5, h6⟩ := shape_compare (p n) (by omega) hx hw hM h1 h2 h3
    change _ < stat Prod.fst n (p n) x
    rw [stat_shape_eq (p n) (by omega) hx hw, ENNReal.ofReal_lt_ofReal_iff_of_nonneg hc]
    have h7 : √(c + 4 * M ^ 3 / √(n : ℝ)) < |X| := by
      have := abs_sub_abs_le_abs_sub (normalSum 0 1 (p n) x) X
      linarith
    have h8 := (Real.sqrt_lt' ((Real.sqrt_nonneg _).trans_lt h7)).mp h7
    rw [sq_abs] at h8
    linarith [(abs_le.mp h6).1]
  · refine limsup_le_of_approx tendsto_truncError fun M hM ↦ ?_
    have hs : Tendsto (fun n : ℕ ↦ √(c - 4 * M ^ 3 / √(n : ℝ)) -
        (4 * M ^ 2 + 2 * M + 1) / √(n : ℝ)) atTop (𝓝 √c) := by
      have h1 := (Real.continuous_sqrt.tendsto _).comp ((hlimε M).const_sub c)
      simpa [Function.comp_def] using h1.sub (tendsto_const_div_sqrt (4 * M ^ 2 + 2 * M + 1))
    refine ⟨_, tendsto_measure_lt_abs hT hs, ?_⟩
    filter_upwards [hsmall M, eventually_ge_atTop 2] with n h1 hn
    refine measure_le_add_trunc (p n) hn hM fun x hx hw h2 h3 h4 ↦ ?_
    obtain ⟨X, h5, h6⟩ := shape_compare (p n) (by omega) hx hw hM h1 h2 h3
    change _ < stat Prod.fst n (p n) x at h4
    rw [stat_shape_eq (p n) (by omega) hx hw, ENNReal.ofReal_lt_ofReal_iff_of_nonneg hc] at h4
    change _ < |normalSum 0 1 (p n) x|
    have h7 : √(c - 4 * M ^ 3 / √(n : ℝ)) ≤ |X| := by
      refine Real.sqrt_le_iff.mpr ⟨abs_nonneg X, ?_⟩
      rw [sq_abs]
      linarith [(abs_le.mp h6).2]
    have h8 := abs_sub_abs_le_abs_sub X (normalSum 0 1 (p n) x)
    rw [abs_sub_comm X] at h8
    have h9 : 0 < 1 / √(n : ℝ) :=
      one_div_pos.mpr (Real.sqrt_pos.mpr (by exact_mod_cast (show 0 < n by omega)))
    have e : (4 * M ^ 2 + 2 * M + 1) / √(n : ℝ) =
        (4 * M ^ 2 + 2 * M) / √(n : ℝ) + 1 / √(n : ℝ) := by ring
    rw [e]
    linarith

/-- The tail of the law on `[0, ∞]` is the tail of `χ²₁`. -/
private theorem chi_level {c : ℝ≥0∞} (hc : c ≠ ∞) :
    (chiSquare 1).map ENNReal.ofReal (Ioi c) = chiSquare 1 (Ioi c.toReal) := by
  conv_lhs => rw [← ENNReal.ofReal_toReal hc]
  exact map_ofReal_Ioi ENNReal.toReal_nonneg

instance : Nonempty Truth := ⟨cornerTruth 0⟩

/-- The upper `0.05` quantile of `χ²₁` is a uniformly valid cutoff for the shape. -/
theorem valid_shape : Valid sampleLaw (stat Prod.fst) 20⁻¹ chiCutoff := by
  refine valid_iff_forall_seq.mpr fun p ↦ ?_
  have h := tendsto_stat_shape p (ENNReal.toReal_nonneg (a := chiCutoff))
  rw [ENNReal.ofReal_toReal chiCutoff_ne_top, chiSquare_chiCutoff.2] at h
  exact h.limsup_eq.le

/-- No cutoff below the quantile is uniformly valid for the shape. Every sequence of truths
shows this. -/
theorem not_valid_shape {c : ℝ≥0∞} (hc : c < chiCutoff) :
    ¬ Valid sampleLaw (stat Prod.fst) 20⁻¹ c := by
  have hc' := (hc.trans_le le_top).ne
  have h := tendsto_stat_shape cornerTruth (ENNReal.toReal_nonneg (a := c))
  have h1 : (20⁻¹ : ℝ≥0∞) < chiSquare 1 (Ioi c.toReal) := by
    rw [← chi_level hc']
    exact lt_measure_of_lt_upperQuantile hc
  rw [ENNReal.ofReal_toReal hc'] at h
  obtain ⟨b, hb, hb'⟩ := exists_between h1
  exact not_valid_of_eventually cornerTruth hb ((h.eventually_const_lt hb').mono fun _ ↦ le_of_lt)

/-- **The sharp uniform cutoff for the shape.** With shape and scale both unknown, the smallest
cutoff for the likelihood ratio statistic of the shape that is valid at level `0.05` uniformly over
all truths is the `0.95` quantile of `χ²₁`. -/
theorem cStar_shape : cStar sampleLaw (stat Prod.fst) 20⁻¹ = chiCutoff :=
  cStar_eq_of_valid (aemeasurable_stat _) valid_shape fun _ ↦ not_valid_shape

end Asymptotics.Uniform.GammaCorner

end
