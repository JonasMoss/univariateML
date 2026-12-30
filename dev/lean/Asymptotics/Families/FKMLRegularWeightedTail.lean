module

public import Asymptotics.Families.FKMLRegularWeightedInverse
import all Asymptotics.Families.FKMLRegularInverse
public import Asymptotics.Families.FKMLRegularTaylor
import Mathlib.Tactic

set_option linter.style.header false

/-!
# An integrable envelope for the moving FKML score

On an interval bounded away from one endpoint only the exponent at
the other endpoint matters. The same power weight works at nearby
probabilities and for every shape below a fixed upper bound.

## Deviations
For a square-integrable envelope the upper bound on the relevant
shape must be strictly below one half.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal RealInnerProductSpace
namespace Asymptotics.FKMLRegular.Window

variable {q : Chart} {a b p u v E W : ℝ} {h : ScoreSpace}

variable {t c d : ℝ}

private theorem cap {f : ℝ → ℝ} (hf : Tendsto f (𝓝[>] 0) (𝓝 0))
    (hc : ContinuousOn f (Ioo 0 1)) (hd : 0 < d) :
    ∃ C > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, d ≤ 1 - p → f p ≤ C := by
  obtain ⟨r, hr, hh⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp (hf.eventually_lt_const zero_lt_one)
  have hi : Icc r (1 - d) ⊆ Ioo (0 : ℝ) 1 :=
    fun p hp ↦ ⟨hr.trans_le hp.1, hp.2.trans_lt (sub_lt_self _ hd)⟩
  obtain ⟨B, hB⟩ := isCompact_Icc.bddAbove_image (hc.mono hi)
  refine ⟨max 1 B, lt_max_of_lt_left one_pos, fun p hp h ↦ ?_⟩
  rcases lt_or_ge p r with hl | hl
  · exact (hh ⟨hp.1, hl⟩).le.trans (le_max_left _ _)
  exact (hB (mem_image_of_mem _ (show p ∈ Icc r (1 - d) from ⟨hl, by linarith⟩))).trans
    (le_max_right _ _)

private theorem drift_compare (hp : p ∈ Ioo (0 : ℝ) 1) (ha : a ≤ t) (hb : -1 ≤ b) :
    drift a b p * p ^ t ≤ drift t (-1) p * p ^ a := by
  have h₀ := hp.1
  have h₁ := sub_pos.mpr hp.2
  have hpa := rpow_le_rpow_of_exponent_ge h₀ hp.2.le ha
  have hpb := rpow_le_rpow_of_exponent_ge h₁ (sub_le_self _ h₀.le) hb
  have hc : cost b (1 - p) ≤ cost (-1) (1 - p) := by
    unfold cost
    gcongr
  have h₃ := mul_le_mul hc hpa (by positivity) (by unfold cost; positivity)
  have h₄ : cost a p * p ^ t ≤ cost t p * p ^ a := by
    unfold cost
    linarith only [mul_le_mul_of_nonneg_left hpa
      (show 0 ≤ 2 * (1 + |log p|) * |log p| by positivity)]
  unfold drift
  linarith only [hpa, h₃, h₄]

private theorem weight_drift (hd : 0 < d) (hd' : d ≤ 1) (hc₀ : 0 < c) (hc : t < c) :
    ∃ K > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, d ≤ 1 - p → ∀ a b : ℝ, a ≤ t → -1 ≤ b →
    4 * drift a b p ≤ K * p ^ (-c) * min p (1 - p) * slopeQ a b p := by
  have hc' : ContinuousOn (fun p ↦ p ^ (c - t) * drift t (-1) p) (Ioo (0 : ℝ) 1) := by
    intro p hp
    have h₀ : 0 < p := hp.1
    have h₁ : 0 < 1 - p := sub_pos.mpr hp.2
    apply ContinuousAt.continuousWithinAt
    unfold drift cost
    fun_prop (disch := first | positivity | left; positivity)
  obtain ⟨K, hK, hk⟩ := cap (drift_small (-1) hc₀ hc) hc' hd
  refine ⟨4 * K / d, by positivity, fun p hp hh a b ha hb ↦ ?_⟩
  have hp₀ := hp.1
  have hp₁ := sub_pos.mpr hp.2
  have hD := hk p hp hh
  rw [rpow_sub hp₀, div_mul_eq_mul_div, div_le_iff₀ (by positivity)] at hD
  have hu := mul_le_mul_of_nonneg_left (drift_compare hp ha hb) (rpow_pos_of_pos hp₀ c).le
  have hv := mul_le_mul_of_nonneg_right hD (rpow_pos_of_pos hp₀ a).le
  have hw : p ^ c * drift a b p ≤ K * p ^ a := by
    apply le_of_mul_le_mul_left _ (rpow_pos_of_pos hp₀ t)
    linarith only [hu, hv]
  have hmin : d * p ≤ min p (1 - p) :=
    le_min (mul_le_of_le_one_left hp₀.le hd') ((mul_le_of_le_one_right hd.le hp.2.le).trans hh)
  have hq : d * p ^ a ≤ min p (1 - p) * slopeQ a b p := by
    apply le_trans _ (mul_le_mul hmin (le_add_of_nonneg_right
      (rpow_nonneg hp₁.le (b - 1))) (rpow_pos_of_pos hp₀ (a - 1)).le (le_min hp₀.le hp₁.le))
    rw [rpow_sub_one hp₀.ne']
    exact le_of_eq (by field_simp)
  rw [rpow_neg hp₀.le, mul_assoc _ (min _ _) _, ← div_eq_mul_inv, div_mul_eq_mul_div,
    le_div_iff₀ (by positivity), div_mul_eq_mul_div, le_div_iff₀ hd]
  linarith only [mul_le_mul_of_nonneg_left hw hd.le, mul_le_mul_of_nonneg_left hq hK.le]


theorem Ready.mono {Y : ℝ} (hw : Ready a b p W) (hp : p ∈ Ioo (0 : ℝ) 1) (h : W ≤ Y) :
    Ready a b p Y :=
  ⟨hw.1.trans h, hw.2.1.trans h,
   hw.2.2.trans (mul_le_mul_of_nonneg_right
     (mul_le_mul_of_nonneg_right h (le_min hp.1.le (sub_pos.mpr hp.2).le))
     (slopeQ_pos _ _ hp).le)⟩

theorem Ready.flip (hw : Ready a b p W) : Ready b a (1 - p) W := by
  simp only [Ready, drift, slopeQ, sub_sub_cancel, min_comm (1 - p) p] at hw ⊢
  exact ⟨hw.2.1, hw.1, by linarith [hw.2.2]⟩

theorem left_ready (hd : 0 < d) (hd' : d ≤ 1) (hc₀ : 0 < c) (hc : t < c) :
    ∃ K > (0 : ℝ), ∀ p ∈ Ioo (0 : ℝ) 1, d ≤ 1 - p → ∀ a b : ℝ, a ≤ t → -1 ≤ b →
    Ready a b p (K * p ^ (-c)) := by
  have hcont : ContinuousOn (fun p : ℝ ↦ p ^ c * (1 + |log p|)) (Ioo 0 1) := by
    intro p hp
    have h₀ : 0 < p := hp.1
    apply ContinuousAt.continuousWithinAt
    fun_prop (disch := first | positivity | left; positivity)
  obtain ⟨K, hK, hk⟩ := weight_drift hd hd' hc₀ hc
  obtain ⟨B, hB, hb⟩ := cap (power_log hc₀) hcont hd
  let C := K + B + (1 + |log d|)
  refine ⟨C, by unfold C; positivity, fun p hp hs a b ha hr ↦ ?_⟩
  have h₀ := hp.1
  have h₁ := sub_pos.mpr hp.2
  have h₂ := abs_nonneg (log d)
  constructor
  · rw [rpow_neg h₀.le, ← div_eq_mul_inv, le_div_iff₀ (by positivity)]
    unfold C
    linarith [hb p hp hs]
  constructor
  · have h : |log (1 - p)| ≤ |log d| := by
      rw [abs_of_nonpos (log_nonpos h₁.le (by linarith)), abs_of_nonpos (log_nonpos hd.le hd')]
      exact neg_le_neg (log_le_log hd hs)
    exact le_trans (by unfold C; linarith : 1 + |log (1 - p)| ≤ C)
      (le_mul_of_one_le_right (by unfold C; positivity)
        (one_le_rpow_of_pos_of_le_one_of_nonpos h₀ hp.2.le (by linarith)))
  exact (hk p hp hs a b ha hr).trans (by
    have hm := le_min h₀.le h₁.le
    have hn := slopeQ_pos a b hp
    gcongr
    unfold C
    linarith)


/-- A single sample envelope covering both orientations. Use only
the implication for the endpoint with the relevant shape restriction. -/
theorem envelope (hd : d ∈ Ioc (0 : ℝ) 1) (ht : t < 1 / 2) :
    ∃ W : ℝ → ℝ, Measurable W ∧ MemLp W 2 unitLaw ∧
      ∀ p ∈ Ioo (0 : ℝ) 1, 1 ≤ W p ∧
      ∀ u ∈ Ioo (0 : ℝ) 1, p / 2 ≤ u → (1 - p) / 2 ≤ 1 - u →
      ∀ a b : ℝ, -1 ≤ a → -1 ≤ b →
      (a ≤ t → d ≤ 1 - u → Ready a b u (W p)) ∧
      (b ≤ t → d ≤ u → Ready a b u (W p)) := by
  obtain ⟨c, hc, hc'⟩ := exists_between (max_lt (by norm_num : (0 : ℝ) < 1 / 2) ht)
  obtain ⟨hc₀, ht'⟩ := max_lt_iff.mp hc
  obtain ⟨K, hK, hk⟩ := left_ready hd.1 hd.2 hc₀ ht'
  let C := 1 + K * (2 : ℝ) ^ c
  have hC : 1 ≤ C := le_add_of_nonneg_right (by positivity)
  refine ⟨powerWeight c c C, by unfold powerWeight; fun_prop, powerWeight_L2 hc' hc' C, ?_⟩
  intro p hp
  have hp₀ := hp.1
  have hp₁ := sub_pos.mpr hp.2
  have hh : 1 ≤ p ^ (-c) := one_le_rpow_of_pos_of_le_one_of_nonpos hp₀ hp.2.le (by linarith)
  have hh' := rpow_pos_of_pos hp₁ (-c)
  refine ⟨one_le_mul_of_one_le_of_one_le hC (by linarith), ?_⟩
  intro u hu hl hr a b ha hb
  have hq : 1 - u ∈ Ioo (0 : ℝ) 1 := ⟨sub_pos.mpr hu.2, sub_lt_self _ hu.1⟩
  have aux (x y : ℝ) (hx : 0 < x) (hy : x / 2 ≤ y)
      (hw : x ^ (-c) ≤ p ^ (-c) + (1 - p) ^ (-c)) :
      K * y ^ (-c) ≤ powerWeight c c C p := by
    have hx' := rpow_le_rpow_of_nonpos (half_pos hx) hy (neg_nonpos.mpr hc₀.le)
    rw [div_rpow hx.le (by norm_num), rpow_neg (by norm_num : (0 : ℝ) ≤ 2), div_inv_eq_mul] at hx'
    unfold powerWeight
    apply le_trans (mul_le_mul_of_nonneg_left hx' hK.le)
    rw [mul_comm (x ^ (-c)), ← mul_assoc]
    exact mul_le_mul (le_add_of_nonneg_left one_pos.le) hw (by positivity) (one_pos.le.trans hC)
  constructor
  · intro h hs
    exact (hk u hu hs a b h hb).mono hu (aux p u hp₀ hl (by linarith))
  · intro h hs
    have he := (hk (1 - u) hq (by simpa using hs) b a h ha).flip
    rw [sub_sub_cancel] at he
    exact he.mono hu (aux (1 - p) (1 - u) hp₁ hr (by linarith))

end Asymptotics.FKMLRegular.Window
