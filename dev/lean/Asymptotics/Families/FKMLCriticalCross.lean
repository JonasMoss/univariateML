module

public import Asymptotics.Families.FKMLMixedScore
public import Asymptotics.Families.FKMLFractionalCentered
import all Asymptotics.Families.FKMLMixedScore
import all Asymptotics.Families.FKMLMultiScoreLeft
import all Asymptotics.Families.FKMLPivotInfoLeft
import all Asymptotics.Families.FKMLRegularInverse
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Cross moments at a critical FKML endpoint

## Deviations
Issue #142. Quantile arguments run from the critical side. The three
score directions keep that endpoint fixed. The opposite shape can be −1.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLMixed Asymptotics.FKMLRegular
open Asymptotics.FKMLGlobal
namespace Asymptotics.FKMLCritical

variable {r : ℝ}

private theorem scaled_location (r : ℝ) :
    Tendsto (fun p : ℝ ↦ √p * locationScore (1/2) r p) (𝓝[>] 0) (𝓝 (-(1/2))) := by
  have h : Tendsto (fun p : ℝ ↦ 1 - p) (𝓝[>] 0) (𝓝 1) := by
    simpa using (show Continuous (fun p : ℝ ↦ 1 - p) by fun_prop).continuousAt
      (x := 0) |>.continuousWithinAt (s := Ioi 0) |>.tendsto
  have hs : Tendsto (fun p : ℝ ↦ √p) (𝓝[>] 0) (𝓝 0) := by
    simpa using (continuous_sqrt.continuousAt (x := 0)).continuousWithinAt (s := Ioi 0) |>.tendsto
  have hb := h.rpow_const (p := r - 1) (Or.inl one_ne_zero)
  have hc := h.rpow_const (p := r - 2) (Or.inl one_ne_zero)
  have hd := ((hs.mul hb).const_add 1).pow 2
  have ht := (((hs.pow 3).mul (hc.const_mul (1 - r))).sub_const (1/2)).div hd (by norm_num)
  norm_num at ht
  apply ht.congr'
  filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
  have h1 : p ^ ((1:ℝ)/2 - 1) = (√p)⁻¹ := by
    rw [sqrt_eq_rpow, ← Real.rpow_neg hp.1.le]; norm_num
  have h2 : p ^ ((1:ℝ)/2 - 2) = ((√p)⁻¹)^3 := by
    rw [sqrt_eq_rpow, ← Real.rpow_neg hp.1.le, ← Real.rpow_mul_natCast hp.1.le]; norm_num
  simp only [Pi.div_apply]
  rw [locationScore, contribution, contribution, sub_sub_cancel, h1, h2]
  have hpos := sqrt_pos.mpr hp.1
  have hu := sub_pos.mpr hp.2
  field_simp
  ring

private theorem scaled_components (hr : r ∈ Ico (-1 : ℝ) (1/2)) (i : Fin 3) :
    Tendsto (fun p : ℝ ↦ p ^ ((1:ℝ)/4) * score (1/2) r p i) (𝓝[>] 0) (𝓝 0) := by
  have hq := power_zero (by norm_num : (0:ℝ) < 1/4)
  have hl := scaled_location r
  have hs : Tendsto (fun p : ℝ ↦ √p) (𝓝[>] 0) (𝓝 0) := by
    simpa using (continuous_sqrt.continuousAt (x := 0)).continuousWithinAt (s := Ioi 0) |>.tendsto
  have h : Tendsto (fun p : ℝ ↦ 1 - p) (𝓝[>] 0) (𝓝 1) := by
    simpa using (show Continuous (fun p : ℝ ↦ 1 - p) by fun_prop).continuousAt
      (x := 0) |>.continuousWithinAt (s := Ioi 0) |>.tendsto
  have hb := h.rpow_const (p := r - 1) (Or.inl one_ne_zero)
  have he (p : ℝ) (hp : 0 < p) : p ^ ((1:ℝ)/2 - 1) = (√p)⁻¹ := by
    rw [sqrt_eq_rpow, ← Real.rpow_neg hp.le]; norm_num
  fin_cases i
  · have ht := hq.mul ((((opposite_sqrt hr).add_const 2).mul hl).sub_const 1)
    rw [zero_mul] at ht
    apply ht.congr'
    filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
    change _ = p ^ ((1:ℝ)/4) * (scaleScore (1/2) r p + locationScore (1/2) r p / (1/2))
    rw [scaleScore, quantile, show tail (1/2) p = (1 - √p) / (1/2) by
      rw [tail, ite_eq_right (by norm_num), sqrt_eq_rpow]]
    have hpos := sqrt_pos.mpr hp.1
    field_simp
    ring
  · have hg := tendsto_log_mul_rpow_nhdsGT_zero (by norm_num : (0:ℝ) < 1/4)
    have ht := (hg.div ((hs.mul hb).const_add 1) (by norm_num)).neg.add
      (((hg.const_mul 2).sub (hq.const_mul 4)).mul hl)
    norm_num at ht
    apply ht.congr'
    filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
    change _ = p ^ ((1:ℝ)/4) * (leftScore (1/2) r p - locationScore (1/2) r p / (1/2)^2)
    rw [leftScore, FKMLMixed.vel (by norm_num : (0:ℝ) < 1/2) hp, displacement,
      he p hp.1, ← sqrt_eq_rpow]
    have hpos := sqrt_pos.mpr hp.1
    have hu := sub_pos.mpr hp.2
    field_simp
    ring
  · have ht := hq.mul ((((hb.mul (h.log one_ne_zero)).mul hs).div
        ((hs.mul hb).const_add 1) (by norm_num)).neg.sub (((slow_terms hr).1).mul hl))
    rw [zero_mul] at ht
    apply ht.congr'
    filter_upwards [Ioo_mem_nhdsGT zero_lt_one] with p hp
    change _ = p ^ ((1:ℝ)/4) * rightScore (1/2) r p
    simp only [Pi.div_apply]
    rw [rightScore, leftScore, displacement, locationScore, locationScore, sub_sub_cancel, he p hp.1]
    have hpos := sqrt_pos.mpr hp.1
    have hu := sub_pos.mpr hp.2
    field_simp
    ring

private theorem scaled_projection (hr : r ∈ Ico (-1 : ℝ) (1/2)) (v : V) :
    Tendsto (fun p : ℝ ↦ p ^ ((1:ℝ)/4) * ⟪score (1/2) r p, v⟫) (𝓝[>] 0) (𝓝 0) := by
  have h := (((scaled_components hr 0).mul_const (v 0)).add
    ((scaled_components hr 1).mul_const (v 1))).add ((scaled_components hr 2).mul_const (v 2))
  simp only [zero_mul, zero_add] at h
  apply h.congr
  intro p
  simp [PiLp.inner_apply, Fin.sum_univ_succ, RCLike.inner_apply]
  ring

/-- The inverse distance has infinite variance, but its product with every
fixed-endpoint score projection has finite absolute first moment. -/
theorem cross (hr : r ∈ Ico (-1 : ℝ) (1/2)) (v : V) :
    Integrable (fun p ↦ |basePole (1/2) r p| * |⟪score (1/2) r p, v⟫|) unitLaw := by
  let M := ∫ x, x⁻¹ ∂gapLaw (1/2) r
  have hm := moments_closed (by constructor <;> norm_num : (1/2:ℝ) ∈ Ico (1/2) 1) hr
  have hi := ((hm.square_integrable v).integrable one_le_two).abs
  have hb := (scaled_projection hr v).abs
  rw [abs_zero] at hb
  obtain ⟨δ, hδ, hd⟩ := mem_nhdsGT_iff_exists_Ioo_subset.mp (hb.eventually
    (gt_mem_nhds (by norm_num : (0:ℝ) < 1)))
  have hu : Integrable (fun p : ℝ ↦ p ^ (-(3/4:ℝ))) unitLaw :=
    (intervalIntegral.integrableOn_Ioo_rpow_iff zero_lt_one).mpr (by norm_num)
  apply (hu.add (hi.const_mul ((δ ^ ((1:ℝ)/2))⁻¹ + |M|))).mono'
    ((measurable_norm.comp (basePole_measurable (1/2) r)).aestronglyMeasurable.mul hi.aestronglyMeasurable)
  filter_upwards [ae_restrict_mem measurableSet_Ioo] with p hp
  let y := |⟪score (1/2) r p, v⟫|
  have hy : 0 ≤ y := abs_nonneg _
  have hx := hp.1
  have ha := rpow_pos_of_pos hx ((1:ℝ)/2)
  have hg := power_le_gap (by norm_num : (0:ℝ) < 1/2)
    (show r ∈ Icc (-1 : ℝ) 1 from ⟨hr.1, by linarith [hr.2]⟩) ⟨hx.le,hp.2⟩
  have hf : |basePole (1/2) r p| ≤ (p ^ ((1:ℝ)/2))⁻¹ + |M| := by
    rw [basePole, poleTerm, add_zero, show 1 / (1/2:ℝ) - 1 = 1 by norm_num, one_mul]
    apply (abs_sub _ _).trans
    rw [abs_of_pos (inv_pos.mpr (ha.trans_le hg))]
    exact add_le_add_left (inv_anti₀ ha hg) _
  rw [norm_eq_abs, abs_of_nonneg (mul_nonneg (abs_nonneg _) (abs_nonneg _))]
  refine (mul_le_mul_of_nonneg_right hf hy).trans ?_
  change _ ≤ p ^ (-(3/4:ℝ)) + ((δ ^ ((1:ℝ)/2))⁻¹ + |M|) * y
  by_cases h : p < δ
  · have hv : |p ^ ((1:ℝ)/4) * ⟪score (1/2) r p, v⟫| < 1 := hd ⟨hx,h⟩
    rw [abs_mul, abs_of_pos (rpow_pos_of_pos hx _)] at hv
    have hu' : (p ^ ((1:ℝ)/2))⁻¹ * y ≤ p ^ (-(3/4:ℝ)) := by
      calc
        _ = p ^ (-(3/4:ℝ)) * (p ^ ((1:ℝ)/4) * y) := by
          rw [← mul_assoc, ← Real.rpow_add hx, ← Real.rpow_neg hx.le]
          norm_num
        _ ≤ _ := mul_le_of_le_one_right (by positivity) hv.le
    linarith only [hu', mul_nonneg (inv_nonneg.mpr (rpow_pos_of_pos hδ ((1:ℝ)/2)).le) hy]
  exact (mul_le_mul_of_nonneg_right (add_le_add_left
    (inv_anti₀ (rpow_pos_of_pos hδ _) (rpow_le_rpow hδ.le (le_of_not_gt h) (by norm_num))) _) hy).trans
      (le_add_of_nonneg_left (by positivity))

end Asymptotics.FKMLCritical
