module

public import Asymptotics.Families.FKMLContactLocationSlope
public import Asymptotics.Families.FKMLContactLocationMean
public import Asymptotics.Families.FKMLContactLocation
public import Asymptotics.Families.FKMLRegularGain
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Location gain at the minimum of a single-contact FKML sample

The exact log gain is the minimum times a sum of intermediate
location scores. The uniform mean gives a relative approximation
on each bounded window for the scaled minimum.

## Deviations
Fixed location-only experiment on the canonical left contact, with
opposite shape strictly below one. The law is stated for any measurable
gain agreeing eventually with the exact sum on this same sample.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
open Asymptotics.Threshold Asymptotics.Face
namespace Asymptotics.FKMLContact

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  (s : IIDSample P unitLaw) {t R ε : ℝ}

def shiftGain (t m : ℝ) (n : ℕ) (w : Ω) : ℝ :=
  ∑ i ∈ Finset.range n,
    (log (density (gap 1 t (s.obs i w)) (shifted t m)) -
      log (density (gap 1 t (s.obs i w)) (trueParam 1 t)))

theorem shift_window (ht : t ∈ Ico (-1 : ℝ) 1) (hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop,
      ∀ m ∈ Icc 0 (sampleMin (leftGaps s 1 t) n w),
      (n : ℝ) * m ≤ R → |shiftGain s t m n w - n * m / 2| ≤ R * ε := by
  filter_upwards [location_mean_window s ht.2 hR he,sample_interior s] with w hw hp
  filter_upwards [hw,eventually_gt_atTop 0] with n hn hn' m hmem hm
  have hn₀ : 0 < (n : ℝ) := by positivity
  have hm₀ : 0 ≤ m := hmem.1
  have less (i : ℕ) (hi : i < n) : m ≤ gap 1 t (s.obs i w) := by
    have hh : m ≤ (leftGaps s 1 t).obs i w := by
      refine hmem.2.trans ?_
      rw [sampleMin,dite_eq_left (Finset.nonempty_range_iff.mpr hn'.ne')]
      exact Finset.inf'_le _ (Finset.mem_range.mpr hi)
    change m ≤ gap 1 t (inside (s.obs i w)) at hh
    rwa [inside,ite_eq_left (hp i)] at hh
  choose! u hu hle hd heq using
    fun i hi ↦ location_increment ht (hp i) hm₀ (less i hi)
  have hw' := hn m ⟨hm₀,(le_div_iff₀ hn₀).mpr (by rwa [mul_comm])⟩ u
    (fun i hi ↦ ⟨hp i,hu i hi,hle i hi,hd i hi⟩)
  have heq' : shiftGain s t m n w =
      m * ∑ i ∈ Finset.range n, locationScore 1 t (u i) := by
    rw [shiftGain, Finset.mul_sum]
    exact Finset.sum_congr rfl fun i hi ↦ heq i (Finset.mem_range.mp hi)
  rw [heq',show (n:ℝ)*m/2 = m*(n/2) by ring,← mul_sub,abs_mul,abs_of_nonneg hm₀]
  exact (mul_le_mul_of_nonneg_left hw' hm₀).trans (by
    rw [← mul_assoc,mul_comm m]
    exact mul_le_mul_of_nonneg_right hm he.le)

def translationGain (t : ℝ) (n : ℕ) (w : Ω) :=
  shiftGain s t (sampleMin (leftGaps s 1 t) n w) n w

theorem translation_window (ht : t ∈ Ico (-1 : ℝ) 1) (hR : 0 < R) (he : 0 < ε) :
    ∀ᵐ w ∂P, ∀ᶠ n : ℕ in atTop,
      let m := sampleMin (leftGaps s 1 t) n w
      (n : ℝ) * m ≤ R → |translationGain s t n w - n * m / 2| ≤ R * ε := by
  filter_upwards [shift_window s ht hR he] with w hw
  filter_upwards [hw, eventually_gt_atTop 0] with n hn hn' m hm
  exact hn m ⟨loc_scale_min_nonneg s ht hn', le_rfl⟩ hm

variable [IsProbabilityMeasure P]

theorem translation_error (ht : t ∈ Ico (-1 : ℝ) 1)
    {G : ℕ → Ω → ℝ} (hm : ∀ n, AEMeasurable (G n) P)
    (he : ∀ᵐ w ∂P, ∀ᶠ n in atTop, G n w = translationGain s t n w) :
    TendstoInMeasure P (fun n w ↦ G n w - (n : ℝ) * sampleMin (leftGaps s 1 t) n w / 2)
      atTop (fun _ ↦ 0) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have hg := gap_limit s ⟨ht.1,ht.2.le⟩
  rw [tendstoInMeasure_iff_norm]
  intro δ hδ
  suffices h : ∀ᶠ i in highProbability P,
      ‖G i.1 i.2 - (i.1 : ℝ) * sampleMin (leftGaps s 1 t) i.1 i.2 / 2‖ < δ by
    simpa only [not_lt,sub_zero] using highProbability_iff.mp h
  apply highProbability_of_bounded (boundedInProbability_of_limit hg)
  intro R hR
  apply highProbability_of_ae_imp (D := fun _ ↦ True) (Eventually.of_forall fun _ ↦ trivial)
  · intro n
    have hx := hg.forall_aemeasurable n
    simp only [imp_iff_not_or,ofPred_or]
    exact (nullMeasurableSet_le hx.norm aemeasurable_const).compl.union
      (nullMeasurableSet_lt ((hm n).sub (hx.div_const 2)).norm aemeasurable_const)
  filter_upwards [he,translation_window s ht hR (show 0 < δ/2/R by positivity)] with w hw h
  filter_upwards [hw,h] with n hn h' _ hR'
  rw [hn,norm_eq_abs]
  have hsmall := h' ((le_abs_self _).trans hR')
  rw [mul_div_cancel₀ _ hR.ne'] at hsmall
  exact hsmall.trans_lt (half_lt_self hδ)

theorem translation_law (ht : t ∈ Ico (-1 : ℝ) 1)
    {G : ℕ → Ω → ℝ} (hm : ∀ n, AEMeasurable (G n) P)
    (he : ∀ᵐ w ∂P, ∀ᶠ n in atTop, G n w = translationGain s t n w) :
    let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
    TendstoInDistribution G atTop (fun z : ℝ ↦ z / 2) (fun _ ↦ P) (expMeasure (1/2)) := by
  let := isProbabilityMeasure_expMeasure (by norm_num : 0 < (1/2:ℝ))
  have hg := gap_limit s ⟨ht.1,ht.2.le⟩
  exact limit_of_sub_tendstoInMeasure
    (hg.continuous_comp (show Continuous (fun z : ℝ ↦ z / 2) by fun_prop)) hm
    (translation_error s ht hm he)

end Asymptotics.FKMLContact
