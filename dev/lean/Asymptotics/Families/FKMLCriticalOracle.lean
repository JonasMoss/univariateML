module

public import Asymptotics.Families.FKMLCriticalPeak
public import Asymptotics.Families.FKMLFractionalOracle
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint critical FKML endpoint optimizer and gain

The finite reciprocal equation is unchanged by switching from the
power normalization to the critical normalization. Reuse its measurable
solution and global optimality, then compare to the centered score.

## Deviations
Issue #142. This is the oracle component with true distances and centering.
The joint fit with unknown nuisance parameters requires a separate comparison.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics.Edge Asymptotics.Endpoint Asymptotics.Face Asymptotics.FKMLFractional
namespace Asymptotics.FKMLCritical

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {r : ℝ} (s : IIDSample P (gapLaw (1 / 2) r)) (hr : r ∈ Icc (-1) 1)

theorem half_mem : (1 / 2 : ℝ) ∈ Ioo (0 : ℝ) 1 := by constructor <;> norm_num

def factor (n : ℕ) := criticalRate n / Edge.scale 1 (1 / (1 / 2)) n

def oracle (n : ℕ) (w : Ω) := factor n * poleFit half_mem hr s n w

private theorem units {n : ℕ} (hn : 1 < n) :
    0 < factor n ∧ factor n * Edge.scale 1 (1 / (1 / 2)) n = criticalRate n := by
  have h : (1 : ℝ) < n := by exact_mod_cast hn
  have hR : 0 < criticalRate n := sqrt_pos.2 (mul_pos (by linarith) (log_pos h))
  have hs : 0 < Edge.scale 1 (1 / (1 / 2)) n :=
    Real.rpow_pos_of_pos (mul_pos one_pos (by linarith)) _
  exact ⟨div_pos hR hs, div_mul_cancel₀ _ hs.ne'⟩

omit [IsProbabilityMeasure P] in
private theorem convert_allowed {n : ℕ} (hn : 1 < n) (w : Ω) (x : ℝ) :
    allowed s n w (factor n * x) ↔
      feasible (Edge.scale 1 (1 / (1 / 2)) n) n (fun i ↦ s.obs i w) x := by
  obtain ⟨hp, he⟩ := units hn
  unfold allowed feasible
  simp only [← he, mul_assoc, ← mul_add, mul_pos_iff_of_pos_left hp]

omit [IsProbabilityMeasure P] in
theorem convert_gain {n : ℕ} (hn : 1 < n) (w : Ω) (x : ℝ) :
    gain s n w (factor n * x) = Window.sampleLog 1 (1 / (1 / 2)) s x n w := by
  obtain ⟨hp, he⟩ := units hn
  unfold gain contrast reference score Edge.Gaussian.logRemainder
  rw [Finset.sum_sub_distrib]
  simp only [← he, mul_assoc, mul_div_mul_left _ _ hp.ne', add_zero]
  simp only [div_eq_mul_inv, ← Finset.mul_sum]
  unfold Window.sampleLog Window.logMark Window.sampleDistance
  norm_num [div_eq_mul_inv, mul_inv_rev, ← Finset.sum_mul]
  field_simp
  ring

include hr in
theorem oracle_max :
    ∀ᶠ i in highProbability P,
      allowed s i.1 i.2 (oracle s hr i.1 i.2) ∧
      IsMaxOn (gain s i.1 i.2) {x | allowed s i.1 i.2 x} (oracle s hr i.1 i.2) := by
  filter_upwards [highProbability_atTop P (eventually_gt_atTop 1),
    window s hr one_pos one_pos] with i hn hw
  have hn' : 0 < i.1 := by omega
  have hz := poleFit_spec half_mem hr s hn' i.2
  have h0 := (hw 0 (by norm_num)).1
  have hd (j : ℕ) (hj : j < i.1) : 0 < s.obs j i.2 := by
    have h := h0 j hj
    rw [add_zero] at h
    exact pos_of_mul_pos_right h (sqrt_nonneg _)
  have hm := score_optimal (by norm_num : (1 : ℝ) < 1 / (1 / 2)) s hn' hd hz.1 hz.2
  refine ⟨(convert_allowed s hn i.2 _).mpr hz.1, ?_⟩
  intro x hx
  obtain ⟨v, rfl⟩ : ∃ v, x = factor i.1 * v :=
    ⟨x / factor i.1, (mul_div_cancel₀ _ (units hn).1.ne').symm⟩
  change gain s i.1 i.2 _ ≤ gain s i.1 i.2 (factor i.1 * _)
  rw [convert_gain s hn, convert_gain s hn]
  exact hm ((convert_allowed s hn i.2 _).mp hx)

theorem oracle_close {ε : ℝ} (hε : 0 < ε) :
    ∀ᶠ i in highProbability P,
      |oracle s hr i.1 i.2 - reference s i.1 i.2| < ε ∧
      |gain s i.1 i.2 (oracle s hr i.1 i.2) - reference s i.1 i.2 ^ 2 / 2| < ε := by
  apply highProbability_of_bounded (boundedInProbability_of_limit (reference_limit s hr))
  intro R hR
  filter_upwards [oracle_max s hr, global_loss s hr hε hε,
    window s hr (show 0 < R + ε by positivity) hε] with i hm' hl' hw hg
  let g := reference s i.1 i.2
  let x := oracle s hr i.1 i.2
  change |g| ≤ R at hg
  have hle : gain s i.1 i.2 g ≤ gain s i.1 i.2 x := hm'.2 hl'.1
  have hx : |x - g| < ε := by
    by_contra! hd
    have h := hl'.2.2 x hm'.1 hd
    exact (not_lt_of_ge hle) (sub_pos.mp
      (lt_of_lt_of_le (mul_pos (by positivity) (hε.trans_le hd)) h))
  have hb : |x| ≤ R + ε := by
    have h := abs_add_le (x - g) g
    rw [sub_add_cancel] at h
    linarith
  have hu := (abs_lt.mp (hw x hb).2).2
  have hd := (abs_lt.mp hl'.2.1).1
  refine ⟨hx, abs_lt.mpr ⟨?_, ?_⟩⟩
  · linarith only [hd, hle]
  · linarith only [hu, sq_nonneg (x - g)]

/-- The maximizing shift and its optimized gain share one standard normal. -/
theorem oracle_limit (hm : ∀ i, Measurable (s.obs i)) :
    TendstoInDistribution (fun n w ↦ (oracle s hr n w, gain s n w (oracle s hr n w)))
      atTop (fun g : ℝ ↦ (g, g ^ 2 / 2)) (fun _ ↦ P) (gaussianReal 0 1) := by
  have hl := (reference_limit s hr).continuous_comp
    (show Continuous (fun g : ℝ ↦ (g, g ^ 2 / 2)) by fun_prop)
  refine limit_of_sub_tendstoInMeasure hl ?_ ?_
  · intro n
    have ho : Measurable (oracle s hr n) :=
      measurable_const.mul (measurable_poleFit half_mem hr s hm n)
    apply Measurable.aemeasurable
    unfold gain contrast reference score Edge.Gaussian.logRemainder
    fun_prop
  rw [tendstoInMeasure_iff_norm]
  intro ε hε
  simpa only [Function.comp_apply, id_eq, sub_zero, Prod.norm_def,
    Prod.fst_sub, Prod.snd_sub, norm_eq_abs, ← max_lt_iff, not_lt]
    using highProbability_iff.mp (oracle_close s hr hε)

end Asymptotics.FKMLCritical
