module

public import Asymptotics.Families.FKMLFractionalResidual
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-! # Mean inverse clearances at fitted FKML endpoints

The normalized endpoint score gives a sharper estimate than a law of large
numbers for the sum of inverse fitted gaps. Because all observations share
one shift, the absolute changes also vanish on average. Reversing the
orientation gives the same conclusions at the right endpoint.

## Deviations

The local fit hypothesis includes the endpoint score comparison. No
deterministic separation of the fitted support from the data is imposed.
-/

public section

open MeasureTheory Filter Topology Set Asymptotics.Face Asymptotics.Edge

namespace Asymptotics.FKMLFractional

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {t r : ℝ} {s : IIDSample P unitLaw} {Y : ℕ → Ω → ℝ}

/-- The centered inverse-clearance sum is negligible even at the edge scale. -/
theorem LocalFits.inverse_residual (hY : LocalFits t r s Y)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    Tendsto (fun i : ℕ × Ω ↦
      ((∑ j ∈ Finset.range i.1, (gap t r (s.obs j i.2) + Y i.1 i.2 / (i.1 : ℝ) ^ t)⁻¹) -
        (i.1 : ℝ) * ∫ x, x⁻¹ ∂gapLaw t r) / (i.1 : ℝ) ^ t)
      (highProbability P) (𝓝 0) := by
  let y : IIDSample P (gapLaw t r) := s.mapObservations (measurable_gap t r)
  have hy (j : ℕ) (w : Ω) : y.obs j w = gap t r (s.obs j w) := rfl
  have hb : 0 < 1 / t - 1 := sub_pos.mpr (exponent ht).1
  have h : Tendsto (fun i : ℕ × Ω ↦ score (gapLaw t r) (1 / t) (scale 1 (1 / t) i.1)
      i.1 (fun j ↦ y.obs j i.2) (Y i.1 i.2)) (highProbability P) (𝓝 0) := by
    rw [Metric.tendsto_nhds]
    intro ε hε
    filter_upwards [residual ht hr s y hy hY hε] with i hi
    rw [Real.dist_eq,sub_zero]
    exact hi.2
  have hh := h.div_const (1 / t - 1)
  rw [zero_div] at hh
  refine hh.congr' ?_
  filter_upwards [highProbability_atTop P (eventually_gt_atTop (0 : ℕ))] with i hi
  rw [score_identity y hi i.2 (Y i.1 i.2) (fun j ↦ hy j i.2)]
  unfold poleTerm
  rw [← Finset.mul_sum,Finset.sum_sub_distrib,Finset.sum_const,Finset.card_range,nsmul_eq_mul]
  rw [div_right_comm, mul_div_cancel_left₀ _ hb.ne']

/-- The empirical mean of inverse fitted clearances recovers the true inverse moment. -/
theorem LocalFits.inverse_mean (hY : LocalFits t r s Y)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    Tendsto (fun i : ℕ × Ω ↦
      (∑ j ∈ Finset.range i.1, (gap t r (s.obs j i.2) + Y i.1 i.2 / (i.1 : ℝ) ^ t)⁻¹) /
        (i.1 : ℝ)) (highProbability P) (𝓝 (∫ x, x⁻¹ ∂gapLaw t r)) := by
  have htend : Tendsto (fun i : ℕ × Ω ↦ i.1) (highProbability P) atTop :=
    fun _ ha ↦ highProbability_atTop P ha
  have hrate := (tendsto_rpow_neg_atTop (sub_pos.mpr ht.2)).comp
    ((tendsto_natCast_atTop_atTop (R := ℝ)).comp htend)
  have hl := ((hY.inverse_residual ht hr).mul hrate).add_const (∫ x, x⁻¹ ∂gapLaw t r)
  rw [zero_mul,zero_add] at hl
  refine hl.congr' ?_
  filter_upwards [highProbability_atTop P (eventually_gt_atTop (0 : ℕ))] with i hi
  have hn : 0 < (i.1 : ℝ) := by exact_mod_cast hi
  simp only [Function.comp_apply, neg_sub, Real.rpow_sub hn, Real.rpow_one]
  rw [← mul_div_assoc, div_mul_cancel₀ _ (Real.rpow_pos_of_pos hn t).ne', sub_div,
    mul_div_cancel_left₀ _ hn.ne', sub_add_cancel]

private theorem inverse_abs {n : ℕ} {p : ℕ → ℝ} {h : ℝ} (hi : Interior t r p n h) :
    (∑ j ∈ Finset.range n, |(gap t r (p j) + h)⁻¹ - (gap t r (p j))⁻¹|) / (n : ℝ) =
      |(∑ j ∈ Finset.range n, (gap t r (p j) + h)⁻¹) / (n : ℝ) -
        (∑ j ∈ Finset.range n, (gap t r (p j))⁻¹) / (n : ℝ)| := by
  rw [← sub_div,abs_div,abs_of_nonneg (Nat.cast_nonneg n : (0:ℝ) ≤ n),← Finset.sum_sub_distrib]
  congr 1
  rcases le_total h 0 with hh | hh
  · have hp (j : ℕ) (hj : j ∈ Finset.range n) :
        0 ≤ (gap t r (p j) + h)⁻¹ - (gap t r (p j))⁻¹ :=
      sub_nonneg.mpr (inv_anti₀ (hi j (Finset.mem_range.mp hj)).2 (by linarith))
    rw [abs_of_nonneg (Finset.sum_nonneg hp)]
    exact Finset.sum_congr rfl fun j hj ↦ abs_of_nonneg (hp j hj)
  have hp (j : ℕ) (hj : j ∈ Finset.range n) :
      (gap t r (p j) + h)⁻¹ - (gap t r (p j))⁻¹ ≤ 0 :=
    sub_nonpos.mpr (inv_anti₀ (hi j (Finset.mem_range.mp hj)).1 (by linarith))
  rw [abs_of_nonpos (Finset.sum_nonpos hp),← Finset.sum_neg_distrib]
  exact Finset.sum_congr rfl fun j hj ↦ abs_of_nonpos (hp j hj)

/-- No cancellation is needed to replace inverse fitted distances by the
inverse true distances in an empirical average with bounded weights. -/
theorem LocalFits.inverse_change (hY : LocalFits t r s Y)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    Tendsto (fun i : ℕ × Ω ↦
      (∑ j ∈ Finset.range i.1, |(gap t r (s.obs j i.2) + Y i.1 i.2 / (i.1 : ℝ) ^ t)⁻¹ -
        (gap t r (s.obs j i.2))⁻¹|) / (i.1 : ℝ)) (highProbability P) (𝓝 0) := by
  let y : IIDSample P (gapLaw t r) := s.mapObservations (measurable_gap t r)
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1],ht.2⟩
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨by linarith [hr.1],hr.2.le⟩
  have hint := Edge.inverse_moment_integrable (gap_edge ht' hr') (gap_density ht' hr') 1
    (by simpa using (one_lt_div ht'.1).mpr ht'.2)
  simp only [pow_one] at hint
  have htrue : Tendsto (fun i : ℕ × Ω ↦
      (∑ j ∈ Finset.range i.1, (gap t r (s.obs j i.2))⁻¹) / (i.1 : ℝ))
      (highProbability P) (𝓝 (∫ x, x⁻¹ ∂gapLaw t r)) := by
    rw [Metric.tendsto_nhds]
    intro ε hε
    filter_upwards [y.empiricalMean_highProbability (by fun_prop) hint hε] with i hi
    rw [Real.dist_eq,div_eq_inv_mul]
    exact hi
  have hl := ((hY.inverse_mean ht hr).sub htrue).abs
  rw [sub_self,abs_zero] at hl
  refine hl.congr' ?_
  obtain ⟨_,_,_,_,_,_,_,_,_,_,hf⟩ := hY
  filter_upwards [hf] with i hi
  obtain ⟨fit,_⟩ := hi
  exact (inverse_abs fit.hi).symm

omit [IsProbabilityMeasure P] in
private theorem to_measure {f : ℕ → Ω → ℝ} {a : ℝ}
    (h : Tendsto (fun i : ℕ × Ω ↦ f i.1 i.2) (highProbability P) (𝓝 a)) :
    TendstoInMeasure P f atTop (fun _ ↦ a) := by
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  simpa only [not_lt] using highProbability_iff.mp (Metric.tendsto_nhds.mp h ε hε)

theorem LocalFits.inverse_mean_inMeasure (hY : LocalFits t r s Y)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    TendstoInMeasure P (fun n w ↦
      (∑ j ∈ Finset.range n, (gap t r (s.obs j w) + Y n w / (n : ℝ) ^ t)⁻¹) / (n : ℝ))
      atTop (fun _ ↦ ∫ x, x⁻¹ ∂gapLaw t r) :=
  to_measure (hY.inverse_mean ht hr)

theorem LocalFits.inverse_change_inMeasure (hY : LocalFits t r s Y)
    (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Ioo (1 / 2 : ℝ) 1) :
    TendstoInMeasure P (fun n w ↦
      (∑ j ∈ Finset.range n, |(gap t r (s.obs j w) + Y n w / (n : ℝ) ^ t)⁻¹ -
        (gap t r (s.obs j w))⁻¹|) / (n : ℝ)) atTop (fun _ ↦ 0) :=
  to_measure (hY.inverse_change ht hr)

end Asymptotics.FKMLFractional
