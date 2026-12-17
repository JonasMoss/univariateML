module

public import Asymptotics.Families.SkewNormalBulk
public import Asymptotics.Families.SkewNormalChart

set_option linter.style.header false

/-! # Entry of a global skew-normal fit into the smoothing chart

Consistency controls the location and the sign of the slant. The first
two moment laws keep the variance floor inactive and separate the mean
from the smallest observation.

## Deviations

The estimator is any measurable choice of a global fit with probability
tending to one. Attainment is addressed in SkewNormalAttainment.
-/

@[expose] public section

open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewNormalEntry

open HalfNormalSelectionConfine HalfNormalSelectionRate SkewNormalChart
open HalfStudentNormalConfine (Q)
open HalfNormalProfileRate (moment_one moment_two square_integrable x_integrable)
open Twopiece4GedProfilePath (first_le)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {b : ℝ}

noncomputable def data (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) : Fin n → ℝ :=
  fun i ↦ s.obs i.val ω

def good (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) : Prop :=
  let y := data s n ω
  let q := m.estimate n ω
  0 < n ∧ (∀ i, 0 < s.obs i ω) ∧ globalFit s n ω q ∧ 0 < q 2 ∧ c b * q 0 ≤ 1/40 ∧
    b^2/8 ≤ sq n y - (avg n y)^2 ∧ low n y < avg n y

theorem low_lt_avg {n : ℕ} (hn : 0 < n) {y : Fin n → ℝ}
    (hv : 0 < sq n y - (avg n y) ^ 2) : low n y < avg n y := by
  by_contra! h
  rw [low, dite_eq_left hn] at h
  have hle (i : Fin n) : avg n y ≤ y i := h.trans (first_le hn y i)
  have hn' : (n : ℝ) ≠ 0 := by positivity
  have he : (∑ _i : Fin n, avg n y) = ∑ i, y i := by
    simp [avg, hn']
  have heq (i : Fin n) : y i = avg n y :=
    ((Finset.sum_eq_sum_iff_of_le fun j _ ↦ hle j).mp he i (Finset.mem_univ _)).symm
  have hh : sq n y = (avg n y)^2 := by
    unfold SkewNormalChart.sq
    simp_rw [heq]
    simp [hn']
  exact hv.ne (sub_eq_zero.mpr hh).symm

theorem data_measurable (s : IIDSample P (Q b)) (n : ℕ) :
    AEMeasurable (data s n) P :=
  AEMeasurable.of_eval fun i : Fin n ↦ (s.law i.val).aemeasurable

theorem avg_eq (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) :
    avg n (data s n ω) = empiricalMean s (fun x ↦ x) n ω := by
  unfold avg data empiricalMean
  rw [smul_eq_mul, Fin.sum_univ_eq_sum_range (fun i ↦ s.obs i ω) n]

theorem sq_eq (s : IIDSample P (Q b)) (n : ℕ) (ω : Ω) :
    sq n (data s n ω) = empiricalMean s (fun x ↦ x^2) n ω := by
  unfold SkewNormalChart.sq data empiricalMean
  rw [smul_eq_mul, Fin.sum_univ_eq_sum_range (fun i ↦ (s.obs i ω)^2) n]

variable [IsProbabilityMeasure P]

theorem variance_good (hb : 0 < b) (s : IIDSample P (Q b)) :
    Tendsto (fun n ↦ P {ω | ¬ b^2/8 < sq n (data s n ω) - (avg n (data s n ω))^2})
      atTop (𝓝 0) := by
  let _ := SgedHalfFaceExperiment.half_probability (v := 2) (by norm_num)
    (show 0 < sqrt 2 * b by positivity)
  change Tendsto (fun n ↦ P ({ω | b^2/8 < sq n (data s n ω) -
    (avg n (data s n ω))^2})ᶜ) atTop (𝓝 0)
  apply nullEvent_failure
  · intro n
    have ha := (avg_cont n).measurable.comp_aemeasurable (data_measurable s n)
    have hu := (sq_cont n).measurable.comp_aemeasurable (data_measurable s n)
    exact nullMeasurableSet_lt aemeasurable_const (hu.sub (ha.pow_const 2))
  · have hp : 0 < sqrt 2 * b := by positivity
    filter_upwards [s.empiricalMean_tendsto_ae
      (show Measurable (fun x : ℝ ↦ x) from measurable_id) (x_integrable hp),
      s.empiricalMean_tendsto_ae (show Measurable (fun x : ℝ ↦ x^2) by fun_prop)
        (square_integrable hp)] with ω ha hu
    have hq : HalfNormalProfileRate.q (sqrt 2 * b) = b^2 := by
      rw [HalfNormalProfileRate.q, mul_pow, sq_sqrt (by norm_num : 0 ≤ (2 : ℝ))]
      ring
    unfold HalfStudentNormalConfine.Q at ha hu
    rw [moment_one hp] at ha
    rw [moment_two hp, hq] at hu
    filter_upwards [(hu.sub (ha.pow 2)).eventually
      (lt_mem_nhds (SkewNormalBulk.var_margin hb))] with n hn
    simp only [sq_eq, avg_eq]
    exact hn

theorem entry (hb : 0 < b) (s : IIDSample P (Q b)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    Tendsto (fun n ↦ P {ω | ¬ good s m n ω}) atTop (𝓝 0) := by
  have hc (i : Fin 3) : Continuous (fun q : V ↦ q i) := PiLp.continuous_apply 2 _ i
  have h₂ := (hc 2).continuousAt.eventually
    (lt_mem_nhds (show 0 < (truth b) 2 by norm_num [truth]))
  have h₀ := ((hc 0).const_mul (c b)).continuousAt.eventually
    (gt_mem_nhds (show c b * (truth b) 0 < 1/40 by norm_num [truth]))
  obtain ⟨r, hr, hball⟩ := Metric.mem_nhds_iff.mp (h₂.and h₀)
  have ht := global_consistent hb s m hf
  rw [Consistent, tendstoInMeasure_iff_dist] at ht
  have hl := (hf.add (ht r hr)).add (variance_good hb s)
  simp only [add_zero] at hl
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hl
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop 0] with n hn
  refine le_trans ?_ ((measure_union_le _ _).trans (add_le_add_left (measure_union_le _ _) _))
  apply measure_mono_ae
  filter_upwards [positive_sample s] with ω hω
  intro hbad
  by_contra h
  simp only [mem_union, mem_ofPred_eq, not_or, not_not, not_le] at h
  obtain ⟨⟨hfit, hd⟩, hv⟩ := h
  obtain ⟨hpos, hsmall⟩ := hball (Metric.mem_ball.mpr hd)
  exact hbad ⟨hn, hω, hfit, hpos, hsmall.le, hv.le,
    low_lt_avg hn (lt_trans (by positivity) hv)⟩

#print axioms entry

end Asymptotics.SkewNormalEntry
end
