module

public import Asymptotics.Families.PowbendEndpoint

set_option linter.style.header false

/-!
# Vanishing joint contact through exponent two

At the endpoint, an exact fit at zero cutoff would require a fitted
exponent strictly above two. Its root-n error is tight, while the rank
total divided by n times the square root of n vanishes. The telescoping
bound for the rank mean rules out such contact with high probability.

## Deviations

The conclusion covers the open-mean range and its endpoint. It leaves
the limiting contact probability above two undetermined.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Singular

noncomputable section

variable {s t q β : ℝ} {n : ℕ}

open Boundary

theorem endpoint_contradiction (x : Fin n → ℕ) (hn : 0 < n) (hq : 1 < q)
    (hm : IsMaxOn (logLik x) domain (q, 0))
    {R : ℝ} (hR : |sqrt (n : ℝ) * (q - 2)| ≤ R)
    (hx : R * (Boundary.total x / ((n : ℝ) * sqrt (n : ℝ))) * Z (2, 0) < 1) :
    False := by
  have h0 : IsMaxOn (objective q x) (Ici 0) 0 :=
    fun _ hw ↦ hm (valid hq hw)
  have h2 := contact_requires_finite_mean hq x hn h0
  have h := contact_lower h2 x h0
  have ht : 0 ≤ Boundary.total x := Finset.sum_nonneg fun _ _ ↦ (rank_pos _).le
  have hz := Z_pos (valid (by norm_num : (1:ℝ)<2) le_rfl)
  have hr := mul_le_mul_of_nonneg_right
    (mul_le_mul_of_nonneg_right ((le_abs_self _).trans hR) ht) hz.le
  have h' := mul_le_mul_of_nonneg_left h (sqrt_nonneg (n : ℝ))
  have hh : (n : ℝ) * sqrt (n : ℝ) ≤ R * Boundary.total x * Z (2, 0) := by
    linarith only [hr, h']
  rw [← mul_div_assoc, div_mul_eq_mul_div, div_lt_iff₀ (by positivity), one_mul] at hx
  exact hx.not_ge hh

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem endpoint_no_contact (sample : IIDSample P (law (2, 0))) (m : EstimatorSequence Ω Param)
    (hm : MaximizesInProbability sample logMass domain m) :
    Tendsto (fun n ↦ P {ω | (m.estimate n ω).2 ≤ 0}) atTop (𝓝 0) := by
  have h := (joint_limit sample m (by norm_num) (by norm_num) hm).continuous_comp continuous_fst
  refine tendsto_order.2 ⟨fun a ha ↦ Eventually.of_forall fun _ ↦ ha.trans_le bot_le, ?_⟩
  intro η hη
  have hh := ENNReal.half_pos hη.ne'
  obtain ⟨R, _, hR⟩ := boundedInProbability_of_limit h _ hh
  let F (n : ℕ) := {x : Fin n → ℕ |
    R * (Boundary.total x / ((n : ℝ) * sqrt (n : ℝ))) * Z (2, 0) < 1}
  have hf := mass_failure sample F (by
    filter_upwards [small_rank sample] with ω hw
    have hl := (hw.const_mul R).mul_const (Z (2, 0))
    rw [mul_zero, zero_mul] at hl
    exact hl.eventually (Iio_mem_nhds zero_lt_one))
  have hfail := hf.add hm
  rw [zero_add] at hfail
  filter_upwards [hR, hfail.eventually (Iio_mem_nhds hh), eventually_gt_atTop (0:ℕ)]
    with n hn hf hn'
  refine lt_of_le_of_lt ?_ ((ENNReal.add_lt_add hn hf).trans_le (ENNReal.add_halves η).le)
  refine (measure_mono ?_).trans ((measure_union_le _ _).trans
    (add_le_add le_rfl (measure_union_le _ _)))
  intro ω hω
  by_contra hbad
  obtain ⟨hr, hbad⟩ := not_or.mp hbad
  obtain ⟨hx, hfit⟩ := not_or.mp hbad
  obtain ⟨hd, hmax⟩ := not_not.mp hfit
  have hz := le_antisymm (show (m.estimate n ω).2 ≤ 0 from hω) (mem_domain.mp hd).1
  have he : m.estimate n ω = ((m.estimate n ω).1, 0) := Prod.ext rfl hz
  rw [funext (sampleLogLikelihood_eq_fin sample logMass n ω), he] at hmax
  have hq : 1 < (m.estimate n ω).1 :=
    hd.elim (fun h ↦ False.elim (h.ne' hz)) (fun h ↦ h.2)
  exact endpoint_contradiction (data sample n ω) hn' hq hmax (le_of_not_gt hr) (not_not.mp hx)

/-- Throughout 1 < s ≤ 2, the joint fit has positive cutoff with
probability tending to one. This includes the endpoint s = 2. -/
theorem joint_positive (sample : IIDSample P (law (s, 0))) (m : EstimatorSequence Ω Param)
    (hs : 1 < s) (hu : s ≤ 2) (hm : MaximizesInProbability sample logMass domain m) :
    Tendsto (fun n ↦ P {ω | (m.estimate n ω).2 ≤ 0}) atTop (𝓝 0) := by
  rcases hu.eq_or_lt with rfl|h
  · exact endpoint_no_contact sample m hm
  · exact joint_no_contact sample m hs h hm

end
end Asymptotics.Powbend.Singular

end
