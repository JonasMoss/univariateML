module

public import Asymptotics.Families.HalfTMinGlobalCore
public import Asymptotics.Families.HalfTMinScale
public import Asymptotics.Families.HalfTMinKL

set_option linter.style.header false

/-! # Global all-free half-t estimator at the standard half-normal truth

With high probability a maximum exists, all maxima have endpoint at the
observed minimum, and all are close to the true parameter. This promotes
the relative gradient and decision results to a law for every measurable
global choice. A measurable choice is constructed independently.

## Deviations

The law is for an exact optimizer in the closure. Log scale and reciprocal
degrees of freedom are the two reported nuisance coordinates. No
uniqueness assumption or numerical optimization tolerance is used.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.HalfTMin
open HalfTNormalInformation Face.StudentT Threshold

local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "E" => EuclideanSpace ℝ (Fin 2)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- The estimator may have arbitrary fallback on an exceptional event. -/
def globalChoice {D : Measure ℝ} (s : IIDSample P D) (m : EstimatorSequence Ω V) : Prop :=
  Tendsto (fun n ↦ P {ω | ¬ wins n (fun i ↦ s.obs i ω) (m.estimate n ω)}) atTop (𝓝 0)

/-- Existence of an exact optimizer and simultaneous consistency of every
such optimizer. The probability statement uses outer events. -/
theorem global_control (s : IIDSample P Q) {ε : ℝ} (hε : 0 < ε) :
    Tendsto (fun n ↦ P {ω | ¬ ((∃ p, wins n (fun i ↦ s.obs i ω) p) ∧
      ∀ p, wins n (fun i ↦ s.obs i ω) p → ‖p‖ < ε)}) atTop (𝓝 0) := by
  let hQ : IsProbabilityMeasure Q := (s.law 0).isProbabilityMeasure_iff.mp inferInstance
  obtain ⟨R, hR, G, hg, hb⟩ := scale_confine s
  obtain ⟨δ, hδ, hgap⟩ := compact_gap_near hQ hR hε
  have h2 : Integrable (fun x ↦ x^2) Q := Integrable.of_integral_ne_zero
    (normal_even_moments.1.trans_ne one_ne_zero)
  obtain ⟨H, hh, hu⟩ := compact_convergence s h2 hR.le (show 0 < δ / 3 by positivity)
  have ht := (hg.add hh).add (minimum_near s hδ)
  simp only [zero_add] at ht
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds ht
    (Eventually.of_forall fun _ ↦ bot_le)
  filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
  refine (measure_mono_ae ?_).trans ((measure_union_le _ _).trans
    (add_le_add_left (measure_union_le _ _) _))
  filter_upwards [support s] with ω hω
  intro hbad
  by_contra hnot
  simp only [mem_union, mem_compl_iff, mem_ofPred_eq, not_or, not_not, not_lt] at hnot
  obtain ⟨⟨hg', hh'⟩, hmin⟩ := hnot
  apply hbad
  refine ⟨attain_in_ball (hω n) hR.le (hb n ω hg'), ?_⟩
  intro p hw
  have hwin : objective n (fun i ↦ s.obs i ω) 0 ≤ objective n (fun i ↦ s.obs i ω) p :=
    hw.2 (hω n)
  have hpR := hb n ω hg' p hw.1 hwin
  have hep : |p 0| ≤ δ := by rw [endpoint_wins s hn hw]; exact hmin
  by_contra! hfar
  have hgap' := hgap p hw.1.1 hpR hep hfar
  have hf := (abs_lt.mp (hu n ω hh' p hw.1.1 hpR)).2
  have ht' := (abs_lt.mp (hu n ω hh' 0 truth_mem (by simpa using hR.le))).1
  linarith [mul_le_mul_of_nonneg_left hwin (inv_nonneg.mpr (Nat.cast_nonneg n : (0 : ℝ) ≤ n))]

theorem global_attainment (s : IIDSample P Q) :
    Tendsto (fun n ↦ P {ω | ¬ ∃ p, wins n (fun i ↦ s.obs i ω) p}) atTop (𝓝 0) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
    (global_control s one_pos) (fun _ ↦ bot_le)
  exact fun _ ↦ measure_mono fun _ h h' ↦ h h'.1

omit [IsProbabilityMeasure P] in
theorem exists_of_attainment {D : Measure ℝ} (s : IIDSample P D)
    (ha : Tendsto (fun n ↦ P {ω | ¬ ∃ p, wins n (fun i ↦ s.obs i ω) p}) atTop (𝓝 0)) :
    ∃ m : EstimatorSequence Ω V, globalChoice s m := by
  obtain ⟨m, hm⟩ := selection s
  refine ⟨m, tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ha
    (fun _ ↦ bot_le) ?_⟩
  intro n
  apply measure_mono_ae
  filter_upwards [hm n] with ω hω
  exact fun h h' ↦ h (hω h')

theorem global_exists (s : IIDSample P Q) :
    ∃ m : EstimatorSequence Ω V, globalChoice s m :=
  exists_of_attainment s (global_attainment s)

theorem global_consistent (s : IIDSample P Q) (m : EstimatorSequence Ω V)
    (hm : globalChoice s m) : consistentWin s m := by
  intro ε hε
  unfold globalChoice at hm
  have ht := hm.add (global_control s hε)
  rw [zero_add] at ht
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht (fun _ ↦ bot_le)
  intro n
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω h
  by_contra hnot
  simp only [mem_union, mem_ofPred_eq, not_or, not_not] at hnot
  exact h ⟨hnot.1, (hnot.2.2 _ hnot.1).le⟩

/-- Joint estimator limit and exact sign rule for any global choice. -/
theorem global_limit (s : IIDSample P Q) (m : EstimatorSequence Ω V)
    (hm : globalChoice s m) :
    let := isProbabilityMeasure_expMeasure (show 0 < sqrt (2 / Real.pi) by positivity)
    TendstoInDistribution (fun n ω ↦ scaled n (m.estimate n ω)) atTop
      (fun p : ℝ × E ↦ (p.1, projectedPair (p.2 0) (p.2 1 - p.2 0))) (fun _ ↦ P)
      ((expMeasure (sqrt (2 / Real.pi))).prod (multivariateGaussian 0 standardInfo)) ∧
    Tendsto (fun n ↦ P {ω |
      let y := fun i ↦ s.obs i ω - sampleMin s n ω
      ¬ ((m.estimate n ω) 2 = 0 ↔
        (∑ i ∈ Finset.range n, (y i / sqrt ((∑ j ∈ Finset.range n, (y j)^2) / n))^4)
          ≤ 3 * n)}) atTop (𝓝 0) ∧
    Tendsto (fun n ↦ P {ω | (m.estimate n ω) 2 = 0}) atTop (𝓝 (1 / 2)) :=
  (global_consistent s m hm).normal_face s m

#print axioms global_exists
#print axioms global_limit

end Asymptotics.HalfTMin
