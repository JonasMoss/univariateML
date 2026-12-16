module

public import Asymptotics.Families.EdgeEmpirical
public import Asymptotics.Families.HalfEdgeCountLower

set_option linter.style.header false

/-! # Empirical counts in unit-rate depth coordinates

The one-sided CDF slope c sets the depth scale nc. An empirical count
deficit of B suffices simultaneously for every threshold in a fixed
physical neighborhood of the endpoint.

## Deviations

The probability bound uses outer measure and needs no measurable
selection of a violating depth. The sample is iid with a linear edge.
-/

@[expose] public section
open Set Filter MeasureTheory ProbabilityTheory
namespace Asymptotics.ThinEdge
open Twopiece3UniformCounts

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} [IsProbabilityMeasure ν]

noncomputable def depths (s : IIDSample P ν) (c : ℝ) (n : ℕ) (ω : Ω) (i : Fin n) :=
  c * n * s.obs i ω

omit [IsProbabilityMeasure P] [IsProbabilityMeasure ν] in
theorem depth_count (s : IIDSample P ν) {c : ℝ} (hc : 0 < c) {n : ℕ} (hn : 0 < n)
    (ω : Ω) (z : ℝ) :
    (∑ j : Fin n, (Iic z).indicator (fun _ ↦ (1 : ℝ)) (depths s c n ω j)) =
      count s n (Iic (z / (c * n))) ω := by
  unfold count depths
  rw [← Fin.sum_univ_eq_sum_range (fun i ↦
    (Iic (z / (c * n))).indicator (fun _ ↦ (1 : ℝ)) (s.obs i ω))]
  apply Finset.sum_congr rfl
  intro j _
  have hp : 0 < c * (n : ℝ) := by positivity
  simp only [indicator, mem_Iic, le_div_iff₀' hp]

theorem count_probability {c r : ℝ} (edge : Edge.EdgeLaw ν c 1) (hr : 1 < r)
    (s : IIDSample P ν) :
    ∃ δ > 0, ∃ C > 0, ∀ {n : ℕ}, 0 < n → ∀ {B : ℝ}, 0 < B →
      P {ω | ¬ CountBound (depths s c n ω) r (δ * n) B} ≤ ENNReal.ofReal (C / B) := by
  have hc := edge.coefficient_pos
  have hr0 := zero_lt_one.trans hr
  obtain ⟨d,hd,C,hC,h⟩ := HalfEdgeCountLower.count_lower edge
    (div_pos hc hr0) (div_lt_self hc hr) s
  refine ⟨c * d, mul_pos hc hd, C, hC, fun {n} hn {B} hB ↦
    (measure_mono ?_).trans (h hn hB)⟩
  intro ω hw
  by_contra hgood
  apply hw
  intro z hz
  have hcn : 0 < c * (n : ℝ) := by positivity
  have hw' : z / (c * n) ∈ Ioo (0 : ℝ) d :=
    ⟨div_pos hz.1 hcn, (div_lt_iff₀ hcn).mpr (by linarith only [hz.2])⟩
  rw [depth_count s hc hn]
  by_contra! hbad
  apply hgood
  refine ⟨_, hw', ?_⟩
  rw [show c / r * n * (z / (c * n)) = z / r by field_simp]
  exact hbad

end Asymptotics.ThinEdge
