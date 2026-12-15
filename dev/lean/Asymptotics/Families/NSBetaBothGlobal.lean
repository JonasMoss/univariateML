module

public import Asymptotics.Edge.ConcaveGlobal
public import Asymptotics.Families.NSBetaAffine
import all Asymptotics.Families.LocalRootDensityRatio

set_option linter.style.header false

/-!
# Global likelihood for two moving beta endpoints

A compact fit in the regular chart is interior with probability tending
to one. It must then be the unique global fit by strict concavity in the
inverse affine parameters. All global maximizers therefore obey the same
two-dimensional inverse-information law.

## Deviations

Both shapes are fixed and strictly greater than two. Attainment and
uniqueness are on events of probability tending to one. The observations
in this chart are logits of the standardized data.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.NSBetaBoth
open NSBetaJoint

local notation "F" => EuclideanSpace ℝ (Fin 2)

def endpoints : Fin 2 ↪ Fin 4 :=
  ⟨fun i ↦ ⟨i.val, by omega⟩, fun _ _ h ↦ Fin.ext (congrArg (fun i : Fin 4 ↦ i.val) h)⟩

def region : Set F := {z | z 0 < z 1}

theorem chart_eq (a b : ℝ) (z : F) :
    freeChart a b endpoints z = !₂[z 0, z 1, a, b] := by
  ext i
  fin_cases i
  · exact Held.chart_free endpoints (truth a b) z 0
  · exact Held.chart_free endpoints (truth a b) z 1
  · exact Held.chart_held endpoints (truth a b) z (i := 2)
      (by rintro ⟨i,hi⟩; fin_cases i <;> contradiction)
  · exact Held.chart_held endpoints (truth a b) z (i := 3)
      (by rintro ⟨i,hi⟩; fin_cases i <;> contradiction)

theorem criterion_eq_slice (a b : ℝ) :
    criterion a b = fun y z ↦ fitLog y (freeChart a b endpoints z) := by
  funext y z
  rw [chart_eq]
  rfl

variable {a b : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem chart_mem (ha : 2 < a) (hb : 2 < b) {z : F} (hz : z ∈ region) :
    freeChart a b endpoints z ∈ domain := by
  rw [chart_eq]
  exact ⟨hz, ha, hb⟩

private theorem usc_total (ha : 2 < a) (hb : 2 < b) {K : Set F} (hK : K ⊆ region) :
    ∀ n, UpperSemicontinuousOn
      (fun z : (Fin n → ℝ) × F ↦ ∑ i, criterion a b (z.1 i) z.2) (univ ×ˢ K) := by
  rw [criterion_eq_slice]
  apply usc_extended_total (L := fun y z ↦ fitLog y (freeChart a b endpoints z)) (K := K)
    (g := fun z : ℝ × F ↦ density (sigmoid z.1) (freeChart a b endpoints z.2))
  · exact continuousOn_density.comp
      (((continuous_sigmoid.comp continuous_fst).prodMk
        ((chart_isometry a b endpoints).continuous.comp continuous_snd)).continuousOn)
      (fun _ h ↦ ⟨trivial, chart_mem ha hb (hK h.2)⟩)
  · intro y z
    rw [fitLog, LocalRootExtended.densityLog, ENNReal.log_ofReal]
    split_ifs <;> first | rfl | linarith

private theorem zero_slack :
    TendstoInMeasure P (fun (_ : ℕ) (_ : Ω) ↦ (0 : ℝ)) atTop (fun _ ↦ 0) := by
  rw [tendstoInMeasure_iff_dist]
  intro ε hε
  simp [not_le.mpr hε]


private theorem wins (ha : 2 < a) (hb : 2 < b)
    {K : Set F} (ht : Held.freeTruth endpoints (truth a b) ∈ K)
    (n : ℕ) (hn : 0 < n) (x : ℕ → ℝ) (u : F) (hu : u ∈ interior K)
    (hm : IsMaxOn (fun q ↦ ∑ i ∈ Finset.range n, criterion a b (x i) q) K u)
    (v : F) (hv : v ∈ region) (hne : u ≠ v) :
    (∑ i ∈ Finset.range n, criterion a b (x i) v) <
      ∑ i ∈ Finset.range n, criterion a b (x i) u := by
  let y : Fin n → ℝ := fun i ↦ x i
  have h (q : F) : (∑ i, criterion a b (y i) q) =
      ∑ i ∈ Finset.range n, criterion a b (x i) q :=
    Fin.sum_univ_eq_sum_range (fun i ↦ criterion a b (x i) q) n
  rw [← h, ← h]
  have hmax : IsMaxOn (fun q ↦ ∑ i, criterion a b (y i) q) K u := by
    simp_rw [h]
    exact hm
  refine global_strict ha hb hn y hu ?_ hmax v hv (Ne.symm hne)
  have hle := hmax ht
  change (∑ i, criterion a b (y i) (Held.freeTruth endpoints (truth a b))) ≤
    ∑ i, criterion a b (y i) u at hle
  rw [sum_eq, sum_eq, ite_eq_left (fun i ↦ ⟨sigmoid_pos (y i), sigmoid_lt_one (y i)⟩)] at hle
  by_contra hbad
  rw [ite_eq_right hbad] at hle
  exact (EReal.bot_lt_coe _).not_ge hle

variable [IsProbabilityMeasure P]

/-- High probability uniqueness and efficiency of all global fits on the
entire open half-plane of ordered endpoints. -/
theorem global_limit (ha : 2 < a) (hb : 2 < b) (s : IIDSample P (law a b)) :
    let L := extendedTotal s (criterion a b)
    Tendsto (fun n ↦ P {ω | ¬ ∃! z, z ∈ region ∧ IsMaxOn (L n ω) region z}) atTop (𝓝 0) ∧
    (∃ m, ExactMaximum P L region m) ∧
    ∀ m, ExactMaximum P L region m →
      Efficient P m.estimate (Held.freeTruth endpoints (truth a b))
        ((information a b).submatrix endpoints endpoints) := by
  intro L
  obtain ⟨K,hK,hKD,ht⟩ := exists_compact_slice ha hb endpoints
  have hKS : K ⊆ region := by
    intro z hz
    have h : freeChart a b endpoints z ∈ domain := by
      apply (regularRadius_spec ha hb).2
      rw [Metric.mem_closedBall, ← chart_truth a b endpoints,
        (chart_isometry a b endpoints).dist_eq]
      exact Metric.mem_closedBall.mp (hKD hz)
    rw [chart_eq] at h
    exact h.1
  have hlim (m : EstimatorSequence Ω F) (hm : ExactMaximum P L K m) := by
    have hm' : Frechet.ExtendedMaximizes s
        (fun y q ↦ fitLog y (freeChart a b endpoints q)) K m := by
      rw [← criterion_eq_slice]
      exact hm
    exact compact_slice_limit ha hb endpoints s hK hKD ht m (fun _ _ ↦ 0)
      (fun _ _ ↦ le_rfl) zero_slack hm'.near_zero
  obtain ⟨hu,hex,hr⟩ := ConcaveGlobal.global_of_beats (L := criterion a b) s
    (interior_subset ht) hK hKS (wins ha hb (interior_subset ht))
    (usc_total ha hb hKS) (fun m hm ↦ (hlim m hm).2.2)
  exact ⟨hu,hex,fun m hm ↦ (hlim m (hr m hm)).2.1⟩

end Asymptotics.NSBetaBoth
end
