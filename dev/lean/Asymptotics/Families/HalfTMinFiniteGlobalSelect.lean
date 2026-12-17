module

public import Asymptotics.Families.HalfTMinFiniteGlobalCore
public import Asymptotics.Families.HalfTMinFinite
import all Asymptotics.Families.HalfTMinGlobalCore
import all Asymptotics.Threshold.JumpReduction

set_option linter.style.header false

/-! # Measurable finite-shape choices with optional scale restriction

The same extended criterion handles the complete model and its closed
scale slices. A compact ball containing all competitive points suffices
for attainment, without any strict concavity assumption.

## Deviations

The selector can return an arbitrary value on samples without a maximizer.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory

namespace Asymptotics.HalfTMin
open Face.StudentT Threshold
local notation "V" => EuclideanSpace ℝ (Fin 3)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
variable {μ σ ν : ℝ} {hold : Bool}

private theorem scale_closed (hold : Bool) (σ : ℝ) :
    IsClosed {p : V | hold = true → p 1 = log σ} := by
  cases hold
  · simp
  · simp only [forall_true_left]
    exact isClosed_eq (by fun_prop) continuous_const

/-- A data-only selector for each sample size, including ties. -/
theorem finite_data_rule (hold : Bool) (σ : ℝ) (n : ℕ) :
    ∃ a : (Fin n → ℝ) → V, Measurable a ∧ ∀ x : ℕ → ℝ,
      (∃ p, finiteWins hold σ n x p) → finiteWins hold σ n x (a (fun i ↦ x i)) := by
  let D := domain ∩ {p : V | hold = true → p 1 = log σ}
  have hD : IsClosed D := domain_closed.inter (scale_closed hold σ)
  let := hD.isLocallyClosed.locallyCompactSpace
  have hd : IsSigmaCompact D := isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  have h0 : (WithLp.toLp 2 ![0, log σ, (0:ℝ)] : V) ∈ D := ⟨truth_mem, fun _ ↦ rfl⟩
  obtain ⟨f, hf, hsel⟩ := exists_measurable_argmax_when_attained (F := extended n)
    hd ⟨_, h0⟩ (fun _ h _ _ ↦ extended_usc n (Subset.trans h inter_subset_left))
  let pad (z : Fin n → ℝ) (i : ℕ) := if h : i < n then z ⟨i, h⟩ else 0
  have hm : Measurable pad := by
    apply Measurable.of_eval
    intro i
    by_cases hi : i < n
    · simp only [pad, dite_eq_left hi]
      exact measurable_pi_apply _
    · simp only [pad, dite_eq_right hi]
      exact measurable_const
  refine ⟨f ∘ pad, hf.comp hm, ?_⟩
  rintro x ⟨p, hp⟩
  let y := pad (fun i ↦ x i)
  have hy (i : ℕ) (hi : i < n) : y i = x i := by simp [y, pad, hi]
  have hs : feasible n y = feasible n x := by
    ext q
    exact and_congr_right fun _ ↦ forall_congr' fun i ↦ forall_congr' fun hi ↦ by
      rw [hy i hi]
  have ho : objective n y = objective n x := by
    funext q
    exact Finset.sum_congr rfl fun i hi ↦ by rw [hy i (Finset.mem_range.mp hi)]
  have he : extended n y = extended n x := by unfold extended; rw [hs, ho]
  have hwin : IsMaxOn (extended n y) D p := by
    rw [he]
    refine isMaxOn_iff.mpr fun q hq ↦ ?_
    simp only [extended, hp.1.1, ite_true]
    split
    · rename_i h
      exact EReal.coe_le_coe_iff.mpr (hp.2 ⟨h, hq.2⟩)
    · exact bot_le
  have hpd : p ∈ D := ⟨hp.1.1.1, hp.1.2⟩
  have hw := (hsel y).2 ⟨p, hpd, hwin⟩
  rw [he] at hw
  have hmem : f y ∈ feasible n x := by
    by_contra hn
    have hh := hw hpd
    simp [extended, hp.1.1, hn] at hh
  refine ⟨⟨hmem, (hsel y).1.2⟩, isMaxOn_iff.mpr fun q hq ↦ ?_⟩
  have hh : extended n x q ≤ extended n x (f y) := hw ⟨hq.1.1, hq.2⟩
  simpa only [extended, hq.1, hmem, ite_true, EReal.coe_le_coe_iff] using! hh

theorem finite_selection {D : Measure ℝ} (hold : Bool) (σ : ℝ) (s : IIDSample P D) :
    ∃ m : EstimatorSequence Ω V, ∀ n, ∀ᵐ ω ∂P,
      (∃ p, finiteWins hold σ n (fun i ↦ s.obs i ω) p) →
        finiteWins hold σ n (fun i ↦ s.obs i ω) (m.estimate n ω) := by
  choose a ha hsel using finite_data_rule hold σ
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have hm (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  refine ⟨⟨fun n ω ↦ a n (fun i ↦ obs i ω),
    fun n ↦ (ha n).comp (Measurable.of_eval fun i : Fin n ↦ hm i)⟩, ?_⟩
  intro n
  have he : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
    ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
  filter_upwards [he] with ω hω
  simpa only [hω] using hsel n (fun i ↦ s.obs i ω)

theorem finite_benchmark (hold : Bool) (hν : 1 ≤ ν)
    (s : IIDSample P (jumpLaw μ (htDensity μ σ ν))) :
    ∀ᵐ ω ∂P, ∀ n, finitePoint μ σ ν ∈ finiteFeasible hold σ n (fun j ↦ s.obs j ω) := by
  have hQ : ∀ᵐ x ∂jumpLaw μ (htDensity μ σ ν), μ < x :=
    (withDensity_absolutelyContinuous _ _).ae_le (ae_restrict_mem measurableSet_Ioi)
  have hs : ∀ᵐ ω ∂P, ∀ i, μ < s.obs i ω :=
    ae_all_iff.mpr fun i ↦ ((s.law i).ae_iff (p := fun x ↦ μ < x) (by fun_prop)).mpr hQ
  have ht : finitePoint μ σ ν ∈ domain :=
    ⟨inv_nonneg.mpr (zero_le_one.trans hν), inv_le_one_of_one_le₀ hν⟩
  filter_upwards [hs] with ω hω
  exact fun n ↦ ⟨⟨ht, fun i _ ↦ (hω i).le⟩, fun _ ↦ rfl⟩

theorem finite_attain_in_ball {n : ℕ} {x : ℕ → ℝ} {t : V}
    (ht : t ∈ finiteFeasible hold σ n x) {r : ℝ} (hr : 0 ≤ r)
    (h : ∀ p ∈ feasible n x, objective n x t ≤ objective n x p → dist p t < r) :
    ∃ p, finiteWins hold σ n x p := by
  have hc : IsClosed (feasible n x) :=
    (closed_graph n).preimage (show Continuous (fun p : V ↦ (x, p)) by fun_prop)
  have hf : IsClosed (finiteFeasible hold σ n x) := hc.inter (scale_closed hold σ)
  let K := finiteFeasible hold σ n x ∩ Metric.closedBall t r
  have hk : IsCompact K := (isCompact_closedBall t r).of_isClosed_subset
    (hf.inter Metric.isClosed_closedBall) inter_subset_right
  have ht' : t ∈ K := ⟨ht, Metric.mem_closedBall_self hr⟩
  have hobj : ContinuousOn (objective n x) K := by
    apply continuousOn_finsetSum
    exact fun i _ ↦ (logDensity_continuousOn (x i)).mono (fun _ hz ↦ hz.1.1.1)
  obtain ⟨p, hp, hw⟩ := hk.exists_isMaxOn ⟨t, ht'⟩ hobj
  refine ⟨p, hp.1, isMaxOn_iff.mpr (fun q hq ↦ ?_)⟩
  rcases le_total (objective n x t) (objective n x q) with hq'|hq'
  · exact hw ⟨hq, (h q hq.1 hq').le⟩
  · exact hq'.trans (hw ht')

#print axioms finite_selection
#print axioms finite_attain_in_ball
end Asymptotics.HalfTMin
