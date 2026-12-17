module

public import Asymptotics.Basic.BinaryDecision

set_option linter.style.header false

/-! # Weak limits after an exact discrete decision

If a continuous function of a joint report records a decision as zero
or one, the conditional law given a positive-probability decision follows
by testing with bounded continuous functions. The report can contain a
continuous parameter with an atom at the decision boundary.

## Deviations

The result is in normalized test-integral form. The selected event must
have positive limiting probability. No rate of selection is assumed.
-/

public section
open Set Filter Topology MeasureTheory

namespace Asymptotics.BinaryDecision

variable {Ω Ξ E : Type*} [MeasurableSpace Ω] [MeasurableSpace Ξ] [MeasurableSpace E]
    [PseudoMetricSpace E] [BorelSpace E] {P : Measure Ω} [IsProbabilityMeasure P]
    {μ : Measure Ξ} [IsProbabilityMeasure μ] {Y : ℕ → Ω → E} {Z : Ξ → E}

private theorem selected_integral (h : TendstoInDistribution Y atTop Z (fun _ ↦ P) μ)
    (A : ℕ → Set Ω) (B : Set Ξ) (g : E → ℝ) (hg : Continuous g)
    (ha : ∀ n ω, g (Y n ω) = (A n).indicator (fun _ ↦ 1) ω)
    (hb : ∀ w, g (Z w) = B.indicator (fun _ ↦ 1) w) (f : BoundedContinuousFunction E ℝ) :
    Tendsto (fun n ↦ ∫ ω, (A n).indicator (fun v ↦ f (Y n v)) ω ∂P) atTop
      (𝓝 (∫ w, B.indicator (fun v ↦ f (Z v)) w ∂μ)) := by
  let b : BoundedContinuousFunction E ℝ := BoundedContinuousFunction.mkOfBound
    ⟨fun x ↦ min 1 (max 0 (g x)), continuous_const.min (continuous_const.max hg)⟩ 1 (by
      intro x y
      rw [Real.dist_eq,abs_le]
      have bound (u : ℝ) : min 1 (max 0 u) ∈ Icc (0 : ℝ) 1 :=
        ⟨le_min zero_le_one (le_max_left _ _), min_le_left _ _⟩
      change -1 ≤ min 1 (max 0 (g x)) - min 1 (max 0 (g y)) ∧
        min 1 (max 0 (g x)) - min 1 (max 0 (g y)) ≤ 1
      constructor <;> linarith [(bound (g x)).1,(bound (g x)).2,
        (bound (g y)).1,(bound (g y)).2])
  have ha' (n : ℕ) (u : Ω) :
      (b * f) (Y n u) = (A n).indicator (fun v ↦ f (Y n v)) u := by
    change min 1 (max 0 (g (Y n u))) * f (Y n u) = _
    by_cases hu : u ∈ A n <;> simp [ha n u,hu]
  have hb' (u : Ξ) :
      (b * f) (Z u) = B.indicator (fun v ↦ f (Z v)) u := by
    change min 1 (max 0 (g (Z u))) * f (Z u) = _
    by_cases hu : u ∈ B <;> simp [hb u,hu]
  have hl := ProbabilityMeasure.tendsto_iff_forall_integral_tendsto.mp h.tendsto (b*f)
  simpa only [ProbabilityMeasure.coe_mk,
    integral_map (h.forall_aemeasurable _) (b*f).continuous.aestronglyMeasurable,
    integral_map h.aemeasurable_limit (b*f).continuous.aestronglyMeasurable,
    ha', hb'] using hl

/-- Weak convergence after selection, expressed by normalized integrals
of arbitrary bounded continuous test functions. -/
theorem conditional₀ (h : TendstoInDistribution Y atTop Z (fun _ ↦ P) μ)
    (A : ℕ → Set Ω) (B : Set Ξ) (g : E → ℝ) (hg : Continuous g)
    (ha : ∀ n ω, g (Y n ω) = (A n).indicator (fun _ ↦ 1) ω)
    (hb : ∀ w, g (Z w) = B.indicator (fun _ ↦ 1) w)
    (ha' : ∀ n, NullMeasurableSet (A n) P) (hb' : NullMeasurableSet B μ) (hp : 0 < μ B)
    (f : BoundedContinuousFunction E ℝ) :
    Tendsto (fun n ↦ (∫ ω in A n, f (Y n ω) ∂P) / P.real (A n)) atTop
      (𝓝 ((∫ w in B, f (Z w) ∂μ) / μ.real B)) := by
  have ht (k : BoundedContinuousFunction E ℝ) :
      Tendsto (fun n ↦ ∫ ω in A n, k (Y n ω) ∂P) atTop (𝓝 (∫ w in B, k (Z w) ∂μ)) := by
    simpa only [integral_indicator₀ (ha' _), integral_indicator₀ hb'] using
      selected_integral h A B g hg ha hb k
  have hm : Tendsto (fun n ↦ P.real (A n)) atTop (𝓝 (μ.real B)) := by
    simpa using ht 1
  exact (ht f).div hm (ENNReal.toReal_pos hp.ne' (measure_ne_top _ _)).ne'

/-- Weak convergence after selection, expressed by normalized integrals
of arbitrary bounded continuous test functions. -/
theorem conditional (h : TendstoInDistribution Y atTop Z (fun _ ↦ P) μ)
    (A : ℕ → Set Ω) (B : Set Ξ) (g : E → ℝ) (hg : Continuous g)
    (ha : ∀ n ω, g (Y n ω) = (A n).indicator (fun _ ↦ 1) ω)
    (hb : ∀ w, g (Z w) = B.indicator (fun _ ↦ 1) w)
    (ha' : ∀ n, MeasurableSet (A n)) (hb' : MeasurableSet B) (hp : 0 < μ B)
    (f : BoundedContinuousFunction E ℝ) :
    Tendsto (fun n ↦ (∫ ω in A n, f (Y n ω) ∂P) / P.real (A n)) atTop
      (𝓝 ((∫ w in B, f (Z w) ∂μ) / μ.real B)) :=
  conditional₀ h A B g hg ha hb (fun n ↦ (ha' n).nullMeasurableSet) hb'.nullMeasurableSet hp f

end Asymptotics.BinaryDecision
