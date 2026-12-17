module

public import Asymptotics.Face.BoundComparison
public import Asymptotics.Face.BoundProbability
public import Asymptotics.Basic.Empirical

set_option linter.style.header false

/-! # Comparing estimators with a tight quadratic optimizer

A relative quadratic error at the estimator controls its distance to
the optimum even when the two points have very different magnitudes.
Adjoining a constant coordinate handles an additive error. Only the
quadratic optimizer needs to be bounded in probability.

## Deviations

The comparison is assumed with probability tending to one for each
fixed bound on the reference optimizer. The result uses outer measures
of failure and does not imply exact selection of the boundary.
-/

public section

open Filter Topology MeasureTheory Set RealInnerProductSpace
open scoped ENNReal
namespace Asymptotics.Face

variable {Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω} [NormedAddCommGroup E]
  {x u : ℕ → Ω → E}

/-- The premise may fail on nonmeasurable sets of vanishing outer
measure. Only the conclusion needs to be null measurable. -/
theorem highProbability_of_ae_imp [IsFiniteMeasure P] {D C : ℕ × Ω → Prop}
    (hD : ∀ᶠ i in highProbability P, D i) (hm : ∀ n, NullMeasurableSet {ω | C (n, ω)} P)
    (hae : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, D (n, ω) → C (n, ω)) :
    ∀ᶠ i in highProbability P, C i := by
  let bad (n : ℕ) := toMeasurable P {ω | ¬ D (n, ω)}
  let good (n : ℕ) := toMeasurable P {ω | C (n, ω)}
  have hbad : Tendsto (fun n ↦ P (bad n)) atTop (𝓝 0) := by
    simpa only [bad,measure_toMeasurable] using highProbability_iff.mp hD
  have hG (n : ℕ) : MeasurableSet (bad n ∪ good n) :=
    (measurableSet_toMeasurable _ _).union (measurableSet_toMeasurable _ _)
  have he : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ω ∈ bad n ∪ good n := by
    filter_upwards [hae] with ω hω
    filter_upwards [hω] with n hn
    by_cases h : D (n, ω)
    · exact Or.inr (subset_toMeasurable P _ (hn h))
    · exact Or.inl (subset_toMeasurable P _ h)
  have ht := hbad.add (tendsto_measure_compl_of_ae_eventually hG he)
  rw [zero_add] at ht
  rw [highProbability_iff]
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht
    (fun _ ↦ bot_le) (fun n ↦ ?_)
  change P {ω | C (n, ω)}ᶜ ≤ _
  rw [← measure_congr (hm n).toMeasurable_ae_eq.compl]
  refine le_trans (measure_mono ?_) (measure_union_le _ _)
  intro ω hω
  by_cases h : ω ∈ bad n
  · exact Or.inl h
  · exact Or.inr fun hw ↦ hω (hw.resolve_left h)

/-- Remove a fixed window on a reference sequence bounded in probability. -/
theorem highProbability_of_bounded (ht : BoundedInProbability P u)
    {Q : ℕ × Ω → Prop}
    (h : ∀ R > (0 : ℝ), ∀ᶠ i in highProbability P, ‖u i.1 i.2‖ ≤ R → Q i) :
    ∀ᶠ i in highProbability P, Q i := by
  rw [highProbability_iff]
  refine tendsto_order.2 ⟨fun _ hq ↦ Eventually.of_forall fun _ ↦ hq.trans_le bot_le, ?_⟩
  intro η hη
  have hη' := ENNReal.half_pos hη.ne'
  obtain ⟨R,hR,hr⟩ := ht _ hη'
  have hh := highProbability_iff.mp (h (R+1) (by positivity))
  filter_upwards [hr,hh.eventually (Iio_mem_nhds hη')] with n hn he
  refine lt_of_le_of_lt (le_trans (measure_mono ?_) (measure_union_le _ _))
    ((ENNReal.add_lt_add hn he).trans_le (ENNReal.add_halves η).le)
  intro ω hw
  by_cases hb : R < ‖u n ω‖
  · exact Or.inl hb
  · exact Or.inr fun hq ↦ hw (hq ((not_lt.mp hb).trans (le_add_of_nonneg_right zero_le_one)))

theorem tendsto_of_relative_growth {k : ℝ} (hk : 0 < k) (ht : BoundedInProbability P u)
    (hg : ∀ R > (0 : ℝ), ∀ ε > (0 : ℝ), ∀ᶠ i in highProbability P, ‖u i.1 i.2‖ ≤ R →
      k / 2 * ‖x i.1 i.2 - u i.1 i.2‖ ^ 2 ≤ ε * (1 + ‖x i.1 i.2‖ ^ 2)) :
    TendstoInMeasure P (fun n ω ↦ x n ω - u n ω) atTop (fun _ ↦ 0) := by
  let U := fun n ω ↦ (u n ω, (1 : ℝ))
  let X := fun n ω ↦ (x n ω, (1 : ℝ))
  have ht' : BoundedInProbability P U := by
    intro η hη
    obtain ⟨R,hR,hr⟩ := ht η hη
    refine ⟨max R 1,le_trans hR (le_max_left _ _),?_⟩
    filter_upwards [hr] with n hn
    refine lt_of_le_of_lt (measure_mono ?_) hn
    intro ω hw
    change max R 1 < ‖(u n ω, (1 : ℝ))‖ at hw
    rw [Prod.norm_def,norm_one] at hw
    exact lt_of_not_ge fun hle ↦ hw.not_ge (max_le_max hle le_rfl)
  have eq (n : ℕ) (ω : Ω) : ‖X n ω - U n ω‖ = ‖x n ω - u n ω‖ := by
    simp [X,U,Prod.norm_def]
  have hs : TendstoInMeasure P (fun n ω ↦ X n ω - U n ω) atTop (fun _ ↦ 0) := by
    apply relative_tendsto ht'
    intro δ hδ
    obtain ⟨ε,hε,hc⟩ := relative_comparison (E × ℝ) hk hδ
    change ∀ᶠ i in highProbability P, ‖X i.1 i.2 - U i.1 i.2‖ ≤ δ * ‖U i.1 i.2‖
    apply highProbability_of_bounded ht
    intro R hR
    filter_upwards [hg R hR ε hε] with i hi hR'
    apply hc
    rw [eq]
    refine (hi hR').trans ?_
    rw [mul_add,mul_one,add_comm]
    have h1 : 1 ≤ ‖U i.1 i.2‖ := by simp [U,Prod.norm_def]
    have h2 : ‖x i.1 i.2‖ ≤ ‖X i.1 i.2‖ := by simp [X,Prod.norm_def]
    apply add_le_add
    · gcongr
    · exact le_mul_of_one_le_right hε.le (one_le_pow₀ h1)
  rw [tendstoInMeasure_iff_norm] at hs ⊢
  simpa only [sub_zero,eq] using hs

variable [InnerProductSpace ℝ E] [FiniteDimensional ℝ E]

/-- Compare the fitted point directly with the information projection,
allowing an error of order ε times one plus squared fitted norm. -/
theorem project_tendsto_of_relative {J : E →L[ℝ] E} (H : Information J)
    {v w : E} {b z : ℕ → Ω → E}
    (hb : ∀ n ω, J (b n ω) = z n ω) (hw : J w = v) (hd : 0 < ⟪v, w⟫)
    (hu : ∀ n ω, u n ω = project v w (b n ω))
    (ht : BoundedInProbability P u)
    (hc : ∀ R > (0 : ℝ), ∀ ε > (0 : ℝ), ∀ᶠ i in highProbability P, ‖u i.1 i.2‖ ≤ R →
      0 ≤ ⟪v, x i.1 i.2⟫ ∧ criterion J (z i.1 i.2) (x i.1 i.2) ≤
        criterion J (z i.1 i.2) (u i.1 i.2) + ε * (1 + ‖x i.1 i.2‖ ^ 2)) :
    TendstoInMeasure P (fun n ω ↦ x n ω - u n ω) atTop (fun _ ↦ 0) := by
  apply tendsto_of_relative_growth H.positive ht
  intro R hR ε hε
  filter_upwards [hc R hR ε hε] with i hi hR'
  obtain ⟨hx,hle⟩ := hi hR'
  have hg := project_growth H (hb i.1 i.2) hw hd hx
  rw [← hu] at hg
  linarith only [hg,hle]

end Asymptotics.Face
