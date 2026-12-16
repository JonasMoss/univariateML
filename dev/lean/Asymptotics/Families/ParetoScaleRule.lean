module

public import Asymptotics.Families.ParetoScaleBasic
public import Asymptotics.Families.ParetoJointTransfer
import all Asymptotics.Families.LocalRootDensityRatio

set_option linter.style.header false

/-!
# Measurable selection for a Pareto threshold and one positive coefficient

A measurable rule maximizing whenever the likelihood attains its supremum
is a global fit with probability tending to one as soon as some sequence
of global fits exists with that probability. The latter sequence may use
a compact set depending on the truth. The rule needs only the held parameters.

## Deviations

Attainment is asserted with probability tending to one under a compact
exterior gap. The rule may report any admissible value on samples without
a maximum. Uniqueness is not required.
-/

public section

open Set Filter Topology MeasureTheory

namespace Asymptotics

variable {Ω X Θ : Type*} [MeasurableSpace Ω] [MeasurableSpace X] [MeasurableSpace Θ]
    {P : Measure Ω} {ν : Measure X}

/-- Transfer high probability attainment to any measurable rule that selects a
maximizer whenever one exists. The measurable estimator agrees almost surely
with the rule on all finite prefixes of the original observations. -/
theorem IIDSample.exact_of_attained_rule (s : IIDSample P ν)
    {L : X → Θ → EReal} {D : Set Θ}
    {a : (n : ℕ) → (Fin n → X) → Θ}
    (ha : ∀ n, Measurable (a n) ∧ ∀ x, a n x ∈ D ∧
      ((∃ q ∈ D, IsMaxOn (fun z ↦ ∑ i, L (x i) z) D q) →
        IsMaxOn (fun z ↦ ∑ i, L (x i) z) D (a n x)))
    (hex : ∃ m, ExactMaximum P (extendedTotal s L) D m) :
    ∃ m, ExactMaximum P (extendedTotal s L) D m ∧
      ∀ᵐ ω ∂P, ∀ n, m.estimate n ω = a n (fun i ↦ s.obs i ω) := by
  let obs (i : ℕ) := (s.law i).aemeasurable.mk (s.obs i)
  have hm (i : ℕ) : Measurable (obs i) := (s.law i).aemeasurable.measurable_mk
  let m : EstimatorSequence Ω Θ := ⟨fun n ω ↦ a n (fun i ↦ obs i ω),
    fun n ↦ (ha n).1.comp (Measurable.of_eval fun i : Fin n ↦ hm i)⟩
  have he : ∀ᵐ ω ∂P, ∀ n, m.estimate n ω = a n (fun i ↦ s.obs i ω) := by
    have ho : ∀ᵐ ω ∂P, ∀ i, s.obs i ω = obs i ω :=
      ae_all_iff.mpr fun i ↦ (s.law i).aemeasurable.ae_eq_mk
    filter_upwards [ho] with ω hω
    intro n
    simp only [hω]
    rfl
  refine ⟨m, ?_, he⟩
  obtain ⟨v,hv⟩ := hex
  unfold ExactMaximum at hv ⊢
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hv (fun _ ↦ bot_le)
  intro n
  apply measure_mono_ae
  filter_upwards [he] with ω hω
  intro hbad hgood
  have hl : extendedTotal s L n ω = fun q ↦ ∑ i : Fin n, L (s.obs i ω) q := by
    funext q
    exact (Fin.sum_univ_eq_sum_range (fun i ↦ L (s.obs i ω) q) n).symm
  have h := (ha n).2 (fun i ↦ s.obs i ω)
  apply hbad
  rw [hω n, hl]
  exact ⟨h.1, h.2 ⟨v.estimate n ω, hgood.1, hl ▸ hgood.2⟩⟩

namespace ParetoJointTransfer

open ParetoClanMoving

variable (params : GB2.Parameter → ℝ → GB2.Parameter) {p : GB2.Parameter}

private theorem criterion_log (p : GB2.Parameter) (x : ℝ) (q : ℝ × ℝ) :
    criterion params p x q = ENNReal.log (ENNReal.ofReal (D x (q.1, params p q.2))) := by
  rw [criterion, ParetoThresholdGlobal.criterion, LocalRootExtended.densityLog, ENNReal.log_ofReal]
  split_ifs <;> first | rfl | linarith

/-- The rule depends only on the held parameters and the observed data. -/
theorem exists_global_rule
    (hc : ContinuousOn (fun z : ℝ × (ℝ × ℝ) ↦ D z.1 (z.2.1, params p z.2.2))
      (univ ×ˢ region)) :
    ∃ a : (n : ℕ) → (Fin n → ℝ) → ℝ × ℝ, ∀ n, Measurable (a n) ∧
      ∀ x, a n x ∈ region ∧
        ((∃ q ∈ region, IsMaxOn (fun z ↦ ∑ i, criterion params p (x i) z) region q) →
          IsMaxOn (fun z ↦ ∑ i, criterion params p (x i) z) region (a n x)) := by
  have ho : IsOpen region := isOpen_lt continuous_const continuous_snd
  have hs : IsSigmaCompact region := by
    let := ho.locallyCompactSpace
    exact isSigmaCompact_iff_sigmaCompactSpace.mpr inferInstance
  exact exists_density_rule hs ⟨(0,1),show (0:ℝ) < 1 from one_pos⟩
    (fun _ hK _ _ ↦ hc.mono (Set.prod_mono_right hK)) (criterion_log params p)

/-- Any global rule can be evaluated on the observed data. The compact
comparison set is needed only in the proof of attainment. -/
theorem global_fit_of_rule {μ : Measure ℝ} (s : IIDSample P μ) {K : Set (ℝ × ℝ)}
    (hc : ContinuousOn (fun z : ℝ × (ℝ × ℝ) ↦ D z.1 (z.2.1, params p z.2.2))
      (univ ×ˢ region))
    (hg : ExteriorGap P (extendedTotal s (criterion params p)) region K 1)
    (hK : IsCompact K) (hKD : K ⊆ region) (hne : K.Nonempty)
    {a : (n : ℕ) → (Fin n → ℝ) → ℝ × ℝ}
    (ha : ∀ n, Measurable (a n) ∧ ∀ x, a n x ∈ region ∧
      ((∃ q ∈ region, IsMaxOn (fun z ↦ ∑ i, criterion params p (x i) z) region q) →
        IsMaxOn (fun z ↦ ∑ i, criterion params p (x i) z) region (a n x))) :
    ∃ m, ExactMaximum P (extendedTotal s (criterion params p)) region m ∧
      ∀ᵐ ω ∂P, ∀ n, m.estimate n ω = a n (fun i ↦ s.obs i ω) :=
  s.exact_of_attained_rule ha (hg.exists_exact_density s zero_le_one hKD hK hne
    (hc.mono (Set.prod_mono_right hKD)) (criterion_log params p))

end ParetoJointTransfer

namespace ParetoScaleGlobal

open ParetoClanMoving

variable {p : GB2.Parameter}

/-- Replacing the reference scale does not change the function optimized
by the joint rule. -/
theorem criterion_params (p : GB2.Parameter) (b : ℝ) :
    criterion (params p b) = criterion p := rfl

/-- The rule depends only on the held shapes and the observed data. -/
theorem exists_global_rule
    (hc : ContinuousOn (fun z : ℝ × (ℝ × ℝ) ↦ D z.1 (z.2.1, params p z.2.2))
      (univ ×ˢ region)) :
    ∃ a : (n : ℕ) → (Fin n → ℝ) → ℝ × ℝ, ∀ n, Measurable (a n) ∧
      ∀ x, a n x ∈ region ∧
        ((∃ q ∈ region, IsMaxOn (fun z ↦ ∑ i, criterion p (x i) z) region q) →
          IsMaxOn (fun z ↦ ∑ i, criterion p (x i) z) region (a n x)) :=
  ParetoJointTransfer.exists_global_rule params hc

/-- Any global rule can be evaluated on the observed data. The compact
comparison set is needed only in the proof of attainment. -/
theorem global_fit_of_rule {μ : Measure ℝ} (s : IIDSample P μ) {K : Set (ℝ × ℝ)}
    (hc : ContinuousOn (fun z : ℝ × (ℝ × ℝ) ↦ D z.1 (z.2.1, params p z.2.2))
      (univ ×ˢ region))
    (hg : ExteriorGap P (extendedTotal s (criterion p)) region K 1)
    (hK : IsCompact K) (hKD : K ⊆ region) (hne : K.Nonempty)
    {a : (n : ℕ) → (Fin n → ℝ) → ℝ × ℝ}
    (ha : ∀ n, Measurable (a n) ∧ ∀ x, a n x ∈ region ∧
      ((∃ q ∈ region, IsMaxOn (fun z ↦ ∑ i, criterion p (x i) z) region q) →
        IsMaxOn (fun z ↦ ∑ i, criterion p (x i) z) region (a n x))) :
    ∃ m, ExactMaximum P (extendedTotal s (criterion p)) region m ∧
      ∀ᵐ ω ∂P, ∀ n, m.estimate n ω = a n (fun i ↦ s.obs i ω) :=
  ParetoJointTransfer.global_fit_of_rule params s hc hg hK hKD hne ha

/-- A compact comparison suffices for the joint rule to maximize globally
with probability tending to one. -/
theorem exists_global_fit_of_gap {μ : Measure ℝ} (s : IIDSample P μ) {K : Set (ℝ × ℝ)}
    (hc : ContinuousOn (fun z : ℝ × (ℝ × ℝ) ↦ D z.1 (z.2.1, params p z.2.2))
      (univ ×ˢ region))
    (hg : ExteriorGap P (extendedTotal s (criterion p)) region K 1)
    (hK : IsCompact K) (hKD : K ⊆ region) (hne : K.Nonempty) :
    ∃ m, ExactMaximum P (extendedTotal s (criterion p)) region m := by
  obtain ⟨a,ha⟩ := exists_global_rule hc
  obtain ⟨m,hm,_⟩ := global_fit_of_rule s hc hg hK hKD hne ha
  exact ⟨m,hm⟩

end ParetoScaleGlobal
end Asymptotics
end
