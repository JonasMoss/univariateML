module

public import Asymptotics.Families.NIGCauchySelector
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Every finite cone maximum at Cauchy truth lies in the open family

An increase of shape alone improves a boundary point, including on
the opposite skew side. This preserves the linear location and scale
constraints and also a held zero tilt. For a nonempty sample the full
cone and the strict family have identical sets of maximizing points.

## Deviations

The pointwise statement concerns the finite parameter cone with positive
scale. Attainment follows with probability tending to one under the
standardized Cauchy law. Uniqueness is not required.
-/

@[expose] public section
open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape UnivariateML.NIGFaces UnivariateML.NIGCollapse

namespace Asymptotics.NIGCauchy
open NIGDistinctEscape (nigLog)
open Face

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    {s : IIDSample P (cauchyMeasure 0 1)} {U : Submodule ℝ V} {held : Bool}
    {n : ℕ} {ω : Ω} {q : Param}

private theorem exp_fin (x : Fin n → ℝ) (hq : q ∈ NIGSide.cone) :
    exp (finLogLikelihood nigLog x q) = joint x q := by
  rw [finLogLikelihood,exp_sum]
  exact Finset.prod_congr rfl fun i _ ↦ exp_log (NIGSide.positive hq (x i))

private theorem improve_boundary (x : Fin n → ℝ) (hn : 0 < n)
    {a b d m : ℝ} (hd : 0 < d) (hb : |b| = a) :
    ∃ A, |b| < A ∧ likelihood x a b d m < likelihood x A b d m := by
  rcases ((abs_nonneg _).trans hb.le).eq_or_lt with ha | ha
  · subst ha
    have := abs_eq_zero.mp hb
    subst b
    obtain ⟨ε,hε,h⟩ := (cauchy_likelihood_improves hn x m hd).exists
    refine ⟨ε,by simpa using hε,?_⟩
    simpa only [likelihood,zero_density hd] using h
  obtain ⟨σ,hσ,rfl⟩ : ∃ σ : ℝ, (σ = 1 ∨ σ = -1) ∧ b = σ * a := by
    rw [← hb]
    rcases le_total 0 b with h | h
    · exact ⟨1,Or.inl rfl,by rw [abs_of_nonneg h, one_mul]⟩
    · exact ⟨-1,Or.inr rfl,by rw [abs_of_nonpos h, neg_one_mul, neg_neg]⟩
  obtain ⟨ε,_,h⟩ := (skew_cauchy_likelihood_improves hn x m ha hd hσ).exists
  exact ⟨_,h⟩

theorem interior (hn : 0 < n) (hq : Wins s U held false n ω q) : q ∈ feasible := by
  refine ⟨hq.1.1,lt_of_le_of_ne hq.1.2.1 ?_⟩
  intro he
  let x : Fin n → ℝ := fun i ↦ s.obs i ω
  obtain ⟨A,hA,h⟩ := improve_boundary x hn (m := q.2.2.2) hq.1.1 he
  let r : Param := (A,q.2)
  have hr : r ∈ feasibleSet U held false :=
    ⟨hq.1.1,hA.le,hq.1.2.2.1,hq.1.2.2.2.1,by simp⟩
  have hu := exp_le_exp.mpr (hq.2 hr)
  rw [sampleLogLikelihood_eq_fin, sampleLogLikelihood_eq_fin,
    exp_fin _ (show r ∈ NIGSide.cone from ⟨hr.1,hr.2.1⟩),
    exp_fin _ (show q ∈ NIGSide.cone from ⟨hq.1.1,hq.1.2.1⟩)] at hu
  exact h.not_ge hu

def strictSet (U : Submodule ℝ V) (held : Bool) : Set Param :=
  {q ∈ feasible | base q - center ∈ U ∧ (held = true → q.2.1 = 0)}

theorem wins_iff (hn : 0 < n) :
    Wins s U held false n ω q ↔ q ∈ strictSet U held ∧
      IsMaxOn (sampleLogLikelihood s nigLog n ω) (strictSet U held) q := by
  have hsub : strictSet U held ⊆ feasibleSet U held false :=
    fun _ h ↦ ⟨h.1.1,h.1.2.le,h.2.1,h.2.2,by simp⟩
  constructor
  · intro h
    exact ⟨⟨interior hn h,h.1.2.2.1,h.1.2.2.2.1⟩,h.2.of_subset hsub⟩
  · rintro ⟨hq,hm⟩
    refine ⟨hsub hq,isMaxOn_iff.mpr ?_⟩
    intro r hr
    rcases hr.2.1.eq_or_lt with he | hlt
    · let x : Fin n → ℝ := fun i ↦ s.obs i ω
      obtain ⟨A,hA,h⟩ := improve_boundary x hn (m := r.2.2.2) hr.1 he
      let t : Param := (A,r.2)
      have ht : t ∈ strictSet U held := ⟨⟨hr.1,hA⟩,hr.2.2.1,hr.2.2.2.1⟩
      refine le_trans ?_ (hm ht)
      rw [sampleLogLikelihood_eq_fin, sampleLogLikelihood_eq_fin, ← exp_le_exp,
        exp_fin _ (show r ∈ NIGSide.cone from ⟨hr.1,hr.2.1⟩),
        exp_fin _ (show t ∈ NIGSide.cone from ⟨hr.1,hA.le⟩)]
      exact h.le
    · exact hm (show r ∈ strictSet U held from ⟨⟨hr.1,hlt⟩,hr.2.2.1,hr.2.2.2.1⟩)

variable [IsProbabilityMeasure P]

theorem finite (s : IIDSample P (cauchyMeasure 0 1)) (U : Submodule ℝ V) (held : Bool) :
    ∀ᶠ i in highProbability P, (∃ q, Wins s U held false i.1 i.2 q) ∧
      ∀ q, Wins s U held false i.1 i.2 q → q ∈ feasible := by
  filter_upwards [attainment s U held false, highProbability_atTop P (eventually_gt_atTop 0)]
    with i hi hn
  exact ⟨hi,fun _ h ↦ interior hn h⟩

omit [IsProbabilityMeasure P] in
theorem finite_iff (s : IIDSample P (cauchyMeasure 0 1)) (U : Submodule ℝ V) (held : Bool) :
    ∀ᶠ i in highProbability P, ∀ q, Wins s U held false i.1 i.2 q ↔
      q ∈ strictSet U held ∧ IsMaxOn (sampleLogLikelihood s nigLog i.1 i.2) (strictSet U held) q :=
  (highProbability_atTop P (eventually_gt_atTop 0)).mono fun _ hn _ ↦ wins_iff hn

end Asymptotics.NIGCauchy
