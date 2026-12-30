module

public import Asymptotics.Families.GandhTailConsistency
public import Asymptotics.Basic.ExtendedArgmax

/-!
# Measurable Tukey g-and-h fits with a varying exponent

The median and scale satisfy a closed restriction. On each finite sample
space a measurable choice attains the global maximum whenever it exists.
We pass from finite samples to an estimator sequence using measurable
representatives of the observations.

## Deviations

The skew is fixed. The rule returns an arbitrary feasible parameter on
samples for which the maximum is not attained.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileTransport
open scoped Matrix ENNReal

namespace Asymptotics.GandhTail

noncomputable section


variable {p q : Param} {g z : ℝ}

variable {H : Hold} {n : ℕ}

theorem sigma_adm (hH : IsClosed H) : IsSigmaCompact (adm H) := by
  have hl : IsLocallyClosed (adm H) := by
    refine ⟨{q : Param | 0 < q.1.2}, {q : Param | 0 ≤ q.2 ∧ q.1 ∈ H},
      isOpen_lt continuous_const (by fun_prop),
      (isClosed_le continuous_const continuous_snd).inter (hH.preimage continuous_fst), ?_⟩
    ext
    simp [adm, D, and_assoc]
  let _ := hl.locallyCompactSpace
  simpa only [image_univ, Subtype.range_coe] using
    (isSigmaCompact_univ.image (continuous_subtype_val (p := fun q ↦ q ∈ adm H)))

theorem data_selector (hH : IsClosed H) (hp : p ∈ adm H) (g : ℝ) (n : ℕ) :
    ∃ a : (Fin n → ℝ) → Param, Measurable a ∧ ∀ x, a x ∈ adm H ∧
      ((∃ q ∈ adm H, IsMaxOn (lik g x) (adm H) q) →
        IsMaxOn (lik g x) (adm H) (a x)) := by
  let F (x : Fin n → ℝ) (p : Param) : EReal := lik g x p
  have hi (i : Fin n) : ContinuousOn (fun r : (Fin n → ℝ) × Param ↦ pdf g (r.1 i) r.2)
      (univ ×ˢ adm H) := by
    let f (r : (Fin n → ℝ) × Param) := (r.1 i, r.2)
    have fcont : Continuous f := by unfold f; fun_prop
    have hf : MapsTo f (univ ×ˢ adm H) (univ ×ˢ D) := fun _ h ↦ ⟨trivial, h.2.1⟩
    have h := (joint_pdf g).comp fcont.continuousOn hf
    simpa only [Function.comp_def, f, Function.uncurry] using h
  have ht : ContinuousOn (fun r : (Fin n → ℝ) × Param ↦ ∏ i, pdf g (r.1 i) r.2)
      (univ ×ˢ adm H) := by
    apply continuousOn_finsetProd
    exact fun i _ ↦ hi i
  have hc : ContinuousOn (Function.uncurry F) (univ ×ˢ adm H) :=
    continuous_coe_real_ereal.comp_continuousOn ht
  obtain ⟨a, ha, hm⟩ := exists_measurable_argmax_when_attained (sigma_adm hH)
    ⟨p, hp⟩ (F := F) (fun _ hu _ _ ↦ (hc.mono (prod_mono (subset_refl _) hu)).upperSemicontinuousOn)
  refine ⟨a, ha, fun x ↦ ⟨(hm x).1, ?_⟩⟩
  rintro ⟨q, hq, hmax⟩
  have hw := (hm x).2 ⟨q, hq, fun _ he ↦ EReal.coe_le_coe_iff.mpr (hmax he)⟩
  exact fun _ he ↦ EReal.coe_le_coe_iff.mp (hw he)

end
end Asymptotics.GandhTail
end
