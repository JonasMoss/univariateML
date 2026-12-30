module

public import Asymptotics.Families.PearsonIVGaussianBound
public import Asymptotics.Families.PearsonIVFixedScalePower
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Free Pearson IV location, power and skew at held scale

The Gaussian family is the only positive limiting comparison.
A competing finite fit bounds the power on the superlevel of
every strict improvement. Fixed-scale compactness then supplies
a maximizer.

## Deviations

The finite witness may tie the best Gaussian value. This is
an exact variational criterion, not a numerical tie tolerance.
-/

@[expose] public section

open Real Filter Topology Set MeasureTheory ProbabilityTheory RealInnerProductSpace
open UnivariateML.PearsonIV
open scoped ENNReal InnerProductSpace

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

namespace Power

variable {n : ℕ} {σ : ℝ}

theorem held_scale_iff (hn : 0 < n) (x : Fin n → ℝ) (hs : 0 < σ) :
    (∃ μ m ν, 1 / 2 < m ∧ ∀ a b v, 1 / 2 < b → logLik x a σ b v ≤ logLik x μ σ m ν) ↔
    ∃ μ m ν, 1 / 2 < m ∧ ∀ c w, 0 < w → normal x c w ≤ logLik x μ σ m ν := by
  constructor
  · rintro ⟨μ,m,ν,hm,h⟩
    refine ⟨μ,m,ν,hm,fun c w hw ↦ le_of_tendsto (scale_path c hs hw x) ?_⟩
    filter_upwards [power_large] with r hr
    exact h _ _ _ (lt_of_lt_of_le (by norm_num : (1:ℝ)/2 < 1) hr.2)
  rintro ⟨μ,m,ν,hm,h⟩
  by_cases hh : ∀ a b v, 1 / 2 < b → logLik x a σ b v ≤ logLik x μ σ m ν
  · exact ⟨μ,m,ν,hm,hh⟩
  push Not at hh
  obtain ⟨a,b,v,hb,hbetter⟩ := hh
  let p : V := !₂[a,σ,b,v]
  let S := {q : V | q 1 = σ}
  have hc : IsClosed S :=
    isClosed_eq (EuclideanSpace.proj 1 : V →L[ℝ] ℝ).continuous continuous_const
  have hp : p ∈ proper ∩ S := ⟨⟨hs,hb⟩,rfl⟩
  have hh' (c) (_ : c ∈ (univ : Set ℝ)) (w) (hw : 0 < w) : normal x c w < value x p :=
    (h c w hw).trans_lt hbetter
  obtain ⟨M,hM⟩ := bounded hn inter_subset_left (centers_univ (proper ∩ S)) hh'
  obtain ⟨q,hq,hmax⟩ := FixedScale.attained hn x hs hc (fun _ h ↦ h) hp hM
  refine ⟨q 0,q 2,q 3,hq.1.2,fun u z r hz ↦ ?_⟩
  have hle := hmax (show !₂[u,σ,z,r] ∈ proper ∩ S from ⟨⟨hs,hz⟩,rfl⟩)
  change logLik x u σ z r ≤ logLik x (q 0) (q 1) (q 2) (q 3) at hle
  rwa [show q 1 = σ from hq.2] at hle

end Power

end
end Asymptotics.PearsonIV.Mixed
end
