module

public import Asymptotics.Families.GB2EdgeResample
import TauCeti.Probability.Distributions.Exponential.Basic

set_option linter.style.header false

/-! # Shortening one exponential spacing

After separating a single spacing, Fubini preserves any almost sure
property for almost every replacement value. In particular the new
spacing can be chosen arbitrarily small and positive.

## Deviations

The original path is restricted to a set of full measure, which can
depend on the property and the coordinate being refreshed.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge

theorem refresh {P : Path → Prop} (h : ∀ᵐ x ∂stdExpSpace, P x) (j : ℕ) :
    ∀ᵐ x ∂stdExpSpace, ∀ᵐ t ∂expMeasure 1, P (Function.update x j t) := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  have hr := others_measurable j
  have he : Measurable (fun x : Path ↦ x j) := measurable_pi_apply _
  have hu := (restore_continuous j).measurable
  have hl : ((stdExpSpace.map (others j)).prod (expMeasure 1)).map (restore j) =
      stdExpSpace := by
    rw [← spacing_split, Measure.map_map hu (hr.prodMk he)]
    have hid : restore j ∘ (fun x ↦ (others j x,x j)) = id := by
      funext x
      simp only [Function.comp_apply,restore_update,Function.update_eq_self,id_eq]
    rw [hid,Measure.map_id]
  rw [← hl] at h
  have hs := Measure.ae_ae_of_ae_prod (ae_of_ae_map hu.aemeasurable h)
  filter_upwards [ae_of_ae_map hr.aemeasurable hs] with x hx
  simpa only [restore_update] using hx

theorem refresh_small {P : Path → Prop} (h : ∀ᵐ x ∂stdExpSpace, P x) (j : ℕ) :
    ∀ᵐ x ∂stdExpSpace, ∀ ε : ℝ, 0 < ε →
      ∃ t, 0 < t ∧ t < ε ∧ P (Function.update x j t) := by
  let _ := isProbabilityMeasure_expMeasure (r := 1) one_pos
  filter_upwards [refresh h j] with x hx ε hε
  by_contra hn
  have hm : expMeasure 1 univ ≤ expMeasure 1 (Ioi (ε / 2)) := by
    apply measure_mono_ae
    filter_upwards [hx,TauCeti.Probability.ae_pos_expMeasure 1] with t ht hp _
    exact (half_lt_self hε).trans_le (le_of_not_gt fun hlt ↦ hn ⟨t,hp,hlt,ht⟩)
  rw [measure_univ,TauCeti.Probability.measure_Ioi_expMeasure one_pos,
    ite_eq_left (half_pos hε).le,one_mul] at hm
  have hl := (ENNReal.ofReal_lt_ofReal_iff one_pos).mpr
    (Real.exp_lt_one_iff.mpr (neg_neg_of_pos (half_pos hε)))
  rw [ENNReal.ofReal_one] at hl
  exact hl.not_ge hm

end Asymptotics.GB2Edge
end
