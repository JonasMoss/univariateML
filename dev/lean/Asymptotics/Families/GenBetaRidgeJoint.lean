module

public import Asymptotics.Families.GenBetaRidgeWinnerMark
public import Asymptotics.Families.GenBetaRidgeMarkTransfer

set_option linter.style.header false

/-! # The joint generalized beta estimator law at the exponential ridge

For either sign of the upper shape departure, the joint lower
rectangle probability factors in the limit. The factors describe a
uniform log-power exponent, a fair sign, a Gumbel log likelihood gain
and a standard Gaussian product rate. The endpoint is held fixed.

## Deviations

The data are standardized log distances with the unit exponential law.
The power and upper shape choices must be almost everywhere measurable.
The selected triple must maximize with probability tending to one.
The rectangle formulation uses outer probabilities and requires no
uniqueness or construction of a measurable selector.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GenBetaRidge
noncomputable section

open Face
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  (s : IIDSample P (expMeasure 1)) {a l q : ℕ → Ω → ℝ}
  (ha : ∀ n, AEMeasurable (a n) P) (hq : ∀ n, AEMeasurable (q n) P)
  (hw : ∀ᶠ i in highProbability P, Winner (fun j : Fin i.1 ↦ s.obs j i.2)
    (a i.1 i.2) (l i.1 i.2) (q i.1 i.2))

include ha hq hw

/-- The joint law in fitted coordinates. The sign is positive for
`true` and negative for `false`. The position cutoff may be any real. -/
theorem joint_limit (r : ℝ) (e : Bool) (x z : ℝ) :
    Tendsto (fun n ↦ P.real (fitted s a l q x z n ∩ chosen a q r e n))
      atTop (𝓝 (max 0 (min 1 r) / 2 * (exp (-exp (-x)) * (gaussianReal 0 1).real (Iic z)))) := by
  have hc : ContinuousAt
      (fun t ↦ max 0 (min 1 r) / 2 * (gumbelCDF (x + t) * normalCDF (z + t))) 0 := by
    have hn := normalCDF_continuous
    unfold gumbelCDF
    fun_prop
  have h := hp_sandwich (P := P)
    (A := fun t n ↦ total s (x + t) (z + t) n ∩ chosen a q r e n)
    (B := fun n ↦ fitted s a l q x z n ∩ chosen a q r e n)
    hc (fun t ↦ retained_mark s ha hq hw r e (x + t) (z + t))
  simp only [add_zero] at h
  apply h
  · intro t ht
    filter_upwards [fitted_bounds s hw (lt_add_of_pos_right x ht) (lt_add_of_pos_right z ht)]
      with i hi
    exact fun hw ↦ ⟨hi.2 hw.1, hw.2⟩
  · intro t ht
    filter_upwards [fitted_bounds s hw (add_lt_of_neg_right (a := x) ht)
      (add_lt_of_neg_right (a := z) ht)] with i hi
    exact fun hw ↦ ⟨hi.1 hw.1, hw.2⟩

#print axioms joint_limit

end
end Asymptotics.GenBetaRidge
end
