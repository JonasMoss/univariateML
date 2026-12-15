module

public import Asymptotics.Families.GenBetaJointMixed
public import Asymptotics.Families.GenBetaJointPhysical

set_option linter.style.header false

/-!
# Mixed-rate laws for global beta fits on the original observations

The trial endpoint coordinate is negative log width and the reported
error is in physical units. A single derivative gives the positive
factor for a free upper endpoint and the negative one for a free lower
endpoint. The Gaussian nuisance law is independent in either orientation.

## Deviations

The moving-edge shape is held in (1, 2]. The opposite endpoint is held
in the nonstandard family. Exact global maximization is required on
events of probability tending to one. The rate uses the mass coefficient
in the powered beta coordinate, so the limit includes inverse power.
-/

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
namespace Asymptotics.GenBetaJointLimits

open GenBetaPowerLocal GenBetaJoint GenBetaJointTransfer GenBetaJointMixed GenBetaFreeNuisance

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : V} {k : ℕ}

local notation "F" => EuclideanSpace ℝ (Fin k)

/-- Existence and the joint law for every measurable maximizing sequence.
The normalized first coordinate is multiplied by the signed width divided
by the power in the limit. The nuisance coordinates use their own units. -/
def Reported (P : Measure Ω) [IsProbabilityMeasure P] (p : V) (e : Fin k ↪ Fin 3)
    (t : ℝ) (U : ℝ → ℝ) (c : ℝ) (L : ℕ → Ω → ℝ × F → EReal)
    (r : ℕ → ℝ) (Q : Measure ℝ) [IsProbabilityMeasure Q] : Prop :=
  let D := region (chart t p e)
  (∃ m, ExactMaximum P L D m) ∧ ∀ m, ExactMaximum P L D m →
    TendstoInDistribution (fun n ω ↦
      (r n * (U (m.estimate n ω).1 - U t),
        sqrt (n : ℝ) • ((m.estimate n ω).2 - Held.freeTruth e p)))
      atTop (fun z : ℝ × F ↦ (c * (p 0)⁻¹ * z.1, z.2)) (fun _ ↦ P)
      (Q.prod (multivariateGaussian 0 (freeInformation p e)⁻¹))

private theorem reported (hp : p ∈ positiveDomain) (hq : 1 < p 2)
    (e : Fin k ↪ Fin 3) (he : ∀ i, e i ≠ 2) (t : ℝ)
    (s : IIDSample P (law p)) {U : ℝ → ℝ} {c : ℝ} (hU : HasDerivAt U (-c) t)
    (hUm : Measurable U) {L : ℕ → Ω → ℝ × F → EReal}
    (hl : ∀ m, ExactMaximum P L (region (chart t p e)) m ↔
      ExactMaximum P (extendedTotal s (criterion (chart t p e))) (region (chart t p e)) m)
    {r : ℕ → ℝ} (hr : Tendsto r atTop atTop) {Q : Measure ℝ} [IsProbabilityMeasure Q]
    (h : ∀ m, ExactMaximum P (extendedTotal s (criterion (chart t p e))) (region (chart t p e)) m →
      Consistent P m.estimate (t, Held.freeTruth e p) →
      TendstoInDistribution (fun n ω ↦ (r n * ((m.estimate n ω).1 - t),
        sqrt (n : ℝ) • ((m.estimate n ω).2 - Held.freeTruth e p)))
        atTop (Prod.map (fun u ↦ -(p 0)⁻¹ * u) id) (fun _ ↦ P)
        (Q.prod (multivariateGaussian 0 (freeInformation p e)⁻¹))) :
    Reported P p e t U c L r Q := by
  obtain ⟨m,hm⟩ := exists_fit hp hq e he t s
  refine ⟨⟨m,(hl m).mpr hm⟩,?_⟩
  intro v hv
  have hmax := (hl v).mp hv
  have ht := h v hmax (consistent hp hq e he t s v hmax)
  have hd := GenBetaJointLocal.delta_fst (m := fun n ω ↦ (v.estimate n ω).1)
    (Y := fun n ω ↦ sqrt (n : ℝ) • ((v.estimate n ω).2 - Held.freeTruth e p))
    hr (fun n ↦ (v.measurable_estimate n).fst.aemeasurable) hU hUm ht
  simpa only [Prod.map_fst, Prod.map_snd, id_eq, neg_mul, mul_neg, neg_neg, mul_assoc] using hd

/-- The endpoint Gaussian for the critical law uses the powered beta
density coefficient divided by two. -/
noncomputable def criticalLaw (p : V) :=
  gaussianReal 0 (GenBetaFreeCriticalJoint.coefficient p)⁻¹.toNNReal

instance (p : V) : IsProbabilityMeasure (criticalLaw p) := by unfold criticalLaw; infer_instance

noncomputable def fractionalLaw (p : V) :=
  (Endpoint.poissonLaw (p 2)).map (Endpoint.poissonRoot (p 2))

instance (p : V) : IsProbabilityMeasure (fractionalLaw p) :=
  (Measure.isProbabilityMeasure_map_iff (Endpoint.measurable_poissonRoot (p 2)).aemeasurable).mpr
    (Endpoint.poissonLaw_probability (p 2))

/-- A single likelihood on the original sample gives the two mixed-rate
limits, depending on the held edge shape. -/
def MixedLimits (P : Measure Ω) [IsProbabilityMeasure P] (p : V) (e : Fin k ↪ Fin 3)
    (t : ℝ) (U : ℝ → ℝ) (c : ℝ) (L : ℕ → Ω → ℝ × F → EReal) : Prop :=
  (p 2 = 2 → Reported P p e t U c L Endpoint.criticalRate (criticalLaw p)) ∧
  (1 < p 2 → p 2 < 2 →
    Reported P p e t U c L (GenBetaFreeFractionalJoint.rate p) (fractionalLaw p))

private theorem mixed (hp : p ∈ positiveDomain)
    (e : Fin k ↪ Fin 3) (he : ∀ i, e i ≠ 2) (t : ℝ)
    (s : IIDSample P (law p)) {U : ℝ → ℝ} {c : ℝ} (hU : HasDerivAt U (-c) t)
    (hUm : Measurable U) {L : ℕ → Ω → ℝ × F → EReal}
    (hl : ∀ m, ExactMaximum P L (region (chart t p e)) m ↔
      ExactMaximum P (extendedTotal s (criterion (chart t p e))) (region (chart t p e)) m) :
    MixedLimits P p e t U c L := by
  constructor
  · intro ha
    exact reported hp (by linarith) e he t s hU hUm hl Endpoint.criticalRate_atTop
      (critical_limit hp ha e he t s)
  · intro ha ha2
    exact reported hp ha e he t s hU hUm hl (r := GenBetaFreeFractionalJoint.rate p)
      (Edge.scale_tendsto (NSBetaEdge.edge hp.2.2 hp.2.1).1) (fractional_limit hp ha ha2 e he t s)

private theorem width_deriv (t : ℝ) :
    HasDerivAt (fun x : ℝ ↦ exp (-x)) (-exp (-t)) t := by
  simpa using (hasDerivAt_id' t).neg.exp

/-- Joint physical scale and free nuisance errors for generalized beta. -/
theorem physical_mixed (hp : p ∈ positiveDomain) (e : Fin k ↪ Fin 3)
    (he : ∀ i, e i ≠ 2) (t : ℝ) (s : IIDSample P (GenBetaEndpointGlobal.scaleLaw t p)) :
    MixedLimits P p e t (fun u ↦ exp (-u)) (exp (-t))
      (extendedTotal s (physicalLog t (chart t p e))) := by
  obtain ⟨v,hl⟩ := lift_physical t p (chart t p e) s
  exact mixed hp e he t v (width_deriv t) (by fun_prop) hl

/-- Either physical endpoint of a nonstandard beta, with power fixed at one.
Reflection estimates the lower endpoint and reverses the sign. -/
theorem physical_ns_mixed (hp : p ∈ positiveDomain) (hpow : p 0 = 1) (e : Fin k ↪ Fin 3)
    (he : ∀ i, e i ≠ 2) (hheld : (0 : Fin 3) ∉ range e) (h t : ℝ) (reflect : Bool)
    (s : IIDSample P ((betaMeasure (p 1) (p 2)).map
      (fun x ↦ if reflect then h - exp (-t) * x else h + exp (-t) * x))) :
    MixedLimits P p e t (fun u ↦ NSBetaOneEdge.physicalEndpoint h u reflect)
      (if reflect then -exp (-t) else exp (-t))
      (extendedTotal s (nsPhysicalLog h t reflect (chart t p e))) := by
  have hfix (z : ℝ × F) : (chart t p e z).2 0 = 1 :=
    (Held.chart_held e p z.2 hheld).trans hpow
  obtain ⟨v,hl⟩ := lift_nsPhysical hp hpow h t reflect (chart t p e) hfix s
  refine mixed hp e he t v ?_ ?_ hl
  · cases reflect
    · simpa [NSBetaOneEdge.physicalEndpoint] using (width_deriv t).const_add h
    · simpa [NSBetaOneEdge.physicalEndpoint] using (width_deriv t).const_sub h
  · cases reflect
    · exact measurable_const.add (measurable_exp.comp measurable_id.neg)
    · exact measurable_const.sub (measurable_exp.comp measurable_id.neg)

end Asymptotics.GenBetaJointLimits
end
