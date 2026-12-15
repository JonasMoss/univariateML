module

public import Asymptotics.Families.GenBetaJointBasic
public import Asymptotics.Families.NSBetaOneEdgeLocal

set_option linter.style.header false

/-!
# Physical likelihoods on generalized and nonstandard beta charts

The same transformed sample supports comparison of all candidate fits.
The Jacobian adds a finite data term, so the sets of maximizers agree
even when some trial likelihoods vanish.

## Deviations

The generalized beta chart takes the shift in negative log scale. The
nonstandard beta chart uses the shift in negative log width with one
endpoint fixed and power held at one. Reflection swaps the beta shapes.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real

namespace Asymptotics.GenBetaJoint

open GenBetaPowerLocal GenBetaMoving

variable {Ω E : Type*} [MeasurableSpace Ω] {P : Measure Ω}

noncomputable def physicalLog (t : ℝ) (φ : E → ℝ × V) (x : ℝ) (z : E) :=
  let b := exp (-(t + (φ z).1))
  let v := (φ z).2
  if 0 < x ∧ x < b then
    (UnivariateML.Endpoint2GeneralizedBeta.logLik
      (fun _ : Fin 1 ↦ x) b (v 1) (v 2) (v 0) : EReal)
  else ⊥

noncomputable def nsPhysicalLog (h t : ℝ) (reflect : Bool) (φ : E → ℝ × V) (x : ℝ) (z : E) :=
  let d := if reflect then h - x else x - h
  let b := exp (-(t + (φ z).1))
  let v := (φ z).2
  if 0 < d ∧ d < b then
    if reflect then
      (UnivariateML.NonstandardBeta.logLik (fun _ : Fin 1 ↦ x)
        (h - b) h (v 2, v 1) : EReal)
    else
      (UnivariateML.NonstandardBeta.logLik (fun _ : Fin 1 ↦ x)
        h (h + b) (v 1, v 2) : EReal)
  else ⊥

private theorem dossier_add (t y : ℝ) (φ : E → ℝ × V) (z : E) :
    dossierLog t y (report (t + (φ z).1) (φ z).2) =
      criterion φ y z + ((t + exp y : ℝ) : EReal) := by
  rw [dossierLog, ← dossier_fitLog, fitLog_eq, report_zero, report_tail, criterion]
  have he : density (t + (φ z).1) (φ z).2 (t + exp y) = density (φ z).1 (φ z).2 (exp y) := by
    simp only [density, add_lt_add_iff_left, add_sub_add_left_eq_sub]
  rw [he]

theorem physicalLog_eq (t y : ℝ) (φ : E → ℝ × V) (z : E) :
    physicalLog t φ (exp (-(t + exp y))) z =
      criterion φ y z + ((t + exp y : ℝ) : EReal) := by
  rw [← dossier_add]
  simp only [physicalLog, dossierLog, and_iff_right (exp_pos _)]
  rfl

theorem nsPhysicalLog_eq (h t y : ℝ) (reflect : Bool) (φ : E → ℝ × V)
    (hheld : ∀ z, (φ z).2 0 = 1) (z : E) (hz : z ∈ region φ) :
    nsPhysicalLog h t reflect φ (NSBetaOneEdge.datum h t y reflect) z =
      criterion φ y z + ((t + exp y : ℝ) : EReal) := by
  rw [← dossier_add, ← NSBetaOneEdge.dossier_eq_genbeta h t y reflect _
    (hheld z) hz.2.1 hz.2.2]
  cases reflect <;> simp [nsPhysicalLog, NSBetaOneEdge.dossierLog, NSBetaOneEdge.datum,
    NSBetaOneEdge.physicalEndpoint, exp_pos, report] <;> rfl

variable [MeasurableSpace E]

private theorem max_iff {p : V} {μ : Measure ℝ} (t : ℝ) (φ : E → ℝ × V)
    (s : IIDSample P μ) (v : IIDSample P (law p)) (L : ℝ → E → EReal)
    (he : ∀ᵐ ω ∂P, ∀ i z, z ∈ region φ →
      L (s.obs i ω) z = criterion φ (v.obs i ω) z + ((t + exp (v.obs i ω) : ℝ) : EReal))
    (m : EstimatorSequence Ω E) :
    ExactMaximum P (extendedTotal s L) (region φ) m ↔
      ExactMaximum P (extendedTotal v (criterion φ)) (region φ) m := by
  unfold ExactMaximum
  have heq (n : ℕ) :
      P {ω | ¬ (m.estimate n ω ∈ region φ ∧
        IsMaxOn (extendedTotal s L n ω) (region φ) (m.estimate n ω))} =
      P {ω | ¬ (m.estimate n ω ∈ region φ ∧
        IsMaxOn (extendedTotal v (criterion φ) n ω) (region φ) (m.estimate n ω))} := by
    apply measure_congr
    filter_upwards [he] with ω hω
    have hsum (z : E) (hz : z ∈ region φ) :
        extendedTotal s L n ω z = extendedTotal v (criterion φ) n ω z +
          ((∑ i ∈ Finset.range n, (t + exp (v.obs i ω)) : ℝ) : EReal) := by
      rw [Frechet.coe_sum_ereal]
      simp only [extendedTotal, fun i ↦ hω i z hz, Finset.sum_add_distrib]
    simp only [IsMaxOn, IsMaxFilter, eventually_principal]
    apply not_congr
    apply and_congr_right
    intro hm
    exact forall_congr' fun z ↦ forall_congr' fun hz ↦ by
      rw [hsum z hz, hsum _ hm]
      exact (EReal.addLECancellable_coe _).add_le_add_iff_right
  simp_rw [heq]

theorem lift_physical (t : ℝ) (p : V) (φ : E → ℝ × V)
    (s : IIDSample P (GenBetaEndpointGlobal.scaleLaw t p)) :
    ∃ v : IIDSample P (law p), ∀ m,
      ExactMaximum P (extendedTotal s (physicalLog t φ)) (region φ) m ↔
        ExactMaximum P (extendedTotal v (criterion φ)) (region φ) m := by
  have hf : Measurable (fun y : ℝ ↦ exp (-(t + exp y))) := by fun_prop
  have hg : Measurable (fun x : ℝ ↦ log (-log x - t)) := by fun_prop
  obtain ⟨v, hv⟩ := IIDSample.lift_map (ν := law p) hf hg (by intro y; simp) rfl s
  refine ⟨v, max_iff t φ s v _ ?_⟩
  filter_upwards [hv] with ω hw
  intro i z _
  rw [← hw i]
  exact physicalLog_eq t _ φ z

theorem lift_nsPhysical {p : V} (hp : p ∈ positiveDomain) (hpow : p 0 = 1)
    (h t : ℝ) (reflect : Bool) (φ : E → ℝ × V) (hheld : ∀ z, (φ z).2 0 = 1)
    (s : IIDSample P ((betaMeasure (p 1) (p 2)).map
      (fun x ↦ if reflect then h - exp (-t) * x else h + exp (-t) * x))) :
    ∃ v : IIDSample P (law p), ∀ m,
      ExactMaximum P (extendedTotal s (nsPhysicalLog h t reflect φ)) (region φ) m ↔
        ExactMaximum P (extendedTotal v (criterion φ)) (region φ) m := by
  have hf : Measurable (fun y ↦ NSBetaOneEdge.datum h t y reflect) := by
    unfold NSBetaOneEdge.datum
    cases reflect <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  let g (x : ℝ) := log (-log (if reflect then h - x else x - h) - t)
  have hg : Measurable g := by
    unfold g
    cases reflect <;> simp only [Bool.false_eq_true, ↓reduceIte] <;> fun_prop
  have hi : Function.LeftInverse g (fun y ↦ NSBetaOneEdge.datum h t y reflect) := by
    intro y
    cases reflect <;> simp [g, NSBetaOneEdge.datum]
  obtain ⟨v, hv⟩ := IIDSample.lift_map hf hg hi
    (NSBetaOneEdge.datum_law hp hpow h t reflect).symm s
  refine ⟨v, max_iff t φ s v _ ?_⟩
  filter_upwards [hv] with ω hw
  intro i z hz
  rw [← hw i]
  exact nsPhysicalLog_eq h t _ reflect φ hheld z hz

end Asymptotics.GenBetaJoint
end
