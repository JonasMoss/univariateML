module

public import Asymptotics.Families.PearsonIVSmall
public import Asymptotics.Basic.StrongFit
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Pearson IV attainment and consistency for every fitted coordinate set

The full-measure exclusion theorem localizes all candidates beating the
truth inside a compact ball in the proper domain. Measurable projection
transfers this to a probability statement for arbitrary global fits.
Selection uses the graph of exact finite-sample maximizers and therefore
does not require the true parameter as an argument.

## Deviations

The restrictions are closed relative to the proper domain, include the
truth and obey the fitted power rule. Eventual attainment does not settle
a deterministic sample's comparison against each possible escape.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory

namespace Asymptotics.PearsonIV.Mixed

noncomputable section

variable {p : V} {S : Set V}

theorem joint_cont : ContinuousOn (Function.uncurry L) (univ ×ˢ proper) := by
  let A := (univ : Set ℝ) ×ˢ proper
  have hc (i : Fin 4) : ContinuousOn (fun z : ℝ × V ↦ z.2 i) A :=
    ((EuclideanSpace.proj i : V →L[ℝ] ℝ).continuous.comp continuous_snd).continuousOn
  have hZ := (log_cont (g := fun _ ↦ 0) continuousOn_const).comp
    (f := Prod.snd) (s := A) continuous_snd.continuousOn (fun _ h ↦ h.2)
  have ht (g : ℝ × V → ℝ) (hg : ContinuousOn g A) :
      ContinuousOn (fun z ↦ UnivariateML.PearsonIV.tilt (z.2 2) (z.2 3)
        ((g z - z.2 0) / z.2 1)) A := by
    have hz := (hg.sub (hc 0)).div (hc 1) (fun _ h ↦ h.2.1.ne')
    have h := (continuousOn_const (c := (1 : ℝ))).add (hz.pow 2)
    exact ((h.log (fun z _ ↦ (show 0 < 1 + ((g z - z.2 0) / z.2 1)^2 by positivity).ne')).neg.mul
      (hc 2)).sub ((Real.continuous_arctan.comp_continuousOn hz).mul (hc 3))
  have hu := ht Prod.fst continuous_fst.continuousOn
  refine ((hu.sub (ht (fun _ ↦ 0) continuousOn_const)).add hZ).congr ?_
  intro z _
  simp only [Pi.add_apply,Pi.sub_apply,Function.comp_apply,Function.uncurry,L,
    UnivariateML.PearsonIV.logDensity]
  ring

theorem fit_model (hS : IsClosed S) : StrongFit.Model proper S L :=
  ⟨open_proper,hS,joint_cont.mono (prod_mono (subset_refl _) inter_subset_left)⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem separation (hp : p ∈ proper) (s : IIDSample P (law p)) (ha : allowed p (proper ∩ S)) :
    StrongFit.Exclusion s L (proper ∩ S) p :=
  fun _ he ↦ exclude hp s inter_subset_left ha he

theorem consistent (hp : p ∈ proper) (s : IIDSample P (law p)) (hS : IsClosed S)
    (ht : p ∈ S) (ha : allowed p (proper ∩ S)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s L (proper ∩ S) m) :
    Consistent P m.estimate p :=
  StrongFit.consistent (fit_model hS) ⟨hp,ht⟩ s (separation hp s ha) m hm

theorem eventual_fit (hp : p ∈ proper) (s : IIDSample P (law p)) (hS : IsClosed S)
    (ht : p ∈ S) (ha : allowed p (proper ∩ S)) :
    ∀ᵐ ω ∂P, ∀ᶠ n in atTop, ∃ q ∈ proper ∩ S,
      IsMaxOn (sampleLogLikelihood s L n ω) (proper ∩ S) q :=
  StrongFit.eventual_fit (fit_model hS) ⟨hp,ht⟩ s (separation hp s ha)

theorem strong (hp : p ∈ proper) (s : IIDSample P (law p)) (ha : allowed p (proper ∩ S)) :
    ∀ᵐ ω ∂P, ∀ q : ℕ → V, (∀ᶠ n in atTop, q n ∈ proper ∩ S ∧
      sampleLogLikelihood s L n ω p ≤ sampleLogLikelihood s L n ω (q n)) →
      Tendsto q atTop (𝓝 p) :=
  StrongFit.strong s (separation hp s ha)

theorem selection (hp : p ∈ proper) (s : IIDSample P (law p)) (hS : IsClosed S)
    (ht : p ∈ S) (ha : allowed p (proper ∩ S)) :
    ∃ m : EstimatorSequence Ω V,
      (∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ proper ∩ S ∧
        IsMaxOn (sampleLogLikelihood s L n ω) (proper ∩ S) (m.estimate n ω)) ∧
      (∀ᵐ ω ∂P, Tendsto (fun n ↦ m.estimate n ω) atTop (𝓝 p)) ∧
      MaximizesInProbability s L (proper ∩ S) m ∧ Consistent P m.estimate p :=
  StrongFit.selection (fit_model hS) ⟨hp,ht⟩ s (separation hp s ha)

end
end Asymptotics.PearsonIV.Mixed
end
