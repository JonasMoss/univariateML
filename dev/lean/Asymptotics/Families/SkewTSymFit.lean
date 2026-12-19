module

public import Asymptotics.Families.SkewTSymChart

set_option linter.style.header false

/-! # Global skew-t fits in centred coordinates

The compactified likelihood and the centred criterion agree at each
finite-slant point. Transfer the full and face-restricted maximizers
on the common localization event. The transformation preserves the
reciprocal degrees of freedom exactly.

## Deviations

The probability statements concern standard normal truth. Estimators
may use arbitrary measurable fallbacks on exceptional events of
vanishing probability.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.SkewTSym
open Twopiece3NormalDirect (N V domain ell)
open Singular.SkewNormal (truth direct_truth_mem toCentered toDirect toCentered_mem
  continuous_toCentered toDirect_toCentered toCentered_toDirect)
open SkewTFace (Choice center target direct reported nullSet)
open SkewNormalInterior (law)
open Face

noncomputable section

def nuisance (q : V) : N := WithLp.toLp 2 ![q 0, q 1, q 2]

def invChart (q : V) : V :=
  let p := toCentered (nuisance q)
  WithLp.toLp 2 ![p 0, p 1 - 1 + q 3, p 2, q 3]

theorem continuous_invChart : Continuous invChart := by
  have hn : Continuous nuisance := by unfold nuisance; fun_prop
  have h := continuous_toCentered.comp hn
  unfold invChart
  dsimp only
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  have hc (j : Fin 3) : Continuous (fun q ↦ toCentered (nuisance q) j) :=
    (PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) j).comp h
  fin_cases i
  · exact hc 0
  · exact ((hc 1).sub continuous_const).add (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 3)
  · exact hc 2
  · exact PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) 3

theorem invChart_last (q : V) : invChart q 3 = q 3 := rfl

theorem ctr_invChart (q : V) : ctr (invChart q) = toCentered (nuisance q) := by
  ext i
  fin_cases i <;> simp [ctr, invChart]
  ring

theorem invChart_mem {q : V} (hq : q ∈ domain) : invChart q ∈ space := by
  refine ⟨?_, hq.2⟩
  rw [ctr_invChart]
  exact toCentered_mem hq.1

theorem phys_invChart (q : V) : phys (invChart q) = q := by
  rw [phys, Supp3STSymmetric.directPoint, ctr_invChart, toDirect_toCentered, invChart_last]
  ext i
  fin_cases i <;> simp [Twopiece3NormalDirect.truth, Supp3STDirectLip.axis, nuisance]

theorem nuisance_phys (r : V) : nuisance (phys r) = toDirect (ctr r) := by
  ext i
  fin_cases i <;> simp [nuisance, phys, Supp3STSymmetric.directPoint,
    Twopiece3NormalDirect.truth, Supp3STDirectLip.axis]

theorem invChart_phys {r : V} (hr : r ∈ space) : invChart (phys r) = r := by
  unfold invChart
  rw [nuisance_phys, toCentered_toDirect hr.1]
  ext i
  fin_cases i <;> simp [ctr, phys_last]
  ring

theorem invChart_target : invChart (target truth) = 0 := by
  have h : target truth = phys 0 := phys_zero.symm
  rw [h, invChart_phys zero_mem]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
  {m : EstimatorSequence Ω V} {s : IIDSample P (law truth)} {K : Set V}

def centered (m : EstimatorSequence Ω V) : EstimatorSequence Ω V :=
  ⟨fun n ω ↦ invChart ((reported m).estimate n ω),
    fun n ↦ continuous_invChart.measurable.comp ((reported m).measurable_estimate n)⟩

theorem centered_last (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :
    (centered m).estimate n ω 3 = m.estimate n ω 3 := rfl

theorem centered_phys (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :
    phys ((centered m).estimate n ω) = (reported m).estimate n ω :=
  phys_invChart _

theorem centered_log (s : IIDSample P (law truth)) (m : EstimatorSequence Ω V) (n : ℕ) (ω : Ω) :
    sampleLogLikelihood s obj n ω ((centered m).estimate n ω) =
      sampleLogLikelihood s ell n ω ((reported m).estimate n ω) := by
  simp only [sampleLogLikelihood, obj, centered_phys]

variable [IsProbabilityMeasure P]

theorem consistent (hc : center truth ∈ K) (hm : Choice K s m) :
    Consistent P (centered m).estimate 0 := by
  rw [Consistent, tendstoInMeasure_iff_dist]
  intro ε hε
  obtain ⟨δ, hδ, h⟩ := Metric.continuousAt_iff.mp
    (continuous_invChart.continuousAt (x := target truth)) ε hε
  rw [invChart_target] at h
  have hw : ∀ᶠ i in highProbability P, dist ((centered m).estimate i.1 i.2) 0 < ε := by
    filter_upwards [hm, SkewTFace.winners direct_truth_mem s hδ] with i hi hw
    exact h (hw K hc _ hi).2
  simpa only [not_lt] using highProbability_iff.mp hw

theorem maximizes (hk : K = univ ∨ K = nullSet) (hm : Choice K s m) :
    MaximizesInProbability s obj (space ∩ K) (centered m) := by
  have hw : ∀ᶠ i in highProbability P, (reported m).estimate i.1 i.2 ∈ domain ∩ K ∧
      IsMaxOn (sampleLogLikelihood s ell i.1 i.2) (domain ∩ K) ((reported m).estimate i.1 i.2) :=
    SkewTFace.maximizes direct_truth_mem hk hm
  refine (highProbability_iff (P := P) (Q := fun i ↦ (centered m).estimate i.1 i.2 ∈ space ∩ K ∧
    IsMaxOn (sampleLogLikelihood s obj i.1 i.2) (space ∩ K) ((centered m).estimate i.1 i.2))).mp ?_
  filter_upwards [hw] with i hi
  refine ⟨⟨invChart_mem hi.1.1, ?_⟩, isMaxOn_iff.mpr ?_⟩
  · rcases hk with rfl | rfl
    · exact mem_univ _
    exact hi.1.2
  intro r hr
  have hK : phys r ∈ K := by
    rcases hk with rfl | rfl
    · exact mem_univ _
    exact (phys_last r).trans hr.2
  rw [centered_log]
  exact hi.2 ⟨phys_mem hr.1, hK⟩

theorem full_max (hm : Choice univ s m) :
    MaximizesInProbability s obj space (centered m) := by
  simpa only [inter_univ] using maximizes (Or.inl rfl) hm

theorem null_max (hm : Choice nullSet s m) :
    MaximizesInProbability s obj (space ∩ nullSet) (centered m) :=
  maximizes (Or.inr rfl) hm

end
end Asymptotics.SkewTSym
end
