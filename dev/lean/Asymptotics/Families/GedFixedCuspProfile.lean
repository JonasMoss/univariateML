module

public import Asymptotics.Families.GedSubunitLocation
public import Asymptotics.Families.GedCuspL2

set_option linter.style.header false
public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal

namespace Asymptotics.GedSubunit

/-- The finite-sample ordering in the location coordinate does not depend
on the positive kernel width. This is the exact profile transfer, including
nonunique maximizers at observation knots. -/
theorem location_order_width {n : ℕ} (x : Fin n → ℝ) {v a b t u : ℝ}
    (ha : 0 < a) (hb : 0 < b) :
    finLogLikelihood logDensity x (t,a,v) ≤ finLogLikelihood logDensity x (u,a,v) ↔
      finLogLikelihood logDensity x (t,b,v) ≤ finLogLikelihood logDensity x (u,b,v) := by
  simp only [Ged.finLogLikelihood_eq, UnivariateML.TwoPieceGED.kernelLogLik]
  have hsum (w μ : ℝ) (hw : 0 < w) :
      ∑ i, (|x i-μ|/w)^v = (∑ i, |x i-μ|^v)/w^v := by
    simp_rw [div_rpow (abs_nonneg _) hw.le]
    rw [Finset.sum_div]
  rw [hsum a t ha,hsum a u ha,hsum b t hb,hsum b u hb]
  rw [sub_le_sub_iff_left, sub_le_sub_iff_left]
  rw [div_le_div_iff_of_pos_right (rpow_pos_of_pos ha v),
    div_le_div_iff_of_pos_right (rpow_pos_of_pos hb v)]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- A joint fit projects to an exact location fit at any fixed positive width. -/
theorem joint_location_maximizes {p : Parameter} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2))
      {q | 0<q.2} m) :
    MaximizesInProbability sample (fun x t ↦ logDensity x (t,p.2.1,p.2.2))
      univ ⟨fun n ω ↦ (m.estimate n ω).1,fun n ↦ (m.measurable_estimate n).fst⟩ := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hbad hfit
  apply hbad
  refine ⟨mem_univ _,?_⟩
  intro t _
  have h := hfit.2 (show (t,(m.estimate n ω).2) ∈ {q : ℝ × ℝ | 0<q.2} from hfit.1)
  change sampleLogLikelihood sample (fun (x : ℝ) (q : ℝ × ℝ) ↦ logDensity x (q.1,q.2,p.2.2)) n ω
    (t,(m.estimate n ω).2) ≤ _ at h
  change sampleLogLikelihood sample (fun x q ↦ logDensity x (q,p.2.1,p.2.2)) n ω t ≤ _
  rw [sampleLogLikelihood_eq_fin,sampleLogLikelihood_eq_fin] at h ⊢
  exact (location_order_width (fun i : Fin n ↦ sample.obs i ω) hfit.1 hp.1).mp h

/-- Location consistency under joint estimation of location and width,
with arbitrary positive held shape. The result is exact-MLE based, not an
oracle assuming the scale estimator is already consistent. -/
theorem joint_location_consistent {p : Parameter} (hp : p∈domain)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω (ℝ × ℝ))
    (hm : MaximizesInProbability sample (fun x q ↦ logDensity x (q.1,q.2,p.2.2))
      {q | 0<q.2} m) :
    Consistent P (fun n ω ↦ (m.estimate n ω).1) p.1 := by
  let a : EstimatorSequence Ω ℝ :=
    ⟨fun n ω ↦ (m.estimate n ω).1,fun n ↦ (m.measurable_estimate n).fst⟩
  apply location_consistent hp sample a
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hbad hfit
  apply hbad
  refine ⟨mem_univ _,?_⟩
  intro t _
  have h := hfit.2 (show (t,(m.estimate n ω).2) ∈ {q : ℝ × ℝ | 0<q.2} from hfit.1)
  change sampleLogLikelihood sample (fun (x : ℝ) (q : ℝ × ℝ) ↦ logDensity x (q.1,q.2,p.2.2)) n ω
    (t,(m.estimate n ω).2) ≤ _ at h
  change sampleLogLikelihood sample (fun x q ↦ logDensity x (q,p.2.1,p.2.2)) n ω t ≤ _
  rw [sampleLogLikelihood_eq_fin,sampleLogLikelihood_eq_fin] at h ⊢
  exact (location_order_width (fun i : Fin n ↦ sample.obs i ω) hfit.1 hp.1).mp h

end Asymptotics.GedSubunit
end
