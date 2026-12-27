module

public import Asymptotics.Families.FKMLShiftSum
public import Asymptotics.Families.FKMLShiftCompare
public import Asymptotics.Families.FKMLShiftWeak
import Asymptotics.Families.FKMLSlowNormal
import Asymptotics.Families.FKMLSlowAtom
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Joint location and slow-shape MLE at one fractional FKML endpoint

## Deviations
Issue #114. Scale and the fractional shape are held at truth. The global
maximizer is measurable and eventually optimal almost surely. Either side
may be fractional, and the slow shape may be on the lower constraint.
-/

@[expose] public section
noncomputable section
open Real Set MeasureTheory Filter Topology RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.FKMLRegular
namespace Asymptotics.FKMLMixed
open ProbabilityTheory Asymptotics.Endpoint

attribute [local instance] poissonLaw_probability

private theorem measurable_slowProjection (t r : ℝ) : Measurable (slowProjection t r) := by
  unfold slowProjection
  by_cases h : r = -1 <;> simp only [h, ↓reduceIte] <;> fun_prop

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {q : Chart}
variable {a b : Option ℝ} {Q : ℕ → Ω → Chart} [IsProbabilityMeasure P]

/-- A joint endpoint and central score limit for a reference fit transfers
to the joint MLE after the two errors have been compared. -/
theorem slow_limit_of_peak_close (s : IIDSample P unitLaw) (d : Bool)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    {B : ℕ → Ω → Chart} (hm : ∀ n, AEMeasurable (Q n) P)
    (hpB : PeakLaw (gaps s d q) (scaledShift d q B) (central s d q))
    (hc : CloseLS s d q Q B) :
    TendstoInDistribution (fun n w ↦ (scaledShift d q Q n w, slowError d q Q n w)) atTop
      (Prod.map (poissonRoot (1 / (orient d q).2.1))
        (slowProjection (orient d q).2.1 (orient d q).2.2)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (gaussianReal 0 (info (orient d q).2.1 (orient d q).2.2 2 2).toNNReal)) := by
  have hj := weak_of_peak_close s d ht hr hm hpB hc
  let t := (orient d q).2.1
  let r := (orient d q).2.2
  have hg : MeasurePreserving (fun z : V ↦ z 2) (multivariateGaussian 0 (info t r))
      (gaussianReal 0 (info t r 2 2).toNNReal) :=
    measurePreserving_eval_multivariateGaussian (μ := (0 : V))
      (moments ht hr).posDef.posSemidef
  have hm' : Measurable (Prod.map (poissonRoot (1 / t)) (slowProjection t r)) :=
    (measurable_poissonRoot _).prodMap (measurable_slowProjection t r)
  refine ⟨hj.forall_aemeasurable, hm'.aemeasurable, ?_⟩
  have he : ((poissonLaw (1 / t)).prod (multivariateGaussian 0 (info t r))).map
      (fun z : PoissonSpace × V ↦ (poissonRoot (1 / t) z.1, slowProjection t r (z.2 2))) =
      ((poissonLaw (1 / t)).prod (gaussianReal 0 (info t r 2 2).toNNReal)).map
        (Prod.map (poissonRoot (1 / t)) (slowProjection t r)) := by
    have hprod := Measure.map_prod_map (poissonLaw (1 / t)) (multivariateGaussian 0 (info t r))
      measurable_id hg.measurable
    rw [Measure.map_id, hg.map_eq] at hprod
    rw [hprod, Measure.map_map hm' (measurable_id.prodMap hg.measurable)]
    rfl
  have hl := hj.tendsto
  unfold t r at he
  rw! [he] at hl
  exact hl

/-- The outward endpoint error at rate n^t and slow-shape error at rate
√n have independent limits. The second is projected at the lower face. -/
theorem location_slow_limit (s : IIDSample P unitLaw) (d : Bool) (hq : q ∈ domain)
    (ht : (orient d q).2.1 ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : (orient d q).2.2 ∈ Ico (-1 : ℝ) (1 / 2))
    (hd : side d a b = some (orient d q).2.1) (hr' : side d b a = none)
    (hm : ∀ n, AEMeasurable (Q n) P) (hf : GlobalFit s hq (some q.1.2) a b Q) :
    TendstoInDistribution (fun n w ↦ (scaledShift d q Q n w, slowError d q Q n w)) atTop
      (Prod.map (poissonRoot (1 / (orient d q).2.1))
        (slowProjection (orient d q).2.1 (orient d q).2.2)) (fun _ ↦ P)
      ((poissonLaw (1 / (orient d q).2.1)).prod
        (gaussianReal 0 (info (orient d q).2.1 (orient d q).2.2 2 2).toNNReal)) := by
  obtain ⟨B, hmB, hfB⟩ := location_reference s hq
  have h := bound_ls (fromSide s d) (orient_domain d hq) ht hr
  have hcompare := compare_ls s d hq ht hr hd hr' hf hfB h
  have hclose := close_of_compare s d hq ht hr hd hf hfB hcompare
  exact slow_limit_of_peak_close s d ht hr hm (location_peak s d hq ht hr hmB hfB) hclose

/-- The interior joint limit factors into the endpoint law and a normal
law with variance equal to the reciprocal of the slow information. -/
theorem location_slow_interior {t r : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1)
    (hr : r ∈ Ioo (-1 : ℝ) (1 / 2)) :
    ((poissonLaw (1 / t)).prod (gaussianReal 0 (info t r 2 2).toNNReal)).map
        (Prod.map (poissonRoot (1 / t)) (slowProjection t r)) =
      ((poissonLaw (1 / t)).map (poissonRoot (1 / t))).prod
        (gaussianReal 0 ((info t r 2 2)⁻¹).toNNReal) := by
  rw [← Measure.map_prod_map _ _ (measurable_poissonRoot _) (measurable_slowProjection t r),
    slow_normal_law ht hr]

/-- In the limiting law at the lower face, half of the endpoint mass in
each set lies on the axis where the slow-shape error is zero. -/
theorem location_slow_boundary {t : ℝ} (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (A : Set ℝ) :
    (((poissonLaw (1 / t)).prod (gaussianReal 0 (info t (-1) 2 2).toNNReal)).map
        (Prod.map (poissonRoot (1 / t)) (slowProjection t (-1)))) (A ×ˢ {0}) =
      ((poissonLaw (1 / t)).map (poissonRoot (1 / t))) A * (1 / 2) := by
  rw [← Measure.map_prod_map _ _ (measurable_poissonRoot _) (measurable_slowProjection t (-1)),
    Measure.prod_prod, slow_boundary_atom ht]

end Asymptotics.FKMLMixed
