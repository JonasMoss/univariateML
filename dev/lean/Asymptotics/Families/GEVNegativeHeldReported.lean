module

public import Asymptotics.Families.GEVNegativeHeld

set_option linter.style.header false
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal Matrix InnerProductSpace

namespace Asymptotics.GEVRegular.Negative
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "F" => EuclideanSpace ℝ (Fin 2)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem shift_chart (e : Fin 2 ↪ Fin 3) (p v : V) (z : F) :
    Held.chart (Held.includeCoordinates e) (p+v) (Held.freeTruth e (p+v))
      (z+Held.freeTruth e v) =
    Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p) z+v := by
  have h : Held.freeTruth e (p+v)=Held.freeTruth e p+Held.freeTruth e v := by
    ext i; rfl
  rw [h]
  unfold Held.chart
  rw [show z+Held.freeTruth e v-(Held.freeTruth e p+Held.freeTruth e v) =
    z-Held.freeTruth e p by abel]
  abel

/-- Negative regular GEV in physical reported free coordinates at any
true upper endpoint, including all three possible single-coordinate holds. -/
theorem gev_held_mle_limit_near_at {p : V} (hp : p∈vectorInterior) (hzero : p 1=0)
    (a : ℝ) (s : IIDSample P (law (physicalV p))) (e : Fin 2 ↪ Fin 3)
    (m : EstimatorSequence Ω F)
    (slack : ℕ → Ω → ℝ) (hs0 : ∀ n w,0≤slack n w)
    (hs : TendstoInMeasure P slack atTop (fun _ ↦ 0))
    (hm : Frechet.ExtendedNearMaximizes s
      (fun x z ↦ gevVectorLog (x-a) (Held.chart (Held.includeCoordinates e)
        (gevReport p+locationShift a) (Held.freeTruth e (gevReport p+locationShift a)) z))
      (Held.chart (Held.includeCoordinates e) (gevReport p+locationShift a)
        (Held.freeTruth e (gevReport p+locationShift a)) ⁻¹' gevVectorDomain) m slack) :
    Consistent P m.estimate (Held.freeTruth e (gevReport p+locationShift a)) ∧
    Efficient P m.estimate (Held.freeTruth e (gevReport p+locationShift a))
      ((Reparam.targetInformation (gevJacobian p) (Frechet.information (p 0) (p 2))).submatrix e e) := by
  let v := Held.freeTruth e (locationShift a)
  let m₀ : EstimatorSequence Ω F := ⟨fun n w ↦ m.estimate n w-v,
    fun n ↦ (m.measurable_estimate n).sub_const _⟩
  let f := Held.chart (Held.includeCoordinates e) (gevReport p) (Held.freeTruth e (gevReport p))
  let g := Held.chart (Held.includeCoordinates e) (gevReport p+locationShift a)
    (Held.freeTruth e (gevReport p+locationShift a))
  have hfg (z : F) : g (z+v)=f z+locationShift a := shift_chart e _ _ _
  have hmem (z : F) : g (z+v)∈gevVectorDomain ↔ f z∈gevVectorDomain := by
    rw [hfg,shift_domain]
  have h₀ : Frechet.ExtendedNearMaximizes s (fun x z ↦ gevVectorLog x (f z))
      (f ⁻¹' gevVectorDomain) m₀ slack := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ measure_mono (fun w hw hgood ↦ by
      apply hw
      have he : m₀.estimate n w+v=m.estimate n w := sub_add_cancel _ _
      have hmD : f (m₀.estimate n w)∈gevVectorDomain := (hmem _).mp (he ▸ hgood.1)
      refine ⟨hmD,?_⟩
      intro z hz
      have hzD : f z∈gevVectorDomain := hz
      have H := hgood.2 (z+v) ((hmem z).mpr hzD)
      change (∑ i∈Finset.range n,gevVectorLog (s.obs i w-a) (g (z+v)))≤
        (∑ i∈Finset.range n,gevVectorLog (s.obs i w-a) (g (m.estimate n w)))+(slack n w:EReal) at H
      rw [← he] at H
      simp_rw [hfg,shift_log] at H
      exact H)
  have H := gev_held_mle_limit_near hp hzero s e m₀ slack hs0 hs h₀
  have ht : Held.freeTruth e (gevReport p+locationShift a)=Held.freeTruth e (gevReport p)+v := by
    ext i; rfl
  rw [ht]
  refine ⟨?_,H.2.1,?_⟩
  · have h := consistent_map H.1 (f:=fun q : F ↦ q+v)
      (continuous_id.add continuous_const).continuousAt
    change TendstoInMeasure P m.estimate atTop (fun _ ↦ Held.freeTruth e (gevReport p)+v)
    simpa [m₀] using h
  · have he : rootNError m.estimate (Held.freeTruth e (gevReport p)+v)=
        rootNError m₀.estimate (Held.freeTruth e (gevReport p)) := by
      funext n w
      unfold rootNError m₀
      congr 1
      change m.estimate n w-(Held.freeTruth e (gevReport p)+v) =
        m.estimate n w-v-Held.freeTruth e (gevReport p)
      abel
    unfold AsymptoticallyNormal
    rw [he]
    exact H.2.2

end Asymptotics.GEVRegular.Negative
end
