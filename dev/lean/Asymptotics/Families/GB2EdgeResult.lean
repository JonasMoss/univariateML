module

public import Asymptotics.Families.GB2EdgeWinner
public import Asymptotics.Families.GB2EdgeDecision
public import Asymptotics.Families.GB2EdgeIndependence

set_option linter.style.header false

/-! # Joint iid limit and hard-selection probability on the GB2 edge

The limiting report is defined directly on the spacing space, independently
of the approximating estimators. The scaled minimum is independent of that
report. The Gaussian fluctuation is independent of the full path.

## Deviations

The iid theorem requires measurable sorted-sample reports and the coupled
fit conditions. Selection probabilities use a binary hard indicator.
Separate decisions on the open axes are outside this result.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Edge
noncomputable section

theorem minimum_independent : IndepFun (fun x : Path ↦ x 0) winner stdExpSpace :=
  first_independent winner_measurable winner_spec

def hardProbability := stdExpSpace {x | (winner x).2.2.2.2 = 1}

theorem hard_upper : hardProbability ≤ 1 - ENNReal.ofReal (exp (-4)) := by
  let A := {x | 0 < (winner x).2.2.2.1}
  have hm : MeasurableSet A := measurableSet_lt measurable_const winner_measurable.snd.snd.snd.fst
  have hl : ENNReal.ofReal (exp (-4)) ≤ stdExpSpace A := by
    have ht := winner_tail winner_ae (le_refl (0:ℝ))
    norm_num at ht
    exact ht
  have hu : hardProbability ≤ stdExpSpace Aᶜ := by
    apply measure_mono_ae
    filter_upwards [arrival_ae] with x hx
    obtain ⟨q,_,hq⟩ := winner_spec x hx
    cases q <;> simp [A,hq,report,limit]
  rw [prob_compl_eq_one_sub hm] at hu
  exact hu.trans (tsub_le_tsub_left hl _)

theorem hard_lt_one : hardProbability < 1 := by
  apply hard_upper.trans_lt
  exact ENNReal.sub_lt_self (by norm_num) (by norm_num) (by positivity)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P (expMeasure 1)) (f : ∀ n : ℕ, (Fin n → ℝ) → Statistic)
    (hm : ∀ n, Measurable (f n)) (hc : ∀ᵐ x ∂stdExpSpace, CoupledFit (fun n ↦ f n ∘ row n) x)

include hm hc in
theorem joint_law :
    TendstoInDistribution (fun n ω ↦ standardize n (f n (OrderedArrivals.ordered s n ω))) atTop
      (fun z : Path × ℝ ↦ (z.1 0, winner z.1, z.2))
      (fun _ ↦ P) (stdExpSpace.prod (gaussianReal 0 1)) := by
  obtain ⟨W,_,hw,ht⟩ := iid_law_of_fit s f hm hc
  have he : W =ᵐ[stdExpSpace] winner := by
    filter_upwards [arrival_ae,hw] with x hx he
    obtain ⟨q,hq,hv⟩ := winner_spec x hx
    exact (he q hq).trans hv.symm
  apply ht.congr (fun n ↦ EventuallyEq.rfl)
  have hp : MeasurePreserving Prod.fst (stdExpSpace.prod (gaussianReal 0 1)) stdExpSpace :=
    measurePreserving_fst
  filter_upwards [hp.quasiMeasurePreserving.ae he] with z hz
  simp [hz]

include hm hc in
theorem selection_probability
    (hb : ∀ n, ∀ᵐ ω ∂P, (f n (OrderedArrivals.ordered s n ω)).2.1.2.2.2.2 = 0 ∨
      (f n (OrderedArrivals.ordered s n ω)).2.1.2.2.2.2 = 1) :
    Tendsto (fun n ↦ P {ω | (f n (OrderedArrivals.ordered s n ω)).2.1.2.2.2.2 = 1})
      atTop (𝓝 hardProbability) := by
  apply hard_probability winner_measurable _ _ (joint_law s f hm hc)
  · exact hb
  filter_upwards [arrival_ae] with x hx
  obtain ⟨q,_,hq⟩ := winner_spec x hx
  cases q <;> simp [hq,report]

end
end Asymptotics.GB2Edge
end
