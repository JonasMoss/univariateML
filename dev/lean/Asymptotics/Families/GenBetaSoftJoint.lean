module

public import Asymptotics.Families.LeftGammaJointFit
public import Asymptotics.Face.JointDecision

set_option linter.style.header false

/-! # Exact sharp decisions for approximate profile maximizers

The joint left gamma race for approximate maximizers is
`LeftGammaJointFit.Approx`. A gap above zero in the fitted width turns
it into an exact hard-branch indicator.

## Deviations

Replacing the bulk score by the fitted rate needs negligible
inverse-rate error. Deciding exact zero requires the width gap.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.GenBetaSoft
open LeftGammaRace LeftGammaJointRace LeftGammaClosure
open LeftGammaJointFit (globalJoint globalJoint_meas)
export LeftGammaJointFit (Approx)
open Twopiece4GedPathLaw Twopiece4GedGlobalPoisson Twopiece4GedProfilePath Twopiece4UniformSoftmin
open Face (highProbability highProbability_iff highProbability_atTop)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {a : ℝ}

theorem endpoint_width_limit (ha : 0 < a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ × ℝ)) (hm : Approx s m) :
    TendstoInDistribution (fun n w ↦ ((m.estimate n w).2,endpointEstimate s m n w))
      atTop globalTuple (fun _ ↦ P) law := by
  have h := (hm.endpoint_width_joint ha).continuous_comp continuous_fst
  refine ⟨h.forall_aemeasurable, globalTuple_aemeasurable, ?_⟩
  have hT : jointLaw.map (Prod.fst ∘ globalJoint) = law.map globalTuple := by
    change jointLaw.map (globalTuple ∘ Prod.fst) = _
    have he : jointLaw.map Prod.fst = law := by simp [jointLaw]
    have hm' : AEMeasurable globalTuple (jointLaw.map Prod.fst) := by
      rw [he]
      exact globalTuple_aemeasurable
    rw [← AEMeasurable.map_map_of_aemeasurable hm' measurable_fst.aemeasurable, he]
  simpa only [hT] using! h.tendsto

private theorem gap_equiv {x : ℝ} (h : x = 0 ∨ 1 / 2 ≤ x) :
    x - 1/4 ≠ 0 ∧ (x = 0 ↔ x - 1/4 ≤ 0) := by
  rcases h with h | h <;> refine ⟨?_, ?_, ?_⟩ <;> intros <;> linarith

theorem hardBranch_limit (ha : 0 < a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ × ℝ)) (hm : Approx s m)
    (hgap : ∀ᶠ i in highProbability P, (m.estimate i.1 i.2).2 = 0 ∨
      1 / 2 ≤ (m.estimate i.1 i.2).2) :
    TendstoInDistribution (fun n w ↦ hardBranch (m.estimate n w).2)
      atTop (fun z ↦ hardBranch (globalShape z)) (fun _ ↦ P) law := by
  have h := endpoint_width_limit ha s m hm
  have hh := Face.joint_of_sign h (f := fun y ↦ y.1 - 1/4) (by fun_prop)
    (limit_width_gap.mono fun _ hy ↦ (gap_equiv hy).1)
    (A := fun n w ↦ (m.estimate n w).2 = 0)
    (fun n ↦ measurableSet_eq_fun (m.measurable_estimate n).snd measurable_const)
    (hgap.mono fun _ hy ↦ (gap_equiv hy).2)
  apply (hh.continuous_comp continuous_snd).congr (fun n ↦ ae_of_all _ fun _ ↦ rfl)
  filter_upwards [limit_width_gap] with z hz
  exact if_congr (gap_equiv hz).2.symm rfl rfl

/-- The gap supplies an exact hard indicator in the full joint law.
The endpoint in this theorem is the one from the profiled gamma proxy. -/
theorem selected_joint_limit (ha : 0 < a) (s : IIDSample P (expMeasure a))
    (m : EstimatorSequence Ω (ℝ × ℝ)) (hm : Approx s m)
    (hbulk : TendstoInMeasure P (fun n : ℕ ↦ fun w ↦
      sqrt (n:ℝ)*((m.estimate n w).1⁻¹-empiricalMean s id n w)) atTop (fun _ ↦ 0))
    (hgap : ∀ᶠ i in highProbability P, (m.estimate i.1 i.2).2 = 0 ∨
      1 / 2 ≤ (m.estimate i.1 i.2).2) :
    TendstoInDistribution (fun n w ↦ ((((m.estimate n w).2,endpointEstimate s m n w),
        rootNError (fun n w ↦ (m.estimate n w).1) a n w),hardBranch (m.estimate n w).2))
      atTop (fun z : Z×ℝ ↦ ((globalTuple z.1,-a*z.2),hardBranch (globalShape z.1)))
        (fun _ ↦ P) jointLaw := by
  have hlim : ∀ᵐ z ∂jointLaw, globalShape z.1 = 0 ∨ 1 / 2 ≤ globalShape z.1 :=
    ae_of_ae_map (f := Prod.fst) (μ := jointLaw)
      (p := fun z ↦ globalShape z = 0 ∨ 1 / 2 ≤ globalShape z)
      measurable_fst.aemeasurable (by simpa [jointLaw] using limit_width_gap)
  have h := hm.full_joint_limit ha hbulk
  have hh := Face.joint_of_sign h (f := fun y ↦ y.1.1 - 1/4) (by fun_prop)
    (hlim.mono fun _ hy ↦ (gap_equiv hy).1)
    (A := fun n w ↦ (m.estimate n w).2 = 0)
    (fun n ↦ measurableSet_eq_fun (m.measurable_estimate n).snd measurable_const)
    (hgap.mono fun _ hy ↦ (gap_equiv hy).2)
  apply hh.congr (fun n ↦ ae_of_all _ fun _ ↦ rfl)
  filter_upwards [hlim] with z hz
  exact Prod.ext rfl (if_congr (gap_equiv hz).2.symm rfl rfl)

end Asymptotics.GenBetaSoft
end
