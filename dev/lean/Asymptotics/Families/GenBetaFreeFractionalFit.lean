module

public import Asymptotics.Families.GenBetaFreeMixedClip

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal

namespace Asymptotics.GenBetaFreeFractionalFit

open GenBetaPowerLocal GenBetaMoving GenBetaFreeNuisance GenBetaFreeMixedJoint
open GenBetaFreeFractionalJoint GenBetaFreeMixedClip
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

theorem window_good {p : V} (hp : p∈GenBetaPowerLocal.domain)
    (ha : 1<p 2) (ha2 : p 2<2) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) :
    Tendsto (fun n ↦ P {w | ¬(0<radius p hp.1 s n w ∧
      ∀ z∈Metric.closedBall (oracle p hp.1 e s n w) (radius p hp.1 s n w),
        clipped p e (rate p) n (data p s n w) z=jointContrast p e (rate p) s n w z ∧
        feasible p e (rate p) s n w z)}) atTop (𝓝 0) := by
  let := Endpoint.poissonLaw_probability (p 2)
  let := (Measure.isProbabilityMeasure_map_iff (Endpoint.measurable_poissonRoot (p 2)).aemeasurable).mpr
    (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (p 2)))
  rw [tendsto_order]
  refine ⟨fun η hη ↦ Eventually.of_forall fun _ ↦ hη.trans_le bot_le,?_⟩
  intro η hη
  have hη2 : 0<η/2 := ENNReal.div_pos_iff.mpr ⟨hη.ne',by simp⟩
  obtain ⟨R,hR,hT⟩ := boundedInProbability_of_limit (oracle_limit hp ha ha2 e s) (η/2) hη2
  obtain ⟨δ,hδ,hRad⟩ := radius_probability hp.1 ha ha2 s (η/2) hη2
  let M := R+1
  have hM : 0<M := by dsimp [M]; linarith
  have hr : Tendsto (rate p) atTop atTop := Edge.scale_tendsto (NSBetaEdge.edge hp.1.2.2 hp.1.2.1).1
  filter_upwards [hT,hRad,hr.eventually (eventually_gt_atTop (max (2*M) (max 2 (2*p 0/δ)))),
    GenBetaConditionalFreeFit.clip_eq_uniform hp.1 e M,eventually_gt_atTop (0:ℕ)] with n hT hRad hrn hclip hn
  have hr0 : 0<rate p n := hM.trans (by linarith [(le_max_left (2*M) (max 2 (2*p 0/δ))).trans_lt hrn])
  let A := {w | R<‖oracle p hp.1 e s n w‖}
  let B := {w | radius p hp.1 s n w≤δ}
  have hsub : {w | ¬(0<radius p hp.1 s n w ∧
      ∀ z∈Metric.closedBall (oracle p hp.1 e s n w) (radius p hp.1 s n w),
        clipped p e (rate p) n (data p s n w) z=jointContrast p e (rate p) s n w z ∧
        feasible p e (rate p) s n w z)}⊆ A∪B := by
    intro w hbad
    by_contra h
    have ho : ‖oracle p hp.1 e s n w‖≤R := le_of_not_gt fun hh ↦ h (Or.inl hh)
    have hR' : δ<radius p hp.1 s n w := lt_of_not_ge fun hh ↦ h (Or.inr hh)
    apply hbad
    refine ⟨hδ.trans hR',fun z hz ↦ ?_⟩
    have hnorm := window_norm hp.1 e s ho hz
    have hz1 : |z.1|≤M := (le_max_left _ _).trans (by simpa [Prod.norm_def,Real.norm_eq_abs] using hnorm)
    have hz2 : ‖z.2‖≤M := (le_max_right _ _).trans (by simpa [Prod.norm_def] using hnorm)
    have hF := window_feasible hp.1 e s hn hr0 (hδ.trans hR') hz
    apply clip_eq_on_clearance hp.1 e (rate p) s hδ hr0
      ((le_max_left (2:ℝ) _).trans ((le_max_right (2*M) _).trans hrn.le))
      ((le_max_right (2:ℝ) _).trans ((le_max_right (2*M) _).trans hrn.le)) _
      (fun i ↦ hR'.le.trans (hF.2 i)) (hclip z.2 hz2)
    rw [abs_div,abs_of_pos hr0]
    apply (div_le_iff₀ hr0).mpr
    linarith [(le_max_left (2*M) (max 2 (2*p 0/δ))).trans_lt hrn]
  have hhalf : η/2+η/2=η := by rw [← two_mul,mul_comm,ENNReal.div_mul_cancel (by norm_num) (by simp)]
  exact (measure_mono hsub).trans_lt ((measure_union_le _ _).trans_lt (hhalf ▸ ENNReal.add_lt_add hT hRad))

/-- Free power is allowed, including all three nuisance parameters free.
The oracle is the exact held-power endpoint fit, but the selected fit
maximizes the original free-power likelihood on its cleared window. -/
theorem exists_joint_fit {p : V} (hp : p∈GenBetaPowerLocal.domain)
    (ha : 1<p 2) (ha2 : p 2<2) (e : Fin k ↪ Fin 3)
    (s : IIDSample P (physicalLaw 0 p)) :
    let := Endpoint.poissonLaw_probability (p 2)
    let L := (Endpoint.poissonLaw (p 2)).map (Endpoint.poissonRoot (p 2))
    ∃ m : ℕ→Ω→ℝ×F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P) (L.prod (multivariateGaussian 0 (freeInformation p e)⁻¹)) ∧
      Tendsto (fun n ↦ P {w | ¬IsLocalMax (jointContrast p e (rate p) s n w) (m n w)}) atTop (𝓝 0) ∧
      Tendsto (fun n ↦ P {w | ¬feasible p e (rate p) s n w (m n w)}) atTop (𝓝 0) := by
  let := Endpoint.poissonLaw_probability (p 2)
  let := (Measure.isProbabilityMeasure_map_iff (Endpoint.measurable_poissonRoot (p 2)).aemeasurable).mpr
    (inferInstance : IsProbabilityMeasure (Endpoint.poissonLaw (p 2)))
  have horacle := oracle_limit hp ha ha2 e s
  choose select hsel hmax using fun n ↦ SupportWindowSelector.exists_window_selector
    (clipped_continuous hp.1 e (rate p) n)
  let m n w := select n (data p s n w,oracle p hp.1 e s n w,radius p hp.1 s n w)
  have hm n : AEMeasurable (m n) P := (hsel n).comp_aemeasurable
    ((data_measurable hp.1 s n).prodMk
      ((horacle.forall_aemeasurable n).prodMk (radius_measurable hp.1 ha ha2 s n)))
  have hgood := window_good hp ha ha2 e s
  have hFit : Tendsto (fun n ↦ P {w | ¬(m n w∈Metric.closedBall (oracle p hp.1 e s n w) (radius p hp.1 s n w) ∧
      IsMaxOn (jointContrast p e (rate p) s n w)
        (Metric.closedBall (oracle p hp.1 e s n w) (radius p hp.1 s n w)) (m n w))}) atTop (𝓝 0) := by
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hgood (fun _ ↦ bot_le)
    intro n
    apply measure_mono
    intro w hbad hG
    apply hbad
    have H := hmax n (data p s n w) (oracle p hp.1 e s n w) (radius p hp.1 s n w) hG.1
    refine ⟨H.1,fun z hz ↦ ?_⟩
    have hm' := H.2 hz
    change clipped p e (rate p) n (data p s n w) z≤clipped p e (rate p) n (data p s n w) (m n w) at hm'
    rw [(hG.2 z hz).1,(hG.2 (m n w) H.1).1] at hm'
    exact hm'
  have H := SupportFractionalSelection.selected_max_limit
    (L:=jointContrast p e (rate p) s) (Q:=separated p e (rate p) s)
    (o:=oracle p hp.1 e s) (m:=m) (a:=radius p hp.1 s)
    (radius_probability hp.1 ha ha2 s) (separated_gap_probability hp ha ha2 e s)
    (uniform_separated hp ha ha2 e s) hFit
  have hlim := limit_of_sub_tendstoInMeasure horacle hm H.1
  refine ⟨m,hm,hlim,H.2,?_⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds hgood (fun _ ↦ bot_le)
  intro n
  apply measure_mono
  intro w hbad hG
  apply hbad
  have H := hmax n (data p s n w) (oracle p hp.1 e s n w) (radius p hp.1 s n w) hG.1
  exact (hG.2 (m n w) H.1).2

end Asymptotics.GenBetaFreeFractionalFit
