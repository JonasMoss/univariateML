module

public import Asymptotics.Families.NSBetaConditionalJointFit
public import Asymptotics.Families.GenBetaHeldPowerMixed

set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real

namespace Asymptotics.GenBetaConditionalJointTransfer

open GenBetaPowerLocal GenBetaMoving GenBetaHeldPowerMixed GenBetaConditionalTransfer
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

theorem physical_fit {p : V} (hp : p∈positiveDomain) (ha : p 2≤1)
    (e : Fin k ↪ Fin 2) (s : IIDSample P (physicalLaw 0 p)) :
    ∃ m : ℕ→Ω→F, (∀ n,AEMeasurable (m n) P) ∧
      TendstoInDistribution m atTop id (fun _ ↦ P)
        (multivariateGaussian 0 (NSBetaMixedScores.freeInfo (betaTruth p) e)⁻¹) ∧
      Tendsto (fun n ↦ P {w | ¬(m n w∈NSBetaConditionalJointFit.domain (betaTruth p) e n ∧
        ∃ j : Fin n,s.obs j w=Threshold.sampleMin s n w ∧
          (∀ i : Fin n,i≠j → Threshold.sampleMin s n w<s.obs i w) ∧
          IsMaxOn (fun v : F ↦ ∑ i ∈ Finset.univ.erase j,
            log (density (Threshold.sampleMin s n w) (candidate p e n v) (s.obs i w)))
            (NSBetaConditionalJointFit.domain (betaTruth p) e n) (m n w))}) atTop (𝓝 0) := by
  let bs := GenBetaEdge.poweredSample hp s
  obtain ⟨m,hm,hlim,hmax⟩ := NSBetaConditionalJointFit.physical_fit (p:=betaTruth p)
    hp.2.2 hp.2.1 ha e bs
  refine ⟨m,hm,hlim,?_⟩
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
    (Eventually.of_forall fun _ ↦ bot_le) ?_
  filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
  apply measure_mono
  intro w hbad hgood
  apply hbad
  obtain ⟨hpos,j,hj,hstrict,hmax⟩ := hgood
  have hM := sample_min_transform hp s hn w
  have hj' : s.obs j w=Threshold.sampleMin s n w := by
    apply (transform_strictMono hp.1).injective
    change bs.obs j w=Threshold.sampleMin (GenBetaEdge.poweredSample hp s) n w at hj
    rw [← hM,← hj]
    exact (GenBetaEdge.poweredSample_obs hp s j w).symm
  have hs (i : Fin n) (hi : i≠j) : Threshold.sampleMin s n w<s.obs i w := by
    have hh := (hstrict i hi).1
    change Threshold.sampleMin (GenBetaEdge.poweredSample hp s) n w<(GenBetaEdge.poweredSample hp s).obs i w at hh
    rw [hM,GenBetaEdge.poweredSample_obs] at hh
    exact (transform_strictMono hp.1).lt_iff_lt.mp hh
  refine ⟨hpos,j,hj',hs,?_⟩
  intro v hv
  have he (z : F) (hz : z∈NSBetaConditionalJointFit.domain (betaTruth p) e n) :
      (∑ i ∈ Finset.univ.erase j,log (density (Threshold.sampleMin s n w) (candidate p e n z) (s.obs i w))) =
      (∑ i ∈ Finset.univ.erase j,NSBeta.logDensity (Threshold.sampleMin bs n w) 1 (bs.obs i w)
        (NSBetaCriticalJoint.nuisance (betaTruth p) e n z))+
        (∑ i ∈ Finset.univ.erase j,(log (p 0)-p 0*s.obs i w)) := by
    rw [← Finset.sum_add_distrib]
    apply Finset.sum_congr rfl
    intro i hi
    have hi' := (Finset.mem_erase.mp hi).1
    let q := NSBetaCriticalJoint.nuisance (betaTruth p) e n z
    change 0<q 0 ∧ 0<q 1 at hz
    change log (density (Threshold.sampleMin s n w) (WithLp.toLp 2 ![p 0,q 1,q 0]) (s.obs i w))=_
    rw [logDensity_transfer hp.1 hz.1 hz.2 (hs i hi')]
    rw [show Threshold.sampleMin bs n w=transform (p 0) (Threshold.sampleMin s n w) from hM]
    rw [show bs.obs i w=transform (p 0) (s.obs i w) from GenBetaEdge.poweredSample_obs hp s i w]
    have hq : WithLp.toLp 2 ![q 0,q 1]=q := by ext i; fin_cases i <;> rfl
    rw [hq]
    ring
  change (∑ i ∈ Finset.univ.erase j,log (density (Threshold.sampleMin s n w) (candidate p e n v) (s.obs i w)))≤
    ∑ i ∈ Finset.univ.erase j,log (density (Threshold.sampleMin s n w) (candidate p e n (m n w)) (s.obs i w))
  rw [he v hv,he _ hpos]
  exact add_le_add (hmax hv) le_rfl

end Asymptotics.GenBetaConditionalJointTransfer
