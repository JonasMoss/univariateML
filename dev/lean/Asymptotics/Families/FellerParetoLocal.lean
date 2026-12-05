module

public import Asymptotics.Families.LocalRootCommon
public import Asymptotics.Families.GB2HeldPowerScale
public import UnivariateML.Family.GBTFellerPareto

import all Asymptotics.Families.FiniteNear

set_option linter.style.header false
set_option linter.unusedSectionVars false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Held

namespace Asymptotics.FellerParetoLocal

open GB2.HeldPowerScale

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
local notation "V" => EuclideanSpace ℝ (Fin 2)

/-- In log-excess data coordinates a Feller-Pareto slice with threshold,
scale and power held has exactly the GB2 criterion, up to the common
log-excess Jacobian. -/
theorem log_excess_identity {n : ℕ} {x : Fin n → ℝ} {μ : ℝ}
    (hx : ∀ i, μ < x i) (v a : ℝ) (w : V) :
    UnivariateML.ShapeFacesFellerPareto.logLikelihood x μ a (Real.exp v) (w 1,w 0)
      + ∑ i, Real.log (x i - μ) =
      ∑ i, logDensity v a (Real.log (x i - μ)) w := by
  rw [UnivariateML.GBTFellerPareto.logLik_positive_excess hx (Real.exp_pos _) a]
  simpa only [Real.log_exp,GB2.HeldPowerScale.logDensity,GB2LogLaw.logDensity] using UnivariateML.GBTGB2.logLik_log_chart
    (fun i ↦ sub_pos.mpr (hx i)) (Real.exp_pos v) a (w 1) (w 0)

/-- Local compact near maxima in the two free beta shapes, in the reported
order (shape1, shape3). The sample is the log of the excess over the
held threshold. No escape outside the compact neighbourhood is compared. -/
theorem compact_beta_shapes_limit {v a : ℝ} (ha : 0 < a) {w : V} (hw : w ∈ domain)
    (s : IIDSample P (law v a w)) {K : Set V}
    (hK : IsCompact K) (hKD : K ⊆ domain) (ht : w ∈ interior K)
    (m : EstimatorSequence Ω V) (hf : FiniteNear.NearMaximizes s (logDensity v a) K m) :
    Consistent P m.estimate w ∧ Efficient P m.estimate w (information w) ∧
      Tendsto (fun n ↦ P {ω | m.estimate n ω ∉ interior K}) atTop (𝓝 0) := by
  let b := bpParam w
  let s' := poweredSample ha s
  let L := fun y z ↦ BetaPrime.logDensity y (bpParam z)
  let := BetaPrime.law_isProbabilityMeasure (bpParam_mem hw)
  have hf' : FiniteNear.NearMaximizes s' L K m := by
    intro ε hε
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hf ε hε)
      (Eventually.of_forall fun _ ↦ bot_le)
    refine Eventually.of_forall fun n ↦ measure_mono fun ω hω ↦ ?_
    intro hh
    apply hω
    refine ⟨hh.1,fun z hz ↦ ?_⟩
    have h := hh.2 z hz
    rw [sampleLogLikelihood_eq ha s, sampleLogLikelihood_eq ha s] at h
    change sampleLogLikelihood s' L n ω z ≤ sampleLogLikelihood s' L n ω (m.estimate n ω)+ε
    dsimp only [s',L]
    linarith
  have hc : Continuous bpParam := by
    unfold bpParam
    apply (PiLp.continuous_toLp 2 _).comp
    apply continuous_pi
    intro i
    fin_cases i
    · exact PiLp.continuous_apply 2 _ 1
    · exact PiLp.continuous_apply 2 _ 0
    · exact continuous_const
  have hinj : Function.Injective bpParam := by
    intro z u h
    ext i
    fin_cases i
    · exact congrArg (fun p : BetaPrime.Parameter ↦ p 1) h
    · exact congrArg (fun p : BetaPrime.Parameter ↦ p 0) h
  have hs : Consistent P m.estimate w := by
    apply LocalRoot.consistent_of_compact_exclusion s' (interior_subset ht) _ m hf'
    intro ε hε
    let A := K ∩ {z | ε ≤ dist z w}
    have hA : IsCompact A := hK.inter_right (isClosed_le continuous_const (continuous_id.dist continuous_const))
    obtain ⟨δ,hδ,G,hG,hbG⟩ := BetaPrime.compact_excludes (bpParam_mem hw) s'
      (hK.image hc) (by rintro _ ⟨z,hz,rfl⟩; exact bpParam_mem (hKD hz))
      (mem_image_of_mem _ (interior_subset ht)) (hA.image hc) (image_mono inter_subset_left)
      (by rintro ⟨z,hz,hzw⟩; have he := hinj hzw
          have hh := hz.2
          change ε ≤ dist z w at hh
          simp [he,not_le.mpr hε] at hh)
    exact ⟨δ,hδ,G,hG,fun n ω hω z hz ↦ hbG n ω hω _ (mem_image_of_mem _ hz)⟩
  let A := includeCoordinates e
  let h := BetaPrime.localLikelihood (bpParam_mem hw)
  have hlocal := local_restrict h A (includeCoordinates_isometry e) (freeTruth e b)
  have hmom := scoreMoments_restrict (BetaPrime.scoreMoments (bpParam_mem hw)) A
    (includeCoordinates_isometry e).injective
  have hmean := mean_hessian_restrict h A (BetaPrime.mean_hessian (bpParam_mem hw))
  have htruth : freeTruth e b = w := freeTruth_eq w
  have hfit : FiniteNear.NearMaximizes s'
      (fun y z ↦ BetaPrime.logDensity y (chart A b (freeTruth e b) z)) K m := by
    simpa only [A,b,chart_eq,L] using hf'
  have he := LocalRoot.compact_near_limit_of_consistent s'
    (p := point A (LocalDensity.interior BetaPrime.regularDensity b (bpParam_mem hw)) (freeTruth e b))
    (by simpa only [point,htruth] using ht)
    hlocal (by simpa only [point,chart,sub_self,map_zero,add_zero,LocalDensity.interior] using hmom)
    (by simpa only [point,chart,sub_self,map_zero,add_zero,LocalDensity.interior] using hmean)
    m hfit (by simpa only [point,htruth] using hs)
  simpa only [point,htruth,A,includeCoordinates_information,GB2.HeldPowerScale.information,b] using he

/-- An admissible compact neighbourhood exists at every positive pair
of held-power-scale beta shapes. -/
theorem exists_compact_neighborhood {w : V} (hw : w ∈ domain) :
    ∃ K : Set V, IsCompact K ∧ K ⊆ domain ∧ w ∈ interior K := by
  have hopen : IsOpen domain :=
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 0)).inter
      (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1))
  obtain ⟨r,hr,hsub⟩ := Metric.mem_nhds_iff.mp (hopen.mem_nhds hw)
  refine ⟨Metric.closedBall w (r/2),isCompact_closedBall _ _,?_,?_⟩
  · intro z hz
    exact hsub (Metric.mem_ball.mpr ((Metric.mem_closedBall.mp hz).trans_lt (by linarith)))
  · exact mem_interior_iff_mem_nhds.mpr (Metric.closedBall_mem_nhds _ (half_pos hr))

end Asymptotics.FellerParetoLocal

end
