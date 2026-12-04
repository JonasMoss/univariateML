module

public import Asymptotics.Families.StudentSmallDfConfine
public import Asymptotics.Held.CoordinateGeneral
import Mathlib.Analysis.Calculus.ContDiff.WithLp
import Mathlib.Analysis.Calculus.FDeriv.CompCLM
import Mathlib.Analysis.Calculus.FDeriv.OfCompLeft
import Mathlib.Analysis.InnerProductSpace.Adjoint
import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

/-! # Held coordinates of the two Student parameterizations -/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
open Real

namespace Asymptotics.StudentHeldSmallDf

open StudentCommon
open StudentSmallDf (posDomain weight)
open StudentHeld (adjL pullScore pullHessian adj_smooth flip_continuous point slice slice_truth slice_isometry pull_information_eq chart_fderiv_injective)
open Face.StudentT (logDensity domain)

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)
local notation "EndV" => V →L[ℝ] V


def lstPositiveDomain : Set V := {p | 0 < p 1 ∧ 0 < p 2}
theorem lstPositiveDomain_open : IsOpen lstPositiveDomain :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2))

theorem lstChart_pos {p : V} (hp : p ∈ lstPositiveDomain) : lstChart p ∈ posDomain :=
  inv_pos.mpr hp.2

theorem lstReport_chart {p : V} (hp : p ∈ lstPositiveDomain) : lstReport (lstChart p) = p := by
  apply WithLp.ofLp_injective
  funext i
  fin_cases i
  · rfl
  · change exp (log (p 1)) = p 1
    exact exp_log hp.1
  · exact inv_inv _

theorem lst_finLogLikelihood_eq_positive {p : V} (hp : p ∈ lstPositiveDomain) (x : Fin n → ℝ) :
    finLogLikelihood lstLogDensity x p = UnivariateML.TDist.logLik x (p 0) (p 2) (p 1) := by
  change finLogLikelihood logDensity x (lstChart p) = _
  rw [finLogLikelihood_eq_tdist x (lstChart_pos hp)]
  change UnivariateML.TDist.logLik x (p 0) ((p 2)⁻¹⁻¹) (exp (log (p 1))) = _
  rw [inv_inv,exp_log hp.1]

theorem lstChart_smooth : ContDiffOn ℝ 2 lstChart lstPositiveDomain := by
  apply contDiffOn_piLp' (p := 2)
  intro i
  have hcoord (j : Fin 3) : ContDiffOn ℝ 2 (fun p : V ↦ p j) lstPositiveDomain := contDiffOn_piLp_apply 2
  fin_cases i
  · exact hcoord 0
  · change ContDiffOn ℝ 2 (fun p : V ↦ log (p 1)) lstPositiveDomain
    exact (hcoord 1).log (fun _ hp ↦ hp.1.ne')
  · change ContDiffOn ℝ 2 (fun p : V ↦ (p 2)⁻¹) lstPositiveDomain
    exact (hcoord 2).inv (fun _ hp ↦ hp.2.ne')


theorem lstChart_hasFDerivAt {p : V} (hp : p ∈ lstPositiveDomain) :
    HasFDerivAt lstChart (op (lstJacobian (lstChart p))⁻¹) p := by
  let A := lstJacobian (lstChart p)
  have hA := Matrix.isUnit_iff_isUnit_det A |>.mp (lstJacobian_isUnit (lstChart_pos hp))
  have hmid (x : V) : op A (op A⁻¹ x) = x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv A hA,map_one]
    rfl
  have hleft (x : V) : op A⁻¹ (op A x) = x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.nonsing_inv_mul A hA,map_one]
    rfl
  let T : V ≃L[ℝ] V := ContinuousLinearEquiv.equivOfInverse (op A) (op A⁻¹) hleft hmid
  exact HasFDerivAt.of_local_left_inverse (f' := T)
    (lstChart_smooth.continuousOn.continuousAt (lstPositiveDomain_open.mem_nhds hp))
    (lstReport_hasFDerivAt (lstChart_pos hp))
    (by filter_upwards [lstPositiveDomain_open.mem_nhds hp] with q hq; exact lstReport_chart hq)

theorem pull_deriv {c : V → V} {O : Set V} (ho : IsOpen O)
    (hc : ContDiffOn ℝ 2 c O) (hm : MapsTo c O posDomain)
    (x : ℝ) {p : V} (hp : p ∈ O) :
    HasFDerivAt (fun q ↦ logDensity x (c q)) (innerSL ℝ (pullScore c x p)) p := by
  have hC := (hc.differentiableOn (by norm_num) p hp).differentiableAt (ho.mem_nhds hp)
  have hd := (hasFDerivAt_logDensity x (hm hp)).comp p hC.hasFDerivAt
  apply hd.congr_fderiv
  ext v
  exact ((fderiv ℝ c p).adjoint_inner_left v (gradient x (c p))).symm

theorem pull_gradient_deriv {c : V → V} {O : Set V} (ho : IsOpen O)
    (hc : ContDiffOn ℝ 2 c O) (hm : MapsTo c O posDomain)
    (x : ℝ) {p : V} (hp : p ∈ O) :
    HasFDerivAt (pullScore c x) (pullHessian c x p) p := by
  have hC := (hc.differentiableOn (by norm_num) p hp).differentiableAt (ho.mem_nhds hp)
  have hA := ((adj_smooth ho hc).differentiableOn (by norm_num) p hp).differentiableAt (ho.mem_nhds hp)
  exact hA.hasFDerivAt.clm_apply ((hasFDerivAt_gradient x (hm hp)).comp p hC.hasFDerivAt)


theorem pull_hessian_continuous {c : V → V} {O : Set V} (ho : IsOpen O)
    (hc : ContDiffOn ℝ 2 c O) (hm : MapsTo c O posDomain) (x : ℝ) :
    ContinuousOn (pullHessian c x) O := by
  have hC : ContinuousOn (fderiv ℝ c) O := hc.continuousOn_fderiv_of_isOpen ho (by norm_num)
  have hA : ContinuousOn (fun q ↦ adjL (fderiv ℝ c q)) O :=
    adjL.continuous.comp_continuousOn hC
  have hD : ContinuousOn (fderiv ℝ (fun q ↦ adjL (fderiv ℝ c q))) O :=
    (adj_smooth ho hc).continuousOn_fderiv_of_isOpen ho (by norm_num)
  have hH : ContinuousOn (fun q ↦ hessian x (c q)) O := by
    intro p hp
    exact (hessian_continuousAt x (hm hp)).comp_continuousWithinAt (hc.continuousOn p hp)
  have hG : ContinuousOn (fun q ↦ gradient x (c q)) O := by
    intro p hp
    exact (hasFDerivAt_gradient x (hm hp)).continuousAt.comp_continuousWithinAt (hc.continuousOn p hp)
  exact (hA.clm_comp (hH.clm_comp hC)).add
    ((flip_continuous.comp_continuousOn hD).clm_apply hG)

theorem pull_hessian_measurable {c : V → V} {O : Set V}
    (hm : MapsTo c O posDomain) {p : V} (hp : p ∈ O) :
    Measurable (fun x ↦ pullHessian c x p) := by
  let A := fderiv ℝ c p
  let B := fderiv ℝ (fun q ↦ adjL (fderiv ℝ c q)) p
  change Measurable (fun x ↦ Held.compress A (hessian x (c p)) + B.flip (gradient x (c p)))
  exact ((Held.compress A).continuous.measurable.comp (hessian_measurable (hm hp))).add
    (B.flip.continuous.measurable.comp (gradient_measurable (hm hp)))

theorem pull_envelope {c : V → V} {O : Set V} (ho : IsOpen O)
    (hc : ContDiffOn ℝ 2 c O) (hm : MapsTo c O posDomain)
    {p : V} (hp : p ∈ O) :
    ∃ r > (0:ℝ), Metric.closedBall p r ⊆ O ∧
      ∃ b C : ℝ, 0 < b ∧ 0 < C ∧ Integrable (weight b) (law (c p)) ∧
        ∀ x q, q ∈ Metric.closedBall p r → ‖pullHessian c x q‖ ≤ C*weight b x := by
  obtain ⟨s,hs,hball,a,b,C₀,H,hb,hab,hC₀,hH,hD₀,hE⟩ := StudentSmallDf.local_envelopes (hm hp)
  have hn : c ⁻¹' Metric.ball (c p) s ∩ O ∈ 𝓝 p :=
    inter_mem ((hc.continuousOn.continuousAt (ho.mem_nhds hp)).preimage_mem_nhds
      (Metric.ball_mem_nhds _ hs)) (ho.mem_nhds hp)
  obtain ⟨r,hr,hrsub⟩ := Metric.mem_nhds_iff.mp hn
  let K := Metric.closedBall p (r/2)
  have hK : IsCompact K := isCompact_closedBall _ _
  have hKO : K ⊆ O := fun q hq ↦ (hrsub (Metric.closedBall_subset_ball (by linarith) hq)).2
  have hKC : MapsTo c K (Metric.closedBall (c p) s) := fun q hq ↦
    Metric.ball_subset_closedBall (hrsub (Metric.closedBall_subset_ball (by linarith) hq)).1
  have hC : ContinuousOn (fderiv ℝ c) O := hc.continuousOn_fderiv_of_isOpen ho (by norm_num)
  have hD : ContinuousOn (fderiv ℝ (fun q ↦ adjL (fderiv ℝ c q))) O :=
    (adj_smooth ho hc).continuousOn_fderiv_of_isOpen ho (by norm_num)
  obtain ⟨A,hA⟩ := (hK.image_of_continuousOn (hC.mono hKO)).isBounded.exists_norm_le
  have hBD : Bornology.IsBounded ((fderiv ℝ (fun q ↦ adjL (fderiv ℝ c q))) '' K) :=
    (hK.image_of_continuousOn (hD.mono hKO)).isBounded
  obtain ⟨B,hB⟩ := hBD.exists_norm_le
  let C := (|A|+1)^2*H+(|B|+1)*(H+1)
  refine ⟨r/2,half_pos hr,hKO,b,C,hb,by dsimp [C]; positivity,
    StudentSmallDf.weight_integrable_of_compact (Metric.mem_closedBall_self hs.le) hC₀.le hab hD₀,?_⟩
  intro x q hq
  let U := fderiv ℝ c q
  let W := fderiv ℝ (fun q ↦ adjL (fderiv ℝ c q)) q
  have hU : ‖U‖ ≤ |A|+1 := by
    have hh := hA U ⟨q,hq,rfl⟩
    linarith [le_abs_self A]
  have hW : ‖W‖ ≤ |B|+1 := by
    have hh := hB W ⟨q,hq,rfl⟩
    linarith [le_abs_self B]
  have hG : ‖gradient x (c q)‖ ≤ (H+1)*weight b x := by
    have hh := (hE x (c q) (hKC hq)).2
    nlinarith only [hh,sq_nonneg (‖gradient x (c q)‖-1),StudentSmallDf.weight_one hb.le x]
  have hessianBound := (hE x (c q) (hKC hq)).1
  have hwpos : 0 ≤ weight b x := zero_le_one.trans (StudentSmallDf.weight_one hb.le x)
  have h₁ : ‖U.adjoint.comp (hessian x (c q) ∘L U)‖ ≤ (|A|+1)^2*(H*(weight b x)) := by
    calc
      _ ≤ ‖U.adjoint‖ * ‖hessian x (c q) ∘L U‖ := ContinuousLinearMap.opNorm_comp_le _ _
      _ ≤ ‖U‖*(‖hessian x (c q)‖*‖U‖) := by
        rw [LinearIsometryEquiv.norm_map]
        gcongr
        exact ContinuousLinearMap.opNorm_comp_le _ _
      _ ≤ (|A|+1)*(H*(weight b x)*(|A|+1)) := by gcongr <;> positivity
      _ = _ := by ring
  have h₂ : ‖W.flip (gradient x (c q))‖ ≤ (|B|+1)*((H+1)*weight b x) := by
    refine (W.flip.le_opNorm _).trans ?_
    rw [ContinuousLinearMap.opNorm_flip]
    gcongr
  change ‖U.adjoint.comp (hessian x (c q) ∘L U)+W.flip (gradient x (c q))‖ ≤ _
  refine (norm_add_le _ _).trans ?_
  dsimp [C]
  nlinarith only [h₁,h₂]

theorem pull_local {c : V → V} {O : Set V} (ho : IsOpen O)
    (hc : ContDiffOn ℝ 2 c O) (hm : MapsTo c O posDomain)
    {p : V} (hp : p ∈ O) :
    Nonempty (LocalLikelihood (ν := law (c p)) (point O ho p hp)
      (fun x q ↦ logDensity x (c q)) (pullScore c) (pullHessian c)) := by
  obtain ⟨r,hr,hball,b,C,hb,hC,hI,hbound⟩ := pull_envelope ho hc hm hp
  letI := StudentSmallDf.law_isProbabilityMeasure (hm hp).le
  refine ⟨⟨r,hr,hball,fun x q hq ↦ pull_deriv ho hc hm x (hball hq),
    fun x q hq ↦ pull_gradient_deriv ho hc hm x (hball hq),
    fun x ↦ (pull_hessian_continuous ho hc hm x).mono hball,
    fun q hq ↦ pull_hessian_measurable hm (hball hq),
    fun x ↦ C*(weight b x),?_,hbound⟩⟩
  exact hI.const_mul C

theorem pull_mean_hessian {c : V → V} {p : V} (hp : c p ∈ posDomain) :
    (∫ x, pullHessian c x p ∂law (c p)) =
      -op (Held.information (fderiv ℝ c p) (information (c p))) := by
  let A := fderiv ℝ c p
  let B := fderiv ℝ (fun q ↦ adjL (fderiv ℝ c q)) p
  have hH := StudentSmallDf.hessian_integrable hp
  have hG := StudentSmallDf.gradient_integrable hp
  change (∫ x, Held.compress A (hessian x (c p)) + B.flip (gradient x (c p)) ∂law (c p)) = _
  rw [integral_add ((Held.compress A).integrable_comp hH) (B.flip.integrable_comp hG),
    (Held.compress A).integral_comp_comm hH, B.flip.integral_comp_comm hG,
    StudentSmallDf.centered_score hp, map_zero,add_zero,StudentSmallDf.mean_hessian hp,map_neg,
    Held.information_operator,Held.compress_apply]


variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

variable {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

theorem slice_limit {c : V → V} {D O : Set V} (ho : IsOpen O)
    (hOD : O ⊆ D) (hc : ContDiffOn ℝ 2 c O) (hm : MapsTo c O posDomain)
    {p : V} (hp : p ∈ O) {A : Matrix (Fin 3) (Fin 3) ℝ}
    (hder : HasFDerivAt c (op A⁻¹) p) (hA : IsUnit A)
    (sample : IIDSample P (law (c p))) (e : Fin k ↪ Fin 3)
    (hE : ∀ r > (0:ℝ), ∃ δ > (0:ℝ), Excludes P
      (meanGap sample (fun x q ↦ logDensity x (c q)) p) ((D ∩ range (slice e p)) \ Metric.ball p r) δ)
    (m : EstimatorSequence Ω F)
    (hmax : MaximizesInProbability sample (fun x z ↦ logDensity x (c (slice e p z)))
      (slice e p ⁻¹' D) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p)
        ((Reparam.targetInformation A (information (c p))).submatrix e e) := by
  let t := Held.freeTruth e p
  let f := slice e p
  let D' := D ∩ range f
  let K := D' ∩ Metric.ball p 1
  have hcons : Consistent P m.estimate t := by
    have ht : f t ∈ D' := ⟨by change slice e p (Held.freeTruth e p) ∈ D; rw [slice_truth]; exact hOD hp,mem_range_self t⟩
    have hpre : f ⁻¹' D' = f ⁻¹' D := by ext z; exact ⟨fun h ↦ h.1,fun h ↦ ⟨h,mem_range_self z⟩⟩
    have hmaxD : MaximizesInProbability sample (fun x z ↦ logDensity x (c (f z))) (f ⁻¹' D') m := by rw [hpre]; exact hmax
    apply Held.consistent_of_excludes (L := fun x q ↦ logDensity x (c q))
      (domain := D') (K := K) (f := f) (truth := t) sample (slice_isometry e p) ht ?_ ?_ m hmaxD
    · change ∃ δ > (0:ℝ), Excludes P (meanGap sample (fun x q ↦ logDensity x (c q)) (slice e p (Held.freeTruth e p))) (D' \ K) δ
      rw [slice_truth]
      obtain ⟨δ,hδ,h⟩ := hE 1 one_pos
      refine ⟨δ,hδ,h.mono ?_ le_rfl⟩
      intro q hq
      exact ⟨hq.1,fun h' ↦ hq.2 ⟨hq.1,h'⟩⟩
    · intro ε hε
      change ∃ δ > (0:ℝ), Excludes P (meanGap sample (fun x q ↦ logDensity x (c q)) (slice e p (Held.freeTruth e p))) (K ∩ {θ | ε ≤ dist θ (slice e p (Held.freeTruth e p))}) δ
      rw [slice_truth]
      obtain ⟨δ,hδ,h⟩ := hE ε hε
      exact ⟨δ,hδ,h.mono (fun q hq ↦ ⟨hq.1.1,fun hh ↦ not_lt_of_ge hq.2 (Metric.mem_ball.mp hh)⟩) le_rfl⟩
  have htO : t ∈ f ⁻¹' O := by change slice e p (Held.freeTruth e p) ∈ O; rw [slice_truth]; exact hp
  have hopen : IsOpen (f ⁻¹' O) := ho.preimage (slice_isometry e p).continuous
  obtain ⟨r,hr,hball⟩ := Metric.mem_nhds_iff.mp (hopen.mem_nhds htO)
  have hbad := (tendstoInMeasure_iff_dist.mp hcons) r hr
  have hmax' : MaximizesInProbability sample (fun x z ↦ logDensity x (c (f z)))
      (f ⁻¹' O) m := by
    have htend : Tendsto (fun n ↦ P {w | r ≤ dist (m.estimate n w) t} +
      P {w | ¬ (m.estimate n w ∈ f ⁻¹' D ∧ IsMaxOn
        (sampleLogLikelihood sample (fun x z ↦ logDensity x (c (f z))) n w)
        (f ⁻¹' D) (m.estimate n w))}) atTop (𝓝 0) := by
      simpa using hbad.add hmax
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds htend
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    refine (measure_mono (t := {w | r ≤ dist (m.estimate n w) t} ∪
      {w | ¬ (m.estimate n w ∈ f ⁻¹' D ∧ IsMaxOn
        (sampleLogLikelihood sample (fun x z ↦ logDensity x (c (f z))) n w)
        (f ⁻¹' D) (m.estimate n w))}) ?_).trans (measure_union_le _ _)
    intro w hw
    by_contra hh
    simp only [mem_union,mem_ofPred_eq,not_or,not_le,not_not] at hh
    exact hw ⟨hball (Metric.mem_ball.mpr hh.1), hh.2.2.on_subset
      (preimage_mono hOD)⟩
  obtain ⟨hl⟩ := pull_local ho hc hm hp
  have hi := pull_mean_hessian (hm hp)
  have hs := Held.scoreMoments_restrict (StudentSmallDf.scoreMoments (hm hp))
    (fderiv ℝ c p) (chart_fderiv_injective hder hA)
  have hfin := Held.mle_limit_of_consistent hl hi hs
    (Held.includeCoordinates e) (Held.includeCoordinates_isometry e) t m hcons hmax'
  rw [Held.includeCoordinates_information,pull_information_eq hder] at hfin
  exact hfin


/-- Uniform physical separation on a held slice with either location or
degrees of freedom held. If location is held, the small-df escape uses
the separate integrable logarithmic spike envelope. If df is held, the
competitor inverse df is fixed and the bounded-chart theorem applies. -/
theorem lst_slice_excludes {p : V} (hp : p ∈ lstPositiveDomain) (e : Fin k ↪ Fin 3)
    (hheld : (0 : Fin 3) ∉ range e ∨ (2 : Fin 3) ∉ range e)
    (sample : IIDSample P (lstLaw p)) {r : ℝ} (hr : 0 < r) :
    ∃ δ > (0:ℝ), Excludes P (meanGap sample lstLogDensity p)
      ((lstPositiveDomain ∩ range (slice e p)) \ Metric.ball p r) δ := by
  have hcont := (lstReport_hasFDerivAt (lstChart_pos hp)).continuousAt
  obtain ⟨s,hs,hsub⟩ := Metric.mem_nhds_iff.mp
    (hcont.preimage_mem_nhds (Metric.ball_mem_nhds (lstReport (lstChart p)) hr))
  have hout (q : V) (hq : q ∈ lstPositiveDomain) (hn : q ∉ Metric.ball p r) :
      lstChart q ∉ Metric.ball (lstChart p) s := by
    intro h
    have hh := hsub h
    change lstReport (lstChart q) ∈ Metric.ball (lstReport (lstChart p)) r at hh
    rw [lstReport_chart hq,lstReport_chart hp] at hh
    exact hn hh
  rcases hheld with hmu | hdf
  · obtain ⟨δ,hδ,G,hG,hE⟩ := StudentSmallDf.excludes_fixed_location (lstChart_pos hp) sample hs
    refine ⟨δ,hδ,G,hG,?_⟩
    intro n w hw q hq
    change δ < meanGap sample logDensity (lstChart p) n w (lstChart q)
    apply hE n w hw (lstChart q)
    refine ⟨⟨lstChart_pos hq.1.1,?_⟩,hout q hq.1.1 hq.2⟩
    obtain ⟨z,hz⟩ := hq.1.2
    change q 0 = p 0
    rw [← hz]
    exact Held.chart_held e p z hmu
  · let T := max 1 (lstChart p 2)
    obtain ⟨δ,hδ,G,hG,hE⟩ := StudentSmallDf.excludes_outside_ball (lstChart_pos hp) sample
      (T := T) (le_max_left _ _) hs
    refine ⟨δ,hδ,G,hG,?_⟩
    intro n w hw q hq
    change δ < meanGap sample logDensity (lstChart p) n w (lstChart q)
    apply hE n w hw (lstChart q)
    refine ⟨⟨(lstChart_pos hq.1.1).le,?_⟩,hout q hq.1.1 hq.2⟩
    obtain ⟨z,hz⟩ := hq.1.2
    have he : q 2 = p 2 := by rw [← hz]; exact Held.chart_held e p z hdf
    change (q 2)⁻¹ ≤ T
    rw [he]
    exact le_max_right _ _

/-- All lst held slices in which location or df is held, on the actual
positive-df fitting domain, including truths with df at or below one. -/
theorem lst_held_mle_limit {p : V} (hp : p ∈ lstPositiveDomain)
    (sample : IIDSample P (lstLaw p)) (e : Fin k ↪ Fin 3)
    (hheld : (0 : Fin 3) ∉ range e ∨ (2 : Fin 3) ∉ range e)
    (m : EstimatorSequence Ω F)
    (hmax : MaximizesInProbability sample (fun x z ↦ lstLogDensity x (slice e p z))
      (slice e p ⁻¹' lstPositiveDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p)
        ((Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))).submatrix e e) := by
  exact slice_limit lstPositiveDomain_open Subset.rfl lstChart_smooth (fun _ h ↦ lstChart_pos h)
    hp (lstChart_hasFDerivAt hp) (lstJacobian_isUnit (lstChart_pos hp)) sample e
    (fun r hr ↦ lst_slice_excludes hp e hheld sample hr) m hmax


end Asymptotics.StudentHeldSmallDf

namespace Asymptotics.StudentHeldRows
open StudentCommon
open StudentHeld (slice)
open StudentHeldSmallDf (lstPositiveDomain)
open Set Filter Topology MeasureTheory ProbabilityTheory Matrix

def oneFree (i : Fin 3) : Fin 1 ↪ Fin 3 :=
  ⟨fun _ ↦ i,fun _ _ _ ↦ Subsingleton.elim _ _⟩

def twoFree (i : Fin 3) : Fin 2 ↪ Fin 3 := i.succAboveEmb

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- std: hold mean; free coordinates sd,df. -/
theorem std_hold_mean {p : V} (hp : p ∈ stdDomain)
    (sample : IIDSample P (stdLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hmax : MaximizesInProbability sample (fun x z ↦ stdLogDensity x (slice (twoFree 0) p z))
      (slice (twoFree 0) p ⁻¹' stdDomain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 0) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 0) p)
        ((Reparam.targetInformation (stdJacobian (stdChart p)) (information (stdChart p))).submatrix (twoFree 0) (twoFree 0)) :=
  StudentHeld.std_held_mle_limit hp sample (twoFree 0) m hmax

/-- std: hold sd; free coordinates mean,df. -/
theorem std_hold_sd {p : V} (hp : p ∈ stdDomain)
    (sample : IIDSample P (stdLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hmax : MaximizesInProbability sample (fun x z ↦ stdLogDensity x (slice (twoFree 1) p z))
      (slice (twoFree 1) p ⁻¹' stdDomain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 1) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 1) p)
        ((Reparam.targetInformation (stdJacobian (stdChart p)) (information (stdChart p))).submatrix (twoFree 1) (twoFree 1)) :=
  StudentHeld.std_held_mle_limit hp sample (twoFree 1) m hmax

/-- std: hold nu; free coordinates mean,sd. -/
theorem std_hold_nu {p : V} (hp : p ∈ stdDomain)
    (sample : IIDSample P (stdLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hmax : MaximizesInProbability sample (fun x z ↦ stdLogDensity x (slice (twoFree 2) p z))
      (slice (twoFree 2) p ⁻¹' stdDomain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 2) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 2) p)
        ((Reparam.targetInformation (stdJacobian (stdChart p)) (information (stdChart p))).submatrix (twoFree 2) (twoFree 2)) :=
  StudentHeld.std_held_mle_limit hp sample (twoFree 2) m hmax

/-- std: hold mean,sd; free coordinates df. -/
theorem std_hold_mean_sd {p : V} (hp : p ∈ stdDomain)
    (sample : IIDSample P (stdLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hmax : MaximizesInProbability sample (fun x z ↦ stdLogDensity x (slice (oneFree 2) p z))
      (slice (oneFree 2) p ⁻¹' stdDomain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 2) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 2) p)
        ((Reparam.targetInformation (stdJacobian (stdChart p)) (information (stdChart p))).submatrix (oneFree 2) (oneFree 2)) :=
  StudentHeld.std_held_mle_limit hp sample (oneFree 2) m hmax

/-- std: hold mean,nu; free coordinates sd. -/
theorem std_hold_mean_nu {p : V} (hp : p ∈ stdDomain)
    (sample : IIDSample P (stdLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hmax : MaximizesInProbability sample (fun x z ↦ stdLogDensity x (slice (oneFree 1) p z))
      (slice (oneFree 1) p ⁻¹' stdDomain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 1) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 1) p)
        ((Reparam.targetInformation (stdJacobian (stdChart p)) (information (stdChart p))).submatrix (oneFree 1) (oneFree 1)) :=
  StudentHeld.std_held_mle_limit hp sample (oneFree 1) m hmax

/-- std: hold nu,sd; free coordinates mean. -/
theorem std_hold_nu_sd {p : V} (hp : p ∈ stdDomain)
    (sample : IIDSample P (stdLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hmax : MaximizesInProbability sample (fun x z ↦ stdLogDensity x (slice (oneFree 0) p z))
      (slice (oneFree 0) p ⁻¹' stdDomain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 0) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 0) p)
        ((Reparam.targetInformation (stdJacobian (stdChart p)) (information (stdChart p))).submatrix (oneFree 0) (oneFree 0)) :=
  StudentHeld.std_held_mle_limit hp sample (oneFree 0) m hmax

/-- lst: hold mu; free coordinates sigma,df. -/
theorem lst_hold_mu {p : V} (hp : p ∈ lstPositiveDomain)
    (sample : IIDSample P (lstLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hmax : MaximizesInProbability sample (fun x z ↦ lstLogDensity x (slice (twoFree 0) p z))
      (slice (twoFree 0) p ⁻¹' lstPositiveDomain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 0) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 0) p)
        ((Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))).submatrix (twoFree 0) (twoFree 0)) := by
  apply StudentHeldSmallDf.lst_held_mle_limit hp sample (twoFree 0) _ m hmax
  left
  rintro ⟨j,hj⟩
  fin_cases j <;> simp [oneFree,twoFree,Fin.succAboveEmb,Fin.succAbove] at hj

/-- lst: hold df; free coordinates mu,sigma. -/
theorem lst_hold_df {p : V} (hp : p ∈ lstPositiveDomain)
    (sample : IIDSample P (lstLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hmax : MaximizesInProbability sample (fun x z ↦ lstLogDensity x (slice (twoFree 2) p z))
      (slice (twoFree 2) p ⁻¹' lstPositiveDomain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 2) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 2) p)
        ((Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))).submatrix (twoFree 2) (twoFree 2)) := by
  apply StudentHeldSmallDf.lst_held_mle_limit hp sample (twoFree 2) _ m hmax
  right
  rintro ⟨j,hj⟩
  fin_cases j <;> simp [oneFree,twoFree,Fin.succAboveEmb,Fin.succAbove] at hj

/-- lst: hold df,mu; free coordinates sigma. -/
theorem lst_hold_df_mu {p : V} (hp : p ∈ lstPositiveDomain)
    (sample : IIDSample P (lstLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hmax : MaximizesInProbability sample (fun x z ↦ lstLogDensity x (slice (oneFree 1) p z))
      (slice (oneFree 1) p ⁻¹' lstPositiveDomain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 1) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 1) p)
        ((Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))).submatrix (oneFree 1) (oneFree 1)) := by
  apply StudentHeldSmallDf.lst_held_mle_limit hp sample (oneFree 1) _ m hmax
  right
  rintro ⟨j,hj⟩
  change (1:Fin 3) = 2 at hj
  exact (by decide : (1:Fin 3) ≠ 2) hj

/-- lst: hold df,sigma; free coordinates mu. -/
theorem lst_hold_df_sigma {p : V} (hp : p ∈ lstPositiveDomain)
    (sample : IIDSample P (lstLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 1)))
    (hmax : MaximizesInProbability sample (fun x z ↦ lstLogDensity x (slice (oneFree 0) p z))
      (slice (oneFree 0) p ⁻¹' lstPositiveDomain) m) :
    Consistent P m.estimate (Held.freeTruth (oneFree 0) p) ∧
      Efficient P m.estimate (Held.freeTruth (oneFree 0) p)
        ((Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))).submatrix (oneFree 0) (oneFree 0)) := by
  apply StudentHeldSmallDf.lst_held_mle_limit hp sample (oneFree 0) _ m hmax
  right
  rintro ⟨j,hj⟩
  change (0:Fin 3) = 2 at hj
  exact (by decide : (0:Fin 3) ≠ 2) hj

/-- lst: hold sigma; free coordinates mu,df. -/
theorem lst_hold_sigma {p : V} (hp : p ∈ StudentHeld.lstInterior)
    (sample : IIDSample P (lstLaw p)) (m : EstimatorSequence Ω (EuclideanSpace ℝ (Fin 2)))
    (hmax : MaximizesInProbability sample (fun x z ↦ lstLogDensity x (slice (twoFree 1) p z))
      (slice (twoFree 1) p ⁻¹' lstDomain) m) :
    Consistent P m.estimate (Held.freeTruth (twoFree 1) p) ∧
      Efficient P m.estimate (Held.freeTruth (twoFree 1) p)
        ((Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))).submatrix (twoFree 1) (twoFree 1)) := by
  exact StudentHeld.lst_held_mle_limit_restricted hp sample (twoFree 1) m hmax

end Asymptotics.StudentHeldRows
