module

public import Asymptotics.Families.StudentHeavyReported
public import Asymptotics.Held.CoordinateGeneral
import Mathlib.Analysis.Calculus.ContDiff.WithLp
import Mathlib.Analysis.Calculus.FDeriv.CompCLM
import Mathlib.Analysis.InnerProductSpace.Adjoint
import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.Analysis.SpecialFunctions.Log.Deriv

set_option linter.style.header false

/-! # Held coordinates of the two Student parameterizations -/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal InnerProductSpace
open Real

namespace Asymptotics.StudentHeld

open StudentCommon
open Face.StudentT (logDensity domain)

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)
local notation "EndV" => V →L[ℝ] V

def lstInterior : Set V := {p | 0 < p 1 ∧ 1 < p 2}

theorem lstInterior_open : IsOpen lstInterior :=
  (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 1)).inter
    (isOpen_lt continuous_const (PiLp.continuous_apply 2 _ 2))

theorem lstInterior_subset : lstInterior ⊆ lstDomain := fun _ h ↦ ⟨h.1,h.2.le⟩

theorem lstChart_heavy {p : V} (hp : p ∈ lstInterior) : lstChart p ∈ heavyDomain :=
  ⟨(lstChart_mem (lstInterior_subset hp)).1, inv_lt_one_of_one_lt₀ hp.2⟩

theorem stdChart_heavy {p : V} (hp : p ∈ stdDomain) : stdChart p ∈ heavyDomain :=
  ⟨(stdChart_mem hp).1,by linarith [(stdChart_mem hp).2]⟩

theorem lstChart_smooth : ContDiffOn ℝ 2 lstChart lstInterior := by
  apply contDiffOn_piLp' (p := 2)
  intro i
  have hcoord (j : Fin 3) : ContDiffOn ℝ 2 (fun p : V ↦ p j) lstInterior := contDiffOn_piLp_apply 2
  fin_cases i
  · exact hcoord 0
  · change ContDiffOn ℝ 2 (fun p : V ↦ log (p 1)) lstInterior
    exact (hcoord 1).log (fun _ hp ↦ hp.1.ne')
  · change ContDiffOn ℝ 2 (fun p : V ↦ (p 2)⁻¹) lstInterior
    exact (hcoord 2).inv (fun _ hp ↦ (zero_lt_one.trans hp.2).ne')

theorem stdChart_smooth : ContDiffOn ℝ 2 stdChart stdDomain := by
  apply contDiffOn_piLp' (p := 2)
  intro i
  have hcoord (j : Fin 3) : ContDiffOn ℝ 2 (fun p : V ↦ p j) stdDomain := contDiffOn_piLp_apply 2
  fin_cases i
  · exact hcoord 0
  · change ContDiffOn ℝ 2 (fun p : V ↦ log (UnivariateML.TDist.ordinaryScale (p 2) (p 1))) stdDomain
    have hv : ∀ p ∈ stdDomain, 0 < p 2 := fun p hp ↦ by linarith [hp.2]
    have hfrac : ∀ p ∈ stdDomain, 0 < (p 2-2)/p 2 :=
      fun p hp ↦ div_pos (sub_pos.mpr hp.2) (hv p hp)
    have hD : ContDiffOn ℝ 2 (fun p : V ↦ (p 2-2)/p 2) stdDomain :=
      ((hcoord 2).sub contDiffOn_const).div (hcoord 2)
        (fun p hp ↦ (hv p hp).ne')
    have hS : ContDiffOn ℝ 2 (fun p : V ↦ sqrt ((p 2-2)/p 2)) stdDomain :=
      hD.sqrt (fun p hp ↦ (hfrac p hp).ne')
    unfold UnivariateML.TDist.ordinaryScale
    exact ((hcoord 1).mul hS).log
      (fun p hp ↦ (mul_pos hp.1 (sqrt_pos_of_pos (hfrac p hp))).ne')
  · change ContDiffOn ℝ 2 (fun p : V ↦ (p 2)⁻¹) stdDomain
    exact (hcoord 2).inv (fun p hp ↦ (show 0 < p 2 by linarith [hp.2]).ne')

/-- The adjoint operation is real-linear and an isometry. -/
noncomputable def adjL : EndV →L[ℝ] EndV :=
  (ContinuousLinearMap.adjoint : EndV ≃ₗᵢ[ℝ] EndV).toContinuousLinearMap

noncomputable def pullScore (c : V → V) (x : ℝ) (p : V) : V :=
  adjL (fderiv ℝ c p) (gradient x (c p))

noncomputable def pullHessian (c : V → V) (x : ℝ) (p : V) : EndV :=
  (adjL (fderiv ℝ c p)).comp (hessian x (c p) ∘L fderiv ℝ c p) +
    (fderiv ℝ (fun q ↦ adjL (fderiv ℝ c q)) p).flip (gradient x (c p))

theorem pull_deriv {c : V → V} {O : Set V} (ho : IsOpen O)
    (hc : ContDiffOn ℝ 2 c O) (hm : MapsTo c O heavyDomain)
    (x : ℝ) {p : V} (hp : p ∈ O) :
    HasFDerivAt (fun q ↦ logDensity x (c q)) (innerSL ℝ (pullScore c x p)) p := by
  have hC := (hc.differentiableOn (by norm_num) p hp).differentiableAt (ho.mem_nhds hp)
  have hd := (hasFDerivAt_logDensity x (hm hp).1).comp p hC.hasFDerivAt
  apply hd.congr_fderiv
  ext v
  exact ((fderiv ℝ c p).adjoint_inner_left v (gradient x (c p))).symm

theorem adj_smooth {c : V → V} {O : Set V} (ho : IsOpen O)
    (hc : ContDiffOn ℝ 2 c O) :
    ContDiffOn ℝ 1 (fun q ↦ adjL (fderiv ℝ c q)) O :=
  adjL.contDiff.comp_contDiffOn (hc.fderiv_of_isOpen ho (by norm_num))

theorem pull_gradient_deriv {c : V → V} {O : Set V} (ho : IsOpen O)
    (hc : ContDiffOn ℝ 2 c O) (hm : MapsTo c O heavyDomain)
    (x : ℝ) {p : V} (hp : p ∈ O) :
    HasFDerivAt (pullScore c x) (pullHessian c x p) p := by
  have hC := (hc.differentiableOn (by norm_num) p hp).differentiableAt (ho.mem_nhds hp)
  have hA := ((adj_smooth ho hc).differentiableOn (by norm_num) p hp).differentiableAt (ho.mem_nhds hp)
  exact hA.hasFDerivAt.clm_apply ((hasFDerivAt_gradient x (hm hp).1).comp p hC.hasFDerivAt)


set_option backward.isDefEq.respectTransparency false in
theorem flip_continuous : Continuous (fun f : V →L[ℝ] EndV ↦ f.flip) := by
  have h : Isometry (fun f : V →L[ℝ] EndV ↦ f.flip) := by
    apply Isometry.of_dist_eq
    intro a b
    rw [dist_eq_norm,dist_eq_norm,← show (a-b).flip = a.flip-b.flip by ext x y; rfl,
      ContinuousLinearMap.opNorm_flip]
  exact h.continuous

theorem pull_hessian_continuous {c : V → V} {O : Set V} (ho : IsOpen O)
    (hc : ContDiffOn ℝ 2 c O) (hm : MapsTo c O heavyDomain) (x : ℝ) :
    ContinuousOn (pullHessian c x) O := by
  have hC : ContinuousOn (fderiv ℝ c) O := hc.continuousOn_fderiv_of_isOpen ho (by norm_num)
  have hA : ContinuousOn (fun q ↦ adjL (fderiv ℝ c q)) O :=
    adjL.continuous.comp_continuousOn hC
  have hD : ContinuousOn (fderiv ℝ (fun q ↦ adjL (fderiv ℝ c q))) O :=
    (adj_smooth ho hc).continuousOn_fderiv_of_isOpen ho (by norm_num)
  have hH : ContinuousOn (fun q ↦ hessian x (c q)) O := by
    intro p hp
    exact (hessian_continuousAt x (hm hp).1).comp_continuousWithinAt (hc.continuousOn p hp)
  have hG : ContinuousOn (fun q ↦ gradient x (c q)) O := by
    intro p hp
    exact (hasFDerivAt_gradient x (hm hp).1).continuousAt.comp_continuousWithinAt (hc.continuousOn p hp)
  exact (hA.clm_comp (hH.clm_comp hC)).add
    ((flip_continuous.comp_continuousOn hD).clm_apply hG)

theorem pull_hessian_measurable {c : V → V} {O : Set V}
    (hm : MapsTo c O heavyDomain) {p : V} (hp : p ∈ O) :
    Measurable (fun x ↦ pullHessian c x p) := by
  let A := fderiv ℝ c p
  let B := fderiv ℝ (fun q ↦ adjL (fderiv ℝ c q)) p
  change Measurable (fun x ↦ Held.compress A (hessian x (c p)) + B.flip (gradient x (c p)))
  exact ((Held.compress A).continuous.measurable.comp (hessian_measurable (hm hp).1)).add
    (B.flip.continuous.measurable.comp (gradient_measurable (hm hp).1))

/-- The old integrable first-moment envelope also dominates the new Hessian.
The extra term is linear in the score, because it comes from the second
derivative of the parameter chart. -/
theorem pull_envelope {c : V → V} {O : Set V} (ho : IsOpen O)
    (hc : ContDiffOn ℝ 2 c O) (hm : MapsTo c O heavyDomain)
    {p : V} (hp : p ∈ O) :
    ∃ r > (0:ℝ), Metric.closedBall p r ⊆ O ∧
      ∃ C > (0:ℝ), ∀ x q, q ∈ Metric.closedBall p r →
        ‖pullHessian c x q‖ ≤ C*(1+|x|) := by
  obtain ⟨s,hs,hball,H,hH,hHbound⟩ := StudentHeavy.compact_hessian_envelope (hm hp)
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
  have hKI : IsCompact (c '' K) := hK.image_of_continuousOn (hc.continuousOn.mono hKO)
  obtain ⟨S,hS,hSb⟩ := StudentHeavy.compact_score_envelope hKI
    (by rintro _ ⟨q,hq,rfl⟩; exact hm (hKO hq))
  let C := (|A|+1)^2*H+(|B|+1)*(S+1)
  refine ⟨r/2,half_pos hr,hKO,C,by dsimp [C]; positivity,?_⟩
  intro x q hq
  let U := fderiv ℝ c q
  let W := fderiv ℝ (fun q ↦ adjL (fderiv ℝ c q)) q
  have hU : ‖U‖ ≤ |A|+1 := by
    have hh := hA U ⟨q,hq,rfl⟩
    linarith [le_abs_self A]
  have hW : ‖W‖ ≤ |B|+1 := by
    have hh := hB W ⟨q,hq,rfl⟩
    linarith [le_abs_self B]
  have hG : ‖gradient x (c q)‖ ≤ (S+1)*(1+|x|) := by
    have hh := hSb x (c q) ⟨q,hq,rfl⟩
    nlinarith only [hh,sq_nonneg (‖gradient x (c q)‖-1),abs_nonneg x]
  have hessianBound := hHbound x (c q) (hKC hq)
  have h₁ : ‖U.adjoint.comp (hessian x (c q) ∘L U)‖ ≤ (|A|+1)^2*(H*(1+|x|)) := by
    calc
      _ ≤ ‖U.adjoint‖ * ‖hessian x (c q) ∘L U‖ := ContinuousLinearMap.opNorm_comp_le _ _
      _ ≤ ‖U‖*(‖hessian x (c q)‖*‖U‖) := by
        rw [LinearIsometryEquiv.norm_map]
        gcongr
        exact ContinuousLinearMap.opNorm_comp_le _ _
      _ ≤ (|A|+1)*(H*(1+|x|)*(|A|+1)) := by gcongr
      _ = _ := by ring
  have h₂ : ‖W.flip (gradient x (c q))‖ ≤ (|B|+1)*((S+1)*(1+|x|)) := by
    refine (W.flip.le_opNorm _).trans ?_
    rw [ContinuousLinearMap.opNorm_flip]
    gcongr
  change ‖U.adjoint.comp (hessian x (c q) ∘L U)+W.flip (gradient x (c q))‖ ≤ _
  refine (norm_add_le _ _).trans ?_
  dsimp [C]
  nlinarith only [h₁,h₂]

def point (O : Set V) (ho : IsOpen O) (p : V) (hp : p ∈ O) : InteriorPoint V :=
  ⟨O,ho,p,hp⟩

theorem pull_local {c : V → V} {O : Set V} (ho : IsOpen O)
    (hc : ContDiffOn ℝ 2 c O) (hm : MapsTo c O heavyDomain)
    {p : V} (hp : p ∈ O) :
    Nonempty (LocalLikelihood (ν := law (c p)) (point O ho p hp)
      (fun x q ↦ logDensity x (c q)) (pullScore c) (pullHessian c)) := by
  obtain ⟨r,hr,hball,C,hC,hbound⟩ := pull_envelope ho hc hm hp
  letI := law_isProbabilityMeasure (heavyDomain_subset (hm hp))
  refine ⟨⟨r,hr,hball,fun x q hq ↦ pull_deriv ho hc hm x (hball hq),
    fun x q hq ↦ pull_gradient_deriv ho hc hm x (hball hq),
    fun x ↦ (pull_hessian_continuous ho hc hm x).mono hball,
    fun q hq ↦ pull_hessian_measurable hm (hball hq),
    fun x ↦ C*(1+|x|),?_,hbound⟩⟩
  exact ((integrable_const 1).add (abs_integrable (hm hp).1 (hm hp).2)).const_mul C

theorem pull_mean_hessian {c : V → V} {p : V} (hp : c p ∈ heavyDomain) :
    (∫ x, pullHessian c x p ∂law (c p)) =
      -op (Held.information (fderiv ℝ c p) (information (c p))) := by
  let A := fderiv ℝ c p
  let B := fderiv ℝ (fun q ↦ adjL (fderiv ℝ c q)) p
  have hH := StudentHeavy.hessian_integrable hp
  have hG := StudentHeavy.gradient_integrable hp
  change (∫ x, Held.compress A (hessian x (c p)) + B.flip (gradient x (c p)) ∂law (c p)) = _
  rw [integral_add ((Held.compress A).integrable_comp hH) (B.flip.integrable_comp hG),
    (Held.compress A).integral_comp_comm hH, B.flip.integral_comp_comm hG,
    StudentHeavy.centered_score hp, map_zero,add_zero,StudentHeavy.mean_hessian hp,map_neg,
    Held.information_operator,Held.compress_apply]


theorem pull_information_eq {c : V → V} {p : V} {A : Matrix (Fin 3) (Fin 3) ℝ}
    (hc : HasFDerivAt c (op A⁻¹) p) :
    Held.information (fderiv ℝ c p) (information (c p)) =
      Reparam.targetInformation A (information (c p)) := by
  rw [hc.fderiv]
  apply (Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 3)).injective
  change op (Held.information (op A⁻¹) (information (c p))) = op (Reparam.targetInformation A (information (c p)))
  rw [Held.information_operator]
  have ha : (op A⁻¹).adjoint = op (A⁻¹)ᵀ :=
    (map_star (op : Matrix (Fin 3) (Fin 3) ℝ ≃⋆ₐ[ℝ] (V →L[ℝ] V)) A⁻¹).symm
  rw [ha,Reparam.targetInformation,map_mul,map_mul]
  ext v
  rfl

theorem chart_fderiv_injective {c : V → V} {p : V} {A : Matrix (Fin 3) (Fin 3) ℝ}
    (hc : HasFDerivAt c (op A⁻¹) p) (hA : IsUnit A) :
    Function.Injective (fderiv ℝ c p) := by
  rw [hc.fderiv]
  have hleft (x : V) : op A (op A⁻¹ x) = x := by
    rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv A
      ((Matrix.isUnit_iff_isUnit_det _).mp hA),map_one]
    rfl
  exact Function.LeftInverse.injective hleft

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Positive separation outside every physical-coordinate neighborhood:
continuity of the inverse chart pulls back the original closed-chart
exclusion. No fitted slice is assumed to be compact. -/
theorem reported_excludes {c R : V → V} {D : Set V} {p : V} (hp : p ∈ D)
    (hm : MapsTo c D domain) (hheavy : c p ∈ heavyDomain)
    (hinv : ∀ q ∈ D, R (c q) = q) (hR : ContinuousAt R (c p))
    (sample : IIDSample P (law (c p))) {r : ℝ} (hr : 0 < r) :
    ∃ δ > (0:ℝ), Excludes P (meanGap sample (fun x q ↦ logDensity x (c q)) p)
      (D \ Metric.ball p r) δ := by
  obtain ⟨s,hs,hsub⟩ := Metric.mem_nhds_iff.mp
    (hR.preimage_mem_nhds (Metric.ball_mem_nhds (R (c p)) hr))
  obtain ⟨δ,hδ,G,hG,hb⟩ := StudentHeavy.excludes_outside_ball hheavy sample hs
  refine ⟨δ,hδ,G,hG,?_⟩
  intro n w hw q hq
  change δ < meanGap sample logDensity (c p) n w (c q)
  apply hb n w hw (c q)
  refine ⟨hm hq.1,?_⟩
  intro h
  have h' := hsub h
  change R (c q) ∈ Metric.ball (R (c p)) r at h'
  rw [hinv q hq.1,hinv p hp] at h'
  exact hq.2 h'

theorem std_excludes {p : V} (hp : p ∈ stdDomain)
    (sample : IIDSample P (stdLaw p)) {r : ℝ} (hr : 0 < r) :
    ∃ δ > (0:ℝ), Excludes P (meanGap sample stdLogDensity p)
      (stdDomain \ Metric.ball p r) δ := by
  exact reported_excludes hp (fun q hq ↦ heavyDomain_subset (stdChart_heavy hq))
    (stdChart_heavy hp) (fun q hq ↦ stdReport_chart hq)
    (stdReport_hasFDerivAt (stdChart_mem hp)).continuousAt sample hr

theorem lst_excludes {p : V} (hp : p ∈ lstInterior)
    (sample : IIDSample P (lstLaw p)) {r : ℝ} (hr : 0 < r) :
    ∃ δ > (0:ℝ), Excludes P (meanGap sample lstLogDensity p)
      (lstDomain \ Metric.ball p r) δ := by
  exact reported_excludes (lstInterior_subset hp)
    (fun q hq ↦ ⟨(lstChart_mem hq).1.le,(lstChart_mem hq).2⟩)
    (lstChart_heavy hp) (fun q hq ↦ lstReport_chart hq)
    (lstReport_hasFDerivAt (lstChart_heavy hp).1).continuousAt sample hr

variable {k : ℕ}
local notation "F" => EuclideanSpace ℝ (Fin k)

noncomputable def slice (e : Fin k ↪ Fin 3) (p : V) : F → V :=
  Held.chart (Held.includeCoordinates e) p (Held.freeTruth e p)

theorem slice_truth (e : Fin k ↪ Fin 3) (p : V) :
    slice e p (Held.freeTruth e p) = p := by simp [slice,Held.chart]

theorem slice_isometry (e : Fin k ↪ Fin 3) (p : V) : Isometry (slice e p) :=
  Held.chart_isometry _ (Held.includeCoordinates_isometry e) _ _

/-- Restrict full-domain separation to an arbitrary physical coordinate
slice, then use the local structure on the interior part of the slice.
The actual fit domain can be larger than the open local domain. -/
theorem slice_limit {c : V → V} {D O : Set V} (ho : IsOpen O)
    (hOD : O ⊆ D) (hc : ContDiffOn ℝ 2 c O) (hm : MapsTo c O heavyDomain)
    {p : V} (hp : p ∈ O) {A : Matrix (Fin 3) (Fin 3) ℝ}
    (hder : HasFDerivAt c (op A⁻¹) p) (hA : IsUnit A)
    (sample : IIDSample P (law (c p)))
    (hE : ∀ r > (0:ℝ), ∃ δ > (0:ℝ), Excludes P
      (meanGap sample (fun x q ↦ logDensity x (c q)) p) (D \ Metric.ball p r) δ)
    (e : Fin k ↪ Fin 3) (m : EstimatorSequence Ω F)
    (hmax : MaximizesInProbability sample (fun x z ↦ logDensity x (c (slice e p z)))
      (slice e p ⁻¹' D) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p)
        ((Reparam.targetInformation A (information (c p))).submatrix e e) := by
  let t := Held.freeTruth e p
  let f := slice e p
  let K := D ∩ Metric.ball p 1
  have hcons : Consistent P m.estimate t := by
    have ht : f t ∈ D := by change slice e p (Held.freeTruth e p) ∈ D; rw [slice_truth]; exact hOD hp
    apply Held.consistent_of_excludes (L := fun x q ↦ logDensity x (c q))
      (domain := D) (K := K) (f := f) (truth := t) sample (slice_isometry e p) ht ?_ ?_ m hmax
    · change ∃ δ > (0:ℝ), Excludes P (meanGap sample (fun x q ↦ logDensity x (c q)) (slice e p (Held.freeTruth e p))) (D \ K) δ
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
  have hs := Held.scoreMoments_restrict (StudentHeavy.scoreMoments (hm hp))
    (fderiv ℝ c p) (chart_fderiv_injective hder hA)
  have hfin := Held.mle_limit_of_consistent hl hi hs
    (Held.includeCoordinates e) (Held.includeCoordinates_isometry e) t m hcons hmax'
  rw [Held.includeCoordinates_information,pull_information_eq hder] at hfin
  exact hfin

/-- All nonempty coordinate selections of std; held coefficients are
exactly their reported physical values. -/
theorem std_held_mle_limit {p : V} (hp : p ∈ stdDomain)
    (sample : IIDSample P (stdLaw p)) (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω F)
    (hmax : MaximizesInProbability sample (fun x z ↦ stdLogDensity x (slice e p z))
      (slice e p ⁻¹' stdDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p)
        ((Reparam.targetInformation (stdJacobian (stdChart p)) (information (stdChart p))).submatrix e e) := by
  exact slice_limit stdDomain_open Subset.rfl stdChart_smooth (fun _ h ↦ stdChart_heavy h)
    hp (stdChart_hasFDerivAt hp) (stdJacobian_isUnit (stdChart_mem hp)) sample
    (fun r hr ↦ std_excludes hp sample hr) e m hmax

/-- The df>=1 fit domain, restricted to an arbitrary physical slice.
For lst holds which exempt the df lower bound this is only the restricted
slice; the unrestricted fit needs additional confinement. -/
theorem lst_held_mle_limit_restricted {p : V} (hp : p ∈ lstInterior)
    (sample : IIDSample P (lstLaw p)) (e : Fin k ↪ Fin 3)
    (m : EstimatorSequence Ω F)
    (hmax : MaximizesInProbability sample (fun x z ↦ lstLogDensity x (slice e p z))
      (slice e p ⁻¹' lstDomain) m) :
    Consistent P m.estimate (Held.freeTruth e p) ∧
      Efficient P m.estimate (Held.freeTruth e p)
        ((Reparam.targetInformation (lstJacobian (lstChart p)) (information (lstChart p))).submatrix e e) := by
  exact slice_limit lstInterior_open lstInterior_subset lstChart_smooth (fun _ h ↦ lstChart_heavy h)
    hp (StudentHeavy.lstChart_hasFDerivAt (lstInterior_subset hp) hp.2)
    (lstJacobian_isUnit (lstChart_heavy hp).1) sample
    (fun r hr ↦ lst_excludes hp sample hr) e m hmax

end Asymptotics.StudentHeld
