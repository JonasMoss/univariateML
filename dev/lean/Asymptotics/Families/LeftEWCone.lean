module

public import Asymptotics.Families.LeftEWMeanHessian
public import Asymptotics.Families.LeftFeasibleTaylor
public import Asymptotics.Families.GammaFaceLimit

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace Matrix
namespace Asymptotics.LeftEWCone
open ExpWeibullInverseFace LeftEWCoreHessian LeftEWCoreMean LeftEWCoreEnvelope LeftEWMeanHessian LeftEWFlatCorrection Face
local notation "V" => EuclideanSpace ℝ (Fin 3)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem domain_convex : Convex ℝ domain := by
  have h : domain={p : V | 0<p 0} ∩ FaceHessianCommon.coordinateDomain 2 := rfl
  rw [h]
  exact ((convex_Ioi (0:ℝ)).linear_preimage (PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) 0).toLinearMap).inter
    (FaceHessianCommon.coordinateDomain_convex 2)

theorem ball_compact {k : ℝ} (hk : 0<k) (m : ℝ) :
    IsCompact (domain∩Metric.closedBall (truth k m) (radius k)) := by
  have h : domain∩Metric.closedBall (truth k m) (radius k)=
      FaceHessianCommon.coordinateDomain 2∩Metric.closedBall (truth k m) (radius k) := by
    ext q
    constructor
    · exact fun h ↦ ⟨h.1.2,h.2⟩
    · intro h
      have hn := Metric.mem_closedBall.mp h.2
      rw [dist_eq_norm] at hn
      have h0 : |q 0-k|≤k/2 := by
        have H := (PiLp.norm_apply_le (q-truth k m) 0).trans (hn.trans (min_le_left _ _))
        simpa only [Real.norm_eq_abs,PiLp.sub_apply,show truth k m 0=k from rfl] using H
      exact ⟨⟨by linarith [(abs_le.mp h0).1],h.1⟩,h.2⟩
  rw [h]
  exact (isCompact_closedBall _ _).inter_left (isClosed_le continuous_const (PiLp.continuous_apply 2 _ 2))

theorem remainder_measurable (k m : ℝ) : Measurable (remainderEnvelope k m) := by
  unfold remainderEnvelope Wsize Esize
  fun_prop

theorem remainder_event {k : ℝ} (hk : 0<k) (m : ℝ)
    (s : IIDSample P (law (truth k m))) :
    ∃ B>0,∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,ω∈G n → empiricalMean s (remainderEnvelope k m) n ω≤B := by
  let B := |∫ y,remainderEnvelope k m y ∂law (truth k m)|+1
  have hB : 0<B := by unfold B; positivity
  let G (n : ℕ) : Set Ω := {w | empiricalMean s (remainderEnvelope k m) n w<B}
  refine ⟨B,hB,G,?_,fun n w hw ↦ (show _<B from hw).le⟩
  apply nullEvent_failure
  · intro n
    exact nullMeasurableSet_lt ((Finset.aemeasurable_fun_sum _ fun i _ ↦ (remainder_measurable k m).comp_aemeasurable
      (s.law i).aemeasurable).const_smul (n:ℝ)⁻¹) aemeasurable_const
  · filter_upwards [s.empiricalMean_tendsto_ae (remainder_measurable k m) (remainder_integrable hk m)] with w hw
    change ∀ᶠ n in atTop, empiricalMean s (remainderEnvelope k m) n w < B
    apply hw.eventually (p:=fun y ↦ y<B)
    apply Iio_mem_nhds
    unfold B
    linarith [le_abs_self (∫ y,remainderEnvelope k m y ∂law (truth k m))]

theorem remainder_mean_bound {k : ℝ} (hk : 0<k) (m : ℝ)
    (s : IIDSample P (law (truth k m))) (n : ℕ) (ω : Ω) {p : V}
    (hp : p∈domain) (hn : ‖p-truth k m‖≤radius k) :
    |empiricalMean s (fun y ↦ extLog y p) n ω-empiricalMean s (fun y ↦ coreLog y p) n ω|≤
    ‖p-truth k m‖^3*empiricalMean s (remainderEnvelope k m) n ω := by
  have ht : p 2≤‖p-truth k m‖ := by
    have H := PiLp.norm_apply_le (p-truth k m) 2
    simp only [Real.norm_eq_abs,PiLp.sub_apply,show truth k m 2=0 from rfl,sub_zero,abs_of_nonneg hp.2] at H
    exact H
  unfold empiricalMean
  rw [smul_eq_mul,smul_eq_mul,smul_eq_mul,← mul_sub,abs_mul,abs_of_nonneg (inv_nonneg.mpr (Nat.cast_nonneg n)),← Finset.sum_sub_distrib]
  have hS := Finset.abs_sum_le_sum_abs (s:=Finset.range n) (f:=fun i ↦ extLog (s.obs i ω) p-coreLog (s.obs i ω) p)
  have hC : ∑ i∈Finset.range n, |extLog (s.obs i ω) p-coreLog (s.obs i ω) p|≤
      ∑ i∈Finset.range n, ‖p-truth k m‖^3*remainderEnvelope k m (s.obs i ω) := by
    apply Finset.sum_le_sum
    intro i _
    exact (local_correction_bound hk m _ hp hn).trans (mul_le_mul_of_nonneg_right (pow_le_pow_left₀ hp.2 ht 3)
      (by unfold remainderEnvelope Wsize Esize; positivity))
  have H := mul_le_mul_of_nonneg_left (hS.trans hC) (inv_nonneg.mpr (Nat.cast_nonneg n))
  rw [← Finset.mul_sum] at H
  convert H using 1 <;> ring

theorem ext_local_event {k : ℝ} (hk : 0<k) (m : ℝ)
    (s : IIDSample P (law (truth k m))) {ε : ℝ} (hε : 0<ε) :
    ∃ r>0,∃ G : ℕ→Set Ω,Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω,ω∈G n → ∀ w∈domain, ‖w-truth k m‖≤r →
      |empiricalMean s (fun y ↦ extLog y w) n ω-
        empiricalMean s (fun y ↦ extLog y (truth k m)) n ω-
        ⟪empiricalMean s (faceScore k m) n ω,w-truth k m⟫_ℝ+
        ⟪op (information k m) (w-truth k m),w-truth k m⟫_ℝ/2|≤ε*‖w-truth k m‖^2 := by
  obtain ⟨r,hr,G,hG,hbound⟩ := LeftFeasibleTaylor.local_joint_event
    (ℓ:=coreLog) (g:=score) (J:=op (information k m)) domain_convex (truth_mem hk m)
    (radius_pos hk) (ball_compact hk m) (fun y q hq ↦ core_deriv y hq.1)
    (fun y q hq ↦ score_deriv y hq.1) (fun y ↦ (hessian_continuousOn y).mono inter_subset_left)
    (fun q _ ↦ (hessian_continuous_y q).measurable) (envelope_integrable hk m)
    (fun y q hq ↦ local_hessian_bound hk m y hq.1 (by simpa [dist_eq_norm] using Metric.mem_closedBall.mp hq.2))
    (mean_hessian hk m) s (half_pos hε)
  obtain ⟨B,hB,H,hH,hBH⟩ := remainder_event hk m s
  let r' := min r (min (radius k) (ε/(2*B)))
  refine ⟨r',lt_min hr (lt_min (radius_pos hk) (by positivity)),fun n ↦ G n∩H n,?_,?_⟩
  · apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (by simpa using hG.add hH) (Eventually.of_forall fun _ ↦ bot_le)
    exact Eventually.of_forall fun n ↦ by rw [compl_inter]; exact measure_union_le _ _
  intro n ω hω w hw hn
  have hnr := hn.trans (min_le_left _ _)
  have hnR := hn.trans ((min_le_right _ _).trans (min_le_left _ _))
  have hnE := hn.trans ((min_le_right _ _).trans (min_le_right _ _))
  have hcore := hbound n ω hω.1 w hw hnr
  simp_rw [score_truth hk m] at hcore
  have hrem := remainder_mean_bound hk m s n ω hw hnR
  have hrem' := hrem.trans (mul_le_mul_of_nonneg_left (hBH n ω hω.2) (by positivity))
  have hC : ‖w-truth k m‖*B≤ε/2 := by
    have H := (le_div_iff₀ (show 0<2*B by positivity)).mp hnE
    linarith
  have hC' := mul_le_mul_of_nonneg_left hC (sq_nonneg ‖w-truth k m‖)
  simp_rw [core_face (p:=truth k m) rfl]
  let D := empiricalMean s (fun y ↦ coreLog y w) n ω-
    empiricalMean s (fun y ↦ coreLog y (truth k m)) n ω-
    ⟪empiricalMean s (faceScore k m) n ω,w-truth k m⟫_ℝ+
    ⟪op (information k m) (w-truth k m),w-truth k m⟫_ℝ/2
  let R := empiricalMean s (fun y ↦ extLog y w) n ω-empiricalMean s (fun y ↦ coreLog y w) n ω
  have he : empiricalMean s (fun y ↦ extLog y w) n ω-
      empiricalMean s (fun y ↦ coreLog y (truth k m)) n ω-
      ⟪empiricalMean s (faceScore k m) n ω,w-truth k m⟫_ℝ+
      ⟪op (information k m) (w-truth k m),w-truth k m⟫_ℝ/2=D+R := by unfold D R; ring
  rw [he]
  apply (abs_add_le D R).trans
  change |D|≤_ at hcore
  change |R|≤_ at hrem'
  nlinarith only [hcore,hrem',hC']

theorem expansions {k : ℝ} (hk : 0<k) (m : ℝ) (s : IIDSample P (law (truth k m))) :
    UniformExpansion P (localDomain domain (truth k m)) (contrast s extLog (truth k m))
      (op (information k m)) (normalizedScore s (faceScore k m)) ∧
    RelativeExpansion P (localDomain domain (truth k m)) (contrast s extLog (truth k m))
      (op (information k m)) (normalizedScore s (faceScore k m)) (matrixInformation (information_posDef hk m)).curvature := by
  have hscale : Tendsto Face.scale atTop atTop := by
    refine (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (Face.scale_eq hn).symm
  constructor
  · intro R ε hε
    let R' := max 1 |R|
    have hR' : 0<R' := zero_lt_one.trans_le (le_max_left _ _)
    let e := ε/(2*R'^2)
    have he : 0<e := by positivity
    obtain ⟨r,hr,G,hG,hbound⟩ := ext_local_event hk m s he
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG (Eventually.of_forall fun _ ↦ zero_le)
    filter_upwards [eventually_gt_atTop (0:ℕ),hscale.eventually (eventually_gt_atTop (R'/r))] with n hn hnr
    apply measure_mono
    rintro ω ⟨h,hh,hR,hbad⟩ hw
    have hR'' : ‖h‖≤R' := hR.trans ((le_abs_self _).trans (le_max_right _ _))
    have hs : ‖h‖≤Face.scale n*r := hR''.trans (le_of_lt ((div_lt_iff₀ hr).mp hnr))
    have hb := LeftFeasibleTaylor.contrast_bound (g:=fun y _ ↦ faceScore k m y) s hn ω hh hs (hbound n ω hw)
    have hsq := pow_le_pow_left₀ (norm_nonneg _) hR'' 2
    have hmul := mul_le_mul_of_nonneg_left hsq he.le
    have heq : e*R'^2=ε/2 := by dsimp [e]; field_simp
    linarith [hbad.trans (hb.trans hmul),heq]
  · let κ := (matrixInformation (information_posDef hk m)).curvature
    have hκ : 0<κ := (matrixInformation (information_posDef hk m)).positive
    let e := κ/8
    have he : 0<e := by positivity
    obtain ⟨r,hr,G,hG,hbound⟩ := ext_local_event hk m s he
    refine ⟨r,hr,?_⟩
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG (Eventually.of_forall fun _ ↦ zero_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    apply measure_mono
    rintro ω ⟨h,hh,hpos,hsmall,hbad⟩ hw
    have hb := LeftFeasibleTaylor.contrast_bound (g:=fun y _ ↦ faceScore k m y) s hn ω hh hsmall (hbound n ω hw)
    have hlt : e*‖h‖^2<κ/4*‖h‖^2 := mul_lt_mul_of_pos_right (by dsimp [e]; linarith) (sq_pos_of_pos hpos)
    exact (not_lt_of_ge (hbad.trans hb)) hlt

theorem extLog_measurable : Measurable (fun z : ℝ×V ↦ extLog z.1 z.2) := by
  have hQ := expQ_cont.measurable
  have hρ : Measurable rho := (expNegInvGlue.contDiff (n:=2)).continuous.measurable
  have hq : Measurable Binet.logQuot := GammaFace.measurable_logQuot
  unfold extLog u w phase
  fun_prop

theorem tangent_eq {k : ℝ} (hk : 0<k) (m : ℝ) :
    tangent domain (truth k m)=FaceHessianCommon.coordinateDomain 2 := by
  let C : Set V := FaceHessianCommon.coordinateDomain 2
  have hclosed : IsClosed C := isClosed_le continuous_const (PiLp.continuous_apply 2 _ 2)
  have hsub : (⋃ n,localDomain domain (truth k m) n)⊆C := by
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have H : 0≤(localMap (truth k m) n h) 2 := hn.2
    change 0≤0+(Face.scale n)⁻¹*h 2 at H
    exact (mul_nonneg_iff_of_pos_left (inv_pos.mpr (Face.scale_pos n))).mp (by simpa using H)
  unfold tangent
  refine le_antisymm (closure_minimal hsub hclosed) ?_
  intro h hh
  apply subset_closure
  have hscale : Tendsto Face.scale atTop atTop := by
    refine (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (Face.scale_eq hn).symm
  obtain ⟨n,hn⟩ := (hscale.eventually (eventually_gt_atTop ((|h 0|+1)/k))).exists
  refine mem_iUnion.mpr ⟨n,?_⟩
  change 0<k+(Face.scale n)⁻¹*h 0 ∧ 0≤0+(Face.scale n)⁻¹*h 2
  constructor
  · rw [inv_mul_eq_div,show k+h 0/Face.scale n=(k*Face.scale n+h 0)/Face.scale n by field_simp [(Face.scale_pos n).ne']]
    exact div_pos (by linarith [neg_abs_le (h 0),(div_lt_iff₀ hk).mp hn]) (Face.scale_pos n)
  · simpa only [zero_add] using mul_nonneg (inv_nonneg.mpr (Face.scale_pos n).le) hh

/-- Inverse-Weibull face, with effective rate, location, reciprocal
log-exponent as the three coordinates. -/
theorem cone_limit {k : ℝ} (hk : 0<k) (m : ℝ)
    (s : IIDSample P (law (truth k m))) (est : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s extLog domain est) :
    let I := matrixInformation (information_posDef hk m)
    let a := argmax (C:=tangent domain (truth k m)) isClosed_closure (zero_mem_tangent domain (truth k m) (truth_mem hk m)) I
    TendstoInDistribution (rootNError est.estimate (truth k m)) atTop
      (a ∘ (op (information k m) : V→V)) (fun _ ↦ P) (multivariateGaussian 0 (information k m)⁻¹) := by
  have hs := FaceHessianCommon.score_clt (p:=truth k m) (g:=fun y _ ↦ faceScore k m y) (scoreMoments hk m) s
  obtain ⟨hU,hR⟩ := expansions hk m s
  have hmeas (n : ℕ) : AEMeasurable (fun w ↦ sampleLogLikelihood s extLog n w (est.estimate n w)-
      sampleLogLikelihood s extLog n w (truth k m)) P := by
    unfold sampleLogLikelihood
    exact (Finset.aemeasurable_fun_sum _ fun i _ ↦ extLog_measurable.comp_aemeasurable
      ((s.law i).aemeasurable.prodMk (est.measurable_estimate n).aemeasurable)).sub
      (Finset.aemeasurable_fun_sum _ fun i _ ↦ extLog_measurable.comp_aemeasurable
        ((s.law i).aemeasurable.prodMk aemeasurable_const))
  exact (Face.local_mle_limit domain_convex (truth_mem hk m) (matrixInformation (information_posDef hk m))
    hs hU hR est hm (LeftEWRetention.mle_consistent hk s est hm) hmeas).1

#print axioms cone_limit
end Asymptotics.LeftEWCone
