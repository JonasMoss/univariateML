module
public import Asymptotics.Chaining.HalfspaceClamp
public import Asymptotics.Chaining.NormalizedFaceMean
public import Asymptotics.Held.C1
set_option linter.style.header false
@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal NNReal
namespace Asymptotics.Chaining
variable {d : ℕ} {Ω X : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
  {P : Measure Ω} [IsProbabilityMeasure P] {ν : Measure X} [IsProbabilityMeasure ν]
local notation "V" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin d)

noncomputable def faceInformation {I : Matrix (Fin d) (Fin d) ℝ} (hI : I.PosDef) :
    Face.Information (op I) := by
  have hpos (x : V) (hx : x≠0) : 0<⟪op I x,x⟫ := by
    have hne : x.ofLp ≠ 0 := fun h ↦ hx (by simpa using congrArg (WithLp.toLp 2) h)
    rw [real_inner_comm,Matrix.inner_toEuclideanCLM]
    exact hI.dotProduct_mulVec_pos hne
  let h := exists_quadratic_lower_bound (op I) hpos
  exact ⟨fun x y ↦ (information_inner_comm hI.isHermitian x y).trans (real_inner_comm _ _),h.choose,h.choose_spec.1,h.choose_spec.2⟩

/-- The relative expansion and score limit before choosing an estimator.
The same expansion can be restricted to a nested null model. -/
theorem nonsmooth_face_expansion
    (θ : V) (D : Set V) (i : Fin d) (hθ : θ∈D)
    (hhalf : ∀ q∈D, θ i≤q i)
    (ℓ : X → V → ℝ) (score : X → V) (I : Matrix (Fin d) (Fin d) ℝ)
    (moments : ScoreMoments ν score I)
    {ρ : ℝ} (hρ : 0<ρ)
    (hball : ∀ q∈Metric.closedBall θ ρ, θ i≤q i → q∈D)
    (hℓ : ∀ q, Measurable (fun x ↦ ℓ x q))
    (hC1 : ∀ᵐ x ∂ν, ContDiffAt ℝ 1 (ℓ x) θ ∧ HasFDerivAt (ℓ x) (innerSL ℝ (score x)) θ)
    (B E : X → ℝ) (hB : ∀ x, 0≤B x) (hBLp : MemLp B 6 ν)
    (hE : Integrable E ν) (hS : ∀ x, ‖score x‖≤B x)
    (hlip : ∀ x q q', q∈Metric.closedBall θ ρ → q'∈Metric.closedBall θ ρ →
      q∈D → q'∈D → |ℓ x q-ℓ x q'|≤B x*‖q-q'‖)
    (hEnv : ∀ q∈D, ‖q-θ‖≤ρ → ∀ x,
      ((1+Real.exp (ℓ x q-ℓ x θ))/2)*(B x)^2+(B x)^2/2≤E x)
    (hNorm : ∀ q∈D, ‖q-θ‖≤ρ → (∫ x,Real.exp (ℓ x q-ℓ x θ) ∂ν)=1)
    (hd0 : 0<d) (hd6 : d<6)
    (sample : IIDSample P ν) :
    Face.RelativePeeling P (Face.localDomain D θ) (Face.contrast sample ℓ θ) (op I)
      (normalizedScore sample score) ∧
    TendstoInDistribution (normalizedScore sample score) atTop (fun z : V ↦ op I z)
      (fun _ ↦ P) (multivariateGaussian 0 I⁻¹) := by
  let ℓ' := clampedCriterion θ i ℓ score
  have hEq : ∀ x q, q∈D → ℓ' x q=ℓ x q := fun x q hq ↦ clampedCriterion_eq θ i ℓ score x (hhalf q hq)
  have hMeas (q : V) : Measurable (fun x ↦ ℓ' x q) :=
    (hℓ _).add (moments.measurable_score.inner_const (𝕜 := ℝ))
  have hclamp (q : V) (hq : q∈Metric.closedBall θ ρ) : clampAt i (θ i) q∈D :=
    hball _ (clampAt_ball i θ hq) (clampAt_mem i _ q)
  have hLip (x : X) (q q' : V) (hq : q∈Metric.closedBall θ ρ) (hq' : q'∈Metric.closedBall θ ρ) :
      |ℓ' x q-ℓ' x q'-⟪score x,q-q'⟫|≤(2*B x)*‖q-q'‖ := by
    rw [clampedCriterion_residual]
    let u := clampAt i (θ i) q
    let v := clampAt i (θ i) q'
    have hh := hlip x u v (clampAt_ball i θ hq) (clampAt_ball i θ hq') (hclamp q hq) (hclamp q' hq')
    have hinner : |⟪score x,u-v⟫|≤B x*‖u-v‖ := (abs_real_inner_le_norm _ _).trans
      (mul_le_mul_of_nonneg_right (hS x) (norm_nonneg _))
    calc
      _ ≤ |ℓ x u-ℓ x v|+|⟪score x,u-v⟫| := abs_sub _ _
      _ ≤ B x*‖u-v‖+B x*‖u-v‖ := add_le_add hh hinner
      _ = (2*B x)*‖u-v‖ := by ring
      _ ≤ _ := mul_le_mul_of_nonneg_left (clampAt_norm i _ q q') (by positivity [hB x])
  have hCont (x : X) : ContinuousOn (ℓ' x) (Metric.closedBall θ ρ) := by
    have hL : LipschitzOnWith (Real.toNNReal (B x)) (ℓ x) (Metric.closedBall θ ρ ∩ D) := by
      rw [lipschitzOnWith_iff_dist_le_mul]
      intro q hq q' hq'
      simpa [Real.dist_eq,dist_eq_norm,Real.coe_toNNReal _ (hB x)] using hlip x q q' hq.1 hq'.1 hq.2 hq'.2
    exact (hL.continuousOn.comp (clampAt_lipschitz i _).continuous.continuousOn
      (fun q hq ↦ ⟨clampAt_ball i θ hq,hclamp q hq⟩)).add
      (continuous_const.inner (continuous_id.sub (clampAt_lipschitz i _).continuous)).continuousOn
  have hStrict : ∀ᵐ x ∂ν, ∀ ε>0, ∃ δ>0, ∀ q q',
      q∈Metric.closedBall θ δ → q'∈Metric.closedBall θ δ →
      |ℓ' x q-ℓ' x q'-⟪score x,q-q'⟫|≤ε*‖q-q'‖ := by
    filter_upwards [hC1] with x hx
    intro ε hε
    obtain ⟨δ,hδ,hδL⟩ := strict_lip_of_contDiffAt hx.1 hx.2 ε hε
    refine ⟨δ,hδ,fun q q' hq hq' ↦ ?_⟩
    rw [clampedCriterion_residual]
    exact (hδL _ _ (clampAt_ball i θ hq) (clampAt_ball i θ hq')).trans
      (mul_le_mul_of_nonneg_left (clampAt_norm i _ q q') hε.le)
  obtain ⟨Br,hm,hnon,hbound,hlim,hres⟩ := residual_envelope_of_strict_lip θ hρ ℓ' score
    hMeas moments.measurable_score hCont (fun x ↦ 2*B x) (fun x ↦ by positivity [hB x]) hLip hStrict
  obtain ⟨L,hL,hLlim,hfields⟩ := shell_fields_of_residual_envelope 6 (by decide) hρ ℓ' score hMeas
    moments.measurable_score hCont (fun x ↦ 2*B x) (hBLp.const_mul 2) Br hm hnon
    (fun r hr hrρ x ↦ (hbound r hr hrρ x).trans (le_abs_self _)) hlim hres
  let H : ShellFields 6 ν θ ℓ' score :=
    ⟨ρ,hρ,L,hL,hLlim,fun r hr hrr ↦ (hfields r hr hrr).1,
      fun r hr hrr ↦ (hfields r hr hrr).2.1,
      fun r hr hrr ↦ (hfields r hr hrr).2.2.1,
      fun r hr hrr ↦ (hfields r hr hrr).2.2.2,by decide⟩
  have hsecond (h : V) : (∫ x,⟪score x,h⟫^2 ∂ν)=⟪op I h,h⟫ := by
    rw [← moments.variance h,← covariance_self (moments.square_integrable h).aemeasurable,covariance_eq_sub (moments.square_integrable h) (moments.square_integrable h),moments.centered h]
    simp [Pi.mul_apply,pow_two]
  have hMean := normalized_mean_expansion_within {h : V | θ+h∈D} θ ℓ (fun x _ ↦ score x) (op I)
    hρ hℓ (hC1.mono fun _ hx ↦ hx.2) moments.measurable_score B E hB (hBLp.integrable (by norm_num)) hS
    (fun h hh hn x ↦ by
      have h := hlip x (θ+h) θ (by simpa [Metric.mem_closedBall,dist_eq_norm]) (Metric.mem_closedBall_self hρ.le) hh hθ
      simpa using h)
    hE (fun h hh hn x ↦ hEnv _ hh (by simpa) x)
    (fun h hh hn ↦ hNorm _ hh (by simpa)) moments.square_integrable moments.centered hsecond
  have hPeel := face_peeling_of_shell (J := op I) hθ ℓ' hEq H hd0 hd6 hMean sample
  have hclt := moments.inverse_information_clt sample
  have hU : TendstoInDistribution (normalizedScore sample score) atTop (fun z : V ↦ op I z)
      (fun _ ↦ P) (multivariateGaussian 0 I⁻¹) := by
    have hh := TendstoInDistribution.continuous_comp (op I).continuous hclt
    have he (z : V) : op I (op I⁻¹ z)=z := by
      rw [← mul_apply_eq_comp,← map_mul,Matrix.mul_nonsing_inv _ ((Matrix.isUnit_iff_isUnit_det _).mp moments.posDef.isUnit),map_one]
      rfl
    simpa [Function.comp_def,he] using hh
  exact ⟨hPeel,hU⟩

theorem nonsmooth_face_mle_limit
    (θ : V) (D : Set V) (i : Fin d) (hd : Convex ℝ D) (hθ : θ∈D)
    (hhalf : ∀ q∈D, θ i≤q i)
    (ℓ : X → V → ℝ) (score : X → V) (I : Matrix (Fin d) (Fin d) ℝ)
    (moments : ScoreMoments ν score I)
    {ρ : ℝ} (hρ : 0<ρ)
    (hball : ∀ q∈Metric.closedBall θ ρ, θ i≤q i → q∈D)
    (hℓ : ∀ q, Measurable (fun x ↦ ℓ x q))
    (hC1 : ∀ᵐ x ∂ν, ContDiffAt ℝ 1 (ℓ x) θ ∧ HasFDerivAt (ℓ x) (innerSL ℝ (score x)) θ)
    (B E : X → ℝ) (hB : ∀ x, 0≤B x) (hBLp : MemLp B 6 ν)
    (hE : Integrable E ν) (hS : ∀ x, ‖score x‖≤B x)
    (hlip : ∀ x q q', q∈Metric.closedBall θ ρ → q'∈Metric.closedBall θ ρ →
      q∈D → q'∈D → |ℓ x q-ℓ x q'|≤B x*‖q-q'‖)
    (hEnv : ∀ q∈D, ‖q-θ‖≤ρ → ∀ x,
      ((1+Real.exp (ℓ x q-ℓ x θ))/2)*(B x)^2+(B x)^2/2≤E x)
    (hNorm : ∀ q∈D, ‖q-θ‖≤ρ → (∫ x,Real.exp (ℓ x q-ℓ x θ) ∂ν)=1)
    (hd0 : 0<d) (hd6 : d<6)
    (sample : IIDSample P ν) (m : EstimatorSequence Ω V)
    (hcons : Consistent P m.estimate θ)
    (hmax : MaximizesInProbability sample ℓ D m)
    (hℓm : ∀ n, AEMeasurable (fun w ↦ sampleLogLikelihood sample ℓ n w (m.estimate n w) -
      sampleLogLikelihood sample ℓ n w θ) P) :
    let b := Face.argmax (C := Face.tangent D θ) isClosed_closure (Face.zero_mem_tangent D θ hθ)
      (faceInformation moments.posDef)
    TendstoInDistribution (rootNError m.estimate θ) atTop (fun z : V ↦ b (op I z)) (fun _ ↦ P)
      (multivariateGaussian 0 I⁻¹) := by
  obtain ⟨hPeel,hU⟩ := nonsmooth_face_expansion θ D i hθ hhalf ℓ score I moments hρ
    hball hℓ hC1 B E hB hBLp hE hS hlip hEnv hNorm hd0 hd6 sample
  exact (Face.peeling_mle_limit hd hθ (faceInformation moments.posDef) hU hPeel m hmax hcons hℓm).1
end Asymptotics.Chaining
end
