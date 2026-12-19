module

public import Asymptotics.Local.EmpiricalTaylor
public import Asymptotics.Local.Likelihood
public import Asymptotics.Face.Local
public import Asymptotics.Face.Exponential
public import Asymptotics.Face.Halfspace

set_option linter.style.header false

/-! # Ambient Hessian route for a constrained fit

A locally smooth log objective on an ambient open set provides expansions
on any feasible part of its neighborhood, including a boundary truth.
The generic Taylor and LLN steps are those of `Local/EmpiricalTaylor`.
-/

public section

open Set Filter Topology MeasureTheory Real ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace Matrix

namespace Asymptotics.FaceHessianCommon

open Asymptotics.Face

variable {Ω X V : Type*} [MeasurableSpace Ω] [MeasurableSpace X]
    [NormedAddCommGroup V] [InnerProductSpace ℝ V] [FiniteDimensional ℝ V]
    [MeasurableSpace V] [BorelSpace V]
    {P : Measure Ω} {ν : Measure X}
    {ℓ : X → V → ℝ} {g : X → V → V} {Hess : X → V → V →L[ℝ] V}
    {J : V →L[ℝ] V}

theorem local_joint_event [IsProbabilityMeasure P] {p : InteriorPoint V} (H : LocalLikelihood (ν:=ν) p ℓ g Hess) (hmean : (∫ x,Hess x p.truth ∂ν) = -J)
    (sample : IIDSample P ν) {ε : ℝ} (hε : 0 < ε) :
    ∃ r > 0, ∃ G : ℕ → Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ∀ w, ‖w-p.truth‖ ≤ r →
      |empiricalMean sample (fun y ↦ ℓ y w) n ω-
        empiricalMean sample (fun y ↦ ℓ y p.truth) n ω-
        ⟪empiricalMean sample (fun y ↦ g y p.truth) n ω,w-p.truth⟫_ℝ+
        ⟪J (w-p.truth),w-p.truth⟫_ℝ/2| ≤ ε*‖w-p.truth‖^2 := by
  obtain ⟨r,hr,hrH,G,hG,hb⟩ := EmpiricalTaylor.uniform_near sample H.radius_pos
    H.continuous_hessian H.measurable_hessian H.integrable_envelope H.bound hε
  refine ⟨r,hr,G,hG,?_⟩
  intro n ω hω w hnear
  have hsub : Metric.closedBall p.truth r ⊆ Metric.closedBall p.truth H.radius :=
    Metric.closedBall_subset_closedBall hrH
  have hmem : w ∈ Metric.closedBall p.truth r := by simpa [Metric.mem_closedBall,dist_eq_norm] using hnear
  have hB (q : V) (hq : q ∈ Metric.closedBall p.truth r) :
      ‖empiricalMean sample (fun x ↦ Hess x q) n ω - (-J)‖ ≤ ε := by
    rw [← hmean]
    exact (hb n ω hω).2 q (Metric.mem_closedBall.mp hq)
  have h := EmpiricalTaylor.mean_second_order sample hr.le hε.le hmem
    (fun x q hq ↦ H.deriv_log x q (hsub hq))
    (fun x q hq ↦ H.deriv_gradient x q (hsub hq)) n ω (-J) hB
  simpa only [neg_apply,inner_neg_left,neg_div,sub_neg_eq_add] using h

theorem normalizedScore_mean {p : V} (sample : IIDSample P ν)
    {n : ℕ} (hn : 0 < n) (ω : Ω) :
    normalizedScore sample (fun y ↦ g y p) n ω =
      Face.scale n • empiricalMean sample (fun y ↦ g y p) n ω := by
  unfold normalizedScore empiricalMean
  rw [Face.scale_eq hn,smul_smul]
  congr 1
  have hs : sqrt (n:ℝ) ≠ 0 := (sqrt_pos.mpr (by exact_mod_cast hn)).ne'
  have hs2 : sqrt (n:ℝ)^2 = n := sq_sqrt (by positivity)
  field_simp [hs]
  nlinarith

theorem contrast_bound {p : V} (sample : IIDSample P ν)
    {n : ℕ} (hn : 0 < n) (ω : Ω) {D : Set V}
    {ε r : ℝ} {h : V} (hh : h ∈ localDomain D p n)
    (hr : ‖h‖ ≤ Face.scale n*r)
    (hb : ∀ w, ‖w-p‖ ≤ r →
      |empiricalMean sample (fun y ↦ ℓ y w) n ω-
        empiricalMean sample (fun y ↦ ℓ y p) n ω-
        ⟪empiricalMean sample (fun y ↦ g y p) n ω,w-p⟫_ℝ+
        ⟪J (w-p),w-p⟫_ℝ/2| ≤ ε*‖w-p‖^2) :
    |contrast sample ℓ p n ω h-
      criterion (J) (normalizedScore sample (fun y ↦ g y p) n ω) h| ≤
      ε*‖h‖^2 := by
  let w := localMap p n h
  have hdiff : w-p = (Face.scale n)⁻¹ • h := by simp [w,add_sub_cancel_left]
  have hnorm : ‖w-p‖ = ‖h‖/Face.scale n := by
    rw [hdiff,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr (Face.scale_pos n).le)]
    ring
  have hnear : ‖w-p‖ ≤ r := by
    rw [hnorm]
    exact (div_le_iff₀ (Face.scale_pos n)).mpr (by simpa [mul_comm] using hr)
  have hE := hb w hnear
  let E := empiricalMean sample (fun y ↦ ℓ y w) n ω-
    empiricalMean sample (fun y ↦ ℓ y p) n ω-
    ⟪empiricalMean sample (fun y ↦ g y p) n ω,w-p⟫_ℝ+
    ⟪J (w-p),w-p⟫_ℝ/2
  have hsc : Face.scale n ^ 2 = n := by rw [Face.scale_eq hn,sq_sqrt (by positivity)]
  have hsc0 := (Face.scale_pos n).ne'
  have hnR : 0 < (n:ℝ) := by exact_mod_cast hn
  have heq : contrast sample ℓ p n ω h-
      criterion (J) (normalizedScore sample (fun y ↦ g y p) n ω) h =
      -(n:ℝ)*E := by
    unfold contrast criterion E
    rw [normalizedScore_mean sample hn ω,hdiff]
    change sampleLogLikelihood sample ℓ n ω p -
      sampleLogLikelihood sample ℓ n ω w-
      (⟪J h,h⟫_ℝ/2-
        ⟪Face.scale n • empiricalMean sample (fun y ↦ g y p) n ω,h⟫_ℝ) = _
    simp only [empiricalMean,sampleLogLikelihood,smul_eq_mul,map_smul,
      real_inner_smul_left,real_inner_smul_right]
    field_simp
    ring_nf
    have hsc3 : Face.scale n ^ 3 = (n:ℝ)*Face.scale n := by rw [pow_succ,hsc]
    rw [hsc3,hsc]
    ring
  rw [heq,abs_mul,abs_neg,abs_of_nonneg hnR.le]
  calc
    _ ≤ (n:ℝ)*(ε*‖w-p‖^2) := mul_le_mul_of_nonneg_left hE hnR.le
    _ = _ := by rw [hnorm,div_pow,hsc]; field_simp

theorem joint_expansions [IsProbabilityMeasure P] {p : InteriorPoint V} (H : LocalLikelihood (ν:=ν) p ℓ g Hess) (hmean : (∫ x,Hess x p.truth ∂ν) = -J) (I : Information J)
    (sample : IIDSample P ν) {D : Set V} :
    UniformExpansion P (localDomain D p.truth) (contrast sample ℓ p.truth)
      (J) (normalizedScore sample (fun y ↦ g y p.truth)) ∧
    RelativeExpansion P (localDomain D p.truth) (contrast sample ℓ p.truth)
      (J) (normalizedScore sample (fun y ↦ g y p.truth))
      I.curvature := by
  have hscale : Tendsto Face.scale atTop atTop := by
    refine (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    exact (Face.scale_eq hn).symm
  constructor
  · intro R ε hε
    let R' := max 1 |R|
    have hR' : 0 < R' := zero_lt_one.trans_le (le_max_left _ _)
    let e := ε/(2*R'^2)
    have he : 0 < e := by positivity
    obtain ⟨r,hr,G,hG,hbound⟩ := local_joint_event H hmean sample he
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
      (Eventually.of_forall fun _ ↦ zero_le)
    filter_upwards [eventually_gt_atTop (0:ℕ),hscale.eventually (eventually_gt_atTop (R'/r))]
      with n hn hnr
    apply measure_mono
    rintro ω ⟨h,hh,hR,hbad⟩ hw
    have hR'' : ‖h‖ ≤ R' := hR.trans ((le_abs_self _).trans (le_max_right _ _))
    have hs : ‖h‖ ≤ Face.scale n*r := hR''.trans (le_of_lt ((div_lt_iff₀ hr).mp hnr))
    have hb := contrast_bound sample hn ω hh hs (hbound n ω hw)
    have hsq := pow_le_pow_left₀ (norm_nonneg _) hR'' 2
    have hmul := mul_le_mul_of_nonneg_left hsq he.le
    have heq : e*R'^2 = ε/2 := by dsimp [e]; field_simp
    linarith [hbad.trans (hb.trans hmul),heq]
  · let κ := I.curvature
    have hk : 0 < κ := I.positive
    let e := κ/8
    have he : 0 < e := by positivity
    obtain ⟨r,hr,G,hG,hbound⟩ := local_joint_event H hmean sample he
    refine ⟨r,hr,?_⟩
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
      (Eventually.of_forall fun _ ↦ zero_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    apply measure_mono
    rintro ω ⟨h,hh,hpos,hsmall,hbad⟩ hw
    have hb := contrast_bound sample hn ω hh hsmall (hbound n ω hw)
    have hlt : e*‖h‖^2 < κ/4*‖h‖^2 :=
      mul_lt_mul_of_pos_right (by dsimp [e]; linarith) (sq_pos_of_pos hpos)
    exact (not_lt_of_ge (hbad.trans hb)) hlt


section Gaussian

variable {d : ℕ}
local notation "E" => EuclideanSpace ℝ (Fin d)
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

theorem score_clt [IsProbabilityMeasure P] {p : E} {g : X → E → E}
    {M : Matrix (Fin d) (Fin d) ℝ}
    (S : ScoreMoments ν (fun x ↦ g x p) M) (sample : IIDSample P ν) :
    TendstoInDistribution (normalizedScore sample (fun x ↦ g x p)) atTop
      (op M : E → E) (fun _ ↦ P) (multivariateGaussian 0 M⁻¹) := by
  have hmid (x : E) : op M (op M⁻¹ x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv M ((Matrix.isUnit_iff_isUnit_det _).mp S.posDef.isUnit),map_one]
    rfl
  have hc := (S.inverse_information_clt sample).continuous_comp (op M).continuous
  exact hc.congr (fun n ↦ ae_of_all P fun ω ↦ hmid _) (ae_of_all _ fun _ ↦ rfl)

theorem concave_limit [IsProbabilityMeasure P] {p : InteriorPoint E}
    {ℓ : X → E → ℝ} {g : X → E → E} {Hess : X → E → E →L[ℝ] E}
    (H : LocalLikelihood (ν:=ν) p ℓ g Hess)
    {M : Matrix (Fin d) (Fin d) ℝ}
    (S : ScoreMoments ν (fun x ↦ g x p.truth) M)
    (hmean : (∫ x,Hess x p.truth ∂ν) = -op M)
    (sample : IIDSample P ν) {D : Set E} (hd : Convex ℝ D) (hp : p.truth ∈ D)
    (hc : ∀ x, ConcaveOn ℝ D (ℓ x)) (m : EstimatorSequence Ω E)
    (hm : MaximizesInProbability sample ℓ D m)
    (hmeas : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω p.truth) P) :
    let I := matrixInformation S.posDef
    let b := argmax (C:=tangent D p.truth) isClosed_closure (zero_mem_tangent D p.truth hp) I
    Consistent P m.estimate p.truth ∧
     TendstoInDistribution (rootNError m.estimate p.truth) atTop
       (b ∘ (op M : E → E)) (fun _ ↦ P) (multivariateGaussian 0 M⁻¹) :=
by
  have h := Face.concave_mle_limit hd hp (matrixInformation S.posDef) (score_clt S sample)
    (joint_expansions H hmean (matrixInformation S.posDef) sample (D:=D)).1 hc m hm hmeas
  exact ⟨h.1,h.2.1⟩

noncomputable def chiBarLaw : Measure ℝ :=
  (1/2:ℝ≥0∞) • Measure.dirac 0 +
    (1/2:ℝ≥0∞) • (gaussianReal 0 1).map (fun x ↦ x^2)

instance : IsProbabilityMeasure chiBarLaw := by
  unfold chiBarLaw
  rw [← gaussian_positive_square]
  exact Measure.isProbabilityMeasure_map_iff (by fun_prop) |>.mpr inferInstance

/-- The chi-bar likelihood-ratio limit from the two uniform expansions,
for a half-space fit against its boundary face. -/
theorem profiled_lr_of_expansions [IsProbabilityMeasure P] {p : E}
    {ℓ : X → E → ℝ} {g : X → E → E}
    {M : Matrix (Fin d) (Fin d) ℝ}
    (S : ScoreMoments ν (fun x ↦ g x p) M)
    (sample : IIDSample P ν) {D F : Set E}
    (hd : Convex ℝ D) (hf : Convex ℝ F) (hp : p ∈ D) (hq : p ∈ F)
    {v : E} (hv : v ≠ 0)
    (hhalf : tangent D p = {h | 0 ≤ ⟪v,h⟫_ℝ})
    (hnull : tangent F p = {h | ⟪v,h⟫_ℝ = 0})
    (heD : UniformExpansion P (localDomain D p) (contrast sample ℓ p) (op M)
      (normalizedScore sample (fun x ↦ g x p)))
    (heF : UniformExpansion P (localDomain F p) (contrast sample ℓ p) (op M)
      (normalizedScore sample (fun x ↦ g x p)))
    (m f : EstimatorSequence Ω E)
    (hm : MaximizesInProbability sample ℓ D m) (hfm : MaximizesInProbability sample ℓ F f)
    (htD : BoundedInProbability P (rootNError m.estimate p))
    (htF : BoundedInProbability P (rootNError f.estimate p))
    (hmeas : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω (f.estimate n ω)) P) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  let I := matrixInformation S.posDef
  have hl := Face.likelihood_ratio_limit hd hf hp hq I
    (score_clt S sample) heD heF m f hm hfm htD htF hmeas
  let w := op M⁻¹ v
  have hmid (x : E) : op M (op M⁻¹ x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv M ((Matrix.isUnit_iff_isUnit_det _).mp S.posDef.isUnit),
      map_one]
    rfl
  have hpos : 0 < ⟪v,w⟫_ℝ := by
    change 0 < ⟪v,op M⁻¹ v⟫_ℝ
    rw [inner_toEuclideanCLM]
    simpa using (Matrix.posDef_inv_iff.mpr S.posDef).dotProduct_mulVec_pos
      (show WithLp.ofLp v ≠ 0 from fun h ↦ hv (WithLp.ofLp_injective 2 h))
  have hN := gaussian_standardized_coordinate (Matrix.posDef_inv_iff.mpr S.posDef).posSemidef hpos
  have hLaw := halfspace_argmax_lr_law isClosed_closure isClosed_closure
    (tangent_convex _ _ hd hp) (tangent_convex _ _ hf hq)
    (zero_mem_tangent _ _ hp) (zero_mem_tangent _ _ hq)
    I hhalf hnull (fun z : E ↦ (rfl : op M z = op M z)) (hmid v) hpos hN
  refine ⟨hl.forall_aemeasurable,aemeasurable_id,?_⟩
  have he : (multivariateGaussian (0:E) M⁻¹).map
      (fun z ↦ 2 * (criterion (op M) (op M z)
        (argmax (C:=tangent F p) isClosed_closure (zero_mem_tangent _ _ hq) I (op M z)) -
        criterion (op M) (op M z)
        (argmax (C:=tangent D p) isClosed_closure (zero_mem_tangent _ _ hp) I (op M z)))) = chiBarLaw :=
    hLaw.map_eq
  simpa only [Measure.map_id,he] using hl.tendsto

theorem profiled_lr [IsProbabilityMeasure P] {p : InteriorPoint E}
    {ℓ : X → E → ℝ} {g : X → E → E} {Hess : X → E → E →L[ℝ] E}
    (H : LocalLikelihood (ν:=ν) p ℓ g Hess)
    {M : Matrix (Fin d) (Fin d) ℝ}
    (S : ScoreMoments ν (fun x ↦ g x p.truth) M)
    (hmean : (∫ x,Hess x p.truth ∂ν) = -op M)
    (sample : IIDSample P ν) {D F : Set E}
    (hd : Convex ℝ D) (hf : Convex ℝ F) (hp : p.truth ∈ D) (hq : p.truth ∈ F)
    {v : E} (hv : v ≠ 0)
    (hhalf : tangent D p.truth = {h | 0 ≤ ⟪v,h⟫_ℝ})
    (hnull : tangent F p.truth = {h | ⟪v,h⟫_ℝ = 0})
    (m f : EstimatorSequence Ω E)
    (hm : MaximizesInProbability sample ℓ D m) (hfm : MaximizesInProbability sample ℓ F f)
    (htD : BoundedInProbability P (rootNError m.estimate p.truth))
    (htF : BoundedInProbability P (rootNError f.estimate p.truth))
    (hmeas : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω (f.estimate n ω)) P) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  let I := matrixInformation S.posDef
  exact profiled_lr_of_expansions S sample hd hf hp hq hv hhalf hnull
    (joint_expansions H hmean I sample (D:=D)).1 (joint_expansions H hmean I sample (D:=F)).1
    m f hm hfm htD htF hmeas

@[expose] def coordinateDomain (i : Fin d) : Set E := {q | 0 ≤ q i}
@[expose] def coordinateNull (i : Fin d) : Set E := {q | q i = 0}

theorem coordinateDomain_convex (i : Fin d) : Convex ℝ (coordinateDomain i) :=
  (convex_Ici (0:ℝ)).linear_preimage ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin d ↦ ℝ) i).toLinearMap)

theorem coordinateNull_convex (i : Fin d) : Convex ℝ (coordinateNull i) :=
  (convex_singleton (0:ℝ)).linear_preimage ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin d ↦ ℝ) i).toLinearMap)

theorem coordinateDomain_tangent (i : Fin d) {p : E} (hp : p i = 0) :
    tangent (coordinateDomain i) p = {h | 0 ≤ ⟪EuclideanSpace.basisFun (Fin d) ℝ i,h⟫_ℝ} := by
  have he (n : ℕ) : localDomain (coordinateDomain i) p n = coordinateDomain i := by
    ext h
    change 0 ≤ p i+(Face.scale n)⁻¹*h i ↔ 0 ≤ h i
    rw [hp,zero_add,mul_nonneg_iff_of_pos_left (inv_pos.mpr (scale_pos n))]
  unfold tangent
  simp_rw [he]
  have hc : IsClosed (coordinateDomain i) := isClosed_le continuous_const (PiLp.continuous_apply 2 _ i)
  rw [iUnion_const,hc.closure_eq]
  ext h
  change 0 ≤ h i ↔ 0 ≤ ⟪EuclideanSpace.basisFun (Fin d) ℝ i,h⟫_ℝ
  rw [EuclideanSpace.basisFun_inner]

theorem coordinateNull_tangent (i : Fin d) {p : E} (hp : p i = 0) :
    tangent (coordinateNull i) p = {h | ⟪EuclideanSpace.basisFun (Fin d) ℝ i,h⟫_ℝ=0} := by
  have he (n : ℕ) : localDomain (coordinateNull i) p n = coordinateNull i := by
    ext h
    change p i+(Face.scale n)⁻¹*h i=0 ↔ h i=0
    rw [hp,zero_add,mul_eq_zero]
    simp [(inv_ne_zero (scale_pos n).ne')]
  unfold tangent
  simp_rw [he]
  have hc : IsClosed (coordinateNull i) := isClosed_eq (PiLp.continuous_apply 2 _ i) continuous_const
  rw [iUnion_const,hc.closure_eq]
  ext h
  change h i=0 ↔ ⟪EuclideanSpace.basisFun (Fin d) ℝ i,h⟫_ℝ=0
  rw [EuclideanSpace.basisFun_inner]

theorem coordinate_limit [IsProbabilityMeasure P] {p : InteriorPoint E}
    {ℓ : X → E → ℝ} {g : X → E → E} {Hess : X → E → E →L[ℝ] E}
    (H : LocalLikelihood (ν:=ν) p ℓ g Hess)
    {M : Matrix (Fin d) (Fin d) ℝ}
    (S : ScoreMoments ν (fun x ↦ g x p.truth) M)
    (hmean : (∫ x,Hess x p.truth ∂ν) = -op M)
    (sample : IIDSample P ν) (i : Fin d) (hp : p.truth i = 0)
    (hc : ∀ x, ConcaveOn ℝ (coordinateDomain i) (ℓ x))
    (hjoint : Measurable (fun z : X × E ↦ ℓ z.1 z.2))
    (m : EstimatorSequence Ω E)
    (hm : MaximizesInProbability sample ℓ (coordinateDomain i) m) :
    let I := matrixInformation S.posDef
    let b := argmax (C:=tangent (coordinateDomain i) p.truth) isClosed_closure
      (zero_mem_tangent _ _ (show p.truth ∈ coordinateDomain i by change 0 ≤ p.truth i; rw [hp])) I
    Consistent P m.estimate p.truth ∧
      TendstoInDistribution (rootNError m.estimate p.truth) atTop
        (b ∘ (op M : E → E)) (fun _ ↦ P) (multivariateGaussian 0 M⁻¹) := by
  have hme (m : EstimatorSequence Ω E) (n : ℕ) :
      AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω)) P := by
    unfold sampleLogLikelihood
    exact Finset.aemeasurable_fun_sum _ (fun i _ ↦ hjoint.comp_aemeasurable
      ((sample.law i).aemeasurable.prodMk (m.measurable_estimate n).aemeasurable))
  have hme0 (n : ℕ) :
      AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω p.truth) P := by
    unfold sampleLogLikelihood
    exact Finset.aemeasurable_fun_sum _ (fun i _ ↦ hjoint.comp_aemeasurable
      ((sample.law i).aemeasurable.prodMk aemeasurable_const))
  exact concave_limit H S hmean sample (coordinateDomain_convex i)
    (by change 0 ≤ p.truth i; rw [hp]) hc m hm (fun n ↦ (hme m n).sub (hme0 n))

theorem coordinate_lr [IsProbabilityMeasure P] {p : InteriorPoint E}
    {ℓ : X → E → ℝ} {g : X → E → E} {Hess : X → E → E →L[ℝ] E}
    (H : LocalLikelihood (ν:=ν) p ℓ g Hess)
    {M : Matrix (Fin d) (Fin d) ℝ}
    (S : ScoreMoments ν (fun x ↦ g x p.truth) M)
    (hmean : (∫ x,Hess x p.truth ∂ν) = -op M)
    (sample : IIDSample P ν) (i : Fin d) (hp : p.truth i = 0)
    (hc : ∀ x, ConcaveOn ℝ (coordinateDomain i) (ℓ x))
    (hjoint : Measurable (fun z : X × E ↦ ℓ z.1 z.2))
    (m f : EstimatorSequence Ω E)
    (hm : MaximizesInProbability sample ℓ (coordinateDomain i) m)
    (hf : MaximizesInProbability sample ℓ (coordinateNull i) f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  have hpD : p.truth ∈ coordinateDomain i := by change 0 ≤ p.truth i; rw [hp]
  have hpF : p.truth ∈ coordinateNull i := hp
  have hsub : coordinateNull i ⊆ coordinateDomain i := fun q hq ↦ le_of_eq hq.symm
  have hcv : ∀ x, ConcaveOn ℝ (coordinateNull i) (ℓ x) :=
    fun x ↦ (hc x).subset hsub (coordinateNull_convex i)
  have hme (m : EstimatorSequence Ω E) (n : ℕ) :
      AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω)) P := by
    unfold sampleLogLikelihood
    exact Finset.aemeasurable_fun_sum _ (fun i _ ↦ hjoint.comp_aemeasurable
      ((sample.law i).aemeasurable.prodMk (m.measurable_estimate n).aemeasurable))
  have hme0 (n : ℕ) :
      AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω p.truth) P := by
    unfold sampleLogLikelihood
    exact Finset.aemeasurable_fun_sum _ (fun i _ ↦ hjoint.comp_aemeasurable
      ((sample.law i).aemeasurable.prodMk aemeasurable_const))
  have hD := concave_limit H S hmean sample (coordinateDomain_convex i) hpD hc m hm
    (fun n ↦ (hme m n).sub (hme0 n))
  have hF := concave_limit H S hmean sample (coordinateNull_convex i) hpF hcv f hf
    (fun n ↦ (hme f n).sub (hme0 n))
  have hv : EuclideanSpace.basisFun (Fin d) ℝ i ≠ 0 := by
    intro h
    have hh := congrArg (fun q : E ↦ q i) h
    simp [EuclideanSpace.basisFun_apply] at hh
  exact profiled_lr H S hmean sample (coordinateDomain_convex i) (coordinateNull_convex i)
    hpD hpF hv (coordinateDomain_tangent i hp) (coordinateNull_tangent i hp)
    m f hm hf (boundedInProbability_of_limit hD.2) (boundedInProbability_of_limit hF.2)
    (fun n ↦ (hme m n).sub (hme f n))

/-- The capped coordinate slab `0 ≤ q i ≤ c` and its top face `q i = c`. -/
@[expose] def capDomain (i : Fin d) (c : ℝ) : Set E := {q | 0 ≤ q i ∧ q i ≤ c}
@[expose] def capFace (i : Fin d) (c : ℝ) : Set E := {q | q i = c}

theorem capDomain_convex (i : Fin d) (c : ℝ) : Convex ℝ (capDomain i c) :=
  ((convex_Ici (0:ℝ)).linear_preimage ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin d ↦ ℝ) i).toLinearMap)).inter
    ((convex_Iic c).linear_preimage ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin d ↦ ℝ) i).toLinearMap))

theorem capFace_convex (i : Fin d) (c : ℝ) : Convex ℝ (capFace i c) :=
  (convex_singleton c).linear_preimage ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin d ↦ ℝ) i).toLinearMap)

/-- Local parameters stay above the lower bound when the truth is on the top face. -/
theorem cap_local_lower (i : Fin d) {c : ℝ} (hc : 0 < c) {p : E} (hp : p i = c) (h : E) :
    ∀ᶠ n in atTop, 0 ≤ Face.localMap p n h i := by
  have hs : Tendsto (fun n : ℕ ↦ (Face.scale n)⁻¹) atTop (𝓝 0) := by
    refine (tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp
      tendsto_natCast_atTop_atTop)).congr' ?_
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    rw [Face.scale_eq hn]; rfl
  have hl : Tendsto (fun n : ℕ ↦ p i+(Face.scale n)⁻¹*h i) atTop (𝓝 (p i)) := by
    simpa using tendsto_const_nhds.add (hs.mul_const (h i))
  exact (hl.eventually (Ioi_mem_nhds (hp ▸ hc))).mono fun _ hn ↦ hn.le

theorem capDomain_tangent (i : Fin d) {c : ℝ} (hc : 0 < c) {p : E} (hp : p i = c) :
    tangent (capDomain i c) p = {h | 0 ≤ ⟪-EuclideanSpace.basisFun (Fin d) ℝ i,h⟫_ℝ} := by
  have he : {h : E | 0≤⟪-EuclideanSpace.basisFun (Fin d) ℝ i,h⟫_ℝ} = {h : E | h i≤0} := by
    ext h
    rw [mem_ofPred_eq,mem_ofPred_eq,inner_neg_left,EuclideanSpace.basisFun_inner,neg_nonneg]
  rw [he]
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_le (PiLp.continuous_apply 2 _ i) continuous_const)
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hshape : p i+(Face.scale n)⁻¹*h i ≤ c := (show Face.localMap p n h ∈ capDomain i c from hn).2
    rw [hp] at hshape
    exact nonpos_of_mul_nonpos_right (by linarith) (inv_pos.mpr (scale_pos n))
  · intro h hh
    obtain ⟨n,hn⟩ := (cap_local_lower i hc hp h).exists
    refine subset_closure (mem_iUnion.mpr ⟨n,show Face.localMap p n h ∈ capDomain i c from ⟨hn,?_⟩⟩)
    change p i+(Face.scale n)⁻¹*h i ≤ c
    rw [hp]
    linarith [mul_nonpos_of_nonneg_of_nonpos (inv_nonneg.mpr (scale_pos n).le) hh]

theorem capFace_tangent (i : Fin d) {c : ℝ} {p : E} (hp : p i = c) :
    tangent (capFace i c) p = {h | ⟪-EuclideanSpace.basisFun (Fin d) ℝ i,h⟫_ℝ=0} := by
  have he : {h : E | ⟪-EuclideanSpace.basisFun (Fin d) ℝ i,h⟫_ℝ=0} = {h : E | h i=0} := by
    ext h
    rw [mem_ofPred_eq,mem_ofPred_eq,inner_neg_left,EuclideanSpace.basisFun_inner,neg_eq_zero]
  rw [he]
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_eq (PiLp.continuous_apply 2 _ i) continuous_const)
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hq : p i+(Face.scale n)⁻¹*h i = c := (show Face.localMap p n h ∈ capFace i c from hn)
    rw [hp] at hq
    have hh : (Face.scale n)⁻¹*h i=0 := by linarith
    exact (mul_eq_zero.mp hh).resolve_left (inv_ne_zero (scale_pos n).ne')
  · intro h hh
    refine subset_closure (mem_iUnion.mpr ⟨1,show Face.localMap p 1 h ∈ capFace i c from ?_⟩)
    change p i+(Face.scale 1)⁻¹*h i=c
    rw [hp,show h i=0 from hh,mul_zero,add_zero]

/-- The profile likelihood ratio for the top face of a capped coordinate is
chi-bar-square, given tight local errors of the two fits. -/
theorem cap_lr [IsProbabilityMeasure P] {p : InteriorPoint E}
    {ℓ : X → E → ℝ} {g : X → E → E} {Hess : X → E → E →L[ℝ] E}
    (H : LocalLikelihood (ν:=ν) p ℓ g Hess)
    {M : Matrix (Fin d) (Fin d) ℝ}
    (S : ScoreMoments ν (fun x ↦ g x p.truth) M)
    (hmean : (∫ x,Hess x p.truth ∂ν) = -op M)
    (sample : IIDSample P ν) (i : Fin d) {c : ℝ} (hc : 0 < c) (hp : p.truth i = c)
    (m f : EstimatorSequence Ω E)
    (hm : MaximizesInProbability sample ℓ (capDomain i c) m)
    (hf : MaximizesInProbability sample ℓ (capFace i c) f)
    (htD : BoundedInProbability P (rootNError m.estimate p.truth))
    (htF : BoundedInProbability P (rootNError f.estimate p.truth))
    (hmeas : ∀ n, AEMeasurable (fun ω ↦ sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
      sampleLogLikelihood sample ℓ n ω (f.estimate n ω)) P) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood sample ℓ n ω (m.estimate n ω) -
        sampleLogLikelihood sample ℓ n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  have hv : -EuclideanSpace.basisFun (Fin d) ℝ i ≠ 0 := by
    intro h
    have hh := congrArg (fun q : E ↦ q i) h
    simp [EuclideanSpace.basisFun_apply] at hh
  exact profiled_lr H S hmean sample (capDomain_convex i c) (capFace_convex i c)
    ⟨hp ▸ hc.le, hp.le⟩ hp hv (capDomain_tangent i hc hp) (capFace_tangent i hp)
    m f hm hf htD htF hmeas

end Gaussian

end Asymptotics.FaceHessianCommon
end
