module

public import Asymptotics.Families.GenGammaLimit
public import Asymptotics.Families.InvTrGamma
public import Asymptotics.Families.GammaFaceGrowth
public import Asymptotics.Face.Exponential
public import Asymptotics.Face.Local
public import Asymptotics.Inference.Wilks

set_option linter.style.header false

/-! # One-sided Prentice generalized gamma at the lognormal seam -/

@[expose] public section

open Set Filter Topology MeasureTheory Real ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace Matrix

namespace Asymptotics.PrenticeNormalFace

noncomputable section

open Asymptotics.Face Asymptotics.GenGamma

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

def positiveInformation {p : Parameter} (hp : p ∈ domain) :
    Face.Information (op (information p)) :=
  matrixInformation (information_posDef hp)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem local_joint_event [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) {ε : ℝ} (hε : 0 < ε) :
    ∃ r > 0, ∃ G : ℕ → Set Ω,
      Tendsto (fun n ↦ P (G n)ᶜ) atTop (𝓝 0) ∧
      ∀ n ω, ω ∈ G n → ∀ w ∈ domain, ‖w-p‖ ≤ r →
      |empiricalMean sample (fun y ↦ logDensity y w) n ω-
        empiricalMean sample (fun y ↦ logDensity y p) n ω-
        ⟪empiricalMean sample (fun y ↦ score y p) n ω,w-p⟫_ℝ+
        ⟪op (information p) (w-p),w-p⟫_ℝ/2| ≤ ε*‖w-p‖^2 := by
  obtain ⟨H⟩ := localLikelihood_exists hp
  obtain ⟨r,hr,hrH,G,hG,hb⟩ := GammaFace.uniform_near sample H.radius_pos
    H.continuous_hessian H.measurable_hessian H.integrable_envelope H.bound hε
  refine ⟨r,hr,G,hG,?_⟩
  intro n ω hω w hw hnear
  have hsub : Metric.closedBall p r ⊆ Metric.closedBall p H.radius :=
    Metric.closedBall_subset_closedBall hrH
  have hmem : w ∈ Metric.closedBall p r := by simpa [Metric.mem_closedBall,dist_eq_norm] using hnear
  have hB (q : Parameter) (hq : q ∈ Metric.closedBall p r) :
      ‖empiricalMean sample (fun x ↦ hessian x q) n ω - (-op (information p))‖ ≤ ε := by
    rw [← mean_hessian hp]
    exact (hb n ω hω).2 q (Metric.mem_closedBall.mp hq)
  have h := GammaFace.mean_second_order sample hr.le hε.le hmem
    (fun x q hq ↦ H.deriv_log x q (hsub hq))
    (fun x q hq ↦ H.deriv_gradient x q (hsub hq)) n ω (-op (information p)) hB
  simpa only [neg_apply,inner_neg_left,neg_div,sub_neg_eq_add] using h

theorem normalizedScore_mean {p : Parameter} (sample : IIDSample P (law p))
    {n : ℕ} (hn : 0 < n) (ω : Ω) :
    normalizedScore sample (fun y ↦ score y p) n ω =
      Face.scale n • empiricalMean sample (fun y ↦ score y p) n ω := by
  unfold normalizedScore empiricalMean
  rw [Face.scale_eq hn,smul_smul]
  congr 1
  have hs : sqrt (n:ℝ) ≠ 0 := (sqrt_pos.mpr (by exact_mod_cast hn)).ne'
  have hs2 : sqrt (n:ℝ)^2 = n := sq_sqrt (by positivity)
  field_simp [hs]
  nlinarith

theorem contrast_bound {p : Parameter} (sample : IIDSample P (law p))
    {n : ℕ} (hn : 0 < n) (ω : Ω) {D : Set Parameter} (hD : D ⊆ domain)
    {ε r : ℝ} {h : Parameter} (hh : h ∈ localDomain D p n)
    (hr : ‖h‖ ≤ Face.scale n*r)
    (hb : ∀ w ∈ domain, ‖w-p‖ ≤ r →
      |empiricalMean sample (fun y ↦ logDensity y w) n ω-
        empiricalMean sample (fun y ↦ logDensity y p) n ω-
        ⟪empiricalMean sample (fun y ↦ score y p) n ω,w-p⟫_ℝ+
        ⟪op (information p) (w-p),w-p⟫_ℝ/2| ≤ ε*‖w-p‖^2) :
    |contrast sample logDensity p n ω h-
      criterion (op (information p)) (normalizedScore sample (fun y ↦ score y p) n ω) h| ≤
      ε*‖h‖^2 := by
  let w := localMap p n h
  have hw : w ∈ domain := hD hh
  have hdiff : w-p = (Face.scale n)⁻¹ • h := by simp [w,add_sub_cancel_left]
  have hnorm : ‖w-p‖ = ‖h‖/Face.scale n := by
    rw [hdiff,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr (Face.scale_pos n).le)]
    ring
  have hnear : ‖w-p‖ ≤ r := by
    rw [hnorm]
    exact (div_le_iff₀ (Face.scale_pos n)).mpr (by simpa [mul_comm] using hr)
  have hE := hb w hw hnear
  let E := empiricalMean sample (fun y ↦ logDensity y w) n ω-
    empiricalMean sample (fun y ↦ logDensity y p) n ω-
    ⟪empiricalMean sample (fun y ↦ score y p) n ω,w-p⟫_ℝ+
    ⟪op (information p) (w-p),w-p⟫_ℝ/2
  have hsc : Face.scale n ^ 2 = n := by rw [Face.scale_eq hn,sq_sqrt (by positivity)]
  have hsc0 := (Face.scale_pos n).ne'
  have hnR : 0 < (n:ℝ) := by exact_mod_cast hn
  have heq : contrast sample logDensity p n ω h-
      criterion (op (information p)) (normalizedScore sample (fun y ↦ score y p) n ω) h =
      -(n:ℝ)*E := by
    unfold contrast criterion E
    rw [normalizedScore_mean sample hn ω,hdiff]
    change sampleLogLikelihood sample logDensity n ω p -
      sampleLogLikelihood sample logDensity n ω w-
      (⟪op (information p) h,h⟫_ℝ/2-
        ⟪Face.scale n • empiricalMean sample (fun y ↦ score y p) n ω,h⟫_ℝ) = _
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

theorem joint_expansions [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) {D : Set Parameter} (hD : D ⊆ domain) :
    UniformExpansion P (localDomain D p) (contrast sample logDensity p)
      (op (information p)) (normalizedScore sample (fun y ↦ score y p)) ∧
    RelativeExpansion P (localDomain D p) (contrast sample logDensity p)
      (op (information p)) (normalizedScore sample (fun y ↦ score y p))
      (positiveInformation hp).curvature := by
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
    obtain ⟨r,hr,G,hG,hbound⟩ := local_joint_event hp sample he
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
      (Eventually.of_forall fun _ ↦ zero_le)
    filter_upwards [eventually_gt_atTop (0:ℕ),hscale.eventually (eventually_gt_atTop (R'/r))]
      with n hn hnr
    apply measure_mono
    rintro ω ⟨h,hh,hR,hbad⟩ hw
    have hR'' : ‖h‖ ≤ R' := hR.trans ((le_abs_self _).trans (le_max_right _ _))
    have hs : ‖h‖ ≤ Face.scale n*r := hR''.trans (le_of_lt ((div_lt_iff₀ hr).mp hnr))
    have hb := contrast_bound sample hn ω hD hh hs (hbound n ω hw)
    have hsq := pow_le_pow_left₀ (norm_nonneg _) hR'' 2
    have hmul := mul_le_mul_of_nonneg_left hsq he.le
    have heq : e*R'^2 = ε/2 := by dsimp [e]; field_simp
    linarith [hbad.trans (hb.trans hmul),heq]
  · let κ := (positiveInformation hp).curvature
    have hk : 0 < κ := (positiveInformation hp).positive
    let e := κ/8
    have he : 0 < e := by positivity
    obtain ⟨r,hr,G,hG,hbound⟩ := local_joint_event hp sample he
    refine ⟨r,hr,?_⟩
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hG
      (Eventually.of_forall fun _ ↦ zero_le)
    filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
    apply measure_mono
    rintro ω ⟨h,hh,hpos,hsmall,hbad⟩ hw
    have hb := contrast_bound sample hn ω hD hh hsmall (hbound n ω hw)
    have hlt : e*‖h‖^2 < κ/4*‖h‖^2 :=
      mul_lt_mul_of_pos_right (by dsimp [e]; linarith) (sq_pos_of_pos hpos)
    exact (not_lt_of_ge (hbad.trans hb)) hlt

theorem score_clt [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (sample : IIDSample P (law p)) :
    TendstoInDistribution (normalizedScore sample (fun y ↦ score y p)) atTop
      (op (information p) : Parameter → Parameter) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) := by
  let J := information p
  have hmid (x : Parameter) : op J (op J⁻¹ x) = x := by
    rw [← mul_apply_eq_comp,← map_mul,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp (information_posDef hp).isUnit),
      map_one]
    rfl
  have hc := ((scoreMoments hp).inverse_information_clt sample).continuous_comp (op J).continuous
  exact hc.congr (fun n ↦ ae_of_all P fun ω ↦ hmid _) (ae_of_all _ fun _ ↦ rfl)


theorem consistent_restricted [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    {D : Set Parameter} (hD : D ⊆ domain) (ht : p ∈ D)
    (s : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability s logDensity D m) :
    Consistent P m.estimate p := by
  apply consistent_of_positive_excludes m (domain:=D) (K:=D) (truth:=p) (C:=meanGap s logDensity p) (slack:=fun _ _ ↦ 0)
  · refine ⟨1,one_pos,fun _ ↦ univ,by simp,?_⟩
    intro n w hw q hq
    exact False.elim (hq.2 hq.1)
  · intro ε hε
    obtain ⟨δ,hδ,hE⟩ := excludes_away hp s ε hε
    exact ⟨δ,hδ,hE.mono (fun q hq ↦ ⟨hD hq.1,hq.2⟩) le_rfl⟩
  · rw [tendstoInMeasure_iff_norm]
    intro ε hε
    simp [hε.not_ge]
  · refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro w hw hf
    apply hw
    exact ⟨hf.1,sub_nonpos.mpr (mul_le_mul_of_nonneg_left (hf.2 ht) (by positivity))⟩

theorem measurable_logDensity_joint : Measurable (fun w : ℝ × Parameter ↦ logDensity w.1 w.2) := by
  have hgamma : Measurable Real.Gamma := by
    apply measurable_of_countable_not_continuousAt
    refine (Set.countable_range (fun n : ℕ ↦ -(n:ℝ))).mono ?_
    intro x hx
    by_contra hn
    apply hx
    exact (Real.differentiableAt_Gamma (fun n he ↦ hn ⟨n,he.symm⟩)).continuousAt
  have hcoord (i : Fin 3) : Measurable (fun w : ℝ × Parameter ↦ w.2 i) :=
    ((PiLp.continuous_apply 2 (fun _ : Fin 3 ↦ ℝ) i).comp continuous_snd).measurable
  unfold logDensity UnivariateML.GenGammaTwoPoint.logDensity
  apply Measurable.ite (measurableSet_eq_fun (hcoord 2) measurable_const) <;> fun_prop

theorem mle_limit_restricted [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    {D : Set Parameter} (hD : D ⊆ domain) (hd : Convex ℝ D) (ht : p ∈ D)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity D m) :
    let b := Face.argmax (C := Face.tangent D p) isClosed_closure
      (Face.zero_mem_tangent D p ht) (positiveInformation hp)
    Consistent P m.estimate p ∧
    TendstoInDistribution (rootNError m.estimate p) atTop
      (b ∘ (op (information p) : Parameter → Parameter)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) ∧
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood sample logDensity n ω (m.estimate n ω)-
        sampleLogLikelihood sample logDensity n ω p))
      atTop (fun z ↦ -2*Face.criterion (op (information p)) (op (information p) z)
        (b (op (information p) z))) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) := by
  have hc := consistent_restricted hp hD ht sample m hm
  have h := joint_expansions hp sample hD
  have hℓm (n : ℕ) : AEMeasurable (fun ω ↦ sampleLogLikelihood sample logDensity n ω (m.estimate n ω) -
      sampleLogLikelihood sample logDensity n ω p) P := by
    unfold sampleLogLikelihood
    have h1 : AEMeasurable (fun ω ↦ ∑ i ∈ Finset.range n, logDensity (sample.obs i ω) (m.estimate n ω)) P :=
      Finset.aemeasurable_fun_sum _ fun i _ ↦ measurable_logDensity_joint.comp_aemeasurable
        ((sample.law i).aemeasurable.prodMk (m.measurable_estimate n).aemeasurable)
    have h2 : AEMeasurable (fun ω ↦ ∑ i ∈ Finset.range n, logDensity (sample.obs i ω) p) P :=
      Finset.aemeasurable_fun_sum _ fun i _ ↦ (GenGamma.measurable_logDensity p).comp_aemeasurable (sample.law i).aemeasurable
    exact h1.sub h2
  exact ⟨hc,Face.local_mle_limit hd ht (positiveInformation hp)
    (score_clt hp sample) h.1 h.2 m hm hc hℓm⟩

/-- Positive signed shape is the transformed-gamma chart; negative signed
shape is its reciprocal version on log data. -/
def side (s : ℝ) : Set Parameter := domain ∩ {q | 0 ≤ s * q 2}

theorem side_convex (s : ℝ) : Convex ℝ (side s) := by
  let pr (i : Fin 3) := (PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 3 ↦ ℝ) i).toLinearMap
  exact ((convex_Ioi (0:ℝ)).linear_preimage (pr 1)).inter
    ((convex_Ici (0:ℝ)).linear_preimage (s • pr 2))

theorem normal_mem_side {p : Parameter} (hp : p ∈ domain) (hz : p 2 = 0) (s : ℝ) :
    p ∈ side s := ⟨hp,by simp [hz]⟩

theorem side_tangent {p : Parameter} (hp : p ∈ domain) (hz : p 2 = 0) (s : ℝ) :
    Face.tangent (side s) p = {h : Parameter | 0 ≤ s*h 2} := by
  have hcont : Continuous (fun h : Parameter ↦ s*h 2) :=
    continuous_const.mul (PiLp.continuous_apply 2 _ 2)
  apply Subset.antisymm
  · apply closure_minimal _ (isClosed_le continuous_const hcont)
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hn' : Face.localMap p n h ∈ side s := hn
    have he : 0 ≤ s*(Face.localMap p n h) 2 := hn'.2
    change 0 ≤ s*(p 2+(Face.scale n)⁻¹*h 2) at he
    rw [hz,zero_add,show s*((Face.scale n)⁻¹*h 2) =
      (Face.scale n)⁻¹*(s*h 2) by ring] at he
    exact nonneg_of_mul_nonneg_right he (inv_pos.mpr (Face.scale_pos n))
  · intro h hh
    have hs : Tendsto (fun n : ℕ ↦ (Face.scale n)⁻¹) atTop (𝓝 0) := by
      refine (tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)).congr' ?_
      filter_upwards [eventually_gt_atTop (0:ℕ)] with n hn
      rw [Face.scale_eq hn]
      rfl
    have hl : Tendsto (fun n : ℕ ↦ p 1+(Face.scale n)⁻¹*h 1) atTop (𝓝 (p 1)) := by
      simpa using tendsto_const_nhds.add (hs.mul_const (h 1))
    obtain ⟨n,hn⟩ := (hl.eventually (Ioi_mem_nhds (show 0 < p 1 from hp))).exists
    apply subset_closure
    apply mem_iUnion.mpr
    refine ⟨n,?_⟩
    change Face.localMap p n h ∈ side s
    refine ⟨hn,?_⟩
    change 0 ≤ s*(p 2+(Face.scale n)⁻¹*h 2)
    rw [hz,zero_add,show s*((Face.scale n)⁻¹*h 2) =
      (Face.scale n)⁻¹*(s*h 2) by ring]
    exact mul_nonneg (inv_nonneg.mpr (Face.scale_pos n).le) hh

/-- Consistency, projected Gaussian and the likelihood increment over the
fixed true lognormal, on either signed half of the Prentice chart. -/
theorem normal_face_limit [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (hz : p 2 = 0) (s : ℝ)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity (side s) m) :
    let b := Face.argmax (C := Face.tangent (side s) p) isClosed_closure
      (Face.zero_mem_tangent (side s) p (normal_mem_side hp hz s)) (positiveInformation hp)
    Consistent P m.estimate p ∧
    TendstoInDistribution (rootNError m.estimate p) atTop
      (b ∘ (op (information p) : Parameter → Parameter)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) ∧
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood sample logDensity n ω (m.estimate n ω)-
        sampleLogLikelihood sample logDensity n ω p))
      atTop (fun z ↦ -2*Face.criterion (op (information p)) (op (information p) z)
        (b (op (information p) z))) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) :=
  mle_limit_restricted hp inter_subset_left (side_convex s) (normal_mem_side hp hz s) sample m hm

theorem trgamma_chart_positive {r : TrGamma.Parameter} (hr : r ∈ TrGamma.domain) :
    0 < TrGamma.chart r 2 := one_div_pos.mpr (Real.sqrt_pos.mpr hr.1)

theorem trgamma_unchart_mem {q : Parameter} (hq : q ∈ domain) (ht : 0 < q 2) :
    TrGamma.unchart q ∈ TrGamma.domain := by
  exact ⟨one_div_pos.mpr (sq_pos_of_pos ht),div_pos ht hq,Real.exp_pos _⟩

theorem trgamma_chart_unchart {q : Parameter} (hq : q ∈ domain) (ht : 0 < q 2) :
    TrGamma.chart (TrGamma.unchart q) = q := by
  have hk : 0 < 1/(q 2)^2 := one_div_pos.mpr (sq_pos_of_pos ht)
  have hroot : Real.sqrt (1/(q 2)^2) = (q 2)⁻¹ := by
    rw [Real.sqrt_div (by norm_num : 0 ≤ (1:ℝ)),Real.sqrt_one,Real.sqrt_sq ht.le,one_div]
  ext i
  fin_cases i
  · change Real.log (Real.exp (q 0 - Real.log (1 / (q 2)^2) / (q 2 / q 1))) +
      Real.log (1 / (q 2)^2) / (q 2 / q 1) = q 0
    rw [Real.log_exp]
    ring
  · change 1/(q 2/q 1*Real.sqrt (1/(q 2)^2)) = q 1
    rw [hroot]
    field_simp [ht.ne', (show 0 < q 1 from hq).ne']
  · change 1/Real.sqrt (1/(q 2)^2) = q 2
    rw [hroot,one_div,inv_inv]

/-- The positive signed chart has exactly the physical transformed-gamma
interior: no omitted finite-scale competitor. -/
theorem trgamma_chart_surjective {q : Parameter} (hq : q ∈ domain) (ht : 0 < q 2) :
    ∃ r ∈ TrGamma.domain, TrGamma.chart r = q :=
  ⟨TrGamma.unchart q,trgamma_unchart_mem hq ht,trgamma_chart_unchart hq ht⟩

/-- Exact transfer to the reciprocal family on reflected log data. -/
theorem invtrgamma_chart_logDensity {r : InvTrGamma.Parameter}
    (hr : r ∈ InvTrGamma.domain) (y : ℝ) :
    InvTrGamma.logDensity y r = logDensity (-y) (TrGamma.chart (InvTrGamma.flip r)) := by
  rw [InvTrGamma.logDensity_eq_flip,TrGamma.logDensity_eq_chart (InvTrGamma.flip_mem hr)]

theorem invtrgamma_chart_surjective {q : Parameter} (hq : q ∈ domain) (ht : 0 < q 2) :
    ∃ r ∈ InvTrGamma.domain, TrGamma.chart (InvTrGamma.flip r) = q := by
  obtain ⟨r,hr,he⟩ := trgamma_chart_surjective hq ht
  exact ⟨InvTrGamma.flip r,InvTrGamma.flip_mem hr,by rw [InvTrGamma.flip_flip,he]⟩

def chiBarLaw : Measure ℝ :=
  (1/2:ℝ≥0∞) • Measure.dirac 0 +
    (1/2:ℝ≥0∞) • (gaussianReal 0 1).map (fun x ↦ x^2)

instance : IsProbabilityMeasure chiBarLaw := by
  unfold chiBarLaw
  rw [← gaussian_positive_square]
  exact Measure.isProbabilityMeasure_map_iff (by fun_prop) |>.mpr inferInstance

/-- LR against the fitted lognormal submodel, with the nuisance location
and scale fitted on both sides. This differs from a simple-null LR. -/
theorem normal_profile_lr [IsProbabilityMeasure P] {p : Parameter} (hp : p ∈ domain)
    (hz : p 2 = 0) {s : ℝ} (hs : s ≠ 0)
    (sample : IIDSample P (law p)) (m f : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity (side s) m)
    (hf : MaximizesInProbability sample logDensity (domain ∩ {q | q 2 = 0}) f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood sample logDensity n ω (m.estimate n ω) -
        sampleLogLikelihood sample logDensity n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P)
      chiBarLaw := by
  let J := information p
  let v : Parameter := s • EuclideanSpace.basisFun (Fin 3) ℝ 2
  have hvcoord (h : Parameter) : ⟪v,h⟫_ℝ=s*h 2 := by
    change ⟪s • EuclideanSpace.basisFun (Fin 3) ℝ 2,h⟫_ℝ = _
    rw [real_inner_smul_left,EuclideanSpace.basisFun_inner]
  have hv : v ≠ 0 := by
    intro he
    have hh := hvcoord (EuclideanSpace.basisFun (Fin 3) ℝ 2)
    rw [he,inner_zero_left] at hh
    exact hs (by simpa [EuclideanSpace.basisFun_apply] using hh.symm)
  let F := heldContrast (GenGamma.interior p hp) v
  have hF : F = domain ∩ {q : Parameter | q 2 = 0} := by
    ext q
    change (q ∈ domain ∧ ⟪v,q-p⟫_ℝ=0) ↔ _
    rw [hvcoord]
    simp [hz,hs]
  have hfd : Convex ℝ F := heldContrast_convex
    ((convex_Ioi (0:ℝ)).linear_preimage ((PiLp.proj (𝕜:=ℝ) 2 (fun _ : Fin 3 ↦ ℝ) 1).toLinearMap)) v
  have hfp : p ∈ F := heldContrast_truth_mem (GenGamma.interior p hp) v
  have hFsub : F ⊆ domain := by rw [hF]; exact inter_subset_left
  have hf' : MaximizesInProbability sample logDensity F f := hF.symm ▸ hf
  have heD := joint_expansions hp sample (D:=side s) inter_subset_left
  have heF := joint_expansions hp sample hFsub
  have hlocD := boundedInProbability_of_limit (normal_face_limit hp hz s sample m hm).2.1
  have hlocF := boundedInProbability_of_limit
    (mle_limit_restricted hp hFsub hfd hfp sample f hf').2.1
  have hmeas (n : ℕ) : AEMeasurable (fun ω ↦ sampleLogLikelihood sample logDensity n ω (m.estimate n ω) -
      sampleLogLikelihood sample logDensity n ω (f.estimate n ω)) P := by
    unfold sampleLogLikelihood
    apply AEMeasurable.sub <;> apply Finset.aemeasurable_fun_sum <;> intro i hi
    · exact measurable_logDensity_joint.comp_aemeasurable
        ((sample.law i).aemeasurable.prodMk (m.measurable_estimate n).aemeasurable)
    · exact measurable_logDensity_joint.comp_aemeasurable
        ((sample.law i).aemeasurable.prodMk (f.measurable_estimate n).aemeasurable)
  let I := positiveInformation hp
  have hl := Face.likelihood_ratio_limit (side_convex s) hfd (normal_mem_side hp hz s) hfp
    I (score_clt hp sample) heD.1 heF.1 m f hm hf' hlocD hlocF hmeas
  let w := op J⁻¹ v
  have hmid (x : Parameter) : op J (op J⁻¹ x) = x := by
    rw [← mul_apply_eq_comp, ← map_mul,
      Matrix.mul_nonsing_inv J ((Matrix.isUnit_iff_isUnit_det _).mp (information_posDef hp).isUnit),
      map_one]
    rfl
  have hpos : 0 < ⟪v,w⟫_ℝ := by
    change 0 < ⟪v,op J⁻¹ v⟫_ℝ
    rw [inner_toEuclideanCLM]
    simpa using (Matrix.posDef_inv_iff.mpr (information_posDef hp)).dotProduct_mulVec_pos
      (show WithLp.ofLp v ≠ 0 from fun h ↦ hv (WithLp.ofLp_injective 2 h))
  have hhalf : Face.tangent (side s) p = {h | 0 ≤ ⟪v,h⟫_ℝ} := by
    rw [side_tangent hp hz s]
    simp_rw [hvcoord]
  have hface : Face.tangent F p = {h | ⟪v,h⟫_ℝ=0} :=
    heldContrast_tangent (GenGamma.interior p hp) v
  have hN := gaussian_standardized_coordinate
    (Matrix.posDef_inv_iff.mpr (information_posDef hp)).posSemidef hpos
  have hLaw := halfspace_argmax_lr_law isClosed_closure isClosed_closure
    (tangent_convex _ _ (side_convex s) (normal_mem_side hp hz s))
    (tangent_convex _ _ hfd hfp)
    (zero_mem_tangent _ _ (normal_mem_side hp hz s)) (zero_mem_tangent _ _ hfp)
    I hhalf hface (fun z : Parameter ↦ (rfl : op J z = op J z)) (hmid v) hpos hN
  refine ⟨hl.forall_aemeasurable,aemeasurable_id,?_⟩
  have he : (multivariateGaussian (0:Parameter) J⁻¹).map
      (fun z ↦ 2 * (criterion (op J) (op J z)
        (argmax (C:=tangent F p) isClosed_closure (zero_mem_tangent _ _ hfp) I (op J z)) -
        criterion (op J) (op J z)
        (argmax (C:=tangent (side s) p) isClosed_closure
          (zero_mem_tangent _ _ (normal_mem_side hp hz s)) I (op J z)))) = chiBarLaw :=
    hLaw.map_eq
  dsimp [J] at he
  simpa only [Measure.map_id,he] using hl.tendsto

end
end Asymptotics.PrenticeNormalFace
end
