module

public import Asymptotics.Families.GammaFaceGrowth
public import Asymptotics.Families.BetaPrimeFaceConfine
public import Asymptotics.Face.Exponential
public import Asymptotics.Face.Local
public import Asymptotics.Inference.Variance

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory Real ProbabilityTheory RealInnerProductSpace Matrix
open scoped ENNReal InnerProductSpace Matrix

namespace Asymptotics.GammaFace

noncomputable section

open Asymptotics.Face

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

def truth (p : Nuisance) : Parameter := seamParam p 0

def positiveInformation {p : Nuisance} (hp : p ∈ TrGamma.domain) :
    Face.Information (op (information p)) :=
  matrixInformation (information_posDef hp)

theorem truth_mem {p : Nuisance} (hp : p ∈ TrGamma.domain) : truth p ∈ domain :=
  ⟨by rw [truth,nuisance_seamParam]; exact hp, by rfl⟩

theorem domain_convex : Convex ℝ domain := by
  have hc (i : Fin 4) : Convex ℝ {p : Parameter | 0 < p i} :=
    (convex_Ioi (0:ℝ)).linear_preimage ((PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) i).toLinearMap)
  have hlast : Convex ℝ {p : Parameter | 0 ≤ p 3} :=
    (convex_Ici (0:ℝ)).linear_preimage ((PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) 3).toLinearMap)
  exact ((hc 0).inter ((hc 1).inter (hc 2))).inter hlast

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem normalizedScore_mean {p : Nuisance} (sample : IIDSample P (TrGamma.law p))
    {n : ℕ} (hn : 0 < n) (ω : Ω) :
    normalizedScore sample (fun y ↦ faceScore y p) n ω =
      Face.scale n • empiricalMean sample (fun y ↦ faceScore y p) n ω := by
  unfold normalizedScore empiricalMean
  rw [Face.scale_eq hn,smul_smul]
  congr 1
  have hs : sqrt (n:ℝ) ≠ 0 := (sqrt_pos.mpr (by exact_mod_cast hn)).ne'
  have hs2 : sqrt (n:ℝ)^2 = n := sq_sqrt (by positivity)
  field_simp [hs]
  nlinarith

theorem contrast_bound {p : Nuisance} (sample : IIDSample P (TrGamma.law p))
    {n : ℕ} (hn : 0 < n) (ω : Ω) {D : Set Parameter} (hD : D ⊆ domain)
    {ε r : ℝ} {h : Parameter} (hh : h ∈ localDomain D (truth p) n)
    (hr : ‖h‖ ≤ Face.scale n*r)
    (hb : ∀ w ∈ domain, ‖w-truth p‖ ≤ r →
      |empiricalMean sample (fun y ↦ logDensity y w) n ω-
        empiricalMean sample (fun y ↦ logDensity y (truth p)) n ω-
        ⟪empiricalMean sample (fun y ↦ faceScore y p) n ω,w-truth p⟫_ℝ+
        ⟪op (information p) (w-truth p),w-truth p⟫_ℝ/2| ≤ ε*‖w-truth p‖^2) :
    |contrast sample logDensity (truth p) n ω h-
      criterion (op (information p)) (normalizedScore sample (fun y ↦ faceScore y p) n ω) h| ≤
      ε*‖h‖^2 := by
  let w := localMap (truth p) n h
  have hw : w ∈ domain := hD hh
  have hdiff : w-truth p = (Face.scale n)⁻¹ • h := by simp [w,add_sub_cancel_left]
  have hnorm : ‖w-truth p‖ = ‖h‖/Face.scale n := by
    rw [hdiff,norm_smul,Real.norm_of_nonneg (inv_nonneg.mpr (Face.scale_pos n).le)]
    ring
  have hnear : ‖w-truth p‖ ≤ r := by
    rw [hnorm]
    exact (div_le_iff₀ (Face.scale_pos n)).mpr (by simpa [mul_comm] using hr)
  have hE := hb w hw hnear
  let E := empiricalMean sample (fun y ↦ logDensity y w) n ω-
    empiricalMean sample (fun y ↦ logDensity y (truth p)) n ω-
    ⟪empiricalMean sample (fun y ↦ faceScore y p) n ω,w-truth p⟫_ℝ+
    ⟪op (information p) (w-truth p),w-truth p⟫_ℝ/2
  have hsc : Face.scale n ^ 2 = n := by rw [Face.scale_eq hn,sq_sqrt (by positivity)]
  have hsc0 := (Face.scale_pos n).ne'
  have hnR : 0 < (n:ℝ) := by exact_mod_cast hn
  have heq : contrast sample logDensity (truth p) n ω h-
      criterion (op (information p)) (normalizedScore sample (fun y ↦ faceScore y p) n ω) h =
      -(n:ℝ)*E := by
    unfold contrast criterion E
    rw [normalizedScore_mean sample hn ω,hdiff]
    change sampleLogLikelihood sample logDensity n ω (truth p) -
      sampleLogLikelihood sample logDensity n ω w-
      (⟪op (information p) h,h⟫_ℝ/2-
        ⟪Face.scale n • empiricalMean sample (fun y ↦ faceScore y p) n ω,h⟫_ℝ) = _
    simp only [empiricalMean,sampleLogLikelihood,smul_eq_mul,map_smul,
      real_inner_smul_left,real_inner_smul_right]
    field_simp
    ring_nf
    have hsc3 : Face.scale n ^ 3 = (n:ℝ)*Face.scale n := by rw [pow_succ,hsc]
    rw [hsc3,hsc]
    ring
  rw [heq,abs_mul,abs_neg,abs_of_nonneg hnR.le]
  calc
    _ ≤ (n:ℝ)*(ε*‖w-truth p‖^2) := mul_le_mul_of_nonneg_left hE hnR.le
    _ = _ := by rw [hnorm,div_pow,hsc]; field_simp

theorem joint_expansions [IsProbabilityMeasure P] {p : Nuisance} (hp : p ∈ TrGamma.domain)
    (sample : IIDSample P (TrGamma.law p)) {D : Set Parameter} (hD : D ⊆ domain) :
    UniformExpansion P (localDomain D (truth p)) (contrast sample logDensity (truth p))
      (op (information p)) (normalizedScore sample (fun y ↦ faceScore y p)) ∧
    RelativeExpansion P (localDomain D (truth p)) (contrast sample logDensity (truth p))
      (op (information p)) (normalizedScore sample (fun y ↦ faceScore y p))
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
    have hb := contrast_bound sample hn ω hD hh hs (hbound n ω hw).2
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
    have hb := contrast_bound sample hn ω hD hh hsmall (hbound n ω hw).2
    have hlt : e*‖h‖^2 < κ/4*‖h‖^2 :=
      mul_lt_mul_of_pos_right (by dsimp [e]; linarith) (sq_pos_of_pos hpos)
    exact (not_lt_of_ge (hbad.trans hb)) hlt

theorem score_clt [IsProbabilityMeasure P] {p : Nuisance} (hp : p ∈ TrGamma.domain)
    (sample : IIDSample P (TrGamma.law p)) :
    TendstoInDistribution (normalizedScore sample (fun y ↦ faceScore y p)) atTop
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

theorem measurable_logQuot : Measurable Binet.logQuot := by
  have he : Binet.logQuot = fun x ↦ if x = 0 then 1 else log (1+x)/x := by
    funext x
    by_cases h : x = 0
    · simp [h,Binet.logQuot_zero]
    · rw [if_neg h,Binet.logQuot_formula h]
  rw [he]
  exact Measurable.ite (measurableSet_singleton 0) measurable_const (by fun_prop)

theorem measurable_logDensity_joint : Measurable (fun w : ℝ × Parameter ↦ logDensity w.1 w.2) := by
  have hq : Measurable Binet.logQuot := measurable_logQuot
  have hs : Measurable Binet.seam := GammaRatioSeam.contDiff_seam.continuous.measurable
  have hcoord (i : Fin 4) : Measurable (fun w : ℝ × Parameter ↦ w.2 i) :=
    ((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) i).comp continuous_snd).measurable
  have hY : Measurable (fun w : ℝ × Parameter ↦ poweredObs w.1 (nuisance w.2)) := by
    change Measurable (fun w : ℝ × Parameter ↦ exp (w.2 1*(w.1-log (w.2 2))))
    exact ((hcoord 1).mul (measurable_fst.sub ((hcoord 2).log))).exp
  have hG : Measurable (fun w : ℝ × Parameter ↦ TrGamma.logDensity w.1 (nuisance w.2)) := by
    change Measurable (fun w : ℝ × Parameter ↦ log (w.2 1)-log (Gamma (w.2 0))-
      (exp (w.2 1*(w.1-log (w.2 2)))-w.2 0*(w.2 1*(w.1-log (w.2 2)))))
    have hgamma : Measurable Gamma := by
      apply measurable_of_countable_not_continuousAt
      refine (Set.countable_range (fun n : ℕ ↦ -(n:ℝ))).mono ?_
      intro x hx
      by_contra hn
      apply hx
      exact (Real.differentiableAt_Gamma (fun n he ↦ hn ⟨n,he.symm⟩)).continuousAt
    fun_prop
  have hR : Measurable (fun w : ℝ × Parameter ↦ GammaRatioSeam.ratioExt (w.2 0) (w.2 3)) := by
    unfold GammaRatioSeam.ratioExt
    fun_prop
  have hK : Measurable (fun w : ℝ × Parameter ↦
      GammaRatioSeam.kernelExt (w.2 0) (poweredObs w.1 (nuisance w.2)) (w.2 3)) := by
    unfold GammaRatioSeam.kernelExt
    fun_prop
  exact (hG.add hR).add hK

theorem aemeasurable_logDensity {u : Ω → ℝ} {v : Ω → Parameter}
    (hu : AEMeasurable u P) (hv : AEMeasurable v P) :
    AEMeasurable (fun ω ↦ logDensity (u ω) (v ω)) P := by
  change AEMeasurable ((fun w : ℝ × Parameter ↦ logDensity w.1 w.2) ∘
    (fun ω ↦ (u ω,v ω))) P
  exact measurable_logDensity_joint.comp_aemeasurable (hu.prodMk hv)

set_option maxHeartbeats 600000 in
/-- The C² local experiment holds on every convex subdomain of the
powered gamma seam that contains the truth, once confinement at that
truth has been established. -/
theorem local_limit_of_consistency [IsProbabilityMeasure P] {p : Nuisance}
    (hp : p ∈ TrGamma.domain) {D : Set Parameter} (hD : D ⊆ domain)
    (hconv : Convex ℝ D) (ht : truth p ∈ D)
    (sample : IIDSample P (TrGamma.law p)) (m : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity D m) (hc : Consistent P m.estimate (truth p)) :
    let b := Face.argmax (C := Face.tangent D (truth p)) isClosed_closure
      (Face.zero_mem_tangent D (truth p) ht) (positiveInformation hp)
    TendstoInDistribution (rootNError m.estimate (truth p)) atTop
      (b ∘ (op (information p) : Parameter → Parameter)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) ∧
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood sample logDensity n ω (m.estimate n ω)-
        sampleLogLikelihood sample logDensity n ω (truth p)))
      atTop (fun z ↦ -2*Face.criterion (op (information p)) (op (information p) z)
        (b (op (information p) z))) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) := by
  have h := joint_expansions hp sample hD
  have hℓm (n : ℕ) : AEMeasurable (fun ω ↦ sampleLogLikelihood sample logDensity n ω (m.estimate n ω) -
      sampleLogLikelihood sample logDensity n ω (truth p)) P := by
    unfold sampleLogLikelihood
    have h1 : AEMeasurable (fun ω ↦ ∑ i ∈ Finset.range n, logDensity (sample.obs i ω) (m.estimate n ω)) P :=
      Finset.aemeasurable_fun_sum _ fun i _ ↦ aemeasurable_logDensity (sample.law i).aemeasurable (m.measurable_estimate n).aemeasurable
    have h2 : AEMeasurable (fun ω ↦ ∑ i ∈ Finset.range n, logDensity (sample.obs i ω) (truth p)) P :=
      Finset.aemeasurable_fun_sum _ fun i _ ↦ aemeasurable_logDensity (sample.law i).aemeasurable aemeasurable_const
    exact h1.sub h2
  exact Face.local_mle_limit (D := D) (p := truth p) hconv ht (positiveInformation hp)
    (score_clt hp sample) h.1 h.2 m hm hc hℓm



end
end Asymptotics.GammaFace
