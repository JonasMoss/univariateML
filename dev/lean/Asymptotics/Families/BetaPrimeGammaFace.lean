module

public import Asymptotics.Families.GammaFaceLimit
public import UnivariateML.Family.Transfers

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory Real ProbabilityTheory Matrix
open scoped ENNReal Matrix

namespace Asymptotics.GammaFace

noncomputable section

def betaDomain : Set Parameter := domain ∩ {w | w 1 = 1}

def betaChart (w : Parameter) : BetaPrime.Chart :=
  (w 0*w 3/(1+w 0*w 3), w 0/(1+w 0*w 3), log (w 2)+log (w 0))

def betaUnchart (c : BetaPrime.Chart) : Parameter :=
  WithLp.toLp 2 ![c.2.1/(1-c.1),1,exp c.2.2*(1-c.1)/c.2.1,c.1/c.2.1]

theorem betaDomain_convex : Convex ℝ betaDomain :=
  domain_convex.inter ((convex_singleton (1:ℝ)).linear_preimage
    ((PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) 1).toLinearMap))

theorem betaChart_mem {w : Parameter} (hw : w ∈ betaDomain) :
    betaChart w ∈ UnivariateML.BPJoint.completedDomain := by
  have h0 : 0 < w 0 := hw.1.1.1
  have ht : 0 ≤ w 3 := hw.1.2
  have hden : 0 < 1+w 0*w 3 := by positivity
  exact ⟨⟨div_nonneg (mul_nonneg h0.le ht) hden.le,
    (div_le_one hden).mpr (by linarith)⟩,div_pos h0 hden,mem_univ _⟩

theorem betaUnchart_betaChart {w : Parameter} (hw : w ∈ betaDomain) :
    betaUnchart (betaChart w) = w := by
  have h0 : 0 < w 0 := hw.1.1.1
  have h2 : 0 < w 2 := hw.1.1.2.2
  have ht : 0 ≤ w 3 := hw.1.2
  have hden : 0 < 1+w 0*w 3 := by positivity
  have he : 1-w 0*w 3/(1+w 0*w 3) = 1/(1+w 0*w 3) := by field_simp; ring
  ext i
  fin_cases i
  · change w 0/(1+w 0*w 3)/(1-w 0*w 3/(1+w 0*w 3)) = w 0
    rw [he]; field_simp
  · exact hw.2.symm
  · change exp (log (w 2)+log (w 0))*(1-w 0*w 3/(1+w 0*w 3))/
      (w 0/(1+w 0*w 3)) = w 2
    rw [he,exp_add,exp_log h2,exp_log h0]; field_simp
  · change w 0*w 3/(1+w 0*w 3)/(w 0/(1+w 0*w 3)) = w 3
    field_simp

theorem betaChart_logDensity {w : Parameter} (hw : w ∈ betaDomain) (y : ℝ) :
    BetaPrime.completedLogDensity y (betaChart w) = logDensity y w := by
  have h0 : 0 < w 0 := hw.1.1.1
  have h2 : 0 < w 2 := hw.1.1.2.2
  have ht : 0 ≤ w 3 := hw.1.2
  have h1 : w 1 = 1 := hw.2
  have hden : 0 < 1+w 0*w 3 := by positivity
  by_cases hz : w 3 = 0
  · rw [logDensity_face _ _ hz]
    have he : betaChart w = (0,w 0,log (w 2)+log (w 0)) := by simp [betaChart,hz]
    rw [he,BetaPrime.completed_left h0]
    congr 1
    ext i
    fin_cases i
    · rfl
    · exact h1.symm
    · change exp (log (w 2)+log (w 0))/w 0 = w 2
      rw [exp_add,exp_log h2,exp_log h0]; field_simp
  · have ht' := lt_of_le_of_ne ht (Ne.symm hz)
    have hc : betaChart w ∈ UnivariateML.BPJoint.domain :=
      ⟨⟨div_pos (mul_pos h0 ht') hden,(div_lt_one hden).mpr (by linarith)⟩,
        div_pos h0 hden,mem_univ _⟩
    have he : 1-w 0*w 3/(1+w 0*w 3) = 1/(1+w 0*w 3) := by field_simp; ring
    have hu : BetaPrime.unchart (betaChart w) = WithLp.toLp 2 ![w 0,(w 3)⁻¹,w 2/w 3] := by
      ext i
      fin_cases i
      · change w 0/(1+w 0*w 3)/(1-w 0*w 3/(1+w 0*w 3)) = w 0
        rw [he]; field_simp
      · change w 0/(1+w 0*w 3)/(w 0*w 3/(1+w 0*w 3)) = (w 3)⁻¹
        field_simp
      · change exp (log (w 2)+log (w 0))*(1-w 0*w 3/(1+w 0*w 3))/
          (w 0*w 3/(1+w 0*w 3)) = w 2/w 3
        rw [he,exp_add,exp_log h2,exp_log h0]; field_simp
    rw [BetaPrime.completed_interior hc,hu,logDensity_interior hw.1 ht',h1]
    unfold BetaPrime.logDensity
    change GB2LogLaw.logDensity (log (w 2/w 3)) 1 (w 0) (w 3)⁻¹ y = _
    rw [log_div h2.ne' hz,div_one]

theorem betaChart_measurable : Measurable betaChart := by
  unfold betaChart
  have hc (i : Fin 4) : Measurable (fun w : Parameter ↦ w i) :=
    (PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) i).measurable
  fun_prop

theorem betaUnchart_continuousAt {k m : ℝ} (hk : 0 < k) :
    ContinuousAt betaUnchart ((0,k,m) : BetaPrime.Chart) := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).continuousAt.comp
  apply continuousAt_pi.mpr
  intro i
  have h₁ : Continuous (fun c : BetaPrime.Chart ↦ c.1) := continuous_fst
  have h₂ : Continuous (fun c : BetaPrime.Chart ↦ c.2.1) := continuous_fst.comp continuous_snd
  have h₃ : Continuous (fun c : BetaPrime.Chart ↦ c.2.2) := continuous_snd.comp continuous_snd
  fin_cases i
  · exact h₂.continuousAt.div (continuousAt_const.sub h₁.continuousAt) (by norm_num)
  · exact continuousAt_const
  · exact ((Real.continuous_exp.comp h₃).continuousAt.mul
      (continuousAt_const.sub h₁.continuousAt)).div h₂.continuousAt hk.ne'
  · exact h₁.continuousAt.div h₂.continuousAt hk.ne'

theorem betaTruth_mem {k m : ℝ} (hk : 0 < k) :
    truth (BetaPrime.faceParam k m) ∈ betaDomain :=
  ⟨truth_mem (BetaPrime.faceParam_mem hk),rfl⟩

theorem betaUnchart_truth {k m : ℝ} :
    betaUnchart (0,k,m) = truth (BetaPrime.faceParam k m) := by
  ext i
  fin_cases i <;> simp [betaUnchart,truth,seamParam,BetaPrime.faceParam]

theorem betaChart_truth {k m : ℝ} (hk : 0 < k) :
    betaChart (truth (BetaPrime.faceParam k m)) = (0,k,m) := by
  change (k*0/(1+k*0),k/(1+k*0),log (exp m/k)+log k) = _
  rw [log_div (exp_ne_zero _) hk.ne',log_exp]
  simp

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

theorem beta_consistent [IsProbabilityMeasure P] {k m : ℝ} (hk : 0 < k)
    {D : Set Parameter} (hD : D ⊆ betaDomain) (ht : truth (BetaPrime.faceParam k m) ∈ D)
    (sample : IIDSample P (TrGamma.law (BetaPrime.faceParam k m)))
    (est : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity D est) :
    Consistent P est.estimate (truth (BetaPrime.faceParam k m)) := by
  let c : BetaPrime.Chart := (0,k,m)
  let s : IIDSample P (BetaPrime.Face.law c) :=
    ⟨sample.obs,sample.independent,fun i ↦ by rw [BetaPrime.Face.law_left hk]; exact sample.law i⟩
  let e : EstimatorSequence Ω BetaPrime.Chart :=
    ⟨fun n ω ↦ betaChart (est.estimate n ω),fun n ↦ betaChart_measurable.comp (est.measurable_estimate n)⟩
  have hc : Consistent P e.estimate c := by
    apply BetaPrime.Face.consistent_near_left hk s e (slack := fun _ _ ↦ 0)
      (by rw [tendstoInMeasure_iff_dist]; intro ε hε; simp [hε.not_ge])
    apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le)
    apply Eventually.of_forall
    intro n
    apply measure_mono
    intro ω hw hf
    apply hw
    refine ⟨betaChart_mem (hD hf.1),?_⟩
    have h := hf.2 ht
    unfold sampleLogLikelihood at h
    unfold meanGap empiricalMean
    change (n:ℝ)⁻¹ • (∑ i ∈ Finset.range n, BetaPrime.completedLogDensity (sample.obs i ω) c) -
      (n:ℝ)⁻¹ • (∑ i ∈ Finset.range n, BetaPrime.completedLogDensity (sample.obs i ω)
        (betaChart (est.estimate n ω))) ≤ 0
    dsimp [c]
    rw [← betaChart_truth hk]
    simp_rw [betaChart_logDensity (hD ht),betaChart_logDensity (hD hf.1)]
    simpa [smul_eq_mul,sub_nonpos] using
      mul_le_mul_of_nonneg_left h (by positivity : 0 ≤ (n:ℝ)⁻¹)
  have hback := consistent_map hc (betaUnchart_continuousAt (m := m) hk)
  rw [betaUnchart_truth] at hback
  rw [Consistent,tendstoInMeasure_iff_dist] at ⊢
  rw [tendstoInMeasure_iff_dist] at hback
  intro ε hε
  have hsum := (hback ε hε).add hm
  rw [add_zero] at hsum
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' (g := fun _ ↦ (0:ℝ≥0∞))
    tendsto_const_nhds hsum (Eventually.of_forall fun _ ↦ zero_le) ?_
  apply Eventually.of_forall
  intro n
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hw
  by_cases hf : est.estimate n ω ∈ D ∧ IsMaxOn
      (sampleLogLikelihood sample logDensity n ω) D (est.estimate n ω)
  · left
    change ε ≤ dist (betaUnchart (betaChart (est.estimate n ω))) _
    rw [betaUnchart_betaChart (hD hf.1)]
    exact hw
  · exact Or.inr hf

local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

/-- Unconditional local limit on a convex beta-prime seam or held slice:
no localization or consistency hypothesis on the maximizers. -/
theorem beta_mle_limit [IsProbabilityMeasure P] {k m : ℝ} (hk : 0 < k)
    {D : Set Parameter} (hD : D ⊆ betaDomain) (hd : Convex ℝ D)
    (ht : truth (BetaPrime.faceParam k m) ∈ D)
    (sample : IIDSample P (TrGamma.law (BetaPrime.faceParam k m)))
    (est : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample logDensity D est) :
    let p := BetaPrime.faceParam k m
    let b := Face.argmax (C := Face.tangent D (truth p)) isClosed_closure
      (Face.zero_mem_tangent D (truth p) ht) (positiveInformation (BetaPrime.faceParam_mem (m := m) hk))
    Consistent P est.estimate (truth p) ∧
    TendstoInDistribution (rootNError est.estimate (truth p)) atTop
      (b ∘ (op (information p) : Parameter → Parameter)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) ∧
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood sample logDensity n ω (est.estimate n ω)-
        sampleLogLikelihood sample logDensity n ω (truth p)))
      atTop (fun z ↦ -2*Face.criterion (op (information p)) (op (information p) z)
        (b (op (information p) z))) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) := by
  have hc := beta_consistent hk hD ht sample est hm
  exact ⟨hc,local_limit_of_consistency (BetaPrime.faceParam_mem hk)
    (hD.trans inter_subset_left) hd ht sample est hm hc⟩

def betaHeldDomain (k : ℝ) : Set Parameter := betaDomain ∩ {w | w 0 = k}

theorem betaHeldDomain_convex (k : ℝ) : Convex ℝ (betaHeldDomain k) :=
  betaDomain_convex.inter ((convex_singleton k).linear_preimage
    ((PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 4 ↦ ℝ) 0).toLinearMap))

theorem betaHeldTruth_mem {k m : ℝ} (hk : 0 < k) :
    truth (BetaPrime.faceParam k m) ∈ betaHeldDomain k :=
  ⟨betaTruth_mem hk,rfl⟩

def inverseLaw (p : Nuisance) : Measure ℝ := (TrGamma.law p).map (fun y ↦ -y)

def reflectedSample {p : Nuisance} (sample : IIDSample P (inverseLaw p)) :
    IIDSample P (TrGamma.law p) where
  obs i := (fun y : ℝ ↦ -y) ∘ sample.obs i
  independent := sample.independent.comp (fun _ y ↦ -y) (fun _ ↦ by fun_prop)
  law i := by
    have h := (sample.mapObservations (e := fun y : ℝ ↦ -y) (by fun_prop)).law i
    change HasLaw ((fun y : ℝ ↦ -y) ∘ sample.obs i) ((inverseLaw p).map (fun y ↦ -y)) P at h
    change HasLaw ((fun y : ℝ ↦ -y) ∘ sample.obs i)
      (((TrGamma.law p).map (fun y : ℝ ↦ -y)).map (fun y : ℝ ↦ -y)) P at h
    rw [Measure.map_map (by fun_prop) (by fun_prop)] at h
    simpa [Function.comp_def] using h

theorem reflected_maximizes {p : Nuisance} (sample : IIDSample P (inverseLaw p))
    {D : Set Parameter} (est : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample (fun y w ↦ logDensity (-y) w) D est) :
    MaximizesInProbability (reflectedSample sample) logDensity D est := hm

/-- Reciprocal beta-prime fit at inverse-gamma truth. Coordinates are the
surviving shape, unit power, reciprocal inverse-gamma scale, and inverse
diverging shape. Reflection leaves the likelihood and cone experiment unchanged. -/
theorem inverseBeta_mle_limit [IsProbabilityMeasure P] {k m : ℝ} (hk : 0 < k)
    {D : Set Parameter} (hD : D ⊆ betaDomain) (hd : Convex ℝ D)
    (ht : truth (BetaPrime.faceParam k m) ∈ D)
    (sample : IIDSample P (inverseLaw (BetaPrime.faceParam k m)))
    (est : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample (fun y w ↦ logDensity (-y) w) D est) :
    let p := BetaPrime.faceParam k m
    let b := Face.argmax (C := Face.tangent D (truth p)) isClosed_closure
      (Face.zero_mem_tangent D (truth p) ht) (positiveInformation (BetaPrime.faceParam_mem (m := m) hk))
    Consistent P est.estimate (truth p) ∧
    TendstoInDistribution (rootNError est.estimate (truth p)) atTop
      (b ∘ (op (information p) : Parameter → Parameter)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) ∧
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood sample (fun y w ↦ logDensity (-y) w) n ω (est.estimate n ω)-
        sampleLogLikelihood sample (fun y w ↦ logDensity (-y) w) n ω (truth p)))
      atTop (fun z ↦ -2*Face.criterion (op (information p)) (op (information p) z)
        (b (op (information p) z))) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) := by
  exact beta_mle_limit hk hD hd ht (reflectedSample sample) est (reflected_maximizes sample est hm)

theorem logBeta_one {q : ℝ} (hq : 0 < q) :
    UnivariateML.Beta.logBeta (1,q) = -log q := by
  unfold UnivariateML.Beta.logBeta UnivariateML.Beta.normalizer
  simp only [Gamma_one,one_mul]
  rw [add_comm (1:ℝ) q,Gamma_add_one hq.ne',
    show Gamma q/(q*Gamma q) = q⁻¹ by
      field_simp [(Gamma_pos_of_pos hq).ne',hq.ne']]
  exact log_inv q

theorem paretoII_logDensity_eq {w : Parameter} (hw : w ∈ betaHeldDomain 1)
    (ht : 0 < w 3) (μ y : ℝ) :
    UnivariateML.Transfer.ParetoII.logDensity μ (w 3)⁻¹ (w 2/w 3) (μ+exp y) =
      logDensity y w-y := by
  have h2 : 0 < w 2 := hw.1.1.1.2.2
  have h1 : w 1 = 1 := hw.1.2
  have h0 : w 0 = 1 := hw.2
  rw [logDensity_interior hw.1.1 ht,h1,h0,GB2LogLaw.logDensity_eq,
    logBeta_one (inv_pos.mpr ht),log_one,div_one,one_mul,one_mul]
  unfold UnivariateML.Transfer.ParetoII.logDensity
  rw [log_div h2.ne' ht.ne',show μ+exp y-μ = exp y by ring,
    exp_sub,exp_sub,exp_log h2,exp_log ht]
  rw [show exp y / (w 2/w 3) = exp y / w 2 * w 3 by field_simp]
  ring

theorem invPareto_logDensity_eq {w : Parameter} (hw : w ∈ betaHeldDomain 1)
    (ht : 0 < w 3) (y : ℝ) :
    UnivariateML.Transfer.InvPareto.logDensity (w 3)⁻¹ (w 3/w 2) (exp y) =
      logDensity (-y) w-y := by
  have h2 : 0 < w 2 := hw.1.1.1.2.2
  have h1 : w 1 = 1 := hw.1.2
  have h0 : w 0 = 1 := hw.2
  rw [logDensity_interior hw.1.1 ht,h1,h0,GB2LogLaw.logDensity_eq,
    logBeta_one (inv_pos.mpr ht),log_one,div_one,one_mul,one_mul]
  unfold UnivariateML.Transfer.InvPareto.logDensity
  rw [log_div ht.ne' h2.ne',log_exp,exp_sub,exp_sub,exp_neg,exp_log h2,exp_log ht]
  rw [show w 3/w 2/exp y = (exp y)⁻¹/w 2*w 3 by field_simp]
  rw [show (exp y)⁻¹/(w 2/w 3) = (exp y)⁻¹/w 2*w 3 by field_simp]
  ring

/-- In the shifted-exponential seam, the observations are the logarithms of
strictly positive excesses. The objective below is the original, not the
log-data, density. The exponential distribution gives positive excess a.s. -/
def paretoII_seamLogDensity (μ y : ℝ) (w : Parameter) : ℝ :=
  if w 3 = 0 then -log (w 2)-exp y/w 2
  else UnivariateML.Transfer.ParetoII.logDensity μ (w 3)⁻¹ (w 2/w 3) (μ+exp y)

def invPareto_seamLogDensity (y : ℝ) (w : Parameter) : ℝ :=
  if w 3 = 0 then -log (w 2)-2*y-exp (-y)/w 2
  else UnivariateML.Transfer.InvPareto.logDensity (w 3)⁻¹ (w 3/w 2) (exp y)

theorem paretoII_seam_eq {w : Parameter} (hw : w ∈ betaHeldDomain 1) (μ y : ℝ) :
    paretoII_seamLogDensity μ y w = logDensity y w-y := by
  have h2 : 0 < w 2 := hw.1.1.1.2.2
  have h1 : w 1 = 1 := hw.1.2
  have h0 : w 0 = 1 := hw.2
  by_cases ht : w 3 = 0
  · rw [paretoII_seamLogDensity,if_pos ht,logDensity_face _ _ ht]
    unfold TrGamma.logDensity UnivariateML.TransformedGamma.loss
    change -log (w 2)-exp y/w 2 =
      log (w 1)-log (Gamma (w 0))-(exp (w 1*(y-log (w 2)))-w 0*(w 1*(y-log (w 2))))-y
    rw [h1,h0,log_one,Gamma_one,log_one,one_mul,exp_sub,exp_log h2]
    ring
  · rw [paretoII_seamLogDensity,if_neg ht]
    exact paretoII_logDensity_eq hw (lt_of_le_of_ne hw.1.1.2 (Ne.symm ht)) μ y

theorem invPareto_seam_eq {w : Parameter} (hw : w ∈ betaHeldDomain 1) (y : ℝ) :
    invPareto_seamLogDensity y w = logDensity (-y) w-y := by
  have h2 : 0 < w 2 := hw.1.1.1.2.2
  have h1 : w 1 = 1 := hw.1.2
  have h0 : w 0 = 1 := hw.2
  by_cases ht : w 3 = 0
  · rw [invPareto_seamLogDensity,if_pos ht,logDensity_face _ _ ht]
    unfold TrGamma.logDensity UnivariateML.TransformedGamma.loss
    change -log (w 2)-2*y-exp (-y)/w 2 =
      log (w 1)-log (Gamma (w 0))-(exp (w 1*(-y-log (w 2)))-w 0*(w 1*(-y-log (w 2))))-y
    rw [h1,h0,log_one,Gamma_one,log_one,one_mul,exp_sub,exp_log h2]
    ring
  · rw [invPareto_seamLogDensity,if_neg ht]
    exact invPareto_logDensity_eq hw (lt_of_le_of_ne hw.1.1.2 (Ne.symm ht)) y

theorem maximizes_sub_data {ν : Measure ℝ} {D : Set Parameter}
    (sample : IIDSample P ν) (est : EstimatorSequence Ω Parameter)
    {L K : ℝ → Parameter → ℝ} (h : ∀ y w, w ∈ D → K y w = L y w-y)
    (hm : MaximizesInProbability sample K D est) :
    MaximizesInProbability sample L D est := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hw hf
  apply hw
  refine ⟨hf.1,?_⟩
  intro w hw'
  have hh := hf.2 hw'
  change sampleLogLikelihood sample K n ω w ≤ sampleLogLikelihood sample K n ω (est.estimate n ω) at hh
  change sampleLogLikelihood sample L n ω w ≤ sampleLogLikelihood sample L n ω (est.estimate n ω)
  unfold sampleLogLikelihood at hh ⊢
  simp_rw [h _ _ hw',h _ _ hf.1,Finset.sum_sub_distrib] at hh
  linarith

/-- Shifted Pareto II, both free positive parameters at the exponential face. -/
theorem paretoII_face_limit [IsProbabilityMeasure P] {m : ℝ} (μ : ℝ)
    (sample : IIDSample P (TrGamma.law (BetaPrime.faceParam 1 m)))
    (est : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample (paretoII_seamLogDensity μ) (betaHeldDomain 1) est) :
    let p := BetaPrime.faceParam 1 m
    let b := Face.argmax (C := Face.tangent (betaHeldDomain 1) (truth p)) isClosed_closure
      (Face.zero_mem_tangent _ _ (betaHeldTruth_mem (m := m) one_pos))
      (positiveInformation (BetaPrime.faceParam_mem (m := m) one_pos))
    Consistent P est.estimate (truth p) ∧
    TendstoInDistribution (rootNError est.estimate (truth p)) atTop
      (b ∘ (op (information p) : Parameter → Parameter)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) :=
  by
    have h := beta_mle_limit one_pos inter_subset_left (betaHeldDomain_convex 1)
      (betaHeldTruth_mem one_pos) sample est
      (maximizes_sub_data sample est (fun y w hw ↦ paretoII_seam_eq hw μ y) hm)
    exact ⟨h.1,h.2.1⟩

/-- Inverse Pareto at inverse exponential truth, in reciprocal seam scale. -/
theorem invPareto_face_limit [IsProbabilityMeasure P] {m : ℝ}
    (sample : IIDSample P (inverseLaw (BetaPrime.faceParam 1 m)))
    (est : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample invPareto_seamLogDensity (betaHeldDomain 1) est) :
    let p := BetaPrime.faceParam 1 m
    let b := Face.argmax (C := Face.tangent (betaHeldDomain 1) (truth p)) isClosed_closure
      (Face.zero_mem_tangent _ _ (betaHeldTruth_mem (m := m) one_pos))
      (positiveInformation (BetaPrime.faceParam_mem (m := m) one_pos))
    Consistent P est.estimate (truth p) ∧
    TendstoInDistribution (rootNError est.estimate (truth p)) atTop
      (b ∘ (op (information p) : Parameter → Parameter)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) := by
  have h := inverseBeta_mle_limit one_pos inter_subset_left (betaHeldDomain_convex 1)
    (betaHeldTruth_mem one_pos) sample est
    (maximizes_sub_data sample est (fun y w hw ↦ invPareto_seam_eq hw y) hm)
  exact ⟨h.1,h.2.1⟩

/-- Pareto IV with threshold and power held, in the powered-scale chart.
The raw excess is exp(y/c), so the observed powered excess is exp y. -/
def paretoIV_seamLogDensity (c y : ℝ) (w : Parameter) : ℝ :=
  if w 3 = 0 then -log (w 2)-exp y/w 2 + log c + (c-1)*(y/c)
  else UnivariateML.Transfer.Burr.logDensity c (w 3)⁻¹ ((w 2/w 3)^(1/c:ℝ)) (exp (y/c))

theorem paretoIV_seam_eq {c : ℝ} (hc : 0 < c) {w : Parameter}
    (hw : w ∈ betaHeldDomain 1) (y : ℝ) :
    paretoIV_seamLogDensity c y w = logDensity y w + (log c-y/c) := by
  have h2 : 0 < w 2 := hw.1.1.1.2.2
  by_cases ht : w 3 = 0
  · have h := paretoII_seam_eq hw 0 y
    rw [paretoII_seamLogDensity,if_pos ht] at h
    rw [paretoIV_seamLogDensity,if_pos ht]
    rw [show logDensity y w = (-log (w 2)-exp y/w 2)+y by linarith [h]]
    field_simp
    ring
  · have ht' := lt_of_le_of_ne hw.1.1.2 (Ne.symm ht)
    have hs : 0 < w 2/w 3 := div_pos h2 ht'
    have hpow : 0 < (w 2/w 3)^(1/c:ℝ) := rpow_pos_of_pos hs _
    have h := paretoII_seam_eq hw 0 y
    rw [paretoII_seamLogDensity,if_neg ht] at h
    unfold UnivariateML.Transfer.ParetoII.logDensity at h
    rw [zero_add,sub_zero] at h
    rw [paretoIV_seamLogDensity,if_neg ht]
    unfold UnivariateML.Transfer.Burr.logDensity
    rw [log_exp,log_div hpow.ne' (exp_ne_zero _),log_rpow hs,
      rpow_def_of_pos (div_pos (exp_pos _) hpow),log_div (exp_ne_zero _) hpow.ne',
      log_exp,log_rpow hs]
    have he : (y/c-(1/c)*log (w 2/w 3))*c = y-log (w 2/w 3) := by
      field_simp
    rw [he,exp_sub,exp_log hs]
    have hp : logDensity y w = log (w 3)⁻¹-log (w 2/w 3)-
        ((w 3)⁻¹+1)*log (1+exp y/(w 2/w 3))+y := by linarith
    rw [hp]
    field_simp
    ring

theorem maximizes_add_data {ν : Measure ℝ} {D : Set Parameter}
    (sample : IIDSample P ν) (est : EstimatorSequence Ω Parameter)
    {L K : ℝ → Parameter → ℝ} {J : ℝ → ℝ} (h : ∀ y w, w ∈ D → K y w = L y w+J y)
    (hm : MaximizesInProbability sample K D est) :
    MaximizesInProbability sample L D est := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hw hf
  apply hw
  refine ⟨hf.1,?_⟩
  intro w hw'
  have hh := hf.2 hw'
  change sampleLogLikelihood sample K n ω w ≤ sampleLogLikelihood sample K n ω (est.estimate n ω) at hh
  change sampleLogLikelihood sample L n ω w ≤ sampleLogLikelihood sample L n ω (est.estimate n ω)
  unfold sampleLogLikelihood at hh ⊢
  simp_rw [h _ _ hw',h _ _ hf.1,Finset.sum_add_distrib] at hh
  linarith

/-- Pareto IV with held threshold and power, at the shifted Weibull face. -/
theorem paretoIV_heldPower_face_limit [IsProbabilityMeasure P] {m c : ℝ} (hc : 0 < c)
    (sample : IIDSample P (TrGamma.law (BetaPrime.faceParam 1 m)))
    (est : EstimatorSequence Ω Parameter)
    (hm : MaximizesInProbability sample (paretoIV_seamLogDensity c) (betaHeldDomain 1) est) :
    let p := BetaPrime.faceParam 1 m
    let b := Face.argmax (C := Face.tangent (betaHeldDomain 1) (truth p)) isClosed_closure
      (Face.zero_mem_tangent _ _ (betaHeldTruth_mem (m := m) one_pos))
      (positiveInformation (BetaPrime.faceParam_mem (m := m) one_pos))
    Consistent P est.estimate (truth p) ∧
    TendstoInDistribution (rootNError est.estimate (truth p)) atTop
      (b ∘ (op (information p) : Parameter → Parameter)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) := by
  have h := beta_mle_limit one_pos inter_subset_left (betaHeldDomain_convex 1)
    (betaHeldTruth_mem one_pos) sample est
    (maximizes_add_data sample est (fun y w hw ↦ paretoIV_seam_eq hc hw y) hm)
  exact ⟨h.1,h.2.1⟩

theorem betaUnchart_mem {c : BetaPrime.Chart}
    (hc : c ∈ UnivariateML.BPJoint.completedDomain) (hr : c.1 < 1) :
    betaUnchart c ∈ betaDomain := by
  exact ⟨⟨⟨div_pos hc.2.1 (sub_pos.mpr hr),one_pos,
    div_pos (mul_pos (exp_pos _) (sub_pos.mpr hr)) hc.2.1⟩,
    div_nonneg hc.1.1 hc.2.1.le⟩,rfl⟩

theorem betaChart_betaUnchart {c : BetaPrime.Chart}
    (hc : c ∈ UnivariateML.BPJoint.completedDomain) (hr : c.1 < 1) :
    betaChart (betaUnchart c) = c := by
  rcases c with ⟨r,k,m⟩
  have hk : 0 < k := hc.2.1
  have hR : 0 < 1-r := sub_pos.mpr hr
  change (k/(1-r)*(r/k)/(1+k/(1-r)*(r/k)),
    k/(1-r)/(1+k/(1-r)*(r/k)),
    log (exp m*(1-r)/k)+log (k/(1-r))) = _
  have he : 1+k/(1-r)*(r/k) = 1/(1-r) := by field_simp; ring
  rw [he]
  congr 1
  · field_simp
  · apply Prod.ext
    · field_simp
    · rw [log_div (mul_pos (exp_pos _) hR).ne' hk.ne',
        log_mul (exp_ne_zero _) hR.ne',log_exp,log_div hk.ne' hR.ne']
      ring

theorem betaUnchart_measurable : Measurable betaUnchart := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 4 ↦ ℝ)).measurable.comp
  apply measurable_pi_lambda
  intro i
  fin_cases i <;> fun_prop

def seamEstimator (est : EstimatorSequence Ω BetaPrime.Chart) : EstimatorSequence Ω Parameter :=
  ⟨fun n ω ↦ betaUnchart (est.estimate n ω),fun n ↦ betaUnchart_measurable.comp (est.measurable_estimate n)⟩

theorem completed_beta_consistent [IsProbabilityMeasure P] {k m : ℝ} (hk : 0 < k)
    (sample : IIDSample P (BetaPrime.Face.law (0,k,m)))
    (est : EstimatorSequence Ω BetaPrime.Chart)
    (hm : MaximizesInProbability sample BetaPrime.completedLogDensity
      UnivariateML.BPJoint.completedDomain est) :
    Consistent P est.estimate (0,k,m) := by
  apply BetaPrime.Face.consistent_near_left hk sample est (slack := fun _ _ ↦ 0)
    (by rw [tendstoInMeasure_iff_dist]; intro ε hε; simp [hε.not_ge])
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hw hf
  apply hw
  refine ⟨hf.1,?_⟩
  have h := hf.2 (BetaPrime.Face.left_mem (m := m) hk)
  unfold sampleLogLikelihood at h
  unfold meanGap empiricalMean
  simpa [smul_eq_mul,sub_nonpos] using
    mul_le_mul_of_nonneg_left h (by positivity : 0 ≤ (n:ℝ)⁻¹)

def gammaSample {k m : ℝ} (hk : 0 < k) (sample : IIDSample P (BetaPrime.Face.law (0,k,m))) :
    IIDSample P (TrGamma.law (BetaPrime.faceParam k m)) :=
  ⟨sample.obs,sample.independent,fun i ↦ by rw [← BetaPrime.Face.law_left hk]; exact sample.law i⟩

theorem completed_maximizes_transfer [IsProbabilityMeasure P] {k m : ℝ} (hk : 0 < k)
    (sample : IIDSample P (BetaPrime.Face.law (0,k,m)))
    (est : EstimatorSequence Ω BetaPrime.Chart)
    (hm : MaximizesInProbability sample BetaPrime.completedLogDensity
      UnivariateML.BPJoint.completedDomain est) :
    MaximizesInProbability (gammaSample hk sample) logDensity betaDomain (seamEstimator est) := by
  have hc := completed_beta_consistent hk sample est hm
  have hr := consistent_map hc (continuous_fst.continuousAt : ContinuousAt Prod.fst
    ((0,k,m):BetaPrime.Chart))
  rw [tendstoInMeasure_iff_dist] at hr
  have hbad := hr (1:ℝ) one_pos
  have hsum := hm.add hbad
  rw [add_zero] at hsum
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' (g := fun _ ↦ (0:ℝ≥0∞))
    tendsto_const_nhds hsum (Eventually.of_forall fun _ ↦ zero_le) ?_
  apply Eventually.of_forall
  intro n
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hw
  by_cases hf : est.estimate n ω ∈ UnivariateML.BPJoint.completedDomain ∧
    IsMaxOn (sampleLogLikelihood sample BetaPrime.completedLogDensity n ω)
      UnivariateML.BPJoint.completedDomain (est.estimate n ω)
  · by_cases hr' : (est.estimate n ω).1 < 1
    · exfalso
      apply hw
      refine ⟨betaUnchart_mem hf.1 hr',?_⟩
      intro w hwp
      have hh := hf.2 (betaChart_mem hwp)
      change sampleLogLikelihood sample BetaPrime.completedLogDensity n ω (betaChart w) ≤
        sampleLogLikelihood sample BetaPrime.completedLogDensity n ω (est.estimate n ω) at hh
      -- Rewrite the two likelihoods separately; the observation sequence is unchanged.
      have he := betaChart_betaUnchart hf.1 hr'
      have hh' := hf.2 (betaChart_mem hwp)
      change sampleLogLikelihood sample BetaPrime.completedLogDensity n ω (betaChart w) ≤
        sampleLogLikelihood sample BetaPrime.completedLogDensity n ω (est.estimate n ω) at hh'
      conv at hh' => rhs; rw [← he]
      unfold sampleLogLikelihood at hh' ⊢
      simp_rw [betaChart_logDensity hwp,betaChart_logDensity (betaUnchart_mem hf.1 hr')] at hh'
      exact hh'
    · right
      change 1 ≤ dist (est.estimate n ω).1 (0:ℝ)
      rw [Real.dist_eq,sub_zero,abs_of_nonneg hf.1.1.1]
      exact le_of_not_gt hr'
  · exact Or.inl hf

/-- Full completed beta-prime likelihood (including the competing inverse
gamma face) at gamma truth. The estimator is read in the gamma seam chart. -/
theorem completed_beta_face_limit [IsProbabilityMeasure P] {k m : ℝ} (hk : 0 < k)
    (sample : IIDSample P (BetaPrime.Face.law (0,k,m)))
    (est : EstimatorSequence Ω BetaPrime.Chart)
    (hm : MaximizesInProbability sample BetaPrime.completedLogDensity
      UnivariateML.BPJoint.completedDomain est) :
    let p := BetaPrime.faceParam k m
    let b := Face.argmax (C := Face.tangent betaDomain (truth p)) isClosed_closure
      (Face.zero_mem_tangent _ _ (betaTruth_mem hk))
      (positiveInformation (BetaPrime.faceParam_mem (m := m) hk))
    Consistent P est.estimate (0,k,m) ∧
    TendstoInDistribution (rootNError (seamEstimator est).estimate (truth p)) atTop
      (b ∘ (op (information p) : Parameter → Parameter)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) := by
  have h := beta_mle_limit hk Subset.rfl betaDomain_convex (betaTruth_mem hk)
    (gammaSample hk sample) (seamEstimator est) (completed_maximizes_transfer hk sample est hm)
  exact ⟨completed_beta_consistent hk sample est hm,h.2.1⟩

def reflectedChartEstimator (est : EstimatorSequence Ω BetaPrime.Chart) :
    EstimatorSequence Ω BetaPrime.Chart :=
  ⟨fun n ω ↦ BetaPrime.Face.reflect (est.estimate n ω),
    fun n ↦ BetaPrime.Face.continuous_reflect.measurable.comp (est.measurable_estimate n)⟩

theorem completed_reflected_maximizes {k m : ℝ} (hk : 0 < k)
    (sample : IIDSample P (BetaPrime.Face.law (1,k,m)))
    (est : EstimatorSequence Ω BetaPrime.Chart)
    (hm : MaximizesInProbability sample BetaPrime.completedLogDensity
      UnivariateML.BPJoint.completedDomain est) :
    MaximizesInProbability (BetaPrime.Face.reflectedSample hk sample) BetaPrime.completedLogDensity
      UnivariateML.BPJoint.completedDomain (reflectedChartEstimator est) := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hw hf
  apply hw
  refine ⟨BetaPrime.Face.reflect_mem.mpr hf.1,?_⟩
  intro c hc
  have h := hf.2 (BetaPrime.Face.reflect_mem.mpr hc)
  change sampleLogLikelihood sample BetaPrime.completedLogDensity n ω (BetaPrime.Face.reflect c) ≤
    sampleLogLikelihood sample BetaPrime.completedLogDensity n ω (est.estimate n ω) at h
  change sampleLogLikelihood (BetaPrime.Face.reflectedSample hk sample) BetaPrime.completedLogDensity n ω c ≤
    sampleLogLikelihood (BetaPrime.Face.reflectedSample hk sample) BetaPrime.completedLogDensity n ω
      (BetaPrime.Face.reflect (est.estimate n ω))
  conv => lhs; rw [← BetaPrime.Face.reflect_involutive c]
  unfold sampleLogLikelihood at h ⊢
  change (∑ i ∈ Finset.range n, BetaPrime.completedLogDensity (-sample.obs i ω)
    (BetaPrime.Face.reflect (BetaPrime.Face.reflect c))) ≤
      ∑ i ∈ Finset.range n, BetaPrime.completedLogDensity (-sample.obs i ω)
        (BetaPrime.Face.reflect (est.estimate n ω))
  simp_rw [BetaPrime.Face.reflect_logDensity (BetaPrime.Face.reflect_mem.mpr hc),
    BetaPrime.Face.reflect_logDensity hf.1]
  exact h

/-- Full completed beta-prime likelihood at inverse-gamma truth, using the
reciprocal gamma seam. No assumption about which face the estimator selects. -/
theorem completed_inverseBeta_face_limit [IsProbabilityMeasure P] {k m : ℝ} (hk : 0 < k)
    (sample : IIDSample P (BetaPrime.Face.law (1,k,m)))
    (est : EstimatorSequence Ω BetaPrime.Chart)
    (hm : MaximizesInProbability sample BetaPrime.completedLogDensity
      UnivariateML.BPJoint.completedDomain est) :
    let p := BetaPrime.faceParam k (-m)
    let b := Face.argmax (C := Face.tangent betaDomain (truth p)) isClosed_closure
      (Face.zero_mem_tangent _ _ (betaTruth_mem hk))
      (positiveInformation (BetaPrime.faceParam_mem (m := -m) hk))
    Consistent P est.estimate (1,k,m) ∧
    TendstoInDistribution
      (rootNError (seamEstimator (reflectedChartEstimator est)).estimate (truth p)) atTop
      (b ∘ (op (information p) : Parameter → Parameter)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) := by
  have h := completed_beta_face_limit hk (BetaPrime.Face.reflectedSample hk sample)
    (reflectedChartEstimator est) (completed_reflected_maximizes hk sample est hm)
  refine ⟨?_,h.2⟩
  have hc := consistent_map h.1 BetaPrime.Face.continuous_reflect.continuousAt
  unfold reflectedChartEstimator at hc
  simp only [BetaPrime.Face.reflect_involutive] at hc
  simpa [Consistent,BetaPrime.Face.reflect] using hc

theorem coord_localMap (p h : Parameter) (n : ℕ) (i : Fin 4) :
    Face.localMap p n h i = p i+(Face.scale n)⁻¹*h i := rfl

theorem local_positive_eventually (p h : Parameter) (i : Fin 4) (hp : 0 < p i) :
    ∀ᶠ n in atTop, 0 < Face.localMap p n h i := by
  have ht : Tendsto (fun n : ℕ ↦ (sqrt (n:ℝ))⁻¹) atTop (𝓝 0) :=
    tendsto_inv_atTop_zero.comp (tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop)
  have hlim : Tendsto (fun n : ℕ ↦ p i+(sqrt (n:ℝ))⁻¹*h i) atTop (𝓝 (p i)) := by
    simpa using tendsto_const_nhds.add (ht.mul_const (h i))
  filter_upwards [eventually_gt_atTop (0:ℕ),hlim.eventually (Ioi_mem_nhds hp)] with n hn hpos
  simpa only [coord_localMap,Face.scale_eq hn] using hpos

theorem beta_tangent {k m : ℝ} (hk : 0 < k) :
    Face.tangent betaDomain (truth (BetaPrime.faceParam k m)) =
      {h : Parameter | h 1 = 0 ∧ 0 ≤ h 3} := by
  let p := truth (BetaPrime.faceParam k m)
  have hp : p ∈ betaDomain := betaTruth_mem hk
  have h3 : p 3 = 0 := rfl
  have h1 : p 1 = 1 := rfl
  have hcont (i : Fin 4) : Continuous (fun h : Parameter ↦ h i) :=
    PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) i
  apply Subset.antisymm
  · apply closure_minimal _ ((isClosed_eq (hcont 1) continuous_const).inter
      (isClosed_le continuous_const (hcont 3)))
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hn' : Face.localMap p n h ∈ betaDomain := hn
    have he : Face.localMap p n h 1 = 1 := hn'.2
    have ht : 0 ≤ Face.localMap p n h 3 := hn'.1.2
    rw [coord_localMap,h1] at he
    rw [coord_localMap,h3,zero_add] at ht
    exact ⟨(mul_eq_zero.mp (by linarith : (Face.scale n)⁻¹*h 1 = 0)).resolve_left
      (inv_ne_zero (Face.scale_pos n).ne'),nonneg_of_mul_nonneg_right ht (inv_pos.mpr (Face.scale_pos n))⟩
  · intro h hh
    have h0 : 0 < p 0 := hp.1.1.1
    have h2 : 0 < p 2 := hp.1.1.2.2
    obtain ⟨n,hn0,hn2⟩ := ((local_positive_eventually p h 0 h0).and
      (local_positive_eventually p h 2 h2)).exists
    have hn1 : Face.localMap p n h 1 = 1 := by rw [coord_localMap,h1,hh.1,mul_zero,add_zero]
    have hn3 : 0 ≤ Face.localMap p n h 3 := by
      rw [coord_localMap,h3,zero_add]
      exact mul_nonneg (inv_nonneg.mpr (Face.scale_pos n).le) hh.2
    exact subset_closure (mem_iUnion.mpr ⟨n,show Face.localMap p n h ∈ betaDomain from
      ⟨⟨⟨hn0,by change 0 < Face.localMap p n h 1; rw [hn1]; exact one_pos,hn2⟩,hn3⟩,hn1⟩⟩)

theorem betaHeld_tangent {k m : ℝ} (hk : 0 < k) :
    Face.tangent (betaHeldDomain k) (truth (BetaPrime.faceParam k m)) =
      {h : Parameter | (h 1 = 0 ∧ 0 ≤ h 3) ∧ h 0 = 0} := by
  let p := truth (BetaPrime.faceParam k m)
  have hp : p ∈ betaHeldDomain k := betaHeldTruth_mem hk
  have h0 : p 0 = k := rfl
  have h1 : p 1 = 1 := rfl
  have h3 : p 3 = 0 := rfl
  have hcont (i : Fin 4) : Continuous (fun h : Parameter ↦ h i) :=
    PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) i
  apply Subset.antisymm
  · apply closure_minimal _ (((isClosed_eq (hcont 1) continuous_const).inter
      (isClosed_le continuous_const (hcont 3))).inter (isClosed_eq (hcont 0) continuous_const))
    intro h hh
    obtain ⟨n,hn⟩ := mem_iUnion.mp hh
    have hn' : Face.localMap p n h ∈ betaHeldDomain k := hn
    have he : Face.localMap p n h 0 = k := hn'.2
    rw [coord_localMap,h0] at he
    have hl : h ∈ Face.tangent betaDomain p := Face.local_subset_tangent betaDomain p n hn'.1
    rw [show p = truth (BetaPrime.faceParam k m) from rfl,beta_tangent hk] at hl
    exact ⟨hl,(mul_eq_zero.mp (by linarith : (Face.scale n)⁻¹*h 0 = 0)).resolve_left
      (inv_ne_zero (Face.scale_pos n).ne')⟩
  · intro h hh
    have h2 : 0 < p 2 := hp.1.1.1.2.2
    obtain ⟨n,hn2⟩ := (local_positive_eventually p h 2 h2).exists
    have hn0 : Face.localMap p n h 0 = k := by rw [coord_localMap,h0,hh.2,mul_zero,add_zero]
    have hn1 : Face.localMap p n h 1 = 1 := by rw [coord_localMap,h1,hh.1.1,mul_zero,add_zero]
    have hn3 : 0 ≤ Face.localMap p n h 3 := by
      rw [coord_localMap,h3,zero_add]
      exact mul_nonneg (inv_nonneg.mpr (Face.scale_pos n).le) hh.1.2
    exact subset_closure (mem_iUnion.mpr ⟨n,show Face.localMap p n h ∈ betaHeldDomain k from
      ⟨⟨⟨⟨by change 0 < Face.localMap p n h 0; rw [hn0]; exact hk,by change 0 < Face.localMap p n h 1; rw [hn1]; exact one_pos,hn2⟩,hn3⟩,hn1⟩,hn0⟩⟩)

end
end Asymptotics.GammaFace
