module

public import Asymptotics.Families.BurrFreeWeibullFace
public import Asymptotics.Families.ThresholdHeldCommon
public import Asymptotics.Families.GB2PowerConfine
import all UnivariateML.Family.GBTGB2

set_option linter.style.header false

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Matrix
open scoped Matrix ENNReal

namespace Asymptotics.GB2UnitShapeFaces
noncomputable section
open Face FaceHessianCommon InvBurrWeibullFace

/-- Reflection exchanges the held lower and held upper unit shape.
Translation is the held Feller-Pareto or Pareto IV endpoint. -/
def data (reflected : Bool) (threshold : ℝ) : ℝ ≃ᵐ Ioi threshold :=
  (LogLocScale.dataEquiv reflected).trans (ThresholdHeld.shift threshold)

def law (reflected : Bool) (threshold : ℝ) (p : TrGamma.Parameter) : Measure (Ioi threshold) :=
  (TrGamma.law p).map (data reflected threshold)

theorem data_symm (reflected : Bool) (threshold : ℝ) (x : Ioi threshold) :
    (data reflected threshold).symm x=LogLocScale.sign reflected*log ((x:ℝ)-threshold) := by
  unfold data
  rw [MeasurableEquiv.trans_symm,MeasurableEquiv.trans_apply,LogLocScale.symm_dataEquiv]
  rfl

def reported (reflected : Bool) (q : V) : GB2.Parameter :=
  if reflected then !₂[q 1,(q 3)⁻¹,q 0,exp (-(log (q 2)-log (q 3)/q 1))]
  else !₂[q 1,q 0,(q 3)⁻¹,exp (log (q 2)-log (q 3)/q 1)]

theorem reported_mem {q : V} (hq : q∈domain) (ht : 0<q 3) (reflected : Bool) :
    reported reflected q∈GB2.domain := by
  cases reflected
  · exact ⟨hq.1.1.2.1,hq.1.1.1,inv_pos.mpr ht,exp_pos _⟩
  · exact ⟨hq.1.1.2.1,inv_pos.mpr ht,hq.1.1.1,exp_pos _⟩

def logDensity (reflected : Bool) (threshold : ℝ) (p : TrGamma.Parameter)
    (x : Ioi threshold) (z : U) : ℝ :=
  InvBurrWeibullFace.L p ((data reflected threshold).symm x) z-log ((x:ℝ)-threshold)

theorem interior_eq (reflected : Bool) (threshold : ℝ) {p : TrGamma.Parameter}
    {z : U} (hz : z∈fitDomain p) (ht : 0<chart p z 3) (x : Ioi threshold) :
    logDensity reflected threshold p x z =
      GB2.logDensity (log ((x:ℝ)-threshold)) (reported reflected (chart p z))-
      log ((x:ℝ)-threshold) := by
  unfold logDensity InvBurrWeibullFace.L
  rw [data_symm,GammaFace.logDensity_interior hz.1 ht]
  let q := chart p z
  let v := log (q 2)-log (q 3)/q 1
  let y := log ((x:ℝ)-threshold)
  cases reflected
  · change GB2LogLaw.logDensity v (q 1) (q 0) (q 3)⁻¹ (1*y)-y =
      GB2LogLaw.logDensity (log (exp v)) (q 1) (q 0) (q 3)⁻¹ y-y
    rw [one_mul,log_exp]
  · change GB2LogLaw.logDensity v (q 1) (q 0) (q 3)⁻¹ (-1*y)-y =
      GB2LogLaw.logDensity (log (exp (-v))) (q 1) (q 3)⁻¹ (q 0) y-y
    rw [neg_one_mul,log_exp]
    have h := (UnivariateML.GBTGB2.logDensity_reflect v (q 1) (q 0) (q 3)⁻¹ (-y)).symm
    rw [neg_neg] at h
    exact congrArg (fun u : ℝ ↦ u-y) h

/-- All positive finite power, upper shape and scale with the lower
shape held at one are represented (and conversely for the reflection). -/
theorem covers (reflected : Bool) {p : TrGamma.Parameter} (hp : p 0=1)
    {k a b : ℝ} (hk : 0<k) (ha : 0<a) (hb : 0<b) :
    ∃ z∈fitDomain p, 0<chart p z 3 ∧
      reported reflected (chart p z)=
        if reflected then !₂[a,k,1,b] else !₂[a,1,k,b] := by
  let s := if reflected then b⁻¹ else b
  have hs : 0<s := by unfold s; split <;> positivity
  obtain ⟨z,hz,ht,he⟩ := BurrFreeWeibullFace.covers hp hk ha hs
  refine ⟨z,hz,ht,?_⟩
  have hk' : (chart p z 3)⁻¹=k := congrArg Prod.fst he
  have ha' : chart p z 1=a := congrArg (fun w : ℝ×ℝ×ℝ ↦ w.2.1) he
  have hb' : exp (log (chart p z 2)-log (chart p z 3)/chart p z 1)=s :=
    congrArg (fun w : ℝ×ℝ×ℝ ↦ w.2.2) he
  have h1 : chart p z 0=1 := hz.2
  cases reflected
  · unfold reported
    rw [ite_eq_right (by decide : false≠true),ite_eq_right (by decide : false≠true)]
    rw [hk',ha',h1,show s=b by simp [s]] at *
    rw [hb']
  · unfold reported
    rw [ite_eq_left (by decide : true=true),ite_eq_left (by decide : true=true)]
    rw [exp_neg,hb',hk',ha',h1,show s=b⁻¹ by simp [s],inv_inv]

/-- Exact shifted Burr/Pareto IV likelihood on the full free-power slice. -/
theorem paretoIV_eq (threshold : ℝ) {p : TrGamma.Parameter}
    {z : U} (hz : z∈fitDomain p) (ht : 0<chart p z 3) (x : Ioi threshold) :
    logDensity false threshold p x z =
      UnivariateML.BurrHeld.logDensity (BurrFreeWeibullFace.physical (chart p z)).1
       (BurrFreeWeibullFace.physical (chart p z)).2.1
       (BurrFreeWeibullFace.physical (chart p z)).2.2 ((x:ℝ)-threshold) := by
  unfold logDensity
  rw [data_symm]
  change GammaFace.logDensity (1*log ((x:ℝ)-threshold)) (chart p z)-log ((x:ℝ)-threshold)=_
  rw [one_mul]
  change BurrFreeWeibullFace.logDensity (log ((x:ℝ)-threshold)) (chart p z)=_
  rw [BurrFreeWeibullFace.interior_eq hz ht,exp_log (sub_pos.mpr x.property)]

theorem face_eq (reflected : Bool) (threshold : ℝ) {p : TrGamma.Parameter}
    {z : U} (hz : z∈fitDomain p) (ht : chart p z 3=0) (x : Ioi threshold) :
    logDensity reflected threshold p x z =
      TrGamma.logDensity (LogLocScale.sign reflected*log ((x:ℝ)-threshold))
        (GammaFace.nuisance (chart p z))-log ((x:ℝ)-threshold) := by
  unfold logDensity InvBurrWeibullFace.L
  rw [data_symm,GammaFace.logDensity_face _ _ ht]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
theorem pullback_max {p : TrGamma.Parameter} (reflected : Bool) (threshold : ℝ)
    (s : IIDSample P (law reflected threshold p)) {D : Set U}
    (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (logDensity reflected threshold p) D m) :
    MaximizesInProbability (ThresholdHeld.pullbackSample (data reflected threshold) s) (L p) D m := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro w hw hg
  apply hw
  refine ⟨hg.1,?_⟩
  intro q hq
  have h := hg.2 hq
  change sampleLogLikelihood s (logDensity reflected threshold p) n w q≤
    sampleLogLikelihood s (logDensity reflected threshold p) n w (m.estimate n w) at h
  change sampleLogLikelihood (ThresholdHeld.pullbackSample (data reflected threshold) s) (L p) n w q≤
    sampleLogLikelihood (ThresholdHeld.pullbackSample (data reflected threshold) s) (L p) n w (m.estimate n w)
  simp only [sampleLogLikelihood,logDensity,ThresholdHeld.pullbackSample,Function.comp_apply,
    Finset.sum_sub_distrib] at *
  linarith

theorem mle_limit {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1)
    (reflected : Bool) (threshold : ℝ) (s : IIDSample P (law reflected threshold p))
    (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (logDensity reflected threshold p) (fitDomain p) m) :
    let I := chartInfo hp
    let b := argmax (C:=tangent (fitDomain p) 0) isClosed_closure
      (zero_mem_tangent _ _ (fit_truth hp h)) I
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop
      (b ∘ (Matrix.toEuclideanCLM (𝕜:=ℝ) (M p) : U→U)) (fun _ ↦ P)
      (multivariateGaussian 0 (M p)⁻¹) :=
  InvBurrWeibullFace.mle_limit_face hp h (ThresholdHeld.pullbackSample (data reflected threshold) s) m
    (pullback_max reflected threshold s m hm)

theorem profile_lr {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1)
    (reflected : Bool) (threshold : ℝ) (s : IIDSample P (law reflected threshold p))
    (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (logDensity reflected threshold p) (fitDomain p) m)
    (hf : MaximizesInProbability s (logDensity reflected threshold p) (nullDomain p) f) :
    TendstoInDistribution
      (fun n w ↦ 2*(sampleLogLikelihood s (logDensity reflected threshold p) n w (m.estimate n w)-
        sampleLogLikelihood s (logDensity reflected threshold p) n w (f.estimate n w)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  have hl := InvBurrWeibullFace.profile_lr hp h (ThresholdHeld.pullbackSample (data reflected threshold) s) m f
    (pullback_max reflected threshold s m hm) (pullback_max reflected threshold s f hf)
  refine hl.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [sampleLogLikelihood,logDensity,ThresholdHeld.pullbackSample,
    Function.comp_apply,Finset.sum_sub_distrib]
  ring

end
end Asymptotics.GB2UnitShapeFaces
end
