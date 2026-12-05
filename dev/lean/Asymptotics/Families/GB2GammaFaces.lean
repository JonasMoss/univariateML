module
public import Asymptotics.Families.GB2GammaTruthConfine
public import Asymptotics.Families.GB2UnitShapeFaces
import all UnivariateML.Family.GBTGB2
set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory Matrix
open scoped Matrix ENNReal
namespace Asymptotics.GB2GammaFaces
noncomputable section
open Face
open GB2UnitShapeFaces (data law data_symm)
local notation "V" => GammaFace.Parameter
def reported (reflected : Bool) (q : V) : GB2.Parameter :=
  if reflected then !₂[q 1,(q 3)⁻¹,q 0,exp (-(log (q 2)-log (q 3)/q 1))]
  else !₂[q 1,q 0,(q 3)⁻¹,exp (log (q 2)-log (q 3)/q 1)]

theorem reported_mem {q : V} (hq : q∈GammaFace.domain) (ht : 0<q 3) (reflected : Bool) :
    reported reflected q∈GB2.domain := by
  cases reflected
  · exact ⟨hq.1.2.1,hq.1.1,inv_pos.mpr ht,exp_pos _⟩
  · exact ⟨hq.1.2.1,inv_pos.mpr ht,hq.1.1,exp_pos _⟩

def logDensity (reflected : Bool) (threshold : ℝ) (x : Ioi threshold) (q : V) : ℝ :=
  GammaFace.logDensity ((data reflected threshold).symm x) q-log ((x:ℝ)-threshold)

theorem interior_eq (reflected : Bool) (threshold : ℝ) {q : V} (hz : q∈GammaFace.domain) (ht : 0<q 3) (x : Ioi threshold) :
    logDensity reflected threshold x q =
      GB2.logDensity (log ((x:ℝ)-threshold)) (reported reflected q)-
      log ((x:ℝ)-threshold) := by
  unfold logDensity
  rw [data_symm,GammaFace.logDensity_interior hz ht]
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


theorem covers (reflected : Bool) {r : GB2.Parameter} (hr : r∈GB2.domain) :
    ∃ q∈GammaFace.domain, 0<q 3 ∧ reported reflected q=r := by
  cases reflected
  · let q : V := !₂[r 1,r 0,exp (log (r 3)+log ((r 2)⁻¹)/r 0),(r 2)⁻¹]
    refine ⟨q,⟨⟨hr.2.1,hr.1,exp_pos _⟩,(inv_pos.mpr hr.2.2.1).le⟩,inv_pos.mpr hr.2.2.1,?_⟩
    ext i
    fin_cases i
    · rfl
    · rfl
    · change ((r 2)⁻¹)⁻¹=r 2; rw [inv_inv]
    · change exp (log (exp (log (r 3)+log ((r 2)⁻¹)/r 0))-log ((r 2)⁻¹)/r 0)=r 3
      rw [log_exp,add_sub_cancel_right,exp_log hr.2.2.2]
  · let q : V := !₂[r 2,r 0,exp (-log (r 3)+log ((r 1)⁻¹)/r 0),(r 1)⁻¹]
    refine ⟨q,⟨⟨hr.2.2.1,hr.1,exp_pos _⟩,(inv_pos.mpr hr.2.1).le⟩,inv_pos.mpr hr.2.1,?_⟩
    ext i
    fin_cases i
    · rfl
    · change ((r 1)⁻¹)⁻¹=r 1; rw [inv_inv]
    · rfl
    · change exp (-(log (exp (-log (r 3)+log ((r 1)⁻¹)/r 0))-log ((r 1)⁻¹)/r 0))=r 3
      rw [log_exp,add_sub_cancel_right,neg_neg,exp_log hr.2.2.2]

theorem face_eq (reflected : Bool) (threshold : ℝ) {q : V} (ht : q 3=0) (x : Ioi threshold) :
    logDensity reflected threshold x q =
      TrGamma.logDensity (LogLocScale.sign reflected*log ((x:ℝ)-threshold))
        (GammaFace.nuisance q)-log ((x:ℝ)-threshold) := by
  unfold logDensity
  rw [data_symm,GammaFace.logDensity_face _ _ ht]

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

omit [IsProbabilityMeasure P] in
theorem pullback_max {p : TrGamma.Parameter} (reflected : Bool) (threshold : ℝ)
    (s : IIDSample P (law reflected threshold p)) {D : Set V}
    (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s (logDensity reflected threshold) D m) :
    MaximizesInProbability (ThresholdHeld.pullbackSample (data reflected threshold) s) GammaFace.logDensity D m := by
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
  change sampleLogLikelihood s (logDensity reflected threshold) n w q≤
    sampleLogLikelihood s (logDensity reflected threshold) n w (m.estimate n w) at h
  change sampleLogLikelihood (ThresholdHeld.pullbackSample (data reflected threshold) s) GammaFace.logDensity n w q≤
    sampleLogLikelihood (ThresholdHeld.pullbackSample (data reflected threshold) s) GammaFace.logDensity n w (m.estimate n w)
  simp only [sampleLogLikelihood,logDensity,ThresholdHeld.pullbackSample,Function.comp_apply,
    Finset.sum_sub_distrib] at *
  linarith


theorem mle_limit {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (reflected : Bool) (threshold : ℝ) (s : IIDSample P (law reflected threshold p))
    (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s (logDensity reflected threshold) GammaFace.domain m) :
    Consistent P m.estimate (GammaFace.truth p) ∧
      let b := Face.argmax (C := Face.tangent GammaFace.domain (GammaFace.truth p)) isClosed_closure
        (Face.zero_mem_tangent _ _ (GammaFace.truth_mem hp)) (GammaFace.positiveInformation hp)
      TendstoInDistribution (rootNError m.estimate (GammaFace.truth p)) atTop
        (b ∘ (Matrix.toEuclideanCLM (𝕜:=ℝ) (GammaFace.information p) : V → V))
        (fun _ ↦ P) (multivariateGaussian 0 (GammaFace.information p)⁻¹) :=
  GB2GammaTruth.mle_limit hp (ThresholdHeld.pullbackSample (data reflected threshold) s) m
    (pullback_max reflected threshold s m hm)

theorem profile_lr {p : TrGamma.Parameter} (hp : p∈TrGamma.domain)
    (reflected : Bool) (threshold : ℝ) (s : IIDSample P (law reflected threshold p))
    (m f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s (logDensity reflected threshold) GammaFace.domain m)
    (hf : MaximizesInProbability s (logDensity reflected threshold) GB2GammaTruth.nullDomain f) :
    TendstoInDistribution
      (fun n w ↦ 2*(sampleLogLikelihood s (logDensity reflected threshold) n w (m.estimate n w)-
        sampleLogLikelihood s (logDensity reflected threshold) n w (f.estimate n w)))
      atTop id (fun _ ↦ P) FaceHessianCommon.chiBarLaw := by
  have hl := GB2GammaTruth.profile_lr hp (ThresholdHeld.pullbackSample (data reflected threshold) s) m f
    (pullback_max reflected threshold s m hm) (pullback_max reflected threshold s f hf)
  refine hl.congr (fun n ↦ ae_of_all _ fun w ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [sampleLogLikelihood,logDensity,ThresholdHeld.pullbackSample,
    Function.comp_apply,Finset.sum_sub_distrib]
  ring

end
end Asymptotics.GB2GammaFaces
end
