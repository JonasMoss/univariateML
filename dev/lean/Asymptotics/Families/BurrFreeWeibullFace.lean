module

public import Asymptotics.Families.InvBurrSeamConsistency
import all Asymptotics.Families.GammaFaceScore
import Mathlib.Tactic.Ring

set_option linter.style.header false

@[expose] public section
open Real Set MeasureTheory ProbabilityTheory Filter Topology Matrix
open scoped Matrix

namespace Asymptotics.BurrFreeWeibullFace
noncomputable section
open InvBurrWeibullFace Face LogLocScale FaceHessianCommon

def physical (q : V) : ℝ × ℝ × ℝ :=
  ((q 3)⁻¹,q 1,exp (toBurr q).2.2)

def logDensity (y : ℝ) (q : V) : ℝ := GammaFace.logDensity y q-y

theorem interior_eq {q : V} (hq : q ∈ domain) (ht : 0 < q 3) (y : ℝ) :
    logDensity y q = UnivariateML.BurrHeld.logDensity (physical q).1
      (physical q).2.1 (physical q).2.2 (exp y) := by
  rw [logDensity,logDensity_interior hq ht]
  exact (Burr.physical_logDensity_eq (toBurr_mem hq ht) y).symm

theorem face_eq {q : V} (hq : q ∈ domain) (ht : q 3 = 0) (y : ℝ) :
    logDensity y q = Burr.weibullLog (q 1) (log (q 2)) y - y := by
  rw [logDensity,GammaFace.logDensity_face _ _ ht,
    weibull_eq (show GammaFace.nuisance q 0=1 from hq.2)]
  rfl

theorem covers {p : TrGamma.Parameter} (h : p 0=1)
    {k c s : ℝ} (hk : 0<k) (hc : 0<c) (hs : 0<s) :
    ∃ z∈fitDomain p, 0<chart p z 3 ∧ physical (chart p z)=(k,c,s) := by
  let b : Burr.Chart := (k,c,log s)
  have hb : b∈Burr.domain := ⟨hk,hc,mem_univ _⟩
  obtain ⟨z,hz,he⟩ := chart_covers h (fromBurr_mem hb)
  refine ⟨z,hz,?_,?_⟩
  · rw [he]; exact inv_pos.mpr hk
  · rw [he]
    unfold physical
    rw [toBurr_fromBurr hb]
    change ((k⁻¹)⁻¹,c,exp (log s))=(k,c,s)
    rw [inv_inv,exp_log hs]

def chartLog (p : TrGamma.Parameter) (y : ℝ) (z : U) : ℝ := L p y z-y

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

private theorem transfer_max {p : TrGamma.Parameter}
    (s : IIDSample P (TrGamma.law p)) {D : Set U} (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (chartLog p) D m) :
    MaximizesInProbability s (L p) D m := by
  apply tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (Eventually.of_forall fun _ ↦ bot_le)
  apply Eventually.of_forall
  intro n
  apply measure_mono
  intro ω hw hf
  apply hw
  refine ⟨hf.1,?_⟩
  intro z hz
  have hh := hf.2 hz
  change sampleLogLikelihood s (chartLog p) n ω z ≤ sampleLogLikelihood s (chartLog p) n ω (m.estimate n ω) at hh
  change sampleLogLikelihood s (L p) n ω z ≤ sampleLogLikelihood s (L p) n ω (m.estimate n ω)
  simp only [sampleLogLikelihood,chartLog,Finset.sum_sub_distrib] at *
  linarith

theorem mle_limit {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1)
    (s : IIDSample P (TrGamma.law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (chartLog p) (fitDomain p) m) :
    let I := chartInfo hp
    let b := argmax (C:=tangent (fitDomain p) 0) isClosed_closure
      (zero_mem_tangent _ _ (fit_truth hp h)) I
    Consistent P m.estimate 0 ∧
    TendstoInDistribution (rootNError m.estimate 0) atTop
      (b ∘ (Matrix.toEuclideanCLM (𝕜:=ℝ) (M p) : U → U)) (fun _ ↦ P)
      (multivariateGaussian 0 (M p)⁻¹) := by
  exact mle_limit_face hp h s m (transfer_max s m hm)

theorem profile_lr {p : TrGamma.Parameter} (hp : p∈TrGamma.domain) (h : p 0=1)
    (s : IIDSample P (TrGamma.law p)) (m f : EstimatorSequence Ω U)
    (hm : MaximizesInProbability s (chartLog p) (fitDomain p) m)
    (hf : MaximizesInProbability s (chartLog p) (nullDomain p) f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s (chartLog p) n ω (m.estimate n ω) -
        sampleLogLikelihood s (chartLog p) n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  have hl := InvBurrWeibullFace.profile_lr hp h s m f
    (transfer_max s m hm)
    (transfer_max s f hf)
  refine hl.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [sampleLogLikelihood,chartLog,Finset.sum_sub_distrib]
  ring

end
end Asymptotics.BurrFreeWeibullFace
end
