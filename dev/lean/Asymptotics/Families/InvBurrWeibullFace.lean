module

public import Asymptotics.Families.GammaFaceLimit
public import Asymptotics.Families.BurrSeamConfine
import all Asymptotics.Families.GammaFaceScore
import all Asymptotics.Families.BurrModel
import Mathlib.Tactic.FinCases

set_option linter.style.header false

@[expose] public section
open Set MeasureTheory Real Filter Topology ProbabilityTheory Matrix
open scoped Matrix
open scoped ENNReal

namespace Asymptotics.InvBurrWeibullFace

noncomputable section

abbrev V := GammaFace.Parameter
def domain : Set V := GammaFace.domain ∩ {p | p 0 = 1}
def toBurr (p : V) : Burr.Chart :=
  ((p 3)⁻¹,p 1,log (p 2)-log (p 3)/p 1)

theorem convex_domain : Convex ℝ domain := by
  apply GammaFace.domain_convex.inter
  intro x hx y hy a b ha hb hab
  change x 0 = 1 at hx
  change y 0 = 1 at hy
  change a*x 0+b*y 0 = 1
  rw [hx,hy,mul_one,mul_one,hab]

theorem truth_mem {p : GammaFace.Nuisance} (hp : p∈TrGamma.domain) (h : p 0=1) :
    GammaFace.truth p∈domain := ⟨GammaFace.truth_mem hp,h⟩

theorem toBurr_mem {p : V} (hp : p∈domain) (ht : 0<p 3) :
    toBurr p∈Burr.domain :=
  ⟨inv_pos.mpr ht,hp.1.1.2.1,Set.mem_univ _⟩

theorem logDensity_interior {p : V} (hp : p∈domain) (ht : 0<p 3) (y : ℝ) :
    GammaFace.logDensity y p = Burr.logDensity y (toBurr p) := by
  have hk : 0<(p 3)⁻¹ := inv_pos.mpr ht
  have h0 : p 0=1 := hp.2
  rw [GammaFace.logDensity_interior hp.1 ht,GB2LogLaw.logDensity_eq,h0]
  have hb : UnivariateML.Beta.logBeta (1,(p 3)⁻¹) = -log ((p 3)⁻¹) := by
    unfold UnivariateML.Beta.logBeta UnivariateML.Beta.normalizer
    rw [Real.Gamma_one,one_mul,add_comm (1:ℝ),Real.Gamma_add_one hk.ne']
    rw [show Gamma ((p 3)⁻¹)/((p 3)⁻¹*Gamma ((p 3)⁻¹)) = ((p 3)⁻¹)⁻¹ by
      field_simp [(Real.Gamma_pos_of_pos hk).ne',hk.ne']]
    rw [Real.log_inv]
  rw [hb]
  unfold Burr.logDensity Burr.z toBurr UnivariateML.BurrHeld.softplus
  ring

def fromBurr (p : Burr.Chart) : V :=
  !₂[1,p.2.1,exp (p.2.2-log p.1/p.2.1),p.1⁻¹]

theorem fromBurr_mem {p : Burr.Chart} (hp : p∈Burr.domain) :
    fromBurr p∈domain := by
  exact ⟨⟨⟨zero_lt_one,hp.2.1,exp_pos _⟩,(inv_pos.mpr hp.1).le⟩,rfl⟩

theorem toBurr_fromBurr {p : Burr.Chart} (hp : p∈Burr.domain) :
    toBurr (fromBurr p)=p := by
  have hk : 0<p.1 := hp.1
  unfold toBurr fromBurr
  change ((p.1⁻¹)⁻¹,p.2.1,
    log (exp (p.2.2-log p.1/p.2.1))-log (p.1⁻¹)/p.2.1)=p
  rw [inv_inv,log_exp,log_inv]
  congr 1
  exact Prod.ext rfl (by ring)

theorem fromBurr_toBurr {p : V} (hp : p∈domain) (ht : 0<p 3) :
    fromBurr (toBurr p)=p := by
  have hk : 0<p 2 := hp.1.1.2.2
  ext i
  fin_cases i
  · exact hp.2.symm
  · rfl
  · change exp (log (p 2)-log (p 3)/p 1-log ((p 3)⁻¹)/p 1)=p 2
    rw [log_inv,show log (p 2)-log (p 3)/p 1- -log (p 3)/p 1=log (p 2) by ring, exp_log hk]
  · exact inv_inv _

theorem local_limit_of_consistency {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}
    [IsProbabilityMeasure P] {p : GammaFace.Nuisance} (hp : p∈TrGamma.domain) (h : p 0=1)
    (s : IIDSample P (TrGamma.law p)) (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s GammaFace.logDensity domain m)
    (hc : Consistent P m.estimate (GammaFace.truth p)) :
    let I := Matrix.toEuclideanCLM (𝕜 := ℝ) (GammaFace.information p)
    let b := Face.argmax (C := Face.tangent domain (GammaFace.truth p)) isClosed_closure
      (Face.zero_mem_tangent domain (GammaFace.truth p) (truth_mem hp h))
      (GammaFace.positiveInformation hp)
    TendstoInDistribution (rootNError m.estimate (GammaFace.truth p)) atTop
      (b ∘ (I : V → V)) (fun _ ↦ P) (multivariateGaussian 0 (GammaFace.information p)⁻¹) ∧
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood s GammaFace.logDensity n ω (m.estimate n ω)-
        sampleLogLikelihood s GammaFace.logDensity n ω (GammaFace.truth p)))
       atTop (fun z ↦ -2*Face.criterion I (I z) (b (I z))) (fun _ ↦ P)
       (multivariateGaussian 0 (GammaFace.information p)⁻¹) :=
  GammaFace.local_limit_of_consistency hp inter_subset_left convex_domain (truth_mem hp h) s m hm hc

end
end Asymptotics.InvBurrWeibullFace
end
