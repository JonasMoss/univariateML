module

public import Asymptotics.Families.BurrHeldWeibullFace
public import UnivariateML.Family.Lomax
import Mathlib.Tactic.FieldSimp
import Mathlib.Tactic.Ring

set_option linter.style.header false

@[expose] public section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open scoped ENNReal Matrix

namespace Asymptotics.LomaxExponentialFace
noncomputable section
open GammaFace BurrHeldWeibullFace
local notation "V" => GammaFace.Parameter
local notation "op" => Matrix.toEuclideanCLM (𝕜:=ℝ)

/-- On the closure chart, coordinate 2 is inverse limiting rate and
coordinate 3 is inverse shape. Observations are logged. -/
def logDensity (y : ℝ) (w : V) : ℝ := GammaFace.logDensity y w - y

theorem interior_eq {w : V} (hw : w ∈ alternative) (ht : 0 < w 3) (y : ℝ) :
    logDensity y w = UnivariateML.Lomax.logDensity (w 3)⁻¹ (w 3/w 2) (exp y) := by
  rw [logDensity, ← paretoII_seam_eq hw 0 y, paretoII_seamLogDensity, ite_eq_right ht.ne']
  unfold UnivariateML.Transfer.ParetoII.logDensity UnivariateML.Lomax.logDensity
  have h2 : 0 < w 2 := hw.1.1.1.2.2
  rw [zero_add, sub_zero, log_div h2.ne' ht.ne', log_div ht.ne' h2.ne']
  have h : exp y / (w 2 / w 3) = w 3 / w 2 * exp y := by field_simp
  rw [h]
  ring

theorem face_eq {w : V} (hw : w ∈ null) (y : ℝ) :
    logDensity y w = UnivariateML.Lomax.expLogDensity (w 2)⁻¹ (exp y) := by
  rw [logDensity, ← paretoII_seam_eq hw.1 0 y, paretoII_seamLogDensity, ite_eq_left (show w 3 = 0 from hw.2)]
  unfold UnivariateML.Lomax.expLogDensity
  rw [log_inv]
  ring

theorem covers {k r : ℝ} (hk : 0 < k) (hr : 0 < r) :
    ∃ w ∈ alternative, 0 < w 3 ∧ (w 3)⁻¹ = k ∧ w 3/w 2 = r := by
  let w : V := WithLp.toLp 2 ![1,1,(k*r)⁻¹,k⁻¹]
  refine ⟨w,⟨⟨⟨⟨one_pos,one_pos,inv_pos.mpr (mul_pos hk hr)⟩,(inv_pos.mpr hk).le⟩,rfl⟩,rfl⟩,
    inv_pos.mpr hk,inv_inv _,?_⟩
  change k⁻¹/(k*r)⁻¹ = r
  field_simp

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem mle_limit {m : ℝ}
    (sample : IIDSample P (TrGamma.law (BetaPrime.faceParam 1 m)))
    (est : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity alternative est) :
    let p := BetaPrime.faceParam 1 m
    let b := Face.argmax (C := Face.tangent alternative (truth p)) isClosed_closure
      (Face.zero_mem_tangent _ _ (betaHeldTruth_mem (m := m) one_pos))
      (positiveInformation (BetaPrime.faceParam_mem (m := m) one_pos))
    Consistent P est.estimate (truth p) ∧
    TendstoInDistribution (rootNError est.estimate (truth p)) atTop
      (b ∘ (op (information p) : V → V)) (fun _ ↦ P)
      (multivariateGaussian 0 (information p)⁻¹) :=
  BurrHeldWeibullFace.mle_limit sample est
    (maximizes_sub_data sample est (fun _ _ _ ↦ rfl) hm)

theorem profile_lr {m : ℝ}
    (sample : IIDSample P (TrGamma.law (BetaPrime.faceParam 1 m)))
    (est f : EstimatorSequence Ω V)
    (hm : MaximizesInProbability sample logDensity alternative est)
    (hf : MaximizesInProbability sample logDensity null f) :
    TendstoInDistribution
      (fun n ω ↦ 2*(sampleLogLikelihood sample logDensity n ω (est.estimate n ω) -
        sampleLogLikelihood sample logDensity n ω (f.estimate n ω)))
      atTop id (fun _ ↦ P) chiBarLaw := by
  have h := BurrHeldWeibullFace.profile_lr sample est f
    (maximizes_sub_data sample est (fun _ _ _ ↦ rfl) hm)
    (maximizes_sub_data sample f (fun _ _ _ ↦ rfl) hf)
  refine h.congr (fun n ↦ ae_of_all _ fun ω ↦ ?_) (ae_of_all _ fun _ ↦ rfl)
  simp only [sampleLogLikelihood,logDensity,Finset.sum_sub_distrib]
  ring

end
end Asymptotics.LomaxExponentialFace
end
