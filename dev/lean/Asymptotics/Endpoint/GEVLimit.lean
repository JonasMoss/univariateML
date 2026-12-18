module

public import Asymptotics.Endpoint.GEVNuisance

public import Asymptotics.Edge.General
public import Asymptotics.Endpoint.GPDJointLimit
public import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Edge.General
public import Asymptotics.Confine.Basic
import Asymptotics.Monotone.Crossings
import Asymptotics.Local.Uniform
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Threshold.JumpJoint
import Mathlib.Analysis.SpecialFunctions.Pow.Deriv
import Mathlib.MeasureTheory.Measure.Real
import Mathlib.MeasureTheory.Integral.Gamma
import Mathlib.Analysis.Convex.SpecificFunctions.Basic
public import Asymptotics.LogLocScale.Weibull
import all Asymptotics.LogLocScale.Weibull
import all Asymptotics.LocScale.Gumbel
import Mathlib.MeasureTheory.SpecificCodomains.WithLp
import Mathlib.MeasureTheory.Function.SpecialFunctions.Inner
import Mathlib.Analysis.SpecialFunctions.Trigonometric.DerivHyp
import Mathlib.Analysis.Convex.Deriv
import Mathlib.MeasureTheory.Function.JacobianOneDim
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import all UnivariateML.Family.JoinsGEV
import all UnivariateML.Family.EVGEV

set_option linter.style.header false

public section

open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open scoped ENNReal NNReal Matrix

namespace Asymptotics.Endpoint.GEV

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem oracle_exists {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) :
    ∃ b v, EndpointOracle s b ∧ NuisanceOracle s v := by
  obtain ⟨b,hb⟩ := endpointOracle_exists ha h1 s
  obtain ⟨v,hv⟩ := nuisanceOracle_exists ha h1 s
  exact ⟨b,v,hb,hv⟩

theorem oracle_joint {a α : ℝ} (ha : 0 < a) (h1 : 1 < α) (h2 : α < 2)
    (s : IIDSample P (distanceLaw a α)) (b : EstimatorSequence Ω ℝ)
    (v : EstimatorSequence Ω (ℝ × ℝ)) (hb : EndpointOracle s b) (hv : NuisanceOracle s v) :
    let := poissonLaw_probability α
    TendstoInDistribution (oracleError (a := a) (α := α) b v)
      atTop (fun z : PoissonSpace × Nuisance ↦ (poissonRoot α z.1,z.2))
      (fun _ ↦ P) ((poissonLaw α).prod (multivariateGaussian 0 (information a α)⁻¹)) := by
  let := poissonLaw_probability α
  let Q := multivariateGaussian (0:Nuisance) (information a α)⁻¹
  let F := (poissonLaw α).map (poissonRoot α)
  let : IsProbabilityMeasure F :=
    (Measure.isProbabilityMeasure_map_iff (measurable_poissonRoot α).aemeasurable).mpr inferInstance
  have h := endpoint_score_joint ha h1 h2 s b hb
  have he := nuisance_oracle_linearization ha h1 s v hv
  have he' : TendstoInMeasure P (fun n ω ↦ (oracleError (a := a) (α := α) b v n ω) -
      (Edge.scale (coefficient a α) α n*b.estimate n ω,
        Matrix.toEuclideanCLM (𝕜 := ℝ) (information a α)⁻¹
          (normalizedScore s (nuisanceScore a α) n ω))) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm] at he ⊢
    intro ε hε
    convert he ε hε using 1
    funext n
    congr 1
    ext ω
    simp [oracleError,Prod.norm_def,Prod.mk_sub_mk,sub_zero,sub_self,norm_nonneg]
  have hm (n : ℕ) : AEMeasurable (oracleError (a := a) (α := α) b v n) P := by
    unfold oracleError nuisance
    have hb' := b.measurable_estimate n
    have hv' := v.measurable_estimate n
    exact (by fun_prop : Measurable _).aemeasurable
  have hj := limit_of_sub_tendstoInMeasure h hm he'
  refine ⟨hj.forall_aemeasurable,((measurable_poissonRoot α).comp measurable_fst).prodMk
    measurable_snd |>.aemeasurable,?_⟩
  have hmap : (F.prod Q).map id = ((poissonLaw α).prod Q).map (Prod.map (poissonRoot α) id) := by
    rw [Measure.map_id,← Measure.map_prod_map (poissonLaw α) Q (measurable_poissonRoot α) measurable_id,
      Measure.map_id]
  have hmap' : (⟨(F.prod Q).map id,inferInstance⟩ : ProbabilityMeasure (ℝ × Nuisance)) =
      ⟨((poissonLaw α).prod Q).map (Prod.map (poissonRoot α) id),inferInstance⟩ := Subtype.ext hmap
  exact hmap' ▸ hj.tendsto


end Asymptotics.Endpoint.GEV

end
