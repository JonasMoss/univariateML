module
public import Asymptotics.Families.GedFixedShapeJoint
import all Asymptotics.Families.GedCuspCoordinates
import all Asymptotics.Families.GedCuspL2

set_option linter.style.header false

/-! # GED location with fixed width as a line in the common-rate chart

## Deviations

The shape is fixed in (1/2, 1]. Both the kernel and reported versions
assume an ordinary maximizer with probability tending to one.
-/
public section
open Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace Matrix Real
namespace Asymptotics.GedSubunit

local notation "U" => EuclideanSpace ℝ (Fin 1)
local notation "V" => EuclideanSpace ℝ (Fin 2)
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem location_mle_limit {p : Parameter} (hp : p∈domain) (hv : 1/2<p.2.2) (hv1 : p.2.2≤1)
    (sample : IIDSample P (law p)) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample (criterion p) univ m) :
    Consistent P m.estimate (Held.scalar p.1) ∧
      Efficient P m.estimate (Held.scalar p.1) (info p) := by
  let t : InteriorPoint U := ⟨univ,isOpen_univ,Held.scalar p.1,mem_univ _⟩
  let b : V := WithLp.toLp 2 ![0,1]
  let f : U → V := fun u ↦ b + Held.coordinate 0 u
  have coords (u : U) : f u 0 = u 0 ∧ f u 1 = 1 := by
    simp [f,b,Held.coordinate,Held.line_apply]
  have hf : Continuous f := continuous_const.add (Held.coordinate 0).continuous
  have hi : Held.information (Held.coordinate 0) (jointInfo p) = info p := by
    rw [Held.coordinate_information]
    ext i j
    fin_cases i
    fin_cases j
    rfl
  rw [← hi]
  refine tied_mle_limit hp hv hv1 sample t f (fun u ↦ Held.scalar (u 0)) (Held.coordinate 0)
    hf.measurable ?_ ?_ ?_ ?_ ((Held.coordinate 0).hasFDerivAt.const_add b)
    (Held.coordinate_isometry 0).injective ?_ m hm
  · intro u _
    change 0 < f u 1
    rw [(coords u).2]
    exact one_pos
  · ext i
    fin_cases i
    · exact (coords t.truth).1
    · exact (coords t.truth).2
  · intro u _
    rw [(coords u).1,Held.scalar_coord]
  · apply Continuous.continuousAt
    unfold Held.scalar
    fun_prop
  · intro u _ x
    simp [jointCriterion,criterion,(coords u).1,(coords u).2,powerLoss,logDensity,Ged.logDensity]

/-- The fixed reported standard deviation uses the actual positive-shape
conversion, not the clamped chart for free shape. -/
@[expose] noncomputable def heldReportedParam (μ σ v : ℝ) : Parameter :=
  (μ,σ/UnivariateML.Ged.sdFactor v,v)

theorem heldReportedParam_mem {μ σ v : ℝ} (hσ : 0<σ) (hv : 0<v) :
    heldReportedParam μ σ v∈domain := by
  have hf : 0<UnivariateML.Ged.sdFactor v := by
    unfold UnivariateML.Ged.sdFactor
    exact sqrt_pos_of_pos (div_pos (Gamma_pos_of_pos (div_pos (by norm_num) hv))
      (Gamma_pos_of_pos (one_div_pos.mpr hv)))
  exact ⟨div_pos hσ hf,hv⟩

theorem held_reported_finLogLikelihood_eq {μ σ v : ℝ} (hσ : 0<σ) (hv : 0<v)
    {n : ℕ} (x : Fin n → ℝ) (q : U) :
    finLogLikelihood (criterion (heldReportedParam μ σ v)) x q =
      UnivariateML.Ged.logLik v x (q 0,σ) := by
  have hp := heldReportedParam_mem (μ := μ) hσ hv
  change finLogLikelihood Ged.logDensity x (q 0,σ/UnivariateML.Ged.sdFactor v,v) = _
  rw [Ged.finLogLikelihood_eq]
  change UnivariateML.TwoPieceGED.kernelLogLik v x (q 0) (σ/UnivariateML.Ged.sdFactor v) = _
  have hb : 0<σ/UnivariateML.Ged.sdFactor v := hp.1
  rw [UnivariateML.TwoPieceGED.kernelLogLik_eq hv hb]
  have hf : 0<UnivariateML.Ged.sdFactor v := by
    unfold UnivariateML.Ged.sdFactor
    exact sqrt_pos_of_pos (div_pos (Gamma_pos_of_pos (div_pos (by norm_num) hv))
      (Gamma_pos_of_pos (one_div_pos.mpr hv)))
  simp [hf.ne']

theorem held_reported_mle_limit {μ σ v : ℝ} (hσ : 0<σ) (hv : 1/2<v) (hv1 : v≤1)
    (sample : IIDSample P (law (heldReportedParam μ σ v))) (m : EstimatorSequence Ω U)
    (hm : MaximizesInProbability sample (criterion (heldReportedParam μ σ v)) univ m) :
    Consistent P m.estimate (Held.scalar μ) ∧
      Efficient P m.estimate (Held.scalar μ)
        (!![(v/(σ/UnivariateML.Ged.sdFactor v))^2*Gamma ((2*v-1)/v)/Gamma (1/v)]) :=
  location_mle_limit (heldReportedParam_mem hσ (by linarith)) hv hv1 sample m hm

end Asymptotics.GedSubunit
end
