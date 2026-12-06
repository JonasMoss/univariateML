module

public import Asymptotics.Families.LocalRootConcave
public import Asymptotics.Families.GB2HeldBetaShapes
public import UnivariateML.Family.GBTFellerPareto
import Mathlib.Analysis.Calculus.FDeriv.WithLp

set_option linter.style.header false

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real Matrix

namespace Asymptotics.FellerParetoFixedShapesLocal
open GB2.HeldBetaShapes

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "pr" => PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

noncomputable section

/-- Inverse-scale chart q=(power,power*log(scale)); reported result
is ordered (shape2, scale). -/
def report (q : V) : V := WithLp.toLp 2 ![q 0,exp (q 1/q 0)]

def jacobian (q : V) : Matrix (Fin 2) (Fin 2) ℝ :=
  !![1,0; -exp (q 1/q 0)*q 1/(q 0)^2, exp (q 1/q 0)/q 0]

theorem measurable_report : Measurable report := by
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · exact (PiLp.continuous_apply 2 _ 0).measurable
  · exact Real.measurable_exp.comp ((PiLp.continuous_apply 2 _ 1).measurable.div
      (PiLp.continuous_apply 2 _ 0).measurable)

theorem jacobian_unit {q : V} (hq : q ∈ LocScale.sourceDomain) : IsUnit (jacobian q) := by
  rw [Matrix.isUnit_iff_isUnit_det, jacobian, Matrix.det_fin_two_of, one_mul, zero_mul, sub_zero,
    isUnit_iff_ne_zero]
  exact (div_pos (exp_pos _) hq).ne'

theorem derivative_report {q : V} (hq : q ∈ LocScale.sourceDomain) :
    HasFDerivAt report (op (jacobian q)) q := by
  rw [← hasFDerivWithinAt_univ, hasFDerivWithinAt_piLp]
  have h : 0 < q 0 := hq
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    change HasFDerivAt (fun z : V ↦ z 0) ((pr 0).comp (op (jacobian q))) q
    convert (pr 0).hasFDerivAt (x := q) using 1
    · rfl
    · ext z
      change (op (jacobian q) z) 0 = z 0
      rw [show (op (jacobian q) z) 0 = (jacobian q *ᵥ z.ofLp) 0 from
        congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
      simp [Matrix.mulVec,dotProduct,Fin.sum_univ_two,jacobian]
  · apply HasFDerivAt.hasFDerivWithinAt
    change HasFDerivAt (fun z : V ↦ exp (z 1/z 0)) ((pr 1).comp (op (jacobian q))) q
    simp only [div_eq_mul_inv]
    have hi := (hasDerivAt_inv h.ne').comp_hasFDerivAt q ((pr 0).hasFDerivAt (x := q))
    have hd := (((pr 1).hasFDerivAt (x := q)).mul hi).exp
    convert hd using 1
    · rfl
    · ext z
      change (op (jacobian q) z) 1 = _
      rw [show (op (jacobian q) z) 1 = (jacobian q *ᵥ z.ofLp) 1 from
        congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
      simp [Matrix.mulVec,dotProduct,Fin.sum_univ_two,jacobian]
      ring

theorem logDensity_eq (p r y : ℝ) {q : V} (hq : q ∈ LocScale.sourceDomain) :
    LocScale.sourceLogDensity (GB2.HeldBetaShapes.loss p r) y q =
      GB2LogLaw.logDensity (log ((report q) 1)) ((report q) 0) p r y := by
  simp only [LocScale.sourceLogDensity,GB2.HeldBetaShapes.loss_eq,GB2LogLaw.logDensity_eq]
  change log (q 0) - (UnivariateML.Beta.logBeta (p,r) - p*(q 0*y-q 1) +
    (p+r)*log (1+exp (q 0*y-q 1))) =
      log (q 0) - UnivariateML.Beta.logBeta (p,r) + p*(q 0*(y-log (exp (q 1/q 0)))) -
        (p+r)*log (1+exp (q 0*(y-log (exp (q 1/q 0)))))
  rw [log_exp]
  have he : q 0*(y-q 1/q 0) = q 0*y-q 1 := by
    field_simp [(show 0 < q 0 from hq).ne']
  rw [he]
  ring

theorem law_eq (p r : ℝ) {t : V} (ht : t ∈ LocScale.domain) :
    LocScale.law (GB2.HeldBetaShapes.loss p r) t =
      GB2LogLaw.law (log ((report (LocScale.toSource t)) 1))
        ((report (LocScale.toSource t)) 0) p r := by
  unfold LocScale.law GB2LogLaw.law
  congr 1
  funext y
  have hq := LocScale.toSource_mapsTo ht
  have h := LocScale.likelihood_eq (GB2.HeldBetaShapes.loss p r) y hq
  rw [LocScale.toLocationScale_toSource ht] at h
  rw [← h,logDensity_eq p r y hq]

theorem log_excess_identity {n : ℕ} {x : Fin n → ℝ} {μ : ℝ}
    (hx : ∀ i, μ < x i) (p r : ℝ) {q : V} (hq : q ∈ LocScale.sourceDomain) :
    UnivariateML.ShapeFacesFellerPareto.logLikelihood x μ ((report q) 0) ((report q) 1) (p,r)
      + ∑ i, log (x i - μ) =
      ∑ i, LocScale.sourceLogDensity (GB2.HeldBetaShapes.loss p r) (log (x i - μ)) q := by
  have hs : 0 < (report q) 1 := exp_pos _
  rw [UnivariateML.GBTFellerPareto.logLik_positive_excess hx hs]
  rw [UnivariateML.GBTGB2.logLik_log_chart (fun i ↦ sub_pos.mpr (hx i)) hs]
  exact Finset.sum_congr rfl (fun i _ ↦ (logDensity_eq p r _ hq).symm)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- With both beta shapes and the threshold held, maximize on a compact
convex neighbourhood in inverse-scale coordinates and report shape2 and
physical scale. The information is the inverse-Jacobian congruence. -/
theorem compact_limit {p r : ℝ} (hp : 0 < p) (hr : 0 < r)
    {t : V} (ht : t ∈ LocScale.domain)
    (s : IIDSample P (LocScale.law (GB2.HeldBetaShapes.loss p r) t))
    {K : Set V} (hK : Convex ℝ K) (hKD : K ⊆ LocScale.sourceDomain)
    (hKtruth : LocScale.toSource t ∈ interior K)
    (m : EstimatorSequence Ω V)
    (hm : MaximizesInProbability s (LocScale.sourceLogDensity (GB2.HeldBetaShapes.loss p r)) K m) :
    Consistent P (fun n ↦ report ∘ m.estimate n) (report (LocScale.toSource t)) ∧
      Efficient P (fun n ↦ report ∘ m.estimate n) (report (LocScale.toSource t))
        (Reparam.targetInformation (jacobian (LocScale.toSource t))
          (LocScale.sourceInformation (GB2.HeldBetaShapes.loss p r) t)) := by
  let := LocScale.isProbabilityMeasure_law ht (contDiff_loss p r).continuous
    (base_integrable hp hr) (base_integral hp hr)
  have h := LocScale.scoreMoments_and_curvature (contDiff_loss p r) ht
    (weighted_integrable hp hr) (fun z ↦ (second_bounds hp hr z).1.le)
    (second_bounds hp hr 0).1
  have hrem := LocScale.remainderMoments_of_bounded_second_deriv (contDiff_loss p r) ht
    (fun z ↦ by rw [abs_of_pos (second_bounds hp hr z).1]; exact (second_bounds hp hr z).2)
    (LocScale.affine_sq_memLp_of_fourth_moment ht (contDiff_loss p r).continuous
      (base_pow_integrable hp hr 4)) h.2
  have hreg := LocScale.regular ht (GB2.HeldBetaShapes.convex_loss hp hr).convexOn s h.1 hrem
  have he := (LocalRootConcave.efficient_compact_limit hreg hK hKD hKtruth m hm).2.2
  have hq := LocScale.toSource_mapsTo ht
  have hreport := Reparam.efficient_map (derivative_report hq) measurable_report (jacobian_unit hq) he
  let mr : EstimatorSequence Ω V :=
    ⟨fun n ↦ report ∘ m.estimate n, fun n ↦ measurable_report.comp (m.measurable_estimate n)⟩
  exact ⟨consistent_of_rootN_limit (m := mr) hreport.2,hreport⟩

end
end Asymptotics.FellerParetoFixedShapesLocal
end
