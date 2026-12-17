module

public import Asymptotics.Families.NIGSideExpansion
public import Asymptotics.Families.NIGSideOptimum
public import Asymptotics.Families.NIGSideJoint
import Mathlib.Tactic

set_option linter.style.header false

/-! # Joint statistics at a skew-Cauchy truth

The report includes both fits, the physical gap, the fitted exponent and
the doubled likelihood gains over the refitted side and over the truth.

## Deviations

The data are centered and oriented. The totalized Bessel integral gives
measurable expressions even for arbitrary fallback parameters. The
limiting report is continuous at positive values of the Lévy total.
-/

@[expose] public section
open Real Set MeasureTheory
open UnivariateML.NIG2Escape UnivariateML.NIGBessel UnivariateML.NIGCollapse
open UnivariateML.NIGExponent
namespace Asymptotics.NIGSide
open NIGDistinctEscape (nigLog observationDensity)

noncomputable section

abbrev Report := (ℝ × V) × V × V × ℝ × ℝ × ℝ × ℝ

variable {p : V} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

def report (s : IIDSample P (law p)) (f b : ℕ → Ω → Param) (n : ℕ) (ω : Ω) : Report :=
  ((sumStat s (n,ω), Z s (n,ω)), regular p n (f n ω), regular p n (b n ω),
    (n:ℝ)^2 * ((f n ω).1 - |(f n ω).2.1|),
    n * (f n ω).2.2.1 * sqrt ((f n ω).1^2 - (f n ω).2.1^2),
    2 * (gain s (n,ω) (f n ω) - gain s (n,ω) (b n ω)), 2 * gain s (n,ω) (f n ω))

def result (hp : p ∈ domain) (U : Submodule ℝ V) (x : ℝ × V) : Report :=
  (x, best (curvature hp) U x.2, best (curvature hp) U x.2, H p / (2 * x.1^2),
    H p / x.1, H p / x.1, H p / x.1 - 2 * Face.criterion (J p) x.2 (best (curvature hp) U x.2))

private theorem log_measurable : Measurable (fun z : ℝ × Param ↦ nigLog z.1 z.2) := by
  have hs : Measurable UnivariateML.NIGBessel.scaled := by
    have hc : Continuous (fun z : ℝ × ℝ ↦ exp (-z.2) * sqrt (z.2 * (z.2 + 2*z.1))) := by
      fun_prop
    exact (hc.stronglyMeasurable.integral_prod_right' (ν := volume.restrict (Ioi 0))).measurable
  unfold nigLog observationDensity density prefactor exponent q
  fun_prop

private theorem gain_aemeasurable (s : IIDSample P (law p)) (n : ℕ)
    {u : Ω → Param} (hu : Measurable u) :
    AEMeasurable (fun ω ↦ gain s (n,ω) (u ω)) P := by
  have he {v : Ω → Param} (hv : Measurable v) :
      AEMeasurable (fun ω ↦ sampleLogLikelihood s nigLog n ω (v ω)) P := by
    apply Finset.aemeasurable_fun_sum
    intro i _
    exact log_measurable.comp_aemeasurable ((s.law i).aemeasurable.prodMk hv.aemeasurable)
  exact (he hu).sub (he (v := fun _ ↦ point p 0) measurable_const)

theorem report_aemeasurable (hp : p ∈ domain) (s : IIDSample P (law p))
    {f b : ℕ → Ω → Param} (hf : ∀ n, Measurable (f n)) (hb : ∀ n, Measurable (b n)) (n : ℕ) :
    AEMeasurable (report s f b n) P := by
  have hS : AEMeasurable (fun ω ↦ sumStat s (n,ω)) P :=
    ((Finset.range n).aemeasurable_fun_sum
      (f := s.obs) (fun i _ ↦ (s.law i).aemeasurable)).const_mul (((n:ℝ)^2)⁻¹)
  have hZ : AEMeasurable (fun ω ↦ Z s (n,ω)) P := by
    unfold Z normalizedScore
    exact (Finset.aemeasurable_fun_sum (Finset.range n) (f := fun i ω ↦ score (s.obs i ω) p)
      (fun i _ ↦ (scoreMoments hp).measurable_score.comp_aemeasurable
        (s.law i).aemeasurable)).const_smul (√(n:ℝ))⁻¹
  have hr : Measurable (regular p n) := by
    have hc := base_continuous.measurable
    unfold regular
    fun_prop
  have h₁ := gain_aemeasurable s n (hf n)
  have h₂ := gain_aemeasurable s n (hb n)
  refine (hS.prodMk hZ).prodMk (((hr.comp (hf n)).aemeasurable).prodMk
    (((hr.comp (hb n)).aemeasurable).prodMk (AEMeasurable.prodMk ?_ (AEMeasurable.prodMk ?_
      (((h₁.sub h₂).const_mul 2).prodMk (h₁.const_mul 2))))))
  · exact (show Measurable (fun ω ↦ (n:ℝ)^2 * ((f n ω).1 - |(f n ω).2.1|)) by
      fun_prop).aemeasurable
  · exact (show Measurable (fun ω ↦ n * (f n ω).2.2.1 * sqrt ((f n ω).1^2 - (f n ω).2.1^2))
      by fun_prop).aemeasurable

theorem result_measurable (hp : p ∈ domain) (U : Submodule ℝ V) :
    Measurable (result hp U) := by
  have hb := (best_continuous (curvature hp) U).measurable
  unfold result Face.criterion
  fun_prop

theorem result_continuousAt (hp : p ∈ domain) (U : Submodule ℝ V) {x : ℝ × V}
    (hx : 0 < x.1) : ContinuousAt (result hp U) x := by
  have hb := best_continuous (curvature hp) U
  unfold result Face.criterion
  fun_prop (disch := positivity)

end
end Asymptotics.NIGSide
