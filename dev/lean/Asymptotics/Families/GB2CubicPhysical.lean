module

public import Asymptotics.Families.GB2CubicJointLaw
public import Asymptotics.Families.GB2Physical
import PaperLib.Probability.FunctionalLimit.ContinuousMapping
import Mathlib.Analysis.Calculus.DSlope
import Mathlib.Analysis.SpecialFunctions.Complex.Analytic

set_option linter.style.header false

/-! # Physical GB2 parameters at double Pareto truth

The limiting width is strictly positive almost surely, so the
reciprocal map gives a finite limiting power in cube-root units.
A divided difference of the exponential recovers the scale in its
original units. Both transformations retain the joint gain.

## Deviations

The reference log scale is e. The transformation is total even on
samples with zero width, whose probability tends to zero.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.GB2Cubic
open LeftGB2DoubleParetoDrift
open GB2Edge (Physical)
noncomputable section

def parameters (A B e : ℝ) (z : Triple × ℝ) : Physical :=
  (z.2⁻¹,A * z.1 1 * z.2,B * z.1 2 * z.2,exp (e + z.1 0))

def rescaled (e : ℝ) (n : ℕ) (p : Physical) : Physical :=
  (step n * p.1,p.2.1 / step n,p.2.2.1 / step n,sqrt (n : ℝ) * (p.2.2.2 - exp e))

def physicalLimit (A B e : ℝ) (y : Field × Triple) : Physical × ℝ :=
  let a := fittedLimit A B y
  ((a.2.1⁻¹,A * a.2.1,B * a.2.1,exp e * a.1 0),a.2.2)

private abbrev Input := (Triple × ℝ × ℝ) × ℝ

private def transform (A B e : ℝ) (x : Input) : Physical × ℝ :=
  let a := x.1.1
  let u := x.1.2.1
  ((u⁻¹,A * (1 + x.2 * a 1) * u,B * (1 + x.2 * a 2) * u,
    exp e * a 0 * dslope exp 0 (x.2 * a 0)),x.1.2.2)

private theorem slope_cont : Continuous (dslope exp 0) :=
  continuous_iff_continuousAt.mpr fun x ↦ ((analyticAt_rexp (x := x)).dslope 0).continuousAt

private theorem transform_meas (A B e : ℝ) : Measurable (transform A B e) := by
  have hm := slope_cont.measurable
  unfold transform
  fun_prop

private theorem transform_cont (A B e : ℝ) (x : Input) (hx : x.1.2.1 ≠ 0) :
    ContinuousAt (transform A B e) x := by
  have hc := slope_cont
  unfold transform
  fun_prop (disch := assumption)

private theorem transform_eq (A B e : ℝ) (n : ℕ) (z : Triple × ℝ) (g : ℝ) :
    transform A B e ((shift n z.1,z.2 / step n,g),(sqrt (n : ℝ))⁻¹) =
      (rescaled e n (parameters A B e z),g) := by
  by_cases hn : n = 0
  · have h : step 0 = 0 := by norm_num [step,Real.zero_rpow]
    simp [hn,transform,shift,h,rescaled]
  have hr : sqrt (n : ℝ) ≠ 0 := by positivity
  have hs (i : Fin 3) : (sqrt (n : ℝ))⁻¹ * shift n z.1 i = (z.1 - center) i := by
    simp [shift,inv_mul_cancel_left₀ hr]
  have hd : z.1 0 * dslope exp 0 (z.1 0) = exp (z.1 0) - 1 := by
    simpa using sub_smul_dslope exp 0 (z.1 0)
  simp only [transform,rescaled,parameters,hs,PiLp.sub_apply,
    show center 0 = 0 from rfl,show center 1 = 1 from rfl,show center 2 = 1 from rfl,
    sub_zero,inv_div,exp_add]
  refine Prod.ext (Prod.ext ?_ (Prod.ext ?_ (Prod.ext ?_ ?_))) rfl
  · simp [div_eq_mul_inv]
  · dsimp only; ring
  · dsimp only; ring
  · simp [shift,center]
    linear_combination exp e * sqrt (n : ℝ) * hd

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {A B : ℝ} {H : Measure Field} [IsProbabilityMeasure H]

theorem physical_law (e : ℝ) {s : IIDSample P (law A B)} {z : ℕ → Ω → Triple × ℝ}
    (hs : ∀ᵐ f ∂H, Solved f)
    (h : TendstoInDistribution (fitted s z) atTop (fittedLimit A B)
      (fun _ ↦ P) (H.prod (normal A B))) :
    TendstoInDistribution (fun n ω ↦ (rescaled e n (parameters A B e (z n ω)),
      contrastAt s n ω (z n ω).1 (z n ω).2)) atTop (physicalLimit A B e)
      (fun _ ↦ P) (H.prod (normal A B)) := by
  have ht : TendstoInMeasure P (fun n : ℕ ↦ fun _ ↦ (sqrt (n : ℝ))⁻¹) atTop (fun _ ↦ 0) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦
      tendsto_inv_atTop_zero.comp (Real.tendsto_sqrt_atTop.comp tendsto_natCast_atTop_atTop))
  have hj := h.prodMk_of_tendstoInMeasure_const _ _ _ ht (fun _ ↦ aemeasurable_const)
  have hc : ∀ᵐ y ∂H.prod (normal A B), ContinuousAt (transform A B e) (fittedLimit A B y,0) := by
    filter_upwards [Measure.quasiMeasurePreserving_fst.ae hs] with y hy
    exact transform_cont _ _ _ _ hy.width_pos.ne'
  apply (hj.comp_of_ae_continuousAt_eval (transform_meas A B e) hc).congr
  · exact fun n ↦ ae_of_all _ fun ω ↦ transform_eq _ _ _ _ _ _
  · exact ae_of_all _ fun y ↦ by
      simp [Function.comp,transform,physicalLimit,dslope_same,Real.deriv_exp]

end
end Asymptotics.GB2Cubic
end
