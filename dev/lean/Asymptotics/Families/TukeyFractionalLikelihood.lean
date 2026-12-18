module

public import Asymptotics.Families.TukeyFractionalWindows
public import Asymptotics.Families.TukeyShapeLAN
import all Asymptotics.Families.TukeyFractionalLocation
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian
import all Asymptotics.Endpoint.PowerBeta
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Two compensated Tukey edge factors and the regular shape score

For any finite list of endpoint and shape shifts, both support indicators,
both masked log contrasts and the common Gaussian score converge jointly.
Arbitrary ties between the shifts are allowed. Tests at additional shifts
can record clearance or bracket the sample extremes.

## Deviations

The sample statistic is the compensated edge approximation with the
fixed-endpoint shape quadratic. Identifying this statistic with the
physical likelihood up to vanishing error is a separate step.
-/

@[expose] public section
noncomputable section
open MeasureTheory ProbabilityTheory Filter Set Topology Real
open Asymptotics.Endpoint Asymptotics.Edge.Window
namespace Asymptotics.TukeyLambdaRegular.Fractional

attribute [local instance] poissonLaw_probability
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {l : ℝ} {ι : Type*} [Fintype ι]

abbrev Space := PoissonSpace × PoissonSpace × ℝ
abbrev Record (ι : Type*) := (ι → ℝ × ℝ) × (ι → ℝ × ℝ) × ℝ

def data (h0 : 0 < l) (h1 : l < 1) (s : IIDSample P (law (subuniformParam l)))
    (u v : ι → ℝ) (n : ℕ) (w : Ω) : Record ι :=
  (sampleRecord 1 (1/l) s u n w,
    sampleRecord 1 (1/l) (subuniformReflectedSample h0 h1 s) v n w,
    normalizedScore s (physicalFixedEndpointShapeScore l h0) n w)

def limit (l : ℝ) (u v : ι → ℝ) (w : Space) : Record ι :=
  (limitRecord (1/l) u w.1,limitRecord (1/l) v w.2.1,w.2.2)

omit [Fintype ι] in
theorem records_joint [Finite ι] (hl : 1 / 2 < l) (h1 : l < 1)
    (s : IIDSample P (law (subuniformParam l))) (u v : ι → ℝ) :
    let h0 : 0 < l := by linarith
    TendstoInDistribution (data h0 h1 s u v) atTop (limit l u v)
      (fun _ ↦ P) (experiment h0) := by
  let := Fintype.ofFinite ι
  intro h0
  let := boundedCap_probability h1 (subuniformParam_cap h0 h1)
  let a := 1/l
  have he := subuniform_edge_law h0 h1
  have ha : 1 < a := (lt_div_iff₀ h0).mpr (by linarith)
  have hb : a < 2 := (div_lt_iff₀ h0).mpr (by linarith)
  let t := subuniformReflectedSample h0 h1 s
  let H := normalizedScore s (physicalFixedEndpointShapeScore l h0)
  let A k n w : Record ι := (cutRecord 1 a s u k n w,cutRecord 1 a t v k n w,H n w)
  let B k (w : Space) : Record ι := (cutLimit a u k w.1,cutLimit a v k w.2.1,w.2.2)
  have hw k : TendstoInDistribution (A k) atTop (B k) (fun _ ↦ P) (experiment h0) := by
    have ht := marks_joint hl h1 s (2^k) (features_measurable u) (features_measurable v)
    have hc := (decode_cont a (2^k) u).prodMap
      ((decode_cont a (2^k) v).prodMap (continuous_id (X := ℝ)))
    exact ht.continuous_comp hc
  have hm n := (sample_measurable 1 a s u n).prodMk
    ((sample_measurable 1 a t v n).prodMk
      ((physicalFixedEndpointShapeScore_clt h0 h1 s).forall_aemeasurable n))
  have hx : Edge.WindowApprox P (data h0 h1 s u v) A :=
    (approx_record he.1 he.2 ha hb s u).pair ((approx_record he.1 he.2 ha hb t v).pair
      (Edge.WindowApprox.same P H))
  apply hx.transfer hm hw
  apply TendstoInMeasure.tendstoInDistribution _ (fun k ↦ (hw k).aemeasurable_limit)
  apply tendstoInMeasure_of_tendsto_ae
    (fun k ↦ (hw k).aemeasurable_limit.aestronglyMeasurable)
  unfold experiment
  filter_upwards [Measure.quasiMeasurePreserving_fst.ae (cut_tendsto ha hb u),
    Measure.quasiMeasurePreserving_snd.ae
      (Measure.quasiMeasurePreserving_fst.ae (cut_tendsto ha hb v))] with w hw1 hw2
  exact hw1.prodMk_nhds (hw2.prodMk_nhds (tendsto_const_nhds (x := w.2.2)))

def factor (h0 : 0 < l) (z : ι → ℝ) (x : Record ι) (i : ι) :=
  Edge.Window.ratio (x.1 i) * Edge.Window.ratio (x.2.1 i) *
    Real.exp (z i*x.2.2 - MovingShape.info l h0*(z i)^2/2)

omit [Fintype ι] in
theorem factor_cont (h0 : 0 < l) (z : ι → ℝ) : Continuous (factor h0 z) := by
  unfold factor Edge.Window.ratio
  fun_prop

omit [Fintype ι] [IsProbabilityMeasure P] in
open Classical in
theorem factor_eq (h0 : 0 < l) (h1 : l < 1) (s : IIDSample P (law (subuniformParam l)))
    (u v z : ι → ℝ) (n : ℕ) (w : Ω) (i : ι) :
    let r := Edge.scale 1 (1/l) n
    let t := subuniformReflectedSample h0 h1 s
    let ok := Edge.feasible r n (fun j ↦ s.obs j w) (u i) ∧
      Edge.feasible r n (fun j ↦ 2-s.obs j w) (v i)
    factor h0 z (data h0 h1 s u v n w) i =
      if ok then Real.exp (sampleLog 1 (1/l) s (u i) n w +
        sampleLog 1 (1/l) t (v i) n w + MovingShape.shapeQuadratic h0 s n w (z i)) else 0 := by
  classical
  intro r t ok
  have ho : ok = (Edge.feasible r n (fun j ↦ s.obs j w) (u i) ∧
      Edge.feasible r n (fun j ↦ t.obs j w) (v i)) := rfl
  simp only [ho]
  unfold factor data
  simp only [sample_eq]
  by_cases hu : Edge.feasible r n (fun j ↦ s.obs j w) (u i) <;>
    by_cases hv : Edge.feasible r n (fun j ↦ t.obs j w) (v i) <;>
    simp only [r,t,one_div] at hu hv ⊢ <;>
    simp [hu,hv,Edge.Window.ratio,MovingShape.shapeQuadratic,Real.exp_add]

omit [Fintype ι] in
/-- Joint likelihood ratios for the compensated approximation.
Both endpoint processes are independent of the one regular shape score. -/
theorem joint_likelihood [Finite ι] (hl : 1 / 2 < l) (h1 : l < 1)
    (s : IIDSample P (law (subuniformParam l))) (u v z : ι → ℝ) :
    let h0 : 0 < l := by linarith
    TendstoInDistribution (fun n w ↦ factor h0 z (data h0 h1 s u v n w)) atTop
      (fun w : Space ↦ fun i ↦ poissonLikelihoodLimit (1/l) w.1 (u i) *
        poissonLikelihoodLimit (1/l) w.2.1 (v i) *
        Real.exp (z i*w.2.2 - MovingShape.info l h0*(z i)^2/2))
      (fun _ ↦ P) (experiment h0) := by
  let := Fintype.ofFinite ι
  intro h0
  have heq : factor h0 z ∘ limit l u v = fun w : Space ↦ fun i ↦
      poissonLikelihoodLimit (1/l) w.1 (u i) * poissonLikelihoodLimit (1/l) w.2.1 (v i) *
        Real.exp (z i*w.2.2 - MovingShape.info l h0*(z i)^2/2) := by
    funext w i
    simp only [Function.comp_apply,factor,limit,ratio_limit]
  rw [← heq]
  exact (records_joint hl h1 s u v).continuous_comp (factor_cont h0 z)

end Asymptotics.TukeyLambdaRegular.Fractional
