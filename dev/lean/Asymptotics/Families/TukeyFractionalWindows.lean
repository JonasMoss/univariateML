module

public import Asymptotics.Edge.FractionalLikelihood
public import Asymptotics.Families.TukeyJointProcess
public import Asymptotics.Families.TukeyFractionalLocation
import all Asymptotics.Families.TukeyFractionalLocation
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Edge.General
import Asymptotics.Endpoint.GPDJointLimit
import Asymptotics.Endpoint.PowerBetaGaussian
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Both fractional Tukey windows and the Gaussian shape score

Apply inverse-distance separation to finite-valued marks, then
approximate any measurable marks on both windows. This step keeps
the actual Poisson configurations in the limit probability space.

## Deviations

The windows here stay fixed. Distances are measured in units of
the true radius, with normalized observations in (0,2).
-/

@[expose] public section
noncomputable section
open MeasureTheory ProbabilityTheory Filter Set Topology Real
open Asymptotics.Endpoint Asymptotics.Edge.Window
namespace Asymptotics.TukeyLambdaRegular.Fractional

attribute [local instance] poissonLaw_probability
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {l : ℝ} {ι : Type*} [Fintype ι]

open Edge.Joint

def shapeLaw (hl : 0 < l) :=
  gaussianReal 0 Var[physicalFixedEndpointShapeScore l hl;law (subuniformParam l)].toNNReal

def experiment (hl : 0 < l) :=
  (poissonLaw (1/l)).prod ((poissonLaw (1/l)).prod (shapeLaw hl))

instance shape_probability (hl : 0 < l) : IsProbabilityMeasure (shapeLaw hl) := by
  unfold shapeLaw
  infer_instance

instance experiment_probability (hl : 0 < l) : IsProbabilityMeasure (experiment hl) := by
  unfold experiment shapeLaw
  infer_instance

def row (l : ℝ) (M : ℕ) (f : ℝ → ι → ℝ) (n : ℕ) (x : ℝ) :=
  (Ioc (0 : ℝ) M).indicator f (Edge.scale 1 (1/l) n*x)

omit [Fintype ι] in
theorem row_measurable (l : ℝ) (M : ℕ) {f : ℝ → ι → ℝ} (hf : Measurable f) (n : ℕ) :
    Measurable (row l M f n) :=
  (hf.indicator measurableSet_Ioc).comp (measurable_const.mul measurable_id)

theorem speed (hl : 1 / 2 < l) (K : ℝ) :
    Tendsto (fun n : ℕ ↦ √(n : ℝ) * |K / Edge.scale 1 (1/l) n|) atTop (𝓝 0) := by
  have ht := ((tendsto_rpow_neg_atTop (show 0 < l - 1/2 by linarith)).comp
    tendsto_natCast_atTop_atTop).const_mul |K|
  rw [mul_zero] at ht
  apply ht.congr'
  filter_upwards [eventually_gt_atTop 0] with n hn
  have hp : 0 < (n : ℝ) := by exact_mod_cast hn
  simp only [Function.comp_apply,Edge.scale,one_mul,one_div,inv_inv,abs_div,
    abs_of_pos (Real.rpow_pos_of_pos hp l),Real.sqrt_eq_rpow,neg_sub]
  rw [Real.rpow_sub hp]
  ring

theorem envelope (l : ℝ) (M : ℕ) (f : SimpleFunc ℝ (ι → ℝ)) :
    ∃ K : ℝ, ∀ n x, 0 < x → ‖row l M f n x‖ ≤ |K / Edge.scale 1 (1/l) n| * |x⁻¹| := by
  obtain ⟨B,hB⟩ := (f.finite_range.image norm).bddAbove
  refine ⟨B*M,?_⟩
  intro n x hx
  let r := Edge.scale 1 (1/l) n
  by_cases hm : r*x ∈ Ioc (0 : ℝ) M
  · have hr : 0 < r := pos_of_mul_pos_left hm.1 hx.le
    have hb : ‖f (r*x)‖ ≤ B := hB (mem_image_of_mem _ (mem_range_self _))
    have hb' := (norm_nonneg _).trans hb
    unfold row
    rw [indicator_of_mem hm,abs_div,abs_of_pos hr,
      abs_of_nonneg (mul_nonneg hb' (Nat.cast_nonneg _)),
      abs_of_pos (inv_pos.mpr hx),← div_eq_mul_inv,div_div]
    exact hb.trans ((le_div_iff₀ hm.1).mpr (mul_le_mul_of_nonneg_left hm.2 hb'))
  · unfold row
    rw [indicator_of_notMem hm,norm_zero]
    positivity

omit [IsProbabilityMeasure P] in
theorem row_eq (s : IIDSample P (law (subuniformParam l))) (M : ℕ) (f : ℝ → ι → ℝ) :
    rows s (row l M f) = observed 1 (1/l) s M f := by
  funext n w i
  unfold rows observed Edge.Window.sampleWindowSum
  rw [Finset.sum_apply]
  apply Finset.sum_congr rfl
  intro j _
  by_cases h : Edge.scale 1 (1/l) n*s.obs j w ∈ Ioc (0 : ℝ) M <;>
    simp only [row,Edge.Window.sampleDistance,indicator_of_mem,indicator_of_notMem,h,
      not_false_eq_true,Pi.zero_apply]

theorem row_law (hl : 1 / 2 < l) (h1 : l < 1) (s : IIDSample P (law (subuniformParam l)))
    (M : ℕ) {f : ℝ → ι → ℝ} (hf : Measurable f)
    [IsProbabilityMeasure ((poissonLaw (1 / l)).map (marked (1 / l) M f))] :
    TendstoInDistribution (rows s (row l M f)) atTop id (fun _ ↦ P)
      ((poissonLaw (1/l)).map (marked (1/l) M f)) := by
  have h0 : 0 < l := by linarith
  let := boundedCap_probability h1 (subuniformParam_cap h0 h1)
  have he := subuniform_edge_law h0 h1
  have hm := marks_law he.1 he.2 ((lt_div_iff₀ h0).mpr (by linarith)) s M hf
  rw [row_eq]
  refine ⟨hm.forall_aemeasurable,measurable_id.aemeasurable,?_⟩
  simpa only [Measure.map_id] using hm.tendsto

def sampleMarks (hl : 0 < l) (h1 : l < 1) (s : IIDSample P (law (subuniformParam l)))
    (M : ℕ) (f g : ℝ → ι → ℝ) (n : ℕ) (w : Ω) :=
  (observed 1 (1/l) s M f n w,
    observed 1 (1/l) (subuniformReflectedSample hl h1 s) M g n w,
    normalizedScore s (physicalFixedEndpointShapeScore l hl) n w)

def limitMarks (l : ℝ) (M : ℕ) (f g : ℝ → ι → ℝ) :=
  Prod.map (marked (1/l) M f) (Prod.map (marked (1/l) M g) (id : ℝ → ℝ))

omit [Fintype ι] in
theorem simple_joint [Finite ι] (hl : 1 / 2 < l) (h1 : l < 1)
    (s : IIDSample P (law (subuniformParam l))) (M : ℕ)
    (f g : SimpleFunc ℝ (ι → ℝ)) :
    let h0 : 0 < l := by linarith
    TendstoInDistribution (sampleMarks h0 h1 s M f g) atTop (limitMarks l M f g)
      (fun _ ↦ P) (experiment h0) := by
  let := Fintype.ofFinite ι
  intro h0
  let := boundedCap_probability h1 (subuniformParam_cap h0 h1)
  have hf := marked_measurable (1/l) M f.measurable
  have hg := marked_measurable (1/l) M g.measurable
  let Q := poissonLaw (1/l)
  let L := Q.map (marked (1/l) M f)
  let R := Q.map (marked (1/l) M g)
  let _ : IsProbabilityMeasure L :=
    (Measure.isProbabilityMeasure_map_iff hf.aemeasurable).mpr inferInstance
  let _ : IsProbabilityMeasure R :=
    (Measure.isProbabilityMeasure_map_iff hg.aemeasurable).mpr inferInstance
  obtain ⟨A,ha⟩ := envelope l M f
  obtain ⟨B,hb⟩ := envelope l M g
  let t := subuniformReflectedSample h0 h1 s
  have hx := row_law hl h1 s M f.measurable
  have hy := row_law hl h1 t M g.measurable
  have hw := subuniform_processes_shape_joint h0 h1 s
    (row_measurable l M f.measurable)
    (g := fun n x ↦ row l M g n (2-x))
    (fun n ↦ (row_measurable l M g.measurable n).comp (by fun_prop))
    (fun n ↦ (subuniform_support h0 h1).mono fun x hx ↦ ha n x hx.1)
    (fun n ↦ (subuniform_support h0 h1).mono fun x hx ↦ hb n (2-x) (sub_pos.mpr hx.2))
    (speed hl A) (speed hl B) hx hy
  have he : (experiment h0).map (limitMarks l M f g) = L.prod (R.prod (shapeLaw h0)) := by
    unfold experiment limitMarks
    rw [← Measure.map_prod_map _ _ hf (hg.prodMap measurable_id),
      ← Measure.map_prod_map _ _ hg measurable_id,Measure.map_id]
  have heq : sampleMarks h0 h1 s M f g = fun n w ↦
      (rows s (row l M f) n w,rows t (row l M g) n w,
        normalizedScore s (physicalFixedEndpointShapeScore l h0) n w) := by
    rw [row_eq,row_eq]
    rfl
  rw [heq]
  refine ⟨hw.forall_aemeasurable,(hf.prodMap (hg.prodMap measurable_id)).aemeasurable,?_⟩
  simpa only [he,Measure.map_id,shapeLaw,L,R,Q] using! hw.tendsto

omit [Fintype ι] in
theorem marks_joint [Finite ι] (hl : 1 / 2 < l) (h1 : l < 1)
    (s : IIDSample P (law (subuniformParam l))) (M : ℕ)
    {f g : ℝ → ι → ℝ} (hf : Measurable f) (hg : Measurable g) :
    let h0 : 0 < l := by linarith
    TendstoInDistribution (sampleMarks h0 h1 s M f g) atTop (limitMarks l M f g)
      (fun _ ↦ P) (experiment h0) := by
  let := Fintype.ofFinite ι
  intro h0
  let := boundedCap_probability h1 (subuniformParam_cap h0 h1)
  have he := subuniform_edge_law h0 h1
  have ha : 1 < 1/l := (lt_div_iff₀ h0).mpr (by linarith)
  let F := hf.stronglyMeasurable.approx
  let G := hg.stronglyMeasurable.approx
  let t := subuniformReflectedSample h0 h1 s
  let H := normalizedScore s (physicalFixedEndpointShapeScore l h0)
  have hF := approx_observed he.1 he.2 ha s M hf (fun k ↦ (F k).measurable)
    hf.stronglyMeasurable.tendsto_approx
  have hG := approx_observed he.1 he.2 ha t M hg (fun k ↦ (G k).measurable)
    hg.stronglyMeasurable.tendsto_approx
  have hw k := simple_joint hl h1 s M (F k) (G k)
  have hm n := (observed_measurable 1 (1/l) s M hf n).prodMk
    ((observed_measurable 1 (1/l) t M hg n).prodMk
      ((physicalFixedEndpointShapeScore_clt h0 h1 s).forall_aemeasurable n))
  have hx := hF.pair (hG.pair (Edge.WindowApprox.same P H))
  apply hx.transfer (T := fun k ↦ limitMarks l M (F k) (G k)) hm hw
  apply TendstoInMeasure.tendstoInDistribution _ (fun k ↦ (hw k).aemeasurable_limit)
  apply tendstoInMeasure_of_tendsto_ae
    (fun k ↦ (hw k).aemeasurable_limit.aestronglyMeasurable)
  apply ae_of_all
  intro w
  exact (marked_tendsto hf.stronglyMeasurable.tendsto_approx (1/l) M w.1).prodMk_nhds
    ((marked_tendsto hg.stronglyMeasurable.tendsto_approx (1/l) M w.2.1).prodMk_nhds
      (tendsto_const_nhds (x := w.2.2)))

end Asymptotics.TukeyLambdaRegular.Fractional
