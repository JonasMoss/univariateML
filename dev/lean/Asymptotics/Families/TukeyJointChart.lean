module

public import Asymptotics.Families.TukeyJointHessian
public import Asymptotics.Edge.CurvatureSelection
import all Asymptotics.Edge.CurvatureSelection
import all Asymptotics.Families.TukeyShapeInformation
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Families.TukeyBoundedCap
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Inverse affine chart for joint Tukey estimation

Write q = (t,a,m) and standardize each observation x to a*x+m.
The physical density is a times the standardized density. The shape t
and the transformed observation are linear in the trial coordinates.
In particular, holding the reported scale at σ imposes t = σ*a.

## Deviations

We work inside the open positive shape branch below one.
The likelihood derivatives are used only for strictly feasible trials.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory
namespace Asymptotics.TukeyLambdaRegular.Joint
open OneSidedCurvature

abbrev E := ℝ × ℝ × ℝ

noncomputable def truth (s : ℝ) : E := (s,1,0)

noncomputable def point (x : ℝ) (q : E) : ℝ × ℝ := (q.1,q.2.1*x+q.2.2)

noncomputable def param (q : E) : V :=
  WithLp.toLp 2 ![(1-q.2.2)/q.2.1,q.1/q.2.1,q.1]

def valid (x : ℝ) : Set E := {q | q.1 ∈ Ioo (0 : ℝ) 1 ∧ 0 < q.2.1 ∧
  (point x q).2 ∈ Ioo (0 : ℝ) 2}

noncomputable def term (x : ℝ) (q : E) := log (density x (param q))

@[simp] theorem param_truth (s : ℝ) : param (truth s) = subuniformParam s := by
  simp [param,truth,subuniformParam]

@[simp] theorem point_truth (s x : ℝ) : point x (truth s) = (s,x) := by
  simp [point,truth]

theorem truth_valid {s x : ℝ} (hs : 0 < s) (h1 : s < 1) (hx : x ∈ Ioo (0 : ℝ) 2) :
    truth s ∈ valid x := ⟨⟨hs,h1⟩,one_pos,by simpa using hx⟩

theorem valid_open (x : ℝ) : IsOpen (valid x) :=
  (isOpen_Ioo.preimage continuous_fst).inter
    ((isOpen_lt continuous_const (continuous_fst.comp continuous_snd)).inter
      (isOpen_Ioo.preimage (show Continuous (fun q : E ↦ (point x q).2) by unfold point; fun_prop)))

theorem valid_measurable (q : E) : MeasurableSet {x | q ∈ valid x} := by
  have h : Continuous (fun x ↦ (point x q).2) := by unfold point; fun_prop
  by_cases hq : q.1 ∈ Ioo (0 : ℝ) 1 ∧ 0 < q.2.1
  · simpa only [valid,mem_ofPred_eq,hq.1,hq.2,true_and] using
      (show MeasurableSet {x | (point x q).2 ∈ Ioo (0 : ℝ) 2} from
        measurableSet_Ioo.preimage h.measurable)
  rw [show {x | q ∈ valid x} = ∅ from eq_empty_of_forall_notMem
    (fun x hx ↦ hq ⟨hx.1,hx.2.1⟩)]
  exact MeasurableSet.empty

theorem valid_convex (x : ℝ) : Convex ℝ (valid x) := by
  intro p hp q hq a b ha hb hab
  refine ⟨convex_Ioo _ _ hp.1 hq.1 ha hb hab,
    convex_Ioi (0 : ℝ) (show p.2.1 ∈ Ioi (0 : ℝ) from hp.2.1)
      (show q.2.1 ∈ Ioi (0 : ℝ) from hq.2.1) ha hb hab,?_⟩
  have hh : (point x (a • p + b • q)).2 = a • (point x p).2 + b • (point x q).2 := by
    simp [point]; ring
  rw [hh]
  exact convex_Ioo _ _ hp.2.2 hq.2.2 ha hb hab

variable {q : E} {x : ℝ}

theorem density_eq (hq : q ∈ valid x) :
    density x (param q) = q.2.1 * density (point x q).2 (subuniformParam q.1) := by
  obtain ⟨⟨hs,h1⟩,ha,hy⟩ := hq
  have hp : param q ∈ wideDomain := ⟨div_pos hs ha,h1.le⟩
  obtain ⟨u,hu,he⟩ := (show (point x q).2 ∈ physical (subuniformParam q.1) '' Ioo 0 1 by
    rwa [subuniformParam_image hs])
  have hpx : physical (param q) u = x := by
    change (1-q.2.2)/q.2.1 + q.1/q.2.1 * UnivariateML.TLHeldScale.Q q.1 u = x
    change 1+q.1*UnivariateML.TLHeldScale.Q q.1 u = q.2.1*x+q.2.2 at he
    field_simp
    linarith
  conv_lhs => rw [← hpx, density_on_graph_wide hp hu]
  rw [← he,density_on_graph_wide (subuniformParam_cap hs h1).1 hu]
  change UnivariateML.LocScaleTukeyLambda.weight q.1 u / (q.1/q.2.1) =
    q.2.1 * (UnivariateML.LocScaleTukeyLambda.weight q.1 u / q.1)
  field_simp

theorem term_eq (hq : q ∈ valid x) :
    term x q = log q.2.1 + core (point x q) := by
  rw [term,density_eq hq,log_mul hq.2.1.ne'
    (MovingShape.density_pos hq.1.1 hq.1.2 hq.2.2).ne']
  rfl

noncomputable def slope (x : ℝ) (q v : E) :=
  v.2.1 / q.2.1 + fderiv ℝ core (point x q) (point x v)

noncomputable def raw (x : ℝ) (q v : E) :=
  -(v.2.1 / q.2.1)^2 + H (point x q) (point x v) (point x v)

noncomputable def curvature (x : ℝ) (q v : E) : ℝ := by
  classical
  exact if q ∈ valid x then raw x q v else 0

theorem curvature_eq (hq : q ∈ valid x) (v : E) :
    curvature x q v = raw x q v := by classical simp [curvature,hq]

theorem curvature_measurable (q v : E) : Measurable (fun x ↦ curvature x q v) := by
  have h : ContinuousOn (fun x ↦ raw x q v) {x | q ∈ valid x} := by
    intro x hx
    have hz : q ∈ valid x := hx
    have hp : ContinuousAt (fun x ↦ point x q) x := by unfold point; fun_prop
    have hv : ContinuousAt (fun x ↦ point x v) x := by unfold point; fun_prop
    have hh : ContinuousAt H (point x q) := H_cont hz.1.1 hz.1.2 hz.2.2
    exact (continuousAt_const.add
      (((hh.comp (f := fun x ↦ point x q) hp).clm_apply hv).clm_apply hv)).continuousWithinAt
  classical
  exact h.measurable_piecewise (g := fun _ ↦ 0) continuousOn_const (valid_measurable q)

theorem curvature_cont (x : ℝ) {z : E × E} (hz : z.1 ∈ valid x) :
    ContinuousAt (fun z : E × E ↦ curvature x z.1 z.2) z := by
  have hp : ContinuousAt (fun z : E × E ↦ point x z.1) z := by unfold point; fun_prop
  have hv : ContinuousAt (fun z : E × E ↦ point x z.2) z := by unfold point; fun_prop
  have hh : ContinuousAt H (point x z.1) := H_cont hz.1.1 hz.1.2 hz.2.2
  have h : ContinuousAt (fun z : E × E ↦ raw x z.1 z.2) z := by
    apply ContinuousAt.add _
      (((hh.comp (f := fun z : E × E ↦ point x z.1) hp).clm_apply hv).clm_apply hv)
    fun_prop (disch := exact hz.2.1.ne')
  apply h.congr
  filter_upwards [continuous_fst.continuousAt (x := z) |>.eventually
    ((valid_open x).mem_nhds hz)] with w hw using (curvature_eq hw w.2).symm

private theorem point_deriv (x : ℝ) (q v : E) (t : ℝ) :
    HasDerivAt (fun u : ℝ ↦ point x (q + u • v)) (point x v) t := by
  have h (a b : ℝ) : HasDerivAt (fun u ↦ a + u*b) b t := by
    simpa using ((hasDerivAt_id' t).mul_const b).const_add a
  exact (h q.1 v.1).prodMk (((h q.2.1 v.2.1).mul_const x).fun_add (h q.2.2 v.2.2))

private theorem rescale (x : ℝ) (q w : E) (hw : w ≠ 0) :
    raw x q w = ‖w‖^2 * raw x q (‖w‖⁻¹ • w) := by
  have h (c : ℝ) : point x (c • w) = c • point x w := by
    simp [point,mul_add,mul_assoc]
  have hn : ‖w‖ ≠ 0 := norm_ne_zero_iff.mpr hw
  unfold raw
  simp only [h,map_smul,smul_apply,smul_eq_mul]
  change _ = ‖w‖^2 * (-((‖w‖⁻¹ * w.2.1)/q.2.1)^2 + _)
  rw [mul_div_assoc,mul_pow]
  field_simp

theorem lines : LineDerivatives valid term slope curvature := by
  intro x q w t hw hq
  let z := q + t • w
  have h : z ∈ valid x := hq
  have hz : ContDiffAt ℝ 2 core (point x z) := smooth h.1.1 h.1.2 h.2.2
  have hg : DifferentiableAt ℝ (fderiv ℝ core) (point x z) :=
    grad_diff h.1.1 h.1.2 h.2.2
  have ha : HasDerivAt (fun u : ℝ ↦ (q + u • w).2.1) w.2.1 t := by
    simpa using ((hasDerivAt_id' t).mul_const w.2.1).const_add q.2.1
  have hp := point_deriv x q w t
  constructor
  · have hf := (hz.differentiableAt (by norm_num)).hasFDerivAt.comp_hasDerivAt
      t (f := fun u : ℝ ↦ point x (q + u • w)) hp
    apply ((ha.log h.2.1.ne').fun_add hf).congr_of_eventuallyEq
    have hc : ContinuousAt (fun u : ℝ ↦ q + u • w) t := by fun_prop
    filter_upwards [hc.eventually ((valid_open x).mem_nhds hq)] with u hu using term_eq hu
  · rw [curvature_eq hq,← rescale x _ w hw]
    have hf := hg.hasFDerivAt.comp_hasDerivAt t
      (f := fun u : ℝ ↦ point x (q + u • w)) hp
    have hd := hf.clm_apply (hasDerivAt_const t (point x w))
    rw [map_zero,add_zero] at hd
    have hb : HasDerivAt (fun u : ℝ ↦ w.2.1 / (q + u • w).2.1)
        (-(w.2.1 / z.2.1)^2) t := by
      apply ((hasDerivAt_const t w.2.1).div ha h.2.1.ne').congr_deriv
      rw [div_pow]
      dsimp [z]
      ring
    exact hb.fun_add hd

end Asymptotics.TukeyLambdaRegular.Joint
