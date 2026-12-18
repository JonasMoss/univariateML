module

public import Asymptotics.Families.TukeyJointConcavity
public import Asymptotics.Families.TukeyWideGlobal
import all Asymptotics.Families.TukeyWideWald
import all Asymptotics.Families.TukeyWideLaw
import all Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Families.TukeyLambdaHeld
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyBoundedCap
import all Asymptotics.Families.TukeyJointChart
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Reporting inverse affine trials on every held-coordinate slice

Scale the data once by the true radius. The reported parameter mapping
undoes that transformation. Any combination of holds on location, scale
and shape is affine in the inverse coordinates.

## Deviations

Truth and the local candidates have shape in (0,1). The global fitting
domain is unchanged, including the lower bound when applicable.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.TukeyLambdaRegular.Joint

variable {p w : V} {q : E} {x : ℝ} {k : ℕ}
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω}

noncomputable def radius (p : V) := p 1 / p 2
noncomputable def normalize (p : V) (x : ℝ) := 1 + (x-p 0)/radius p

noncomputable def report (p : V) (q : E) : V :=
  WithLp.toLp 2 ![p 0 + radius p * ((1-q.2.2)/q.2.1-1),radius p*(q.1/q.2.1),q.1]

noncomputable def encode (p w : V) : E :=
  (w 2,radius p * (w 2/w 1),1-(radius p+w 0-p 0)*(w 2/w 1))

theorem encode_truth (hp : 0 < p 1) (hs : 0 < p 2) :
    encode p p = truth (p 2) := by
  simp [encode,truth,radius, hp.ne',hs.ne']

theorem encode_cont (hp : 0 < p 1) : ContinuousAt (encode p) p := by
  unfold encode
  fun_prop (disch := exact hp.ne')

theorem report_encode (hb : 0 < radius p) (hw : 0 < w 1) (hs : 0 < w 2) :
    report p (encode p w) = w := by
  ext i
  fin_cases i
  · change p 0 + radius p * ((1-(1-(radius p+w 0-p 0)*(w 2/w 1))) /
      (radius p*(w 2/w 1))-1) = w 0
    field_simp
    ring
  · change radius p*(w 2/(radius p*(w 2/w 1))) = w 1
    field_simp
  · rfl

theorem normalize_law (hp : 0 < p 1) (hs : 0 < p 2) (h1 : p 2 < 1) :
    (law p).map (normalize p) = law (subuniformParam (p 2)) := by
  rw [← quantile_law ⟨hp,h1.le⟩ h1,← quantile_law (subuniformParam_cap hs h1).1 h1,
    Measure.map_map (by unfold normalize; fun_prop) (measurable_physical p)]
  congr 1
  ext u
  change 1+(p 0+p 1*UnivariateML.TLHeldScale.Q (p 2) u-p 0)/(p 1/p 2) =
    1+p 2*UnivariateML.TLHeldScale.Q (p 2) u
  field_simp
  ring

noncomputable def normalized (hp : 0 < p 1) (hs : 0 < p 2) (h1 : p 2 < 1)
    (sample : IIDSample P (law p)) : IIDSample P (law (subuniformParam (p 2))) where
  obs i ω := normalize p (sample.obs i ω)
  independent :=
    (Threshold.mapSample sample (normalize p) (by unfold normalize; fun_prop)).independent
  law i := by
    rw [← normalize_law hp hs h1]
    exact (Threshold.mapSample sample (normalize p) (by unfold normalize; fun_prop)).law i

def interiorTrial (q : E) : Prop := q.1 ∈ Ioo (0 : ℝ) 1 ∧ 0 < q.2.1

theorem report_mem (e : Fin k ↪ Fin 3) (hb : 0 < radius p) (hq : interiorTrial q) :
    report p q ∈ trialDomain e := by
  have hf : report p q ∈ fitDomain :=
    ⟨mul_pos hb (div_pos hq.1.1 hq.2),show -1 ≤ q.1 by linarith [hq.1.1],hq.1.2.le⟩
  unfold trialDomain
  split
  · exact hf
  · exact fit_wide hf

def holds (e : Fin k ↪ Fin 3) (s : ℝ) : Set E := {q |
  (0 ∉ range e → q.2.1 + q.2.2 = 1) ∧ (1 ∉ range e → q.1 = s*q.2.1) ∧
    (2 ∉ range e → q.1 = s)}

theorem holds_convex (e : Fin k ↪ Fin 3) (s : ℝ) : Convex ℝ (holds e s) := by
  intro u hu v hv a b _ _ hab
  refine ⟨fun h ↦ ?_,fun h ↦ ?_,fun h ↦ ?_⟩
  · change a*u.2.1 + b*v.2.1 + (a*u.2.2 + b*v.2.2) = 1
    linear_combination a * hu.1 h + b * hv.1 h + hab
  · change a*u.1 + b*v.1 = s*(a*u.2.1 + b*v.2.1)
    rw [hu.2.1 h,hv.2.1 h]
    ring
  · change a*u.1 + b*v.1 = s
    rw [hu.2.2 h,hv.2.2 h,← add_mul,hab,one_mul]

theorem report_slice (e : Fin k ↪ Fin 3) (hp : 0 < p 1) (hs : 0 < p 2)
    (ha : 0 < q.2.1) :
    report p q ∈ range (slice e p) ↔ q ∈ holds e (p 2) := by
  have hb : 0 < radius p := div_pos hp hs
  have h0 : report p q 0 = p 0 ↔ q.2.1+q.2.2 = 1 := by
    change p 0 + radius p * ((1-q.2.2)/q.2.1-1) = p 0 ↔ _
    rw [add_eq_left,mul_eq_zero,or_iff_right hb.ne',sub_eq_zero,div_eq_iff ha.ne',one_mul]
    constructor <;> intro h <;> linarith
  have h1 : report p q 1 = p 1 ↔ q.1 = p 2*q.2.1 := by
    change p 1/p 2 * (q.1/q.2.1) = p 1 ↔ _
    field_simp
  rw [slice,Held.chart_range]
  constructor
  · intro h
    exact ⟨fun hi ↦ h0.mp (h 0 hi),fun hi ↦ h1.mp (h 1 hi),fun hi ↦ h 2 hi⟩
  intro h i hi
  fin_cases i
  · exact h0.mpr (h.1 hi)
  · exact h1.mpr (h.2.1 hi)
  · exact h.2.2 hi

private theorem image_report (hb : 0 < radius p) (ha : 0 < q.2.1) (u : ℝ) :
    (point (normalize p x) q).2 = physical (subuniformParam q.1) u ↔
      x = physical (report p q) u := by
  change q.2.1*(1+(x-p 0)/radius p)+q.2.2 = 1+q.1*UnivariateML.TLHeldScale.Q q.1 u ↔
    x = p 0+radius p*((1-q.2.2)/q.2.1-1)+radius p*(q.1/q.2.1)*UnivariateML.TLHeldScale.Q q.1 u
  field_simp
  constructor <;> intro h <;> linarith

theorem valid_of_finite (hb : 0 < radius p) (hq : interiorTrial q)
    (hx : density x (report p q) ≠ 0) : q ∈ valid (normalize p x) := by
  have hw : report p q ∈ wideDomain :=
    ⟨mul_pos hb (div_pos hq.1.1 hq.2),hq.1.2.le⟩
  have hm : x ∈ physical (report p q) '' Ioo 0 1 := by
    by_contra h
    exact hx (boundedCap_density_off_image hq.1.2 (p := report p q) ⟨hw,le_rfl⟩ h)
  obtain ⟨u,hu,he⟩ := hm
  refine ⟨hq.1,hq.2,?_⟩
  rw [← subuniformParam_image hq.1.1]
  exact ⟨u,hu,((image_report hb hq.2 u).mpr he.symm).symm⟩

theorem log_report (hb : 0 < radius p) (hq : q ∈ valid (normalize p x)) :
    logE x (report p q) = ((term (normalize p x) q - log (radius p) : ℝ) : EReal) := by
  obtain ⟨u,hu,he⟩ := (show (point (normalize p x) q).2 ∈
      physical (subuniformParam q.1) '' Ioo 0 1 by
    rw [subuniformParam_image hq.1.1]; exact hq.2.2)
  have hw : report p q ∈ wideDomain :=
    ⟨mul_pos hb (div_pos hq.1.1 hq.2.1),hq.1.2.le⟩
  have hx := (image_report hb hq.2.1 u).mp he.symm
  have hd : density x (report p q) = density (normalize p x) (param q) / radius p := by
    conv_lhs => rw [hx, density_on_graph_wide hw hu]
    rw [density_eq hq,← he,density_on_graph_wide (subuniformParam_cap hq.1.1 hq.1.2).1 hu]
    change UnivariateML.LocScaleTukeyLambda.weight q.1 u / (radius p*(q.1/q.2.1)) =
      q.2.1*(UnivariateML.LocScaleTukeyLambda.weight q.1 u/q.1)/radius p
    have ht := hq.1.1
    have ha := hq.2.1
    field_simp
  have hp' : 0 < density (normalize p x) (param q) := by
    rw [density_eq hq]
    exact mul_pos hq.2.1 (MovingShape.density_pos hq.1.1 hq.1.2 hq.2.2)
  rw [logE,hd,ite_eq_right (div_pos hp' hb).ne',log_div hp'.ne' hb.ne']
  rfl

theorem sum_report {n : ℕ} {X : ℕ → ℝ} (hb : 0 < radius p)
    (hq : ∀ i ∈ Finset.range n, q ∈ valid (normalize p (X i))) :
    ∑ i ∈ Finset.range n, logE (X i) (report p q) =
      (((∑ i ∈ Finset.range n, term (normalize p (X i)) q) -
        n * log (radius p) : ℝ) : EReal) := by
  have h : (∑ _i ∈ Finset.range n, log (radius p)) = n * log (radius p) := by simp
  rw [← h,← Finset.sum_sub_distrib,Frechet.coe_sum_ereal]
  exact Finset.sum_congr rfl fun i hi ↦ log_report hb (hq i hi)

end Asymptotics.TukeyLambdaRegular.Joint
