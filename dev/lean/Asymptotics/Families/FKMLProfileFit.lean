module

public import Asymptotics.Families.FKMLProfileStationary
public import Asymptotics.Families.FKMLProfileLinear
public import Asymptotics.Families.FKMLProfileProjection
public import Asymptotics.Families.FKMLProfileEndpoints
public import Asymptotics.Families.FKMLProfileBridge
public import Asymptotics.Families.FKMLJointTheorem
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Restricted shape equations and optimized gains

With location and scale free, each endpoint retains its pole equation.
A feasible line in the shape plane supplies the remaining score equation.
Projecting the score controls the scaled fluctuation even for zero direction.

## Deviations
Both true shapes are strictly fractional. The endpoint bounds work for any
shape restriction containing truth. Linearization uses a line through truth.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory RealInnerProductSpace
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.Face
open Asymptotics.FKMLGlobal Asymptotics.Endpoint
namespace Asymptotics.FKMLProfile

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {d : Pair} {C : Set Pair} {Q : ℕ → Ω → Chart}
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ) (n := Fin 2)

theorem control (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hc : (t, r) ∈ C) (hm : ∀ n, AEMeasurable (Q n) P) (h : Restricted s t r C Q) :
    FitControl s t r Q := by
  obtain ⟨S,hS,hmax⟩ := local_max s ht hr hc h
  let Z := fun n w ↦ toChart t r (Q n w)
  obtain ⟨hl,hu⟩ := mle_localFits s ht hr hS C hc Z hmax
  refine ⟨consistent s ht hr hc h,hl,hu,?_⟩
  let := poissonLaw_probability (1 / t)
  let := poissonLaw_probability (1 / r)
  let := (Measure.isProbabilityMeasure_map_iff
    (measurable_poissonRoot (1 / t)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw (1 / t)))
  let := (Measure.isProbabilityMeasure_map_iff
    (measurable_poissonRoot (1 / r)).aemeasurable).mpr
      (inferInstance : IsProbabilityMeasure (poissonLaw (1 / r)))
  exact boundedInProbability_of_limit (mle_endpoints s ht hr hS C hc Z
    (fun n ↦ (measurable_toChart t r).comp_aemeasurable (hm n)) hmax)

theorem restricted_expansion (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hc : (t, r) ∈ C) (hm : ∀ n, AEMeasurable (Q n) P) (h : Restricted s t r C Q) :
    ScoreExpansion s t r Q :=
  expansion_of_control s ht hr (control s ht hr hc hm h) (mixed_bound ht hr)
    (hessian_control s ht hr (fun ha hb hp _ hv ↦ bounds.H_le ha hb hp hv) (mean_info ht hr))

def project (t r : ℝ) (d : Pair) (x : V) := projectScore t r d (op (info t r) x)

theorem continuous_project (t r : ℝ) (d : Pair) : Continuous (project t r d) := by
  unfold project
  fun_prop

theorem line_linear (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Restricted s t r (shapeLine t r d) Q) :
    TendstoInMeasure P (fun n w ↦ fluctuation t r Q n w -
      project t r d (normalizedScore s (influence t r) n w)) atTop (fun _ ↦ 0) := by
  apply linearize s ht hr (projectScore t r d)
  intro ε hε
  have hc := line_mem t r d
  obtain ⟨S,hS,hmax⟩ := local_max s ht hr hc h
  filter_upwards [stationary s ht hr _ hc hS (fun n w ↦ toChart t r (Q n w)) hmax,
    hmax,
    restricted_expansion s ht hr hc hm h ε hε] with i hs hi he
  have hfit := he 1 ⟨zero_le_one,le_rfl⟩
  rw [shapePath_one,one_smul] at hfit
  let A := projectScore t r d
  have hb := (A.le_opNorm _).trans (mul_le_mul_of_nonneg_left hfit (norm_nonneg A))
  have hz := project_zero (t := t) (r := r) (hs d (line_shift hi.1.2))
  have hp := project_fix ht hr (d := d) (p := toChart t r (Q i.1 i.2)) hi.1.2 i.1
  unfold fluctuation at hb ⊢
  unfold A at hb
  rw [map_sub,map_smul,hz,smul_zero,map_sub,hp,zero_sub,norm_neg,norm_sub_rev,
    ← mul_assoc] at hb
  exact hb

theorem line_tight (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Restricted s t r (shapeLine t r d) Q) :
    BoundedInProbability P (fluctuation t r Q) :=
  boundedInProbability_of_limit (limit_of_sub_tendstoInMeasure
    ((influence_clt s ht hr).continuous_comp (continuous_project t r d))
    (fluctuation_measurable hm) (line_linear s ht hr hm h))

theorem line_gain (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hm : ∀ n, AEMeasurable (Q n) P) (h : Restricted s t r (shapeLine t r d) Q) :
    GainExpansion s ht hr Q := by
  have hc := line_mem t r d
  obtain ⟨S,hS,hmax⟩ := local_max s ht hr hc h
  let Z := fun n w ↦ toChart t r (Q n w)
  have hg := mle_gain_oracle s ht hr hS _ hc Z
    (fun n ↦ (measurable_toChart t r).comp_aemeasurable (hm n)) hmax
  have he := restricted_expansion s ht hr hc hm h
  have hs : ∀ᶠ i in highProbability P,
      ⟪vec (∑ j ∈ Finset.range i.1, fittedScore t r (Z i.1 i.2) (s.obs j i.2)),
        fluctuation t r Q i.1 i.2⟫ = 0 := by
    filter_upwards [stationary s ht hr _ hc hS Z hmax,hmax] with i hi hi'
    let q := Z i.1 i.2
    have hp : q.2 ∈ shapeLine t r d := hi'.1.2
    have hdir (y : ℝ) : q.2 + y • (q.2 - (t,r)) ∈ shapeLine t r d := by
      obtain ⟨a,ha⟩ := hp
      rw [ha,smul_smul]
      exact line_shift hi'.1.2 _
    unfold fluctuation shapeShift
    rw [real_inner_smul_right,hi _ hdir,mul_zero]
  have hx := shape_gain_of_control ht hr (chart_limit s ht hr hc h)
    (competitive s ht hr hc h) (line_tight s ht hr hm h) hs he
  have hh := hx.add hg
  rw [add_zero] at hh
  refine hh.congr fun i ↦ ?_
  rw [total_split s t r (fun n w ↦ toChart t r (Q n w))]
  unfold Z
  ring

end Asymptotics.FKMLProfile
