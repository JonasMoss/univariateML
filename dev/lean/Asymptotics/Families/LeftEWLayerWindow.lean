module
public import Asymptotics.Families.LeftEWLayerJoint
public import Asymptotics.Families.SupportCompactSelector
import Mathlib.Topology.MetricSpace.Gluing

set_option linter.style.header false
@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open scoped ENNReal
namespace Asymptotics.LeftEWLayerWindow
open LeftLayerKernel LayerKernel
variable [LayerKernel]
open LeftEWLayerLaw LeftEWLayerCondition LeftEWLayerEnvelope LeftEWLayerProcess LeftEWLayerSample

variable {d R S : ℝ}
local notation "T" => Window d R S
abbrev ClosedWindow (d R S : ℝ) := Unit ⊕ Window d R S
local notation "U" => ClosedWindow d R S
noncomputable scoped instance closedWindowMetric : MetricSpace U := Metric.metricSpaceSum
scoped instance closedWindowMeasurable : MeasurableSpace U := borel U
scoped instance closedWindowBorel : BorelSpace U := ⟨rfl⟩

theorem closePath_continuous : Continuous (closePath (d:=d) (R:=R) (S:=S)) := by
  apply LipschitzWith.continuous (K:=1)
  apply LipschitzWith.of_dist_le_mul
  intro f g
  rw [NNReal.coe_one,one_mul,dist_eq_norm,dist_eq_norm,ContinuousMap.norm_le _ (norm_nonneg _)]
  intro p
  cases p with
  | inl u => simp [ContinuousMap.sub_apply,closePath]
  | inr t =>
    exact ContinuousMap.norm_coe_le_norm (f-g) t

theorem closePath_active (f : C(T,ℝ)) (p : T) (hp : IsMaxOn (closePath f) univ (Sum.inr p)) :
    value f=f p := by
  apply le_antisymm _ (value_ge f p)
  apply csSup_le (insert_nonempty _ _)
  intro v hv
  rcases mem_insert_iff.mp hv with rfl|⟨q,rfl⟩
  · exact hp (mem_univ (Sum.inl ()))
  · exact hp (mem_univ (Sum.inr q))

theorem closePath_sharp (f : C(T,ℝ)) (hp : IsMaxOn (closePath f) univ (Sum.inl ())) :
    value f=0 := by
  apply le_antisymm _ (value_nonneg f)
  apply csSup_le (insert_nonempty _ _)
  intro v hv
  rcases mem_insert_iff.mp hv with rfl|⟨p,rfl⟩
  · rfl
  · exact hp (mem_univ (Sum.inr p))

theorem closePath_unique (hd : 0<d) (hR : 0<R) (hS : 0≤S) :
    ∀ᵐ x ∂stdExpSpace,∀ p q : U,IsMaxOn (closePath (limitPath d R S hd hR hS x)) univ p →
      IsMaxOn (closePath (limitPath d R S hd hR hS x)) univ q → p=q := by
  filter_upwards [ae_active_unique hd hR hS] with x hx p q hp hq
  let f := limitPath d R S hd hR hS x
  rcases p with p|p <;> rcases q with q|q
  · rfl
  · exact False.elim ((hx.1 q (closePath_active f q hq)).ne' (closePath_sharp f hp))
  · exact False.elim ((hx.1 p (closePath_active f p hp)).ne' (closePath_sharp f hq))
  · exact congrArg Sum.inr (hx.2 p q (closePath_active f p hp) (closePath_active f q hq))

theorem selector_exists :
    ∃ a : C(U,ℝ)→U,Measurable a ∧ ∀ f : C(U,ℝ),IsMaxOn (f:U→ℝ) univ (a f) := by
  letI : CompleteSpace U := inferInstance
  obtain ⟨a,ha,hm⟩ := SupportCompactSelector.exists_measurable_argmax
    (D:=C(U,ℝ)) (K:=(univ:Set U)) isCompact_univ ⟨Sum.inl (),mem_univ _⟩ continuous_eval
  exact ⟨a,ha,fun f ↦ (hm f).2⟩

noncomputable def selector (d R S : ℝ) : C(ClosedWindow d R S,ℝ)→ClosedWindow d R S :=
  (selector_exists (d:=d) (R:=R) (S:=S)).choose

theorem selector_measurable : Measurable (selector d R S) :=
  (selector_exists (d:=d) (R:=R) (S:=S)).choose_spec.1

theorem selector_max (f : C(U,ℝ)) : IsMaxOn f univ (selector d R S f) :=
  (selector_exists (d:=d) (R:=R) (S:=S)).choose_spec.2 f

noncomputable def coords : U→ℝ×ℝ := Sum.elim (fun _ ↦ (0,0)) (fun p ↦ (p.1,p.2))

theorem coords_continuous : Continuous (coords (d:=d) (R:=R) (S:=S)) :=
  continuous_const.sumElim ((continuous_subtype_val.comp continuous_fst).prodMk (continuous_subtype_val.comp continuous_snd))

theorem coords_injective (hd : 0<d) : Function.Injective (coords (d:=d) (R:=R) (S:=S)) := by
  intro p q h
  rcases p with p|p <;> rcases q with q|q
  · rfl
  · have he : (0:ℝ)=(q.1:ℝ) := congrArg Prod.fst h
    exact False.elim ((hd.trans_le q.1.prop.1).ne' he.symm)
  · have he : (p.1:ℝ)=0 := congrArg Prod.fst h
    exact False.elim ((hd.trans_le p.1.prop.1).ne' he)
  · exact congrArg Sum.inr (Prod.ext (Subtype.ext (congrArg Prod.fst h)) (Subtype.ext (congrArg Prod.snd h)))

#print axioms closePath_unique
#print axioms selector_max
end Asymptotics.LeftEWLayerWindow
