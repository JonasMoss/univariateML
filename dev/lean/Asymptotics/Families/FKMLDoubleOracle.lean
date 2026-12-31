module

public import Asymptotics.Families.FKMLDoubleLimit
public import Asymptotics.Families.FKMLCriticalOracle
import all Asymptotics.Edge.General
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Exact double-critical oracle when both endpoints can move independently

## Deviations
Issue #142. This maximizes the separated experiment with true gap units,
centering and information, before comparison with the FKML likelihood.
-/

@[expose] public section
noncomputable section
open Set Filter Topology MeasureTheory ProbabilityTheory Real
open Asymptotics.FKMLFractional Asymptotics.FKMLJoint Asymptotics.FKMLCritical
open Asymptotics.Face Asymptotics.Endpoint
namespace Asymptotics.FKMLDouble

def twoFree (f : Free) : Prop :=
  (f.loc ∧ f.scale) ∨ (f.loc ∧ f.fast) ∨ (f.loc ∧ f.slow) ∨
  (f.scale ∧ f.fast) ∨ (f.scale ∧ f.slow) ∨ (f.fast ∧ f.slow)

theorem full_ends {f : Free} (h : twoFree f) (e : V) : e ∈ ends f := by
  rw [ends_iff]
  rcases h with ⟨a,b⟩|⟨a,b⟩|⟨a,b⟩|⟨a,b⟩|⟨a,b⟩|⟨a,b⟩
  · exact ⟨0,e 1-e 0,(e 1+e 0)/2,by simp [a,b]; constructor <;> ring⟩
  · exact ⟨vec (-(e 0+e 1)/2,0),2*e 1,0,by simp [a,b,vec]; ring⟩
  · exact ⟨vec (0,-(e 0+e 1)/2),-2*e 0,0,by simp [a,b,vec]; constructor <;> ring⟩
  · exact ⟨vec ((e 1-e 0)/2,0),0,e 1,by simp [a,b,vec]; ring⟩
  · exact ⟨vec (0,(e 0-e 1)/2),0,e 0,by simp [a,b,vec]; ring⟩
  · exact ⟨vec (-e 0/2,-e 1/2),0,0,by simp [a,b,vec]; constructor <;> ring⟩

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) (f : Free)

def oracleFit (n : ℕ) (w : Ω) :=
  (vec (oracle (leftGaps s (1/2) (1/2)) half_domain n w,
    oracle (rightGaps s (1/2) (1/2)) half_domain n w), bestShape f (scores s n w))

theorem oracleFit_max (h : twoFree f) :
    ∀ᶠ i in highProbability P, oracleFit s f i.1 i.2 ∈ region s f i.1 i.2 ∧
      IsMaxOn (value s i.1 i.2) (region s f i.1 i.2) (oracleFit s f i.1 i.2) := by
  filter_upwards [oracle_max (leftGaps s (1/2) (1/2)) half_domain,
    oracle_max (rightGaps s (1/2) (1/2)) half_domain] with i ha hb
  have hx := fit_spec shapeInfo (shapes f) (scores s i.1 i.2).2.2
  refine ⟨⟨⟨full_ends h _,ha.1,hb.1⟩,hx.1⟩, ?_⟩
  intro y hy
  exact sub_le_sub (add_le_add (ha.2 hy.1.2.1) (hb.2 hy.1.2.2)) (hx.2 hy.2)

theorem oracleFit_limit (h : twoFree f) (hm : ∀ i, Measurable (s.obs i)) :
    TendstoInDistribution (fun n w ↦ (oracleFit s f n w, value s n w (oracleFit s f n w)))
      atTop (report f) (fun _ ↦ P) law := by
  let A := leftGaps s (1/2) (1/2)
  let B := rightGaps s (1/2) (1/2)
  have ha := (oracle_limit A half_domain (fun i ↦
    (measurable_gap _ _).comp (measurable_inside.comp (hm i)))).forall_aemeasurable
  have hb := (oracle_limit B half_domain (fun i ↦
    (measurable_gap _ _).comp ((measurable_const.sub measurable_inside).comp (hm i)))).forall_aemeasurable
  have hz := (joint_score s).forall_aemeasurable
  have hx := fun n ↦ (continuous_shape f).measurable.comp_aemeasurable (hz n)
  refine comparison_limit s f ?_ ?_ (comparison_of_max s f (oracleFit_max s f h))
  · intro n
    have hv : Continuous vec := by
      unfold vec
      apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
      apply continuous_pi
      intro i
      fin_cases i <;> simp <;> fun_prop
    exact (hv.measurable.comp_aemeasurable ((ha n).fst.prodMk (hb n).fst)).prodMk (hx n)
  · intro n
    exact ((ha n).snd.add (hb n).snd).sub ((continuous_criterion J).measurable.comp_aemeasurable
      ((hz n).snd.snd.prodMk (hx n)))

end Asymptotics.FKMLDouble
