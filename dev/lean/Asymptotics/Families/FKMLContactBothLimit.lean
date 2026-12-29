module

public import Asymptotics.Families.FKMLContactBothJoint
public import Asymptotics.Families.FKMLContactGapHeldClose
import Mathlib.Tactic

set_option linter.style.header false

/-! # All critical and fractional FKML fits with both shapes and a free endpoint, issue #142

The endpoint fluctuations and bivariate normal score are independent.
The shape projection accounts for the contact constraint and any hold on
location or scale. Shapes are reported in contact-first order on either side.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.FKMLFractional Asymptotics.FKMLCritical Asymptotics.Face
open Asymptotics.Endpoint Asymptotics.Edge
open Asymptotics.FKMLJoint (V info)
namespace Asymptotics.FKMLContact

attribute [local instance] poissonLaw_probability
local notation "c" => (1/2:ℝ)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    (s : IIDSample P unitLaw) {t : ℝ} {Q : ℕ → Ω → Chart} {f : Free}

theorem both_close (ht : t ∈ Ico (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hf : f.fast = true) (hb : f.slow = true)
    (hu : f.loc = true ∨ f.scale = true) : ShapesApprox s t f Q := by
  rcases f with ⟨l,r,a,b⟩
  change a = true at hf
  change b = true at hb
  subst a b
  cases l <;> cases r
  · simp at hu
  · exact held_close s false ht hm h
  · exact held_close s true ht hm h
  exact full_close s ht hm h

def criticalBothReport (f : Free) (z : ℝ × ℝ × V) :=
  bothReport c (bothProjection f c (z.1,z.2.1,z.2.2 0,z.2.2 1))

def fractionalBothReport (f : Free) (t : ℝ) (z : PoissonSpace × ℝ × V) :=
  bothReport t (bothProjection f t (z.2.1,poissonRoot (1/t) z.1,z.2.2 0,z.2.2 1))

theorem critical_both_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s c f Q) (hf : f.fast = true) (hb : f.slow = true)
    (hu : f.loc = true ∨ f.scale = true) :
    TendstoInDistribution (bothStat c Q) atTop (criticalBothReport f) (fun _ ↦ P)
      (contactLaw.prod ((gaussianReal 0 1).prod (multivariateGaussian 0 (info 1 c)))) := by
  have ht : c ∈ Ico c 1 := ⟨le_rfl,by norm_num⟩
  have ha := both_close s ht hm h hf hb hu
  exact both_joint s ht hm h hf hb hu (critical_both_raw s)
    (both_critical_close s hm h hf hb hu (both_shapes_tight s ht hm ha)) ha

theorem critical_both_right_limit (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s c f Q) (hf : f.fast = true) (hb : f.slow = true)
    (hu : f.loc = true ∨ f.scale = true) :
    TendstoInDistribution (rightBothStat c Q) atTop (orientBoth ∘ criticalBothReport f) (fun _ ↦ P)
      (contactLaw.prod ((gaussianReal 0 1).prod (multivariateGaussian 0 (info 1 c)))) :=
  orient_both_limit (critical_both_limit (orientedRight s)
    (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h) hf hb hu)

theorem fractional_both_limit (ht : t ∈ Ioo (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : GlobalFit s t f Q) (hf : f.fast = true) (hb : f.slow = true)
    (hu : f.loc = true ∨ f.scale = true) :
    TendstoInDistribution (bothStat t Q) atTop (fractionalBothReport f t) (fun _ ↦ P)
      ((poissonLaw (1/t)).prod (contactLaw.prod (multivariateGaussian 0 (info 1 t)))) := by
  have ht' : t ∈ Ico c 1 := ⟨ht.1.le,ht.2⟩
  refine both_joint s ht' hm h hf hb hu (fractional_both_raw s ht) ?_
    (both_close s ht' hm h hf hb hu)
  simp only [profileRate,ite_eq_right ht.1.ne']
  exact both_fractional_close s ht hm h hf hb hu

theorem fractional_both_right_limit (ht : t ∈ Ioo (1/2:ℝ) 1) (hm : ∀ n, AEMeasurable (Q n) P)
    (h : RightFit s t f Q) (hf : f.fast = true) (hb : f.slow = true)
    (hu : f.loc = true ∨ f.scale = true) :
    TendstoInDistribution (rightBothStat t Q) atTop (orientBoth ∘ fractionalBothReport f t)
      (fun _ ↦ P) ((poissonLaw (1/t)).prod (contactLaw.prod (multivariateGaussian 0 (info 1 t)))) :=
  orient_both_limit (fractional_both_limit (orientedRight s) ht
    (FKMLTransition.reflected_measurable hm) ((right_iff s).mp h) hf hb hu)

end Asymptotics.FKMLContact
