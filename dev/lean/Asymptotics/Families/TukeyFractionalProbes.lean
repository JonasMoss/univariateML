module

public import Asymptotics.Families.TukeyFractionalReport
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Edge.General
import all Asymptotics.Edge.TwoEndpoint
import all Asymptotics.Families.TukeyShapeLAN
import all Asymptotics.Families.TukeyJointReport
import all Asymptotics.Families.TukeyJointChart
import all Asymptotics.Families.TukeyJointUnique
import all Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Families.TukeyWideWald
import all Asymptotics.Families.TukeyFractionalPhysical
import all Asymptotics.Families.TukeyFractionalLocation
import all Asymptotics.Families.TukeySubuniformEdge
import all Asymptotics.Families.TukeyShapeTransfer
public import Asymptotics.Threshold.Extreme
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Likelihood tests interleaved with support indicators

The physical ratios and binary support decisions at additional rational
thresholds use the same two endpoint processes. Retaining the decisions
lets us recover both sample minima jointly with the optimizer.

## Deviations

Only finite collections of tests are required.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Endpoint Asymptotics.Edge Asymptotics.Edge.TwoEndpoint
namespace Asymptotics.TukeyLambdaRegular.Joint.Fractional
open Asymptotics.TukeyLambdaRegular.Fractional
attribute [local instance] poissonLaw_probability
variable {k n : ℕ} {e : Fin k ↪ Fin 3} {l : ℝ} {p : V}

open Edge.Window
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

abbrev Index := ℕ ⊕ ℚ ⊕ ℚ

def pointAt (t : ℕ → plane e) : Index → E
  | .inl i => (t i).val
  | .inr (.inl q) => (-(q:ℝ),0,0)
  | .inr (.inr q) => (0,-(q:ℝ),0)

def readAt (i : Index) (y a b : ℝ) :=
  match i with
  | .inl _ => y
  | .inr (.inl _) => a
  | .inr (.inr _) => b

def obsAt (h0 : 0 < l) (h1 : l < 1) (s : IIDSample P (law (subuniformParam l)))
    (t : ℕ → plane e) (n : ℕ) (ω : Ω) (i : Index) :=
  let x := pointAt t i
  readAt i (physicalRatio s x.1 x.2.1 (shift e l n x).2.2 n ω)
    (sampleRecord 1 (1/l) s (fun j ↦ (pointAt t j).1) n ω i).1
    (sampleRecord 1 (1/l) (subuniformReflectedSample h0 h1 s)
      (fun j ↦ (pointAt t j).2.1) n ω i).1

def limAt (h0 : 0 < l) (t : ℕ → plane e) (w : Space) (i : Index) :=
  let x := pointAt t i
  readAt i (poissonLikelihoodLimit (1/l) w.1 x.1 * poissonLikelihoodLimit (1/l) w.2.1 x.2.1 *
      exp (x.2.2*w.2.2 - MovingShape.info l h0*x.2.2^2/2))
    (limitRecord (1/l) (fun j ↦ (pointAt t j).1) w.1 i).1
    (limitRecord (1/l) (fun j ↦ (pointAt t j).2.1) w.2.1 i).1

omit [IsProbabilityMeasure P] in
theorem obsAt_test (h0 : 0 < l) (h1 : l < 1) (s : IIDSample P (law (subuniformParam l)))
    (t : ℕ → plane e) (hn : 0 < n) (ω : Ω) (i : ℕ) :
    obsAt h0 h1 s t n ω (.inl i) = test s e n ω (t i) := by
  let x := (t i).val
  have he : l + (shift e l n x).2.2 / √(n : ℝ) = (chart e l n x).1 := by
    by_cases h : 1 ∈ range e
    · simp [shift,chart,h]
    simp only [shift,chart,h,↓reduceIte,slope]
    field_simp
    ring
  change trial l (l + (shift e l n x).2.2 / √(n : ℝ)) (left l n x) (right l n x)
    (fun j : Fin n ↦ s.obs j ω) = _
  rw [he]
  rfl

theorem probes_joint (hl : 1 / 2 < l) (h1 : l < 1)
    (s : IIDSample P (law (subuniformParam l))) (t : ℕ → plane e)
    {d : ℕ} (I : Fin d → Index) :
    let h0 : 0 < l := by linarith
    TendstoInDistribution (fun n ω i ↦ obsAt h0 h1 s t n ω (I i)) atTop
      (fun w i ↦ limAt h0 t w (I i)) (fun _ ↦ P) (experiment h0) := by
  intro h0
  let u i := (pointAt t (I i)).1
  let v i := (pointAt t (I i)).2.1
  let z i := (pointAt t (I i)).2.2
  let q := fun n i ↦ (shift e l n (pointAt t (I i))).2.2
  have hq : Tendsto q atTop (𝓝 z) := by
    apply tendsto_pi_nhds.mpr
    intro i
    by_cases h : 1 ∈ range e
    · simp [q,shift,h,z]
    have hz : z i = 0 := by
      unfold z
      rcases I i with j|j
      · exact (t j).property.2.1 h
      rcases j with j|j <;> rfl
    rw [hz]
    simpa [q,shift,h] using (((sqrt_ratio hl).neg.mul_const l).mul_const
      (((pointAt t (I i)).1+(pointAt t (I i)).2.1)/2))
  let g := fun (p : Record (Fin d) × (Fin d → ℝ)) i ↦
    readAt (I i) (factor h0 p.2 p.1 i) (p.1.1 i).1 (p.1.2.1 i).1
  have hg : Continuous g := by
    apply continuous_pi
    intro i
    unfold g readAt factor Edge.Window.ratio
    split <;> fun_prop
  have hq' : TendstoInMeasure P (fun n _ ↦ q n) atTop (fun _ ↦ z) :=
    tendstoInMeasure_of_tendsto_ae (fun _ ↦ aestronglyMeasurable_const) (ae_of_all _ fun _ ↦ hq)
  have h := (records_joint hl h1 s u v).continuous_comp_prodMk_of_tendstoInMeasure_const
    hg hq' (fun _ ↦ aemeasurable_const)
  have heq : (fun w ↦ g (Asymptotics.TukeyLambdaRegular.Fractional.limit l u v w,z)) =
      fun w i ↦ limAt h0 t w (I i) := by
    funext w i
    simp only [g,factor,Asymptotics.TukeyLambdaRegular.Fractional.limit,ratio_limit]
    rfl
  change TendstoInDistribution (fun n w ↦ g (data h0 h1 s u v n w,q n))
    atTop (fun w ↦ g (Asymptotics.TukeyLambdaRegular.Fractional.limit l u v w,z))
    (fun _ ↦ P) (experiment h0) at h
  rw [heq] at h
  refine tendstoInDistribution_of_tendstoInMeasure_sub _ _ h ?_ ?_
  · apply TwoEndpoint.finite_error
    intro i
    have hi := boundedInProbability_of_limit (h.continuous_comp (continuous_apply i))
    change TendstoInMeasure P (fun n w ↦ obsAt h0 h1 s t n w (I i) -
      g (data h0 h1 s u v n w,q n) i) atTop 0
    apply TwoEndpoint.ratio_error hi
    intro ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds
      (physical_comparison hl h1 s u v z q hq i ε hε) (fun _ ↦ bot_le) ?_
    intro n
    apply measure_mono
    rintro ω hn ⟨a,ha,he⟩
    apply hn
    change ∃ b : ℝ, |b| < ε ∧ obsAt h0 h1 s t n ω (I i) =
      g (data h0 h1 s u v n ω,q n) i * exp b
    change ∃ b : ℝ, |b| < ε ∧
      readAt (I i) (physicalRatio s (u i) (v i) (q n i) n ω)
        ((data h0 h1 s u v n ω).1 i).1 ((data h0 h1 s u v n ω).2.1 i).1 = _
    unfold g readAt
    split
    · exact ⟨a,ha,he⟩
    · exact ⟨0,by simpa using hε,by simp⟩
    · exact ⟨0,by simpa using hε,by simp⟩
  · intro n
    apply AEMeasurable.of_eval
    intro i
    have hm := (records_joint hl h1 s u v).forall_aemeasurable n
    have hx : AEMeasurable (fun w (j : Fin n) ↦ s.obs j w) P :=
      AEMeasurable.of_eval fun j ↦ (s.law j).aemeasurable
    change AEMeasurable (fun ω ↦
      readAt (I i) (physicalRatio s (u i) (v i) (q n i) n ω)
        ((data h0 h1 s u v n ω).1 i).1 ((data h0 h1 s u v n ω).2.1 i).1) P
    generalize I i = j
    rcases j with j|j
    · exact (trial_measurable h0 h1 _ _ _ n).comp_aemeasurable hx
    rcases j with j|j
    · exact ((measurable_pi_apply i).comp_aemeasurable hm.fst).fst
    · exact ((measurable_pi_apply i).comp_aemeasurable hm.snd.fst).fst

end Asymptotics.TukeyLambdaRegular.Joint.Fractional
