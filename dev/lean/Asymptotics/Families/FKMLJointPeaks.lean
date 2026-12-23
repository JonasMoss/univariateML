module

public import Asymptotics.Families.FKMLJointGainLaw
public import Asymptotics.Convex.RandomDomainPair
import all Asymptotics.Edge.General
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Passing from the two likelihood processes to their optimized gains

Each sample criterion has a maximizer at the pole score root. Use the
paired random-domain theorem to retain both maximizers, their values and
the joint shape influence throughout the optimization.

## Deviations
The finite-dimensional convergence of the two ratios and the score is
an input here. Maximizers in this module optimize the power criteria.
-/

@[expose] public section
noncomputable section
open Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.FKMLFractional Asymptotics.FKMLGlobal Asymptotics.Face
open Asymptotics.Edge Asymptotics.Endpoint
namespace Asymptotics.FKMLJoint

attribute [local instance] poissonLaw_probability
variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

def region (t r : ℝ) (s : IIDSample P (gapLaw t r)) (n : ℕ) (w : Ω) :=
  {z | feasible (scale 1 (1 / t) n) n (fun j ↦ s.obs j w) z}

def objective (t r : ℝ) (s : IIDSample P (gapLaw t r)) (n : ℕ) (w : Ω) (z : ℝ) :=
  Window.sampleLog 1 (1 / t) s z n w

def root (ht : t ∈ Frac) (hr : r ∈ Frac) (s : IIDSample P (gapLaw t r)) :=
  poleFit ⟨by linarith [ht.1],ht.2⟩ ⟨by linarith [hr.1],hr.2.le⟩ s

omit [IsProbabilityMeasure P] in
theorem root_measurable (ht : t ∈ Frac) (hr : r ∈ Frac)
    (s : IIDSample P (gapLaw t r)) (n : ℕ) :
    AEMeasurable (fun w ↦ (root ht hr s n w, objective t r s n w (root ht hr s n w))) P := by
  have hm : AEMeasurable (root ht hr s n) P :=
    ae_poleFit ⟨by linarith [ht.1],ht.2⟩ ⟨by linarith [hr.1],hr.2.le⟩ s n
  have ho (i) := (s.law i).aemeasurable
  apply hm.prodMk
  unfold objective Window.sampleLog Window.logMark Window.sampleDistance
  fun_prop

omit [IsProbabilityMeasure P] in
theorem root_success (ht : t ∈ Frac) (hr : r ∈ Frac) (s : IIDSample P (gapLaw t r)) :
    Tendsto (fun n ↦ P {w | ¬ (ConcaveOn ℝ (region t r s n w) (objective t r s n w) ∧
      root ht hr s n w ∈ region t r s n w ∧ IsMaxOn (objective t r s n w)
        (region t r s n w) (root ht hr s n w))}) atTop (𝓝 0) := by
  have ht' : t ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1], ht.2⟩
  have hr' : r ∈ Icc (-1 : ℝ) 1 := ⟨by linarith [hr.1], hr.2.le⟩
  refine tendsto_const_nhds.congr' ?_
  filter_upwards [eventually_gt_atTop 0] with n hn
  symm
  apply ae_iff.mp
  have hobs : ∀ᵐ w ∂P, ∀ i, 0 < s.obs i w := by
    apply ae_all_iff.mpr
    intro i
    exact ((s.law i).ae_iff (by fun_prop : Measurable (fun x : ℝ ↦ 0 < x))).mpr
      (gap_pos_ae ht'.1 hr')
  filter_upwards [hobs] with w hw
  have hs := poleFit_spec ht' hr' s hn w
  exact ⟨canonical_concave (exponent ht).1 s hn (fun i _ ↦ hw i),hs.1,
    score_optimal (exponent ht).1 s hn (fun i _ ↦ hw i) hs.1 hs.2⟩

def limitRegion (t : ℝ) (z : PoissonSpace) := {v | poissonFeasible (1 / t) z v}

def FiniteLaw (s : IIDSample P unitLaw) (t r : ℝ) : Prop :=
  ∀ (m : ℕ) (v u : Fin m → ℝ), TendstoInDistribution
    (fun n w ↦ ((fun i ↦ RandomDomain.ratio (region t r (leftGaps s t r) n w)
        (objective t r (leftGaps s t r) n w) (v i)),
      (fun i ↦ RandomDomain.ratio (region r t (rightGaps s t r) n w)
        (objective r t (rightGaps s t r) n w) (u i)), normalizedScore s (influence t r) n w))
    atTop (fun z : Experiment ↦
      ((fun i ↦ RandomDomain.ratio (limitRegion t z.1) (poissonLogLimit (1 / t) z.1) (v i)),
       (fun i ↦ RandomDomain.ratio (limitRegion r z.2.1) (poissonLogLimit (1 / r) z.2.1) (u i)),
       z.2.2)) (fun _ ↦ P) (experimentLaw t r)

theorem optimized_joint (s : IIDSample P unitLaw) (ht : t ∈ Frac) (hr : r ∈ Frac)
    (hf : FiniteLaw s t r) :
    TendstoInDistribution
      (fun n w ↦ (((roots s ht hr n w).1,
          objective t r (leftGaps s t r) n w (roots s ht hr n w).1),
        ((roots s ht hr n w).2, objective r t (rightGaps s t r) n w (roots s ht hr n w).2),
        normalizedScore s (influence t r) n w))
      atTop (fun z : Experiment ↦ (peak (1 / t) z.1,peak (1 / r) z.2.1,z.2.2))
      (fun _ ↦ P) (experimentLaw t r) := by
  have h₁ : QuasiMeasurePreserving (fun z : Experiment ↦ z.1) (experimentLaw t r)
      (poissonLaw (1 / t)) := Measure.quasiMeasurePreserving_fst
  have h₂ : QuasiMeasurePreserving (fun z : Experiment ↦ z.2.1) (experimentLaw t r)
      (poissonLaw (1 / r)) :=
    Measure.quasiMeasurePreserving_fst.comp Measure.quasiMeasurePreserving_snd
  refine RandomDomain.pair_law
    (b := fun z : Experiment ↦ poissonRoot (1 / t) z.1)
    (b' := fun z : Experiment ↦ poissonRoot (1 / r) z.2.1)
    (S := fun z : Experiment ↦ limitRegion t z.1)
    (S' := fun z : Experiment ↦ limitRegion r z.2.1)
    (F := fun z : Experiment ↦ poissonLogLimit (1 / t) z.1)
    (F' := fun z : Experiment ↦ poissonLogLimit (1 / r) z.2.1)
    hf (root_measurable ht hr _) ?_ (root_success ht hr _)
      ?_ (root_measurable hr ht _) ?_ (root_success hr ht _) ?_
  · exact (peak_measurable (exponent ht).1 (exponent ht).2).comp_quasiMeasurePreserving h₁
  · filter_upwards [h₁.ae (TwoEndpoint.fractional (exponent ht).1 (exponent ht).2)] with z hz
    exact ⟨hz.isOpen,hz.cont,hz.mem,hz.strict⟩
  · exact (peak_measurable (exponent hr).1 (exponent hr).2).comp_quasiMeasurePreserving h₂
  · filter_upwards [h₂.ae (TwoEndpoint.fractional (exponent hr).1 (exponent hr).2)] with z hz
    exact ⟨hz.isOpen,hz.cont,hz.mem,hz.strict⟩

end Asymptotics.FKMLJoint
