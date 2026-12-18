module

public import Asymptotics.Families.TukeyFractionalExtremes
import all Asymptotics.Families.TukeyFractionalLocation
import all Asymptotics.Endpoint.PowerBeta
import all Asymptotics.Edge.General
import all Asymptotics.Edge.TwoEndpoint
import all Asymptotics.Families.TukeyShapeLAN
import all Asymptotics.Families.TukeyJointReport
import all Asymptotics.Families.TukeyJointChart
import all Asymptotics.Families.TukeyJointUnique
import all Asymptotics.Families.TukeyLambdaBase
import all Asymptotics.Families.TukeyWideWald
import all Asymptotics.Families.TukeyCriticalFit
import all Asymptotics.Families.TukeyGainMeasurable
import all Asymptotics.Families.TukeyLambdaHeld
import all Asymptotics.Families.TukeySubuniformEdge
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Global fractional Tukey MLE and optimized likelihood gain

One finite-test argument covers all four joint fits. The two Poisson
roots are pooled only with location held. The regular Gaussian score
contributes only when both shape and scale move.

## Deviations

Truth is fixed with shape in (1/2,1). At least one of scale and shape
is free. The maximizing requirement holds with probability tending to one.
Existence of a measurable sequence satisfying it is included.
-/

@[expose] public section
noncomputable section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
open Asymptotics.Endpoint Asymptotics.Edge Asymptotics.Edge.TwoEndpoint
namespace Asymptotics.TukeyLambdaRegular.Joint.Fractional
open Asymptotics.TukeyLambdaRegular.Fractional
attribute [local instance] poissonLaw_probability
variable {k n : ℕ} {e : Fin k ↪ Fin 3} {l : ℝ} {p : V}

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- Both optimized edge contrasts contribute to twice the gain. The
Gaussian square is present exactly when shape and scale are free. -/
theorem gain_formula (e : Fin k ↪ Fin 3) (h0 : 0 < l) (h1 : l < 1) (w : Space) :
    let b := peak e h0 w
    (limit e h0 w).2.2.2 =
      2 * poissonLogLimit (1/l) w.1 b.1 + 2 * poissonLogLimit (1/l) w.2.1 b.2.1 +
        if 1 ∈ range e ∧ 2 ∈ range e then w.2.2^2 / MovingShape.info l h0 else 0 := by
  intro b
  have hj : 0 < MovingShape.info l h0 :=
    physicalFixedEndpointShapeScore_variance_pos h0 h1
  change 2 * value h0 w b = _
  unfold value quadratic
  have hz : b.2.2 = if 1 ∈ range e ∧ 2 ∈ range e then
      w.2.2 / MovingShape.info l h0 else 0 := rfl
  rw [hz]
  split
  · field_simp
    ring
  · ring

/-- Joint law of the estimates, twice the log gain and the two scaled
minimum distances to the true endpoints for every measurable global
choice, allowing an exceptional event of probability tending to zero. -/
theorem joint_extremes (he : 1 ∈ range e ∨ 2 ∈ range e) (hp : 0 < p 1)
    (hl : 1 / 2 < p 2) (h1 : p 2 < 1) (s : IIDSample P (law p)) :
    let h0 : 0 < p 2 := by linarith
    (∃ m, Frechet.ExtendedMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' trialDomain e) m) ∧
    ∀ m, Frechet.ExtendedMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' trialDomain e) m →
      let Y := normalized hp h0 h1 s
      let R := subuniformReflectedSample h0 h1 Y
      TendstoInDistribution (fun n ω ↦ (estimates s m e n ω,
        rate (p 2) n * Threshold.sampleMin Y n ω,rate (p 2) n * Threshold.sampleMin R n ω))
        atTop (fun w ↦ (limit e h0 w,firstPoint (1/p 2) w.1,firstPoint (1/p 2) w.2.1))
        (fun _ ↦ P) (experiment h0) := by
  intro h0
  have hw : p ∈ trialDomain e := by
    unfold trialDomain
    split
    · exact ⟨hp,by linarith,h1.le⟩
    · exact ⟨hp,h1.le⟩
  refine ⟨(slice_global e hw h1 s).1,?_⟩
  intro m hm Y R
  obtain ⟨r,hr,hsel⟩ := selection_event e hp hl.le h1 s
  obtain ⟨t,ht⟩ := RandomDomain.exists_surrounds (plane e)
  obtain ⟨I,hI⟩ := exists_surjective_nat Index
  refine limit_of_finite_tests (D := Success s m e r)
    (X := fun n ω i ↦ obsAt h0 h1 Y t n ω (I i)) (Z := fun w i ↦ limAt h0 t w (I i))
    (fun d ↦ probes_joint hl h1 Y t (fun i : Fin d ↦ I i)) ?_ ?_ ?_ ?_
  · intro n
    exact (estimates_measurable s m e (trialDomain_wide e hw) n).prodMk
      (((Threshold.aemeasurable_sampleMin Y n).const_mul _).prodMk
        ((Threshold.aemeasurable_sampleMin R n).const_mul _))
  · exact (limit_measurable e hl h1).prodMk
      (((firstPoint_measurable _).comp measurable_fst).aemeasurable.prodMk
        ((firstPoint_measurable _).comp (measurable_fst.comp measurable_snd)).aemeasurable)
  · have h := hsel.add hm
    rw [zero_add] at h
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le'
      tendsto_const_nhds h (Eventually.of_forall fun _ ↦ bot_le) ?_
    filter_upwards [eventually_gt_atTop (0 : ℕ)] with n hn
    refine le_trans (measure_mono_ae ?_) (measure_union_le _ _)
    filter_upwards [MovingShape.observations h0 h1 Y] with ω hx
    intro hbad
    by_contra hh
    obtain ⟨hsel',hmax⟩ := not_or.mp hh
    exact hbad ⟨hn,not_not.mp hsel',not_not.mp hmax,hx⟩
  · have hpath := poissonContrast_ae ((one_lt_div h0).mpr h1)
      ((div_lt_iff₀ h0).mpr (by linarith))
    have hc : ∀ᵐ w ∂experiment h0, PoissonContrast (1/p 2) w.1 ∧
        PoissonContrast (1/p 2) w.2.1 := by
      unfold experiment
      exact (Measure.quasiMeasurePreserving_fst.ae hpath).and
        (Measure.quasiMeasurePreserving_snd.ae (Measure.quasiMeasurePreserving_fst.ae hpath))
    filter_upwards [peak_ae e hl h1,hc] with w hb hw
    intro N ω hN hg hv
    have H (i : Index) : Tendsto (fun j ↦ obsAt h0 h1 Y t (N j) (ω j) i)
        atTop (𝓝 (limAt h0 t w i)) := by
      obtain ⟨a,rfl⟩ := hI i
      exact hv a
    obtain ⟨hL,hR⟩ := read_marks h0 h1 Y t H
    have hn := fun j ↦ (hg j).pos
    refine Tendsto.prodMk_nhds (estimates_limit hp h0 h1 s m hl he hr ht hb hN hg ?_)
      ((minimum_limit Y h0 hw.1 hn hL).prodMk_nhds (minimum_limit R h0 hw.2 hn hR))
    intro i
    exact (H (.inl i)).congr fun j ↦ obsAt_test h0 h1 Y t (hn j) (ω j) i

/-- The joint law of the physical estimates and twice the log gain for
every measurable global choice, allowing an exceptional event of
probability tending to zero. -/
theorem global_law (he : 1 ∈ range e ∨ 2 ∈ range e) (hp : 0 < p 1)
    (hl : 1 / 2 < p 2) (h1 : p 2 < 1) (s : IIDSample P (law p)) :
    let h0 : 0 < p 2 := by linarith
    (∃ m, Frechet.ExtendedMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' trialDomain e) m) ∧
    ∀ m, Frechet.ExtendedMaximizes s (fun x z ↦ logE x (slice e p z))
      (slice e p ⁻¹' trialDomain e) m →
      TendstoInDistribution (estimates s m e) atTop (limit e h0) (fun _ ↦ P) (experiment h0) := by
  intro h0
  obtain ⟨hm,h⟩ := joint_extremes he hp hl h1 s
  exact ⟨hm,fun m hg ↦ (h m hg).continuous_comp continuous_fst⟩

end Asymptotics.TukeyLambdaRegular.Joint.Fractional
