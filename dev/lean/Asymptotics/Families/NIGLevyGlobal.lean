module

public import Asymptotics.Families.NIGLevyConsistent
public import Asymptotics.Families.NIGLevyApproxDecision
public import Asymptotics.Families.NIGLevyGain
import Mathlib.Tactic

set_option linter.style.header false

/-! # The fitted tempering rate at Lévy truth

For every global finite near-maximizer the n²-scaled rate and n-scaled
exponent use the same squared Gaussian. These two limits and the
doubled tempering contrast are independent of the Gaussian score that
drives the noise quadratic. The threshold may be fixed at truth or free.

## Deviations

We allow 1/n error on the total log likelihood. The contrast holds the
other fitted coordinates fixed. The Gaussian decision belongs to the
score quadratic. The root-n base fit and the exact finite versus IG
decision are separate questions.
-/

@[expose] public section
open Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.NIG2Escape
namespace Asymptotics.NIGLevyFit
open NIGIGOrientation NIGContinuationIGLaw NIGLevyProfile NIGLevyScore

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ} {h ε μ : ℝ} {held : Bool} {s : IIDSample P ν}
  {m : EstimatorSequence Ω Param}
  (he : ε = 1 ∨ ε = -1) (hh : 0 < h)
  (hl : HasLaw (fun x : ℝ ↦ ε * (x - μ)) (law h 0) ν)

theorem physical_eta {p : Param} (hp : p ∈ feasible) :
    eta (p.1*p.2.2.1^2) p.1⁻¹ (p.1 - |p.2.1|) = p.2.2.1 * √(p.1^2 - p.2.1^2) := by
  have ha : 0 < p.1 := (abs_nonneg _).trans_lt hp.2
  have hd := hp.1
  have hu : p.1*p.2.2.1^2 * (2*(p.1 - |p.2.1|) - p.1⁻¹*(p.1 - |p.2.1|)^2) =
      p.2.2.1^2 * (p.1^2 - p.2.1^2) := by
    field_simp
    nlinarith only [sq_abs p.2.1]
  rw [eta,hu,sqrt_mul (sq_nonneg _),sqrt_sq hd.le]

include he hh hl

theorem joint (hm : Near held μ s m) {d : ℕ} {S : ℝ → EuclideanSpace ℝ (Fin d)}
    {J : Matrix (Fin d) (Fin d) ℝ} (mom : ScoreMoments (law h 0) S J) (i : Fin d) :
    NIGLevyDecision.JointLaw (sample hl s) hh (fittedBase (estimate ε μ m))
      (fittedRate (estimate ε μ m)) S J i := by
  have ho := transport he hl s held m hm
  exact NIGLevyDecision.near_joint hh _ _ _ (consistent hh ho)
    (fun n ↦ (base_meas _ n).aemeasurable) (fun n ↦ (rate_meas _ n).aemeasurable)
    (profiled hh ho) mom i

theorem free (hm : Near false μ s m) :
    NIGLevyDecision.JointLaw (sample hl s) hh (fittedBase (estimate ε μ m))
      (fittedRate (estimate ε μ m)) (score h) (information h) 2 :=
  joint he hh hl hm (scoreMoments hh) 2

theorem fixed (hm : Near true μ s m) :
    NIGLevyDecision.JointLaw (sample hl s) hh (fittedBase (estimate ε μ m))
      (fittedRate (estimate ε μ m)) (heldScore h) (heldInformation h) 1 :=
  joint he hh hl hm (held_scoreMoments hh) 1

theorem rate_exponent (hm : Near held μ s m) :
    TendstoInDistribution (fun n ω ↦
      let p := m.estimate n ω
      ((n:ℝ)^2 * (p.1 - |p.2.1|), (n:ℝ) * eta (p.1*p.2.2.1^2) p.1⁻¹ (p.1 - |p.2.1|)))
      atTop (fun g ↦ (g^4 / (2*h),g^2)) (fun _ ↦ P) (gaussianReal 0 1) := by
  let _ := NIGLevyLaw.probability hh
  have hlim := (joint he hh hl hm (scoreMoments hh) 2).1.continuous_comp
    (continuous_snd.fst.prodMk continuous_snd.snd.fst)
  have hpair := (NIGLevyGain.joint hh).fun_comp
    (measurePreserving_fst (μ := law h 0) (ν := multivariateGaussian 0 (information h))).hasLaw
  have hraw : (fun n ω ↦
      let p := m.estimate n ω
      ((n:ℝ)^2 * (p.1 - |p.2.1|), (n:ℝ) * eta (p.1*p.2.2.1^2) p.1⁻¹ (p.1 - |p.2.1|))) =
      fun n ω ↦ let e := estimate ε μ m
        let v := report (data (sample hl s) n ω) (fittedBase e n ω) (fittedRate e n ω)
        (v.1,v.2.1) := by
    funext n ω
    rcases he with rfl | rfl <;>
      simp [report,estimate,orient,fittedBase,fittedRate,NIGSecondIGTrace.chart]
  rw [hraw]
  refine ⟨hlim.forall_aemeasurable,by fun_prop,?_⟩
  convert hlim.tendsto using 1
  simp [target,← hpair.map_eq,Function.comp_def]

end Asymptotics.NIGLevyFit
