module

public import Asymptotics.Families.SkewTHalfChart
public import Asymptotics.Families.SkewTHalfGlobal
public import Asymptotics.Families.SkewTHalfCone
public import Asymptotics.Families.SkewTHalfCenter

set_option linter.style.header false

/-! # Projected scores and the standardized minimum

The iid smoothing law already gives the joint limit of the sample minimum
and the projected score. Standardization leaves the score unchanged, so
the shift to the standardized minimum also costs only a term vanishing
in probability at every scale.

## Deviations

These results concern the projected score. Identifying it with the local
coordinates of a fitted maximizer requires a separate comparison.
-/

@[expose] public section
open Real Set Filter Topology MeasureTheory ProbabilityTheory
namespace Asymptotics.SkewTHalfProxy
open HalfStudentFiniteTruth (Q)
open TwoPieceStudentRegular (V)
open Threshold (sampleMin)
open SkewTHalfAgreement (Report)
open SkewTHalfAttainment (globalFit)
open SkewTHalfCenter (centered)
open SkewTHalfChart (unit min_eq score_eq)
open SkewTHalfCone (proj continuous_proj)
open SkewTHalfLaw (Vec statistic limitLaw)
open SkewTHalfLocalization (low)
open SkewTHalfMoments (score)
open SkewTHalfQuantile (c c_pos)
open SkewTHalfWin (data)

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {b t : ℝ}

noncomputable def raw (s : IIDSample P (Q b t)) (n : ℕ) (ω : Ω) :=
  finNormalizedScore (score b t) (data s n ω)

theorem raw_eq (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (s : IIDSample P (Q b t))
    (n : ℕ) (ω : Ω) :
    raw s n ω = normalizedScore (unit hb ht s) (score 1 t) n ω := by
  rw [raw, normalizedScore_eq_fin]
  unfold finNormalizedScore
  apply congrArg
  apply Finset.sum_congr rfl
  intro i _
  exact score_eq hb ht (s.obs i.val ω)

variable [IsProbabilityMeasure P]

theorem close (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1) (s : IIDSample P (Q b t)) :
    TendstoInMeasure P (fun n ω ↦ centered t n (fun i ↦ (unit hb ht s).obs i ω)
      (sampleMin (unit hb ht s) n ω) - raw s n ω) atTop (fun _ ↦ 0) := by
  simp_rw [raw_eq hb ht s]
  exact SkewTHalfCenter.close ht (unit hb ht s)

theorem proxy_limit (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    TendstoInDistribution (fun (n : ℕ) ω ↦ ((n : ℝ) * sampleMin (unit hb ht s) n ω,
      proj t (raw s n ω))) atTop
      (fun z ↦ (z.1 0 / (b * c b t), proj t z.2)) (fun _ ↦ P) (limitLaw b t) := by
  let F (z : Report × Vec) := (z.1.1 / (b * c b t), proj t z.2)
  have hF : Continuous F :=
    (continuous_fst.fst.div_const _).prodMk ((continuous_proj t).comp continuous_snd)
  apply ((SkewTHalfLaw.joint hb ht s m hf).continuous_comp hF).congr
  case hZT => exact ae_of_all _ fun _ ↦ rfl
  intro n
  refine ae_of_all _ fun ω ↦ Prod.ext ?_ rfl
  change (n : ℝ) * c b t * low n (data s n ω) / (b * c b t) =
    (n : ℝ) * sampleMin (unit hb ht s) n ω
  rcases n.eq_zero_or_pos with hn | hn
  · simp [hn]
  rw [min_eq hb ht s hn]
  field_simp [(c_pos hb t).ne']

theorem tight (hb : 0 < b) (ht : t ∈ Icc (0 : ℝ) 1)
    (s : IIDSample P (Q b t)) (m : EstimatorSequence Ω V)
    (hf : Tendsto (fun n ↦ P {ω | ¬ globalFit s n ω (m.estimate n ω)}) atTop (𝓝 0)) :
    BoundedInProbability P (fun (n : ℕ) ω ↦ ((n : ℝ) * sampleMin (unit hb ht s) n ω,
      proj t (raw s n ω))) :=
  boundedInProbability_of_limit (proxy_limit hb ht s m hf)

end Asymptotics.SkewTHalfProxy
end
