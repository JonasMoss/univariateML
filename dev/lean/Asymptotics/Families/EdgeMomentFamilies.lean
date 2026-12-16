module

public import Asymptotics.Families.EdgeMomentReport
public import Asymptotics.Families.EdgeMomentSelection
public import Asymptotics.Families.EdgeMomentMean
public import Asymptotics.Families.EdgeMomentJoin
public import Asymptotics.Families.EdgeMomentFlat
public import Asymptotics.Families.EdgeMomentExist
public import Asymptotics.Families.EdgeFitCompare

set_option linter.style.header false

/-! # Global half-GED and half-Student fits with mean and shape held

The scale equation removes the Gaussian term. The join, width,
exact hard decision and first depth have the same limiting distribution
as when only shape is held. The broad width has an edge-rate limit too.

## Deviations

The observations are in oriented units. The finite-variance Student
application has df above two. The chart includes the hard edge and
excludes the opposite half, which is asymptotically uncompetitive.
The joint law is pointwise at each fixed truth.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L : ℝ → ℝ → ℝ} {φ f : ℝ → ℝ} {c H v I : ℝ}

def MeanFitLaw {ν : Measure ℝ} (s : IIDSample P ν) (l φ : ℝ → ℝ) (c H : ℝ) : Prop :=
  OppositeExcluded s φ ∧
  (∃ D A r, MomentFit s l φ c (meanScale c H) D A r) ∧
  ∃ a : (ℕ → ℝ) → Option (ℝ × ℝ), Measurable a ∧
    (∀ᵐ w ∂spacingLaw, a w ∈ winners l (clock w) ∧
      ∀ j ∈ winners l (clock w), j = a w) ∧
    (∀ D A r, HeldFit s l φ c D A r → EdgeMarginal s c D A a) ∧
    ∀ D A r, MomentFit s l φ c (meanScale c H) D A r →
      EdgeMarginal s c D A a ∧ TendstoInDistribution (meanSample s l φ c D A r) atTop
        (meanResult l c H a) (fun _ ↦ P) spacingLaw

theorem Family.mean_fit_law (h : Family L c v) (hH : 0 < H)
    (s : IIDSample P (halfLaw (L v) c))
    (hd : RadialLoss (L v) φ c) (hb : BroadExpansion s φ f c I) (hI : 0 < I)
    (hs : ScoreMoments (halfLaw (L v) c) (scalarScore f) (scalarInfo I))
    (hsel : MomentSelection s (L v) φ c (meanScale c H))
    (hh : FitLaw s (L v) φ c I) :
    MeanFitLaw s (L v) φ c H := by
  have hc : ∀ n, Continuous (Function.uncurry (meanScale c H n)) := by
    intro n
    unfold Function.uncurry meanScale
    fun_prop
  have hz : ∀ n, meanScale c H n 0 0 = 1 := by simp [meanScale]
  obtain ⟨e, he, he'⟩ := mean_smallScale h.peak hH
  obtain ⟨a, ha, hw, _⟩ := hh.2.2
  refine ⟨hh.1, h.moment_exists hd s hc hz, a, ha, hw, hh.edge_of_choice hw, ?_⟩
  intro D A r fit
  have ht := fit.mean_limit h ha (fit.full_limit h hd hb hI hs hz hsel he he' ha hw)
  refine ⟨EdgeMarginal.of_limit ?_, ht⟩
  exact ht.continuous_comp
    (continuous_fst.fst.fst.prodMk (continuous_fst.fst.snd.fst.prodMk
      (continuous_fst.fst.snd.snd.snd.prodMk continuous_fst.snd.fst)))

theorem power_mean_fit_limit (hv : 0 < v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) :
    MeanFitLaw s (power (powerScale v) v) (powPhi v) (powerScale v)
      (∫ x, x ∂halfLaw (power (powerScale v) v) (powerScale v)) :=
  (power_family hv).mean_fit_law (power_mean_pos hv) s (power_radial hv) (power_broad hv s)
    hv (power_moments hv)
    ((power_family hv).moment_selection (power_mean_pos hv) s
      (power_loss hv (powerScale_pos hv)).pos (fun _ hρ ↦ power_join_envelope hv hρ)
      (power_join_slope hv s) (power_scale_flat hv s))
    (power_fit_limit hv s)

theorem student_mean_fit_limit (hv : 2 < v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v))) :
    MeanFitLaw s (student (studentScale v) v) (stuPhi v) (studentScale v)
      (∫ x, x ∂halfLaw (student (studentScale v) v) (studentScale v)) := by
  have hp : 0 < v := by linarith
  exact (student_family hp).mean_fit_law (student_mean_pos hv) s (student_radial hp)
    (student_broad hp s) (by positivity) (student_moments hp)
    ((student_family hp).moment_selection (student_mean_pos hv) s
      (student_loss hp (studentScale_pos hp)).pos (fun _ hρ ↦ student_join_envelope hp hρ)
      (student_join_slope hp s) (student_scale_flat hp s))
    (student_fit_limit hp s)

end Asymptotics.ThinEdge
