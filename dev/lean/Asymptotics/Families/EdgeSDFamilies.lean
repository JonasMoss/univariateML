module

public import Asymptotics.Families.EdgeSDTransfer
public import Asymptotics.Families.EdgeSDVariance
public import Asymptotics.Families.EdgeSDReport

set_option linter.style.header false

/-! # Global half-GED and half-Student fits with SD and shape held

Optimize over the full quadratic equation, including any second
positive root. The edge law is unchanged from fitting with shape
alone held. Both orders of broad-width displacement and the optimized
gain are functions of the same Poisson arrivals.

## Deviations

The result is pointwise in oriented units, with finite held shape
and Student df strictly above two. The maximum includes zero narrow
width. The opposite half is excluded with probability tending to one.
-/

@[expose] public section

open MeasureTheory ProbabilityTheory Set Filter Topology Real
namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
    {L : ℝ → ℝ → ℝ} {φ f : ℝ → ℝ} {c q v I : ℝ}

/-- In the original chart the feasible broad width need not be a function
of narrow width. All comparisons below use the full restriction. -/
def SDFitLaw {ν : Measure ℝ} (s : IIDSample P ν) (l φ : ℝ → ℝ) (c q : ℝ) : Prop :=
  OppositeExcluded s φ ∧
  (∃ D A r, RestrictedFit s l φ c (sdSet q) D A r) ∧
  ∃ a : (ℕ → ℝ) → Option (ℝ × ℝ), Measurable a ∧
    (∀ᵐ w ∂spacingLaw, a w ∈ winners l (clock w) ∧
      ∀ j ∈ winners l (clock w), j = a w) ∧
    (∀ D A r, HeldFit s l φ c D A r → EdgeMarginal s c D A a) ∧
    ∀ D A r, RestrictedFit s l φ c (sdSet q) D A r →
      EdgeMarginal s c D A a ∧ TendstoInDistribution (sdSample s l φ c q D A r) atTop
        (sdResult l q a) (fun _ ↦ P) spacingLaw

theorem Family.sd_fit_law (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    (hd : RadialLoss (L v) φ c) (hb : BroadExpansion s φ f c I) (hI : 0 < I)
    (hs : ScoreMoments (halfLaw (L v) c) (scalarScore f) (scalarInfo I))
    (hm : StrictMonoOn φ (Ici 0)) (hsel : HardSelection s (L v) φ c)
    (hf : ScaleFlat s φ) (hh : FitLaw s (L v) φ c I) (q : ℝ) :
    SDFitLaw s (L v) φ c q := by
  obtain ⟨a, ha, hw, _⟩ := hh.2.2
  refine ⟨hh.1, h.restricted_exists hd s (sdSet_closed q) (sdSet_zero q),
    a, ha, hw, hh.edge_of_choice hw, ?_⟩
  intro D A r fit
  have ht := (fit.sd_graph h hd).width_limit h hd hb hI hs hm hsel hf
    (sdRoot_zero q) (sdRoot_lip q) ha hw
  have hquad : Tendsto (fun n : ℕ ↦ P {ω | ¬ SDQuad q (A n ω / n)
      (exp (r n ω / sqrt n))}) atTop (𝓝 0) := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds fit.exact
      (fun _ ↦ bot_le) (fun _ ↦ measure_mono ?_)
    exact fun _ hbad he ↦ hbad he.2.1
  have hu := sd_limit h ha ht hquad
  refine ⟨EdgeMarginal.of_limit ?_, hu⟩
  exact hu.continuous_comp
    (continuous_fst.fst.fst.prodMk (continuous_fst.fst.snd.fst.prodMk
      (continuous_fst.fst.snd.snd.snd.prodMk continuous_fst.snd.fst)))

theorem power_sd_fit_limit (hv : 0 < v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) :
    SDFitLaw s (power (powerScale v) v) (powPhi v) (powerScale v)
      (sdRatio (halfLaw (power (powerScale v) v) (powerScale v))) :=
  (power_family hv).sd_fit_law s (power_radial hv) (power_broad hv s) hv
    (power_moments hv) (powPhi_strict hv) (power_selection hv s)
    (power_scale_flat hv s) (power_fit_limit hv s) _

theorem student_sd_fit_limit (hv : 2 < v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v))) :
    SDFitLaw s (student (studentScale v) v) (stuPhi v) (studentScale v)
      (sdRatio (halfLaw (student (studentScale v) v) (studentScale v))) := by
  have hp : 0 < v := by linarith
  exact (student_family hp).sd_fit_law s (student_radial hp) (student_broad hp s)
    (by positivity) (student_moments hp) (stuPhi_strict hp) (student_selection hp s)
    (student_scale_flat hp s) (student_fit_limit hp s) _

end Asymptotics.ThinEdge
