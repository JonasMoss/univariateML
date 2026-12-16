module

public import Asymptotics.Families.EdgeFitLimit
public import Asymptotics.Families.EdgeFitExist
public import Asymptotics.Families.EdgeOpposite

set_option linter.style.header false

/-! # Held-shape half-GED and half-Student maximum likelihood

For every positive fixed shape, there is a measurable fit that maximizes
with probability tending to one. Every such fit has the same joint law in
the limit. One spacing sequence determines the first depth, optimized edge
gain, join, width and hard decision. Independent Gaussian noise determines
the regular log-scale coordinate and its contribution to the gain.

## Deviations

The iid observations are in oriented half-law units. Both the join and
the two widths are free, including contact at zero thin width. The natural
coordinates apply even for Student shapes without finite second moment.
Moment constraints and shape estimation are outside these theorems.
-/

@[expose] public section

open MeasureTheory Filter

namespace Asymptotics.ThinEdge

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {L : ℝ → ℝ → ℝ} {φ f : ℝ → ℝ} {c v I : ℝ}

def FitLaw {ν : Measure ℝ} (s : IIDSample P ν) (l φ : ℝ → ℝ) (c I : ℝ) : Prop :=
  OppositeExcluded s φ ∧
  (∃ D A r, HeldFit s l φ c D A r) ∧
  ∃ a : (ℕ → ℝ) → Option (ℝ × ℝ), Measurable a ∧
    (∀ᵐ w ∂spacingLaw, a w ∈ winners l (clock w) ∧
      ∀ j ∈ winners l (clock w), j = a w) ∧
    ∀ D A r, HeldFit s l φ c D A r →
      TendstoInDistribution (fullSample s l φ c D A r) atTop
        (fullResult l a I) (fun _ ↦ P) (limitLaw I)

theorem Family.fit_law (h : Family L c v) (s : IIDSample P (halfLaw (L v) c))
    (hd : RadialLoss (L v) φ c) (hm : StrictMonoOn φ (Set.Ici 0))
    (hb : BroadExpansion s φ f c I) (hI : 0 < I)
    (hs : ScoreMoments (halfLaw (L v) c) (scalarScore f) (scalarInfo I))
    (hsel : HardSelection s (L v) φ c)
    (hw : ∀ᵐ w ∂spacingLaw, ∃! i, i ∈ winners (L v) (clock w)) :
    FitLaw s (L v) φ c I := by
  obtain ⟨a, ha, hwin⟩ := h.choice hw
  have hu : ∀ᵐ w ∂spacingLaw, a w ∈ winners (L v) (clock w) ∧
      ∀ j ∈ winners (L v) (clock w), j = a w := by
    filter_upwards [hw, hwin] with w hn hi
    exact ⟨hi, fun _ hj ↦ hn.unique hj hi⟩
  exact ⟨(hd.consistent s).opposite hd, h.fit_exists hd s, a, ha, hu,
    fun _ _ _ fit ↦ fit.full_limit h hd hm hb hI hs hsel ha hu⟩

theorem power_fit_limit (hv : 0 < v)
    (s : IIDSample P (halfLaw (power (powerScale v) v) (powerScale v))) :
    FitLaw s (power (powerScale v) v) (powPhi v) (powerScale v) v :=
  (power_family hv).fit_law s (power_radial hv) (powPhi_strict hv)
    (power_broad hv s) hv (power_moments hv) (power_selection hv s) (power_winner hv)

theorem student_fit_limit (hv : 0 < v)
    (s : IIDSample P (halfLaw (student (studentScale v) v) (studentScale v))) :
    FitLaw s (student (studentScale v) v) (stuPhi v) (studentScale v) (2 * v / (v + 3)) :=
  (student_family hv).fit_law s (student_radial hv) (stuPhi_strict hv)
    (student_broad hv s) (by positivity) (student_moments hv) (student_selection hv s)
    (student_winner hv)

end Asymptotics.ThinEdge
