module

public import Asymptotics.Families.PowbendStableTransfer
public import Asymptotics.Families.PowbendContact
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Power-bend slices with a held or fitted exponent

Both estimators maximize their scalar slice with high probability.
Convergence of the exponent puts the slice in the proper domain.
The resulting positive threshold comparisons determine a common
limiting distribution for the rescaled cutoff.

## Deviations

The exponent is strictly between one and three. The result takes
the limiting comparison probabilities and their continuity as inputs.
-/

@[expose] public section

open Set Filter Topology Real MeasureTheory ProbabilityTheory
open UnivariateML.Powbend
open scoped ENNReal

namespace Asymptotics.Powbend.Stable

noncomputable section

open Boundary Heavy

variable {n : ℕ} {s w u t : ℝ}
variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

variable (sample : IIDSample P (law (s, 0)))

def held (n : ℕ) (ω : Ω) := estimate s (data sample n ω)

theorem held_fit (hs : 1 < s) : SliceFit sample (fun _ _ ↦ s) (held sample) := by
  constructor
  · intro n
    have h : AEMeasurable (data sample n) P :=
      AEMeasurable.of_eval fun i ↦ (sample.law i).aemeasurable
    exact (measurable_of_countable (f := estimate s (n := n))).comp_aemeasurable h
  · exact power_rate sample hs
  · rw [tendstoInMeasure_iff_dist]
    intro ε hε
    simp [hε.not_ge]
  apply mass_failure sample (fun n ↦ {x | 0 ≤ estimate s x ∧
    (1 < s → IsMaxOn (objective s x) (Ici 0) (estimate s x))})
  filter_upwards [ae_fit sample hs] with ω hw
  filter_upwards [hw] with n hn
  exact ⟨hn.1, fun _ ↦ hn.2⟩

variable (m : EstimatorSequence Ω Param)

theorem joint_fit (hs : 1 < s) (hu : s < 3) (hm : MaximizesInProbability sample logMass domain m) :
    SliceFit sample (fun n ω ↦ (m.estimate n ω).1) (fun n ω ↦ (m.estimate n ω).2) := by
  refine ⟨fun n ↦ (m.measurable_estimate n).snd.aemeasurable,
    Singular.joint_power_rate sample m hs hu hm, ?_, ?_⟩
  · have hc := consistent sample (valid hs le_rfl) (H := univ) (mem_univ _)
      m (by simpa only [inter_univ] using hm)
    rw [Consistent,tendstoInMeasure_iff_dist] at hc
    rw [tendstoInMeasure_iff_dist]
    intro ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds (hc _ hε)
      (fun _ ↦ bot_le) (fun n ↦ measure_mono ?_)
    intro ω hw
    change ε ≤ dist (m.estimate n ω).1 s at hw
    change ε ≤ dist (m.estimate n ω) (s, 0)
    rw [Prod.dist_eq]
    exact hw.trans (le_max_left _ _)
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
    (.of_forall fun _ ↦ bot_le) (.of_forall fun n ↦ measure_mono ?_)
  intro ω hbad hgood
  obtain ⟨hp,hmax⟩ := hgood
  rw [funext (sampleLogLikelihood_eq_fin sample logMass n ω)] at hmax
  exact hbad ⟨(mem_domain.mp hp).1, fun h t ht ↦ hmax (valid h ht)⟩

theorem exponent_tight (hs : 1 < s) (hu : s < 3)
    (hm : MaximizesInProbability sample logMass domain m) :
    BoundedInProbability P (fun n ω ↦ sqrt (n : ℝ) * ((m.estimate n ω).1 - s)) :=
  boundedInProbability_of_limit
    ((Singular.joint_limit sample m hs hu.le hm).continuous_comp continuous_fst)

omit [IsProbabilityMeasure P] in
theorem held_tight (s : ℝ) :
    BoundedInProbability P (fun n _ ↦ sqrt (n : ℝ) * (s - s)) := by
  intro η hη
  exact ⟨0,le_rfl,.of_forall fun _ ↦ by simpa using hη⟩

theorem common {Q : Measure ℝ} [IsProbabilityMeasure Q] {D : ℝ → ℝ}
    (hs : 1 < s) (hu : s < 3) (hm : MaximizesInProbability sample logMass domain m)
    (ha : ∀ x, Q {x} = 0) (hd : ContinuousOn D (Ioi 0))
    (hc : ∀ S : ℕ → Ω → ℝ, BoundedInProbability P
      (fun n ω ↦ sqrt (n : ℝ) * (S n ω - s)) → ∀ u > 0, Comparison sample S Q D u) :
    ∃ L : ProbabilityMeasure ℝ,
      PositiveThresholds.Values (fun u ↦ Q (Ici (-D u))) L ∧
      TendstoInDistribution (fun n ω ↦ scale s n * held sample n ω)
        atTop id (fun _ ↦ P) (L : Measure ℝ) ∧
      TendstoInDistribution (fun n ω ↦ scale s n * (m.estimate n ω).2)
        atTop id (fun _ ↦ P) (L : Measure ℝ) := by
  obtain ⟨L,hL,h₁⟩ := (held_fit sample hs).weak hs ha hd (hc _ (held_tight s))
  obtain ⟨R,hR,h₂⟩ := (joint_fit sample m hs hu hm).weak hs ha hd
    (hc _ (exponent_tight sample m hs hu hm))
  obtain rfl := PositiveThresholds.unique hL hR
  exact ⟨_,hL,h₁,h₂⟩

theorem no_contact (hs : 1 < s) (hu : s ≤ 2) (hm : MaximizesInProbability sample logMass domain m) :
    Tendsto (fun n ↦ P {ω | held sample n ω = 0}) atTop (𝓝 0) ∧
    Tendsto (fun n ↦ P {ω | (m.estimate n ω).2 = 0}) atTop (𝓝 0) := by
  constructor
  · have h' := mass_failure sample (fun n ↦ {x | estimate s x ≠ 0})
    suffices ht : ∀ᵐ ω ∂P, ∀ᶠ n in atTop, estimate s (data sample n ω) ≠ 0 by
      refine (h' ht).congr (fun n ↦ congrArg P (Set.ext fun ω ↦ ?_))
      exact not_not
    filter_upwards [eventual_positive_fixed sample hs hu] with ω hw
    exact hw.mono fun _ h ↦ h.ne'
  have ht : Tendsto (fun n ↦ P {ω | (m.estimate n ω).2 ≤ 0}) atTop (𝓝 0) := by
    rcases hu.eq_or_lt with rfl|h
    · exact Singular.endpoint_no_contact sample m hm
    exact Singular.joint_no_contact sample m hs h hm
  exact tendsto_of_tendsto_of_tendsto_of_le_of_le tendsto_const_nhds ht (fun _ ↦ bot_le)
    fun _ ↦ measure_mono fun _ h ↦ le_of_eq h

end
end Asymptotics.Powbend.Stable
end
