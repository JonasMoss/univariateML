module

public import Asymptotics.Basic.Model
public import UnivariateML.Family.GK
public import UnivariateML.Family.Gandh

/-!
# Failure of global maximum likelihood for the quantile families

Even an arbitrary finite likelihood benchmark plus an arbitrary finite tolerance
is beaten on every nonempty sample. The failure probabilities are identically
one from n = 1, regardless of the data law. Thus no globally maximizing sequence
exists to which one could attach consistency or a pointwise limit.

## Deviations

This is a negative result for exact and approximate global maximizers. It says
nothing against consistency of a selected local maximum.
-/

@[expose] public section

namespace Asymptotics.GQuantile

open MeasureTheory ProbabilityTheory _root_.Filter Topology UnivariateML UnivariateML.GQuantile
open scoped ENNReal

noncomputable section

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {ν : Measure ℝ}

/-- Failure to bound all feasible log likelihoods by any proposed finite cutoff.
An approximate maximizer would use its log likelihood plus the allowed error. -/
def failure (S : ℝ → Shape) (H : Holds) (s : IIDSample P ν)
    (cutoff : ℕ → Ω → ℝ) (n : ℕ) : ℝ≥0∞ :=
  P {ω | ∃ v ∈ values S (fun i : Fin n ↦ s.obs i ω) H, cutoff n ω < v}

theorem failure_one {S : ℝ → Shape} {H : Holds}
    (hu : ∀ {n : ℕ}, 0 < n → ∀ x : Fin n → ℝ, ¬ BddAbove (values S x H))
    (s : IIDSample P ν) (c : ℕ → Ω → ℝ) {n : ℕ} (hn : 0 < n) :
    failure S H s c n = 1 := by
  have he : {ω | ∃ v ∈ values S (fun i : Fin n ↦ s.obs i ω) H, c n ω < v} =
      Set.univ := Set.eq_univ_of_forall fun ω ↦
    not_bddAbove_iff.mp (hu hn (fun i ↦ s.obs i ω)) (c n ω)
  rw [failure, he, measure_univ]

theorem no_maximizers {S : ℝ → Shape} {H : Holds}
    (hu : ∀ {n : ℕ}, 0 < n → ∀ x : Fin n → ℝ, ¬ BddAbove (values S x H))
    (s : IIDSample P ν) (c : ℕ → Ω → ℝ) :
    ¬ Tendsto (failure S H s c) atTop (𝓝 0) := by
  have ho : Tendsto (failure S H s c) atTop (𝓝 1) := by
    apply tendsto_const_nhds.congr'
    filter_upwards [eventually_gt_atTop 0] with n hn
    exact (failure_one hu s c hn).symm
  exact fun hz ↦ one_ne_zero (tendsto_nhds_unique ho hz)

variable (s : IIDSample P ν) (c : ℕ → Ω → ℝ)

theorem gk :
    ¬ Tendsto (failure GK.shape (fun _ _ _ _ ↦ True) s c) atTop (𝓝 0) :=
  no_maximizers GK.all_free s c

theorem gk_skew (g : ℝ) :
    ¬ Tendsto (failure GK.shape (fun _ _ b _ ↦ b = g) s c) atTop (𝓝 0) :=
  no_maximizers (fun hn x ↦ GK.held_skew hn x g) s c

theorem gandh :
    ¬ Tendsto (failure Gandh.shape (fun _ _ _ _ ↦ True) s c) atTop (𝓝 0) :=
  no_maximizers Gandh.all_free s c

theorem gandh_skew (g : ℝ) :
    ¬ Tendsto (failure Gandh.shape (fun _ _ b _ ↦ b = g) s c) atTop (𝓝 0) :=
  no_maximizers (fun hn x ↦ Gandh.held_skew hn x g) s c

theorem gandh_median (μ : ℝ) :
    ¬ Tendsto (failure Gandh.shape (fun m _ _ _ ↦ m = μ) s c) atTop (𝓝 0) :=
  no_maximizers (fun hn x ↦ Gandh.held_median hn x μ) s c

theorem gandh_scale {σ : ℝ} (hs : 0 < σ) :
    ¬ Tendsto (failure Gandh.shape (fun _ a _ _ ↦ a = σ) s c) atTop (𝓝 0) :=
  no_maximizers (fun hn x ↦ Gandh.held_scale hn x hs) s c

theorem gandh_tail {h : ℝ} (hh : 0 ≤ h) :
    ¬ Tendsto (failure Gandh.shape (fun _ _ _ b ↦ b = h) s c) atTop (𝓝 0) :=
  no_maximizers (fun hn x ↦ Gandh.held_tail hn x hh) s c

end
end Asymptotics.GQuantile
end
