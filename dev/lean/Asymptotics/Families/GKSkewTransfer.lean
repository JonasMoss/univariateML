module

public import Asymptotics.Families.GKSkewRegular
public import Asymptotics.Families.GKSkewConsistency

set_option linter.style.header false

/-!
# From full g-and-k estimates to the fitted coordinates

An affine parametrization and a continuous report identify the slice.
The inverse identities give rank and transfer the sample likelihood
comparison exactly. Global selection and consistency then supply
the hypotheses of the local law.

## Deviations

Selection is eventually almost sure. The pointwise law applies to
measurable sequences maximizing with probability tending to one.
-/

@[expose] public section

open Set Filter Topology MeasureTheory ProbabilityTheory Real UnivariateML GQuantile
open Asymptotics.GQuantileBounds (M)
open RealInnerProductSpace
open scoped Matrix ENNReal InnerProductSpace

namespace Asymptotics.GKSkew.Regular

open GKTail
open GKTail.Regular (Ext ext_open extend pos_jac M_lower M_pos' inv_bound
  eval inverse increasing inv_data log_data logD logD_eq Grow Smooth R)

noncomputable section


variable {d : ℕ}
local notation "V" => EuclideanSpace ℝ (Fin d)
variable {C : Chart d} {x : ℝ} {q : EuclideanSpace ℝ (Fin d)}
  {K : Set (EuclideanSpace ℝ (Fin d))}

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]
  {p : Param} {g : ℝ} {S : Set GKSkew.Fit}
  {report : GKSkew.Fit → EuclideanSpace ℝ (Fin d)}

def decode (C : Chart d) (q : V) : GKSkew.Fit := (par C q, skew C q)

structure Coordinates (C : Chart d) (S : Set GKSkew.Fit) (report : GKSkew.Fit → V) : Prop where
  cont : Continuous report
  left : Function.LeftInverse report (decode C)
  held : ∀ q, decode C q ∈ S
  reconstruct : ∀ u ∈ S, decode C (report u) = u

theorem Coordinates.independent (h : Coordinates C S report) : Independent C := by
  intro v ha hb hc he
  apply h.left.injective
  simp [decode, par, skew, ha, hb, hc, he]

private theorem transfer (h : Coordinates C S report) (hp : p ∈ D) (ht : (p, g) ∈ S)
    (s : IIDSample P (μ g p)) (m : EstimatorSequence Ω GKSkew.Fit)
    (hc : Consistent P m.estimate (p, g))
    (hm : MaximizesInProbability s logLike (domain ∩ S) m) :
    Limit P C (report (p, g)) (fun n ω ↦ report (m.estimate n ω)) := by
  let r : EstimatorSequence Ω V :=
    ⟨fun n ω ↦ report (m.estimate n ω), fun n ↦ h.cont.measurable.comp (m.measurable_estimate n)⟩
  have hr : Consistent P r.estimate (report (p, g)) := by
    rw [Consistent, tendstoInMeasure_iff_dist] at hc ⊢
    intro ε hε
    obtain ⟨δ, hδ, he⟩ := Metric.continuousAt_iff.mp (h.cont.continuousAt (x := (p, g))) ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds (hc δ hδ)
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    exact fun _ hw ↦ le_of_not_gt (fun hlt ↦ not_lt_of_ge hw (he hlt))
  have he (n : ℕ) (ω : Ω) (q : V) (hq : q ∈ fit C) :
      sampleLogLikelihood s (ell C) n ω q =
        sampleLogLikelihood s logLike n ω (decode C q) :=
    Finset.sum_congr rfl fun i _ ↦ logD_eq hq (skew C q) (s.obs i ω)
  have hm' : MaximizesInProbability s (ell C) (fit C) r := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hm
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro ω hbad hg
    apply hbad
    have hh : decode C (r.estimate n ω) = m.estimate n ω := h.reconstruct _ hg.1.2
    have hh' : r.estimate n ω ∈ fit C := by
      change decode C (r.estimate n ω) ∈ domain
      rw [hh]
      exact hg.1.1
    refine ⟨hh', isMaxOn_iff.mpr fun q hq ↦ ?_⟩
    rw [he n ω q hq, he n ω _ hh', hh]
    exact hg.2 ⟨hq, h.held q⟩
  have hq : report (p, g) ∈ fit C := by
    change decode C (report (p, g)) ∈ domain
    rw [h.reconstruct _ ht]
    exact hp
  have hmext : μ g p = law C (report (p, g)) :=
    congrArg (fun u : GKSkew.Fit ↦ μ u.2 u.1) (h.reconstruct _ ht).symm
  clear hm he
  revert s
  rw [hmext]
  exact fun s hm' ↦ limit h.independent hq s r hr hm'

/-- Existence of a strongly consistent measurable maximizing sequence
and the pointwise limit for every measurable sequence of global fits. -/
def Pointwise (s : IIDSample P (μ g p)) (S : Set GKSkew.Fit)
    (C : Chart d) (report : GKSkew.Fit → V) :=
  (∃ m : EstimatorSequence Ω GKSkew.Fit,
    (∀ᵐ ω ∂P, ∀ᶠ n in atTop, m.estimate n ω ∈ domain ∩ S ∧
      IsMaxOn (sampleLogLikelihood s logLike n ω) (domain ∩ S) (m.estimate n ω)) ∧
    (∀ᵐ ω ∂P, Tendsto (fun n ↦ m.estimate n ω) atTop (𝓝 (p, g))) ∧
    MaximizesInProbability s logLike (domain ∩ S) m) ∧
  ∀ m : EstimatorSequence Ω GKSkew.Fit, MaximizesInProbability s logLike (domain ∩ S) m →
    Limit P C (report (p, g)) (fun n ω ↦ report (m.estimate n ω))

theorem pointwise (h : Coordinates C S report) (hp : p ∈ D) (s : IIDSample P (μ g p))
    (hc : IsClosed S) (ht : (p, g) ∈ S) (ha : admissible p (domain ∩ S)) :
    Pointwise s S C report := by
  obtain ⟨m, hm, ht', hm', _⟩ := selection hp s hc ht ha
  exact ⟨⟨m, hm, ht', hm'⟩, fun r hr ↦
    transfer h hp ht s r (consistent hp s hc ht ha r hr) hr⟩

/-- At an active zero-tail constraint the actual tail coordinate is
exactly zero with asymptotic probability one half. -/
theorem Limit.contact {e : ℕ → Ω → V} (h : Limit P C q e)
    (hv : C.c ≠ 0) (hz : (par C q).2 = 0) :
    Tendsto (fun n ↦ P {ω | (par C (e n ω)).2 = 0}) atTop (𝓝 (1 / 2)) := by
  have h0 : ⟪C.c, q⟫ = -C.k := by
    change C.k + ⟪C.c, q⟫ = 0 at hz
    linarith
  simpa only [inner_sub_right, h0, sub_neg_eq_add, add_comm, par] using (h.2.2.2 hv hz).2.2.2

end
end Asymptotics.GKSkew.Regular
end
