module

public import Asymptotics.Families.FKMLFractionalEdge
public import Asymptotics.Families.FKMLFractionalConcave
public import Asymptotics.Families.FKMLFractionalMeasurable
public import Asymptotics.Edge.TwoEndpointLimits
import all Asymptotics.Edge.General
import all Asymptotics.Edge.Poisson
import Mathlib.Tactic

set_option linter.style.header false

/-!
# Pointwise FKML edge experiments

The data are iid oriented distances in units σ/t. The power likelihood
uses the observed distances, exact support checks and population centering.
The limiting Poisson process has intensity α y^(α-1) with α = 1/t.

## Deviations
This file treats the compensated power component. The actual four-parameter
FKML log likelihood has a further smooth part and other endpoint terms.
The argmax statement requires a measurable maximizing report with high
probability for the indicated sample criterion.
-/

@[expose] public section
noncomputable section

open Set MeasureTheory ProbabilityTheory Filter Topology
open Asymptotics.Endpoint Asymptotics.Edge
namespace Asymptotics.FKMLFractional

attribute [local instance] poissonLaw_probability

variable {t r : ℝ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

theorem exponent (ht : t ∈ Ioo (1 / 2 : ℝ) 1) : 1 / t ∈ Ioo (1 : ℝ) 2 := by
  have h : 0 < t := by linarith [ht.1]
  exact ⟨(one_lt_div h).mpr ht.2, (div_lt_iff₀ h).mpr (by linarith [ht.1])⟩

theorem rate (t : ℝ) (n : ℕ) : scale 1 (1 / t) n = (n : ℝ) ^ t := by
  simp [scale]

/-- Finite-dimensional likelihood ratios, including zeros off support. -/
theorem power_likelihood (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1) 1)
    (s : IIDSample P (gapLaw t r)) (m : ℕ) (v : Fin m → ℝ) :
    TendstoInDistribution (fun n w i ↦ RandomDomain.ratio
      {z | feasible (scale 1 (1 / t) n) n (fun j ↦ s.obs j w) z}
      (fun z ↦ Window.sampleLog 1 (1 / t) s z n w) (v i)) atTop
      (fun w i ↦ RandomDomain.ratio {z | poissonFeasible (1 / t) w z}
        (poissonLogLimit (1 / t) w) (v i)) (fun _ ↦ P) (poissonLaw (1 / t)) := by
  have h : t ∈ Ioo (0 : ℝ) 1 := ⟨by linarith [ht.1], ht.2⟩
  have law := Window.fractional_likelihood (gap_edge h hr) (gap_density h hr)
    (exponent ht).1 (exponent ht).2 s v
  convert law using 1
  · funext n w i
    rw [Window.sample_eq]
    simp only [RandomDomain.ratio, mem_ofPred_eq, Window.ratio]
    split <;> simp_all
  · funext w i
    simp [RandomDomain.ratio, poissonLikelihoodLimit]

/-- At the critical shape the centered pole score has unit limiting variance. -/
theorem critical_pole (hr : r ∈ Icc (-1 : ℝ) 1)
    (s : IIDSample P (gapLaw (1 / 2) r)) (v : ℝ) :
    TendstoInDistribution (fun (n : ℕ) w ↦ Edge.score (gapLaw (1 / 2) r) 2
      (Real.sqrt ((n : ℝ) * Real.log n)) n (fun i ↦ s.obs i w) v)
      atTop id (fun _ ↦ P) (gaussianReal (-v) 1) := by
  have h : (1 / 2 : ℝ) ∈ Ioo (0 : ℝ) 1 := by constructor <;> norm_num
  have e := gap_edge h hr
  have d := gap_density h hr
  norm_num at e d
  simpa using Edge.critical_score e d s v

/-- Joint convergence of the maximizer and optimized centered log gain.
The sample objective here uses the exact normalized FKML distances. -/
theorem power_maximum (ht : t ∈ Ioo (1 / 2 : ℝ) 1) (hr : r ∈ Icc (-1) 1)
    (s : IIDSample P (gapLaw t r)) (a : ℕ → Ω → ℝ)
    (hm : ∀ n, AEMeasurable (fun w ↦ (a n w, Window.sampleLog 1 (1 / t) s (a n w) n w)) P)
    (ha : ∀ᶠ n in atTop, ∀ᵐ w ∂P,
      a n w ∈ {v | feasible (scale 1 (1 / t) n) n (fun j ↦ s.obs j w) v} ∧
      IsMaxOn (fun v ↦ Window.sampleLog 1 (1 / t) s v n w)
        {v | feasible (scale 1 (1 / t) n) n (fun j ↦ s.obs j w) v} (a n w)) :
    TendstoInDistribution (fun n w ↦ (a n w, Window.sampleLog 1 (1 / t) s (a n w) n w))
      atTop (fun w ↦ (poissonRoot (1 / t) w,
        poissonLogLimit (1 / t) w (poissonRoot (1 / t) w)))
      (fun _ ↦ P) (poissonLaw (1 / t)) := by
  have hx := exponent ht
  refine RandomDomain.law (power_likelihood ht hr s) hm (peak_measurable hx.1 hx.2) ?_ ?_
  · refine tendsto_const_nhds.congr' ?_
    filter_upwards [ha, eventually_gt_atTop 0] with n hn hn0
    symm
    apply ae_iff.mp
    have hobs : ∀ᵐ w ∂P, ∀ i, 0 < s.obs i w := by
      apply ae_all_iff.mpr
      intro i
      exact ((s.law i).ae_iff (by fun_prop : Measurable (fun x : ℝ ↦ 0 < x))).mpr
        (gap_pos_ae (by linarith [ht.1]) hr)
    filter_upwards [hn,hobs] with w hw hy
    exact ⟨canonical_concave hx.1 s hn0 (fun i _ ↦ hy i),hw⟩
  · filter_upwards [TwoEndpoint.fractional hx.1 hx.2] with w hw
    exact ⟨hw.isOpen,hw.cont,hw.mem,hw.strict⟩

end Asymptotics.FKMLFractional
