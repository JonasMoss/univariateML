module

public import Asymptotics.Families.ParetoClanMovingLaw
public import Asymptotics.Basic.ExtendedArgmax
import all Asymptotics.Families.FiniteNear

set_option linter.style.header false

/-!
# Fixed-threshold Feller–Pareto and GB2 on the original observations

The common transformation takes the logarithm of the excess. Its Jacobian
does not depend on any free coordinate. The induced identity of likelihoods
is simultaneous in all trial points and all sample sizes, so it transfers
both exact and approximate maximizers.

## Deviations

The threshold is fixed at truth and all four GB2 coordinates are positive.
The physical criterion is only used on samples strictly above the threshold.
The embedding lists free indices in their desired reporting order.
-/

@[expose] public section

open Set Filter Topology MeasureTheory Real
namespace Asymptotics.GB2.GlobalSlice

open Held

variable {k : ℕ} {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} {p : Parameter}

local notation "F" => EuclideanSpace ℝ (Fin k)

noncomputable def embed (p : Parameter) (e : Fin k ↪ Fin 4) :=
  chart (includeCoordinates e) p (freeTruth e p)

noncomputable def region (p : Parameter) (e : Fin k ↪ Fin 4) := embed p e ⁻¹' domain

noncomputable def criterion (p : Parameter) (e : Fin k ↪ Fin 4) (y : ℝ) (z : F) :=
  logDensity y (embed p e z)

noncomputable def physicalLog (t : ℝ) (p : Parameter) (e : Fin k ↪ Fin 4) (x : ℝ) (z : F) :=
  criterion p e (log (x - t)) z - log (x - t)

theorem embed_truth (p : Parameter) (e : Fin k ↪ Fin 4) :
    embed p e (freeTruth e p) = p := by simp [embed, chart]

theorem embed_isometry (p : Parameter) (e : Fin k ↪ Fin 4) : Isometry (embed p e) :=
  chart_isometry _ (includeCoordinates_isometry e) _ _

theorem joint_continuity :
    ContinuousOn (fun w : ℝ × Parameter ↦ logDensity w.1 w.2) (univ ×ˢ domain) := by
  have hc (i : Fin 4) := ((PiLp.continuous_apply 2 (fun _ : Fin 4 ↦ ℝ) i).comp
    (continuous_snd (X := ℝ) (Y := Parameter))).continuousOn (s := univ ×ˢ domain)
  have hb := continuousOn_logBeta.comp continuous_snd.continuousOn
    (show MapsTo Prod.snd ((univ : Set ℝ) ×ˢ domain) domain from fun _ h ↦ h.2)
  have hd := (hc 0).mul (continuous_fst.continuousOn.sub
    ((hc 3).log (fun _ h ↦ h.2.2.2.2.ne')))
  have he := (continuousOn_const (c := (1 : ℝ))).add (continuous_exp.comp_continuousOn hd)
  simp only [logDensity, GB2LogLaw.logDensity_eq]
  exact ((((hc 0).log (fun _ h ↦ h.2.1.ne')).sub hb).add ((hc 1).mul hd)).sub
    (((hc 1).add (hc 2)).mul (he.log fun _ _ ↦ (add_pos zero_lt_one (exp_pos _)).ne'))

theorem fellerPareto_log {n : ℕ} {x : Fin n → ℝ} {t : ℝ}
    (hx : ∀ i, t < x i) (e : Fin k ↪ Fin 4) {z : F} (hz : z ∈ region p e) :
    let v := embed p e z
    (∑ i, physicalLog t p e (x i) z) =
      UnivariateML.ShapeFacesFellerPareto.logLikelihood x t (v 0) (v 3) (v 1, v 2) := by
  simp only [physicalLog, criterion, Finset.sum_sub_distrib]
  exact sub_eq_iff_eq_add.mpr (fellerPareto_log_excess_identity hx
    (show embed p e z ∈ domain from hz)).symm

theorem gb2_log {n : ℕ} {x : Fin n → ℝ} (hx : ∀ i, 0 < x i)
    (e : Fin k ↪ Fin 4) {z : F} (hz : z ∈ region p e) :
    let v := embed p e z
    (∑ i, physicalLog 0 p e (x i) z) =
      UnivariateML.Shape2GB2.logLik x (v 3) (v 0) (v 1, v 2) := by
  let v := embed p e z
  have hv : v ∈ domain := hz
  simp only [physicalLog, criterion, sub_zero, Finset.sum_sub_distrib]
  exact sub_eq_iff_eq_add.mpr (UnivariateML.GBTGB2.logLik_log_chart
    hx hv.2.2.2 (v 0) (v 1) (v 2)).symm

/-- Log excess on a single probability-one event for the whole data sequence. -/
theorem lift_physical (p : Parameter) (e : Fin k ↪ Fin 4) (t : ℝ)
    (s : IIDSample P (ParetoClanMoving.law t (p 3) (p 0) (p 1) (p 2))) :
    ∃ v : IIDSample P (law p), ∀ᵐ ω ∂P, ∀ n z,
      sampleLogLikelihood s (physicalLog t p e) n ω z =
        sampleLogLikelihood v (criterion p e) n ω z - ∑ i ∈ Finset.range n, v.obs i ω := by
  have hf : Measurable (fun y : ℝ ↦ t + exp y) := by fun_prop
  have hg : Measurable (fun x : ℝ ↦ log (x - t)) := by fun_prop
  obtain ⟨v,hv⟩ := IIDSample.lift_map (ν := law p) hf hg (by intro y; simp)
    (ParetoClanMoving.law_eq_map _ _ _ _ _) s
  refine ⟨v, ?_⟩
  filter_upwards [hv] with ω hw
  intro n z
  rw [sampleLogLikelihood, sampleLogLikelihood, ← Finset.sum_sub_distrib]
  exact Finset.sum_congr rfl fun i _ ↦ by rw [← hw i, physicalLog, add_sub_cancel_left, log_exp]

variable {t : ℝ} {e : Fin k ↪ Fin 4}
  {s : IIDSample P (ParetoClanMoving.law t (p 3) (p 0) (p 1) (p 2))}
  {v : IIDSample P (law p)}
  (hv : ∀ᵐ ω ∂P, ∀ n z, sampleLogLikelihood s (physicalLog t p e) n ω z =
    sampleLogLikelihood v (criterion p e) n ω z - ∑ i ∈ Finset.range n, v.obs i ω)

include hv

theorem physical_exact_iff (m : EstimatorSequence Ω F) :
    MaximizesInProbability s (physicalLog t p e) (region p e) m ↔
      MaximizesInProbability v (criterion p e) (region p e) m := by
  unfold MaximizesInProbability
  suffices h : ∀ n, P {ω | ¬ (m.estimate n ω ∈ region p e ∧
      IsMaxOn (sampleLogLikelihood s (physicalLog t p e) n ω) (region p e) (m.estimate n ω))} =
      P {ω | ¬ (m.estimate n ω ∈ region p e ∧
        IsMaxOn (sampleLogLikelihood v (criterion p e) n ω) (region p e) (m.estimate n ω))} by
    simp_rw [h]
  intro n
  apply measure_congr
  filter_upwards [hv] with ω hw
  simp only [IsMaxOn, IsMaxFilter, eventually_principal, hw, sub_le_sub_iff_right]

theorem physical_near [IsProbabilityMeasure P] (m : EstimatorSequence Ω F)
    (hm : FiniteNear.NearMaximizes s (physicalLog t p e) (region p e) m) :
    FiniteNear.NearMaximizes v (criterion p e) (region p e) m := by
  intro ε hε
  apply (hm ε hε).congr'
  apply Eventually.of_forall
  intro n
  apply measure_congr
  filter_upwards [hv] with ω hw
  simp only [hw, sub_add_eq_add_sub, sub_le_sub_iff_right]

end Asymptotics.GB2.GlobalSlice
end
