module

public import Asymptotics.LogLocScale.InvWeibull
public import UnivariateML.Family.Shape3Frechet

set_option linter.style.header false

/-! # Fréchet: fixed-threshold transfer and moving-support obstruction -/

public section

open Set Filter Topology MeasureTheory
open scoped ENNReal

namespace Asymptotics.Frechet

local notation "V" => EuclideanSpace ℝ (Fin 2)

/-- Conditional on a fixed threshold, the reported shape and scale likelihood
is exactly the inverse Weibull likelihood on positive gaps. -/
theorem gap_logDensity_eq (y : LogLocScale.Positive) {r : V}
    (hr : r ∈ LogLocScale.shapeScaleDomain) :
    LogLocScale.InvWeibull.logDensity y r =
      UnivariateML.Frechet.logDensity (r 0) (r 1) (y : ℝ) := by
  rw [LogLocScale.InvWeibull.logDensity_eq y hr,
    UnivariateML.Frechet.logDensity,
    Real.log_div y.property.ne' hr.2.ne']
  ring

/-- The held-threshold submodel, in physical shape and scale coordinates. -/
theorem held_threshold_mle_limit {Ω : Type*} [MeasurableSpace Ω]
    {P : Measure Ω} [IsProbabilityMeasure P]
    {r : V} (hr : r ∈ LogLocScale.shapeScaleDomain)
    (sample : IIDSample P (LogLocScale.InvWeibull.law r))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample
      (fun y p ↦ UnivariateML.Frechet.logDensity (p 0) (p 1) (y : ℝ))
      LogLocScale.shapeScaleDomain m) :
    Consistent P m.estimate r ∧
      Efficient P m.estimate r (LogLocScale.InvWeibull.information r) := by
  apply LogLocScale.InvWeibull.mle_limit hr sample m
  apply hmax.congr
  intro n
  congr 1
  ext ω
  change (¬ (m.estimate n ω ∈ LogLocScale.shapeScaleDomain ∧ IsMaxOn _ _ _)) ↔
    (¬ (m.estimate n ω ∈ LogLocScale.shapeScaleDomain ∧ IsMaxOn _ _ _))
  apply not_congr
  apply and_congr_right
  intro hm
  rw [isMaxOn_iff, isMaxOn_iff]
  have he (p : V) (hp : p ∈ LogLocScale.shapeScaleDomain) :
      sampleLogLikelihood sample LogLocScale.InvWeibull.logDensity n ω p =
      sampleLogLikelihood sample
        (fun y p ↦ UnivariateML.Frechet.logDensity (p 0) (p 1) (y : ℝ)) n ω p := by
    unfold sampleLogLikelihood
    exact Finset.sum_congr rfl fun i _ ↦ gap_logDensity_eq _ hp
  constructor <;> intro h p hp
  · rw [he p hp, he _ hm]
    exact h p hp
  · rw [← he p hp, ← he _ hm]
    exact h p hp

/-- The ordinary real log density has no finite limit at the moving endpoint.
This follows from the existing finite-sample endpoint escape with one datum. -/
theorem gap_logDensity_tendsto_bot {k s : ℝ} (hk : 0 < k) (hs : 0 < s) :
    Tendsto (UnivariateML.Frechet.logDensity k s) (𝓝[>] 0) atBot := by
  have h := (UnivariateML.Shape3Frechet.held_shape_scale_location_ends
    (n := 1) (by decide) (g := fun _ ↦ 0) (fun _ ↦ le_rfl)
    ⟨0, rfl⟩ hk hs).1
  simpa [UnivariateML.Frechet.logLik] using h

/-- No real-valued extension agreeing with the positive-gap log density
can be continuous at the support edge. -/
theorem no_continuous_gap_extension {k s : ℝ} (hk : 0 < k) (hs : 0 < s)
    (f : ℝ → ℝ) (hf : ∀ d > 0, f d = UnivariateML.Frechet.logDensity k s d) :
    ¬ ContinuousAt f 0 := by
  intro hc
  have hbot : Tendsto f (𝓝[>] 0) atBot :=
    (gap_logDensity_tendsto_bot hk hs).congr' (eventually_mem_nhdsWithin.mono
      fun d hd ↦ (hf d hd).symm)
  have hfinite : Tendsto f (𝓝[>] 0) (𝓝 (f 0)) :=
    hc.tendsto.mono_left nhdsWithin_le_nhds
  have hlt := hbot.eventually (eventually_lt_atBot (f 0 - 1))
  have hgt := hfinite.eventually (Ioi_mem_nhds (show f 0 - 1 < f 0 by linarith))
  obtain ⟨d, hd, hd'⟩ := (hlt.and hgt).exists
  exact (not_lt_of_ge hd'.le) hd

/-- A real-valued likelihood cannot be continuous on any fixed location
neighborhood for every positive-gap observation. In particular the common
ball required by the ordinary local theorem cannot be obtained by extending
the Fréchet log density arbitrarily below its support. -/
theorem no_common_location_neighborhood {k s μ r : ℝ}
    (hk : 0 < k) (hs : 0 < s) (hr : 0 < r)
    (L : ℝ → ℝ → ℝ)
    (hL : ∀ x t, t < x → L x t = UnivariateML.Frechet.logDensity k s (x-t)) :
    ¬ (∀ x > μ, ContinuousOn (L x) (Metric.ball μ r)) := by
  intro h
  let x := μ + r/2
  have hx : x > μ := by dsimp [x]; linarith
  have hxb : x ∈ Metric.ball μ r := by
    rw [Metric.mem_ball, Real.dist_eq]
    dsimp [x]
    rw [abs_of_nonneg (by linarith : 0 ≤ μ+r/2-μ)]
    linarith
  have hc := (h x hx).continuousAt (Metric.isOpen_ball.mem_nhds hxb)
  apply no_continuous_gap_extension hk hs (fun d ↦ L x (x-d))
  · intro d hd
    rw [hL x (x-d) (by linarith)]
    congr 1
    ring
  · have hf : ContinuousAt (fun d : ℝ ↦ x-d) 0 := by fun_prop
    exact hc.comp_of_eq hf (by simp)

end Asymptotics.Frechet

end
