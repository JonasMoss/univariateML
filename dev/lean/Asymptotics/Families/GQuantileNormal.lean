module

public import Asymptotics.ExpFamily.Normal
public import UnivariateML.Family.GQuantileNormal
import Mathlib.Analysis.SpecialFunctions.Sqrt
import Mathlib.Analysis.Calculus.FDeriv.WithLp
import Mathlib.LinearAlgebra.Matrix.Notation

/-!
# Consistency and the pointwise limit with both shapes held at zero

For either quantile family the zero-shape section in (median, scale)
coordinates has Gaussian law. Pass to the variance chart for the regular
likelihood theorem and then back to standard deviation by the delta method.

## Deviations

This positive result concerns only both shapes held at zero. It assumes a
measurable sequence that maximizes with probability tending to one, allowing
arbitrary outputs on the exceptional samples.
-/

@[expose] public section

namespace Asymptotics.GQuantileNormal

open MeasureTheory ProbabilityTheory _root_.Filter Topology Real Set
open UnivariateML.GQuantileNormal
open scoped Matrix

noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (𝕜 := ℝ)

def toScale (q : V) : V := !₂[q 0, sqrt (q 1)]

def toVariance (p : V) : V := !₂[p 0, (p 1) ^ 2]

def density (F : Family) (x : ℝ) (p : V) := logDensity F x (p 0) (p 1)

def domain : Set V := {p | 0 < p 1}

theorem chart (F : Family) (x : ℝ) (p : V) (hp : p ∈ domain) :
    density F x p = ExpFamily.Normal.logDensity x (toVariance p) := by
  have hs : 0 < p 1 := hp
  change logDensity F x (p 0) (p 1) =
    -(x - p 0)^2 / (2 * (p 1)^2) - log (2 * π * (p 1)^2) / 2
  rw [logDensity, UnivariateML.GQuantile.score, jac_zero,
    log_mul (show 2 * π ≠ 0 by positivity) (by positivity), log_pow, div_pow]
  ring

private theorem inverse (p : V) (hp : p ∈ domain) : toScale (toVariance p) = p := by
  ext i
  fin_cases i
  · rfl
  · exact sqrt_sq (show 0 ≤ p 1 from le_of_lt hp)

private theorem right_inv (q : V) (hq : q ∈ ExpFamily.Normal.domain) :
    toVariance (toScale q) = q := by
  ext i
  fin_cases i
  · rfl
  · exact sq_sqrt (show 0 ≤ q 1 from le_of_lt hq)

private theorem measurable_pair {f g : V → ℝ} (hf : Measurable f) (hg : Measurable g) :
    Measurable (fun p ↦ (!₂[f p, g p] : V)) := by
  apply (WithLp.measurable_toLp 2 (Fin 2 → ℝ)).comp
  apply Measurable.of_eval
  intro i
  fin_cases i
  · exact hf
  · exact hg

private theorem measurable_coord (i : Fin 2) : Measurable (fun p : V ↦ p i) :=
  (EuclideanSpace.proj (𝕜 := ℝ) i).continuous.measurable

private theorem measurable_scale : Measurable toScale :=
  measurable_pair (measurable_coord 0) (measurable_coord 1).sqrt

private theorem measurable_variance : Measurable toVariance :=
  measurable_pair (measurable_coord 0) ((measurable_coord 1).pow_const 2)

def jacobian (σ : ℝ) : Matrix (Fin 2) (Fin 2) ℝ :=
  Matrix.diagonal ![1, (2 * σ)⁻¹]

private theorem unit_jac {σ : ℝ} (hs : 0 < σ) : IsUnit (jacobian σ) := by
  rw [jacobian, Matrix.isUnit_iff_isUnit_det, Matrix.det_diagonal, Fin.prod_univ_two]
  apply isUnit_iff_ne_zero.mpr
  change 1 * (2 * σ)⁻¹ ≠ 0
  positivity

private theorem scale_deriv (p : V) (hp : p ∈ domain) :
    HasFDerivAt toScale (op (jacobian (p 1))) (toVariance p) := by
  let q := toVariance p
  let pr := PiLp.proj (𝕜 := ℝ) 2 (fun _ : Fin 2 ↦ ℝ)
  have hs : 0 < p 1 := hp
  have hq : 0 < q 1 := sq_pos_of_pos hs
  have hq' : sqrt (q 1) = p 1 := sqrt_sq hs.le
  rw [← hasFDerivWithinAt_univ, hasFDerivWithinAt_piLp]
  intro i
  fin_cases i
  · apply HasFDerivAt.hasFDerivWithinAt
    change HasFDerivAt (fun z : V ↦ z 0) ((pr 0).comp (op (jacobian (p 1)))) q
    convert (pr 0).hasFDerivAt (x := q) using 1 <;> try rfl
    ext z : 1
    change (op (jacobian (p 1)) z) 0 = _
    rw [show (op (jacobian (p 1)) z) 0 =
      (jacobian (p 1) *ᵥ z.ofLp) 0 from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [jacobian, pr, Matrix.mulVec, dotProduct, Fin.sum_univ_two]
  · apply HasFDerivAt.hasFDerivWithinAt
    change HasFDerivAt (fun z : V ↦ sqrt (z 1)) ((pr 1).comp (op (jacobian (p 1)))) q
    have hd := (hasDerivAt_sqrt hq.ne').comp_hasFDerivAt q (pr 1).hasFDerivAt
    convert hd using 1 <;> try rfl
    ext z : 1
    change (op (jacobian (p 1)) z) 1 = _
    rw [show (op (jacobian (p 1)) z) 1 =
      (jacobian (p 1) *ᵥ z.ofLp) 1 from congrFun (Matrix.ofLp_toEuclideanCLM _ _) _]
    simp [jacobian, pr, hq', one_div, Matrix.mulVec, dotProduct, Fin.sum_univ_two]

def information (σ : ℝ) :=
  Reparam.targetInformation (jacobian σ) (ExpFamily.Normal.information (σ ^ 2))

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P]

/-- At every median and strictly positive scale. The information matrix uses
the derivative diag(1,1/(2σ)) taking variance to standard deviation. -/
theorem mle_limit (F : Family) {p : V} (hp : p ∈ domain)
    (s : IIDSample P (gaussianReal (p 0) (toNNReal ((p 1) ^ 2))))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability s (density F) domain m) :
    Consistent P m.estimate p ∧ Efficient P m.estimate p (information (p 1)) := by
  let v : EstimatorSequence Ω V :=
    ⟨fun n ↦ toVariance ∘ m.estimate n, fun n ↦
      measurable_variance.comp (m.measurable_estimate n)⟩
  have hv : MapsTo toVariance domain ExpFamily.Normal.domain :=
    fun p h ↦ sq_pos_of_pos (show 0 < p 1 from h)
  have hs : MapsTo toScale ExpFamily.Normal.domain domain :=
    fun q h ↦ sqrt_pos.mpr (show 0 < q 1 from h)
  have he (n : ℕ) (ω : Ω) (a : V) (ha : a ∈ domain) :
      sampleLogLikelihood s (density F) n ω a =
      sampleLogLikelihood s ExpFamily.Normal.logDensity n ω (toVariance a) :=
    Finset.sum_congr rfl fun _ _ ↦ chart F _ a ha
  have hm : MaximizesInProbability s ExpFamily.Normal.logDensity ExpFamily.Normal.domain v := by
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro ω hbad hg
    apply hbad
    refine ⟨hv hg.1, fun q hq ↦ ?_⟩
    have hw := hg.2 (hs hq)
    change sampleLogLikelihood s (density F) n ω (toScale q) ≤
      sampleLogLikelihood s (density F) n ω (m.estimate n ω) at hw
    rw [he n ω _ hg.1, he n ω _ (hs hq), right_inv q hq] at hw
    exact hw
  have hn := ExpFamily.Normal.mle_limit (hv hp) s v hm
  have hd := Reparam.efficient_map (m := v) (scale_deriv p hp)
    measurable_scale (unit_jac (show 0 < p 1 from hp)) hn.2
  rw [inverse p hp] at hd
  have hdiff : TendstoInMeasure P
      (fun n ω ↦ rootNError m.estimate p n ω -
        rootNError (fun k ↦ toScale ∘ v.estimate k) p n ω) atTop (fun _ ↦ 0) := by
    rw [tendstoInMeasure_iff_norm]
    intro ε hε
    refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hmax
      (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
    intro ω hb hg
    have hh := inverse _ hg.1
    change ε ≤ ‖rootNError m.estimate p n ω -
      rootNError (fun k ↦ toScale ∘ v.estimate k) p n ω - 0‖ at hb
    simp [rootNError, v, hh, hε.not_ge] at hb
  have hlim : AsymptoticallyNormal P m.estimate p (information (p 1))⁻¹ := by
    apply tendstoInDistribution_of_tendstoInMeasure_sub _ _ hd.2 hdiff
    intro n
    exact ((measurable_const (a := sqrt (n : ℝ))).smul
      ((m.measurable_estimate n).sub_const p)).aemeasurable
  exact ⟨consistent_of_rootN_limit (m := m) hlim, hd.1, hlim⟩

end
end Asymptotics.GQuantileNormal
end
