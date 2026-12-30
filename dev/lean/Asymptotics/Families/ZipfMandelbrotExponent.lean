module

public import Asymptotics.ExpFamily.CountableSelection
public import Asymptotics.ExpFamily.FullSupport
public import UnivariateML.Family.ZipfMandelbrotExponent

set_option linter.style.header false

/-!
# Finite Zipf–Mandelbrot exponent at fixed shift and endpoint

Ranks are indexed from zero and the physical rank is one plus the index.
The information quadratic form is the variance of the negative shifted
log rank, multiplied by the squared direction.

## Deviations

The result requires at least two available ranks. Joint estimation of the
shift is outside this scalar exponential family. Existence of a measurable
sequence is proved for measurable observations. The limit for an arbitrary
sequence allows a probability of maximization failure tending to zero.
-/

@[expose] public section

open Set MeasureTheory ProbabilityTheory RealInnerProductSpace UnivariateML.ZipfMandelbrot
open scoped Topology

namespace Asymptotics.ZipfMandelbrot.Exponent

noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 1)
variable {r : ℕ} {v : ℝ}

def statistic (v : ℝ) (k : Fin (r + 1)) : V := WithLp.toLp 2 (fun _ ↦ score v k)

theorem inner_eq (v : ℝ) (k : Fin (r + 1)) (s : V) :
    ⟪statistic v k, s⟫ = s 0 * score v k := by
  simp [PiLp.inner_apply, RCLike.inner_apply, statistic]

theorem exp_eq (v : ℝ) (k : Fin (r + 1)) (s : V) :
    Real.exp (⟪statistic v k, s⟫ - Real.log (partition (s 0) v (r + 1))) =
      mass (s 0) v (r + 1) (k.val + 1) := by
  rw [Real.exp_sub, Real.exp_log (partition_pos _ _ (Nat.succ_pos _)), inner_eq,
    mass, ite_eq_left ⟨Nat.succ_pos _, k.isLt⟩, weight_score]

def model (r : ℕ) (v : ℝ) : ExpFamily.Model (Fin (r + 1)) 1 where
  base := Measure.count
  statistic := statistic v
  measurable_statistic := Measurable.of_discrete
  domain := univ
  isOpen_domain := isOpen_univ
  convex_domain := convex_univ
  partition s := Real.log (partition (s 0) v (r + 1))
  normalized s _ := by
    rw [lintegral_count]
    simp_rw [exp_eq]
    rw [← ENNReal.ofReal_tsum_of_nonneg (fun k ↦ (mass_pos _ _ k).le)
        (hasSum_fintype _).summable, tsum_fintype,
      Fin.sum_univ_eq_sum_range (fun i ↦ mass (s 0) v (r + 1) (i + 1)) (r + 1),
      normalized _ _ (Nat.succ_pos _), ENNReal.ofReal_one]

theorem singleton_mass (v : ℝ) (k : Fin (r + 1)) (s : V) :
    (model r v).law s {k} = ENNReal.ofReal (mass (s 0) v (r + 1) (k.val + 1)) := by
  rw [ExpFamily.Model.law, withDensity_apply _ (measurableSet_singleton k), lintegral_singleton,
    show (model r v).base {k} = 1 from Measure.count_singleton k, mul_one]
  exact congrArg ENNReal.ofReal (exp_eq v k s)

theorem logDensity_eq (v : ℝ) (k : Fin (r + 1)) (s : V) :
    (model r v).logDensity k s = Real.log (mass (s 0) v (r + 1) (k.val + 1)) := by
  rw [← exp_eq v k s, Real.log_exp]
  rfl

theorem information_form (r : ℕ) (v : ℝ) (s h : V) :
    ⟪Matrix.toEuclideanCLM (𝕜 := ℝ) ((model r v).information s) h, h⟫ =
      (h 0) ^ 2 * Var[score v; (model r v).law s] := by
  rw [(model r v).information_form (mem_univ s),
    show (model r v).projection h = fun k ↦ h 0 * score v k from funext fun k ↦ inner_eq v k h,
    variance_const_mul]

theorem minimal (hr : 0 < r) (hv : -1 < v) (s : V) : (model r v).MinimalAt s := by
  apply (model r v).minimalOfFullSupport _ _ _ (mem_univ s)
  · exact ⟨fun _ _ hn ↦ Measure.count_ne_zero hn⟩
  · exact continuous_of_discreteTopology
  · intro h he
    have hh := he 0 (Fin.last r)
    change ⟪statistic v (0 : Fin (r + 1)), h⟫ = ⟪statistic v (Fin.last r), h⟫ at hh
    rw [inner_eq, inner_eq] at hh
    have hne := (score_strictAnti hv (show (0 : Fin (r + 1)) < Fin.last r from hr)).ne'
    have hz := (mul_eq_mul_left_iff.mp hh).resolve_left hne
    ext i
    rw [Subsingleton.elim i 0]
    exact hz

variable {Ω : Type*} [MeasurableSpace Ω] {P : Measure Ω} [IsProbabilityMeasure P] {s : V}

theorem mle_limit (hr : 0 < r) (hv : -1 < v) (sample : IIDSample P ((model r v).law s))
    (m : EstimatorSequence Ω V)
    (hmax : MaximizesInProbability sample (model r v).logDensity univ m) :
    Consistent P m.estimate s ∧ Efficient P m.estimate s ((model r v).information s) :=
  (model r v).mle_limit (mem_univ s) (minimal hr hv s) sample m hmax

theorem exists_mle_limit (hr : 0 < r) (hv : -1 < v)
    (sample : IIDSample P ((model r v).law s)) (hx : ∀ i, Measurable (sample.obs i)) :
    ∃ m : EstimatorSequence Ω V,
      MaximizesInProbability sample (model r v).logDensity univ m ∧
      Consistent P m.estimate s ∧ Efficient P m.estimate s ((model r v).information s) :=
  (model r v).exists_countable_mle_limit (mem_univ s) (minimal hr hv s) sample hx

end

end Asymptotics.ZipfMandelbrot.Exponent
