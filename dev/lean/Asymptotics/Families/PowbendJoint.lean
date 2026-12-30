module

public import Asymptotics.Families.PowbendInformation
public import Asymptotics.Local.OneBound
import Asymptotics.Inference.Variance
import all Asymptotics.Local.BoundVariational
import Mathlib.LinearAlgebra.Matrix.Notation
import Mathlib.Tactic.Module

set_option linter.style.header false

/-!
# Joint power-bend maximum likelihood at a finite-variance zeta truth

The normalized score at a consistent maximizer has a first-order expansion
involving the covariance of log rank and rank. The half-space variational
inequality and this expansion give the projected Gaussian limit and the
joint limit of the estimation error and the indicator of exact contact.

## Deviations

Both coefficients are free. The cutoff is truly zero and the exponent
exceeds three. The estimator must maximize with probability tending to
one. An exact measurable selector with this property exists.
-/

@[expose] public section

open Set Filter Topology RealInnerProductSpace MeasureTheory ProbabilityTheory
open UnivariateML.Powbend

namespace Asymptotics.Powbend.Joint

noncomputable section

local notation "V" => EuclideanSpace ℝ (Fin 2)
local notation "op" => Matrix.toEuclideanCLM (n := Fin 2) (𝕜 := ℝ)

open scoped Matrix
open Real

def embed (p : Param) : V := !₂[p.1, p.2]

theorem continuous_embed : Continuous embed := by
  apply (PiLp.continuous_toLp 2 (fun _ : Fin 2 ↦ ℝ)).comp
  apply continuous_pi
  intro i
  fin_cases i
  · exact continuous_fst
  · exact continuous_snd

theorem continuous_coord : Continuous coord :=
  (EuclideanSpace.proj 0).continuous.prodMk (EuclideanSpace.proj 1).continuous

@[simp] theorem embed_coord (v : V) : embed (coord v) = v :=
  coord_injective (by rfl)

@[simp] theorem coord_embed (p : Param) : coord (embed p) = p := rfl

def L (k : ℕ) (p : V) := logMass k (coord p)

def normal : V := !₂[0, 1]

theorem normal_inner (v : V) : ⟪normal, v⟫ = v 1 := by
  simp [normal, PiLp.inner_apply, RCLike.inner_apply, Fin.sum_univ_two]

theorem normal_ne : normal ≠ 0 := fun h ↦
  one_ne_zero (congrArg (fun x : V ↦ x 1) h)

theorem local_domain {p : V} (hp : regular p) (hz : p 1 = 0) :
    ∀ᶠ z in 𝓝 p, z ∈ D ↔ 0 ≤ ⟪normal, z-p⟫ := by
  filter_upwards [((EuclideanSpace.proj 0).continuous.tendsto p).eventually
    (Ioi_mem_nhds hp.1)] with q hq
  rw [normal_inner, PiLp.sub_apply, hz, sub_zero]
  exact ⟨cutoff_nonneg, fun hw ↦ valid ⟨hq, hw⟩⟩

variable {p : V} {Ω : Type*} [MeasurableSpace Ω]
  {P : Measure Ω} [IsProbabilityMeasure P]
  (sample : IIDSample P (μ p)) (u : EstimatorSequence Ω V)

omit [IsProbabilityMeasure P] in
theorem max_equiv (n : ℕ) (ω : Ω) (q : V) :
    (q ∈ D ∧ IsMaxOn (sampleLogLikelihood sample L n ω) D q) ↔
    coord q ∈ domain ∧ IsMaxOn (sampleLogLikelihood sample logMass n ω) domain (coord q) := by
  constructor
  · rintro ⟨hq, h⟩
    exact ⟨hq, fun r hr ↦ h (show embed r ∈ D from hr)⟩
  · rintro ⟨hq, h⟩
    exact ⟨hq, fun r hr ↦ h (show coord r ∈ domain from hr)⟩

theorem exists_mle (hp : regular p) :
    ∃ u : EstimatorSequence Ω V, MaximizesInProbability sample L D u := by
  obtain ⟨r, _, _, hm, _⟩ := exists_estimator sample (show coord p ∈ domain from valid hp)
    isClosed_univ convex_univ (mem_univ _)
  let u : EstimatorSequence Ω V :=
    ⟨fun n ↦ embed ∘ r.estimate n,
      fun n ↦ continuous_embed.measurable.comp (r.measurable_estimate n)⟩
  refine ⟨u, ?_⟩
  rw [inter_univ] at hm
  unfold MaximizesInProbability
  simp_rw [max_equiv]
  exact hm

theorem eventual_unique_prob (hp : regular p) :
    Tendsto (fun n ↦ P {ω | ¬ ∃! q, q ∈ D ∧ IsMaxOn (sampleLogLikelihood sample L n ω) D q})
      atTop (𝓝 0) := by
  let A (n : ℕ) := {x : Fin n → ℕ | ∃! q, q ∈ domain ∧ IsMaxOn (logLik x) domain q}
  have h := eventual_unique sample (show coord p ∈ domain from valid hp)
    isClosed_univ convex_univ (mem_univ _)
  rw [inter_univ] at h
  have hfail := mass_failure sample A h
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds hfail
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ measure_mono ?_)
  intro ω hn hx
  obtain ⟨r, hr, hu⟩ := hx
  have he := funext (sampleLogLikelihood_eq_fin sample logMass n ω)
  apply hn
  refine ⟨embed r, (max_equiv sample n ω _).mpr ?_, ?_⟩
  · rw [he]
    exact hr
  · intro q hq
    apply coord_injective
    have hh := (max_equiv sample n ω q).mp hq
    rw [he] at hh
    exact hu (coord q) hh

theorem mle_consistent (hp : regular p) (hm : MaximizesInProbability sample L D u) :
    Consistent P u.estimate p := by
  let r : EstimatorSequence Ω Param :=
    ⟨fun n ↦ coord ∘ u.estimate n,
      fun n ↦ continuous_coord.measurable.comp (u.measurable_estimate n)⟩
  have h := consistent sample (show coord p ∈ domain from valid hp) (mem_univ _) r (by
    rw [inter_univ]
    unfold MaximizesInProbability at hm
    simp_rw [max_equiv] at hm
    exact hm)
  simpa only [Consistent, r, Function.comp_apply, embed_coord] using
    (consistent_map h continuous_embed.continuousAt)

def gradient (n : ℕ) (ω : Ω) : V :=
  normalizedScore sample (S (u.estimate n ω)) n ω

omit [IsProbabilityMeasure P] in
theorem gradient_identity (n : ℕ) (ω : Ω) :
    gradient sample u n ω -
      (normalizedScore sample (S p) n ω - op (J p) (rootNError u.estimate p n ω)) =
      (-sqrt (n:ℝ)) • (m (u.estimate n ω) - m p - op (J p) (u.estimate n ω - p)) := by
  have he : (sqrt (n:ℝ))⁻¹ * (n:ℝ) = sqrt (n:ℝ) := by
    by_cases h : n = 0
    · simp [h]
    have ht : sqrt (n:ℝ) ≠ 0 := by positivity
    rw [inv_mul_eq_div, div_eq_iff ht, ← sq, sq_sqrt (Nat.cast_nonneg n)]
  rw [rootNError, map_smul]
  simp only [gradient, normalizedScore, S, Finset.sum_sub_distrib, Finset.sum_const,
    Finset.card_range, ← Nat.cast_smul_eq_nsmul ℝ, smul_sub, smul_smul, he]
  module

theorem relative_remainder (hp : regular p) (ε : ℝ) (hε : 0 < ε) :
    ∀ᶠ q in 𝓝[D] p, ‖m q - m p - op (J p) (q-p)‖ ≤ ε * ‖q-p‖ := by
  have h := hasFDerivWithinAt_iff_tendsto.mp (mean_derivative hp)
  filter_upwards [h.eventually (Iio_mem_nhds hε)] with q hq
  by_cases hqp : q = p
  · simp [hqp]
  have hnorm := norm_pos_iff.mpr (sub_ne_zero.mpr hqp)
  rw [mul_comm ε]
  exact ((inv_mul_lt_iff₀ hnorm).mp hq).le

omit [IsProbabilityMeasure P] in
private theorem transfer {B : ℕ → Ω → Prop} (hc : Consistent P u.estimate p)
    (hm : MaximizesInProbability sample L D u)
    (hb : ∀ᶠ q in 𝓝[D] p, ∀ n ω, u.estimate n ω = q →
      IsMaxOn (sampleLogLikelihood sample L n ω) D q → B n ω) :
    Tendsto (fun n ↦ P {ω | ¬ B n ω}) atTop (𝓝 0) := by
  obtain ⟨δ, hδ, hsub⟩ := Metric.mem_nhdsWithin_iff.mp hb
  have h := ((tendstoInMeasure_iff_dist.mp hc) δ hδ).add hm
  rw [zero_add] at h
  refine tendsto_of_tendsto_of_tendsto_of_le_of_le' tendsto_const_nhds h
    (Eventually.of_forall fun _ ↦ bot_le) (Eventually.of_forall fun n ↦ ?_)
  refine (measure_mono ?_).trans (measure_union_le _ _)
  intro ω hw
  by_contra hn
  obtain ⟨hnear, hf⟩ := not_or.mp hn
  obtain ⟨hd, hmax⟩ := not_not.mp hf
  exact hw (hsub ⟨Metric.mem_ball.mpr (lt_of_not_ge hnear), hd⟩ n ω rfl hmax)

omit [IsProbabilityMeasure P] in
theorem gradient_remainder (hp : regular p) (hc : Consistent P u.estimate p)
    (hm : MaximizesInProbability sample L D u)
    (ε : ℝ) (hε : 0 < ε) :
    Tendsto (fun n ↦ P {ω | ¬ ‖gradient sample u n ω -
      (normalizedScore sample (S p) n ω - op (J p) (rootNError u.estimate p n ω))‖ ≤
        ε * ‖rootNError u.estimate p n ω‖}) atTop (𝓝 0) := by
  apply transfer sample u hc hm
  filter_upwards [relative_remainder hp ε hε] with q hq
  intro n ω he _
  rw [gradient_identity, rootNError, he, norm_smul, norm_neg, norm_smul, mul_left_comm ε]
  exact mul_le_mul_of_nonneg_left hq (norm_nonneg _)

omit [IsProbabilityMeasure P] in
theorem variational (hp : regular p) (hz : p 1 = 0) (hc : Consistent P u.estimate p)
    (hm : MaximizesInProbability sample L D u) :
    Tendsto (fun n ↦ P {ω | ¬ (0 ≤ ⟪normal, rootNError u.estimate p n ω⟫ ∧
      ∀ y : V, 0 ≤ ⟪normal, y⟫ →
        ⟪gradient sample u n ω, y - rootNError u.estimate p n ω⟫ ≤ 0)}) atTop (𝓝 0) := by
  apply transfer sample u hc hm
  filter_upwards [regular_near hp, mem_nhdsWithin_of_mem_nhds
    (local_domain hp hz).eventually_nhds] with q hq hnear
  intro n ω he hmax
  have hder : HasFDerivWithinAt (sampleLogLikelihood sample L n ω)
      (innerSL ℝ (∑ i ∈ Finset.range n, S q (sample.obs i ω))) D q := by
    rw [map_sum]
    exact HasFDerivWithinAt.fun_sum fun _ _ ↦ logMass_derivative hq _
  rw [rootNError, he, real_inner_smul_right]
  refine ⟨mul_nonneg (sqrt_nonneg _) (hnear.self_of_nhds.mp (valid hq)), ?_⟩
  intro y hy
  rw [gradient, he, normalizedScore, real_inner_smul_left]
  exact mul_nonpos_of_nonneg_of_nonpos (inv_nonneg.mpr (sqrt_nonneg _))
    (hmax.isLocalMaxOn.hasFDerivWithinAt_nonpos hder
      (LocalLikelihood.bound_tangent hnear (valid hq) hy))

/-- Both coefficients fitted, with true cutoff zero. The centered error
scaled by root n and the exact contact indicator have a joint limit.
The Gaussian is projected in the covariance metric and contact has
limiting probability one half. -/
theorem joint_boundary (hp : regular p) (hz : p 1 = 0) :
    GlobalBoundLaw sample L D p normal (J p) := by
  refine ⟨exists_mle sample hp, eventual_unique_prob sample hp, ?_⟩
  intro u hm
  have hc := mle_consistent sample u hp hm
  exact score_bound_limit sample (score_moments hp) u hc
    (gradient_remainder sample u hp hc hm) normal normal_ne
    (variational sample u hp hz hc hm)

/-- The joint law in the public coordinate order (exponent, cutoff). -/
theorem at_zero {s : ℝ} (sample : IIDSample P (law (s, 0))) (hs : 3 < s) :
    GlobalBoundLaw sample L D (embed (s, 0)) normal (J (embed (s, 0))) :=
  joint_boundary (p := embed (s, 0)) sample ⟨hs, le_rfl⟩ rfl

end
end Asymptotics.Powbend.Joint

end
